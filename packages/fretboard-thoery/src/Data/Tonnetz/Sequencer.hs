{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Data.Tonnetz.Sequencer
  ( SequencerDimension (..),
    DurationSpec (..),
    SequencerOperation (..),
    SequencerMidiRoute (..),
    SequencerRouteSlot (..),
    TonnetzSequencerState (..),
    TonnetzSequencerApplyRequest (..),
    SequencerOnset (..),
    SequencerOnsetSet (..),
    SequencerVertexOnsets (..),
    SequencerPitchGateEvent (..),
    SequencerMidiEvent (..),
    TonnetzSequencerResponse (..),
    compileSequencer,
    applySequencerOperation,
    durationSpecBeats,
    dimensionLabel,
  )
where

import Control.Monad (forM, when)
import Data.Aeson
  ( FromJSON (parseJSON),
    ToJSON (toJSON),
    Value (Array, Number, Object, String),
    object,
    withObject,
    withText,
    (.!=),
    (.:),
    (.:?),
    (.=),
  )
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Object, Parser)
import Data.List (foldl', nub, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ratio (denominator, numerator, (%))
import Data.Scientific (Scientific, floatingOrInteger, fromFloatDigits)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

data SequencerDimension
  = DimensionA
  | DimensionB
  | DimensionC
  | DimensionD
  deriving (Eq, Ord, Enum, Bounded, Show)

dimensionLabel :: SequencerDimension -> Text
dimensionLabel = \case
  DimensionA -> "a"
  DimensionB -> "b"
  DimensionC -> "c"
  DimensionD -> "d"

dimensionIndex :: SequencerDimension -> Int
dimensionIndex = fromEnum

dimensionFromText :: Text -> Maybe SequencerDimension
dimensionFromText txt =
  case T.toLower (T.strip txt) of
    "a" -> Just DimensionA
    "b" -> Just DimensionB
    "c" -> Just DimensionC
    "d" -> Just DimensionD
    _ -> Nothing

instance FromJSON SequencerDimension where
  parseJSON = withText "SequencerDimension" $ \txt ->
    maybe
      (fail $ "Unknown sequencer dimension: " <> T.unpack txt)
      pure
      (dimensionFromText txt)

instance ToJSON SequencerDimension where
  toJSON = String . dimensionLabel

data DurationSpec
  = DurationNamed !Text
  | DurationRational !Integer !Integer
  deriving (Eq, Ord, Show)

durationSpecBeats :: DurationSpec -> Either Text Rational
durationSpecBeats = \case
  DurationNamed rawName ->
    case Map.lookup (normalizeName rawName) namedDurations of
      Just value -> Right value
      Nothing -> Left ("Unknown duration: " <> rawName)
  DurationRational numerator denominator
    | denominator <= 0 -> Left "Duration denominator must be positive"
    | numerator <= 0 -> Left "Duration numerator must be positive"
    | otherwise -> Right (numerator % denominator)

normalizeName :: Text -> Text
normalizeName =
  T.toLower . T.filter (\c -> c /= '-' && c /= '_' && c /= ' ')

namedDurations :: Map Text Rational
namedDurations =
  Map.fromList
    [ ("whole", 4 % 1),
      ("dottedhalf", 3 % 1),
      ("half", 2 % 1),
      ("dottedquarter", 3 % 2),
      ("quarter", 1 % 1),
      ("dottedeighth", 3 % 4),
      ("eighth", 1 % 2),
      ("dottedsixteenth", 3 % 8),
      ("sixteenth", 1 % 4),
      ("triplet", 1 % 3),
      ("sextuplet", 1 % 6),
      ("dottedsextuplet", 1 % 4)
    ]

instance FromJSON DurationSpec where
  parseJSON = \case
    String txt -> pure (DurationNamed txt)
    Number n ->
      case rationalFromScientific n of
        Nothing -> fail "Duration number must be finite"
        Just rat -> pure (DurationRational (numerator rat) (denominator rat))
    Object obj -> do
      maybeName <- obj .:? "name"
      case maybeName of
        Just name -> pure (DurationNamed name)
        Nothing ->
          DurationRational
            <$> obj .: "numerator"
            <*> obj .: "denominator"
    _ -> fail "Duration must be a name, number, or rational object"

instance ToJSON DurationSpec where
  toJSON = \case
    DurationNamed name -> String name
    DurationRational numerator denominator ->
      object
        [ "numerator" .= numerator,
          "denominator" .= denominator
        ]

data SequencerOperation
  = SequencerUnion
  | SequencerDifference
  | SequencerIntersection
  | SequencerToggle
  deriving (Eq, Ord, Show)

instance FromJSON SequencerOperation where
  parseJSON = withText "SequencerOperation" $ \txt ->
    case normalizeName txt of
      "union" -> pure SequencerUnion
      "add" -> pure SequencerUnion
      "difference" -> pure SequencerDifference
      "remove" -> pure SequencerDifference
      "intersection" -> pure SequencerIntersection
      "intersect" -> pure SequencerIntersection
      "toggle" -> pure SequencerToggle
      other -> fail $ "Unknown sequencer operation: " <> T.unpack other

instance ToJSON SequencerOperation where
  toJSON = \case
    SequencerUnion -> String "union"
    SequencerDifference -> String "difference"
    SequencerIntersection -> String "intersection"
    SequencerToggle -> String "toggle"

data SequencerMidiRoute = SequencerMidiRoute
  { smrEnabled :: !Bool,
    smrNote :: !Int,
    smrChannel :: !Int,
    smrVelocity :: !Int,
    smrGateBeats :: !DurationSpec
  }
  deriving (Eq, Show)

instance FromJSON SequencerMidiRoute where
  parseJSON = withObject "SequencerMidiRoute" $ \obj ->
    SequencerMidiRoute
      <$> obj .:? "enabled" .!= False
      <*> obj .:? "note" .!= 60
      <*> obj .:? "channel" .!= 0
      <*> obj .:? "velocity" .!= 100
      <*> obj .:? "gate" .!= DurationRational 1 16

instance ToJSON SequencerMidiRoute where
  toJSON SequencerMidiRoute {..} =
    object
      [ "enabled" .= smrEnabled,
        "note" .= smrNote,
        "channel" .= smrChannel,
        "velocity" .= smrVelocity,
        "gate" .= smrGateBeats
      ]

newtype SequencerRouteSlot = SequencerRouteSlot
  { routeSources :: [SequencerDimension]
  }
  deriving (Eq, Ord, Show)

instance FromJSON SequencerRouteSlot where
  parseJSON = \case
    String "_" -> pure (SequencerRouteSlot [])
    String txt ->
      SequencerRouteSlot . (: []) <$> parseJSON (String txt)
    Array arr ->
      SequencerRouteSlot . nub <$> traverse parseJSON (V.toList arr)
    value -> SequencerRouteSlot . (: []) <$> parseJSON value

instance ToJSON SequencerRouteSlot where
  toJSON (SequencerRouteSlot sources) = toJSON sources

data TonnetzSequencerState = TonnetzSequencerState
  { tssEnabled :: !Bool,
    tssSelectedVertices :: ![[Int]],
    tssLabelVertices :: ![[Int]],
    tssCoordinateMinima :: !(Maybe [Int]),
    tssCoordinateMaxima :: !(Maybe [Int]),
    tssDurations :: !(Map SequencerDimension DurationSpec),
    tssGates :: !(Map SequencerDimension DurationSpec),
    tssPitchRoute :: ![SequencerRouteSlot],
    tssMidiRoutes :: !(Map SequencerDimension SequencerMidiRoute)
  }
  deriving (Eq, Show)

instance FromJSON TonnetzSequencerState where
  parseJSON = withObject "TonnetzSequencerState" $ \obj ->
    TonnetzSequencerState
      <$> obj .:? "enabled" .!= False
      <*> obj .:? "selectedVertices" .!= []
      <*> obj .:? "labelVertices" .!= []
      <*> obj .:? "coordinateMinima"
      <*> obj .:? "coordinateMaxima"
      <*> parseDurationMap obj
      <*> parseGateMap obj
      <*> obj .:? "pitchRoute" .!= replicate 4 (SequencerRouteSlot [])
      <*> parseMidiRouteMap obj

instance ToJSON TonnetzSequencerState where
  toJSON TonnetzSequencerState {..} =
    object
      [ "enabled" .= tssEnabled,
        "selectedVertices" .= canonicalCoords tssSelectedVertices,
        "labelVertices" .= canonicalCoords tssLabelVertices,
        "coordinateMinima" .= tssCoordinateMinima,
        "coordinateMaxima" .= tssCoordinateMaxima,
        "durations" .= dimensionMapToObject tssDurations,
        "gates" .= dimensionMapToObject tssGates,
        "pitchRoute" .= normalizeRoute tssPitchRoute,
        "midiRoutes" .= dimensionMapToObject tssMidiRoutes
      ]

data TonnetzSequencerApplyRequest = TonnetzSequencerApplyRequest
  { tsarState :: !TonnetzSequencerState,
    tsarOperation :: !SequencerOperation,
    tsarTileVertexCoordinates :: ![[Int]]
  }
  deriving (Eq, Show)

instance FromJSON TonnetzSequencerApplyRequest where
  parseJSON = withObject "TonnetzSequencerApplyRequest" $ \obj ->
    TonnetzSequencerApplyRequest
      <$> obj .: "state"
      <*> obj .: "operation"
      <*> obj .:? "tileVertexCoordinates" .!= []

data SequencerOnset = SequencerOnset
  { soBeat :: !Rational,
    soVertices :: ![[Int]]
  }
  deriving (Eq, Show)

instance ToJSON SequencerOnset where
  toJSON SequencerOnset {..} =
    object
      [ "beat" .= rationalToScientific soBeat,
        "vertices" .= soVertices
      ]

data SequencerOnsetSet = SequencerOnsetSet
  { sosDimension :: !SequencerDimension,
    sosDurationBeats :: !Rational,
    sosOnsets :: ![SequencerOnset]
  }
  deriving (Eq, Show)

instance ToJSON SequencerOnsetSet where
  toJSON SequencerOnsetSet {..} =
    object
      [ "dimension" .= sosDimension,
        "durationBeats" .= rationalToScientific sosDurationBeats,
        "onsets" .= sosOnsets
      ]

data SequencerVertexOnsets = SequencerVertexOnsets
  { svoCoordinate :: ![Int],
    svoBeats :: ![Rational]
  }
  deriving (Eq, Show)

instance ToJSON SequencerVertexOnsets where
  toJSON SequencerVertexOnsets {..} =
    object
      [ "coordinate" .= svoCoordinate,
        "beats" .= fmap rationalToScientific svoBeats
      ]

data SequencerPitchGateEvent = SequencerPitchGateEvent
  { spgeOnsetBeats :: !Rational,
    spgePitchSlots :: ![Int],
    spgePitchGateDurations :: ![(Int, Rational)],
    spgeVertices :: ![[Int]]
  }
  deriving (Eq, Show)

instance ToJSON SequencerPitchGateEvent where
  toJSON SequencerPitchGateEvent {..} =
    object
      [ "onsetBeats" .= rationalToScientific spgeOnsetBeats,
        "pitchSlots" .= spgePitchSlots,
        "pitchGateDurations" .=
          [ object
              [ "pitchSlot" .= slot,
                "durationBeats" .= rationalToScientific duration
              ]
            | (slot, duration) <- spgePitchGateDurations
          ],
        "vertices" .= spgeVertices
      ]

data SequencerMidiEvent = SequencerMidiEvent
  { smeDimension :: !SequencerDimension,
    smeOnsetBeats :: !Rational,
    smeDurationBeats :: !Rational,
    smeNote :: !Int,
    smeChannel :: !Int,
    smeVelocity :: !Int
  }
  deriving (Eq, Show)

instance ToJSON SequencerMidiEvent where
  toJSON SequencerMidiEvent {..} =
    object
      [ "dimension" .= smeDimension,
        "onsetBeats" .= rationalToScientific smeOnsetBeats,
        "durationBeats" .= rationalToScientific smeDurationBeats,
        "note" .= smeNote,
        "channel" .= smeChannel,
        "velocity" .= smeVelocity
      ]

data TonnetzSequencerResponse = TonnetzSequencerResponse
  { tsrState :: !TonnetzSequencerState,
    tsrOnsetSets :: ![SequencerOnsetSet],
    tsrVertexOnsets :: ![SequencerVertexOnsets],
    tsrPitchGateEvents :: ![SequencerPitchGateEvent],
    tsrPitchGateOnsets :: ![Rational],
    tsrMidiEvents :: ![SequencerMidiEvent],
    tsrTotalBeats :: !Rational,
    tsrActiveVertices :: ![[Int]]
  }
  deriving (Eq, Show)

instance ToJSON TonnetzSequencerResponse where
  toJSON TonnetzSequencerResponse {..} =
    object
      [ "state" .= tsrState,
        "onsetSets" .= tsrOnsetSets,
        "vertexOnsets" .= tsrVertexOnsets,
        "pitchGateEvents" .= tsrPitchGateEvents,
        "pitchGateOnsets" .= fmap rationalToScientific tsrPitchGateOnsets,
        "midiEvents" .= tsrMidiEvents,
        "totalBeats" .= rationalToScientific tsrTotalBeats,
        "activeVertices" .= tsrActiveVertices
      ]

compileSequencer :: TonnetzSequencerState -> Either Text TonnetzSequencerResponse
compileSequencer rawState = do
  state <- normalizeState rawState
  dimensionDurations <- traverse durationFor allDimensions
  gateDurations <- traverse gateFor allDimensions
  let selected = canonicalCoords (tssSelectedVertices state)
      labelVertices =
        case canonicalCoords (tssLabelVertices state) of
          [] -> selected
          vertices -> vertices
      boundsVertices = selected <> labelVertices
      (minima, maxima) = coordinateBounds boundsVertices state
      onsetSets = fmap (buildOnsetSet selected minima dimensionDurations) allDimensions
      vertexOnsets = buildVertexOnsets labelVertices minima dimensionDurations
      pitchGateEvents =
        if tssEnabled state
          then compilePitchGateEvents selected minima dimensionDurations gateDurations (tssPitchRoute state)
          else []
  midiEvents <-
    if tssEnabled state
      then compileMidiEvents selected minima dimensionDurations gateDurations (tssMidiRoutes state)
      else pure []
  let totalBeats =
        if null selected
          then 0
          else
            maximum $
              0
                : fmap (dimensionTotalBeats minima maxima dimensionDurations) allDimensions
                  <> fmap (absoluteOnset minima dimensionDurations) selected
  pure
    TonnetzSequencerResponse
      { tsrState = state {tssSelectedVertices = selected},
        tsrOnsetSets = onsetSets,
        tsrVertexOnsets = vertexOnsets,
        tsrPitchGateEvents = pitchGateEvents,
        tsrPitchGateOnsets = fmap spgeOnsetBeats pitchGateEvents,
        tsrMidiEvents = midiEvents,
        tsrTotalBeats = totalBeats,
        tsrActiveVertices = selected
      }
  where
    durationFor dim = do
      spec <- maybe (Left ("Missing duration for dimension " <> dimensionLabel dim)) Right $
        Map.lookup dim (withDefaultDurations (tssDurations rawState))
      beats <- durationSpecBeats spec
      pure (dim, beats)
    gateFor dim = do
      spec <- maybe (Left ("Missing gate for dimension " <> dimensionLabel dim)) Right $
        Map.lookup dim (withDefaultGates (tssGates rawState))
      beats <- durationSpecBeats spec
      pure (dim, beats)

applySequencerOperation :: TonnetzSequencerApplyRequest -> Either Text TonnetzSequencerResponse
applySequencerOperation TonnetzSequencerApplyRequest {..} =
  compileSequencer $
    tsarState
      { tssSelectedVertices =
          applyOperation
            tsarOperation
            (tssSelectedVertices tsarState)
            tsarTileVertexCoordinates
      }

applyOperation :: SequencerOperation -> [[Int]] -> [[Int]] -> [[Int]]
applyOperation operation current incoming =
  Set.toList $
    case operation of
      SequencerUnion -> currentSet `Set.union` incomingSet
      SequencerDifference -> currentSet `Set.difference` incomingSet
      SequencerIntersection -> currentSet `Set.intersection` incomingSet
      SequencerToggle ->
        foldl'
          ( \acc coord ->
              if Set.member coord acc
                then Set.delete coord acc
                else Set.insert coord acc
          )
          currentSet
          incomingCoords
  where
    currentSet = Set.fromList (canonicalCoords current)
    incomingCoords = canonicalCoords incoming
    incomingSet = Set.fromList incomingCoords

buildOnsetSet ::
  [[Int]] ->
  [Int] ->
  [(SequencerDimension, Rational)] ->
  SequencerDimension ->
  SequencerOnsetSet
buildOnsetSet selected minima dimensionDurations dim =
  SequencerOnsetSet
    { sosDimension = dim,
      sosDurationBeats = duration,
      sosOnsets =
        fmap
          ( \(beat, vertices) -> SequencerOnset beat (sort vertices)
          )
          (Map.toAscList onsetMap)
    }
  where
    duration = fromMaybe 1 (lookup dim dimensionDurations)
    onsetFor = absoluteOnset minima dimensionDurations
    onsetMap =
      foldl'
        ( \acc coord ->
            if dim `elem` activeDimensionsFor minima coord
              then Map.insertWith (<>) (onsetFor coord) [coord] acc
              else acc
        )
        Map.empty
        selected

buildVertexOnsets ::
  [[Int]] ->
  [Int] ->
  [(SequencerDimension, Rational)] ->
  [SequencerVertexOnsets]
buildVertexOnsets coords minima dimensionDurations =
  [ SequencerVertexOnsets
      { svoCoordinate = coord,
        svoBeats = [absoluteOnset minima dimensionDurations coord]
      }
    | coord <- canonicalCoords coords
  ]

compilePitchGateEvents ::
  [[Int]] ->
  [Int] ->
  [(SequencerDimension, Rational)] ->
  [(SequencerDimension, Rational)] ->
  [SequencerRouteSlot] ->
  [SequencerPitchGateEvent]
compilePitchGateEvents selected minima dimensionDurations gateDurations slots =
  fmap toEvent . Map.toAscList $
    foldl'
      ( \acc coord ->
          let dims = activeDimensionsFor minima coord
              pitchGateDurations = routedPitchGateDurations dims gateDurations route
           in if null pitchGateDurations
                then acc
                else
                  Map.insertWith
                    mergeGate
                    (absoluteOnset minima dimensionDurations coord)
                    (Map.fromListWith max pitchGateDurations, Set.singleton coord)
                    acc
      )
      Map.empty
      selected
  where
    route = normalizeRoute slots
    mergeGate (newGates, newVertices) (oldGates, oldVertices) =
      (Map.unionWith max newGates oldGates, Set.union newVertices oldVertices)
    toEvent (beat, (pitchGateMap, vertices)) =
      SequencerPitchGateEvent
        { spgeOnsetBeats = beat,
          spgePitchSlots = Map.keys pitchGateMap,
          spgePitchGateDurations = Map.toAscList pitchGateMap,
          spgeVertices = sort (Set.toList vertices)
        }

routedPitchGateDurations ::
  [SequencerDimension] ->
  [(SequencerDimension, Rational)] ->
  [SequencerRouteSlot] ->
  [(Int, Rational)]
routedPitchGateDurations dims gateDurations slots =
  [ (slotIndex, maximum (fmap gateFor activeSources))
    | (slotIndex, SequencerRouteSlot sources) <- zip [0 ..] (take 4 slots),
      let activeSources = filter (`elem` dims) sources,
      not (null activeSources)
  ]
  where
    gateFor dim = fromMaybe (1 % 16) (lookup dim gateDurations)

compileMidiEvents ::
  [[Int]] ->
  [Int] ->
  [(SequencerDimension, Rational)] ->
  [(SequencerDimension, Rational)] ->
  Map SequencerDimension SequencerMidiRoute ->
  Either Text [SequencerMidiEvent]
compileMidiEvents selected minima dimensionDurations gateDurations routeMap = do
  mapM_ validateRoute (Map.elems routes)
  fmap concat . forM (Map.toAscList eventMap) $ \((dim, beat), ()) ->
    case Map.lookup dim enabledRoutes of
      Nothing -> pure []
      Just SequencerMidiRoute {..} -> do
        let gate = fromMaybe (1 % 16) (lookup dim gateDurations)
        pure
          [ SequencerMidiEvent
              { smeDimension = dim,
                smeOnsetBeats = beat,
                smeDurationBeats = gate,
                smeNote = smrNote,
                smeChannel = smrChannel,
                smeVelocity = smrVelocity
              }
          ]
  where
    routes = withDefaultMidiRoutes routeMap
    enabledRoutes = Map.filter smrEnabled routes
    validateRoute SequencerMidiRoute {..}
      | not smrEnabled = pure ()
      | smrNote < 0 || smrNote > 127 = Left "MIDI route note must be in 0-127"
      | smrChannel < 0 || smrChannel > 15 = Left "MIDI route channel must be in 0-15"
      | smrVelocity < 0 || smrVelocity > 127 = Left "MIDI route velocity must be in 0-127"
      | otherwise = pure ()
    eventMap =
      foldl'
        ( \acc coord ->
            foldl'
              ( \inner dim ->
                  if Map.member dim enabledRoutes
                    then Map.insert (dim, absoluteOnset minima dimensionDurations coord) () inner
                    else inner
              )
              acc
              (activeDimensionsFor minima coord)
        )
        Map.empty
        selected

absoluteOnset :: [Int] -> [(SequencerDimension, Rational)] -> [Int] -> Rational
absoluteOnset minima dimensionDurations coord =
  sum
    [ fromIntegral ((coord !! idx) - minValue) * duration
      | dim <- allDimensions,
        let idx = dimensionIndex dim,
        let minValue = minima !! idx,
        let duration = fromMaybe 1 (lookup dim dimensionDurations)
    ]

activeDimensionsFor :: [Int] -> [Int] -> [SequencerDimension]
activeDimensionsFor minima coord =
  [ dim
    | dim <- allDimensions,
      let idx = dimensionIndex dim,
      coord !! idx > minima !! idx
  ]

normalizeState :: TonnetzSequencerState -> Either Text TonnetzSequencerState
normalizeState state = do
  let selected = canonicalCoords (tssSelectedVertices state)
      labelVertices = canonicalCoords (tssLabelVertices state)
      durations = withDefaultDurations (tssDurations state)
      gates = withDefaultGates (tssGates state)
      midiRoutes = withDefaultMidiRoutes (tssMidiRoutes state)
      route = normalizeRoute (tssPitchRoute state)
      normalizedMinima = tssCoordinateMinima state >>= normalizeBound
      normalizedMaxima = tssCoordinateMaxima state >>= normalizeBound
  _ <- traverse durationSpecBeats durations
  _ <- traverse durationSpecBeats gates
  pure
    state
      { tssSelectedVertices = selected,
        tssLabelVertices = labelVertices,
        tssCoordinateMinima = normalizedMinima,
        tssCoordinateMaxima = normalizedMaxima,
        tssDurations = durations,
        tssGates = gates,
        tssMidiRoutes = midiRoutes,
        tssPitchRoute = route
      }

canonicalCoords :: [[Int]] -> [[Int]]
canonicalCoords =
  sort . Set.toList . Set.fromList . mapMaybe normalizeCoord

normalizeCoord :: [Int] -> Maybe [Int]
normalizeCoord values =
  case take 4 values of
    [a, b, c, d] -> Just [a, b, c, d]
    _ -> Nothing

coordinateMinima :: [[Int]] -> [Int]
coordinateMinima [] = [0, 0, 0, 0]
coordinateMinima coords =
  [ minimum (fmap (!! idx) coords)
    | idx <- [0 .. 3]
  ]

coordinateMaxima :: [[Int]] -> [Int]
coordinateMaxima [] = [0, 0, 0, 0]
coordinateMaxima coords =
  [ maximum (fmap (!! idx) coords)
    | idx <- [0 .. 3]
  ]

normalizeBound :: [Int] -> Maybe [Int]
normalizeBound values =
  case take 4 values of
    [a, b, c, d] -> Just [a, b, c, d]
    _ -> Nothing

coordinateBounds :: [[Int]] -> TonnetzSequencerState -> ([Int], [Int])
coordinateBounds selected TonnetzSequencerState {..} =
  ( fromMaybe (coordinateMinima selected) tssCoordinateMinima,
    fromMaybe (coordinateMaxima selected) tssCoordinateMaxima
  )

dimensionTotalBeats :: [Int] -> [Int] -> [(SequencerDimension, Rational)] -> SequencerDimension -> Rational
dimensionTotalBeats minima maxima dimensionDurations dim =
  fromIntegral (max 0 (maxValue - minValue + 1)) * duration
  where
    idx = dimensionIndex dim
    minValue = minima !! idx
    maxValue = maxima !! idx
    duration = fromMaybe 1 (lookup dim dimensionDurations)

allDimensions :: [SequencerDimension]
allDimensions = [minBound .. maxBound]

withDefaultDurations :: Map SequencerDimension DurationSpec -> Map SequencerDimension DurationSpec
withDefaultDurations durations =
  foldl'
    (\acc dim -> Map.insertWith (\_ old -> old) dim (DurationNamed "quarter") acc)
    durations
    allDimensions

withDefaultGates :: Map SequencerDimension DurationSpec -> Map SequencerDimension DurationSpec
withDefaultGates gates =
  foldl'
    (\acc dim -> Map.insertWith (\_ old -> old) dim (DurationNamed "sixteenth") acc)
    gates
    allDimensions

withDefaultMidiRoutes :: Map SequencerDimension SequencerMidiRoute -> Map SequencerDimension SequencerMidiRoute
withDefaultMidiRoutes routes =
  foldl'
    ( \acc dim ->
        Map.insertWith
          (\_ old -> old)
          dim
          ( SequencerMidiRoute
              { smrEnabled = False,
                smrNote = defaultNote dim,
                smrChannel = 0,
                smrVelocity = 100,
                smrGateBeats = DurationRational 1 16
              }
          )
          acc
    )
    routes
    allDimensions
  where
    defaultNote dim = 60 + dimensionIndex dim

normalizeRoute :: [SequencerRouteSlot] -> [SequencerRouteSlot]
normalizeRoute slots =
  take 4 (slots <> repeat (SequencerRouteSlot []))

parseDurationMap :: Object -> Parser (Map SequencerDimension DurationSpec)
parseDurationMap obj = do
  maybeValue <- obj .:? "durations"
  case maybeValue of
    Nothing -> pure (withDefaultDurations Map.empty)
    Just value -> parseDimensionMap parseJSON value

parseGateMap :: Object -> Parser (Map SequencerDimension DurationSpec)
parseGateMap obj = do
  maybeValue <- obj .:? "gates"
  case maybeValue of
    Nothing -> pure (withDefaultGates Map.empty)
    Just value -> parseDimensionMap parseJSON value

parseMidiRouteMap :: Object -> Parser (Map SequencerDimension SequencerMidiRoute)
parseMidiRouteMap obj = do
  maybeValue <- obj .:? "midiRoutes"
  case maybeValue of
    Nothing -> pure (withDefaultMidiRoutes Map.empty)
    Just value -> parseDimensionMap parseJSON value

parseDimensionMap :: (Value -> Parser a) -> Value -> Parser (Map SequencerDimension a)
parseDimensionMap parser = \case
  Object obj ->
    fmap Map.fromList . forM (KeyMap.toList obj) $ \(key, value) -> do
      dim <-
        maybe
          (fail $ "Unknown dimension key: " <> Key.toString key)
          pure
          (dimensionFromText (Key.toText key))
      parsed <- parser value
      pure (dim, parsed)
  _ -> fail "Expected dimension-keyed object"

dimensionMapToObject :: ToJSON a => Map SequencerDimension a -> Value
dimensionMapToObject values =
  object
    [ Key.fromText (dimensionLabel dim) .= value
      | (dim, value) <- Map.toList values
    ]

rationalFromScientific :: Scientific -> Maybe Rational
rationalFromScientific sci =
  case floatingOrInteger sci of
    Right (value :: Integer) -> Just (value % 1)
    Left (value :: Double)
      | isInfinite value || isNaN value -> Nothing
      | otherwise -> Just (toRational value)

rationalToScientific :: Rational -> Scientific
rationalToScientific = fromFloatDigits . (fromRational :: Rational -> Double)
