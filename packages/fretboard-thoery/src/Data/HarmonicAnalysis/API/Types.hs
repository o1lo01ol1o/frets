{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Data.HarmonicAnalysis.API.Types
  ( AnalyzeRequest (..),
    PitchClassSpec (..),
    AnalyzeResponse (..),
    HarmonicStepResponse (..),
    TuningNoteSpec (..),
    VoiceLeadingRequest (..),
    VoiceLeadingResponse (..),
    VoiceLeadingCandidateResponse (..),
    VoiceLeadingStepResponse (..),
    StringPositionResponse (..),
    ScaleNotesRequest (..),
    ScaleNotesResponse (..),
    FretboardNoteSetSpec (..),
    FretboardOccurrencesRequest (..),
    FretboardOccurrenceResponse (..),
    FretboardOccurrenceSetResponse (..),
    FretboardOccurrencesResponse (..),
    FretboardChordNamesRequest (..),
    FretboardChordNameEntry (..),
    FretboardChordNamesResponse (..),
    OptimalTuningRequest (..),
    OptimalTuningResponse (..),
    TonnetzIntervalOptionResponse (..),
    TonnetzStructureOptionsResponse (..),
    TonnetzOptionsResponse (..),
    TonnetzTilingOptionResponse (..),
    TonnetzLevelOptionResponse (..),
    TonnetzTilingRequest (..),
    TonnetzChordLabel (..),
    TonnetzVertexResponse (..),
    TonnetzPolygonResponse (..),
    TonnetzTilingResponse (..),
    MusicXmlSearchRequest (..),
    MusicXmlSearchEntryResponse (..),
    MusicXmlSearchResponse (..),
    MusicXmlLookupRequest (..),
    MusicXmlVoiceSummaryResponse (..),
    MusicXmlLookupResponse (..),
    MusicXmlRenderRequest (..),
    MusicXmlWindowResponse (..),
    MusicXmlRenderedNoteResponse (..),
    MusicXmlRenderResponse (..),
    defaultMaxVoiceCandidates,
    maxVoiceCandidatesCap,
    clampVoiceCandidates,
    defaultMaxVoicePaths,
    maxVoicePathsCap,
    clampVoicePaths,
    parsePitchClassSet,
    pitchClassSpecToMod,
    pitchClassSpecToChromatic,
    presetToText,
    presetFromText,
    presetNames,
    chromaticFromText,
    parseNoteWithOctave,
    tuningNoteSpecToChromatic,
    pitchClassName,
    modeToText,
    functionToText,
    degreeToText,
    keyDescription,
    modeFromText,
    chromaticToLetter,
    letterText,
    letterBasePitch,
    accidentalSuffix,
    spellScaleDegrees,
    degreeLabelsForScale,
    normalizePitchClassInt,
    formatChromaticWithOctave,
    clampMidi,
  )
where

import Control.Applicative ((<|>))
import Data.Aeson
  ( FromJSON (parseJSON),
    ToJSON (toJSON),
    Value (Number, Object, String),
    object,
    withObject,
    (.!=),
    (.:),
    (.:?),
    (.=),
  )
import Data.Char (isDigit, isSpace)
import Data.HarmonicAnalysis (AnalysisPreset (..))
import Data.HarmonicAnalysis.Types
  ( Function (..),
    Mode (..),
  )
import Data.List (zipWith3)
import qualified Data.Map.Strict as Map
import Data.Mod (Mod, unMod)
import qualified Data.Scientific as Scientific
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Modulation
  ( Chromatic (..),
    Degree,
    toLocalInterpretation,
  )
import Text.Read (readMaybe)

data AnalyzeRequest = AnalyzeRequest
  { requestPreset :: !(Maybe AnalysisPreset),
    requestProgression :: ![[PitchClassSpec]]
  }
  deriving (Show, Generic)

instance FromJSON AnalyzeRequest where
  parseJSON = withObject "AnalyzeRequest" $ \obj ->
    AnalyzeRequest
      <$> obj .:? "preset"
      <*> obj .: "progression"

instance FromJSON AnalysisPreset where
  parseJSON = \case
    String txt ->
      case presetFromText txt of
        Just preset -> pure preset
        Nothing ->
          fail $
            "Unknown preset \""
              <> T.unpack txt
              <> "\". Expected one of: "
              <> T.unpack (T.intercalate ", " presetNames)
    _ -> fail "Preset must be a string"

data PitchClassSpec
  = PitchClassByChromatic !Text
  | PitchClassByNumber !Int
  deriving (Show, Eq, Ord)

instance FromJSON PitchClassSpec where
  parseJSON = \case
    String txt -> pure $ PitchClassByChromatic txt
    Number n ->
      case Scientific.floatingOrInteger n of
        Right (value :: Integer) -> pure $ PitchClassByNumber (fromIntegral value)
        Left (_ :: Double) -> fail "Pitch-class numbers must be integers"
    Object obj -> do
      pitchName <- obj .: "pitch"
      pure $ PitchClassByChromatic pitchName
    _ -> fail "Pitch-class entries must be strings like \"C#\" or integers"

data AnalyzeResponse = AnalyzeResponse
  { responsePreset :: !Text,
    responseSteps :: ![HarmonicStepResponse]
  }
  deriving (Show, Generic)

instance ToJSON AnalyzeResponse where
  toJSON AnalyzeResponse {..} =
    object
      [ "preset" .= responsePreset,
        "steps" .= responseSteps
      ]

data HarmonicStepResponse = HarmonicStepResponse
  { hsIndex :: !Int,
    hsTonality :: !Int,
    hsKey :: !Text,
    hsWeight :: !Double,
    hsPitchClasses :: ![Int],
    hsPitchClassNames :: ![Text],
    hsScalePitchClasses :: ![Int],
    hsScalePitchClassNames :: ![Text],
    hsScaleDegreeLabels :: ![Text],
    hsScaleDeviationPitchClasses :: ![Int],
    hsScaleDeviationPitchClassNames :: ![Text],
    hsMode :: !Text,
    hsFunction :: !Text,
    hsDegree :: !Text,
    hsRomanNumeral :: !(Maybe Text)
  }
  deriving (Show, Generic)

instance ToJSON HarmonicStepResponse where
  toJSON HarmonicStepResponse {..} =
    object
      [ "index" .= hsIndex,
        "tonality" .= hsTonality,
        "key" .= hsKey,
        "weight" .= hsWeight,
        "pitchClasses" .= hsPitchClasses,
        "pitchClassNames" .= hsPitchClassNames,
        "scalePitchClasses" .= hsScalePitchClasses,
        "scalePitchClassNames" .= hsScalePitchClassNames,
        "scaleDegreeLabels" .= hsScaleDegreeLabels,
        "scaleDeviationPitchClasses" .= hsScaleDeviationPitchClasses,
        "scaleDeviationPitchClassNames" .= hsScaleDeviationPitchClassNames,
        "mode" .= hsMode,
        "function" .= hsFunction,
        "degree" .= hsDegree,
        "romanNumeral" .= hsRomanNumeral
      ]

data TuningNoteSpec
  = TuningNoteSpecText !Text !(Maybe Int)
  | TuningNoteSpecNumber !Int !(Maybe Int)
  deriving (Show, Eq, Ord, Generic)

instance ToJSON TuningNoteSpec where
  toJSON (TuningNoteSpecText t o) =
    object ["note" .= t, "octave" .= o]
  toJSON (TuningNoteSpecNumber n o) =
    object ["note" .= n, "octave" .= o]

instance FromJSON TuningNoteSpec where
  parseJSON = \case
    String txt -> pure $ TuningNoteSpecText txt Nothing
    Number n ->
      case Scientific.floatingOrInteger n of
        Right (value :: Integer) -> pure $ TuningNoteSpecNumber (fromIntegral value) Nothing
        Left (_ :: Double) -> fail "Tuning numeric values must be integers"
    Object obj -> do
      let fetch key = do
            candidate <- obj .:? key
            pure $
              case fmap T.strip candidate of
                Just txt | not (T.null txt) -> Just txt
                _ -> Nothing
          firstNonEmpty [] = pure Nothing
          firstNonEmpty (parser : rest) = do
            result <- parser
            case result of
              Just value -> pure (Just value)
              Nothing -> firstNonEmpty rest
      nameTxt <-
        firstNonEmpty
          [ fetch "name",
            fetch "pitchClass",
            fetch "note",
            fetch "pitch"
          ]
      case nameTxt of
        Nothing -> fail "Tuning entries must specify a pitch class name"
        Just baseName -> do
          octaveVal <- obj .:? "octave"
          pure $ TuningNoteSpecText baseName octaveVal
    _ -> fail "Tuning entries must be strings, numbers, or objects"

data VoiceLeadingRequest = VoiceLeadingRequest
  { vlTuning :: ![TuningNoteSpec],
    vlProgression :: ![[PitchClassSpec]],
    vlMaxCandidates :: !(Maybe Int),
    vlMaxPaths :: !(Maybe Int)
  }
  deriving (Show, Generic)

instance FromJSON VoiceLeadingRequest where
  parseJSON = withObject "VoiceLeadingRequest" $ \obj ->
    VoiceLeadingRequest
      <$> obj .: "tuning"
      <*> obj .: "progression"
      <*> obj .:? "maxCandidates"
      <*> obj .:? "maxPaths"

data VoiceLeadingResponse = VoiceLeadingResponse
  { vlTotalCost :: !Int,
    vlSteps :: ![VoiceLeadingStepResponse],
    vlCandidates :: ![VoiceLeadingCandidateResponse]
  }
  deriving (Show, Eq, Generic)

instance ToJSON VoiceLeadingResponse where
  toJSON VoiceLeadingResponse {..} =
    object
      [ "totalCost" .= vlTotalCost,
        "steps" .= vlSteps,
        "candidates" .= vlCandidates
      ]

data VoiceLeadingCandidateResponse = VoiceLeadingCandidateResponse
  { vlcIndex :: !Int,
    vlcTotalCost :: !Int,
    vlcSteps :: ![VoiceLeadingStepResponse]
  }
  deriving (Show, Eq, Generic)

instance ToJSON VoiceLeadingCandidateResponse where
  toJSON VoiceLeadingCandidateResponse {..} =
    object
      [ "index" .= vlcIndex,
        "totalCost" .= vlcTotalCost,
        "steps" .= vlcSteps
      ]

data VoiceLeadingStepResponse = VoiceLeadingStepResponse
  { vlsIndex :: !Int,
    vlsDifficulty :: !Int,
    vlsTransitionCost :: !Int,
    vlsPitchClasses :: ![Int],
    vlsPitchClassNames :: ![Text],
    vlsPositions :: ![StringPositionResponse]
  }
  deriving (Show, Eq, Generic)

instance ToJSON VoiceLeadingStepResponse where
  toJSON VoiceLeadingStepResponse {..} =
    object
      [ "index" .= vlsIndex,
        "difficulty" .= vlsDifficulty,
        "transitionCost" .= vlsTransitionCost,
        "pitchClasses" .= vlsPitchClasses,
        "pitchClassNames" .= vlsPitchClassNames,
        "positions" .= vlsPositions
      ]

data StringPositionResponse = StringPositionResponse
  { sprString :: !Int,
    sprFret :: !Int,
    sprFinger :: !(Maybe Text),
    sprPitchClass :: !Text,
    sprPitchClassNumber :: !Int,
    sprOctave :: !(Maybe Int),
    sprNoteName :: !Text
  }
  deriving (Show, Eq, Generic)

instance ToJSON StringPositionResponse where
  toJSON StringPositionResponse {..} =
    object
      [ "string" .= sprString,
        "fret" .= sprFret,
        "finger" .= sprFinger,
        "pitchClass" .= sprPitchClass,
        "pitchClassNumber" .= sprPitchClassNumber,
        "octave" .= sprOctave,
        "noteName" .= sprNoteName
      ]

data ScaleNotesRequest = ScaleNotesRequest
  { snrMode :: !Text,
    snrTonic :: !PitchClassSpec
  }
  deriving (Show, Generic)

instance FromJSON ScaleNotesRequest where
  parseJSON = withObject "ScaleNotesRequest" $ \obj ->
    ScaleNotesRequest
      <$> obj .: "mode"
      <*> obj .: "tonic"

data ScaleNotesResponse = ScaleNotesResponse
  { snsPitchClasses :: ![Int],
    snsPitchClassNames :: ![Text],
    snsDiffPitchClasses :: ![Int],
    snsDiffPitchClassNames :: ![Text]
  }
  deriving (Show, Generic)

instance ToJSON ScaleNotesResponse where
  toJSON ScaleNotesResponse {..} =
    object
      [ "pitchClasses" .= snsPitchClasses,
        "pitchClassNames" .= snsPitchClassNames,
        "diffPitchClasses" .= snsDiffPitchClasses,
        "diffPitchClassNames" .= snsDiffPitchClassNames
      ]

data FretboardNoteSetSpec = FretboardNoteSetSpec
  { fnsId :: !Text,
    fnsPitchClasses :: ![PitchClassSpec],
    fnsLabel :: !(Maybe Text),
    fnsMode :: !(Maybe Mode),
    fnsTonic :: !(Maybe PitchClassSpec)
  }
  deriving (Show, Generic)

instance FromJSON FretboardNoteSetSpec where
  parseJSON = withObject "FretboardNoteSetSpec" $ \obj -> do
    noteSetId <- obj .:? "id" .!= ""
    pitchClasses <- obj .: "pitchClasses"
    label <- obj .:? "label"
    modeText <- obj .:? "mode"
    modeValue <-
      case modeText of
        Nothing -> pure Nothing
        Just txt ->
          case modeFromText txt of
            Just m -> pure (Just m)
            Nothing ->
              fail $
                "Unrecognised mode \""
                  <> T.unpack txt
                  <> "\""
    tonicSpec <- obj .:? "tonic"
    let setId = if T.null (T.strip noteSetId) then "set" else T.strip noteSetId
    pure $ FretboardNoteSetSpec setId pitchClasses label modeValue tonicSpec

data FretboardOccurrencesRequest = FretboardOccurrencesRequest
  { forTuning :: ![TuningNoteSpec],
    forMaxFrets :: !(Maybe Int),
    forNoteSets :: ![FretboardNoteSetSpec]
  }
  deriving (Show, Generic)

instance FromJSON FretboardOccurrencesRequest where
  parseJSON = withObject "FretboardOccurrencesRequest" $ \obj ->
    FretboardOccurrencesRequest
      <$> obj .: "tuning"
      <*> obj .:? "maxFrets"
      <*> obj .: "noteSets"

data FretboardOccurrenceResponse = FretboardOccurrenceResponse
  { foString :: !Int,
    foFret :: !Int,
    foPitchClass :: !Int,
    foPitchClassName :: !Text,
    foOctave :: !(Maybe Int),
    foNoteName :: !Text
  }
  deriving (Show, Generic)

instance ToJSON FretboardOccurrenceResponse where
  toJSON FretboardOccurrenceResponse {..} =
    object
      [ "string" .= foString,
        "fret" .= foFret,
        "pitchClass" .= foPitchClass,
        "pitchClassName" .= foPitchClassName,
        "octave" .= foOctave,
        "noteName" .= foNoteName
      ]

data FretboardOccurrenceSetResponse = FretboardOccurrenceSetResponse
  { fosId :: !Text,
    fosLabel :: !(Maybe Text),
    fosPitchClasses :: ![Int],
    fosPitchClassNames :: ![Text],
    fosOccurrences :: ![FretboardOccurrenceResponse]
  }
  deriving (Show, Generic)

instance ToJSON FretboardOccurrenceSetResponse where
  toJSON FretboardOccurrenceSetResponse {..} =
    object
      [ "id" .= fosId,
        "label" .= fosLabel,
        "pitchClasses" .= fosPitchClasses,
        "pitchClassNames" .= fosPitchClassNames,
        "occurrences" .= fosOccurrences
      ]

data FretboardOccurrencesResponse = FretboardOccurrencesResponse
  { forResponseNoteSets :: ![FretboardOccurrenceSetResponse]
  }
  deriving (Show, Generic)

instance ToJSON FretboardOccurrencesResponse where
  toJSON FretboardOccurrencesResponse {..} =
    object
      [ "noteSets" .= forResponseNoteSets
      ]

data FretboardChordNamesRequest = FretboardChordNamesRequest
  { fcnrNoteSets :: ![FretboardNoteSetSpec]
  }
  deriving (Show, Generic)

instance FromJSON FretboardChordNamesRequest where
  parseJSON = withObject "FretboardChordNamesRequest" $ \obj ->
    FretboardChordNamesRequest
      <$> obj .: "noteSets"

data FretboardChordNameEntry = FretboardChordNameEntry
  { fcnId :: !Text,
    fcnPitchClasses :: ![Int],
    fcnName :: !(Maybe Text),
    fcnAliases :: ![Text]
  }
  deriving (Show, Generic)

instance ToJSON FretboardChordNameEntry where
  toJSON FretboardChordNameEntry {..} =
    object
      [ "id" .= fcnId,
        "pitchClasses" .= fcnPitchClasses,
        "name" .= fcnName,
        "aliases" .= fcnAliases
      ]

data FretboardChordNamesResponse = FretboardChordNamesResponse
  { fcnrChordNames :: ![FretboardChordNameEntry]
  }
  deriving (Show, Generic)

instance ToJSON FretboardChordNamesResponse where
  toJSON FretboardChordNamesResponse {..} =
    object
      [ "entries" .= fcnrChordNames
      ]

data OptimalTuningRequest = OptimalTuningRequest
  { otrPreset :: !AnalysisPreset,
    otrProgression :: ![[PitchClassSpec]],
    otrK :: !(Maybe Int),
    otrBaseTuning :: !(Maybe [TuningNoteSpec]),
    otrStackWeight :: !(Maybe Double),
    otrScaleWeight :: !(Maybe Double)
  }
  deriving (Show, Eq, Generic)

instance FromJSON OptimalTuningRequest where
  parseJSON = withObject "OptimalTuningRequest" $ \v ->
    OptimalTuningRequest
      <$> v .: "preset"
      <*> v .: "progression"
      <*> v .:? "k"
      <*> v .:? "baseTuning"
      <*> v .:? "stackWeight"
      <*> v .:? "scaleWeight"

data OptimalTuningResponse = OptimalTuningResponse
  { otrTuning :: ![TuningNoteSpec],
    otrFrettings :: ![VoiceLeadingStepResponse]
  }
  deriving (Show, Eq, Generic)

instance ToJSON OptimalTuningResponse where
  toJSON OptimalTuningResponse {..} =
    object
      [ "tuning" .= otrTuning,
        "frettings" .= otrFrettings
      ]

data TonnetzIntervalOptionResponse = TonnetzIntervalOptionResponse
  { tioId :: !Text,
    tioLabel :: !Text,
    tioSteps :: ![Int]
  }
  deriving (Show, Generic)

instance ToJSON TonnetzIntervalOptionResponse where
  toJSON TonnetzIntervalOptionResponse {..} =
    object
      [ "id" .= tioId,
        "label" .= tioLabel,
        "steps" .= tioSteps
      ]

data TonnetzStructureOptionsResponse = TonnetzStructureOptionsResponse
  { tsoId :: !Text,
    tsoLabel :: !Text,
    tsoIntervals :: ![TonnetzIntervalOptionResponse]
  }
  deriving (Show, Generic)

instance ToJSON TonnetzStructureOptionsResponse where
  toJSON TonnetzStructureOptionsResponse {..} =
    object
      [ "id" .= tsoId,
        "label" .= tsoLabel,
        "intervals" .= tsoIntervals
      ]

data TonnetzTilingOptionResponse = TonnetzTilingOptionResponse
  { ttoId :: !Text,
    ttoLabel :: !Text,
    -- | The ids of the structures that can be put on the tiling.
    ttoStructures :: ![Text],
    -- | Whether the tiling can be read at other scales.
    ttoLevels :: !Bool
  }
  deriving (Show, Generic)

instance ToJSON TonnetzTilingOptionResponse where
  toJSON TonnetzTilingOptionResponse {..} =
    object
      [ "id" .= ttoId,
        "label" .= ttoLabel,
        "structures" .= ttoStructures,
        "levels" .= ttoLevels
      ]

data TonnetzLevelOptionResponse = TonnetzLevelOptionResponse
  { tloValue :: !Int,
    tloLabel :: !Text
  }
  deriving (Show, Generic)

instance ToJSON TonnetzLevelOptionResponse where
  toJSON TonnetzLevelOptionResponse {..} =
    object
      [ "value" .= tloValue,
        "label" .= tloLabel
      ]

data TonnetzOptionsResponse = TonnetzOptionsResponse
  { torStructures :: ![TonnetzStructureOptionsResponse],
    torTilings :: ![TonnetzTilingOptionResponse],
    torLevels :: ![TonnetzLevelOptionResponse]
  }
  deriving (Show, Generic)

instance ToJSON TonnetzOptionsResponse where
  toJSON TonnetzOptionsResponse {..} =
    object
      [ "structures" .= torStructures,
        "tilings" .= torTilings,
        "levels" .= torLevels
      ]

data TonnetzTilingRequest = TonnetzTilingRequest
  { ttrStructure :: !Text,
    ttrInterval :: ![Int],
    ttrDegree :: !Text,
    ttrBaseMidi :: !(Maybe Int),
    ttrTiling :: !(Maybe Text),
    ttrLevel :: !(Maybe Int)
  }
  deriving (Show, Generic)

instance FromJSON TonnetzTilingRequest where
  parseJSON = withObject "TonnetzTilingRequest" $ \obj ->
    TonnetzTilingRequest
      <$> obj .: "structure"
      <*> obj .:? "interval" .!= []
      <*> obj .: "degree"
      <*> obj .:? "baseMidi"
      <*> obj .:? "tiling"
      <*> obj .:? "level"

data TonnetzChordLabel = TonnetzChordLabel
  { tclName :: !Text,
    tclAliases :: ![Text]
  }
  deriving (Show, Generic)

instance ToJSON TonnetzChordLabel where
  toJSON TonnetzChordLabel {..} =
    object
      [ "name" .= tclName,
        "aliases" .= tclAliases
      ]

data TonnetzVertexResponse = TonnetzVertexResponse
  { tvrCoordinate :: ![Int],
    tvrMidi :: !Int,
    -- | Cents the pitch lies above 'tvrMidi'; zero outside pure tuning.
    tvrCents :: !Double,
    -- | The pitch as a MIDI note number with a fraction: note plus cents.
    tvrPitch :: !Double,
    -- | In pure tuning, the ratio of the pitch to the base note.
    tvrRatio :: !(Maybe Text),
    -- | The note equal temperament gives the corner; 'tvrMidi' outside pure
    --   tuning.  It can lie outside 0 to 127.
    tvrTempered :: !Int,
    tvrPitchClass :: !Int,
    tvrPitchClassName :: !Text,
    tvrNoteName :: !Text,
    tvrOctave :: !Int,
    -- | What follows the note's letter in the corner's name: "m" at a minor
    --   triad, nothing elsewhere.
    tvrSuffix :: !Text,
    -- | What pressing the corner sounds, where corners are keys.
    tvrKey :: !(Maybe TonnetzPolygonResponse)
  }
  deriving (Show, Generic)

instance ToJSON TonnetzVertexResponse where
  toJSON TonnetzVertexResponse {..} =
    object
      [ "coordinate" .= tvrCoordinate,
        "midi" .= tvrMidi,
        "cents" .= tvrCents,
        "pitch" .= tvrPitch,
        "ratio" .= tvrRatio,
        "tempered" .= tvrTempered,
        "pitchClass" .= tvrPitchClass,
        "pitchClassName" .= tvrPitchClassName,
        "noteName" .= tvrNoteName,
        "octave" .= tvrOctave,
        "suffix" .= tvrSuffix,
        "key" .= tvrKey
      ]

data TonnetzPolygonResponse = TonnetzPolygonResponse
  { tprFaceVertices :: ![[Double]],
    tprVertexCoordinates :: ![[Int]],
    tprPitchClasses :: ![Int],
    tprMidiNotes :: ![Int],
    tprCents :: ![Double],
    -- | The corners' pitches as MIDI note numbers with fractions.
    tprPitches :: ![Double],
    -- | The notes equal temperament gives the corners.
    tprTempered :: ![Int],
    -- | Whether the notes above are the tile's own (the notes the chords at
    --   its corners share) and not one for each corner.
    tprOwnNotes :: !Bool,
    tprChord :: !(Maybe TonnetzChordLabel)
  }
  deriving (Show, Generic)

instance ToJSON TonnetzPolygonResponse where
  toJSON TonnetzPolygonResponse {..} =
    object
      [ "faceVertices" .= tprFaceVertices,
        "vertexCoordinates" .= tprVertexCoordinates,
        "pitchClasses" .= tprPitchClasses,
        "midiNotes" .= tprMidiNotes,
        "cents" .= tprCents,
        "pitches" .= tprPitches,
        "tempered" .= tprTempered,
        "ownNotes" .= tprOwnNotes,
        "chord" .= tprChord
      ]

data TonnetzTilingResponse = TonnetzTilingResponse
  { ttvStructure :: !Text,
    ttvInterval :: ![Int],
    ttvDegree :: !Text,
    ttvBaseMidi :: !Int,
    ttvTiling :: !Text,
    ttvLevel :: !Int,
    ttvVertices :: ![TonnetzVertexResponse],
    ttvPolygons :: ![TonnetzPolygonResponse]
  }
  deriving (Show, Generic)

instance ToJSON TonnetzTilingResponse where
  toJSON TonnetzTilingResponse {..} =
    object
      [ "structure" .= ttvStructure,
        "interval" .= ttvInterval,
        "degree" .= ttvDegree,
        "baseMidi" .= ttvBaseMidi,
        "tiling" .= ttvTiling,
        "level" .= ttvLevel,
        "vertices" .= ttvVertices,
        "polygons" .= ttvPolygons
      ]

defaultMaxVoiceCandidates :: Int
defaultMaxVoiceCandidates = 12

maxVoiceCandidatesCap :: Int
maxVoiceCandidatesCap = 50

clampVoiceCandidates :: Int -> Int
clampVoiceCandidates n = max 1 (min maxVoiceCandidatesCap n)

defaultMaxVoicePaths :: Int
defaultMaxVoicePaths = 4

maxVoicePathsCap :: Int
maxVoicePathsCap = 12

clampVoicePaths :: Int -> Int
clampVoicePaths n = max 1 (min maxVoicePathsCap n)

data MusicXmlSearchRequest = MusicXmlSearchRequest
  { mxsrComposer :: !(Maybe Text),
    mxsrTitle :: !(Maybe Text),
    mxsrLimit :: !(Maybe Int)
  }
  deriving (Show, Generic)

instance FromJSON MusicXmlSearchRequest where
  parseJSON = withObject "MusicXmlSearchRequest" $ \obj ->
    MusicXmlSearchRequest
      <$> obj .:? "composer"
      <*> obj .:? "title"
      <*> obj .:? "limit"

data MusicXmlSearchEntryResponse = MusicXmlSearchEntryResponse
  { mxseComposer :: !Text,
    mxseTitle :: !Text,
    mxseIdentifier :: !Text
  }
  deriving (Show, Generic)

instance ToJSON MusicXmlSearchEntryResponse where
  toJSON MusicXmlSearchEntryResponse {..} =
    object
      [ "composer" .= mxseComposer,
        "title" .= mxseTitle,
        "identifier" .= mxseIdentifier
      ]

data MusicXmlSearchResponse = MusicXmlSearchResponse
  { mxsrMatches :: ![MusicXmlSearchEntryResponse]
  }
  deriving (Show, Generic)

instance ToJSON MusicXmlSearchResponse where
  toJSON MusicXmlSearchResponse {..} =
    object
      [ "matches" .= mxsrMatches
      ]

data MusicXmlLookupRequest = MusicXmlLookupRequest
  { mxlrComposer :: !Text,
    mxlrTitle :: !Text,
    mxlrIncludeXml :: !(Maybe Bool)
  }
  deriving (Show, Generic)

instance FromJSON MusicXmlLookupRequest where
  parseJSON = withObject "MusicXmlLookupRequest" $ \obj ->
    MusicXmlLookupRequest
      <$> obj .: "composer"
      <*> obj .: "title"
      <*> obj .:? "includeXml"

data MusicXmlVoiceSummaryResponse = MusicXmlVoiceSummaryResponse
  { mxvsVoiceId :: !Text,
    mxvsLabel :: !Text,
    mxvsPartId :: !Text,
    mxvsPartName :: !Text,
    mxvsVoiceNumber :: !Text,
    mxvsNoteCount :: !Int,
    mxvsStart :: !Double,
    mxvsEnd :: !Double,
    mxvsDuration :: !Double,
    mxvsFirstMeasure :: !(Maybe Int),
    mxvsLastMeasure :: !(Maybe Int),
    mxvsLowestMidi :: !(Maybe Int),
    mxvsHighestMidi :: !(Maybe Int)
  }
  deriving (Show, Generic)

instance ToJSON MusicXmlVoiceSummaryResponse where
  toJSON MusicXmlVoiceSummaryResponse {..} =
    object
      [ "voiceId" .= mxvsVoiceId,
        "label" .= mxvsLabel,
        "partId" .= mxvsPartId,
        "partName" .= mxvsPartName,
        "voiceNumber" .= mxvsVoiceNumber,
        "noteCount" .= mxvsNoteCount,
        "start" .= mxvsStart,
        "end" .= mxvsEnd,
        "duration" .= mxvsDuration,
        "firstMeasure" .= mxvsFirstMeasure,
        "lastMeasure" .= mxvsLastMeasure,
        "lowestMidi" .= mxvsLowestMidi,
        "highestMidi" .= mxvsHighestMidi
      ]

data MusicXmlLookupResponse = MusicXmlLookupResponse
  { mxlrComposerOut :: !Text,
    mxlrTitleOut :: !Text,
    mxlrIdentifier :: !Text,
    mxlrMusicXml :: !(Maybe Text),
    mxlrVoices :: ![MusicXmlVoiceSummaryResponse],
    mxlrCatalogSize :: !Int
  }
  deriving (Show, Generic)

instance ToJSON MusicXmlLookupResponse where
  toJSON MusicXmlLookupResponse {..} =
    object
      [ "composer" .= mxlrComposerOut,
        "title" .= mxlrTitleOut,
        "identifier" .= mxlrIdentifier,
        "musicXml" .= mxlrMusicXml,
        "voices" .= mxlrVoices,
        "catalogSize" .= mxlrCatalogSize
      ]

data MusicXmlRenderRequest = MusicXmlRenderRequest
  { mxrrComposer :: !Text,
    mxrrTitle :: !Text,
    mxrrVoiceId :: !Text,
    mxrrStartSeconds :: !(Maybe Double),
    mxrrDurationSeconds :: !(Maybe Double),
    mxrrStartMeasure :: !(Maybe Int),
    mxrrEndMeasure :: !(Maybe Int),
    mxrrTranspose :: !(Maybe Int),
    mxrrTuning :: ![TuningNoteSpec],
    mxrrMaxFrets :: !(Maybe Int)
  }
  deriving (Show, Generic)

instance FromJSON MusicXmlRenderRequest where
  parseJSON = withObject "MusicXmlRenderRequest" $ \obj ->
    MusicXmlRenderRequest
      <$> obj .: "composer"
      <*> obj .: "title"
      <*> obj .: "voiceId"
      <*> obj .:? "start"
      <*> obj .:? "duration"
      <*> obj .:? "startMeasure"
      <*> obj .:? "endMeasure"
      <*> obj .:? "transpose"
      <*> obj .: "tuning"
      <*> obj .:? "maxFrets"

data MusicXmlWindowResponse = MusicXmlWindowResponse
  { mxwStart :: !Double,
    mxwEnd :: !Double,
    mxwDuration :: !Double
  }
  deriving (Show, Generic)

instance ToJSON MusicXmlWindowResponse where
  toJSON MusicXmlWindowResponse {..} =
    object
      [ "start" .= mxwStart,
        "end" .= mxwEnd,
        "duration" .= mxwDuration
      ]

data MusicXmlRenderedNoteResponse = MusicXmlRenderedNoteResponse
  { mxrnSequenceIndex :: !Int,
    mxrnAbsoluteIndex :: !Int,
    mxrnStart :: !Double,
    mxrnEnd :: !Double,
    mxrnDuration :: !Double,
    mxrnRelativeStart :: !Double,
    mxrnRelativeEnd :: !Double,
    mxrnRelativeDuration :: !Double,
    mxrnMeasure :: !Int,
    mxrnMidi :: !Int,
    mxrnPitchClass :: !Int,
    mxrnPitchClassName :: !Text,
    mxrnNoteName :: !Text,
    mxrnOctave :: !(Maybe Int),
    mxrnColor :: !Text
  }
  deriving (Show, Generic)

instance ToJSON MusicXmlRenderedNoteResponse where
  toJSON MusicXmlRenderedNoteResponse {..} =
    object
      [ "sequenceIndex" .= mxrnSequenceIndex,
        "absoluteIndex" .= mxrnAbsoluteIndex,
        "start" .= mxrnStart,
        "end" .= mxrnEnd,
        "duration" .= mxrnDuration,
        "relativeStart" .= mxrnRelativeStart,
        "relativeEnd" .= mxrnRelativeEnd,
        "relativeDuration" .= mxrnRelativeDuration,
        "measure" .= mxrnMeasure,
        "midi" .= mxrnMidi,
        "pitchClass" .= mxrnPitchClass,
        "pitchClassName" .= mxrnPitchClassName,
        "noteName" .= mxrnNoteName,
        "octave" .= mxrnOctave,
        "color" .= mxrnColor
      ]

data MusicXmlRenderResponse = MusicXmlRenderResponse
  { mxrrComposerOut :: !Text,
    mxrrTitleOut :: !Text,
    mxrrIdentifier :: !Text,
    mxrrVoiceIdOut :: !Text,
    mxrrVoiceLabel :: !Text,
    mxrrWindow :: !MusicXmlWindowResponse,
    mxrrNotes :: ![MusicXmlRenderedNoteResponse],
    mxrrPitchClasses :: ![Int],
    mxrrPitchClassNames :: ![Text],
    mxrrOccurrences :: ![FretboardOccurrenceResponse],
    mxrrFirstMeasure :: !(Maybe Int),
    mxrrLastMeasure :: !(Maybe Int)
  }
  deriving (Show, Generic)

instance ToJSON MusicXmlRenderResponse where
  toJSON MusicXmlRenderResponse {..} =
    object
      [ "composer" .= mxrrComposerOut,
        "title" .= mxrrTitleOut,
        "identifier" .= mxrrIdentifier,
        "voiceId" .= mxrrVoiceIdOut,
        "voiceLabel" .= mxrrVoiceLabel,
        "window" .= mxrrWindow,
        "notes" .= mxrrNotes,
        "pitchClasses" .= mxrrPitchClasses,
        "pitchClassNames" .= mxrrPitchClassNames,
        "occurrences" .= mxrrOccurrences,
        "firstMeasure" .= mxrrFirstMeasure,
        "lastMeasure" .= mxrrLastMeasure
      ]

parsePitchClassSet :: [PitchClassSpec] -> Either String (Set.Set (Mod 12))
parsePitchClassSet specs = do
  mods <- traverse pitchClassSpecToMod specs
  pure (Set.fromList mods)

pitchClassSpecToMod :: PitchClassSpec -> Either String (Mod 12)
pitchClassSpecToMod = \case
  PitchClassByChromatic name ->
    case parseNoteWithOctave name of
      Right (chrom, _) -> Right (toLocalInterpretation chrom)
      Left _ ->
        case chromaticFromText name of
          Just chrom -> Right (toLocalInterpretation chrom)
          Nothing ->
            Left $
              "Unrecognised pitch-class name \""
                <> T.unpack name
                <> "\". Expected one of: "
                <> T.unpack (T.intercalate ", " (Map.keys chromaticNameMap))
  PitchClassByNumber n ->
    Right (fromIntegral (n `mod` 12))

pitchClassSpecToChromatic :: PitchClassSpec -> Either String Chromatic
pitchClassSpecToChromatic =
  fmap (toLocalInterpretation :: Mod 12 -> Chromatic) . pitchClassSpecToMod

presetToText :: AnalysisPreset -> Text
presetToText = \case
  MajorMinorTSD -> "MajorMinorTSD"
  MajorMinorDiatonic -> "MajorMinorDiatonic"
  ModalTSD -> "ModalTSD"
  ModalDiatonic -> "ModalDiatonic"

presetFromText :: Text -> Maybe AnalysisPreset
presetFromText txt =
  Map.lookup (normalizeName txt) presetNameMap

presetNames :: [Text]
presetNames = fmap presetToText [minBound .. maxBound]

presetNameMap :: Map.Map Text AnalysisPreset
presetNameMap =
  Map.fromList
    [ (normalizeName "MajorMinorTSD", MajorMinorTSD),
      (normalizeName "MajorMinorDiatonic", MajorMinorDiatonic),
      (normalizeName "ModalTSD", ModalTSD),
      (normalizeName "ModalDiatonic", ModalDiatonic)
    ]

chromaticFromText :: Text -> Maybe Chromatic
chromaticFromText txt =
  Map.lookup (normalizeName txt) chromaticNameMap

chromaticNameMap :: Map.Map Text Chromatic
chromaticNameMap =
  Map.fromList
    [ ("C", C),
      ("B#", C),
      ("C#", Cs),
      ("CS", Cs),
      ("DB", Cs),
      ("D", D),
      ("D#", Eb),
      ("DS", Eb),
      ("EB", Eb),
      ("E", E),
      ("FB", E),
      ("E#", F),
      ("F", F),
      ("F#", Fs),
      ("FS", Fs),
      ("GB", Fs),
      ("G", G),
      ("G#", Gs),
      ("GS", Gs),
      ("AB", Gs),
      ("A", A),
      ("A#", Bb),
      ("AS", Bb),
      ("BB", Bb),
      ("B", B),
      ("CB", B)
    ]

parseNoteWithOctave :: Text -> Either String (Chromatic, Maybe Int)
parseNoteWithOctave rawTxt =
  let trimmed = T.strip rawTxt
      (namePart, octavePart) = T.span (\c -> not (isDigit c) && c /= '-') trimmed
      noteName = T.strip namePart
      octaveText = T.strip octavePart
   in case chromaticFromText noteName of
        Nothing ->
          Left $
            "Unrecognised pitch-class name \""
              <> T.unpack noteName
              <> "\""
        Just chrom ->
          if T.null octaveText
            then Right (chrom, Nothing)
            else case readMaybe (T.unpack octaveText) of
              Just octaveVal -> Right (chrom, Just octaveVal)
              Nothing ->
                Left $
                  "Invalid octave value in \""
                    <> T.unpack rawTxt
                    <> "\""

tuningNoteSpecToChromatic :: TuningNoteSpec -> Either String (Chromatic, Maybe Int)
tuningNoteSpecToChromatic = \case
  TuningNoteSpecText nameMbOctave maybeOctave -> do
    (chrom, detectedOctave) <- parseNoteWithOctave nameMbOctave
    pure (chrom, maybeOctave <|> detectedOctave)
  TuningNoteSpecNumber val maybeOctave ->
    let idx = (val `mod` 12 + 12) `mod` 12
        chrom = toEnum idx :: Chromatic
     in pure (chrom, maybeOctave)

pitchClassName :: Mod 12 -> Text
pitchClassName n =
  T.pack . show $ (toLocalInterpretation n :: Chromatic)

modeToText :: Mode -> Text
modeToText = \case
  Ionian -> "Ionian"
  Dorian -> "Dorian"
  Phrygian -> "Phrygian"
  Lydian -> "Lydian"
  Mixolydian -> "Mixolydian"
  Aeolian -> "Aeolian"
  Locrian -> "Locrian"

functionToText :: Function -> Text
functionToText = \case
  Tonic -> "Tonic"
  Supertonic -> "Supertonic"
  Mediant -> "Mediant"
  Subdominant -> "Subdominant"
  Dominant -> "Dominant"
  Submediant -> "Submediant"
  LeadingTone -> "LeadingTone"

degreeToText :: Degree -> Text
degreeToText = T.pack . show

keyDescription :: Mode -> Mod 12 -> Text
keyDescription mode tonic =
  let tonicName = pitchClassName tonic
   in case mode of
        Ionian -> tonicName <> " major"
        Aeolian -> tonicName <> " minor"
        _ -> tonicName <> " " <> modeToText mode

modeFromText :: Text -> Maybe Mode
modeFromText txt = Map.lookup (normalizeName txt) modeNameMap

data NoteLetter
  = LetterC
  | LetterD
  | LetterE
  | LetterF
  | LetterG
  | LetterA
  | LetterB
  deriving (Eq, Ord, Show)

nextLetter :: NoteLetter -> NoteLetter
nextLetter = \case
  LetterC -> LetterD
  LetterD -> LetterE
  LetterE -> LetterF
  LetterF -> LetterG
  LetterG -> LetterA
  LetterA -> LetterB
  LetterB -> LetterC

chromaticToLetter :: Chromatic -> NoteLetter
chromaticToLetter = \case
  C -> LetterC
  Cs -> LetterC
  D -> LetterD
  Eb -> LetterE
  E -> LetterE
  F -> LetterF
  Fs -> LetterF
  G -> LetterG
  Gs -> LetterG
  A -> LetterA
  Bb -> LetterB
  B -> LetterB

letterText :: NoteLetter -> Text
letterText = \case
  LetterC -> "C"
  LetterD -> "D"
  LetterE -> "E"
  LetterF -> "F"
  LetterG -> "G"
  LetterA -> "A"
  LetterB -> "B"

letterBasePitch :: NoteLetter -> Int
letterBasePitch = \case
  LetterC -> 0
  LetterD -> 2
  LetterE -> 4
  LetterF -> 5
  LetterG -> 7
  LetterA -> 9
  LetterB -> 11

accidentalSuffix :: Int -> Text
accidentalSuffix diff
  | diff == 0 = ""
  | diff <= 6 = T.replicate diff (T.singleton 's')
  | otherwise = T.replicate (12 - diff) (T.singleton 'b')

spellScaleDegrees :: Chromatic -> [Mod 12] -> [Text]
spellScaleDegrees tonic degrees =
  zipWith spell letters degrees
  where
    letters = take (length degrees) (iterate nextLetter (chromaticToLetter tonic))
    spell letter tone =
      let target = fromIntegral (unMod tone)
          base = letterBasePitch letter
          diff = (target - base) `mod` 12
       in letterText letter <> accidentalSuffix diff

degreeBaseLabels :: [Text]
degreeBaseLabels = ["1", "2", "3", "4", "5", "6", "7"]

degreeLabelsForScale :: [Mod 12] -> [Mod 12] -> [Text]
degreeLabelsForScale degrees ionianDegrees =
  zipWith3 degreeLabel [0 :: Int ..] degrees ionianDegrees
  where
    degreeLabel idx tone ion =
      let base = degreeBaseLabels !! (idx `mod` length degreeBaseLabels)
          diff = semitoneDifference tone ion
       in labelForDifference (idx `mod` length degreeBaseLabels) base diff

semitoneDifference :: Mod 12 -> Mod 12 -> Int
semitoneDifference tone ion =
  let toneInt = fromIntegral (unMod tone) :: Int
      ionInt = fromIntegral (unMod ion) :: Int
      diff = (toneInt - ionInt) `mod` 12
   in if diff > 6 then diff - 12 else diff

labelForDifference :: Int -> Text -> Int -> Text
labelForDifference idx base diff
  | diff == 0 = base
  | diff == -1 =
      case idx of
        2 -> "min3"
        5 -> "min6"
        6 -> "min7"
        4 -> "dim5"
        _ -> T.cons 'b' base
  | diff == 1 =
      case idx of
        3 -> "aug4"
        _ -> T.cons '#' base
  | diff < 0 =
      T.replicate (abs diff) (T.singleton 'b') <> base
  | otherwise =
      T.replicate diff (T.singleton '#') <> base

modeNameMap :: Map.Map Text Mode
modeNameMap =
  Map.fromList
    [ (normalizeName "Ionian", Ionian),
      (normalizeName "Major", Ionian),
      (normalizeName "Dorian", Dorian),
      (normalizeName "Phrygian", Phrygian),
      (normalizeName "Lydian", Lydian),
      (normalizeName "Mixolydian", Mixolydian),
      (normalizeName "Aeolian", Aeolian),
      (normalizeName "Minor", Aeolian),
      (normalizeName "Locrian", Locrian)
    ]

normalizePitchClassInt :: Int -> Int
normalizePitchClassInt n =
  let r = n `mod` 12
   in if r < 0 then r + 12 else r

formatChromaticWithOctave :: Chromatic -> Maybe Int -> Text
formatChromaticWithOctave chrom maybeOctave =
  let base = T.pack (show chrom)
   in maybe base (\oct -> base <> T.pack (show oct)) maybeOctave

clampMidi :: Int -> Int
clampMidi n = max 0 (min 127 n)

normalizeName :: Text -> Text
normalizeName = T.toUpper . T.filter (not . isSpace)
