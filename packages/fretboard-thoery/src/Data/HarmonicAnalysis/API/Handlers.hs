{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Data.HarmonicAnalysis.API.Handlers
  ( ApiErrorKind (..),
    ApiError (..),
    ServerContext (..),
    defaultCatalogPath,
    bundleGeometryFileName,
    bundleCatalogFileName,
    loadServerContext,
    loadServerContextFromPaths,
    apiErrorValue,
    handleAnalyze,
    handleVoiceLeading,
    handleScaleNotes,
    handleFretboardOccurrences,
    handleFretboardChordNames,
    handleOptimalTuning,
    handleTonnetzOptions,
    handleTonnetzTiling,
    handleTonnetzRecordingRender,
    handleTonnetzSequencerCompile,
    handleTonnetzSequencerApplyOperation,
    handleMusicXmlSearch,
    handleMusicXmlLookup,
    handleMusicXmlRender,
  )
where

import Chord.Names (ChordName (..), chordNameFromPitchClasses)
import Control.Applicative ((<|>))
import Control.DeepSeq (force)
import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Except
  ( ExceptT,
    MonadError (throwError),
    runExceptT,
  )
import Data.Aeson (Value, object, (.=))
import qualified Data.Map.Strict as Map
import Data.List (foldl', sortOn, zipWith3)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.HarmonicAnalysis
  ( AnalysisPreset (..),
    analyzeAnnotated,
  )
import Data.HarmonicAnalysis.API.Types
import Data.HarmonicAnalysis.Playback
  ( PlaybackRequest,
    RenderedPlayback,
    playbackErrorMessage,
    renderPlayback,
  )
import Data.HarmonicAnalysis.Types
  ( AnnotatedHarmonicPath (..),
    FunctionalHarmonyAnnotation (..),
    HarmonicStep (..),
    Mode (..),
    RMPoint (..),
    modePitchClasses,
    modeScaleWithRoot,
  )
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.MusicXML.Catalog
  ( CatalogEntry (..),
    CatalogSearchParams (..),
    MusicCatalog,
    catalogSize,
    loadCatalog,
    lookupPiece,
    searchCatalog,
  )
import Data.MusicXML.Parse
  ( MusicXmlError (..),
    ParsedMusicXml (..),
    VoiceData (..),
    VoiceNote (..),
    VoiceSummary (..),
    noteEnd,
    parseMusicXml,
  )
import Data.MusicXML.Viridis (viridisColor)
import Data.Mod (Mod, unMod)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Tonnetz.AmmannBeekner
  ( PolygonSummary (..),
    TonnetzComputation (..),
    VertexNote (..),
    computeDiatonicTilingWith,
    computePureTiling,
    computeSharpsTilingWith,
    computeTilingWith,
  )
import Data.Tonnetz.Generalized
  ( IntervalInterpretation (..),
    computeGeneralizedTiling,
  )
import Data.Tonnetz.Geometry
  ( TonnetzCoordinate (..),
    TonnetzFace (..),
    TonnetzPoint (..),
    loadAmmannBeeknerGeometry,
    loadAmmannBeeknerGeometryFromPath,
  )
import Data.Tonnetz.Sequencer
  ( TonnetzSequencerApplyRequest,
    TonnetzSequencerResponse,
    TonnetzSequencerState,
    applySequencerOperation,
    compileSequencer,
  )
import Data.Tonnetz.Boards
  ( Board (..),
    allBoards,
    boardFromText,
    boardHasLevels,
    boardId,
    boardLabel,
    boardStructures,
    defaultBoard,
  )
import Data.Tonnetz.Honeycomb (computeHoneycomb)
import Data.Tonnetz.SeventhChords (computeSevenths)
import Data.Tonnetz.Tilings
  ( allLevels,
    levelChoice,
    levelLabel,
    levelLimit,
    levelMap,
    tilingFaces,
  )
import Data.Tonnetz.Tuning (pureChoice)
import Tonnetz.Walk (composeMap)
import Data.Tonnetz.Structures
  ( TonnetzStructure (..),
    allStructures,
    intervalOptionLabel,
    intervalOptions,
    sharpsAxisLimit,
    structureFromText,
    structureToText,
  )
import Finger (Finger)
import Fretboard
  ( Fretboard (..),
    FretboardNoteOccurrence (..),
    Fretting (..),
    KnownGuitarTunings (Standard),
    chromaticsFromFretting,
    frettingDistance,
    knownTuning,
    occurrencesForPitchClasses,
    optimizeFrettingPaths,
    scoreDifficulty,
  )
import Fretboard.AutomaticTuning
  ( defaultTuningWeightConfig,
    findOptimalTuningAndFrettings,
    twcScaleWeight,
    twcStackWeight,
  )
import Modulation
  ( Chromatic,
    toLocalInterpretation,
    transposeChromatic,
    transposition,
  )
import System.Directory (doesFileExist)
import Text.Read (readMaybe)

data ApiErrorKind
  = ApiBadRequest
  | ApiInternalError
  deriving (Eq, Show)

data ApiError = ApiError
  { aeKind :: !ApiErrorKind,
    aeMessage :: !Text
  }
  deriving (Eq, Show)

data ServerContext = ServerContext
  { scGeometry :: ![TonnetzFace],
    scCatalog :: !(Maybe MusicCatalog)
  }

type EndpointM = ExceptT ApiError IO

defaultCatalogPath :: FilePath
defaultCatalogPath = "build/music21_corpus_catalog.json"

bundleGeometryFileName :: FilePath
bundleGeometryFileName = "ammann-beekner-geometry.json"

bundleCatalogFileName :: FilePath
bundleCatalogFileName = "music21_corpus_catalog.json"

loadServerContext ::
  Maybe FilePath ->
  IO (Either Text (ServerContext, [Text]))
loadServerContext maybeCatalogPath = do
  geometryResult <- loadAmmannBeeknerGeometry
  case geometryResult of
    Left err ->
      pure (Left ("Failed to load Ammann-Beekner geometry: " <> T.pack err))
    Right geometryFaces ->
      finalizeContext geometryFaces (Just (fromMaybe defaultCatalogPath maybeCatalogPath))
  where
    finalizeContext geometryFaces maybeCatalogArg = do
      (catalog, warnings) <- loadOptionalCatalog maybeCatalogArg
      pure
        ( Right
            ( ServerContext
                { scGeometry = geometryFaces,
                  scCatalog = catalog
                },
              warnings
            )
        )

loadServerContextFromPaths ::
  FilePath ->
  Maybe FilePath ->
  IO (Either Text (ServerContext, [Text]))
loadServerContextFromPaths geometryPath maybeCatalogPath = do
  geometryResult <- loadAmmannBeeknerGeometryFromPath geometryPath
  case geometryResult of
    Left err ->
      pure (Left ("Failed to load Ammann-Beekner geometry: " <> T.pack err))
    Right geometryFaces -> do
      (catalog, warnings) <- loadOptionalCatalog maybeCatalogPath
      pure
        ( Right
            ( ServerContext
                { scGeometry = geometryFaces,
                  scCatalog = catalog
                },
              warnings
            )
        )

apiErrorValue :: ApiError -> Value
apiErrorValue ApiError {..} =
  object
    [ "error" .= aeMessage,
      "kind" .= case aeKind of
        ApiBadRequest -> ("bad-request" :: Text)
        ApiInternalError -> "internal-error"
    ]

badRequestE :: Text -> EndpointM a
badRequestE msg =
  throwError ApiError {aeKind = ApiBadRequest, aeMessage = msg}

internalErrorE :: Text -> EndpointM a
internalErrorE msg =
  throwError ApiError {aeKind = ApiInternalError, aeMessage = msg}

fromEitherBadRequest :: Either String a -> EndpointM a
fromEitherBadRequest =
  either (badRequestE . T.pack) pure

loadOptionalCatalog :: Maybe FilePath -> IO (Maybe MusicCatalog, [Text])
loadOptionalCatalog Nothing = pure (Nothing, [])
loadOptionalCatalog (Just path) = do
  exists <- doesFileExist path
  if not exists
    then
      pure
        ( Nothing,
          [ "music21 catalog not found at "
              <> T.pack path
              <> "; MusicXML endpoints will remain unavailable."
          ]
        )
    else do
      result <- loadCatalog path
      case result of
        Left err ->
          pure
            ( Nothing,
              [ "Failed to load music21 catalog from "
                  <> T.pack path
                  <> ": "
                  <> T.pack err
              ]
            )
        Right catalog -> pure (Just catalog, [])

handleAnalyze :: AnalyzeRequest -> IO (Either ApiError AnalyzeResponse)
handleAnalyze request = runExceptT $ do
  when (null (requestProgression request)) $
    badRequestE "Progression must contain at least one pitch-class set"
  progression <- traverse parsePitchClassSet (requestProgression request) & fromEitherBadRequest
  let preset = fromMaybe ModalDiatonic (requestPreset request)
  resultOrErr <-
    liftIO $
      try @SomeException $
        evaluate . force $
          analyzeAnnotated preset progression
  case resultOrErr of
    Left err ->
      internalErrorE (T.pack (displayException err))
    Right annotated ->
      pure (buildResponse preset annotated)

handleVoiceLeading :: VoiceLeadingRequest -> IO (Either ApiError VoiceLeadingResponse)
handleVoiceLeading request = runExceptT $ do
  when (null (vlTuning request)) $
    badRequestE "Tuning must contain at least one pitch-class"
  when (null (vlProgression request)) $
    badRequestE "Progression must contain at least one pitch-class set"
  tuningInfo <- traverse tuningNoteSpecToChromatic (vlTuning request) & fromEitherBadRequest
  progressionMods <- traverse parsePitchClassSet (vlProgression request) & fromEitherBadRequest
  let tuningChromatics = fmap fst tuningInfo
      tuningOctaves = fmap snd tuningInfo
      fretboard =
        Fretboard
          { numStrings = length tuningChromatics,
            tuning = tuningChromatics
          }
      chordSets = fmap modsToChromatics progressionMods
      candidateCount =
        clampVoiceCandidates $
          fromMaybe defaultMaxVoiceCandidates (vlMaxCandidates request)
      pathLimit =
        clampVoicePaths $
          fromMaybe defaultMaxVoicePaths (vlMaxPaths request)
      frettingPaths =
        optimizeFrettingPaths candidateCount pathLimit fretboard chordSets
  case NE.nonEmpty frettingPaths of
    Nothing ->
      badRequestE "No valid frettings found for the supplied tuning and chords"
    Just nonEmptyPaths ->
      pure (buildVoiceLeadingResponse fretboard tuningOctaves nonEmptyPaths)

handleScaleNotes :: ScaleNotesRequest -> IO (Either ApiError ScaleNotesResponse)
handleScaleNotes request = runExceptT $ do
  mode <-
    maybe (badRequestE "Unrecognised mode") pure $
      modeFromText (snrMode request)
  tonicChromatic <- fromEitherBadRequest (pitchClassSpecToChromatic (snrTonic request))
  let tonicMod = toLocalInterpretation tonicChromatic :: Mod 12
      scaleClasses = modePitchClasses mode tonicMod
      scaleNames = spellScaleDegrees tonicChromatic scaleClasses
      ionianClasses = modePitchClasses Ionian tonicMod
      diffPairs =
        [ (tone, name)
          | ((tone, name), ionianTone) <- zip (zip scaleClasses scaleNames) ionianClasses,
            tone /= ionianTone
        ]
      diffClasses = fmap fst diffPairs
      diffNames = fmap snd diffPairs
  pure
    ScaleNotesResponse
      { snsPitchClasses = fmap (fromIntegral . unMod) scaleClasses,
        snsPitchClassNames = scaleNames,
        snsDiffPitchClasses = fmap (fromIntegral . unMod) diffClasses,
        snsDiffPitchClassNames = diffNames
      }

handleFretboardOccurrences ::
  FretboardOccurrencesRequest ->
  IO (Either ApiError FretboardOccurrencesResponse)
handleFretboardOccurrences request = runExceptT $ do
  when (null (forTuning request)) $
    badRequestE "Tuning must contain at least one string"
  when (null (forNoteSets request)) $
    badRequestE "noteSets must contain at least one entry"
  tuningInfo <- traverse tuningNoteSpecToChromatic (forTuning request) & fromEitherBadRequest
  let (tuningChromatics, tuningOctaves) = unzip tuningInfo
      fretboard = Fretboard (length tuningChromatics) tuningChromatics
      maxFrets = clampFrets (fromMaybe defaultFretboardFrets (forMaxFrets request))
  occurrenceSets <-
    traverse (buildNoteSet fretboard tuningOctaves maxFrets) (forNoteSets request)
  pure FretboardOccurrencesResponse {forResponseNoteSets = occurrenceSets}
  where
    defaultFretboardFrets = 12

    clampFrets n
      | n < 0 = 0
      | otherwise = n

    buildNoteSet ::
      Fretboard ->
      [Maybe Int] ->
      Int ->
      FretboardNoteSetSpec ->
      EndpointM FretboardOccurrenceSetResponse
    buildNoteSet fretboard tuningOctaves maxFrets FretboardNoteSetSpec {..} = do
      pitchChromatics <- traverse pitchClassSpecToChromatic fnsPitchClasses & fromEitherBadRequest
      tonicChromatic <-
        case fnsTonic of
          Nothing -> pure Nothing
          Just tonicSpec ->
            fmap Just (fromEitherBadRequest (pitchClassSpecToChromatic tonicSpec))
      let tonicMod = fmap (toLocalInterpretation :: Chromatic -> Mod 12) tonicChromatic
          spelledMapping =
            case (tonicChromatic, tonicMod, fnsMode) of
              (Just tonicChrom, Just tonicPc, Just mode) ->
                let degrees = modePitchClasses mode tonicPc
                    names = spellScaleDegrees tonicChrom degrees
                 in Just (Map.fromList (zip (fmap (fromIntegral . unMod) degrees) names))
              _ -> Nothing
          spelledMap = fromMaybe Map.empty spelledMapping
          uniqueChromatics = Set.toList (Set.fromList pitchChromatics)
          chromaticSet = Set.fromList uniqueChromatics
          occurrences =
            occurrencesForPitchClasses fretboard maxFrets tuningOctaves chromaticSet
          sortedPitchClasses = sortOn unMod $ fmap toLocalInterpretation uniqueChromatics
          pitchClassInts = fmap (fromIntegral . unMod) sortedPitchClasses
          pitchClassNames =
            fmap
              ( \pc ->
                  let key = fromIntegral (unMod pc)
                   in Map.findWithDefault (pitchClassName pc) key spelledMap
              )
              sortedPitchClasses
          occurrenceResponses = fmap (occurrenceToResponse spelledMap) occurrences
      pure
        FretboardOccurrenceSetResponse
          { fosId = fnsId,
            fosLabel = fnsLabel,
            fosPitchClasses = pitchClassInts,
            fosPitchClassNames = pitchClassNames,
            fosOccurrences = occurrenceResponses
          }

    occurrenceToResponse ::
      Map Int Text ->
      FretboardNoteOccurrence ->
      FretboardOccurrenceResponse
    occurrenceToResponse spelledMap' FretboardNoteOccurrence {..} =
      let pitchClassNameText =
            let pcInt = fromIntegral (unMod fnoPitchClass)
                defaultName = pitchClassName (toLocalInterpretation fnoChromatic :: Mod 12)
             in Map.findWithDefault defaultName pcInt spelledMap'
          noteLabel =
            maybe
              pitchClassNameText
              (\oct -> pitchClassNameText <> T.pack (show oct))
              fnoOctave
       in FretboardOccurrenceResponse
            { foString = fnoString,
              foFret = fnoFret,
              foPitchClass = fromIntegral (unMod fnoPitchClass),
              foPitchClassName = pitchClassNameText,
              foOctave = fnoOctave,
              foNoteName = noteLabel
            }

handleFretboardChordNames ::
  FretboardChordNamesRequest ->
  IO (Either ApiError FretboardChordNamesResponse)
handleFretboardChordNames request = runExceptT $ do
  when (null (fcnrNoteSets request)) $
    badRequestE "noteSets must contain at least one entry"
  chordEntries <- traverse resolveName (fcnrNoteSets request)
  pure FretboardChordNamesResponse {fcnrChordNames = chordEntries}
  where
    resolveName :: FretboardNoteSetSpec -> EndpointM FretboardChordNameEntry
    resolveName FretboardNoteSetSpec {..} = do
      pitchChromatics <- traverse pitchClassSpecToChromatic fnsPitchClasses & fromEitherBadRequest
      let uniqueChromatics = Set.toList (Set.fromList pitchChromatics)
          sortedPitchClasses =
            sortOn
              unMod
              (fmap (toLocalInterpretation :: Chromatic -> Mod 12) uniqueChromatics)
          pitchClassInts = fmap (fromIntegral . unMod) sortedPitchClasses
          nameInfo = chordNameFromPitchClasses pitchClassInts
          (nameText, aliasTexts) =
            case nameInfo of
              Just (ChordName primary aliases) ->
                (Just (T.pack primary), fmap T.pack aliases)
              Nothing -> (Nothing, [])
      pure
        FretboardChordNameEntry
          { fcnId = fnsId,
            fcnPitchClasses = pitchClassInts,
            fcnName = nameText,
            fcnAliases = aliasTexts
          }

handleOptimalTuning ::
  OptimalTuningRequest ->
  IO (Either ApiError OptimalTuningResponse)
handleOptimalTuning request = runExceptT $ do
  progressionPitchClasses <-
    traverse parsePitchClassSet (otrProgression request) & fromEitherBadRequest
  baseFretboard <-
    case otrBaseTuning request of
      Nothing -> pure (knownTuning Standard)
      Just specs -> do
        let parsed = traverse tuningNoteSpecToChromatic specs
        chroms <- fromEitherBadRequest parsed
        when (null chroms) $
          badRequestE "Tuning must contain at least one string"
        pure
          Fretboard
            { numStrings = length chroms,
              tuning = map fst chroms
            }
  let annotatedPath = analyzeAnnotated (otrPreset request) progressionPitchClasses
      steps = getAnnotatedSteps annotatedPath
      k = fromMaybe 5 (otrK request)
      defaultWeights = defaultTuningWeightConfig
      rawStack = fromMaybe (twcStackWeight defaultWeights) (otrStackWeight request)
      rawScale = fromMaybe (twcScaleWeight defaultWeights) (otrScaleWeight request)
      sanitizedStack = max 0 rawStack
      sanitizedScale = max 0 rawScale
      totalWeight = sanitizedStack + sanitizedScale
      (stackWeight, scaleWeight) =
        if totalWeight > 0
          then (sanitizedStack / totalWeight, sanitizedScale / totalWeight)
          else (twcStackWeight defaultWeights, twcScaleWeight defaultWeights)
      weightConfig =
        defaultWeights
          { twcStackWeight = stackWeight,
            twcScaleWeight = scaleWeight
          }
      (optimalFretboard, frettings) = findOptimalTuningAndFrettings k weightConfig baseFretboard steps
      tuningSpecs =
        zipWith
          ( \chromatic stringIdx ->
              let standardOctaves = [2, 2, 3, 3, 3, 4]
                  octave =
                    if stringIdx < length standardOctaves
                      then standardOctaves !! stringIdx
                      else 0
                  letter = chromaticToLetter chromatic
                  base = letterBasePitch letter
                  target = fromEnum chromatic
                  diff = (target - base) `mod` 12
               in TuningNoteSpecText
                    (letterText letter <> accidentalSuffix diff)
                    (Just octave)
          )
          (tuning optimalFretboard)
          [0 ..]
      voiceLeadingResponse = buildVoiceLeadingResponse optimalFretboard [] (frettings :| [])
  pure
    OptimalTuningResponse
      { otrTuning = tuningSpecs,
        otrFrettings = vlSteps voiceLeadingResponse
      }

handleTonnetzOptions :: IO (Either ApiError TonnetzOptionsResponse)
handleTonnetzOptions =
  pure . Right $
    TonnetzOptionsResponse
      { torStructures = fmap buildStructure allStructures,
        torTilings =
          [ TonnetzTilingOptionResponse
              { ttoId = boardId board,
                ttoLabel = boardLabel board,
                ttoStructures = fmap structureId (boardStructures board),
                ttoLevels = boardHasLevels board
              }
            | board <- allBoards
          ],
        torLevels =
          [TonnetzLevelOptionResponse level (levelLabel level) | level <- allLevels]
      }
  where
    structureId = T.toLower . structureToText
    buildStructure structure =
      TonnetzStructureOptionsResponse
        { tsoId = structureId structure,
          tsoLabel = structureToText structure,
          tsoIntervals = fmap (buildInterval structure) (intervalOptions structure)
        }
    buildInterval structure ints =
      let stepLabel = T.intercalate "-" (fmap (T.pack . show) ints)
          optionId = T.intercalate ":" [structureId structure, stepLabel]
       in TonnetzIntervalOptionResponse
            { tioId = optionId,
              tioLabel = intervalOptionLabel structure ints,
              tioSteps = ints
            }

handleTonnetzTiling ::
  ServerContext ->
  TonnetzTilingRequest ->
  IO (Either ApiError TonnetzTilingResponse)
handleTonnetzTiling ServerContext {scGeometry = shippedFaces} request =
  runExceptT $ do
    board <-
      case ttrTiling request of
        Nothing -> pure defaultBoard
        Just raw ->
          maybe (badRequestE "Unrecognised tiling") pure (boardFromText raw)
    let level = fromMaybe 0 (ttrLevel request)
    when (abs level > levelLimit) $
      badRequestE "Level must be between -2 and 2"
    structure <-
      maybe
        (badRequestE "Unrecognised Tonnetz structure")
        pure
        (structureFromText (ttrStructure request))
    when (structure `notElem` boardStructures board) $
      badRequestE "That Tonnetz type cannot be put on that tiling"
    degreeValue <-
      maybe
        (badRequestE "Unrecognised degree")
        pure
        (readMaybe (T.unpack (T.strip (ttrDegree request))))
    let baseMidi = clampMidi (fromMaybe 60 (ttrBaseMidi request))
    (intervalDisplay, computation) <-
      case board of
        BoardHoneycomb -> do
          when (level /= 0) $
            badRequestE "The honeycomb has no other levels"
          when (ttrInterval request /= []) $
            badRequestE "Triads take no interval"
          pure ([], computeHoneycomb baseMidi)
        BoardSevenths -> do
          when (level /= 0) $
            badRequestE "The triangles and squares have no other levels"
          when (ttrInterval request /= []) $
            badRequestE "Sevenths take no interval"
          pure ([], computeSevenths baseMidi)
        BoardFourAxes tiling ->
          fourAxes tiling level structure degreeValue baseMidi
    let vertexResponses = fmap toVertexResponse (Map.elems (tcVertexNotes computation))
        polygonResponses = fmap toPolygonResponse (tcPolygons computation)
    pure
      TonnetzTilingResponse
        { ttvStructure = structureToText structure,
          ttvInterval = intervalDisplay,
          ttvDegree = T.pack (show degreeValue),
          ttvBaseMidi = baseMidi,
          ttvTiling = boardId board,
          ttvLevel = level,
          ttvVertices = vertexResponses,
          ttvPolygons = polygonResponses
        }
  where
    fourAxes tiling level structure degreeValue baseMidi =
      case structure of
        TonnetzStructureClassical -> fourAxisTiling (computeTilingWith atLevel)
        TonnetzStructureTetrads -> fourAxisTiling (computeTilingWith atLevel)
        TonnetzStructureDiatonic -> fourAxisTiling (computeDiatonicTilingWith atLevel)
        TonnetzStructureSharps ->
          case ttrInterval request of
            [a, b, c, d]
              | all ((<= sharpsAxisLimit) . abs) [a, b, c, d] ->
                  pure
                    ( [a, b, c, d],
                      computeSharpsTilingWith
                        atLevel
                        degreeValue
                        (a, b, c, d)
                        baseMidi
                        geometryFaces
                    )
              | otherwise ->
                  badRequestE "Each axis must be within an octave (84 sharps) either way"
            _ ->
              badRequestE "Interval must contain exactly four integers"
        TonnetzStructurePure ->
          case pureChoice (ttrInterval request) of
            Just choice ->
              pure
                ( ttrInterval request,
                  computePureTiling
                    (composeMap choice (levelMap tiling level))
                    baseMidi
                    geometryFaces
                )
            Nothing ->
              badRequestE
                "Interval must contain sixteen integers, the powers of 2, 3, 5 and 7 for each axis, each within 12 either way"
        TonnetzStructureGeneralizedChromatic -> do
          triple <-
            case ttrInterval request of
              [a, b, c] -> pure (a, b, c)
              _ -> badRequestE "Interval must contain exactly three integers"
          pure
            ( tripleToList triple,
              computeGeneralizedTiling
                IntervalInterpretationChromatic
                degreeValue
                triple
                baseMidi
            )
        TonnetzStructureGeneralizedModal -> do
          triple <-
            case ttrInterval request of
              [a, b, c] -> pure (a, b, c)
              _ -> badRequestE "Interval must contain exactly three integers"
          pure
            ( tripleToList triple,
              computeGeneralizedTiling
                IntervalInterpretationModal
                degreeValue
                triple
                baseMidi
            )
        TonnetzStructureTriads ->
          badRequestE "Triads are played on the honeycomb"
        TonnetzStructureSevenths ->
          badRequestE "Sevenths are played on the triangles and squares"
      where
        geometryFaces = tilingFaces shippedFaces tiling
        atLevel = levelChoice tiling level
        fourAxisTiling compute =
          case ttrInterval request of
            [a, b, c, d] ->
              let intervalTuple = (toMod7 a, toMod7 b, toMod7 c, toMod7 d)
               in pure
                    ( tupleToIntList intervalTuple,
                      compute degreeValue intervalTuple baseMidi geometryFaces
                    )
            _ ->
              badRequestE "Interval must contain exactly four integers"

    toVertexResponse VertexNote {..} =
      TonnetzVertexResponse
        { tvrCoordinate = coordinateToList vnCoordinate,
          tvrMidi = vnMidi,
          tvrCents = vnCents,
          tvrPitch = pitchNumber vnMidi vnCents,
          tvrRatio = vnRatio,
          tvrTempered = vnTempered,
          tvrPitchClass = vnPitchClass,
          tvrPitchClassName = vnPitchClassName,
          tvrNoteName = vnNoteName,
          tvrOctave = vnOctave,
          tvrSuffix = vnSuffix,
          tvrKey = fmap toPolygonResponse vnKey
        }

    toPolygonResponse PolygonSummary {..} =
      TonnetzPolygonResponse
        { tprFaceVertices = fmap pointToList psFacePoints,
          tprVertexCoordinates = fmap coordinateToList psVertexCoords,
          tprPitchClasses = psPitchClasses,
          tprMidiNotes = psMidiNotes,
          tprCents = psCents,
          tprPitches = zipWith pitchNumber psMidiNotes psCents,
          tprTempered = psTempered,
          tprOwnNotes = psOwnNotes,
          tprChord = buildChord psChordPrimary psChordAliases
        }

    -- A pitch as a MIDI note number with a fraction.
    pitchNumber :: Int -> Double -> Double
    pitchNumber midi cents = fromIntegral midi + cents / 100

handleTonnetzRecordingRender ::
  PlaybackRequest ->
  IO (Either ApiError RenderedPlayback)
handleTonnetzRecordingRender request =
  pure $
    case renderPlayback request of
      Left err ->
        Left ApiError {aeKind = ApiBadRequest, aeMessage = playbackErrorMessage err}
      Right rendered ->
        Right rendered

handleTonnetzSequencerCompile ::
  TonnetzSequencerState ->
  IO (Either ApiError TonnetzSequencerResponse)
handleTonnetzSequencerCompile request =
  pure $
    case compileSequencer request of
      Left err ->
        Left ApiError {aeKind = ApiBadRequest, aeMessage = err}
      Right rendered ->
        Right rendered

handleTonnetzSequencerApplyOperation ::
  TonnetzSequencerApplyRequest ->
  IO (Either ApiError TonnetzSequencerResponse)
handleTonnetzSequencerApplyOperation request =
  pure $
    case applySequencerOperation request of
      Left err ->
        Left ApiError {aeKind = ApiBadRequest, aeMessage = err}
      Right rendered ->
        Right rendered

handleMusicXmlSearch ::
  ServerContext ->
  MusicXmlSearchRequest ->
  IO (Either ApiError MusicXmlSearchResponse)
handleMusicXmlSearch ctx request =
  runExceptT $ do
    catalog <- requireCatalog ctx
    let normalize txt =
          let trimmed = T.strip txt
           in if T.null trimmed then Nothing else Just trimmed
        composerTerm = mxsrComposer request >>= normalize
        titleTerm = mxsrTitle request >>= normalize
    when (composerTerm == Nothing && titleTerm == Nothing) $
      badRequestE "Provide at least one of composer or title for search."
    let limit =
          case mxsrLimit request of
            Just n | n > 0 -> Just n
            _ -> Nothing
        params =
          CatalogSearchParams
            { cspComposer = composerTerm,
              cspTitle = titleTerm,
              cspLimit = limit
            }
        matches =
          fmap
            ( \CatalogEntry {..} ->
                MusicXmlSearchEntryResponse
                  { mxseComposer = ceComposer,
                    mxseTitle = ceTitle,
                    mxseIdentifier = ceIdentifier
                  }
            )
            (searchCatalog catalog params)
    pure MusicXmlSearchResponse {mxsrMatches = matches}

handleMusicXmlLookup ::
  ServerContext ->
  MusicXmlLookupRequest ->
  IO (Either ApiError MusicXmlLookupResponse)
handleMusicXmlLookup ctx request =
  runExceptT $ do
    catalog <- requireCatalog ctx
    let composer = T.strip (mxlrComposer request)
        title = T.strip (mxlrTitle request)
    when (T.null composer || T.null title) $
      badRequestE "composer and title must be provided"
    entry <-
      maybe
        (pieceNotFound composer title)
        pure
        (lookupPiece catalog composer title)
    parsed <-
      case parseMusicXml (ceXml entry) of
        Left (MusicXmlError err) ->
          internalErrorE ("Failed to parse MusicXML: " <> err)
        Right piece -> pure piece
    let includeXml = fromMaybe True (mxlrIncludeXml request)
        voiceSummaries = fmap voiceSummaryToResponse (pmSummaries parsed)
        responseXml = if includeXml then Just (ceXml entry) else Nothing
    pure
      MusicXmlLookupResponse
        { mxlrComposerOut = ceComposer entry,
          mxlrTitleOut = ceTitle entry,
          mxlrIdentifier = ceIdentifier entry,
          mxlrMusicXml = responseXml,
          mxlrVoices = voiceSummaries,
          mxlrCatalogSize = catalogSize catalog
        }

handleMusicXmlRender ::
  ServerContext ->
  MusicXmlRenderRequest ->
  IO (Either ApiError MusicXmlRenderResponse)
handleMusicXmlRender ctx request =
  runExceptT $ do
    catalog <- requireCatalog ctx
    let composer = T.strip (mxrrComposer request)
        title = T.strip (mxrrTitle request)
        voiceId = T.strip (mxrrVoiceId request)
    when (T.null composer || T.null title) $
      badRequestE "composer and title must be provided"
    when (T.null voiceId) $
      badRequestE "voiceId must be provided"
    entry <-
      maybe
        (pieceNotFound composer title)
        pure
        (lookupPiece catalog composer title)
    parsed <-
      case parseMusicXml (ceXml entry) of
        Left (MusicXmlError err) ->
          internalErrorE ("Failed to parse MusicXML: " <> err)
        Right piece -> pure piece
    voiceData <-
      maybe
        (badRequestE $ "Voice \"" <> voiceId <> "\" not found in piece")
        pure
        (Map.lookup voiceId (pmVoices parsed))
    let voiceSummary = vdSummary voiceData
    parsedTuning <- traverse tuningNoteSpecToChromatic (mxrrTuning request) & fromEitherBadRequest
    when (null parsedTuning) $
      badRequestE "tuning must contain at least one string"
    let rawMaxFrets = fromMaybe defaultMaxFrets (mxrrMaxFrets request)
        maxFrets = if rawMaxFrets > 0 then rawMaxFrets else defaultMaxFrets
        fretboard =
          Fretboard
            { numStrings = length parsedTuning,
              tuning = fmap fst parsedTuning
            }
        baseOctaves = fmap snd parsedTuning
        defaultStartSeconds = rationalToDouble (vsStart voiceSummary)
        sanitizedStart = max 0 (fromMaybe defaultStartSeconds (mxrrStartSeconds request))
        requestedDuration =
          case mxrrDurationSeconds request of
            Just d | d > 0 -> Just d
            _ -> Nothing
        startMeasureRaw = fmap (max 1) (mxrrStartMeasure request)
        endMeasureRaw = fmap (max 1) (mxrrEndMeasure request)
        (startMeasureOpt, endMeasureOpt) =
          case (startMeasureRaw, endMeasureRaw) of
            (Just s, Just e) | e < s -> (Just s, Just s)
            other -> other
        transposeSemitones = fromMaybe 0 (mxrrTranspose request)
        startThreshold = toRational sanitizedStart
        endThreshold =
          fmap (\d -> startThreshold + toRational d) requestedDuration
        timeFiltered =
          filter
            ( \note ->
                noteEnd note > startThreshold
                  && maybe
                    True
                    (\limit -> vnStart note < limit)
                    endThreshold
            )
            (vdNotes voiceData)
        measureFiltered =
          filter
            ( \note ->
                maybe True (\sm -> vnMeasure note >= sm) startMeasureOpt
                  && maybe True (\em -> vnMeasure note <= em) endMeasureOpt
            )
            timeFiltered
        selectedNotes = measureFiltered
        firstMeasure =
          if null selectedNotes
            then startMeasureOpt
            else Just (minimum (fmap vnMeasure selectedNotes))
        lastMeasure =
          if null selectedNotes
            then endMeasureOpt <|> startMeasureOpt
            else Just (maximum (fmap vnMeasure selectedNotes))
        transposedNotes = fmap (transposeVoiceNote transposeSemitones) selectedNotes
        windowEnd =
          case requestedDuration of
            Just duration -> sanitizedStart + duration
            Nothing ->
              if null selectedNotes
                then sanitizedStart
                else rationalToDouble (maximum (fmap noteEnd selectedNotes))
        windowDuration = max 0 (windowEnd - sanitizedStart)
        renderedNotes =
          zipWith
            (renderedNoteToResponse sanitizedStart windowEnd windowDuration)
            [0 ..]
            transposedNotes
        orderedChromaticsList = orderedChromatics transposedNotes
        pitchClassInts = fmap (normalizePitchClassInt . fromEnum) orderedChromaticsList
        pitchClassNames = fmap (T.pack . show) orderedChromaticsList
        chromaticSet = Set.fromList orderedChromaticsList
        fretboardOccurrences =
          occurrencesForPitchClasses
            fretboard
            maxFrets
            baseOctaves
            chromaticSet
        occurrenceResponses =
          fmap fretboardOccurrenceToResponse fretboardOccurrences
        windowInfo =
          MusicXmlWindowResponse
            { mxwStart = sanitizedStart,
              mxwEnd = windowEnd,
              mxwDuration = windowDuration
            }
    pure
      MusicXmlRenderResponse
        { mxrrComposerOut = ceComposer entry,
          mxrrTitleOut = ceTitle entry,
          mxrrIdentifier = ceIdentifier entry,
          mxrrVoiceIdOut = voiceId,
          mxrrVoiceLabel = vsLabel voiceSummary,
          mxrrWindow = windowInfo,
          mxrrNotes = renderedNotes,
          mxrrPitchClasses = pitchClassInts,
          mxrrPitchClassNames = pitchClassNames,
          mxrrOccurrences = occurrenceResponses,
          mxrrFirstMeasure = firstMeasure,
          mxrrLastMeasure = lastMeasure
        }
  where
    defaultMaxFrets = 15

buildResponse :: AnalysisPreset -> AnnotatedHarmonicPath -> AnalyzeResponse
buildResponse preset (AnnotatedHarmonicPath steps) =
  AnalyzeResponse
    { responsePreset = presetToText preset,
      responseSteps = zipWith stepToResponse [0 ..] steps
    }
  where
    stepToResponse :: Int -> HarmonicStep -> HarmonicStepResponse
    stepToResponse idx HarmonicStep {..} =
      let RMPoint {..} = stepPoint
          pitchList = sortOn unMod (Set.toList stepPitchClasses)
          pitchInts = fmap (fromIntegral . unMod) pitchList
          pitchNames = fmap pitchClassName pitchList
          (scaleRoot, _) =
            modeScaleWithRoot annotationMode annotationKeyCenter
          tonicChromatic = toLocalInterpretation scaleRoot :: Chromatic
          scalePitchClasses =
            modePitchClasses annotationMode scaleRoot
          scalePitchNames = spellScaleDegrees tonicChromatic scalePitchClasses
          scalePitchInts = fmap (fromIntegral . unMod) scalePitchClasses
          ionianPitchClasses = modePitchClasses Ionian scaleRoot
          scaleDegreeLabels = degreeLabelsForScale scalePitchClasses ionianPitchClasses
          deviationPairs =
            [ (tone, name)
              | ((tone, name), ionianTone) <-
                  zip (zip scalePitchClasses scalePitchNames) ionianPitchClasses,
                tone /= ionianTone
            ]
          scaleDeviationClasses = fmap fst deviationPairs
          scaleDeviationInts = fmap (fromIntegral . unMod) scaleDeviationClasses
          scaleDeviationNames = fmap snd deviationPairs
          FunctionalHarmonyAnnotation {..} = stepHarmony
       in HarmonicStepResponse
            { hsIndex = idx,
              hsTonality = fromIntegral (unMod scaleRoot),
              hsKey = keyDescription annotationMode scaleRoot,
              hsWeight = value,
              hsPitchClasses = pitchInts,
              hsPitchClassNames = pitchNames,
              hsScalePitchClasses = scalePitchInts,
              hsScalePitchClassNames = scalePitchNames,
              hsScaleDegreeLabels = scaleDegreeLabels,
              hsScaleDeviationPitchClasses = scaleDeviationInts,
              hsScaleDeviationPitchClassNames = scaleDeviationNames,
              hsMode = modeToText annotationMode,
              hsFunction = functionToText annotationFunction,
              hsDegree = degreeToText annotationDegree,
              hsRomanNumeral = fmap T.pack annotationRomanNumeral
            }

buildVoiceLeadingResponse ::
  Fretboard ->
  [Maybe Int] ->
  NonEmpty [Fretting] ->
  VoiceLeadingResponse
buildVoiceLeadingResponse fretboard baseOctaves frettingPaths =
  VoiceLeadingResponse
    { vlTotalCost = vlcTotalCost primaryCandidate,
      vlSteps = vlcSteps primaryCandidate,
      vlCandidates = NE.toList candidateResponses
    }
  where
    candidateResponses =
      NE.zipWith renderCandidate indices frettingPaths

    primaryCandidate = NE.head candidateResponses

    indices = 0 :| [1 ..]

    renderCandidate idx frettings =
      let steps = buildSteps frettings
          totalDifficulty = sum (fmap vlsDifficulty steps)
          totalTransitions = sum (fmap vlsTransitionCost steps)
       in VoiceLeadingCandidateResponse
            { vlcIndex = idx,
              vlcTotalCost = totalDifficulty + totalTransitions,
              vlcSteps = steps
            }

    buildSteps frettings =
      fmap buildStep $
        zip3
          [0 ..]
          frettings
          (Nothing : fmap Just frettings)

    buildStep (idx, current, prev) =
      VoiceLeadingStepResponse
        { vlsIndex = idx,
          vlsDifficulty = scoreDifficulty current,
          vlsTransitionCost =
            maybe
              0
              (\prevFretting -> maybe 0 fromIntegral (frettingDistance prevFretting current))
              prev,
          vlsPitchClasses = pitchClasses,
          vlsPitchClassNames = pitchNames,
          vlsPositions = stringPositions
        }
      where
        pitchMods =
          sortOn unMod
            . Set.toList
            . Set.map (toLocalInterpretation :: Chromatic -> Mod 12)
            $ chromaticsFromFretting current
        pitchClasses = fmap (fromIntegral . unMod) pitchMods
        pitchNames = fmap pitchClassName pitchMods
        stringPositions =
          fmap
            positionToResponse
            (Set.toAscList (frets current))

        positionToResponse (stringIndex, mbFingerFret) =
          let openPitch = tuning fretboard !! stringIndex
              openPitchClass = toLocalInterpretation openPitch :: Mod 12
              baseOctave = lookupBaseOctave stringIndex
              (fingerTxt, fretNumber, pitch) =
                case mbFingerFret of
                  Nothing -> (Nothing, 0, openPitch)
                  Just (finger, fretVal) ->
                    ( Just (T.pack (show finger)),
                      fretVal,
                      transposeChromatic openPitch (transposition (fromIntegral fretVal))
                    )
              pitchMod = toLocalInterpretation pitch :: Mod 12
              pitchClassNumber = fromIntegral (unMod pitchMod)
              pitchLabel = pitchClassName pitchMod
              octaveValue = computeOctave baseOctave openPitchClass fretNumber
              noteLabel =
                maybe
                  pitchLabel
                  (\oct -> pitchLabel <> T.pack (show oct))
                  octaveValue
           in StringPositionResponse
                { sprString = stringIndex,
                  sprFret = fretNumber,
                  sprFinger = fingerTxt,
                  sprPitchClass = pitchLabel,
                  sprPitchClassNumber = pitchClassNumber,
                  sprOctave = octaveValue,
                  sprNoteName = noteLabel
                }

    lookupBaseOctave idx =
      if idx < length baseOctaves then baseOctaves !! idx else Nothing

    computeOctave Nothing _ _ = Nothing
    computeOctave (Just baseOct) openPitchClass fretNumber =
      let openPcInt = fromIntegral (unMod openPitchClass)
          baseMidi = (baseOct + 1) * 12 + openPcInt
          midiValue = baseMidi + fretNumber
       in Just (midiValue `div` 12 - 1)

buildChord :: Maybe Text -> [Text] -> Maybe TonnetzChordLabel
buildChord Nothing _ = Nothing
buildChord (Just name) aliases =
  Just
    TonnetzChordLabel
      { tclName = name,
        tclAliases = aliases
      }

toMod7 :: Int -> Mod 7
toMod7 = fromIntegral

tupleToIntList :: (Mod 7, Mod 7, Mod 7, Mod 7) -> [Int]
tupleToIntList (a, b, c, d) = fmap (fromIntegral . unMod) [a, b, c, d]

tripleToList :: (Int, Int, Int) -> [Int]
tripleToList (a, b, c) = [a, b, c]

coordinateToList :: TonnetzCoordinate -> [Int]
coordinateToList TonnetzCoordinate {..} = [tcA, tcB, tcC, tcD]

pointToList :: TonnetzPoint -> [Double]
pointToList TonnetzPoint {..} = [tpX, tpY]

voiceSummaryToResponse :: VoiceSummary -> MusicXmlVoiceSummaryResponse
voiceSummaryToResponse VoiceSummary {..} =
  MusicXmlVoiceSummaryResponse
    { mxvsVoiceId = vsVoiceId,
      mxvsLabel = vsLabel,
      mxvsPartId = vsPartId,
      mxvsPartName = vsPartName,
      mxvsVoiceNumber = vsVoiceNumber,
      mxvsNoteCount = vsNoteCount,
      mxvsStart = rationalToDouble vsStart,
      mxvsEnd = rationalToDouble vsEnd,
      mxvsDuration = rationalToDouble vsTotalDuration,
      mxvsFirstMeasure = vsFirstMeasure,
      mxvsLastMeasure = vsLastMeasure,
      mxvsLowestMidi = vsLowestMidi,
      mxvsHighestMidi = vsHighestMidi
    }

renderedNoteToResponse ::
  Double ->
  Double ->
  Double ->
  Int ->
  VoiceNote ->
  MusicXmlRenderedNoteResponse
renderedNoteToResponse windowStart windowEnd windowDuration sequenceIdx note@VoiceNote {..} =
  let absoluteStart = rationalToDouble vnStart
      absoluteEnd = rationalToDouble (noteEnd note)
      absoluteDuration = rationalToDouble vnDuration
      clampedStart = max 0 (absoluteStart - windowStart)
      clampedStartLimited = min clampedStart windowDuration
      clampedEndRaw = max 0 (min absoluteEnd windowEnd - windowStart)
      clampedEnd = min clampedEndRaw windowDuration
      relativeDuration = max 0 (clampedEnd - clampedStartLimited)
      pitchClassNameText = T.pack (show vnChromatic)
   in MusicXmlRenderedNoteResponse
        { mxrnSequenceIndex = sequenceIdx,
          mxrnAbsoluteIndex = vnIndex,
          mxrnStart = absoluteStart,
          mxrnEnd = absoluteEnd,
          mxrnDuration = absoluteDuration,
          mxrnRelativeStart = clampedStartLimited,
          mxrnRelativeEnd = clampedEnd,
          mxrnRelativeDuration = relativeDuration,
          mxrnMeasure = vnMeasure,
          mxrnMidi = vnMidi,
          mxrnPitchClass = normalizePitchClassInt vnPitchClass,
          mxrnPitchClassName = pitchClassNameText,
          mxrnNoteName = vnNoteName,
          mxrnOctave = vnOctave,
          mxrnColor = viridisColor sequenceIdx
        }

orderedChromatics :: [VoiceNote] -> [Chromatic]
orderedChromatics =
  foldl'
    ( \acc note ->
        let chrom = vnChromatic note
         in if chrom `elem` acc then acc else acc <> [chrom]
    )
    []

transposeVoiceNote :: Int -> VoiceNote -> VoiceNote
transposeVoiceNote semitoneShift note@VoiceNote {vnChromatic = chromaticBase, vnMidi = midiBase, vnPitchClass = pitchClassBase, ..}
  | semitoneShift == 0 = note
  | otherwise =
      let chromShift =
            transposeChromatic
              chromaticBase
              (transposition (fromIntegral semitoneShift))
          midiShift = midiBase + semitoneShift
          pitchClassShift = normalizePitchClassInt (pitchClassBase + semitoneShift)
          octaveShift = Just (midiShift `div` 12 - 1)
          labelShift = formatChromaticWithOctave chromShift octaveShift
       in note
            { vnMidi = midiShift,
              vnChromatic = chromShift,
              vnPitchClass = pitchClassShift,
              vnOctave = octaveShift,
              vnNoteName = labelShift
            }

fretboardOccurrenceToResponse ::
  FretboardNoteOccurrence ->
  FretboardOccurrenceResponse
fretboardOccurrenceToResponse FretboardNoteOccurrence {..} =
  let pitchName = pitchClassName fnoPitchClass
      noteLabel =
        maybe
          pitchName
          (\oct -> pitchName <> T.pack (show oct))
          fnoOctave
   in FretboardOccurrenceResponse
        { foString = fnoString,
          foFret = fnoFret,
          foPitchClass = fromIntegral (unMod fnoPitchClass),
          foPitchClassName = pitchName,
          foOctave = fnoOctave,
          foNoteName = noteLabel
        }

requireCatalog :: ServerContext -> EndpointM MusicCatalog
requireCatalog ServerContext {..} =
  case scCatalog of
    Just catalog -> pure catalog
    Nothing ->
      internalErrorE
        "music21 catalog is not loaded on the server; run the catalog builder before querying."

pieceNotFound :: Text -> Text -> EndpointM a
pieceNotFound composer title =
  badRequestE $
    "Unable to find piece \""
      <> title
      <> "\" by \""
      <> composer
      <> "\" in the music21 catalog"

rationalToDouble :: Rational -> Double
rationalToDouble = realToFrac

modsToChromatics :: Set.Set (Mod 12) -> Set.Set Chromatic
modsToChromatics =
  Set.map (toLocalInterpretation :: Mod 12 -> Chromatic)

(&) :: a -> (a -> b) -> b
x & f = f x
