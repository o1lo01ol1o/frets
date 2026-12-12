{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Data.Tonnetz.AmmannBeekner
  ( VertexNote (..),
    PolygonSummary (..),
    TonnetzComputation (..),
    computeTiling,
    computeDiatonicTiling,
    computeSharpsTiling,
    computeTilingWith,
    computeDiatonicTilingWith,
    computeSharpsTilingWith,
    computePureTiling,
    modeHeptatonic,
    degreeOffset,
  )
where

import Chord.Names (ChordName (..), chordNameFromPitchClasses)
import Control.Lens ((^.))
import Data.Functor.Rix.Rep (rix)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Mod (Mod, unMod)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Tonnetz.Geometry
import Data.Tonnetz.Tuning (TunedNote (..), intervalRatio, ratioText, tunedNote)
import Modulation (Chromatic, Degree, HeptatonicScale, LocalInterpretation (toLocalInterpretation), cModes)
import Tonnetz.Diatonic (Heptatonic (MkHeptatonic), diatonicPitchAt)
import Tonnetz.Lattice (Axes4 (MkAxes4))
import Tonnetz.Register (foldNote)
import Tonnetz.Signature (majorOffset, modeOffset, signaturePitchAt)
import Tonnetz.Tiling (pitchAt)
import Tonnetz.Tuning (intervalAt)
import Tonnetz.Walk (LatticeMap)

data VertexNote = VertexNote
  { vnCoordinate :: !TonnetzCoordinate,
    -- | The note sounded, or in pure tuning the note nearest to the pitch.
    vnMidi :: !Int,
    -- | How far the pitch lies above that note, in cents.  Zero except in
    --   pure tuning, where it is between -50 and 50.
    vnCents :: !Double,
    -- | In pure tuning, the ratio of the pitch to the base note.
    vnRatio :: !(Maybe Text),
    -- | The note equal temperament gives the corner.  It is 'vnMidi' except
    --   in pure tuning, where it can lie semitones away and outside the
    --   piano's range.
    vnTempered :: !Int,
    vnPitchClass :: !Int,
    vnPitchClassName :: !Text,
    vnNoteName :: !Text,
    vnOctave :: !Int,
    -- | What follows the note's letter in the corner's name: "m" at a minor
    --   triad, the kind of chord at a seventh chord, nothing elsewhere.
    vnSuffix :: !Text,
    -- | What pressing the corner sounds, where corners are keys.
    vnKey :: !(Maybe PolygonSummary)
  }
  deriving (Eq, Show)

-- | A key: a tile, or a corner where corners are keys.  A tile of a
--   four-axis tiling sounds the notes of its corners, one for each corner in
--   order.  Where the corners are chords, a tile sounds notes of its own:
--   the notes its chords share ('psOwnNotes').
data PolygonSummary = PolygonSummary
  { psFacePoints :: ![TonnetzPoint],
    psVertexCoords :: ![TonnetzCoordinate],
    psPitchClasses :: ![Int],
    psMidiNotes :: ![Int],
    psCents :: ![Double],
    psTempered :: ![Int],
    -- | Whether the notes are the tile's own and not one for each corner.
    psOwnNotes :: !Bool,
    psChordPrimary :: !(Maybe Text),
    psChordAliases :: ![Text]
  }
  deriving (Eq, Show)

data TonnetzComputation = TonnetzComputation
  { tcVertexNotes :: !(Map TonnetzCoordinate VertexNote),
    tcPolygons :: ![PolygonSummary]
  }
  deriving (Eq, Show)

-- | Label the lattice in semitones: each axis moves by the size its generic
--   interval has from the tonic of the mode on the degree, wherever it starts.
--   Every tile shape is then one chord type ('Tonnetz.Proof.Tiling').
computeTiling ::
  Degree ->
  (Mod 7, Mod 7, Mod 7, Mod 7) ->
  Int ->
  [TonnetzFace] ->
  TonnetzComputation
computeTiling = computeTilingWith id

-- | 'computeTiling' with the choice changed first, as a scale level does.
computeTilingWith ::
  (Axes4 Integer -> Axes4 Integer) ->
  Degree ->
  (Mod 7, Mod 7, Mod 7, Mod 7) ->
  Int ->
  [TonnetzFace] ->
  TonnetzComputation
computeTilingWith change degree intervals baseMidi =
  tilingWith (pitchAt choice (toInteger baseMidi))
  where
    choice = change (axisChoice (toInteger . semitoneSteps degree) intervals)

-- | Label the lattice in scale steps and read each step out in the mode on
--   the degree, with its tonic at the base pitch.  Every note stays in the
--   mode, and one tile shape sounds different chord types at different steps
--   ('Tonnetz.Proof.Diatonic').
computeDiatonicTiling ::
  Degree ->
  (Mod 7, Mod 7, Mod 7, Mod 7) ->
  Int ->
  [TonnetzFace] ->
  TonnetzComputation
computeDiatonicTiling = computeDiatonicTilingWith id

-- | 'computeDiatonicTiling' with the choice changed first.
computeDiatonicTilingWith ::
  (Axes4 Integer -> Axes4 Integer) ->
  Degree ->
  (Mod 7, Mod 7, Mod 7, Mod 7) ->
  Int ->
  [TonnetzFace] ->
  TonnetzComputation
computeDiatonicTilingWith change degree intervals baseMidi =
  tilingWith (diatonicPitchAt (modeHeptatonic degree) choice (toInteger baseMidi))
  where
    choice = change (axisChoice (toInteger . unMod) intervals)

-- | Label the lattice in sharps: 12 to an axis is one scale step, 7 is one
--   semitone, and any other size changes the key signature along that axis.
--   The mode on the degree sets where the line starts.  The diatonic and the
--   semitone labellings are its special cases ('Tonnetz.Proof.Signature').
computeSharpsTiling ::
  Degree ->
  (Int, Int, Int, Int) ->
  Int ->
  [TonnetzFace] ->
  TonnetzComputation
computeSharpsTiling = computeSharpsTilingWith id

-- | 'computeSharpsTiling' with the choice changed first.
computeSharpsTilingWith ::
  (Axes4 Integer -> Axes4 Integer) ->
  Degree ->
  (Int, Int, Int, Int) ->
  Int ->
  [TonnetzFace] ->
  TonnetzComputation
computeSharpsTilingWith change degree sizes baseMidi =
  tilingWith (signaturePitchAt choice (degreeOffset degree) (toInteger baseMidi))
  where
    choice = change (axisChoice toInteger sizes)

-- | Label the lattice in pure intervals: each axis moves by a ratio, and the
--   pitch at a point is that many of each above the base note, which keeps its
--   equal-tempered pitch.  Every corner sounds the note nearest to its pitch,
--   bent by the cents it lies away.  Equal temperament is this labelling with
--   the commas forgotten ('Tonnetz.Proof.Tuning').
computePureTiling :: LatticeMap -> Int -> [TonnetzFace] -> TonnetzComputation
computePureTiling choice baseMidi =
  tilingSounding $ \point ->
    let tuned = tunedNote (toInteger baseMidi) (intervalAt choice point)
     in Sounding
          { sdMidi = tnMidi tuned,
            sdCents = tnCents tuned,
            sdRatio = Just (ratioText (intervalRatio (tnInterval tuned))),
            sdTempered = tnTempered tuned
          }

-- | Where the mode on a degree starts on the line of sharps.
degreeOffset :: Degree -> Integer
degreeOffset = modeOffset majorOffset . toInteger . fromEnum

-- | The mode on a degree as the scale the extracted readout takes.  The modes
--   themselves are defined once, in "Modulation".
modeHeptatonic :: Degree -> Heptatonic
modeHeptatonic degree =
  MkHeptatonic (tone 0) (tone 1) (tone 2) (tone 3) (tone 4) (tone 5) (tone 6)
  where
    tone = toInteger . semitoneSteps degree

-- | The notes and tiles of a geometry, given the pitch of each lattice point.
--   The pitch function is one of the extracted, proved labellings; nothing
--   about pitch is computed here.  A pitch outside the piano's range is folded
--   into it by whole octaves, which keeps its pitch class
--   ('Tonnetz.Proof.Register').
tilingWith :: (Axes4 Integer -> Integer) -> [TonnetzFace] -> TonnetzComputation
tilingWith pitch =
  tilingSounding $ \point ->
    let note = foldNote (pitch point) in Sounding note 0 Nothing note

-- | What a lattice point sounds: a note in the piano's range, how many cents
--   the pitch lies above it, in pure tuning its ratio to the base note, and
--   the note equal temperament gives it.
data Sounding = Sounding
  { sdMidi :: !Integer,
    sdCents :: !Double,
    sdRatio :: !(Maybe Text),
    sdTempered :: !Integer
  }

-- | The notes and tiles of a geometry, given what each lattice point sounds.
tilingSounding :: (Axes4 Integer -> Sounding) -> [TonnetzFace] -> TonnetzComputation
tilingSounding sounding faces =
  TonnetzComputation vertexMap polygonSummaries
  where
    vertexMap =
      Map.fromList
        [ (coord, buildVertex coord)
          | coord <- Set.toList allCoords
        ]
    polygonSummaries = fmap buildPolygon faces
    buildPolygon TonnetzFace {..} =
      let notes = fmap lookupNote tfVertexCoords
          pitchClasses = fmap vnPitchClass notes
          midiNotes = fmap vnMidi notes
          chordInformation = chordNameFromPitchClasses pitchClasses
          chordPrimaryText = fmap (T.pack . chordPrimary) chordInformation
          chordAliasTexts = maybe [] (fmap T.pack . chordAliases) chordInformation
       in PolygonSummary
            { psFacePoints = tfFacePoints,
              psVertexCoords = tfVertexCoords,
              psPitchClasses = pitchClasses,
              psMidiNotes = midiNotes,
              psCents = fmap vnCents notes,
              psTempered = fmap vnTempered notes,
              psOwnNotes = False,
              psChordPrimary = chordPrimaryText,
              psChordAliases = chordAliasTexts
            }
    lookupNote coord =
      maybe (buildVertex coord) id (Map.lookup coord vertexMap)
    buildVertex coord =
      let sounded = sounding (coordinatePoint coord)
          midi = fromInteger (sdMidi sounded)
          pitchClass = normalisePitchClass midi
          pitchName = pitchClassName pitchClass
          octave = midi `div` 12 - 1
          noteLabel = pitchName <> T.pack (show octave)
       in VertexNote
            { vnCoordinate = coord,
              vnMidi = midi,
              vnCents = sdCents sounded,
              vnRatio = sdRatio sounded,
              vnTempered = fromInteger (sdTempered sounded),
              vnPitchClass = pitchClass,
              vnPitchClassName = pitchName,
              vnNoteName = noteLabel,
              vnOctave = octave,
              vnSuffix = "",
              vnKey = Nothing
            }
    allCoords =
      Set.fromList (concatMap tfVertexCoords faces)

-- | The interval assigned to each lattice axis.
axisChoice :: (a -> Integer) -> (a, a, a, a) -> Axes4 Integer
axisChoice step (a, b, c, d) = MkAxes4 (step a) (step b) (step c) (step d)

coordinatePoint :: TonnetzCoordinate -> Axes4 Integer
coordinatePoint TonnetzCoordinate {..} =
  MkAxes4 (toInteger tcA) (toInteger tcB) (toInteger tcC) (toInteger tcD)

normalisePitchClass :: Int -> Int
normalisePitchClass n =
  let r = n `mod` 12
   in if r < 0 then r + 12 else r

pitchClassName :: Int -> Text
pitchClassName n =
  let chromatic = toLocalInterpretation (fromIntegral n :: Mod 12) :: Chromatic
   in T.pack (show chromatic)

semitoneSteps :: Degree -> Mod 7 -> Int
semitoneSteps degree interval =
  fromIntegral . unMod $
    modalDegree degree ^. rix (fromIntegral $ unMod interval)

modalDegree :: Degree -> HeptatonicScale (Mod 12)
modalDegree degree =
  case drop (fromEnum degree) cModes of
    (mode : _) -> mode
    [] -> error "modalDegree: unexpected degree index"
