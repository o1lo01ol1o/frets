{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Spec.TonnetzSignature (tests) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Mod (Mod, unMod)
import qualified Data.Set as Set
import Data.Tonnetz.AmmannBeekner
  ( PolygonSummary (..),
    TonnetzComputation (..),
    VertexNote (..),
    computeDiatonicTiling,
    computeSharpsTiling,
    computeTiling,
    degreeOffset,
    modeHeptatonic,
  )
import Data.Tonnetz.Geometry
  ( TonnetzCoordinate (..),
    TonnetzFace (..),
    loadAmmannBeeknerGeometry,
  )
import Data.Tonnetz.Structures
  ( TonnetzStructure (TonnetzStructureSharps),
    intervalOptionLabel,
    intervalOptions,
    sharpsAxisLimit,
  )
import Modulation (Degree (I))
import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Diatonic (Heptatonic, tone)
import Tonnetz.Lattice (Axes4 (MkAxes4))
import Tonnetz.Register (foldNote, highestNote, lowestNote)
import Tonnetz.Signature (evenScale, scaleAxes, signaturePitchAt, sound)

-- | The line of sharps extracted from Agda, against the two labellings the
--   instrument plays.  @Tonnetz.Proof.Signature@ proves that both are special
--   cases of it; these tests check the same of the running code on the
--   shipped geometry.
tests :: TestTree
tests =
  testGroup
    "Tonnetz line of sharps"
    [ testCase "seven sharps are a semitone" $
        mapM_
          ( \(semitones, position) ->
              sound (7 * semitones + position) @?= semitones + sound position
          )
          [(semitones, position) | semitones <- [-24 .. 24], position <- [-100 .. 100]],
      testCase "offsets 0 to 6 are the seven modes the instrument offers" $
        mapM_
          (\(degree, offset) -> tones (evenScale offset) @?= tones (modeHeptatonic degree))
          modeOffsets,
      testCase "the diatonic tiling is the line of sharps with axes in twelves" $ do
        faces <- loadFaces
        mapM_
          ( \((degree, offset), intervals) ->
              checkVertices
                (computeDiatonicTiling degree intervals baseMidi faces)
                (signaturePitchAt (scaleAxes 12 (stepChoice intervals)) offset (toInteger baseMidi))
          )
          settings,
      testCase "the semitone tiling is the line of sharps with axes in sevens" $ do
        faces <- loadFaces
        mapM_
          ( \((degree, _), intervals) ->
              checkVertices
                (computeTiling degree intervals baseMidi faces)
                ( signaturePitchAt
                    (scaleAxes 7 (semitoneChoice degree intervals))
                    0
                    (toInteger baseMidi)
                )
          )
          settings,
      testGroup
        "the Sharps structure the instrument plays"
        [ testCase "the mode on each degree starts at the offset Agda gives it" $
            fmap (degreeOffset . fst) modeOffsets @?= fmap snd modeOffsets,
          testCase "with every axis in twelves it is the Diatonic tiling" $ do
            faces <- loadFaces
            mapM_
              ( \((degree, _), intervals) ->
                  computeSharpsTiling degree (inUnits 12 (stepChoice intervals)) baseMidi faces
                    @?= computeDiatonicTiling degree intervals baseMidi faces
              )
              settings,
          testCase "with every axis in sevens it is the semitone tiling" $ do
            faces <- loadFaces
            mapM_
              ( \((degree, _), intervals) ->
                  computeSharpsTiling
                    degree
                    (inUnits 7 (semitoneChoice degree intervals))
                    baseMidi
                    faces
                    @?= computeTiling degree intervals baseMidi faces
              )
              settings,
          testCase "perfect fifths give major and minor seventh chords only" $ do
            faces <- loadFaces
            let tiling = computeSharpsTiling I (72, 49, 24, 0) baseMidi faces
                tiles =
                  [ psMidiNotes polygon
                    | polygon <- tcPolygons tiling,
                      isThirdFifthTile (psVertexCoords polygon)
                  ]
                sevenths = [[0, 4, 7, 11], [0, 3, 7, 10]]
            -- Where no note is folded the chord is in root position.
            Set.fromList
              [fmap (subtract (minimum notes)) (sort notes) | notes <- tiles, unfolded notes]
              @?= Set.fromList sevenths
            -- Folded tiles keep the pitch classes, in another register.
            Set.fromList (fmap chordClass tiles) @?= Set.fromList (fmap chordClass sevenths),
          testCase "the menu starts on the parallel-minor axis and names sizes" $ do
            take 1 (intervalOptions TonnetzStructureSharps) @?= [[72, 48, 24, -3]]
            intervalOptionLabel TonnetzStructureSharps [72, 49, 24, -3]
              @?= "6 steps, 7 semitones, 2 steps, 3 flats"
            intervalOptionLabel TonnetzStructureSharps [77, 48, 21, 0]
              @?= "11 semitones, 4 steps, 3 semitones, unison",
          testCase "every choice on the menu is four sizes the API accepts" $
            mapM_
              ( \sizes ->
                  assertBool
                    (show sizes)
                    (length sizes == 4 && all ((<= sharpsAxisLimit) . abs) sizes)
              )
              (intervalOptions TonnetzStructureSharps)
        ]
    ]

type Intervals = (Mod 7, Mod 7, Mod 7, Mod 7)

-- | Each mode with its offset on the line of sharps: one sharp fewer for each
--   step from Lydian to Locrian.
modeOffsets :: [(Degree, Integer)]
modeOffsets = zip [minBound .. maxBound] [5, 3, 1, 6, 4, 2, 0]

settings :: [((Degree, Integer), Intervals)]
settings =
  [ (mode, intervals)
    | mode <- modeOffsets,
      intervals <- [(6, 4, 2, 0), (4, 2, 1, 0), (5, 3, 2, 1)]
  ]

baseMidi :: Int
baseMidi = 60

tones :: Heptatonic -> [Integer]
tones scale = fmap (tone scale) [0 .. 6]

stepChoice :: Intervals -> Axes4 Integer
stepChoice (a, b, c, d) = MkAxes4 (steps a) (steps b) (steps c) (steps d)
  where
    steps = toInteger . unMod

-- | The semitones the semitone tiling gives each axis: the size of its
--   generic interval from the tonic of the mode.
semitoneChoice :: Degree -> Intervals -> Axes4 Integer
semitoneChoice degree (a, b, c, d) = MkAxes4 (size a) (size b) (size c) (size d)
  where
    size = tone (modeHeptatonic degree) . toInteger . unMod

-- | The shipped geometry.  An empty one would make the checks on it pass
--   without checking anything, so it is refused.
loadFaces :: IO [TonnetzFace]
loadFaces = do
  faces <- loadAmmannBeeknerGeometry >>= either assertFailure pure
  assertBool "the geometry has no tiles" (not (null faces))
  pure faces

checkVertices :: TonnetzComputation -> (Axes4 Integer -> Integer) -> Assertion
checkVertices tiling expected =
  mapM_
    ( \note ->
        assertEqual
          (show (vnCoordinate note))
          (foldNote (expected (toPoint (vnCoordinate note))))
          (toInteger (vnMidi note))
    )
    (Map.elems (tcVertexNotes tiling))

-- | Whether no note of a tile can have been folded: all lie more than an
--   octave inside the range.
unfolded :: [Int] -> Bool
unfolded = all (\note -> lowestNote + 12 <= toInteger note && toInteger note <= highestNote - 12)

-- | A chord up to transposition and register: its pitch classes above each of
--   its notes in turn, smallest first.
chordClass :: [Int] -> [Int]
chordClass notes =
  minimum [sort (nubOrd [(note - root) `mod` 12 | note <- notes]) | root <- notes]
  where
    nubOrd = Set.toList . Set.fromList

inUnits :: Integer -> Axes4 Integer -> (Int, Int, Int, Int)
inUnits units (MkAxes4 a b c d) =
  (fromInteger (units * a), fromInteger (units * b), fromInteger (units * c), fromInteger (units * d))

-- | Whether a tile is the rhombus on the second and third lattice axes: the
--   fifth and the third of a stack of thirds.
isThirdFifthTile :: [TonnetzCoordinate] -> Bool
isThirdFifthTile coords =
  case sort [(tcA c, tcB c, tcC c, tcD c) | c <- coords] of
    [(a, b, c, d), p2, p3, p4] ->
      [p2, p3, p4] == [(a, b, c + 1, d), (a, b + 1, c, d), (a, b + 1, c + 1, d)]
    _ -> False

toPoint :: TonnetzCoordinate -> Axes4 Integer
toPoint (TonnetzCoordinate a b c d) =
  MkAxes4 (toInteger a) (toInteger b) (toInteger c) (toInteger d)
