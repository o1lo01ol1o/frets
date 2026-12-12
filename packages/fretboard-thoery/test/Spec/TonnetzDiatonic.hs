{-# LANGUAGE DataKinds #-}

module Spec.TonnetzDiatonic (tests) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Mod (Mod)
import qualified Data.Set as Set
import Data.Tonnetz.AmmannBeekner
  ( PolygonSummary (..),
    TonnetzComputation (..),
    VertexNote (..),
    computeDiatonicTiling,
    computeTiling,
    modeHeptatonic,
  )
import Data.Tonnetz.Geometry
  ( TonnetzCoordinate (..),
    TonnetzFace (..),
    loadAmmannBeeknerGeometry,
  )
import Data.Tonnetz.Structures
  ( TonnetzStructure (..),
    allStructures,
    intervalOptions,
    structureFromText,
    structureToText,
  )
import Modulation (Degree (I))
import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Diatonic
  ( diatonicTileChord,
    intervalSizes,
    intervalsAbove,
    major,
    realise,
    tetradSteps,
    tone,
  )
import Tonnetz.Lattice (zeroAxes)
import Tonnetz.Prim.Steps (stepIndex, stepOctave)
import Tonnetz.Register (highestNote, lowestNote)
import Tonnetz.Tiling (Axis (..))

-- | The diatonic space extracted from Agda, and the hand-written primitives
--   it calls.
tests :: TestTree
tests =
  testGroup
    "Tonnetz diatonic space"
    [ testGroup
        "hand-written step primitives meet the contract proved in Agda"
        [ testCase "octave and degree give the step back" $
            mapM_
              (\step -> assertEqual (show step) step (7 * stepOctave step + stepIndex step))
              steps,
          testCase "the degree index lies between 0 and 6" $
            mapM_
              (\step -> assertBool (show step) (0 <= stepIndex step && stepIndex step < 7))
              steps
        ],
      testCase "realise reads the major scale across octaves" $
        fmap (realise major) [-8 .. 8]
          @?= [-13, -12, -10, -8, -7, -5, -3, -1, 0, 2, 4, 5, 7, 9, 11, 12, 14],
      testCase "the extracted major scale is the Ionian mode the tiling uses" $
        fmap (Right . tone major) [0 .. 6] @?= fmap ionianSemitones [0 .. 6],
      testCase "thirds and fifths vary by degree, octaves do not" $ do
        intervalSizes major 2 @?= [4, 3, 3, 4, 4, 3, 3]
        intervalSizes major 4 @?= [7, 7, 7, 7, 7, 7, 6]
        intervalSizes major 7 @?= replicate 7 12,
      testCase "one tile shape sounds the four seventh-chord types" $
        fmap seventhChordOn [0 .. 6]
          @?= [ [0, 4, 7, 11],
                [0, 3, 7, 10],
                [0, 3, 7, 10],
                [0, 4, 7, 11],
                [0, 4, 7, 10],
                [0, 3, 7, 10],
                [0, 3, 6, 10]
              ],
      testGroup
        "the diatonic structure the instrument plays"
        [ testCase "every structure is found again from the label the options give" $
            mapM_
              (\structure -> structureFromText (structureToText structure) @?= Just structure)
              allStructures,
          testCase "the stack of thirds is the first diatonic choice" $
            take 1 (intervalOptions TonnetzStructureDiatonic) @?= [[6, 4, 2, 0]],
          testCase "every mode starts on its tonic and rises within the octave" $
            mapM_
              ( \degree ->
                  let tones = fmap (tone (modeHeptatonic degree)) [0 .. 6]
                   in assertBool
                        (show degree <> ": " <> show tones)
                        (take 1 tones == [0] && and (zipWith (<) tones (drop 1 tones <> [12])))
              )
              degrees,
          testCase "every note stays in the mode, for every mode and choice" $ do
            faces <- loadFaces
            mapM_ (uncurry (checkStaysInMode faces)) settings,
          testCase "the third-and-fifth tile sounds all four seventh-chord types" $ do
            faces <- loadFaces
            let tiling = computeDiatonicTiling I (6, 4, 2, 0) baseMidi faces
                tiles =
                  [ psMidiNotes polygon
                    | polygon <- tcPolygons tiling,
                      isThirdFifthTile (psVertexCoords polygon)
                  ]
                sevenths = [[0, 4, 7, 11], [0, 3, 7, 10], [0, 4, 7, 10], [0, 3, 6, 10]]
            -- Where no note is folded the chord is in root position.
            Set.fromList
              [fmap (subtract (minimum notes)) (sort notes) | notes <- tiles, unfolded notes]
              @?= Set.fromList sevenths
            -- Folded tiles keep the pitch classes, in another register.
            Set.fromList (fmap chordClass tiles) @?= Set.fromList (fmap chordClass sevenths)
        ]
    ]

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

type Intervals = (Mod 7, Mod 7, Mod 7, Mod 7)

degrees :: [Degree]
degrees = [minBound .. maxBound]

-- | Every mode with every choice the diatonic structure offers.
settings :: [(Degree, Intervals)]
settings =
  [ (degree, (fromIntegral a, fromIntegral b, fromIntegral c, fromIntegral d))
    | degree <- degrees,
      [a, b, c, d] <- intervalOptions TonnetzStructureDiatonic
  ]

baseMidi :: Int
baseMidi = 60

-- | The shipped geometry.  An empty one would make the checks on it pass
--   without checking anything, so it is refused.
loadFaces :: IO [TonnetzFace]
loadFaces = do
  faces <- loadAmmannBeeknerGeometry >>= either assertFailure pure
  assertBool "the geometry has no tiles" (not (null faces))
  pure faces

checkStaysInMode :: [TonnetzFace] -> Degree -> Intervals -> Assertion
checkStaysInMode faces degree intervals =
  mapM_ check (Map.elems (tcVertexNotes tiling))
  where
    tiling = computeDiatonicTiling degree intervals baseMidi faces
    scale = modeHeptatonic degree
    modeClasses =
      Set.fromList [(toInteger baseMidi + tone scale index) `mod` 12 | index <- [0 .. 6]]
    check note =
      assertBool
        (show degree <> " " <> show intervals <> ": " <> show (vnCoordinate note) <> " is outside the mode")
        (toInteger (vnPitchClass note) `Set.member` modeClasses)

-- | Whether a tile is the rhombus on the fifth and third axes of the choice
--   (6, 4, 2, 0): the second and third lattice axes.
isThirdFifthTile :: [TonnetzCoordinate] -> Bool
isThirdFifthTile coords =
  case sort [(tcA c, tcB c, tcC c, tcD c) | c <- coords] of
    [(a, b, c, d), p2, p3, p4] ->
      [p2, p3, p4] == [(a, b, c + 1, d), (a, b + 1, c, d), (a, b + 1, c + 1, d)]
    _ -> False

steps :: [Integer]
steps = [-1000 .. 1000]

-- | The tile on the third and fifth axes based on a degree of the major
--   scale, as semitones above its base.  Mirrors
--   @Tonnetz.Proof.Diatonic.seventhChordOn@.
seventhChordOn :: Integer -> [Integer]
seventhChordOn degree =
  intervalsAbove (diatonicTileChord major tetradSteps degree AxisC AxisB zeroAxes)

-- | The semitones the running tiling code assigns to a generic interval in
--   the Ionian mode, read off its output for one unit step.
ionianSemitones :: Integer -> Either String Integer
ionianSemitones generic =
  (-) <$> midiAt unit <*> midiAt origin
  where
    origin = TonnetzCoordinate 0 0 0 0
    unit = TonnetzCoordinate 1 0 0 0
    intervals :: (Mod 7, Mod 7, Mod 7, Mod 7)
    intervals = (fromInteger generic, 0, 0, 0)
    probe = computeTiling I intervals 60 [TonnetzFace [] [origin, unit]]
    midiAt coord =
      maybe
        (Left ("no note computed at " <> show coord))
        (Right . toInteger . vnMidi)
        (Map.lookup coord (tcVertexNotes probe))
