{-# LANGUAGE OverloadedStrings #-}

module Spec.TonnetzTuning (tests) where

import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Ratio ((%))
import qualified Data.Set as Set
import Data.Tonnetz.AmmannBeekner
  ( PolygonSummary (..),
    TonnetzComputation (..),
    VertexNote (..),
    computePureTiling,
  )
import Data.Tonnetz.Geometry (TonnetzCoordinate (..), TonnetzFace, loadAmmannBeeknerGeometry)
import Data.Tonnetz.Structures (TonnetzStructure (..), intervalOptionLabel, intervalOptions)
import Data.Tonnetz.Tilings
  ( TonnetzTiling (..),
    allLevels,
    allTilings,
    levelMap,
    tilingCorners,
    tilingFaces,
  )
import Data.Tonnetz.Tuning
  ( TunedNote (..),
    intervalRatio,
    intervalSemitones,
    nearestSemitones,
    pureChoice,
    tunedNote,
  )
import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Lattice (Axes4 (..), addAxes, label, zeroAxes)
import Tonnetz.Register (highestNote, lowestNote)
import Tonnetz.Tuning
import Tonnetz.Walk (LatticeMap (..), applyMap, composeMap)

-- | Pure tuning, extracted from Agda.  The ratios and logarithms here are the
--   test's own: the extracted code only knows the powers of 2, 3, 5 and 7.
tests :: TestTree
tests =
  testGroup
    "Tonnetz tuning"
    [ testCase "the named intervals are the ratios they are named for" $ do
        fmap ratio [octave, fifth, majorThird, minorThird, harmonicSeventh, majorSeventh, semitone]
          @?= [2, 3 % 2, 5 % 4, 6 % 5, 7 % 4, 15 % 8, 16 % 15]
        fmap ratio [syntonicComma, diesis, septimalComma] @?= [81 % 80, 128 % 125, 64 % 63],
      testCase "stacking intervals multiplies their ratios" $
        forM_ [(x, y) | x <- named, y <- named] $ \(x, y) ->
          ratio (addAxes x y) @?= ratio x * ratio y,
      testCase "equal temperament gives each named interval its nearest semitone" $
        forM_ named $ \interval ->
          temper interval @?= round (semitones interval),
      testCase "every interval is its semitones and commas, in one way" $
        forM_ sample $ \interval -> do
          applyMap fromCommas (commasOf interval) @?= interval
          commasOf (applyMap fromCommas interval) @?= interval
          axisA (commasOf interval) @?= temper interval,
      testCase "the pure stack of thirds tempers to 10, 7, 4 and an octave" $
        temperChoice pureTetrads @?= MkAxes4 10 7 4 12,
      testCase "tempering the pure reading is the semitone reading, on every tiling" $ do
        faces <- loadFaces
        forM_ allTilings $ \tiling ->
          forM_ (concat (tilingCorners faces tiling)) $ \point ->
            temper (intervalAt pureTetrads point) @?= label (temperChoice pureTetrads) point,
      testCase "on the shipped tiling twelve notes come in more than one tuning" $ do
        faces <- loadFaces
        let corners = Set.toList (Set.fromList (concat (tilingCorners faces TilingCutAndProject)))
            tunings =
              Map.fromListWith
                Set.union
                [ (temper interval, Set.singleton interval)
                  | point <- corners,
                    let interval = intervalAt pureStack point
                ]
            several = Map.filter ((> 1) . Set.size) tunings
        temperChoice pureStack @?= MkAxes4 10 7 4 0
        Map.size several @?= 12
        -- Two tunings of one note differ by commas only.
        forM_ (Map.elems several) $ \intervals ->
          forM_ (Set.toList intervals) $ \interval ->
            axisA (commasOf (addAxes interval (negated (Set.findMin intervals)))) @?= 0,
      testCase "the nearest semitone is within half a semitone, decided from the ratio" $
        forM_ wide $ \interval -> do
          let nearest = nearestSemitones interval
              power = intervalRatio interval ^ (24 :: Int)
          assertBool (show interval) (2 ^^ (2 * nearest - 1) < power && power < 2 ^^ (2 * nearest + 1)),
      testCase "a tuned note is in the piano's range, within 50 cents of its pitch" $
        forM_ [(base, interval) | base <- [21, 60, 108], interval <- wide] $ \(base, interval) -> do
          let tuned = tunedNote base interval
              sounded = fromInteger (tnMidi tuned - base) + tnCents tuned / 100
          assertBool (show (base, interval, tuned)) (lowestNote <= tnMidi tuned && tnMidi tuned <= highestNote)
          assertBool (show (base, interval, tuned)) (abs (tnCents tuned) < 50)
          -- The pitch it reports is the pitch of the folded interval.
          assertBool
            (show (base, interval, tuned))
            (abs (intervalSemitones (tnInterval tuned) - sounded) < 1e-4)
          -- Folding moved the interval by whole octaves only.
          let MkAxes4 _ threes fives sevens = tnInterval tuned
              MkAxes4 _ threes' fives' sevens' = interval
          (threes, fives, sevens) @?= (threes', fives', sevens')
          -- The note equal temperament gives it moved by the same octaves, so
          -- it is as far from the nearest note as before the fold.
          tnTempered tuned - tnMidi tuned @?= temper interval - nearestSemitones interval
          tnTempered tuned @?= base + temper (tnInterval tuned),
      testCase "the menu has 36 pure choices, named by their ratios, the stack of thirds first" $ do
        let options = intervalOptions TonnetzStructurePure
        length options @?= 36
        fmap (intervalOptionLabel TonnetzStructurePure) (take 1 options) @?= ["7:4, 3:2, 5:4, 1:1"]
        Set.size (Set.fromList (fmap (intervalOptionLabel TonnetzStructurePure) options)) @?= 36
        forM_ options $ \option ->
          assertBool (show option) (isJust (pureChoice option))
        assertBool "a power beyond the limit is refused" (isNothing (pureChoice (replicate 16 13)))
        assertBool "three numbers are refused" (isNothing (pureChoice [1, 2, 3])),
      testCase "the pure tiling starts on the base note, untuned" $ do
        faces <- loadFaces
        let tiling = computePureTiling pureStack 60 faces
        case Map.lookup (TonnetzCoordinate 0 0 0 0) (tcVertexNotes tiling) of
          Nothing -> assertFailure "the origin is not a corner"
          Just origin -> (vnMidi origin, vnCents origin, vnRatio origin) @?= (60, 0, Just "1:1"),
      testCase "near the start the pure tiling sounds the Tetrads notes, a few cents away" $ do
        faces <- loadFaces
        let tiling = computePureTiling pureStack 60 faces
            near =
              [ (point, note)
                | (TonnetzCoordinate a b c d, note) <- Map.toList (tcVertexNotes tiling),
                  let point = MkAxes4 (toInteger a) (toInteger b) (toInteger c) (toInteger d),
                  abs a + abs b + abs c + abs d <= 1
              ]
        -- The start and a step each way along each axis; the fourth axis is a
        -- unison, so its two steps are the base note again.
        length near @?= 9
        forM_ near $ \(point, note) ->
          toInteger (vnMidi note) @?= 60 + label (temperChoice pureStack) point
        Set.fromList [vnCents note | (_, note) <- near]
          @?= Set.fromList [0, 1.955, -1.955, -13.686, 13.686, -31.174, 31.174],
      testCase "every corner of every tiling at every level is in range and within 50 cents" $ do
        faces <- loadFaces
        forM_ allTilings $ \tiling ->
          forM_ allLevels $ \level -> do
            let result =
                  computePureTiling
                    (composeMap pureStack (levelMap tiling level))
                    60
                    (tilingFaces faces tiling)
            forM_ (Map.elems (tcVertexNotes result)) $ \note -> do
              assertBool (show (tiling, level, note)) (inRange (vnMidi note))
              assertBool (show (tiling, level, note)) (abs (vnCents note) < 50)
              -- The note equal temperament gives is within reach of an MPE bend.
              assertBool (show (tiling, level, note)) (abs (vnTempered note - vnMidi note) <= 48)
            forM_ (tcPolygons result) $ \polygon ->
              do
                length (psCents polygon) @?= length (psMidiNotes polygon)
                length (psTempered polygon) @?= length (psMidiNotes polygon)
    ]
  where
    inRange midi = lowestNote <= toInteger midi && toInteger midi <= highestNote

-- | The stack of thirds with a unison on the fourth axis: it tempers to the
--   instrument's Tetrads choice 10-7-4-0.
pureStack :: LatticeMap
pureStack = MkLatticeMap harmonicSeventh fifth majorThird zeroAxes

named :: [Axes4 Integer]
named =
  [ octave,
    fifth,
    majorThird,
    minorThird,
    harmonicSeventh,
    majorSeventh,
    semitone,
    syntonicComma,
    diesis,
    septimalComma
  ]

sample :: [Axes4 Integer]
sample = [MkAxes4 a b c d | a <- range, b <- range, c <- range, d <- range]
  where
    range = [-2 .. 2]

-- | Intervals far enough out to need folding from any base note.
wide :: [Axes4 Integer]
wide = [MkAxes4 a b c d | a <- range, b <- range, c <- range, d <- range]
  where
    range = [-9, -4, -1, 0, 1, 3, 8]

negated :: Axes4 Integer -> Axes4 Integer
negated (MkAxes4 a b c d) = MkAxes4 (negate a) (negate b) (negate c) (negate d)

ratio :: Axes4 Integer -> Rational
ratio (MkAxes4 a b c d) = 2 ^^ a * 3 ^^ b * 5 ^^ c * 7 ^^ d

-- | The size of an interval in equal-tempered semitones, not rounded.
semitones :: Axes4 Integer -> Double
semitones interval = 12 * logBase 2 (fromRational (ratio interval))

loadFaces :: IO [TonnetzFace]
loadFaces = do
  faces <- loadAmmannBeeknerGeometry >>= either assertFailure pure
  assertBool "the geometry has no tiles" (not (null faces))
  pure faces
