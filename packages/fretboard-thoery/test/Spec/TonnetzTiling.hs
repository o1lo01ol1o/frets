{-# LANGUAGE DataKinds #-}

module Spec.TonnetzTiling (tests) where

import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Mod (Mod)
import Data.Tonnetz.AmmannBeekner
  ( PolygonSummary (..),
    TonnetzComputation (..),
    VertexNote (..),
    computeTiling,
  )
import Data.Tonnetz.Geometry
  ( TonnetzCoordinate (..),
    TonnetzFace (..),
    loadAmmannBeeknerGeometry,
  )
import Modulation (Degree)
import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Lattice (Axes4 (MkAxes4))
import Tonnetz.Register (foldNote)
import Tonnetz.Tiling (Axis (..), pitchAt, tileChord)

-- | The running tiling code against the functions extracted from Agda.
--
--   @Tonnetz.Proof.Tiling@ proves facts about 'pitchAt' and 'tileChord'.  These
--   tests check that 'computeTiling' computes the same pitches on the shipped
--   geometry, so those facts apply to what the instrument plays.
tests :: TestTree
tests =
  testGroup
    "Tonnetz tiling against the extracted model"
    [ testCase "every tile of the geometry is a rhombus on two lattice axes" $ do
        faces <- loadFaces
        mapM_ (\face -> either assertFailure (const (pure ())) (rhombusOf face)) faces,
      testCase "every vertex pitch equals the extracted pitchAt" $ do
        faces <- loadFaces
        mapM_ (uncurry (checkVertices faces)) settings,
      testCase "every tile chord equals the extracted tileChord" $ do
        faces <- loadFaces
        mapM_ (uncurry (checkTiles faces)) settings
    ]

type Intervals = (Mod 7, Mod 7, Mod 7, Mod 7)

-- | Every mode degree, with the interval choices the structures offer: the
--   tetrad stack and two triadic ones.
settings :: [(Degree, Intervals)]
settings =
  [ (degree, intervals)
    | degree <- [minBound .. maxBound],
      intervals <- [(6, 4, 2, 0), (4, 2, 1, 0), (5, 3, 2, 1)]
  ]

baseMidi :: Int
baseMidi = 60

-- | The shipped geometry.  An empty one would make every check below pass
--   without checking anything, so it is refused.
loadFaces :: IO [TonnetzFace]
loadFaces = do
  faces <- loadAmmannBeeknerGeometry >>= either assertFailure pure
  assertBool "the geometry has no tiles" (not (null faces))
  pure faces

toPoint :: TonnetzCoordinate -> Axes4 Integer
toPoint (TonnetzCoordinate a b c d) =
  MkAxes4 (toInteger a) (toInteger b) (toInteger c) (toInteger d)

-- | The interval the running code assigns to each axis, read off its output
--   for the origin and the four unit steps.
choiceOf :: Degree -> Intervals -> Either String (Axes4 Integer)
choiceOf degree intervals =
  MkAxes4
    <$> stepAlong (TonnetzCoordinate 1 0 0 0)
    <*> stepAlong (TonnetzCoordinate 0 1 0 0)
    <*> stepAlong (TonnetzCoordinate 0 0 1 0)
    <*> stepAlong (TonnetzCoordinate 0 0 0 1)
  where
    origin = TonnetzCoordinate 0 0 0 0
    units =
      [ TonnetzCoordinate 1 0 0 0,
        TonnetzCoordinate 0 1 0 0,
        TonnetzCoordinate 0 0 1 0,
        TonnetzCoordinate 0 0 0 1
      ]
    probe = computeTiling degree intervals baseMidi [TonnetzFace [] (origin : units)]
    stepAlong unit = subtract <$> midiAt origin <*> midiAt unit
    midiAt coord =
      maybe
        (Left ("no note computed at " <> show coord))
        (Right . toInteger . vnMidi)
        (Map.lookup coord (tcVertexNotes probe))

-- | The base point and the two axes of a tile, or why it is not a rhombus.
rhombusOf :: TonnetzFace -> Either String (Axes4 Integer, Axis, Axis)
rhombusOf face =
  case (lows, [axis | (axis, lo, hi) <- zip3 axes lows highs, lo /= hi]) of
    ([a, b, c, d], [first, second])
      | sort corners == sort (fmap (zipWith (+) lows) expected) ->
          Right (toPoint (TonnetzCoordinate a b c d), first, second)
      where
        expected = fmap offsets [[], [first], [second], [first, second]]
        offsets moved = [if any (sameAxis axis) moved then 1 else 0 | axis <- axes]
    _ -> Left ("not a rhombus on two axes: " <> show (tfVertexCoords face))
  where
    corners = [[tcA v, tcB v, tcC v, tcD v] | v <- tfVertexCoords face]
    lows = foldr (zipWith min) (repeat maxBound) corners
    highs = foldr (zipWith max) (repeat minBound) corners
    axes = [AxisA, AxisB, AxisC, AxisD]

sameAxis :: Axis -> Axis -> Bool
sameAxis AxisA AxisA = True
sameAxis AxisB AxisB = True
sameAxis AxisC AxisC = True
sameAxis AxisD AxisD = True
sameAxis _ _ = False

checkVertices :: [TonnetzFace] -> Degree -> Intervals -> Assertion
checkVertices faces degree intervals = do
  choice <- either assertFailure pure (choiceOf degree intervals)
  let computation = computeTiling degree intervals baseMidi faces
  mapM_
    ( \note ->
        assertEqual
          (show (degree, intervals, vnCoordinate note))
          (foldNote (pitchAt choice (toInteger baseMidi) (toPoint (vnCoordinate note))))
          (toInteger (vnMidi note))
    )
    (Map.elems (tcVertexNotes computation))

checkTiles :: [TonnetzFace] -> Degree -> Intervals -> Assertion
checkTiles faces degree intervals = do
  choice <- either assertFailure pure (choiceOf degree intervals)
  let computation = computeTiling degree intervals baseMidi faces
  mapM_
    ( \(face, polygon) -> do
        (base, first, second) <- either assertFailure pure (rhombusOf face)
        assertEqual
          (show (degree, intervals, tfVertexCoords face))
          (sort (fmap foldNote (tileChord choice (toInteger baseMidi) first second base)))
          (sort (fmap toInteger (psMidiNotes polygon)))
    )
    (zip faces (tcPolygons computation))
