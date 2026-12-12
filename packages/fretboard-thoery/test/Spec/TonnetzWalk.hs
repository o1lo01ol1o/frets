module Spec.TonnetzWalk (tests) where

import Data.List (sort)
import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Lattice (Axes4 (MkAxes4), label, zeroAxes)
import Tonnetz.Tiling (Axis (..), pitchAt, tileChord, unitAxes)
import Tonnetz.Walk
  ( LatticeMap (MkLatticeMap),
    applyMap,
    corners,
    pullChoice,
    total,
    walk,
    walkChord,
    walkEnd,
  )

-- | Tiles as closed walks and maps of lattices, extracted from Agda.
--   @Tonnetz.Proof.Walk@ proves each fact for every input; these tests check
--   that the extracted Haskell computes the same on samples.
tests :: TestTree
tests =
  testGroup
    "Tonnetz walks"
    [ testCase "a rhombus walked round its edges has the corners of the rhombus tile" $
        mapM_
          ( \(first, second, point) ->
              sort (walkChord choice 60 (rhombusWalk first second) point)
                @?= sort (tileChord choice 60 first second point)
          )
          [(first, second, point) | (first, second) <- axisPairs, point <- points],
      testCase "the chord on a walk is its first note walked along the labelled edges" $
        mapM_
          ( \(edges, point) ->
              walkChord choice 60 edges point
                @?= walk (fmap (label choice) edges) (pitchAt choice 60 point)
          )
          [(edges, point) | edges <- shapes, point <- points],
      testCase "round a closed walk the intervals add up to nothing" $
        mapM_
          ( \edges -> do
              walkEnd edges zeroAxes @?= zeroAxes
              total (fmap (label choice) edges) @?= 0
          )
          shapes,
      testCase "a fifth and a major third make the major and the minor triangle" $ do
        walkChord fifthAndThird 60 upTriangle zeroAxes @?= [60, 67, 64]
        walkChord fifthAndThird 60 downTriangle zeroAxes @?= [60, 53, 56],
      testCase "a map of lattices pulls the choice back" $
        mapM_
          ( \point ->
              label choice (applyMap quarterTurn point)
                @?= label (pullChoice quarterTurn choice) point
          )
          points,
      testCase "a map of lattices carries walks to walks" $
        mapM_
          ( \(edges, point) ->
              fmap (applyMap quarterTurn) (corners edges point)
                @?= corners (fmap (applyMap quarterTurn) edges) (applyMap quarterTurn point)
          )
          [(edges, point) | edges <- shapes, point <- points]
    ]

choice :: Axes4 Integer
choice = MkAxes4 11 7 4 1

points :: [Axes4 Integer]
points =
  [ MkAxes4 a b c d
    | a <- [-2, 0, 3],
      b <- [-1, 2],
      c <- [-3, 1],
      d <- [0, 2]
  ]

axisPairs :: [(Axis, Axis)]
axisPairs =
  [(AxisA, AxisB), (AxisA, AxisC), (AxisA, AxisD), (AxisB, AxisC), (AxisB, AxisD), (AxisC, AxisD)]

minus :: Axes4 Integer -> Axes4 Integer
minus (MkAxes4 a b c d) = MkAxes4 (negate a) (negate b) (negate c) (negate d)

rhombusWalk :: Axis -> Axis -> [Axes4 Integer]
rhombusWalk first second =
  [unitAxes first, unitAxes second, minus (unitAxes first), minus (unitAxes second)]

fifthAndThird :: Axes4 Integer
fifthAndThird = MkAxes4 7 0 4 0

upTriangle :: [Axes4 Integer]
upTriangle = [MkAxes4 1 0 0 0, MkAxes4 (-1) 0 1 0, MkAxes4 0 0 (-1) 0]

downTriangle :: [Axes4 Integer]
downTriangle = fmap minus upTriangle

-- | Closed walks of three, four and six edges.
shapes :: [[Axes4 Integer]]
shapes =
  [upTriangle, downTriangle]
    <> fmap (uncurry rhombusWalk) axisPairs
    <> [hexagon]
  where
    hexagon =
      [ unitAxes AxisA,
        unitAxes AxisB,
        unitAxes AxisC,
        minus (unitAxes AxisA),
        minus (unitAxes AxisB),
        minus (unitAxes AxisC)
      ]

-- | A map that sends each axis to the next and the last to minus the first.
quarterTurn :: LatticeMap
quarterTurn =
  MkLatticeMap (unitAxes AxisB) (unitAxes AxisC) (unitAxes AxisD) (minus (unitAxes AxisA))
