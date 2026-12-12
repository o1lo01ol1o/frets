{-# LANGUAGE OverloadedStrings #-}

-- | The tilings the instrument offers.
--
--   Every tiling is a set of tiles whose corners are points of the same
--   four-axis lattice, so every labelling applies to every tiling.  A tiling
--   also says where the four axes are drawn.
module Data.Tonnetz.Tilings
  ( TonnetzTiling (..),
    allTilings,
    defaultTiling,
    tilingId,
    tilingLabel,
    tilingFromText,
    tilingFaces,
    tilingCorners,
    Star (..),
    tilingStar,
    drawPoint,
    pictureRadius,
    tilingScale,
    levelMap,
    levelChoice,
    levelLimit,
    allLevels,
    levelLabel,
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Tonnetz.Geometry
  ( TonnetzCoordinate (..),
    TonnetzFace (..),
    TonnetzPoint (..),
  )
import Data.Tonnetz.Multigrid (Grid (..), multigridTiles)
import Data.Tonnetz.Substitution (substitutionTiles)
import Tonnetz.Inflation
  ( deflate,
    deflateFive,
    deflateTwelve,
    inflate,
    inflateFive,
    inflateTwelve,
  )
import Tonnetz.Lattice (Axes4 (MkAxes4), addAxes)
import Tonnetz.Walk (LatticeMap, composeMap, identityMap, negateAxes, pullChoice)

data TonnetzTiling
  = -- | The shipped Ammann–Beenker patch, made by cut and project.
    TilingCutAndProject
  | -- | Ammann–Beenker grown by substitution.
    TilingSubstitution
  | -- | Four grids whose lines meet four at a time.
    TilingOctagonsSquares
  | -- | Five grids: the Penrose rhombs.
    TilingPenrose
  | -- | Six grids in general position: squares and two rhombi.
    TilingTwelvefoldRhombs
  | -- | Six grids whose lines meet six, three and two at a time.
    TilingDodecagons
  deriving (Eq, Ord, Show, Enum, Bounded)

allTilings :: [TonnetzTiling]
allTilings = [minBound .. maxBound]

defaultTiling :: TonnetzTiling
defaultTiling = TilingCutAndProject

tilingId :: TonnetzTiling -> Text
tilingId TilingCutAndProject = "ammann-beenker"
tilingId TilingSubstitution = "ammann-beenker-substitution"
tilingId TilingOctagonsSquares = "octagons-squares"
tilingId TilingPenrose = "penrose"
tilingId TilingTwelvefoldRhombs = "twelvefold-rhombs"
tilingId TilingDodecagons = "dodecagons"

tilingLabel :: TonnetzTiling -> Text
tilingLabel TilingCutAndProject = "Ammann–Beenker (cut and project)"
tilingLabel TilingSubstitution = "Ammann–Beenker (substitution)"
tilingLabel TilingOctagonsSquares = "Octagons and squares"
tilingLabel TilingPenrose = "Penrose rhombs"
tilingLabel TilingTwelvefoldRhombs = "Twelvefold rhombs"
tilingLabel TilingDodecagons = "Dodecagons, hexagons and squares"

tilingFromText :: Text -> Maybe TonnetzTiling
tilingFromText raw =
  case filter ((== T.toLower (T.strip raw)) . tilingId) allTilings of
    (tiling : _) -> Just tiling
    [] -> Nothing

-- | Where the four axes are drawn.
data Star = Star !TonnetzPoint !TonnetzPoint !TonnetzPoint !TonnetzPoint
  deriving (Eq, Show)

-- | The picture of a lattice point: the lattice mapped to the plane.
drawPoint :: Star -> Axes4 Integer -> TonnetzPoint
drawPoint (Star a b c d) (MkAxes4 ka kb kc kd) =
  TonnetzPoint
    (along tpX)
    (along tpY)
  where
    along part =
      fromInteger ka * part a
        + fromInteger kb * part b
        + fromInteger kc * part c
        + fromInteger kd * part d

-- | The length every axis is drawn at; the shipped geometry uses it.
edgeLength :: Double
edgeLength = sqrt 2 / 2

-- | How far from the centre a tile's middle may be, in drawn units.  The
--   shipped patch reaches this far.
pictureRadius :: Double
pictureRadius = 4.62

-- | Axes drawn at four angles, in degrees.
starAt :: Double -> Double -> Double -> Double -> Star
starAt a b c d = Star (arm a) (arm b) (arm c) (arm d)
  where
    arm degrees =
      TonnetzPoint
        (edgeLength * cos (degrees * pi / 180))
        (edgeLength * sin (degrees * pi / 180))

tilingStar :: TonnetzTiling -> Star
tilingStar TilingCutAndProject = starAt 0 45 90 135
tilingStar TilingSubstitution = starAt 0 45 90 135
tilingStar TilingOctagonsSquares = starAt 0 45 90 135
tilingStar TilingPenrose = starAt 0 72 144 216
tilingStar TilingTwelvefoldRhombs = starAt 0 30 60 90
tilingStar TilingDodecagons = starAt 0 30 60 90

-- | One scale up and one scale down for a tiling: the maps of the lattice
--   that enlarge and shrink its picture by the ratio of its star (1 + √2,
--   the golden ratio, or 2 + √3).  Each undoes the other
--   (@Tonnetz.Proof.Inflation@).
tilingScale :: TonnetzTiling -> (LatticeMap, LatticeMap)
tilingScale TilingCutAndProject = (inflate, deflate)
tilingScale TilingSubstitution = (inflate, deflate)
tilingScale TilingOctagonsSquares = (inflate, deflate)
tilingScale TilingPenrose = (inflateFive, deflateFive)
tilingScale TilingTwelvefoldRhombs = (inflateTwelve, deflateTwelve)
tilingScale TilingDodecagons = (inflateTwelve, deflateTwelve)

-- | The levels the instrument offers, either way from the tiling as drawn.
levelLimit :: Int
levelLimit = 2

allLevels :: [Int]
allLevels = [negate levelLimit .. levelLimit]

levelLabel :: Int -> Text
levelLabel level
  | level == 0 = "0 (as drawn)"
  | level > 0 = "+" <> T.pack (show level) <> " (" <> scales level <> " up)"
  | otherwise = T.pack (show level) <> " (" <> scales (negate level) <> " down)"
  where
    scales :: Int -> Text
    scales 1 = "one scale"
    scales n = T.pack (show n) <> " scales"

-- | The map that moves a point a number of scales up, or down if negative.
levelMap :: TonnetzTiling -> Int -> LatticeMap
levelMap tiling level =
  iterate (composeMap step) identityMap !! abs level
  where
    (up, down) = tilingScale tiling
    step = if level >= 0 then up else down

-- | The choice that makes every point sound what the point that many scales
--   up sounds under the given choice.  This is the pull-back of the choice
--   along 'levelMap' (@pullChoice-reads@).
levelChoice :: TonnetzTiling -> Int -> Axes4 Integer -> Axes4 Integer
levelChoice tiling level = pullChoice (levelMap tiling level)

-- | The tiles of a tiling, each as its lattice corners in order.  The first
--   argument is the shipped cut-and-project patch.
tilingCorners :: [TonnetzFace] -> TonnetzTiling -> [[Axes4 Integer]]
tilingCorners shipped tiling =
  case tiling of
    TilingCutAndProject -> fmap (fmap coordinatePoint . tfVertexCoords) shipped
    TilingSubstitution -> within (substitutionTiles 3)
    TilingOctagonsSquares ->
      multigrid
        [ Grid 0 1 0 axisA,
          Grid 45 (sqrt 2 / 2) 0 axisB,
          Grid 90 1 0 axisC,
          Grid 135 (sqrt 2 / 2) 0 axisD
        ]
    TilingPenrose ->
      multigrid
        ( zipWith3
            (\angle offset step -> Grid angle 1 offset step)
            [0, 72, 144, 216, 288]
            [0.137, 0.291, -0.384, 0.213, -0.257]
            fivefoldSteps
        )
    TilingTwelvefoldRhombs ->
      multigrid
        ( zipWith3
            (\angle offset step -> Grid angle 1 offset step)
            [0, 30, 60, 90, 120, 150]
            [0.137, 0.291, 0.384, 0.213, 0.457, 0.331]
            twelvefoldSteps
        )
    TilingDodecagons ->
      multigrid
        ( zipWith3
            (\angle spacing step -> Grid angle spacing 0 step)
            [0, 30, 60, 90, 120, 150]
            (cycle [1, 1 / sqrt 3])
            twelvefoldSteps
        )
  where
    star = tilingStar tiling
    within = filter (inPicture star)
    multigrid grids = within (multigridTiles (gridRadius star grids) grids)

-- | The faces of a tiling: its tiles with their drawn corners.
tilingFaces :: [TonnetzFace] -> TonnetzTiling -> [TonnetzFace]
tilingFaces shipped TilingCutAndProject = shipped
tilingFaces shipped tiling =
  [ TonnetzFace (fmap (drawPoint star) tile) (fmap pointCoordinate tile)
    | tile <- tilingCorners shipped tiling
  ]
  where
    star = tilingStar tiling

axisA, axisB, axisC, axisD :: Axes4 Integer
axisA = MkAxes4 1 0 0 0
axisB = MkAxes4 0 1 0 0
axisC = MkAxes4 0 0 1 0
axisD = MkAxes4 0 0 0 1

-- | Five directions a fifth of a turn apart add up to nothing, so the fifth
--   step is minus the sum of the other four.
fivefoldSteps :: [Axes4 Integer]
fivefoldSteps =
  [ axisA,
    axisB,
    axisC,
    axisD,
    negateAxes (addAxes axisA (addAxes axisB (addAxes axisC axisD)))
  ]

-- | Six directions a twelfth of a turn apart: the fifth is the third minus
--   the first and the sixth is the fourth minus the second.
twelvefoldSteps :: [Axes4 Integer]
twelvefoldSteps =
  [ axisA,
    axisB,
    axisC,
    axisD,
    addAxes axisC (negateAxes axisA),
    addAxes axisD (negateAxes axisB)
  ]

inPicture :: Star -> [Axes4 Integer] -> Bool
inPicture _ [] = False
inPicture star tile =
  middle tpX * middle tpX + middle tpY * middle tpY <= pictureRadius * pictureRadius
  where
    drawn = fmap (drawPoint star) tile
    middle part = sum (fmap part drawn) / fromIntegral (length drawn)

-- | How far out crossings must be searched so that no tile of the picture is
--   missed.  A region's drawn point stays within a fixed distance of a linear
--   image of the region, so the picture's radius bounds the search.
gridRadius :: Star -> [Grid] -> Double
gridRadius star grids = (pictureRadius + slack) / max 1e-6 smallestStretch
  where
    slack = 2 * edgeLength * fromIntegral (length grids)
    drawnSteps = [(grid, drawPoint star (gridStep grid)) | grid <- grids]
    entry stepPart normalPart =
      sum
        [ stepPart drawn * normalPart (gridAngle grid * pi / 180) / gridSpacing grid
          | (grid, drawn) <- drawnSteps
        ]
    a = entry tpX cos
    b = entry tpX sin
    c = entry tpY cos
    d = entry tpY sin
    sumSquares = a * a + b * b + c * c + d * d
    determinant = a * d - b * c
    smallestStretch =
      sqrt
        ( max
            0
            ( (sumSquares - sqrt (max 0 (sumSquares * sumSquares - 4 * determinant * determinant)))
                / 2
            )
        )

coordinatePoint :: TonnetzCoordinate -> Axes4 Integer
coordinatePoint (TonnetzCoordinate a b c d) =
  MkAxes4 (toInteger a) (toInteger b) (toInteger c) (toInteger d)

pointCoordinate :: Axes4 Integer -> TonnetzCoordinate
pointCoordinate (MkAxes4 a b c d) =
  TonnetzCoordinate (fromInteger a) (fromInteger b) (fromInteger c) (fromInteger d)
