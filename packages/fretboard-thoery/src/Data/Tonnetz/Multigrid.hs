-- | Tilings as duals of multigrids (de Bruijn).
--
--   A grid is a family of parallel, evenly spaced lines.  Several grids laid
--   over each other cut the plane into regions; each region is a point of the
--   tiling and each place where lines cross is a tile.  Crossing a line of a
--   grid moves by that grid's step in the lattice, so a tile where @n@ lines
--   meet has @2n@ sides: two lines give a rhombus, three a hexagon, four an
--   octagon.
--
--   Only the search for crossings is done here, in floating point.  The tile
--   at a crossing is the extracted 'zonogon' walk, proved closed in
--   @Tonnetz.Proof.Walk@.
module Data.Tonnetz.Multigrid
  ( Grid (..),
    multigridTiles,
  )
where

import Data.Fixed (mod')
import Data.List (sortOn, tails)
import qualified Data.Map.Strict as Map
import Tonnetz.Lattice (Axes4, addAxes, zeroAxes)
import Tonnetz.Signature (scaleAxes)
import Tonnetz.Walk (corners, negateAxes, zonogon)

data Grid = Grid
  { -- | The direction its lines are counted in, in degrees.
    gridAngle :: !Double,
    -- | The distance between neighbouring lines.
    gridSpacing :: !Double,
    -- | How far the lines are shifted, as a fraction of the spacing.
    gridOffset :: !Double,
    -- | The lattice move made by crossing one line.
    gridStep :: !(Axes4 Integer)
  }
  deriving (Eq, Show)

-- | The tiles for every crossing within a distance of the centre, each as its
--   corners in order round the tile.
multigridTiles :: Double -> [Grid] -> [[Axes4 Integer]]
multigridTiles radius grids = fmap (tileAt grids) (crossings radius grids)

-- | Every point where two or more lines cross, once each.
crossings :: Double -> [Grid] -> [(Double, Double)]
crossings radius grids =
  Map.elems
    ( Map.fromList
        [ (key point, point)
          | (first : rest) <- tails grids,
            second <- rest,
            point@(x, y) <- meet first second,
            x * x + y * y <= radius * radius
        ]
    )
  where
    key :: (Double, Double) -> (Integer, Integer)
    key (x, y) = (round (x * 1e6), round (y * 1e6))
    meet first second
      | abs det < 1e-9 = []
      | otherwise =
          [ ((c1 * ny2 - c2 * ny1) / det, (nx1 * c2 - nx2 * c1) / det)
            | k <- counts first,
              l <- counts second,
              let c1 = level first k,
              let c2 = level second l
          ]
      where
        (nx1, ny1) = normal first
        (nx2, ny2) = normal second
        det = nx1 * ny2 - ny1 * nx2
    counts :: Grid -> [Integer]
    counts grid =
      [ ceiling (negate radius / gridSpacing grid - gridOffset grid)
        .. floor (radius / gridSpacing grid - gridOffset grid)
      ]
    level grid k = gridSpacing grid * (fromInteger k + gridOffset grid)

-- | The tile at a crossing.  Walking once round the crossing passes each line
--   through it twice, in opposite senses; the first half of the way gives the
--   steps and 'zonogon' closes the walk.
tileAt :: [Grid] -> (Double, Double) -> [Axes4 Integer]
tileAt grids (x, y) =
  case rays of
    [] -> []
    ((firstAngle, _) : _) ->
      let lastAngle = maximum (fmap fst rays) + 180
          towards = radians ((firstAngle + lastAngle - 360) / 2)
       in corners (zonogon (fmap snd rays)) (startPoint (cos towards, sin towards))
  where
    readings =
      [ (grid, reading, abs (reading - fromInteger (round reading)) < 1e-7)
        | grid <- grids,
          let (nx, ny) = normal grid,
          let reading = (x * nx + y * ny) / gridSpacing grid - gridOffset grid
      ]
    rays =
      sortOn
        fst
        [ ray
          | (grid, _, True) <- readings,
            ray <-
              [ ((gridAngle grid - 90) `mod'` 360, gridStep grid),
                ((gridAngle grid + 90) `mod'` 360, negateAxes (gridStep grid))
              ],
            fst ray < 180
        ]
    -- The lattice point of the region the walk starts in.
    startPoint (dx, dy) =
      foldr
        addAxes
        zeroAxes
        [ scaleAxes (count grid reading onLine) (gridStep grid)
          | (grid, reading, onLine) <- readings
        ]
      where
        count :: Grid -> Double -> Bool -> Integer
        count grid reading onLine
          | onLine =
              let (nx, ny) = normal grid
               in round reading + (if dx * nx + dy * ny > 0 then 1 else 0)
          | otherwise = ceiling reading

normal :: Grid -> (Double, Double)
normal grid = (cos angle, sin angle)
  where
    angle = radians (gridAngle grid)

radians :: Double -> Double
radians degrees = degrees * pi / 180
