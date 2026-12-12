-- | The Ammann–Beenker tiling grown by substitution.
--
--   The rule, its maps and its seed are extracted from Agda
--   (@Tonnetz.Inflation@).  This module only repeats the rule and joins the
--   half squares back into squares.
module Data.Tonnetz.Substitution
  ( substitutionTiles,
  )
where

import qualified Data.Map.Strict as Map
import Tonnetz.Inflation
  ( Shape (Half, Rhombus),
    Tile (tileShape),
    seed,
    substituteAll,
    tileCorners,
  )
import Tonnetz.Lattice (Axes4)

-- | The tiles after a number of substitutions of the seed, each as its
--   corners in order.  Half squares at the rim whose other half lies outside
--   the patch are left out.
substitutionTiles :: Int -> [[Axes4 Integer]]
substitutionTiles levels = rhombi <> squares
  where
    tiles = iterate substituteAll seed !! max 0 levels
    rhombi = [tileCorners tile | tile <- tiles, tileShape tile == Rhombus]
    halves =
      Map.fromListWith
        (<>)
        [ ((start, end), [rightAngle])
          | tile <- tiles,
            tileShape tile == Half,
            [start, rightAngle, end] <- [tileCorners tile]
        ]
    squares =
      [ [start, first, end, second]
        | ((start, end), [first, second]) <- Map.toList halves
      ]
