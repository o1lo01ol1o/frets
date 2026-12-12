module Tonnetz.Inflation where

import Tonnetz.Lattice (Axes4 (MkAxes4), addAxes, zeroAxes)
import Tonnetz.Walk (LatticeMap (MkLatticeMap), applyMap, composeMap, corners, identityMap)

turn :: LatticeMap
turn =
  MkLatticeMap
    (MkAxes4 0 1 0 0)
    (MkAxes4 0 0 1 0)
    (MkAxes4 0 0 0 1)
    (MkAxes4 (-1) 0 0 0)

turn2 :: LatticeMap
turn2 = composeMap turn turn

turn3 :: LatticeMap
turn3 = composeMap turn turn2

turn4 :: LatticeMap
turn4 = composeMap turn2 turn2

turn5 :: LatticeMap
turn5 = composeMap turn turn4

turn6 :: LatticeMap
turn6 = composeMap turn2 turn4

turn7 :: LatticeMap
turn7 = composeMap turn3 turn4

mirror :: LatticeMap
mirror =
  MkLatticeMap
    (MkAxes4 0 0 1 0)
    (MkAxes4 0 1 0 0)
    (MkAxes4 1 0 0 0)
    (MkAxes4 0 0 0 (-1))

inflate :: LatticeMap
inflate =
  MkLatticeMap
    (MkAxes4 1 1 0 (-1))
    (MkAxes4 1 1 1 0)
    (MkAxes4 0 1 1 1)
    (MkAxes4 (-1) 0 1 1)

deflate :: LatticeMap
deflate =
  MkLatticeMap
    (MkAxes4 (-1) 1 0 (-1))
    (MkAxes4 1 (-1) 1 0)
    (MkAxes4 0 1 (-1) 1)
    (MkAxes4 (-1) 0 1 (-1))

turnFive :: LatticeMap
turnFive =
  MkLatticeMap
    (MkAxes4 0 1 0 0)
    (MkAxes4 0 0 1 0)
    (MkAxes4 0 0 0 1)
    (MkAxes4 (-1) (-1) (-1) (-1))

inflateFive :: LatticeMap
inflateFive =
  MkLatticeMap
    (MkAxes4 0 0 (-1) (-1))
    (MkAxes4 1 1 1 0)
    (MkAxes4 0 1 1 1)
    (MkAxes4 (-1) (-1) 0 0)

deflateFive :: LatticeMap
deflateFive =
  MkLatticeMap
    (MkAxes4 (-1) 0 (-1) (-1))
    (MkAxes4 1 0 1 0)
    (MkAxes4 0 1 0 1)
    (MkAxes4 (-1) (-1) 0 (-1))

turnTwelve :: LatticeMap
turnTwelve =
  MkLatticeMap
    (MkAxes4 0 1 0 0)
    (MkAxes4 0 0 1 0)
    (MkAxes4 0 0 0 1)
    (MkAxes4 (-1) 0 1 0)

inflateTwelve :: LatticeMap
inflateTwelve =
  MkLatticeMap
    (MkAxes4 2 2 0 (-1))
    (MkAxes4 1 2 1 0)
    (MkAxes4 0 1 2 1)
    (MkAxes4 (-1) 0 2 2)

deflateTwelve :: LatticeMap
deflateTwelve =
  MkLatticeMap
    (MkAxes4 2 (-2) 0 1)
    (MkAxes4 (-1) 2 (-1) 0)
    (MkAxes4 0 (-1) 2 (-1))
    (MkAxes4 1 0 (-2) 2)

data Shape
  = Rhombus
  | Half
  deriving (Eq, Show)

data Tile = MkTile
  { tileShape :: Shape,
    tileFrame :: LatticeMap,
    tilePlace :: Axes4 Integer
  }

shapeEdges :: Shape -> [Axes4 Integer]
shapeEdges Rhombus =
  [ MkAxes4 1 0 0 0,
    MkAxes4 0 1 0 0,
    MkAxes4 (-1) 0 0 0,
    MkAxes4 0 (-1) 0 0
  ]
shapeEdges Half =
  [MkAxes4 1 0 0 0, MkAxes4 0 0 1 0, MkAxes4 (-1) 0 (-1) 0]

tileEdges :: Tile -> [Axes4 Integer]
tileEdges tile =
  map (applyMap (tileFrame tile)) (shapeEdges (tileShape tile))

tileCorners :: Tile -> [Axes4 Integer]
tileCorners tile = corners (tileEdges tile) (tilePlace tile)

children :: Shape -> [Tile]
children Rhombus =
  [ MkTile Rhombus identityMap (MkAxes4 0 0 0 0),
    MkTile Rhombus turn2 (MkAxes4 1 1 0 (-1)),
    MkTile Rhombus turn4 (MkAxes4 2 2 1 (-1)),
    MkTile Half (composeMap turn7 mirror) (MkAxes4 1 0 0 0),
    MkTile Half identityMap (MkAxes4 0 1 0 0),
    MkTile Half (composeMap turn3 mirror) (MkAxes4 1 2 1 (-1)),
    MkTile Half turn4 (MkAxes4 2 1 1 (-1))
  ]
children Half =
  [ MkTile Half turn3 (MkAxes4 0 1 0 (-1)),
    MkTile Rhombus turn3 (MkAxes4 1 1 0 (-1)),
    MkTile Half turn5 (MkAxes4 1 2 0 0),
    MkTile Rhombus turn (MkAxes4 1 1 0 0),
    MkTile Half (composeMap turn4 mirror) (MkAxes4 1 1 1 0)
  ]

placeChild :: Tile -> Tile -> Tile
placeChild parent child =
  MkTile
    (tileShape child)
    (composeMap (tileFrame parent) (tileFrame child))
    ( addAxes
        (applyMap inflate (tilePlace parent))
        (applyMap (tileFrame parent) (tilePlace child))
    )

substitute :: Tile -> [Tile]
substitute tile = map (placeChild tile) (children (tileShape tile))

substituteAll :: [Tile] -> [Tile]
substituteAll = concatMap substitute

seed :: [Tile]
seed =
  [ MkTile Rhombus identityMap zeroAxes,
    MkTile Rhombus turn zeroAxes,
    MkTile Rhombus turn2 zeroAxes,
    MkTile Rhombus turn3 zeroAxes,
    MkTile Rhombus turn4 zeroAxes,
    MkTile Rhombus turn5 zeroAxes,
    MkTile Rhombus turn6 zeroAxes,
    MkTile Rhombus turn7 zeroAxes
  ]
