{-# OPTIONS --erasure #-}
-- The Ammann–Beenker tiling by substitution.
--
-- The four axes are drawn an eighth of a turn apart.  Turning the picture by
-- an eighth, mirroring it and inflating it by 1 + √2 are all maps of the
-- lattice.  A tile is a shape, a frame (a turn or mirror) and a place.
-- Substituting a tile inflates its place and puts the smaller tiles of its
-- shape's rule inside it.
--
-- The shapes are the rhombus and half a square.  A square is two halves that
-- meet along its diagonal; the halves of one square can come from two
-- different parent tiles.
--
-- Extracted to Haskell.  Tonnetz.Proof.Inflation checks the maps and the
-- rules; a Haskell test checks the tiling against the cut-and-project one.
module Tonnetz.Inflation where

open import Haskell.Prelude

open import Tonnetz.Lattice
open import Tonnetz.Walk

-- An eighth of a turn: each axis goes to the next, the last to minus the first.
turn : LatticeMap
turn = MkLatticeMap (MkAxes4 0 1 0 0) (MkAxes4 0 0 1 0) (MkAxes4 0 0 0 1) (MkAxes4 (-1) 0 0 0)

{-# COMPILE AGDA2HS turn #-}

turn2 : LatticeMap
turn2 = composeMap turn turn

{-# COMPILE AGDA2HS turn2 #-}

turn3 : LatticeMap
turn3 = composeMap turn turn2

{-# COMPILE AGDA2HS turn3 #-}

turn4 : LatticeMap
turn4 = composeMap turn2 turn2

{-# COMPILE AGDA2HS turn4 #-}

turn5 : LatticeMap
turn5 = composeMap turn turn4

{-# COMPILE AGDA2HS turn5 #-}

turn6 : LatticeMap
turn6 = composeMap turn2 turn4

{-# COMPILE AGDA2HS turn6 #-}

turn7 : LatticeMap
turn7 = composeMap turn3 turn4

{-# COMPILE AGDA2HS turn7 #-}

-- The mirror that swaps the first and third axes and keeps the second.
mirror : LatticeMap
mirror = MkLatticeMap (MkAxes4 0 0 1 0) (MkAxes4 0 1 0 0) (MkAxes4 1 0 0 0) (MkAxes4 0 0 0 (-1))

{-# COMPILE AGDA2HS mirror #-}

-- Inflation by 1 + √2: each axis goes to itself plus its two neighbours.
inflate : LatticeMap
inflate =
  MkLatticeMap (MkAxes4 1 1 0 (-1)) (MkAxes4 1 1 1 0) (MkAxes4 0 1 1 1) (MkAxes4 (-1) 0 1 1)

{-# COMPILE AGDA2HS inflate #-}

-- Deflation by 1 + √2, which undoes inflation: the two neighbours minus the
-- axis itself.
deflate : LatticeMap
deflate =
  MkLatticeMap (MkAxes4 (-1) 1 0 (-1)) (MkAxes4 1 (-1) 1 0) (MkAxes4 0 1 (-1) 1)
    (MkAxes4 (-1) 0 1 (-1))

{-# COMPILE AGDA2HS deflate #-}

-- The same for axes drawn a fifth of a turn apart, where the fifth direction
-- is minus the sum of the four.  One scale up is the golden ratio.
turnFive : LatticeMap
turnFive =
  MkLatticeMap (MkAxes4 0 1 0 0) (MkAxes4 0 0 1 0) (MkAxes4 0 0 0 1)
    (MkAxes4 (-1) (-1) (-1) (-1))

{-# COMPILE AGDA2HS turnFive #-}

inflateFive : LatticeMap
inflateFive =
  MkLatticeMap (MkAxes4 0 0 (-1) (-1)) (MkAxes4 1 1 1 0) (MkAxes4 0 1 1 1)
    (MkAxes4 (-1) (-1) 0 0)

{-# COMPILE AGDA2HS inflateFive #-}

deflateFive : LatticeMap
deflateFive =
  MkLatticeMap (MkAxes4 (-1) 0 (-1) (-1)) (MkAxes4 1 0 1 0) (MkAxes4 0 1 0 1)
    (MkAxes4 (-1) (-1) 0 (-1))

{-# COMPILE AGDA2HS deflateFive #-}

-- And for axes drawn a twelfth of a turn apart, where the fifth direction is
-- the third minus the first.  One scale up is 2 + √3.
turnTwelve : LatticeMap
turnTwelve =
  MkLatticeMap (MkAxes4 0 1 0 0) (MkAxes4 0 0 1 0) (MkAxes4 0 0 0 1) (MkAxes4 (-1) 0 1 0)

{-# COMPILE AGDA2HS turnTwelve #-}

inflateTwelve : LatticeMap
inflateTwelve =
  MkLatticeMap (MkAxes4 2 2 0 (-1)) (MkAxes4 1 2 1 0) (MkAxes4 0 1 2 1) (MkAxes4 (-1) 0 2 2)

{-# COMPILE AGDA2HS inflateTwelve #-}

deflateTwelve : LatticeMap
deflateTwelve =
  MkLatticeMap (MkAxes4 2 (-2) 0 1) (MkAxes4 (-1) 2 (-1) 0) (MkAxes4 0 (-1) 2 (-1))
    (MkAxes4 1 0 (-2) 2)

{-# COMPILE AGDA2HS deflateTwelve #-}

data Shape : Type where
  Rhombus : Shape
  Half    : Shape

{-# COMPILE AGDA2HS Shape deriving (Eq, Show) #-}

record Tile : Type where
  no-eta-equality; pattern
  constructor MkTile
  field
    tileShape : Shape
    tileFrame : LatticeMap
    tilePlace : Axes4 Integer

open Tile public

{-# COMPILE AGDA2HS Tile #-}

-- The edges of a shape before it is turned.  The rhombus starts at a sharp
-- corner.  The half square starts at one end of the diagonal, passes the
-- right angle, and comes back along the diagonal.
shapeEdges : Shape → List (Axes4 Integer)
shapeEdges Rhombus =
  MkAxes4 1 0 0 0 ∷ MkAxes4 0 1 0 0 ∷ MkAxes4 (-1) 0 0 0 ∷ MkAxes4 0 (-1) 0 0 ∷ []
shapeEdges Half =
  MkAxes4 1 0 0 0 ∷ MkAxes4 0 0 1 0 ∷ MkAxes4 (-1) 0 (-1) 0 ∷ []

{-# COMPILE AGDA2HS shapeEdges #-}

tileEdges : Tile → List (Axes4 Integer)
tileEdges tile = map (applyMap (tileFrame tile)) (shapeEdges (tileShape tile))

{-# COMPILE AGDA2HS tileEdges #-}

tileCorners : Tile → List (Axes4 Integer)
tileCorners tile = corners (tileEdges tile) (tilePlace tile)

{-# COMPILE AGDA2HS tileCorners #-}

-- The smaller tiles inside an inflated tile that is not turned and sits at
-- the origin.  A rhombus holds three rhombi and four halves; a half holds two
-- rhombi and three halves.
children : Shape → List Tile
children Rhombus =
    MkTile Rhombus identityMap (MkAxes4 0 0 0 0)
  ∷ MkTile Rhombus turn2 (MkAxes4 1 1 0 (-1))
  ∷ MkTile Rhombus turn4 (MkAxes4 2 2 1 (-1))
  ∷ MkTile Half (composeMap turn7 mirror) (MkAxes4 1 0 0 0)
  ∷ MkTile Half identityMap (MkAxes4 0 1 0 0)
  ∷ MkTile Half (composeMap turn3 mirror) (MkAxes4 1 2 1 (-1))
  ∷ MkTile Half turn4 (MkAxes4 2 1 1 (-1))
  ∷ []
children Half =
    MkTile Half turn3 (MkAxes4 0 1 0 (-1))
  ∷ MkTile Rhombus turn3 (MkAxes4 1 1 0 (-1))
  ∷ MkTile Half turn5 (MkAxes4 1 2 0 0)
  ∷ MkTile Rhombus turn (MkAxes4 1 1 0 0)
  ∷ MkTile Half (composeMap turn4 mirror) (MkAxes4 1 1 1 0)
  ∷ []

{-# COMPILE AGDA2HS children #-}

-- A child of the rule, put inside a parent that may be turned and anywhere.
placeChild : Tile → Tile → Tile
placeChild parent child =
  MkTile
    (tileShape child)
    (composeMap (tileFrame parent) (tileFrame child))
    (addAxes
      (applyMap inflate (tilePlace parent))
      (applyMap (tileFrame parent) (tilePlace child)))

{-# COMPILE AGDA2HS placeChild #-}

substitute : Tile → List Tile
substitute tile = map (placeChild tile) (children (tileShape tile))

{-# COMPILE AGDA2HS substitute #-}

substituteAll : List Tile → List Tile
substituteAll = concatMap substitute

{-# COMPILE AGDA2HS substituteAll #-}

-- Eight rhombi round the origin: the patch every level grows from.
seed : List Tile
seed =
    MkTile Rhombus identityMap zeroAxes
  ∷ MkTile Rhombus turn zeroAxes
  ∷ MkTile Rhombus turn2 zeroAxes
  ∷ MkTile Rhombus turn3 zeroAxes
  ∷ MkTile Rhombus turn4 zeroAxes
  ∷ MkTile Rhombus turn5 zeroAxes
  ∷ MkTile Rhombus turn6 zeroAxes
  ∷ MkTile Rhombus turn7 zeroAxes
  ∷ []

{-# COMPILE AGDA2HS seed #-}
