module Tonnetz.Triads where

data Triad = MkTriad {triadRoot :: Integer, triadMajor :: Bool}
  deriving (Eq, Ord, Show)

triadNotes :: Triad -> [Integer]
triadNotes (MkTriad r q) =
  if q then [r, r + 4, r + 7] else [r, r + 3, r + 7]

parallel :: Triad -> Triad
parallel (MkTriad r q) = MkTriad r (not q)

leading :: Triad -> Triad
leading (MkTriad r q) =
  if q then MkTriad (r + 4) False else MkTriad (r - 4) True

relative :: Triad -> Triad
relative (MkTriad r q) =
  if q then MkTriad (r - 3) False else MkTriad (r + 3) True

data Edge
  = First
  | Second
  | Third
  deriving (Eq, Ord, Show)

data Corner = MkCorner
  { cornerColumn :: Integer,
    cornerRow :: Integer,
    cornerUp :: Bool
  }
  deriving (Eq, Ord, Show)

cross :: Edge -> Corner -> Corner
cross First (MkCorner i j u) = MkCorner i j (not u)
cross Second (MkCorner i j u) =
  if u then MkCorner (i + 1) j False else MkCorner (i - 1) j True
cross Third (MkCorner i j u) =
  if u then MkCorner i (j - 1) False else MkCorner i (j + 1) True

transform :: Edge -> Triad -> Triad
transform First = parallel
transform Second = leading
transform Third = relative

triadAt :: Integer -> Corner -> Triad
triadAt base (MkCorner i j u) = MkTriad (base + 3 * j + 4 * i) u

data Hexagon = MkHexagon
  { hexagonColumn :: Integer,
    hexagonRow :: Integer
  }
  deriving (Eq, Ord, Show)

hexagonCorners :: Hexagon -> [Corner]
hexagonCorners (MkHexagon p q) =
  [ MkCorner p q True,
    MkCorner p q False,
    MkCorner (p - 1) q True,
    MkCorner (p - 1) (q - 1) False,
    MkCorner (p - 1) (q - 1) True,
    MkCorner p (q - 1) False
  ]

cornerHexagons :: Corner -> [Hexagon]
cornerHexagons (MkCorner i j True) =
  [MkHexagon i j, MkHexagon (i + 1) j, MkHexagon (i + 1) (j + 1)]
cornerHexagons (MkCorner i j False) =
  [MkHexagon i j, MkHexagon (i + 1) (j + 1), MkHexagon i (j + 1)]

hexagonNote :: Integer -> Hexagon -> Integer
hexagonNote base (MkHexagon p q) = base + 3 * q + 4 * p
