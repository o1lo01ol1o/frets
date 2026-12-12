module Tonnetz.Sevenths where

data Kind
  = MajorSeventh
  | DominantSeventh
  | MinorSeventh
  | HalfDiminished
  deriving (Eq, Ord, Show)

thirdAbove :: Kind -> Integer
thirdAbove MajorSeventh = 4
thirdAbove DominantSeventh = 4
thirdAbove MinorSeventh = 3
thirdAbove HalfDiminished = 3

fifthAbove :: Kind -> Integer
fifthAbove MajorSeventh = 7
fifthAbove DominantSeventh = 7
fifthAbove MinorSeventh = 7
fifthAbove HalfDiminished = 6

seventhAbove :: Kind -> Integer
seventhAbove MajorSeventh = 11
seventhAbove DominantSeventh = 10
seventhAbove MinorSeventh = 10
seventhAbove HalfDiminished = 10

data Voicing = MkVoicing
  { voicingRoot :: Integer,
    voicingThird :: Integer,
    voicingFifth :: Integer,
    voicingSeventh :: Integer
  }
  deriving (Eq, Ord, Show)

voicingNotes :: Voicing -> [Integer]
voicingNotes (MkVoicing r t f s) = [r, t, f, s]

raise :: Integer -> Voicing -> Voicing
raise low (MkVoicing r t f s) =
  MkVoicing (low + r) (low + t) (low + f) (low + s)

data Edge
  = SeventhFalls
  | ThirdFalls
  | FifthFalls
  | RootRises
  | MinorToDominant
  | MinorToMajor
  | HalfToMinor
  | DominantToHalf
  | MajorToMinor
  deriving (Eq, Ord, Show)

edgeFrom :: Edge -> Kind
edgeFrom SeventhFalls = MajorSeventh
edgeFrom ThirdFalls = DominantSeventh
edgeFrom FifthFalls = MinorSeventh
edgeFrom RootRises = MajorSeventh
edgeFrom MinorToDominant = MinorSeventh
edgeFrom MinorToMajor = MinorSeventh
edgeFrom HalfToMinor = HalfDiminished
edgeFrom DominantToHalf = DominantSeventh
edgeFrom MajorToMinor = MajorSeventh

edgeTo :: Edge -> Kind
edgeTo SeventhFalls = DominantSeventh
edgeTo ThirdFalls = MinorSeventh
edgeTo FifthFalls = HalfDiminished
edgeTo RootRises = HalfDiminished
edgeTo MinorToDominant = DominantSeventh
edgeTo MinorToMajor = MajorSeventh
edgeTo HalfToMinor = MinorSeventh
edgeTo DominantToHalf = HalfDiminished
edgeTo MajorToMinor = MinorSeventh

edgesFrom :: Kind -> [Edge]
edgesFrom MajorSeventh = [SeventhFalls, RootRises, MajorToMinor]
edgesFrom DominantSeventh = [ThirdFalls, DominantToHalf]
edgesFrom MinorSeventh =
  [FifthFalls, MinorToDominant, MinorToMajor]
edgesFrom HalfDiminished = [HalfToMinor]

edgesTo :: Kind -> [Edge]
edgesTo MajorSeventh = [MinorToMajor]
edgesTo DominantSeventh = [SeventhFalls, MinorToDominant]
edgesTo MinorSeventh = [ThirdFalls, HalfToMinor, MajorToMinor]
edgesTo HalfDiminished = [FifthFalls, RootRises, DominantToHalf]

turn :: Integer -> Voicing -> Voicing
turn step (MkVoicing r t f s) = MkVoicing t f s (r + step)

turnBack :: Integer -> Voicing -> Voicing
turnBack step (MkVoicing r t f s) = MkVoicing (s - step) r t f

lead :: Edge -> Voicing -> Voicing
lead SeventhFalls (MkVoicing r t f s) = MkVoicing r t f (s - 1)
lead ThirdFalls (MkVoicing r t f s) = MkVoicing r (t - 1) f s
lead FifthFalls (MkVoicing r t f s) = MkVoicing r t (f - 1) s
lead RootRises (MkVoicing r t f s) = MkVoicing (r + 1) t f s
lead MinorToDominant v = turn 1 v
lead MinorToMajor v = turn 2 v
lead HalfToMinor v = turn 1 v
lead DominantToHalf v = turn 2 v
lead MajorToMinor v = turn 2 v

leadBack :: Edge -> Voicing -> Voicing
leadBack SeventhFalls (MkVoicing r t f s) = MkVoicing r t f (s + 1)
leadBack ThirdFalls (MkVoicing r t f s) = MkVoicing r (t + 1) f s
leadBack FifthFalls (MkVoicing r t f s) = MkVoicing r t (f + 1) s
leadBack RootRises (MkVoicing r t f s) = MkVoicing (r - 1) t f s
leadBack MinorToDominant v = turnBack 1 v
leadBack MinorToMajor v = turnBack 2 v
leadBack HalfToMinor v = turnBack 1 v
leadBack DominantToHalf v = turnBack 2 v
leadBack MajorToMinor v = turnBack 2 v

data Lowest
  = RootLowest
  | SeventhLowest
  | FifthLowest
  | ThirdLowest
  deriving (Eq, Ord, Show)

lowestAfter :: Lowest -> Lowest
lowestAfter RootLowest = SeventhLowest
lowestAfter SeventhLowest = FifthLowest
lowestAfter FifthLowest = ThirdLowest
lowestAfter ThirdLowest = RootLowest

lowestBefore :: Lowest -> Lowest
lowestBefore RootLowest = ThirdLowest
lowestBefore SeventhLowest = RootLowest
lowestBefore FifthLowest = SeventhLowest
lowestBefore ThirdLowest = FifthLowest

data Cell = MkCell {cellColumn :: Integer, cellLowest :: Lowest}
  deriving (Eq, Ord, Show)

data Corner = MkCorner {cornerKind :: Kind, cornerCell :: Cell}
  deriving (Eq, Ord, Show)

forward :: Edge -> Cell -> Cell
forward SeventhFalls (MkCell x v) = MkCell x v
forward ThirdFalls (MkCell x v) = MkCell x v
forward FifthFalls (MkCell x v) = MkCell x v
forward RootRises (MkCell x v) = MkCell (x + 1) v
forward MinorToDominant (MkCell x v) = MkCell x (lowestAfter v)
forward MinorToMajor (MkCell x v) = MkCell x (lowestAfter v)
forward HalfToMinor (MkCell x v) = MkCell x (lowestAfter v)
forward DominantToHalf (MkCell x v) =
  MkCell (x + 1) (lowestAfter v)
forward MajorToMinor (MkCell x v) = MkCell (x + 1) (lowestAfter v)

backward :: Edge -> Cell -> Cell
backward SeventhFalls (MkCell x v) = MkCell x v
backward ThirdFalls (MkCell x v) = MkCell x v
backward FifthFalls (MkCell x v) = MkCell x v
backward RootRises (MkCell x v) = MkCell (x - 1) v
backward MinorToDominant (MkCell x v) = MkCell x (lowestBefore v)
backward MinorToMajor (MkCell x v) = MkCell x (lowestBefore v)
backward HalfToMinor (MkCell x v) = MkCell x (lowestBefore v)
backward DominantToHalf (MkCell x v) =
  MkCell (x - 1) (lowestBefore v)
backward MajorToMinor (MkCell x v) =
  MkCell (x - 1) (lowestBefore v)

neighbours :: Corner -> [Corner]
neighbours (MkCorner k c) =
  map (\e -> MkCorner (edgeTo e) (forward e c)) (edgesFrom k)
    ++ map (\e -> MkCorner (edgeFrom e) (backward e c)) (edgesTo k)

shape :: Lowest -> Kind -> Voicing
shape RootLowest k =
  MkVoicing 0 (thirdAbove k) (fifthAbove k) (seventhAbove k)
shape SeventhLowest k =
  MkVoicing
    3
    (3 + thirdAbove k)
    (3 + fifthAbove k)
    (seventhAbove k - 9)
shape FifthLowest k =
  MkVoicing
    6
    (6 + thirdAbove k)
    (fifthAbove k - 6)
    (seventhAbove k - 6)
shape ThirdLowest k =
  MkVoicing
    9
    (thirdAbove k - 3)
    (fifthAbove k - 3)
    (seventhAbove k - 3)

voicingAt :: Integer -> Kind -> Cell -> Voicing
voicingAt base k (MkCell x v) = raise (base + x) (shape v k)

cornerVoicing :: Integer -> Corner -> Voicing
cornerVoicing base (MkCorner k c) = voicingAt base k c

data TileShape
  = TriangleBelow
  | TriangleAbove
  | SquareOfFifth
  | SquareOfThird
  | SquareOfRoots
  deriving (Eq, Ord, Show)

data Tile = MkTile {tileShape :: TileShape, tileCell :: Cell}
  deriving (Eq, Ord, Show)

tileKind :: TileShape -> Kind
tileKind TriangleBelow = MajorSeventh
tileKind TriangleAbove = HalfDiminished
tileKind SquareOfFifth = MinorSeventh
tileKind SquareOfThird = DominantSeventh
tileKind SquareOfRoots = MinorSeventh

tileCorners :: Tile -> [Corner]
tileCorners (MkTile TriangleBelow c) =
  [ MkCorner MajorSeventh c,
    MkCorner DominantSeventh (forward SeventhFalls c),
    MkCorner
      MinorSeventh
      (backward MinorToDominant (forward SeventhFalls c))
  ]
tileCorners (MkTile TriangleAbove c) =
  [ MkCorner HalfDiminished c,
    MkCorner MinorSeventh (forward HalfToMinor c),
    MkCorner
      MajorSeventh
      (backward MajorToMinor (forward HalfToMinor c))
  ]
tileCorners (MkTile SquareOfFifth c) =
  [ MkCorner MinorSeventh c,
    MkCorner DominantSeventh (backward ThirdFalls c),
    MkCorner
      HalfDiminished
      (forward DominantToHalf (backward ThirdFalls c)),
    MkCorner
      MajorSeventh
      ( backward
          RootRises
          (forward DominantToHalf (backward ThirdFalls c))
      )
  ]
tileCorners (MkTile SquareOfThird c) =
  [ MkCorner DominantSeventh c,
    MkCorner MajorSeventh (backward SeventhFalls c),
    MkCorner
      MinorSeventh
      (forward MajorToMinor (backward SeventhFalls c)),
    MkCorner
      HalfDiminished
      ( forward
          FifthFalls
          (forward MajorToMinor (backward SeventhFalls c))
      )
  ]
tileCorners (MkTile SquareOfRoots c) =
  [ MkCorner MinorSeventh c,
    MkCorner DominantSeventh (forward MinorToDominant c),
    MkCorner
      MinorSeventh
      (forward ThirdFalls (forward MinorToDominant c)),
    MkCorner
      HalfDiminished
      ( backward
          HalfToMinor
          (forward ThirdFalls (forward MinorToDominant c))
      )
  ]

heldNotes :: TileShape -> Voicing -> [Integer]
heldNotes TriangleBelow (MkVoicing r t f _) = [r, t, f]
heldNotes TriangleAbove (MkVoicing _ t f s) = [t, f, s]
heldNotes SquareOfFifth (MkVoicing _ _ f s) = [f, s]
heldNotes SquareOfThird (MkVoicing _ t f _) = [t, f]
heldNotes SquareOfRoots (MkVoicing _ t _ s) = [t, s]

tileNotes :: Integer -> Tile -> [Integer]
tileNotes base (MkTile q c) =
  heldNotes q (voicingAt base (tileKind q) c)
