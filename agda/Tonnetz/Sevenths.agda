{-# OPTIONS --erasure #-}

-- Seventh chords joined by one voice moving one step, and the tiling of
-- triangles and squares they make.
--
-- The chords are the four seventh chords of a major scale: major seventh,
-- dominant seventh, minor seventh and half-diminished seventh.  Two of them
-- are joined when one voice moving a semitone or a tone turns one into the
-- other.  There are nine such edges, and they are of two sorts:
--
--   * a voice moves and keeps its place in the chord: the seventh, the third
--     or the fifth falls a semitone, or the root rises a semitone;
--   * the root rises a semitone or a tone and becomes the seventh of the
--     chord built on the old third.
--
-- A chord is four voices, each a pitch, and nothing is taken modulo 12.  A
-- corner says where a chord is: its kind, a column, and which voice is
-- lowest.  The chord at a corner sits in the octave above the note the column
-- names, so a column further on is a semitone higher.
--
-- Corners of different kinds have different edges, so this is a tiling in the
-- sense of Tonnetz.Sorted.  Tonnetz.Proof.Sevenths shows that the chords
-- satisfy what the triangles and squares state, and that the chords round a
-- tile hold the notes the tile is said to sound.
module Tonnetz.Sevenths where

open import Haskell.Prelude

-- The four kinds of seventh chord of a major scale.
data Kind : Type where
  MajorSeventh    : Kind
  DominantSeventh : Kind
  MinorSeventh    : Kind
  HalfDiminished  : Kind
{-# COMPILE AGDA2HS Kind deriving (Eq, Ord, Show) #-}

-- How far above the root the third, the fifth and the seventh of a chord are.
thirdAbove : Kind → Integer
thirdAbove MajorSeventh    = 4
thirdAbove DominantSeventh = 4
thirdAbove MinorSeventh    = 3
thirdAbove HalfDiminished  = 3
{-# COMPILE AGDA2HS thirdAbove #-}

fifthAbove : Kind → Integer
fifthAbove MajorSeventh    = 7
fifthAbove DominantSeventh = 7
fifthAbove MinorSeventh    = 7
fifthAbove HalfDiminished  = 6
{-# COMPILE AGDA2HS fifthAbove #-}

seventhAbove : Kind → Integer
seventhAbove MajorSeventh    = 11
seventhAbove DominantSeventh = 10
seventhAbove MinorSeventh    = 10
seventhAbove HalfDiminished  = 10
{-# COMPILE AGDA2HS seventhAbove #-}

-- Four voices, each a pitch, named by the part each takes in the chord.
record Voicing : Type where
  no-eta-equality; pattern
  constructor MkVoicing
  field
    voicingRoot    : Integer
    voicingThird   : Integer
    voicingFifth   : Integer
    voicingSeventh : Integer
open Voicing public
{-# COMPILE AGDA2HS Voicing deriving (Eq, Ord, Show) #-}

-- The four notes of a voicing: root, third, fifth, seventh.
voicingNotes : Voicing → List Integer
voicingNotes (MkVoicing r t f s) = r ∷ t ∷ f ∷ s ∷ []
{-# COMPILE AGDA2HS voicingNotes #-}

-- Every voice moved by the same amount.
raise : Integer → Voicing → Voicing
raise low (MkVoicing r t f s) = MkVoicing (low + r) (low + t) (low + f) (low + s)
{-# COMPILE AGDA2HS raise #-}

-- The nine kinds of edge.  Each is named for what happens along it in the
-- direction `lead` takes; `leadBack` is the other direction.
data Edge : Type where
  -- Major seventh to dominant seventh: the seventh falls a semitone.
  SeventhFalls    : Edge
  -- Dominant seventh to minor seventh: the third falls a semitone.
  ThirdFalls      : Edge
  -- Minor seventh to half-diminished: the fifth falls a semitone.
  FifthFalls      : Edge
  -- Major seventh to the half-diminished chord a semitone higher: the root
  -- rises a semitone and is still the root.
  RootRises       : Edge
  -- The root rises and becomes the seventh of the chord on the old third:
  -- a semitone, from B minor seventh to D dominant seventh;
  MinorToDominant : Edge
  -- a tone, from B minor seventh to D major seventh;
  MinorToMajor    : Edge
  -- a semitone, from B half-diminished to D minor seventh;
  HalfToMinor     : Edge
  -- a tone, from D dominant seventh to F sharp half-diminished;
  DominantToHalf  : Edge
  -- a tone, from D major seventh to F sharp minor seventh.
  MajorToMinor    : Edge
{-# COMPILE AGDA2HS Edge deriving (Eq, Ord, Show) #-}

-- The kind of chord an edge leaves, and the kind it reaches.
edgeFrom : Edge → Kind
edgeFrom SeventhFalls    = MajorSeventh
edgeFrom ThirdFalls      = DominantSeventh
edgeFrom FifthFalls      = MinorSeventh
edgeFrom RootRises       = MajorSeventh
edgeFrom MinorToDominant = MinorSeventh
edgeFrom MinorToMajor    = MinorSeventh
edgeFrom HalfToMinor     = HalfDiminished
edgeFrom DominantToHalf  = DominantSeventh
edgeFrom MajorToMinor    = MajorSeventh
{-# COMPILE AGDA2HS edgeFrom #-}

edgeTo : Edge → Kind
edgeTo SeventhFalls    = DominantSeventh
edgeTo ThirdFalls      = MinorSeventh
edgeTo FifthFalls      = HalfDiminished
edgeTo RootRises       = HalfDiminished
edgeTo MinorToDominant = DominantSeventh
edgeTo MinorToMajor    = MajorSeventh
edgeTo HalfToMinor     = MinorSeventh
edgeTo DominantToHalf  = HalfDiminished
edgeTo MajorToMinor    = MinorSeventh
{-# COMPILE AGDA2HS edgeTo #-}

-- The edges that leave a chord of each kind, and those that reach it.  Four
-- edges meet at a chord, and six at a minor seventh.
edgesFrom : Kind → List Edge
edgesFrom MajorSeventh    = SeventhFalls ∷ RootRises ∷ MajorToMinor ∷ []
edgesFrom DominantSeventh = ThirdFalls ∷ DominantToHalf ∷ []
edgesFrom MinorSeventh    = FifthFalls ∷ MinorToDominant ∷ MinorToMajor ∷ []
edgesFrom HalfDiminished  = HalfToMinor ∷ []
{-# COMPILE AGDA2HS edgesFrom #-}

edgesTo : Kind → List Edge
edgesTo MajorSeventh    = MinorToMajor ∷ []
edgesTo DominantSeventh = SeventhFalls ∷ MinorToDominant ∷ []
edgesTo MinorSeventh    = ThirdFalls ∷ HalfToMinor ∷ MajorToMinor ∷ []
edgesTo HalfDiminished  = FifthFalls ∷ RootRises ∷ DominantToHalf ∷ []
{-# COMPILE AGDA2HS edgesTo #-}

-- The root rises by some amount and becomes the seventh: the old third is
-- the new root, the old fifth the new third, the old seventh the new fifth.
turn : Integer → Voicing → Voicing
turn step (MkVoicing r t f s) = MkVoicing t f s (r + step)
{-# COMPILE AGDA2HS turn #-}

-- The other direction: the seventh falls and becomes the root.
turnBack : Integer → Voicing → Voicing
turnBack step (MkVoicing r t f s) = MkVoicing (s - step) r t f
{-# COMPILE AGDA2HS turnBack #-}

-- What going along an edge does to the four voices: one of them moves a
-- semitone or a tone and the other three stay.
lead : Edge → Voicing → Voicing
lead SeventhFalls (MkVoicing r t f s) = MkVoicing r t f (s - 1)
lead ThirdFalls   (MkVoicing r t f s) = MkVoicing r (t - 1) f s
lead FifthFalls   (MkVoicing r t f s) = MkVoicing r t (f - 1) s
lead RootRises    (MkVoicing r t f s) = MkVoicing (r + 1) t f s
lead MinorToDominant v = turn 1 v
lead MinorToMajor    v = turn 2 v
lead HalfToMinor     v = turn 1 v
lead DominantToHalf  v = turn 2 v
lead MajorToMinor    v = turn 2 v
{-# COMPILE AGDA2HS lead #-}

leadBack : Edge → Voicing → Voicing
leadBack SeventhFalls (MkVoicing r t f s) = MkVoicing r t f (s + 1)
leadBack ThirdFalls   (MkVoicing r t f s) = MkVoicing r (t + 1) f s
leadBack FifthFalls   (MkVoicing r t f s) = MkVoicing r t (f + 1) s
leadBack RootRises    (MkVoicing r t f s) = MkVoicing (r - 1) t f s
leadBack MinorToDominant v = turnBack 1 v
leadBack MinorToMajor    v = turnBack 2 v
leadBack HalfToMinor     v = turnBack 1 v
leadBack DominantToHalf  v = turnBack 2 v
leadBack MajorToMinor    v = turnBack 2 v
{-# COMPILE AGDA2HS leadBack #-}

-- Which voice of a chord is the lowest.  The other voices follow upwards in
-- the order root, third, fifth, seventh, so this is the chord's inversion.
data Lowest : Type where
  RootLowest    : Lowest
  SeventhLowest : Lowest
  FifthLowest   : Lowest
  ThirdLowest   : Lowest
{-# COMPILE AGDA2HS Lowest deriving (Eq, Ord, Show) #-}

-- When the root becomes the seventh, the voice below the lowest one becomes
-- the lowest: root, seventh, fifth, third, and root again.
lowestAfter : Lowest → Lowest
lowestAfter RootLowest    = SeventhLowest
lowestAfter SeventhLowest = FifthLowest
lowestAfter FifthLowest   = ThirdLowest
lowestAfter ThirdLowest   = RootLowest
{-# COMPILE AGDA2HS lowestAfter #-}

lowestBefore : Lowest → Lowest
lowestBefore RootLowest    = ThirdLowest
lowestBefore SeventhLowest = RootLowest
lowestBefore FifthLowest   = SeventhLowest
lowestBefore ThirdLowest   = FifthLowest
{-# COMPILE AGDA2HS lowestBefore #-}

-- Where a chord of some kind is: a column, and which voice is lowest.
record Cell : Type where
  no-eta-equality; pattern
  constructor MkCell
  field
    cellColumn : Integer
    cellLowest : Lowest
open Cell public
{-# COMPILE AGDA2HS Cell deriving (Eq, Ord, Show) #-}

-- A corner of the tiling: a kind of chord and where it is.
record Corner : Type where
  no-eta-equality; pattern
  constructor MkCorner
  field
    cornerKind : Kind
    cornerCell : Cell
open Corner public
{-# COMPILE AGDA2HS Corner deriving (Eq, Ord, Show) #-}

-- Going along an edge.  Where the root rises, the chord ends up a semitone
-- higher in all (a column further on) unless the lowest voice changes too.
forward : Edge → Cell → Cell
forward SeventhFalls    (MkCell x v) = MkCell x v
forward ThirdFalls      (MkCell x v) = MkCell x v
forward FifthFalls      (MkCell x v) = MkCell x v
forward RootRises       (MkCell x v) = MkCell (x + 1) v
forward MinorToDominant (MkCell x v) = MkCell x (lowestAfter v)
forward MinorToMajor    (MkCell x v) = MkCell x (lowestAfter v)
forward HalfToMinor     (MkCell x v) = MkCell x (lowestAfter v)
forward DominantToHalf  (MkCell x v) = MkCell (x + 1) (lowestAfter v)
forward MajorToMinor    (MkCell x v) = MkCell (x + 1) (lowestAfter v)
{-# COMPILE AGDA2HS forward #-}

backward : Edge → Cell → Cell
backward SeventhFalls    (MkCell x v) = MkCell x v
backward ThirdFalls      (MkCell x v) = MkCell x v
backward FifthFalls      (MkCell x v) = MkCell x v
backward RootRises       (MkCell x v) = MkCell (x - 1) v
backward MinorToDominant (MkCell x v) = MkCell x (lowestBefore v)
backward MinorToMajor    (MkCell x v) = MkCell x (lowestBefore v)
backward HalfToMinor     (MkCell x v) = MkCell x (lowestBefore v)
backward DominantToHalf  (MkCell x v) = MkCell (x - 1) (lowestBefore v)
backward MajorToMinor    (MkCell x v) = MkCell (x - 1) (lowestBefore v)
{-# COMPILE AGDA2HS backward #-}

-- The corners joined to a corner by an edge.
neighbours : Corner → List Corner
neighbours (MkCorner k c) =
  map (λ e → MkCorner (edgeTo e) (forward e c)) (edgesFrom k)
    ++ map (λ e → MkCorner (edgeFrom e) (backward e c)) (edgesTo k)
{-# COMPILE AGDA2HS neighbours #-}

-- A chord of each kind with each voice lowest, as distances above the lowest
-- pitch it may use.  All four lie within the octave from 0 to 11.
shape : Lowest → Kind → Voicing
shape RootLowest k =
  MkVoicing 0 (thirdAbove k) (fifthAbove k) (seventhAbove k)
shape SeventhLowest k =
  MkVoicing 3 (3 + thirdAbove k) (3 + fifthAbove k) (seventhAbove k - 9)
shape FifthLowest k =
  MkVoicing 6 (6 + thirdAbove k) (fifthAbove k - 6) (seventhAbove k - 6)
shape ThirdLowest k =
  MkVoicing 9 (thirdAbove k - 3) (fifthAbove k - 3) (seventhAbove k - 3)
{-# COMPILE AGDA2HS shape #-}

-- The chord at a place: its shape, in the octave above the note the column
-- names.
voicingAt : Integer → Kind → Cell → Voicing
voicingAt base k (MkCell x v) = raise (base + x) (shape v k)
{-# COMPILE AGDA2HS voicingAt #-}

cornerVoicing : Integer → Corner → Voicing
cornerVoicing base (MkCorner k c) = voicingAt base k c
{-# COMPILE AGDA2HS cornerVoicing #-}

-- The five tiles that repeat: two triangles and three squares.
data TileShape : Type where
  -- Major seventh, dominant seventh, and the minor seventh a minor third
  -- below: D major seventh, D seventh, B minor seventh.
  TriangleBelow : TileShape
  -- Half-diminished, the minor seventh a minor third above, and the major
  -- seventh a semitone below: B half-diminished, D minor seventh, B flat
  -- major seventh.
  TriangleAbove : TileShape
  -- D minor seventh, D seventh, F sharp half-diminished, F major seventh.
  SquareOfFifth : TileShape
  -- D seventh, D major seventh, F sharp minor seventh, F sharp
  -- half-diminished.
  SquareOfThird : TileShape
  -- B minor seventh, D seventh, D minor seventh, B half-diminished.
  SquareOfRoots : TileShape
{-# COMPILE AGDA2HS TileShape deriving (Eq, Ord, Show) #-}

-- A tile: which of the five it is, and where its first corner is.
record Tile : Type where
  no-eta-equality; pattern
  constructor MkTile
  field
    tileShape : TileShape
    tileCell  : Cell
open Tile public
{-# COMPILE AGDA2HS Tile deriving (Eq, Ord, Show) #-}

-- The kind of a tile's first corner.
tileKind : TileShape → Kind
tileKind TriangleBelow = MajorSeventh
tileKind TriangleAbove = HalfDiminished
tileKind SquareOfFifth = MinorSeventh
tileKind SquareOfThird = DominantSeventh
tileKind SquareOfRoots = MinorSeventh
{-# COMPILE AGDA2HS tileKind #-}

-- The corners of a tile in order round it, each joined to the next by an
-- edge and the last to the first (Tonnetz.Proof.Sevenths, `corners`).
tileCorners : Tile → List Corner
tileCorners (MkTile TriangleBelow c) =
  MkCorner MajorSeventh c
    ∷ MkCorner DominantSeventh (forward SeventhFalls c)
    ∷ MkCorner MinorSeventh (backward MinorToDominant (forward SeventhFalls c))
    ∷ []
tileCorners (MkTile TriangleAbove c) =
  MkCorner HalfDiminished c
    ∷ MkCorner MinorSeventh (forward HalfToMinor c)
    ∷ MkCorner MajorSeventh (backward MajorToMinor (forward HalfToMinor c))
    ∷ []
tileCorners (MkTile SquareOfFifth c) =
  MkCorner MinorSeventh c
    ∷ MkCorner DominantSeventh (backward ThirdFalls c)
    ∷ MkCorner HalfDiminished (forward DominantToHalf (backward ThirdFalls c))
    ∷ MkCorner MajorSeventh (backward RootRises (forward DominantToHalf (backward ThirdFalls c)))
    ∷ []
tileCorners (MkTile SquareOfThird c) =
  MkCorner DominantSeventh c
    ∷ MkCorner MajorSeventh (backward SeventhFalls c)
    ∷ MkCorner MinorSeventh (forward MajorToMinor (backward SeventhFalls c))
    ∷ MkCorner HalfDiminished (forward FifthFalls (forward MajorToMinor (backward SeventhFalls c)))
    ∷ []
tileCorners (MkTile SquareOfRoots c) =
  MkCorner MinorSeventh c
    ∷ MkCorner DominantSeventh (forward MinorToDominant c)
    ∷ MkCorner MinorSeventh (forward ThirdFalls (forward MinorToDominant c))
    ∷ MkCorner HalfDiminished (backward HalfToMinor (forward ThirdFalls (forward MinorToDominant c)))
    ∷ []
{-# COMPILE AGDA2HS tileCorners #-}

-- The notes that stay where they are all the way round a tile, read from the
-- chord at its first corner: a triad for a triangle, two notes for a square.
heldNotes : TileShape → Voicing → List Integer
heldNotes TriangleBelow (MkVoicing r t f _) = r ∷ t ∷ f ∷ []
heldNotes TriangleAbove (MkVoicing _ t f s) = t ∷ f ∷ s ∷ []
heldNotes SquareOfFifth (MkVoicing _ _ f s) = f ∷ s ∷ []
heldNotes SquareOfThird (MkVoicing _ t f _) = t ∷ f ∷ []
heldNotes SquareOfRoots (MkVoicing _ t _ s) = t ∷ s ∷ []
{-# COMPILE AGDA2HS heldNotes #-}

-- What a tile sounds: the notes every chord at its corners holds
-- (`tile-shares`).
tileNotes : Integer → Tile → List Integer
tileNotes base (MkTile q c) = heldNotes q (voicingAt base (tileKind q) c)
{-# COMPILE AGDA2HS tileNotes #-}
