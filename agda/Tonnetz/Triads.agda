{-# OPTIONS --erasure #-}

-- Triads, their three neighbour transformations, and the honeycomb they tile.
--
-- A corner of this instrument is a chord, not a pitch, and its moves do not
-- commute.  P keeps the root and fifth and moves the third; L and R each keep
-- two notes and move the third one.  The tiling is the honeycomb: three edges
-- meet at every corner, one of each kind, and every hexagon goes P, L, R, P,
-- L, R.  Tonnetz.Proof.Triads shows the triads satisfy what the hexagons
-- state, so this is a PK-net.
--
-- The roots are pitches, not pitch classes: nothing here is taken modulo 12.
module Tonnetz.Triads where

open import Haskell.Prelude

-- A major or minor triad, by the pitch of its root.
record Triad : Type where
  no-eta-equality; pattern
  constructor MkTriad
  field
    triadRoot  : Integer
    triadMajor : Bool
open Triad public
{-# COMPILE AGDA2HS Triad deriving (Eq, Ord, Show) #-}

-- The notes of a triad, from the root up.
triadNotes : Triad → List Integer
triadNotes (MkTriad r q) =
  if q then r ∷ (r + 4) ∷ (r + 7) ∷ [] else r ∷ (r + 3) ∷ (r + 7) ∷ []
{-# COMPILE AGDA2HS triadNotes #-}

-- P: C major and C minor.  The root and fifth stay.
parallel : Triad → Triad
parallel (MkTriad r q) = MkTriad r (not q)
{-# COMPILE AGDA2HS parallel #-}

-- L: C major and E minor.  The third and fifth of the major triad stay.
leading : Triad → Triad
leading (MkTriad r q) = if q then MkTriad (r + 4) False else MkTriad (r - 4) True
{-# COMPILE AGDA2HS leading #-}

-- R: C major and A minor.  The root and third of the major triad stay.
relative : Triad → Triad
relative (MkTriad r q) = if q then MkTriad (r - 3) False else MkTriad (r + 3) True
{-# COMPILE AGDA2HS relative #-}

-- The three kinds of edge of the honeycomb.
data Edge : Type where
  First  : Edge
  Second : Edge
  Third  : Edge
{-# COMPILE AGDA2HS Edge deriving (Eq, Ord, Show) #-}

-- A corner of the honeycomb.  Corners come in two kinds, one pointing each
-- way, and a column and a row place a pair of them.
record Corner : Type where
  no-eta-equality; pattern
  constructor MkCorner
  field
    cornerColumn : Integer
    cornerRow    : Integer
    cornerUp     : Bool
open Corner public
{-# COMPILE AGDA2HS Corner deriving (Eq, Ord, Show) #-}

-- Going along an edge.  Every edge joins a corner of one kind to a corner of
-- the other.
cross : Edge → Corner → Corner
cross First  (MkCorner i j u) = MkCorner i j (not u)
cross Second (MkCorner i j u) = if u then MkCorner (i + 1) j False else MkCorner (i - 1) j True
cross Third  (MkCorner i j u) = if u then MkCorner i (j - 1) False else MkCorner i (j + 1) True
{-# COMPILE AGDA2HS cross #-}

-- What each kind of edge does to a triad.
transform : Edge → Triad → Triad
transform First  = parallel
transform Second = leading
transform Third  = relative
{-# COMPILE AGDA2HS transform #-}

-- The triad at a corner: a column is a major third, a row a minor third, and
-- the kind of corner is major or minor.
triadAt : Integer → Corner → Triad
triadAt base (MkCorner i j u) = MkTriad (base + 3 * j + 4 * i) u
{-# COMPILE AGDA2HS triadAt #-}

-- A hexagon of the honeycomb, placed by a column and a row like the corners.
record Hexagon : Type where
  no-eta-equality; pattern
  constructor MkHexagon
  field
    hexagonColumn : Integer
    hexagonRow    : Integer
open Hexagon public
{-# COMPILE AGDA2HS Hexagon deriving (Eq, Ord, Show) #-}

-- The six corners of a hexagon in order round it.  Each is joined to the
-- next by an edge: First, Second, Third, First, Second, and Third back to
-- the start (Tonnetz.Proof.Triads, `hexagon-round`).
hexagonCorners : Hexagon → List Corner
hexagonCorners (MkHexagon p q) =
  MkCorner p q True
    ∷ MkCorner p q False
    ∷ MkCorner (p - 1) q True
    ∷ MkCorner (p - 1) (q - 1) False
    ∷ MkCorner (p - 1) (q - 1) True
    ∷ MkCorner p (q - 1) False
    ∷ []
{-# COMPILE AGDA2HS hexagonCorners #-}

-- The three hexagons that meet at a corner.
cornerHexagons : Corner → List Hexagon
cornerHexagons (MkCorner i j True) =
  MkHexagon i j ∷ MkHexagon (i + 1) j ∷ MkHexagon (i + 1) (j + 1) ∷ []
cornerHexagons (MkCorner i j False) =
  MkHexagon i j ∷ MkHexagon (i + 1) (j + 1) ∷ MkHexagon i (j + 1) ∷ []
{-# COMPILE AGDA2HS cornerHexagons #-}

-- The one note that the six triads of a hexagon share (`hexagon-shares`).
-- The hexagons are the pitches of the classical Tonnetz: a column is a major
-- third and a row a minor third.
hexagonNote : Integer → Hexagon → Integer
hexagonNote base (MkHexagon p q) = base + 3 * q + 4 * p
{-# COMPILE AGDA2HS hexagonNote #-}
