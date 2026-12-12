{-# OPTIONS --erasure #-}
-- Tiles as closed walks, and maps of lattices.
--
-- A tile of any shape is a walk in the lattice: a list of edges, each a
-- lattice vector, that returns to where it started.  A rhombus is the walk
-- a, b, -a, -b; a triangle is a walk of three edges.  Nothing here depends on
-- how the tiling was generated.
--
-- A map of lattices is given by where it sends each axis.  It carries tiles
-- forwards and choices backwards.
--
-- Extracted to Haskell.  Tonnetz.Proof.Walk proves what the chord on a walk
-- is and how a map of lattices acts on choices.
module Tonnetz.Walk where

open import Haskell.Prelude

open import Tonnetz.Lattice
open import Tonnetz.Signature using (scaleAxes; signatureAt; sound)
open import Tonnetz.Tiling using (pitchAt)

-- The corners of a tile: the points passed when walking its edges from a
-- starting point.  The last edge leads back to the start, so it adds none.
corners : List (Axes4 Integer) → Axes4 Integer → List (Axes4 Integer)
corners []            _     = []
corners (edge ∷ rest) point = point ∷ corners rest (addAxes edge point)

{-# COMPILE AGDA2HS corners #-}

-- Where a walk ends.  A tile is a walk that ends where it started.
walkEnd : List (Axes4 Integer) → Axes4 Integer → Axes4 Integer
walkEnd []            point = point
walkEnd (edge ∷ rest) point = walkEnd rest (addAxes edge point)

{-# COMPILE AGDA2HS walkEnd #-}

-- The opposite displacement.
negateAxes : Axes4 Integer → Axes4 Integer
negateAxes point =
  MkAxes4 (negate (axisA point)) (negate (axisB point)) (negate (axisC point))
    (negate (axisD point))

{-# COMPILE AGDA2HS negateAxes #-}

-- The tile with two sides for each given step: the steps in order, then the
-- same steps back.  Two steps give a rhombus, three a hexagon, four an
-- octagon.  This is the tile a multigrid has where that many of its lines
-- meet in a point, each line contributing its step.
zonogon : List (Axes4 Integer) → List (Axes4 Integer)
zonogon steps = steps ++ map negateAxes steps

{-# COMPILE AGDA2HS zonogon #-}

-- The same walk in whole numbers: the notes passed when walking a list of
-- intervals from a starting note.
walk : List Integer → Integer → List Integer
walk []                _    = []
walk (interval ∷ rest) note = note ∷ walk rest (interval + note)

{-# COMPILE AGDA2HS walk #-}

-- The intervals of a walk added up.
total : List Integer → Integer
total []                = 0
total (interval ∷ rest) = total rest + interval

{-# COMPILE AGDA2HS total #-}

-- The chord on a tile under the semitone labelling.
walkChord : Axes4 Integer → Integer → List (Axes4 Integer) → Axes4 Integer → List Integer
walkChord choice base edges point = map (pitchAt choice base) (corners edges point)

{-# COMPILE AGDA2HS walkChord #-}

-- The chord on a tile under the labelling in sharps.
walkChordInSharps
  : Axes4 Integer → Integer → Integer → List (Axes4 Integer) → Axes4 Integer → List Integer
walkChordInSharps choice offset base edges point =
  map (λ corner → sound (signatureAt choice offset corner) + base) (corners edges point)

{-# COMPILE AGDA2HS walkChordInSharps #-}

-- A map of lattices: where each axis goes.
record LatticeMap : Type where
  no-eta-equality; pattern
  constructor MkLatticeMap
  field
    onA : Axes4 Integer
    onB : Axes4 Integer
    onC : Axes4 Integer
    onD : Axes4 Integer

open LatticeMap public

{-# COMPILE AGDA2HS LatticeMap #-}

-- Where a point goes.
applyMap : LatticeMap → Axes4 Integer → Axes4 Integer
applyMap m point =
  addAxes (scaleAxes (axisA point) (onA m))
    (addAxes (scaleAxes (axisB point) (onB m))
      (addAxes (scaleAxes (axisC point) (onC m))
        (scaleAxes (axisD point) (onD m))))

{-# COMPILE AGDA2HS applyMap #-}

-- The choice that plays the mapped lattice as the given choice plays the
-- target: each axis gets the label of where the map sends it.
pullChoice : LatticeMap → Axes4 Integer → Axes4 Integer
pullChoice m choice =
  MkAxes4
    (label choice (onA m))
    (label choice (onB m))
    (label choice (onC m))
    (label choice (onD m))

{-# COMPILE AGDA2HS pullChoice #-}

-- The map that moves nothing, and one map after another.
identityMap : LatticeMap
identityMap =
  MkLatticeMap (MkAxes4 1 0 0 0) (MkAxes4 0 1 0 0) (MkAxes4 0 0 1 0) (MkAxes4 0 0 0 1)

{-# COMPILE AGDA2HS identityMap #-}

composeMap : LatticeMap → LatticeMap → LatticeMap
composeMap after before =
  MkLatticeMap
    (applyMap after (onA before))
    (applyMap after (onB before))
    (applyMap after (onC before))
    (applyMap after (onD before))

{-# COMPILE AGDA2HS composeMap #-}
