{-# OPTIONS --erasure #-}
-- Rhombus tiles of the four-axis lattice and the chords they sound.
--
-- A tile is spanned by two axes from a base point; its corners are the base
-- point, one step along each axis, and one step along both.
--
-- Extracted to Haskell.  Tonnetz.Proof.Tiling shows that these readings are
-- the lens of a PK-net and that every tile on the same two axes sounds the
-- same chord, transposed.
module Tonnetz.Tiling where

open import Haskell.Prelude

open import Tonnetz.Lattice

data Axis : Type where
  AxisA : Axis
  AxisB : Axis
  AxisC : Axis
  AxisD : Axis

{-# COMPILE AGDA2HS Axis #-}

-- One step along an axis.
unitAxes : Axis → Axes4 Integer
unitAxes AxisA = MkAxes4 1 0 0 0
unitAxes AxisB = MkAxes4 0 1 0 0
unitAxes AxisC = MkAxes4 0 0 1 0
unitAxes AxisD = MkAxes4 0 0 0 1

{-# COMPILE AGDA2HS unitAxes #-}

data Corner : Type where
  Near        : Corner
  AlongFirst  : Corner
  AlongSecond : Corner
  Far         : Corner

{-# COMPILE AGDA2HS Corner #-}

-- Where a corner lies relative to the base point of a tile on two axes.
rhombusOffset : Axis → Axis → Corner → Axes4 Integer
rhombusOffset first second Near        = zeroAxes
rhombusOffset first second AlongFirst  = unitAxes first
rhombusOffset first second AlongSecond = unitAxes second
rhombusOffset first second Far         = addAxes (unitAxes first) (unitAxes second)

{-# COMPILE AGDA2HS rhombusOffset #-}

-- The pitch at a lattice point: its label above a base pitch.
pitchAt : Axes4 Integer → Integer → Axes4 Integer → Integer
pitchAt choice base point = label choice point + base

{-# COMPILE AGDA2HS pitchAt #-}

cornerPitch : Axes4 Integer → Integer → Axis → Axis → Axes4 Integer → Corner → Integer
cornerPitch choice base first second point corner =
  pitchAt choice base (addAxes (rhombusOffset first second corner) point)

{-# COMPILE AGDA2HS cornerPitch #-}

-- The chord of the tile on two axes at a base point, corner by corner.
tileChord : Axes4 Integer → Integer → Axis → Axis → Axes4 Integer → List Integer
tileChord choice base first second point =
  map (cornerPitch choice base first second point)
    (Near ∷ AlongFirst ∷ AlongSecond ∷ Far ∷ [])

{-# COMPILE AGDA2HS tileChord #-}
