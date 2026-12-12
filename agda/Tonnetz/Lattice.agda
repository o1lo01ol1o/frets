{-# OPTIONS --erasure #-}
-- The four-axis lattice behind the Ammann–Beenker instrument, and its
-- labelling.  A point has one integer coordinate per axis, a choice assigns
-- each axis a value, and the label of a point is the resulting integer
-- combination.
--
-- Extracted to Haskell.  Tonnetz.Proof.Lattice shows that the labelling is a
-- PK-net.
module Tonnetz.Lattice where

open import Haskell.Prelude

record Axes4 (a : Type) : Type where
  -- agda2hs requires this of every record it compiles; `pattern` keeps the
  -- constructor usable in pattern matches.
  no-eta-equality; pattern
  constructor MkAxes4
  field
    axisA : a
    axisB : a
    axisC : a
    axisD : a

open Axes4 public

{-# COMPILE AGDA2HS Axes4 deriving (Eq, Ord, Show) #-}

-- The origin, and the move that goes nowhere.
zeroAxes : Axes4 Integer
zeroAxes = MkAxes4 0 0 0 0

{-# COMPILE AGDA2HS zeroAxes #-}

-- Moving a point by a displacement, and composing two displacements.
addAxes : Axes4 Integer → Axes4 Integer → Axes4 Integer
addAxes d p =
  MkAxes4
    (axisA d + axisA p)
    (axisB d + axisB p)
    (axisC d + axisC p)
    (axisD d + axisD p)

{-# COMPILE AGDA2HS addAxes #-}

label : Axes4 Integer → Axes4 Integer → Integer
label choice point =
    axisA choice * axisA point
  + axisB choice * axisB point
  + axisC choice * axisC point
  + axisD choice * axisD point

{-# COMPILE AGDA2HS label #-}
