{-# OPTIONS --erasure #-}
-- The tiling as an instrument, and tiles as chords.
--
-- The cut is any selection of lattice points.  Its vertices and its rhombus
-- tiles are instruments that map into the whole lattice, so the lattice
-- labelling restricts to both.  Naturality on the tile instrument is the
-- statement that two tiles on the same pair of axes sound the same chord up to
-- transposition; `tileChord-shape` gives that chord outright.
--
-- The selection is a parameter here.  The Ammann–Beenker acceptance window is
-- not defined in Agda; the running code reads its patch from a geometry file.
module Tonnetz.Proof.Tiling where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer
  using (addInteger-assoc; addInteger-comm; addInteger-idˡ)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong; cong₂)

open import Categories.NaturalTransformation using (NaturalTransformation)

open import Tonnetz.Action using (actionContext)
open import Tonnetz.Lattice
open import Tonnetz.Patch
  using (Shape; point; translates; Covered; Placement; shapeForm; restrict)
open import Tonnetz.PKNet using (PKNet)
open import Tonnetz.Proof.Lattice
open import Tonnetz.Tiling

addAxes-comm : (x y : Axes4 Integer) → addAxes x y ≡ addAxes y x
addAxes-comm (MkAxes4 a b c d) (MkAxes4 a′ b′ c′ d′) =
  cong₂ (λ f g → f g)
    (cong₂ (λ f g → f g)
      (cong₂ MkAxes4 (addInteger-comm a a′) (addInteger-comm b b′))
      (addInteger-comm c c′))
    (addInteger-comm d d′)

-- The corners of the tile on two axes.
rhombus : Axis → Axis → Shape latticePoints
rhombus first second = translates latticePoints addAxes-comm (rhombusOffset first second)

module _ (Selected : Axes4 Integer → Type) (choice : Axes4 Integer) (base : Integer) where

  -- The vertices of the cut, labelled.
  vertexNet : PKNet (shapeForm latticePoints (point latticePoints) Selected) (actionContext pitches)
  vertexNet = restrict latticePoints (point latticePoints) Selected (latticeNet choice base)

  -- The tiles of the cut on two axes, each labelled corner by corner.
  rhombusNet
    : (first second : Axis)
    → PKNet
        (shapeForm latticePoints (rhombus first second)
          (Covered latticePoints (rhombus first second) Selected))
        (actionContext pitches)
  rhombusNet first second =
    restrict latticePoints (rhombus first second)
      (Covered latticePoints (rhombus first second) Selected)
      (latticeNet choice base)

  -- What the lens of the tile instrument reads is the extracted `cornerPitch`.
  rhombusNet-reads
    : (first second : Axis)
      (tile : Placement latticePoints (rhombus first second)
                (Covered latticePoints (rhombus first second) Selected))
      (corner : Corner)
    → NaturalTransformation.η (PKNet.lens (rhombusNet first second)) tile corner
      ≡ cornerPitch choice base first second (Placement.base tile) corner
  rhombusNet-reads first second tile corner = refl

-- A corner sounds the pitch of the base point, transposed by the label of the
-- corner's offset.
cornerPitch-transposes
  : (choice : Axes4 Integer) (base : Integer) (first second : Axis)
    (point : Axes4 Integer) (corner : Corner)
  → cornerPitch choice base first second point corner
    ≡ label choice (rhombusOffset first second corner) + pitchAt choice base point
cornerPitch-transposes choice base first second point corner =
  trans
    (cong (_+ base) (label-add choice (rhombusOffset first second corner) point))
    (addInteger-assoc
      (label choice (rhombusOffset first second corner)) (label choice point) base)

-- The chord of a tile: with t the pitch of its base point and a, b the
-- intervals chosen for its two axes, the corners sound t, a + t, b + t and
-- (a + b) + t.  The chord is fixed by the two intervals alone and is carried
-- from tile to tile by transposition.
tileChord-shape
  : (choice : Axes4 Integer) (base : Integer) (first second : Axis) (point : Axes4 Integer)
  → tileChord choice base first second point
    ≡ pitchAt choice base point
    ∷ (label choice (unitAxes first) + pitchAt choice base point)
    ∷ (label choice (unitAxes second) + pitchAt choice base point)
    ∷ ((label choice (unitAxes first) + label choice (unitAxes second))
        + pitchAt choice base point)
    ∷ []
tileChord-shape choice base first second point =
  cong₂ _∷_
    (trans (transposes Near)
      (trans (cong (_+ here) (label-zero choice)) (addInteger-idˡ here)))
    (cong₂ _∷_ (transposes AlongFirst)
      (cong₂ _∷_ (transposes AlongSecond)
        (cong₂ _∷_
          (trans (transposes Far)
            (cong (_+ here) (label-add choice (unitAxes first) (unitAxes second))))
          refl)))
  where
    here = pitchAt choice base point
    transposes = cornerPitch-transposes choice base first second point
