{-# OPTIONS --erasure #-}
-- Toolchain smoke test for extraction: one closed value computed with the
-- lattice labelling.  Tonnetz.Proof.Smoke proves its value in Agda and the
-- Haskell test suite checks the extracted code agrees.
module Tonnetz.Agda2HsSmoke where

open import Haskell.Prelude

open import Tonnetz.Lattice

-- Seventh, fifth, third and unison of the Ionian mode, in semitones.
smokeChoice : Axes4 Integer
smokeChoice = MkAxes4 11 7 4 0

{-# COMPILE AGDA2HS smokeChoice #-}

-- One step along the fifth axis and one along the third axis.
smokePoint : Axes4 Integer
smokePoint = MkAxes4 0 1 1 0

{-# COMPILE AGDA2HS smokePoint #-}

smokeLabel : Integer
smokeLabel = label smokeChoice smokePoint

{-# COMPILE AGDA2HS smokeLabel #-}
