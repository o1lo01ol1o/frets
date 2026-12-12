{-# OPTIONS --erasure #-}
-- Splitting a count of scale steps into whole octaves and a degree.
--
-- agda2hs-base has no integer division, and agda2hs cannot extract recursion
-- on the constructors of numbers.  So these two functions are defined here for
-- the proofs and are NOT extracted.  agda/agda2hs-rewrites.yaml maps them to
-- the hand-written Haskell functions of the same names in
-- packages/fretboard-thoery/prim/Tonnetz/Prim/Steps.hs.
--
-- What ties the two together: Tonnetz.Proof.Steps proves
--
--   7 * stepOctave n + stepIndex n ≡ n   and   0 ≤ stepIndex n < 7
--
-- and the Haskell test Spec.TonnetzDiatonic checks the same two facts of the
-- hand-written functions.  Quotient and remainder are unique, so functions
-- that satisfy both agree.
module Tonnetz.Prim.Steps where

open import Haskell.Prelude
open import Agda.Builtin.Int using (pos; negsuc)
open import Agda.Builtin.Nat using () renaming (_-_ to _∸_)

pattern 7+ n = suc (suc (suc (suc (suc (suc (suc n))))))

quotNat7 : Nat → Nat
quotNat7 (7+ n) = suc (quotNat7 n)
quotNat7 _      = 0

remNat7 : Nat → Nat
remNat7 (7+ n) = remNat7 n
remNat7 n      = n

-- Whole octaves below a step: the floor of step / 7.
stepOctave : Integer → Integer
stepOctave (pos n)    = pos (quotNat7 n)
stepOctave (negsuc n) = negsuc (quotNat7 n)

-- The degree of a step within its octave, from 0 to 6.
stepIndex : Integer → Integer
stepIndex (pos n)    = pos (remNat7 n)
stepIndex (negsuc n) = pos (6 ∸ remNat7 n)
