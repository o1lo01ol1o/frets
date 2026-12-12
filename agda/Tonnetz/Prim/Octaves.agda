{-# OPTIONS --erasure #-}
-- Splitting a note into whole octaves and a pitch class.
--
-- Like Tonnetz.Prim.Steps: agda2hs-base has no integer division, so these two
-- functions are defined here for the proofs and are NOT extracted.
-- agda/agda2hs-rewrites.yaml maps them to the hand-written Haskell functions
-- of the same names in packages/fretboard-thoery/prim/Tonnetz/Prim/Octaves.hs.
--
-- What ties the two together: Tonnetz.Proof.Octaves proves
--
--   12 * noteOctave n + noteClass n ≡ n   and   0 ≤ noteClass n < 12
--
-- and the Haskell test Spec.TonnetzRegister checks the same two facts of the
-- hand-written functions.  Quotient and remainder are unique, so functions
-- that satisfy both agree.
module Tonnetz.Prim.Octaves where

open import Haskell.Prelude
open import Agda.Builtin.Int using (pos; negsuc)
open import Agda.Builtin.Nat using () renaming (_-_ to _∸_)

pattern 12+ n = suc (suc (suc (suc (suc (suc (suc (suc (suc (suc (suc (suc (n))))))))))))

quotNat12 : Nat → Nat
quotNat12 (12+ n) = suc (quotNat12 n)
quotNat12 _       = 0

remNat12 : Nat → Nat
remNat12 (12+ n) = remNat12 n
remNat12 n       = n

-- Whole octaves below a note: the floor of note / 12.
noteOctave : Integer → Integer
noteOctave (pos n)    = pos (quotNat12 n)
noteOctave (negsuc n) = negsuc (quotNat12 n)

-- The pitch class of a note, from 0 to 11.
noteClass : Integer → Integer
noteClass (pos n)    = pos (remNat12 n)
noteClass (negsuc n) = pos (11 ∸ remNat12 n)
