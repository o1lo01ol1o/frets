{-# OPTIONS --erasure #-}
-- What the step-splitting primitives satisfy.  `steps-rebuild` and the two
-- bounds are the contract the hand-written Haskell twins are tested against
-- (see Tonnetz.Prim.Steps); the two shift lemmas are what the diatonic proofs
-- use.
module Tonnetz.Proof.Steps where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer
  using (addInteger-assoc; mulInteger-distributeˡ-addInteger)
open import Agda.Builtin.Int using (pos; negsuc)
open import Relation.Binary.PropositionalEquality using (trans; cong)

open import Tonnetz.Prim.Steps

-- Seven steps up is one octave up, on the same degree.
stepOctave-shift : (n : Integer) → stepOctave (7 + n) ≡ 1 + stepOctave n
stepOctave-shift (pos n) = refl
stepOctave-shift (negsuc 0) = refl
stepOctave-shift (negsuc 1) = refl
stepOctave-shift (negsuc 2) = refl
stepOctave-shift (negsuc 3) = refl
stepOctave-shift (negsuc 4) = refl
stepOctave-shift (negsuc 5) = refl
stepOctave-shift (negsuc 6) = refl
stepOctave-shift (negsuc (7+ n)) = refl

stepIndex-shift : (n : Integer) → stepIndex (7 + n) ≡ stepIndex n
stepIndex-shift (pos n) = refl
stepIndex-shift (negsuc 0) = refl
stepIndex-shift (negsuc 1) = refl
stepIndex-shift (negsuc 2) = refl
stepIndex-shift (negsuc 3) = refl
stepIndex-shift (negsuc 4) = refl
stepIndex-shift (negsuc 5) = refl
stepIndex-shift (negsuc 6) = refl
stepIndex-shift (negsuc (7+ n)) = refl

-- Octave and degree together give the step back.
steps-rebuild : (n : Integer) → 7 * stepOctave n + stepIndex n ≡ n
steps-rebuild (pos 0) = refl
steps-rebuild (pos 1) = refl
steps-rebuild (pos 2) = refl
steps-rebuild (pos 3) = refl
steps-rebuild (pos 4) = refl
steps-rebuild (pos 5) = refl
steps-rebuild (pos 6) = refl
steps-rebuild (pos (7+ n)) =
  trans
    (cong (_+ pos (remNat7 n))
      (mulInteger-distributeˡ-addInteger 7 1 (pos (quotNat7 n))))
    (trans
      (addInteger-assoc 7 (7 * pos (quotNat7 n)) (pos (remNat7 n)))
      (cong (7 +_) (steps-rebuild (pos n))))
steps-rebuild (negsuc 0) = refl
steps-rebuild (negsuc 1) = refl
steps-rebuild (negsuc 2) = refl
steps-rebuild (negsuc 3) = refl
steps-rebuild (negsuc 4) = refl
steps-rebuild (negsuc 5) = refl
steps-rebuild (negsuc 6) = refl
steps-rebuild (negsuc (7+ n)) =
  trans
    (cong (_+ stepIndex (negsuc n))
      (mulInteger-distributeˡ-addInteger 7 (negsuc 0) (negsuc (quotNat7 n))))
    (trans
      (addInteger-assoc (negsuc 6) (7 * negsuc (quotNat7 n)) (stepIndex (negsuc n)))
      (cong (negsuc 6 +_) (steps-rebuild (negsuc n))))

-- The degree index lies between 0 and 6.
stepIndex-nonneg : (n : Integer) → (0 <= stepIndex n) ≡ True
stepIndex-nonneg (pos 0) = refl
stepIndex-nonneg (pos 1) = refl
stepIndex-nonneg (pos 2) = refl
stepIndex-nonneg (pos 3) = refl
stepIndex-nonneg (pos 4) = refl
stepIndex-nonneg (pos 5) = refl
stepIndex-nonneg (pos 6) = refl
stepIndex-nonneg (pos (7+ n)) = stepIndex-nonneg (pos n)
stepIndex-nonneg (negsuc 0) = refl
stepIndex-nonneg (negsuc 1) = refl
stepIndex-nonneg (negsuc 2) = refl
stepIndex-nonneg (negsuc 3) = refl
stepIndex-nonneg (negsuc 4) = refl
stepIndex-nonneg (negsuc 5) = refl
stepIndex-nonneg (negsuc 6) = refl
stepIndex-nonneg (negsuc (7+ n)) = stepIndex-nonneg (negsuc n)

stepIndex-below7 : (n : Integer) → (stepIndex n < 7) ≡ True
stepIndex-below7 (pos 0) = refl
stepIndex-below7 (pos 1) = refl
stepIndex-below7 (pos 2) = refl
stepIndex-below7 (pos 3) = refl
stepIndex-below7 (pos 4) = refl
stepIndex-below7 (pos 5) = refl
stepIndex-below7 (pos 6) = refl
stepIndex-below7 (pos (7+ n)) = stepIndex-below7 (pos n)
stepIndex-below7 (negsuc 0) = refl
stepIndex-below7 (negsuc 1) = refl
stepIndex-below7 (negsuc 2) = refl
stepIndex-below7 (negsuc 3) = refl
stepIndex-below7 (negsuc 4) = refl
stepIndex-below7 (negsuc 5) = refl
stepIndex-below7 (negsuc 6) = refl
stepIndex-below7 (negsuc (7+ n)) = stepIndex-below7 (negsuc n)
