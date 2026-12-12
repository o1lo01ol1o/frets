{-# OPTIONS --erasure #-}
-- What the octave-splitting primitives satisfy.  `octaves-rebuild` and the
-- view `noteClass-view` (a pitch class is one of 0 to 11) are the contract
-- the hand-written Haskell twins are tested against (see Tonnetz.Prim.Octaves).
module Tonnetz.Proof.Octaves where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer
  using (addInteger-assoc; mulInteger-distributeˡ-addInteger)
open import Agda.Builtin.Int using (pos; negsuc)
open import Relation.Binary.PropositionalEquality using (trans; cong)

open import Tonnetz.Prim.Octaves

-- Octave and pitch class together give the note back.
octaves-rebuild : (n : Integer) → 12 * noteOctave n + noteClass n ≡ n
octaves-rebuild (pos 0) = refl
octaves-rebuild (pos 1) = refl
octaves-rebuild (pos 2) = refl
octaves-rebuild (pos 3) = refl
octaves-rebuild (pos 4) = refl
octaves-rebuild (pos 5) = refl
octaves-rebuild (pos 6) = refl
octaves-rebuild (pos 7) = refl
octaves-rebuild (pos 8) = refl
octaves-rebuild (pos 9) = refl
octaves-rebuild (pos 10) = refl
octaves-rebuild (pos 11) = refl
octaves-rebuild (pos (12+ n)) =
  trans
    (cong (_+ pos (remNat12 n))
      (mulInteger-distributeˡ-addInteger 12 1 (pos (quotNat12 n))))
    (trans
      (addInteger-assoc 12 (12 * pos (quotNat12 n)) (pos (remNat12 n)))
      (cong (12 +_) (octaves-rebuild (pos n))))
octaves-rebuild (negsuc 0) = refl
octaves-rebuild (negsuc 1) = refl
octaves-rebuild (negsuc 2) = refl
octaves-rebuild (negsuc 3) = refl
octaves-rebuild (negsuc 4) = refl
octaves-rebuild (negsuc 5) = refl
octaves-rebuild (negsuc 6) = refl
octaves-rebuild (negsuc 7) = refl
octaves-rebuild (negsuc 8) = refl
octaves-rebuild (negsuc 9) = refl
octaves-rebuild (negsuc 10) = refl
octaves-rebuild (negsuc 11) = refl
octaves-rebuild (negsuc (12+ n)) =
  trans
    (cong (_+ noteClass (negsuc n))
      (mulInteger-distributeˡ-addInteger 12 (negsuc 0) (negsuc (quotNat12 n))))
    (trans
      (addInteger-assoc (negsuc 11) (12 * negsuc (quotNat12 n)) (noteClass (negsuc n)))
      (cong (negsuc 11 +_) (octaves-rebuild (negsuc n))))

-- A pitch class is one of the twelve numbers 0 to 11.
data Below12 : Integer → Set where
  c0 : Below12 0
  c1 : Below12 1
  c2 : Below12 2
  c3 : Below12 3
  c4 : Below12 4
  c5 : Below12 5
  c6 : Below12 6
  c7 : Below12 7
  c8 : Below12 8
  c9 : Below12 9
  c10 : Below12 10
  c11 : Below12 11

noteClass-view : (n : Integer) → Below12 (noteClass n)
noteClass-view (pos 0) = c0
noteClass-view (pos 1) = c1
noteClass-view (pos 2) = c2
noteClass-view (pos 3) = c3
noteClass-view (pos 4) = c4
noteClass-view (pos 5) = c5
noteClass-view (pos 6) = c6
noteClass-view (pos 7) = c7
noteClass-view (pos 8) = c8
noteClass-view (pos 9) = c9
noteClass-view (pos 10) = c10
noteClass-view (pos 11) = c11
noteClass-view (pos (12+ n)) = noteClass-view (pos n)
noteClass-view (negsuc 0) = c11
noteClass-view (negsuc 1) = c10
noteClass-view (negsuc 2) = c9
noteClass-view (negsuc 3) = c8
noteClass-view (negsuc 4) = c7
noteClass-view (negsuc 5) = c6
noteClass-view (negsuc 6) = c5
noteClass-view (negsuc 7) = c4
noteClass-view (negsuc 8) = c3
noteClass-view (negsuc 9) = c2
noteClass-view (negsuc 10) = c1
noteClass-view (negsuc 11) = c0
noteClass-view (negsuc (12+ n)) = noteClass-view (negsuc n)

below12-nonneg : {k : Integer} → Below12 k → (0 <= k) ≡ True
below12-nonneg c0 = refl
below12-nonneg c1 = refl
below12-nonneg c2 = refl
below12-nonneg c3 = refl
below12-nonneg c4 = refl
below12-nonneg c5 = refl
below12-nonneg c6 = refl
below12-nonneg c7 = refl
below12-nonneg c8 = refl
below12-nonneg c9 = refl
below12-nonneg c10 = refl
below12-nonneg c11 = refl

below12-below : {k : Integer} → Below12 k → (k < 12) ≡ True
below12-below c0 = refl
below12-below c1 = refl
below12-below c2 = refl
below12-below c3 = refl
below12-below c4 = refl
below12-below c5 = refl
below12-below c6 = refl
below12-below c7 = refl
below12-below c8 = refl
below12-below c9 = refl
below12-below c10 = refl
below12-below c11 = refl

-- The pitch class lies between 0 and 11.
noteClass-nonneg : (n : Integer) → (0 <= noteClass n) ≡ True
noteClass-nonneg n = below12-nonneg (noteClass-view n)

noteClass-below12 : (n : Integer) → (noteClass n < 12) ≡ True
noteClass-below12 n = below12-below (noteClass-view n)
