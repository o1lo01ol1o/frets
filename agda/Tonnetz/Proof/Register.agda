{-# OPTIONS --erasure #-}
-- Folding a note into the piano's range.
--
--   * It keeps the pitch class: the folded note differs from the note by
--     whole octaves (`fold-keeps-class`).
--   * It lands in the range: the folded note is not below 21 and not above
--     108 (`fold-not-below`, `fold-not-above`).
--   * It changes nothing that is already there (`fold-in-range`).
--   * It moves a note by the whole octaves `foldOctaves` counts
--     (`fold-by-octaves`), so anything else that is to follow the note, such
--     as its pure tuning, can be moved by the same octaves.
--
-- So a labelling followed by folding still reads the right pitch class at
-- every point; only the register of far notes changes.
module Tonnetz.Proof.Register where

open import Haskell.Prelude hiding (Functor)
open import Haskell.Law.Num.Integer
  using ( addInteger-assoc; addInteger-comm; addInteger-idˡ; addInteger-idʳ
        ; mulInteger-distributeˡ-addInteger; mulInteger-zeroʳ; n-n≡0-Integer )
open import Relation.Binary.PropositionalEquality using (sym; trans; cong)

open import Tonnetz.Prim.Octaves using (noteOctave; noteClass)
open import Tonnetz.Proof.Arith using (sub-add; add-sub; negate-cancel)
open import Tonnetz.Proof.Octaves
open import Tonnetz.Proof.PitchClass using (Congruent; congruent; same)
open import Tonnetz.Register

private
  -- The pitch class of a note differs from the note by whole octaves.
  class-congruent : (n : Integer) → Congruent 12 (noteClass n) n
  class-congruent n =
    congruent (negate (noteOctave n))
      (trans (sym (add-sub (noteClass n) (12 * noteOctave n)))
        (trans
          (cong (_- (12 * noteOctave n))
            (trans (addInteger-comm (noteClass n) (12 * noteOctave n)) (octaves-rebuild n)))
          (trans (addInteger-comm n (negate (12 * noteOctave n)))
            (cong (_+ n) (negate-times 12 (noteOctave n))))))
    where
      -- -(a * b) ≡ a * (-b)
      negate-times : (a b : Integer) → negate (a * b) ≡ a * negate b
      negate-times a b =
        trans (sym (addInteger-idʳ (negate (a * b))))
          (trans (cong (negate (a * b) +_) (sym vanish))
            (trans (sym (addInteger-assoc (negate (a * b)) (a * b) (a * negate b)))
              (trans (cong (_+ a * negate b) cancel) (addInteger-idˡ (a * negate b)))))
        where
          vanish : a * b + a * negate b ≡ 0
          vanish =
            trans (sym (mulInteger-distributeˡ-addInteger a b (negate b)))
              (trans (cong (a *_) (n-n≡0-Integer b)) (mulInteger-zeroʳ a))
          cancel : negate (a * b) + a * b ≡ 0
          cancel = trans (addInteger-comm (negate (a * b)) (a * b)) (n-n≡0-Integer (a * b))

  -- Moving a note down by a fixed amount, taking its class and moving back
  -- up still differs from the note by whole octaves.
  shifted-congruent
    : (from n : Integer) → Congruent 12 (from + noteClass (n - from)) n
  shifted-congruent from n with class-congruent (n - from)
  ... | congruent turns differs =
    congruent turns
      (trans (cong (from +_) differs)
        (trans (sym (addInteger-assoc from (12 * turns) (n - from)))
          (trans (cong (_+ (n - from)) (addInteger-comm from (12 * turns)))
            (trans (addInteger-assoc (12 * turns) from (n - from))
              (cong (12 * turns +_) (sub-add n from))))))

fold-keeps-class : (n : Integer) → Congruent 12 (foldNote n) n
fold-keeps-class n with n < 21
... | True  = shifted-congruent 21 n
... | False with 108 < n
...   | True  = shifted-congruent 97 n
...   | False = same refl

private
  low-not-below : {k : Integer} → Below12 k → (21 + k < 21) ≡ False
  low-not-below c0 = refl
  low-not-below c1 = refl
  low-not-below c2 = refl
  low-not-below c3 = refl
  low-not-below c4 = refl
  low-not-below c5 = refl
  low-not-below c6 = refl
  low-not-below c7 = refl
  low-not-below c8 = refl
  low-not-below c9 = refl
  low-not-below c10 = refl
  low-not-below c11 = refl

  low-not-above : {k : Integer} → Below12 k → (108 < 21 + k) ≡ False
  low-not-above c0 = refl
  low-not-above c1 = refl
  low-not-above c2 = refl
  low-not-above c3 = refl
  low-not-above c4 = refl
  low-not-above c5 = refl
  low-not-above c6 = refl
  low-not-above c7 = refl
  low-not-above c8 = refl
  low-not-above c9 = refl
  low-not-above c10 = refl
  low-not-above c11 = refl

  high-not-below : {k : Integer} → Below12 k → (97 + k < 21) ≡ False
  high-not-below c0 = refl
  high-not-below c1 = refl
  high-not-below c2 = refl
  high-not-below c3 = refl
  high-not-below c4 = refl
  high-not-below c5 = refl
  high-not-below c6 = refl
  high-not-below c7 = refl
  high-not-below c8 = refl
  high-not-below c9 = refl
  high-not-below c10 = refl
  high-not-below c11 = refl

  high-not-above : {k : Integer} → Below12 k → (108 < 97 + k) ≡ False
  high-not-above c0 = refl
  high-not-above c1 = refl
  high-not-above c2 = refl
  high-not-above c3 = refl
  high-not-above c4 = refl
  high-not-above c5 = refl
  high-not-above c6 = refl
  high-not-above c7 = refl
  high-not-above c8 = refl
  high-not-above c9 = refl
  high-not-above c10 = refl
  high-not-above c11 = refl

fold-not-below : (n : Integer) → (foldNote n < 21) ≡ False
fold-not-below n with n < 21 in below
... | True  = low-not-below (noteClass-view (n - 21))
... | False with 108 < n
...   | True  = high-not-below (noteClass-view (n - 97))
...   | False = below

fold-not-above : (n : Integer) → (108 < foldNote n) ≡ False
fold-not-above n with n < 21
... | True  = low-not-above (noteClass-view (n - 21))
... | False with 108 < n in above
...   | True  = high-not-above (noteClass-view (n - 97))
...   | False = above

fold-in-range : (n : Integer) → (n < 21) ≡ False → (108 < n) ≡ False → foldNote n ≡ n
fold-in-range n below above with n < 21
fold-in-range n refl above | False with 108 < n
fold-in-range n refl refl | False | False = refl

private
  -- Taking the whole octaves out of a note counted from a starting note
  -- leaves the start and the pitch class.
  take-octaves
    : (from n : Integer)
    → 12 * negate (noteOctave (n - from)) + n ≡ from + noteClass (n - from)
  take-octaves from n =
    trans (cong (down +_) (sym (sub-add n from)))
      (trans (cong (λ here → down + (from + here)) (sym (octaves-rebuild (n - from))))
        (trans (sym (addInteger-assoc down from (up + class)))
          (trans (cong (_+ (up + class)) (addInteger-comm down from))
            (trans (addInteger-assoc from down (up + class))
              (cong (from +_)
                (trans (sym (addInteger-assoc down up class))
                  (trans (cong (_+ class) cancels) (addInteger-idˡ class))))))))
    where
      octaves = noteOctave (n - from)
      class   = noteClass (n - from)
      down    = 12 * negate octaves
      up      = 12 * octaves

      cancels : down + up ≡ 0
      cancels =
        trans (sym (mulInteger-distributeˡ-addInteger 12 (negate octaves) octaves))
          (trans (cong (12 *_) (negate-cancel octaves)) (mulInteger-zeroʳ 12))

fold-by-octaves : (n : Integer) → 12 * foldOctaves n + n ≡ foldNote n
fold-by-octaves n with n < 21
... | True  = take-octaves 21 n
... | False with 108 < n
...   | True  = take-octaves 97 n
...   | False = addInteger-idˡ n
