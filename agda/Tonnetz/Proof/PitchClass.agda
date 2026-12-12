{-# OPTIONS --erasure #-}
-- Pitch classes.
--
-- A pitch class is a pitch up to octaves.  Rather than build a new set, the
-- base category is changed from sets to sets with a notion of sameness: the
-- pitches stay whole numbers and two of them are the same class when they
-- differ by octaves.  The PK-net definition is already polymorphic in the base
-- category, so the readout to pitch classes is the readout to pitches carried
-- along a change of base and a map of musical spaces (`pitchClassNet`).
module Tonnetz.Proof.PitchClass where

open import Haskell.Prelude hiding (Functor)
open import Haskell.Law.Num.Integer
  using ( addInteger-assoc; addInteger-comm; addInteger-idˡ
        ; mulInteger-zeroʳ; mulInteger-distributeˡ-addInteger )
open import Level using (0ℓ)
open import Relation.Binary.Bundles using (Setoid)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong)
import Relation.Binary.PropositionalEquality.Properties as ≡
open import Function.Bundles using (Func)

open import Categories.Category.Instance.Sets using (Sets)
open import Categories.Category.Instance.Setoids using (Setoids)
open import Categories.Functor using (Functor) renaming (id to idF)
open import Categories.NaturalTransformation using (ntHelper)

open import Tonnetz.Action using (asCategory; actionContext)
open import Tonnetz.Diatonic
open import Tonnetz.PKNet
  using (Context; PKNet; ContextMap; changeContext; baseForm; baseContext; changeBase)
open import Tonnetz.Proof.Arith using (negate-cancel)
open import Tonnetz.Proof.Diatonic using (realise-octaves)
open import Tonnetz.Proof.Lattice using (transpositions; pitches)
open import Tonnetz.Proof.Readout using (voice; readoutNet)

-- Two whole numbers that differ by a number of turns of a modulus.
record Congruent (modulus x y : Integer) : Set where
  constructor congruent
  field
    turns   : Integer
    differs : x ≡ modulus * turns + y

open Congruent

same : {modulus x y : Integer} → x ≡ y → Congruent modulus x y
same {modulus} {x} {y} eq =
  congruent 0 (trans eq (sym (trans (cong (_+ y) (mulInteger-zeroʳ modulus)) (addInteger-idˡ y))))

private
  congruent-sym : {m x y : Integer} → Congruent m x y → Congruent m y x
  congruent-sym {m} {x} {y} (congruent k eq) =
    congruent (negate k)
      (sym (trans (cong (m * negate k +_) eq)
        (trans (sym (addInteger-assoc (m * negate k) (m * k) y))
          (trans
            (cong (_+ y)
              (trans (sym (mulInteger-distributeˡ-addInteger m (negate k) k))
                (trans (cong (m *_) (negate-cancel k)) (mulInteger-zeroʳ m))))
            (addInteger-idˡ y)))))

  congruent-trans
    : {m x y z : Integer} → Congruent m x y → Congruent m y z → Congruent m x z
  congruent-trans {m} {x} {y} {z} (congruent j eq₁) (congruent k eq₂) =
    congruent (j + k)
      (trans eq₁
        (trans (cong (m * j +_) eq₂)
          (trans (sym (addInteger-assoc (m * j) (m * k) z))
            (cong (_+ z) (sym (mulInteger-distributeˡ-addInteger m j k))))))

  -- Adding the same amount to both keeps them congruent.
  congruent-add
    : {m x y : Integer} (n : Integer) → Congruent m x y → Congruent m (n + x) (n + y)
  congruent-add {m} {x} {y} n (congruent k eq) =
    congruent k
      (trans (cong (n +_) eq)
        (trans (sym (addInteger-assoc n (m * k) y))
          (trans (cong (_+ y) (addInteger-comm n (m * k)))
            (addInteger-assoc (m * k) n y))))

-- Whole numbers up to a modulus.
modulo : Integer → Setoid 0ℓ 0ℓ
modulo modulus = record
  { Carrier       = Integer
  ; _≈_           = Congruent modulus
  ; isEquivalence = record
    { refl  = same refl
    ; sym   = congruent-sym
    ; trans = congruent-trans
    }
  }

-- A set with nothing identified.
discrete : Functor (Sets 0ℓ) (Setoids 0ℓ 0ℓ)
discrete = record
  { F₀           = ≡.setoid
  ; F₁           = λ f → record { to = f ; cong = cong f }
  ; identity     = refl
  ; homomorphism = refl
  ; F-resp-≈     = λ eq {x} → eq x
  }

-- Pitch classes, moved by transpositions.
pitchClasses : Context (Setoids 0ℓ 0ℓ) 0ℓ 0ℓ 0ℓ
pitchClasses = record
  { transformations = asCategory transpositions
  ; objects         = record
    { F₀           = λ _ → modulo 12
    ; F₁           = λ n → record { to = n +_ ; cong = congruent-add n }
    ; identity     = λ {_} {x} → same (addInteger-idˡ x)
    ; homomorphism = λ {_} {_} {_} {f} {g} {x} → same (addInteger-assoc g f x)
    ; F-resp-≈     = λ eq {x} → same (cong (_+ x) eq)
    }
  }

-- Every pitch has a class, and transposing respects it.
toPitchClasses : ContextMap (baseContext discrete (actionContext pitches)) pitchClasses
toPitchClasses = record
  { onTransformations = idF
  ; onObjects         = ntHelper record
    { η       = λ _ → record { to = λ pitch → pitch ; cong = same }
    ; commute = λ _ → same refl
    }
  }

-- The readout to pitch classes: the readout to pitches, with octaves
-- forgotten.
pitchClassNet
  : Heptatonic → Integer → PKNet (baseForm discrete voice) pitchClasses
pitchClassNet scale base =
  changeContext toPitchClasses (changeBase discrete (readoutNet scale base))

-- A transposition by octaves does nothing to a pitch class.
octaves-fix-classes : (octaves pitch : Integer) → Congruent 12 (12 * octaves + pitch) pitch
octaves-fix-classes octaves pitch = congruent octaves refl

-- Steps that differ by octaves read as the same pitch class, in any
-- seven-note scale: a degree has a pitch class.
degree-has-class
  : (scale : Heptatonic) (base : Integer) {x y : Integer}
  → Congruent 7 x y
  → Congruent 12 (realise scale x + base) (realise scale y + base)
degree-has-class scale base {x} {y} (congruent k eq) =
  congruent k
    (trans (cong (λ here → realise scale here + base) eq)
      (trans (cong (_+ base) (realise-octaves scale k y))
        (addInteger-assoc (12 * k) (realise scale y) base)))
