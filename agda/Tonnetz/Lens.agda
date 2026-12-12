{-# OPTIONS --without-K --safe #-}
-- The base category for lenses that both read and write.
--
-- A morphism from A to B reads a B out of an A and writes a B back into an A.
-- For an instrument, reading is "which label is at this place" and writing is
-- "given where I am and the label I want, where do I go".
--
-- No laws are imposed here: on an instrument a wanted label may be out of
-- reach, so reading back what was written need not return it.  Composition is
-- associative and unital without the laws, which is all a base category needs.
-- Well-behaved lenses are a property to state where a construction needs it.
module Tonnetz.Lens where

open import Level using (Level; suc)
open import Relation.Binary.PropositionalEquality as ≡ using (_≡_; _≗_)

open import Categories.Category.Core using (Category)
open import Categories.Category.Instance.Sets using (Sets)
open import Categories.Functor using (Functor)

private
  variable
    o : Level
    A B C : Set o

record Lens (A B : Set o) : Set o where
  field
    get : A → B
    put : A → B → A

open Lens

-- Two lenses are equal when they read alike and write alike.
record _≈_ {o : Level} {A B : Set o} (f g : Lens A B) : Set o where
  field
    get≗ : get f ≗ get g
    put≗ : ∀ a b → put f a b ≡ put g a b

open _≈_

idLens : Lens A A
idLens = record { get = λ a → a ; put = λ _ b → b }

infixr 9 _∘L_

-- Read through both; write into the inner one, then write the result back
-- into the outer one.
_∘L_ : Lens B C → Lens A B → Lens A C
g ∘L f = record
  { get = λ a → get g (get f a)
  ; put = λ a c → put f a (put g (get f a) c)
  }

Lenses : ∀ o → Category (suc o) o o
Lenses o = record
  { Obj       = Set o
  ; _⇒_       = Lens
  ; _≈_       = _≈_
  ; id        = idLens
  ; _∘_       = _∘L_
  ; assoc     = same
  ; sym-assoc = same
  ; identityˡ = same
  ; identityʳ = same
  ; identity² = same
  ; equiv     = record
    { refl  = same
    ; sym   = λ p → record
      { get≗ = λ a → ≡.sym (get≗ p a)
      ; put≗ = λ a b → ≡.sym (put≗ p a b)
      }
    ; trans = λ p q → record
      { get≗ = λ a → ≡.trans (get≗ p a) (get≗ q a)
      ; put≗ = λ a b → ≡.trans (put≗ p a b) (put≗ q a b)
      }
    }
  ; ∘-resp-≈  = resp
  }
  where
    same : {A B : Set o} {f : Lens A B} → f ≈ f
    same = record { get≗ = λ _ → ≡.refl ; put≗ = λ _ _ → ≡.refl }

    resp : {A B C : Set o} {f h : Lens B C} {g i : Lens A B}
         → f ≈ h → g ≈ i → (f ∘L g) ≈ (h ∘L i)
    resp {f = f} {h} {g} {i} p q = record
      { get≗ = λ a → ≡.trans (get≗ p (get g a)) (≡.cong (get h) (get≗ q a))
      ; put≗ = λ a c →
          ≡.trans (put≗ q a (put f (get g a) c))
            (≡.cong (put i a)
              (≡.trans (put≗ p (get g a) c)
                (≡.cong (λ b → put h b c) (get≗ q a))))
      }

-- Forgetting the write.  Along this functor every read-and-write PK-net is a
-- read-only one (Tonnetz.PKNet.changeBase).
read : Functor (Lenses o) (Sets o)
read = record
  { F₀           = λ A → A
  ; F₁           = get
  ; identity     = λ _ → ≡.refl
  ; homomorphism = λ _ → ≡.refl
  ; F-resp-≈     = get≗
  }
