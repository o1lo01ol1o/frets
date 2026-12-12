{-# OPTIONS --without-K --safe #-}
-- Monoids acting on sets, as contexts and forms of PK-nets.
--
-- A monoid is a category with one object, an action is a functor from it to
-- sets, and a map between two actions that respects a homomorphism is a
-- PK-net.  This is the classical case: transposition groups acting on pitches
-- or pitch classes, and lattices of moves acting on their own points.
module Tonnetz.Action where

open import Level using (0ℓ)
open import Data.Unit using (⊤)
open import Relation.Binary.PropositionalEquality
  using (_≡_; refl; sym; trans; cong; cong₂)

open import Categories.Category.Core using (Category)
open import Categories.Category.Instance.Sets using (Sets)
open import Categories.Functor using (Functor)
open import Categories.NaturalTransformation using (ntHelper)

open import Tonnetz.PKNet using (Form; Context; PKNet)

record Mon : Set₁ where
  infixl 7 _∙_
  field
    Carrier : Set
    ε       : Carrier
    _∙_     : Carrier → Carrier → Carrier
    ∙-assoc : ∀ x y z → (x ∙ y) ∙ z ≡ x ∙ (y ∙ z)
    ∙-idˡ   : ∀ x → ε ∙ x ≡ x
    ∙-idʳ   : ∀ x → x ∙ ε ≡ x

asCategory : Mon → Category 0ℓ 0ℓ 0ℓ
asCategory M = record
  { Obj       = ⊤
  ; _⇒_       = λ _ _ → Carrier
  ; _≈_       = _≡_
  ; id        = ε
  ; _∘_       = _∙_
  ; assoc     = λ {_} {_} {_} {_} {f} {g} {h} → ∙-assoc h g f
  ; sym-assoc = λ {_} {_} {_} {_} {f} {g} {h} → sym (∙-assoc h g f)
  ; identityˡ = ∙-idˡ _
  ; identityʳ = ∙-idʳ _
  ; identity² = ∙-idˡ ε
  ; equiv     = record { refl = refl ; sym = sym ; trans = trans }
  ; ∘-resp-≈  = cong₂ _∙_
  }
  where open Mon M

record Action (M : Mon) : Set₁ where
  open Mon M
  field
    Points : Set
    act    : Carrier → Points → Points
    act-ε  : ∀ x → act ε x ≡ x
    act-∙  : ∀ g f x → act (g ∙ f) x ≡ act g (act f x)

asFunctor : {M : Mon} → Action M → Functor (asCategory M) (Sets 0ℓ)
asFunctor A = record
  { F₀           = λ _ → Points
  ; F₁           = act
  ; identity     = act-ε
  ; homomorphism = λ {_} {_} {_} {f} {g} x → act-∙ g f x
  ; F-resp-≈     = λ eq x → cong (λ m → act m x) eq
  }
  where open Action A

record Hom (M N : Mon) : Set where
  private
    module M = Mon M
    module N = Mon N
  field
    map   : M.Carrier → N.Carrier
    map-ε : map M.ε ≡ N.ε
    map-∙ : ∀ x y → map (x M.∙ y) ≡ map x N.∙ map y

homFunctor : {M N : Mon} → Hom M N → Functor (asCategory M) (asCategory N)
homFunctor h = record
  { F₀           = λ x → x
  ; F₁           = map
  ; identity     = map-ε
  ; homomorphism = λ {_} {_} {_} {f} {g} → map-∙ g f
  ; F-resp-≈     = cong map
  }
  where open Hom h

-- An acting monoid as an instrument: the moves are the monoid, the places are
-- the points it acts on.
actionForm : {M : Mon} → Action M → Form (Sets 0ℓ) 0ℓ 0ℓ 0ℓ
actionForm {M} A = record { moves = asCategory M ; places = asFunctor A }

-- An acting monoid as a musical space.
actionContext : {M : Mon} → Action M → Context (Sets 0ℓ) 0ℓ 0ℓ 0ℓ
actionContext {M} A = record { transformations = asCategory M ; objects = asFunctor A }

-- A labelling that turns each move into the transformation the homomorphism
-- assigns to it is a PK-net.
equivariantNet
  : {M N : Mon} (h : Hom M N) (A : Action M) (B : Action N)
    (label : Action.Points A → Action.Points B)
  → (∀ m x → label (Action.act A m x) ≡ Action.act B (Hom.map h m) (label x))
  → PKNet (actionForm A) (actionContext B)
equivariantNet h A B label equivariant = record
  { choice = homFunctor h
  ; lens   = ntHelper record
    { η       = λ _ → label
    ; commute = equivariant
    }
  }
