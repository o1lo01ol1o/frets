{-# OPTIONS --without-K --safe #-}
-- PK-nets whose musical space is indexed.
--
-- The index is a category I chosen freely.  The musical space says which index
-- each transformation sits over, the instrument says how playing moves the
-- index, and the choice has to agree with both.  Nothing is defined twice: an
-- indexed PK-net is a PK-net together with that agreement.
--
--   I = one point        no indexing (see `unindexed`)
--   I = the moves        the place reached decides the musical space
--   I = paths played     the history decides it
--   I = anything else    key, tuning, time, another instrument's state
module Tonnetz.Indexed where

open import Level using (Level; _⊔_; suc; 0ℓ; lift)
open import Data.Unit using (tt)

open import Categories.Category.Core using (Category)
open import Categories.Category.Instance.One using (One0)
open import Categories.Functor using (Functor; _∘F_) renaming (id to idF)
open import Categories.NaturalTransformation.NaturalIsomorphism
  using (NaturalIsomorphism)

open import Tonnetz.PKNet using (Form; Context; PKNet)

private
  variable
    o ℓ e oᵢ ℓᵢ eᵢ : Level
    o₁ ℓ₁ e₁ o₂ ℓ₂ e₂ : Level

-- An instrument together with how its moves change the index.
record IndexedForm (V : Category o ℓ e) (I : Category oᵢ ℓᵢ eᵢ) (o₁ ℓ₁ e₁ : Level)
    : Set (o ⊔ ℓ ⊔ e ⊔ oᵢ ⊔ ℓᵢ ⊔ eᵢ ⊔ suc (o₁ ⊔ ℓ₁ ⊔ e₁)) where
  field
    form : Form V o₁ ℓ₁ e₁
  open Form form public
  field
    index : Functor moves I

-- A musical space together with the index each transformation sits over.  When
-- the space is a family of categories over I, `transformations` is its total
-- category and `index` is the projection.
record IndexedContext (V : Category o ℓ e) (I : Category oᵢ ℓᵢ eᵢ) (o₁ ℓ₁ e₁ : Level)
    : Set (o ⊔ ℓ ⊔ e ⊔ oᵢ ⊔ ℓᵢ ⊔ eᵢ ⊔ suc (o₁ ⊔ ℓ₁ ⊔ e₁)) where
  field
    context : Context V o₁ ℓ₁ e₁
  open Context context public
  field
    index : Functor transformations I

module _ {V : Category o ℓ e} {I : Category oᵢ ℓᵢ eᵢ} where

  record IndexedPKNet
      (form : IndexedForm V I o₁ ℓ₁ e₁) (context : IndexedContext V I o₂ ℓ₂ e₂)
      : Set (o ⊔ ℓ ⊔ e ⊔ oᵢ ⊔ ℓᵢ ⊔ eᵢ ⊔ o₁ ⊔ ℓ₁ ⊔ e₁ ⊔ o₂ ⊔ ℓ₂ ⊔ e₂) where
    private
      module F = IndexedForm form
      module C = IndexedContext context
    field
      net : PKNet F.form C.context
    open PKNet net public
    field
      -- The transformation chosen for a move sits over the index that move
      -- leads to.
      agrees : NaturalIsomorphism (C.index ∘F choice) F.index

module _ {V : Category o ℓ e} where

  private
    toOne : {C : Category o₁ ℓ₁ e₁} → Functor C One0
    toOne = record { F₀ = λ _ → lift tt }

  -- No indexing is indexing by one point: every PK-net is one of these, with
  -- nothing to agree on.
  unindexedForm : Form V o₁ ℓ₁ e₁ → IndexedForm V One0 o₁ ℓ₁ e₁
  unindexedForm form = record { form = form ; index = toOne }

  unindexedContext : Context V o₁ ℓ₁ e₁ → IndexedContext V One0 o₁ ℓ₁ e₁
  unindexedContext context = record { context = context ; index = toOne }

  unindexed
    : {form : Form V o₁ ℓ₁ e₁} {context : Context V o₂ ℓ₂ e₂}
    → PKNet form context
    → IndexedPKNet (unindexedForm form) (unindexedContext context)
  unindexed net = record { net = net ; agrees = _ }

  -- Indexing an instrument by its own moves: the place reached is the index.
  -- A context indexed this way assigns a musical space to every place, and
  -- `agrees` makes the choice a section of it.
  byPlace : (form : Form V o₁ ℓ₁ e₁) → IndexedForm V (Form.moves form) o₁ ℓ₁ e₁
  byPlace form = record { form = form ; index = idF }
