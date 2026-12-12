{-# OPTIONS --without-K --safe #-}
-- PK-nets over an arbitrary base category.
--
-- This is Definition 1 of Popoff, Andreatta and Ehresmann, "Relational PK-Nets
-- for Transformational Music Analysis" (references/arXiv-1611.02249v1), with
-- the category of sets replaced by a parameter V.  The paper notes that the
-- definition does not depend on sets; V is where the kind of lens is chosen:
-- sets for a plain read, relations for a many-valued one.
--
-- The names follow the instrument reading in that directory's NOTES.md:
--
--   paper     here
--   Δ, R      Form     the moves of an instrument and the places they connect
--   C, S      Context  musical transformations and what they act on
--   F         choice   which transformation each move performs
--   φ         lens     the label of each place
module Tonnetz.PKNet where

open import Level using (Level; _⊔_; suc)
open import Categories.Category.Core using (Category)
open import Categories.Functor using (Functor; _∘F_)
open import Categories.NaturalTransformation
  using (NaturalTransformation; _∘ᵥ_; _∘ˡ_; _∘ʳ_)
open import Categories.NaturalTransformation.NaturalIsomorphism
  using (NaturalIsomorphism; associator; sym-associator)

private
  variable
    o ℓ e o′ ℓ′ e′ : Level
    o₁ ℓ₁ e₁ o₂ ℓ₂ e₂ : Level

-- The instrument: a category of moves and, for each of its objects, the places
-- found there.
record Form (V : Category o ℓ e) (o₁ ℓ₁ e₁ : Level)
    : Set (o ⊔ ℓ ⊔ e ⊔ suc (o₁ ⊔ ℓ₁ ⊔ e₁)) where
  field
    moves  : Category o₁ ℓ₁ e₁
    places : Functor moves V

-- The musical space: a category of transformations and what they act on.
record Context (V : Category o ℓ e) (o₁ ℓ₁ e₁ : Level)
    : Set (o ⊔ ℓ ⊔ e ⊔ suc (o₁ ⊔ ℓ₁ ⊔ e₁)) where
  field
    transformations : Category o₁ ℓ₁ e₁
    objects         : Functor transformations V

module _ {V : Category o ℓ e} where

  -- A PK-net of the given form and context.  Naturality of the lens says that
  -- making a move and then reading the label gives the same result as reading
  -- the label and then applying the chosen transformation.
  record PKNet (form : Form V o₁ ℓ₁ e₁) (context : Context V o₂ ℓ₂ e₂)
      : Set (o ⊔ ℓ ⊔ e ⊔ o₁ ⊔ ℓ₁ ⊔ e₁ ⊔ o₂ ⊔ ℓ₂ ⊔ e₂) where
    open Form form
    open Context context
    field
      choice : Functor moves transformations
      lens   : NaturalTransformation places (objects ∘F choice)

  -- A map of musical spaces: a functor on transformations with a compatible
  -- map on what they act on.  With the form fixed these are the paper's
  -- PK-homographies (Definition 12) in their strict form.
  record ContextMap (source : Context V o₁ ℓ₁ e₁) (target : Context V o₂ ℓ₂ e₂)
      : Set (o ⊔ ℓ ⊔ e ⊔ o₁ ⊔ ℓ₁ ⊔ e₁ ⊔ o₂ ⊔ ℓ₂ ⊔ e₂) where
    private
      module S = Context source
      module T = Context target
    field
      onTransformations : Functor S.transformations T.transformations
      onObjects         : NaturalTransformation S.objects (T.objects ∘F onTransformations)

  -- A map of instruments.  It points from the new instrument to the old one,
  -- because labellings are carried backwards along it.
  record FormMap (source : Form V o₁ ℓ₁ e₁) (target : Form V o₂ ℓ₂ e₂)
      : Set (o ⊔ ℓ ⊔ e ⊔ o₁ ⊔ ℓ₁ ⊔ e₁ ⊔ o₂ ⊔ ℓ₂ ⊔ e₂) where
    private
      module S = Form source
      module T = Form target
    field
      onMoves  : Functor S.moves T.moves
      onPlaces : NaturalTransformation S.places (T.places ∘F onMoves)

  private
    variable
      o₃ ℓ₃ e₃ : Level

  -- Changing the musical space under a fixed instrument: compose after.
  changeContext
    : {form : Form V o₁ ℓ₁ e₁}
      {source : Context V o₂ ℓ₂ e₂} {target : Context V o₃ ℓ₃ e₃}
    → ContextMap source target → PKNet form source → PKNet form target
  changeContext {target = target} m net = record
    { choice = onTransformations ∘F choice
    ; lens   = NaturalIsomorphism.F⇒G (associator choice onTransformations T.objects)
               ∘ᵥ (onObjects ∘ʳ choice)
               ∘ᵥ lens
    }
    where
      module T = Context target
      open ContextMap m
      open PKNet net

  -- Changing the instrument under a fixed musical space: compose before.
  changeForm
    : {source : Form V o₁ ℓ₁ e₁} {target : Form V o₂ ℓ₂ e₂}
      {context : Context V o₃ ℓ₃ e₃}
    → FormMap source target → PKNet target context → PKNet source context
  changeForm {context = context} m net = record
    { choice = choice ∘F onMoves
    ; lens   = NaturalIsomorphism.F⇒G (associator onMoves choice C.objects)
               ∘ᵥ (lens ∘ʳ onMoves)
               ∘ᵥ onPlaces
    }
    where
      module C = Context context
      open FormMap m
      open PKNet net

-- Changing the kind of lens: a functor between base categories carries forms,
-- contexts and PK-nets along with it.  A construction that needs only a read
-- is written over sets and reached from a richer base through the functor that
-- forgets everything but the read (see Tonnetz.Lens).
module _ {V : Category o ℓ e} {W : Category o′ ℓ′ e′} (U : Functor V W) where

  baseForm : Form V o₁ ℓ₁ e₁ → Form W o₁ ℓ₁ e₁
  baseForm form = record { moves = moves ; places = U ∘F places }
    where open Form form

  baseContext : Context V o₁ ℓ₁ e₁ → Context W o₁ ℓ₁ e₁
  baseContext context = record
    { transformations = transformations ; objects = U ∘F objects }
    where open Context context

  changeBase
    : {form : Form V o₁ ℓ₁ e₁} {context : Context V o₂ ℓ₂ e₂}
    → PKNet form context → PKNet (baseForm form) (baseContext context)
  changeBase {context = context} net = record
    { choice = choice
    ; lens   = NaturalIsomorphism.F⇒G (sym-associator choice C.objects U)
               ∘ᵥ (U ∘ˡ lens)
    }
    where
      module C = Context context
      open PKNet net
