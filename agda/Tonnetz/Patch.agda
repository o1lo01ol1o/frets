{-# OPTIONS --without-K --safe #-}
-- Part of an acted-on set as an instrument, with moves that apply only where
-- they land inside the part.
--
-- This is how a tiling sits in its lattice.  The cut selects some lattice
-- points; a displacement is a move from a selected point only when it arrives
-- at another selected point.  Two moves between the same two points are the
-- same move, so the result of a journey does not depend on the route taken.
-- That matches "paths up to going round a tile" when the selected part has no
-- holes, which holds for a tiling of the plane.
--
-- A shape places several points at once (the corners of a tile), so the same
-- construction gives the instrument whose places are whole tiles.
module Tonnetz.Patch where

open import Level using (Level; 0ℓ)
open import Data.Unit using (⊤; tt)
open import Relation.Binary.PropositionalEquality
  using (_≡_; refl; sym; trans; cong; cong₂)

open import Categories.Category.Core using (Category)
open import Categories.Category.Instance.Sets using (Sets)
open import Categories.Functor using (Functor)
open import Categories.NaturalTransformation using (ntHelper)

open import Tonnetz.Action using (Mon; Action; asCategory; actionForm)
open import Tonnetz.PKNet using (Form; Context; PKNet; FormMap; changeForm)

module _ {M : Mon} (A : Action M) where
  open Mon M
  open Action A

  -- A shape names some positions and says where each one lies relative to a
  -- base point.  Moving the base point moves every position with it.
  record Shape : Set₁ where
    field
      Positions  : Set
      corner     : Positions → Points → Points
      corner-act : ∀ k m x → corner k (act m x) ≡ act m (corner k x)

  -- A single point.
  point : Shape
  point = record
    { Positions  = ⊤
    ; corner     = λ _ x → x
    ; corner-act = λ _ _ _ → refl
    }

  -- Positions reached from the base point by fixed moves.  The moves have to
  -- commute with every other move, so this asks for a commutative monoid.
  translates : (∀ x y → x ∙ y ≡ y ∙ x) → {Positions : Set} → (Positions → Carrier) → Shape
  translates ∙-comm offset = record
    { corner     = λ k x → act (offset k) x
    ; corner-act = λ k m x →
        trans (sym (act-∙ (offset k) m x))
          (trans (cong (λ n → act n x) (∙-comm (offset k) m))
            (act-∙ m (offset k) x))
    }

  -- A base point is covered when every corner of the shape placed there is
  -- selected.
  Covered : Shape → (Points → Set) → Points → Set
  Covered S Selected x = ∀ k → Selected (Shape.corner S k x)

  module _ (S : Shape) (Admissible : Points → Set) where
    open Shape S

    -- Somewhere the shape may be placed.
    record Placement : Set where
      field
        base       : Points
        admissible : Admissible base

    open Placement

    -- A move from one placement to another.  It exists only when it arrives.
    record Move (p q : Placement) : Set where
      field
        by      : Carrier
        arrives : act by (base p) ≡ base q

    open Move

    placements : Category 0ℓ 0ℓ 0ℓ
    placements = record
      { Obj       = Placement
      ; _⇒_       = Move
      ; _≈_       = λ f g → by f ≡ by g
      ; id        = record { by = ε ; arrives = act-ε _ }
      ; _∘_       = λ g f → record
        { by      = by g ∙ by f
        ; arrives = trans (act-∙ (by g) (by f) _)
                      (trans (cong (act (by g)) (arrives f)) (arrives g))
        }
      ; assoc     = ∙-assoc _ _ _
      ; sym-assoc = sym (∙-assoc _ _ _)
      ; identityˡ = ∙-idˡ _
      ; identityʳ = ∙-idʳ _
      ; identity² = ∙-idˡ ε
      ; equiv     = record { refl = refl ; sym = sym ; trans = trans }
      ; ∘-resp-≈  = cong₂ _∙_
      }

    -- The instrument: its places at each placement are the shape's positions.
    shapeForm : Form (Sets 0ℓ) 0ℓ 0ℓ 0ℓ
    shapeForm = record
      { moves  = placements
      ; places = record
        { F₀           = λ _ → Positions
        ; F₁           = λ _ k → k
        ; identity     = λ _ → refl
        ; homomorphism = λ _ → refl
        ; F-resp-≈     = λ _ _ → refl
        }
      }

    -- Every move of the part is a move of the whole, and every position is a
    -- point of the whole.
    shapeInclusion : FormMap shapeForm (actionForm A)
    shapeInclusion = record
      { onMoves  = record
        { F₀           = λ _ → tt
        ; F₁           = by
        ; identity     = refl
        ; homomorphism = refl
        ; F-resp-≈     = λ eq → eq
        }
      ; onPlaces = ntHelper record
        { η       = λ p k → corner k (base p)
        ; commute = λ {p} f k →
            trans (cong (corner k) (sym (arrives f)))
              (corner-act k (by f) (base p))
        }
      }

    -- A labelling of the whole restricts to the part.
    restrict
      : {o ℓ e : Level} {context : Context (Sets 0ℓ) o ℓ e}
      → PKNet (actionForm A) context → PKNet shapeForm context
    restrict = changeForm shapeInclusion
