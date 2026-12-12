{-# OPTIONS --without-K --safe #-}
-- PK-nets indexed by the history of what was played.
--
-- The index is a monoid of histories.  Where a history leads depends on where
-- it started, so both the instrument and the musical space have a category of
-- states with the histories between them, and each sits over the monoid by
-- forgetting the states.
--
--   instrument      states of play, the same tiles at every state
--   musical space   keys, each with its own names for the notes; a history
--                   renames the notes
--   choice          the key a state of play is in
--   lens            the name each tile has in that key
--
-- Naturality of the lens says: play a history and then name a tile, or name
-- the tile and then rename it along the history, and the two names agree.
module Tonnetz.History where

open import Level using (0ℓ)
open import Relation.Binary.PropositionalEquality
  using (_≡_; refl; sym; trans; cong; cong₂)

open import Categories.Category.Core using (Category)
open import Categories.Category.Instance.Sets using (Sets)
open import Categories.Functor using (Functor; _∘F_)
open import Categories.NaturalTransformation using (ntHelper)
open import Categories.NaturalTransformation.NaturalIsomorphism using (niHelper)

open import Tonnetz.Action using (Mon; Action; asCategory; asFunctor)
open import Tonnetz.Indexed using (IndexedForm; IndexedContext; IndexedPKNet)

module _ {M : Mon} where

  open Mon M

  -- A history that leads from one state to another.
  record Leads (A : Action M) (x y : Action.Points A) : Set where
    open Action A
    field
      by      : Carrier
      arrives : act by x ≡ y

  open Leads

  -- The states an acting monoid moves between, with the histories that lead
  -- from one to another.
  reached : Action M → Category 0ℓ 0ℓ 0ℓ
  reached A = record
    { Obj       = Points
    ; _⇒_       = Leads A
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
    where open Action A

  -- Forgetting the states leaves the history.
  history : (A : Action M) → Functor (reached A) (asCategory M)
  history A = record
    { F₀           = λ _ → _
    ; F₁           = by
    ; identity     = refl
    ; homomorphism = refl
    ; F-resp-≈     = λ eq → eq
    }

  -- A map of states that respects every history carries the histories along.
  follow
    : (A B : Action M) (key : Action.Points A → Action.Points B)
    → (∀ m x → key (Action.act A m x) ≡ Action.act B m (key x))
    → Functor (reached A) (reached B)
  follow A B key respects = record
    { F₀           = key
    ; F₁           = λ {x} f → record
      { by      = by f
      ; arrives = trans (sym (respects (by f) x)) (cong key (arrives f))
      }
    ; identity     = refl
    ; homomorphism = refl
    ; F-resp-≈     = λ eq → eq
    }

  -- An instrument with a state of play: the same tiles at every state.
  historyForm : (A : Action M) (Tiles : Set) → IndexedForm (Sets 0ℓ) (asCategory M) 0ℓ 0ℓ 0ℓ
  historyForm A Tiles = record
    { form  = record
      { moves  = reached A
      ; places = record
        { F₀           = λ _ → Tiles
        ; F₁           = λ _ tile → tile
        ; identity     = λ _ → refl
        ; homomorphism = λ _ → refl
        ; F-resp-≈     = λ _ _ → refl
        }
      }
    ; index = history A
    }

  -- A musical space that depends on the history: the keys B, and the note
  -- names N that every history renames.
  historyContext : (B N : Action M) → IndexedContext (Sets 0ℓ) (asCategory M) 0ℓ 0ℓ 0ℓ
  historyContext B N = record
    { context = record
      { transformations = reached B
      ; objects         = asFunctor N ∘F history B
      }
    ; index   = history B
    }

  -- A reading of the tiles at each state that follows every history is a
  -- PK-net indexed by histories.
  historyNet
    : (A B N : Action M) {Tiles : Set}
      (key : Action.Points A → Action.Points B)
      (respects : ∀ m x → key (Action.act A m x) ≡ Action.act B m (key x))
      (read : Action.Points A → Tiles → Action.Points N)
    → (∀ m x tile → read (Action.act A m x) tile ≡ Action.act N m (read x tile))
    → IndexedPKNet (historyForm A Tiles) (historyContext B N)
  historyNet A B N key respects read follows = record
    { net    = record
      { choice = follow A B key respects
      ; lens   = ntHelper record
        { η       = read
        ; commute = λ {x} f tile →
            trans (cong (λ state → read state tile) (sym (arrives f)))
              (follows (by f) x tile)
        }
      }
    ; agrees = niHelper record
      { η       = λ _ → ε
      ; η⁻¹     = λ _ → ε
      ; commute = λ f → trans (∙-idˡ (by f)) (sym (∙-idʳ (by f)))
      ; iso     = λ _ → record { isoˡ = ∙-idˡ ε ; isoʳ = ∙-idˡ ε }
      }
    }
