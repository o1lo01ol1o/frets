{-# OPTIONS --erasure #-}
-- The lattice labelling is a PK-net.
--
-- The instrument is the lattice acting on its own points by displacement.  The
-- musical space is the integers acting on pitches by transposition.  A choice
-- of one interval per axis is a homomorphism from displacements to
-- transpositions, and the labelling is natural for it: moving and then reading
-- the pitch equals reading the pitch and then transposing.
--
-- This is the whole lattice, where every displacement applies to every point.
-- The tiling is the part of it selected by the cut, where a move applies only
-- at some points; that needs paths or relations and is not covered here.
module Tonnetz.Proof.Lattice where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer
  using ( addInteger-assoc; addInteger-comm; addInteger-idˡ; addInteger-idʳ
        ; mulInteger-zeroʳ; mulInteger-distributeˡ-addInteger )
open import Level using (0ℓ)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong; cong₂)

open import Categories.Category.Instance.Sets using (Sets)

open import Tonnetz.Action
  using (Mon; Action; Hom; actionForm; actionContext; equivariantNet)
open import Tonnetz.Lattice
open import Tonnetz.PKNet using (PKNet)

private
  axes-≡ : {a a′ b b′ c c′ d d′ : Integer}
         → a ≡ a′ → b ≡ b′ → c ≡ c′ → d ≡ d′
         → MkAxes4 a b c d ≡ MkAxes4 a′ b′ c′ d′
  axes-≡ refl refl refl refl = refl

  -- (a + b) + (c + d) ≡ (a + c) + (b + d)
  interchange : (a b c d : Integer) → (a + b) + (c + d) ≡ (a + c) + (b + d)
  interchange a b c d =
    trans (addInteger-assoc a b (c + d))
      (trans (cong (a +_)
               (trans (sym (addInteger-assoc b c d))
                 (trans (cong (_+ d) (addInteger-comm b c))
                   (addInteger-assoc c b d))))
        (sym (addInteger-assoc a c (b + d))))

addAxes-assoc : (x y z : Axes4 Integer) → addAxes (addAxes x y) z ≡ addAxes x (addAxes y z)
addAxes-assoc (MkAxes4 a b c d) (MkAxes4 a′ b′ c′ d′) (MkAxes4 a″ b″ c″ d″) =
  axes-≡ (addInteger-assoc a a′ a″) (addInteger-assoc b b′ b″)
         (addInteger-assoc c c′ c″) (addInteger-assoc d d′ d″)

addAxes-idˡ : (x : Axes4 Integer) → addAxes zeroAxes x ≡ x
addAxes-idˡ (MkAxes4 a b c d) =
  axes-≡ (addInteger-idˡ a) (addInteger-idˡ b) (addInteger-idˡ c) (addInteger-idˡ d)

addAxes-idʳ : (x : Axes4 Integer) → addAxes x zeroAxes ≡ x
addAxes-idʳ (MkAxes4 a b c d) =
  axes-≡ (addInteger-idʳ a) (addInteger-idʳ b) (addInteger-idʳ c) (addInteger-idʳ d)

-- A point at the origin has label zero, whatever the choice.
label-zero : (choice : Axes4 Integer) → label choice zeroAxes ≡ 0
label-zero (MkAxes4 a b c d) =
  cong₂ _+_
    (cong₂ _+_
      (cong₂ _+_ (mulInteger-zeroʳ a) (mulInteger-zeroʳ b))
      (mulInteger-zeroʳ c))
    (mulInteger-zeroʳ d)

-- The label is additive in the point: this is what makes a choice a
-- homomorphism and the labelling natural.
label-add
  : (choice x y : Axes4 Integer)
  → label choice (addAxes x y) ≡ label choice x + label choice y
label-add (MkAxes4 a b c d) (MkAxes4 x₁ x₂ x₃ x₄) (MkAxes4 y₁ y₂ y₃ y₄) =
  trans
    (cong₂ _+_
      (cong₂ _+_
        (cong₂ _+_
          (mulInteger-distributeˡ-addInteger a x₁ y₁)
          (mulInteger-distributeˡ-addInteger b x₂ y₂))
        (mulInteger-distributeˡ-addInteger c x₃ y₃))
      (mulInteger-distributeˡ-addInteger d x₄ y₄))
    (trans
      (cong (λ s → s + (c * x₃ + c * y₃) + (d * x₄ + d * y₄))
        (interchange (a * x₁) (a * y₁) (b * x₂) (b * y₂)))
      (trans
        (cong (_+ (d * x₄ + d * y₄))
          (interchange (a * x₁ + b * x₂) (a * y₁ + b * y₂) (c * x₃) (c * y₃)))
        (interchange
          (a * x₁ + b * x₂ + c * x₃) (a * y₁ + b * y₂ + c * y₃) (d * x₄) (d * y₄))))

-- Displacements of the lattice, under composition.
displacements : Mon
displacements = record
  { Carrier = Axes4 Integer
  ; ε       = zeroAxes
  ; _∙_     = addAxes
  ; ∙-assoc = addAxes-assoc
  ; ∙-idˡ   = addAxes-idˡ
  ; ∙-idʳ   = addAxes-idʳ
  }

-- Transpositions by a whole number of steps, under composition.
transpositions : Mon
transpositions = record
  { Carrier = Integer
  ; ε       = 0
  ; _∙_     = _+_
  ; ∙-assoc = addInteger-assoc
  ; ∙-idˡ   = addInteger-idˡ
  ; ∙-idʳ   = addInteger-idʳ
  }

-- The instrument: displacements moving lattice points.
latticePoints : Action displacements
latticePoints = record
  { Points = Axes4 Integer
  ; act    = addAxes
  ; act-ε  = addAxes-idˡ
  ; act-∙  = addAxes-assoc
  }

-- The musical space: transpositions moving pitches.
pitches : Action transpositions
pitches = record
  { Points = Integer
  ; act    = _+_
  ; act-ε  = addInteger-idˡ
  ; act-∙  = addInteger-assoc
  }

-- A choice of one interval per axis, as a homomorphism.
choiceHom : Axes4 Integer → Hom displacements transpositions
choiceHom choice = record
  { map   = label choice
  ; map-ε = label-zero choice
  ; map-∙ = label-add choice
  }

-- Today's labelling: the pitch at a point is its label above a base pitch.
latticeNet
  : (choice : Axes4 Integer) (base : Integer)
  → PKNet (actionForm latticePoints) (actionContext pitches)
latticeNet choice base =
  equivariantNet (choiceHom choice) latticePoints pitches
    (λ point → label choice point + base)
    (λ move point →
      trans (cong (_+ base) (label-add choice move point))
        (addInteger-assoc (label choice move) (label choice point) base))
