{-# OPTIONS --without-K --safe #-}

-- Instruments from moves and the relations their tiles state.
--
-- A tiling has kinds of edge and kinds of tile.  Going round a tile is two
-- ways of playing that end in the same place, so a tile is an equation between
-- two sequences of moves.  The rhombus says "a then b is b then a"; a hexagon
-- of the honeycomb says "P, L, R, P, L, R is nothing".  The moves with these
-- equations form a category, and it is the form Δ of a PK-net.
--
-- Anything that carries the moves out and satisfies the equations is a functor
-- from that category to sets (`realise`).  The drawn tiling is one: its corners,
-- with a step along each kind of edge.  A musical space is another: its
-- objects, with a transformation for each kind of edge.  So the transformations
-- a tiling can carry are exactly those that satisfy what its tiles state, and
-- nothing in this module says they are transpositions, or that they commute.
--
-- The four-axis lattice is the case where every tile says two moves commute
-- (Tonnetz.Proof.Presented).
module Tonnetz.Presented where

open import Level using (0ℓ)
open import Data.Unit using (⊤)
open import Data.List.Base using (List; []; _∷_; _++_)
open import Data.List.Properties using (++-assoc; ++-identityʳ)
open import Relation.Binary.PropositionalEquality
  using (_≡_; refl; sym; trans; cong)

open import Categories.Category.Core using (Category)
open import Categories.Category.Instance.Sets using (Sets)
open import Categories.Functor using (Functor)
open import Categories.NaturalTransformation using (ntHelper)

open import Tonnetz.PKNet using (Form; Context; PKNet)

-- Playing a sequence of moves from a place, given what each move does.
runWith : {Move Place : Set} → (Move → Place → Place) → List Move → Place → Place
runWith step []      x = x
runWith step (m ∷ w) x = runWith step w (step m x)

-- Playing each move of a sequence as a sequence of other moves.
playWith : {Move Move′ : Set} → (Move → List Move′) → List Move → List Move′
playWith plays []      = []
playWith plays (m ∷ w) = plays m ++ playWith plays w

-- The kinds of edge and of tile, and the two ways round each tile.  A sequence
-- lists its moves in the order they are played.
record Presentation : Set₁ where
  field
    Move    : Set
    Tile    : Set
    oneWay  : Tile → List Move
    otherWay : Tile → List Move

module _ (P : Presentation) where
  open Presentation P

  infix 4 _≈_
  infixr 5 _then_

  -- Two sequences of moves that the tiles make equal.
  data _≈_ : List Move → List Move → Set where
    round  : ∀ t → oneWay t ≈ otherWay t
    same   : ∀ {u} → u ≈ u
    back   : ∀ {u v} → u ≈ v → v ≈ u
    both   : ∀ {u v w} → u ≈ v → v ≈ w → u ≈ w
    _then_ : ∀ {u u′ v v′} → u ≈ u′ → v ≈ v′ → (u ++ v) ≈ (u′ ++ v′)

  private
    same-as : ∀ {u v} → u ≡ v → u ≈ v
    same-as refl = same

  -- The moves as a category with one object.  Composing plays the first
  -- sequence and then the second.
  Moves : Category 0ℓ 0ℓ 0ℓ
  Moves = record
    { Obj       = ⊤
    ; _⇒_       = λ _ _ → List Move
    ; _≈_       = _≈_
    ; id        = []
    ; _∘_       = λ later first → first ++ later
    ; assoc     = λ {_} {_} {_} {_} {f} {g} {h} → same-as (sym (++-assoc f g h))
    ; sym-assoc = λ {_} {_} {_} {_} {f} {g} {h} → same-as (++-assoc f g h)
    ; identityˡ = λ {_} {_} {f} → same-as (++-identityʳ f)
    ; identityʳ = same
    ; identity² = same
    ; equiv     = record { refl = same ; sym = back ; trans = both }
    ; ∘-resp-≈  = λ later first → first then later
    }

  -- Something that carries the moves out and satisfies every tile.
  record Realisation : Set₁ where
    field
      Place : Set
      step  : Move → Place → Place

    run : List Move → Place → Place
    run = runWith step

    field
      closes : ∀ t x → run (oneWay t) x ≡ run (otherWay t) x

    run-++ : ∀ u v x → run (u ++ v) x ≡ run v (run u x)
    run-++ []      v x = refl
    run-++ (m ∷ u) v x = run-++ u v (step m x)

    -- Sequences the tiles make equal end in the same place.
    run-resp : ∀ {u v} → u ≈ v → ∀ x → run u x ≡ run v x
    run-resp (round t) x = closes t x
    run-resp same x = refl
    run-resp (back p) x = sym (run-resp p x)
    run-resp (both p q) x = trans (run-resp p x) (run-resp q x)
    run-resp (_then_ {u} {u′} {v} {v′} p q) x =
      trans (run-++ u v x)
        (trans (cong (run v) (run-resp p x))
          (trans (run-resp q (run u′ x)) (sym (run-++ u′ v′ x))))

  -- A realisation is a functor from the moves to sets.
  realise : Realisation → Functor Moves (Sets 0ℓ)
  realise R = record
    { F₀           = λ _ → Place
    ; F₁           = run
    ; identity     = λ _ → refl
    ; homomorphism = λ {_} {_} {_} {f} {g} x → run-++ f g x
    ; F-resp-≈     = run-resp
    }
    where open Realisation R

  -- A realisation as an instrument, and as a musical space.
  asForm : Realisation → Form (Sets 0ℓ) 0ℓ 0ℓ 0ℓ
  asForm R = record { moves = Moves ; places = realise R }

  asContext : Realisation → Context (Sets 0ℓ) 0ℓ 0ℓ 0ℓ
  asContext R = record { transformations = Moves ; objects = realise R }

-- A choice: each kind of edge of one presentation is played as a sequence of
-- moves of another, so that every tile of the first still closes.
record Choice (P Q : Presentation) : Set where
  private
    module P = Presentation P
    module Q = Presentation Q
  field
    plays : P.Move → List Q.Move

  playAll : List P.Move → List Q.Move
  playAll = playWith plays

  field
    keeps : ∀ t → _≈_ Q (playAll (P.oneWay t)) (playAll (P.otherWay t))

  playAll-++ : ∀ u v → playAll (u ++ v) ≡ playAll u ++ playAll v
  playAll-++ []      v = refl
  playAll-++ (m ∷ u) v =
    trans (cong (plays m ++_) (playAll-++ u v))
      (sym (++-assoc (plays m) (playAll u) (playAll v)))

  playAll-resp : ∀ {u v} → _≈_ P u v → _≈_ Q (playAll u) (playAll v)
  playAll-resp (round t) = keeps t
  playAll-resp same = same
  playAll-resp (back p) = back (playAll-resp p)
  playAll-resp (both p q) = both (playAll-resp p) (playAll-resp q)
  playAll-resp (_then_ {u} {u′} {v} {v′} p q) =
    both (same-as (playAll-++ u v))
      (both (playAll-resp p then playAll-resp q) (same-as (sym (playAll-++ u′ v′))))
    where
      same-as : ∀ {a b} → a ≡ b → _≈_ Q a b
      same-as refl = same

-- A choice is a functor between the categories of moves.
choose : {P Q : Presentation} → Choice P Q → Functor (Moves P) (Moves Q)
choose {P} {Q} c = record
  { F₀           = λ x → x
  ; F₁           = playAll
  ; identity     = same
  ; homomorphism = λ {_} {_} {_} {f} {g} → same-as (playAll-++ f g)
  ; F-resp-≈     = playAll-resp
  }
  where
    open Choice c
    same-as : ∀ {a b} → a ≡ b → _≈_ Q a b
    same-as refl = same

-- Every kind of edge plays itself.
asItself : (P : Presentation) → Choice P P
asItself P = record
  { plays = λ m → m ∷ []
  ; keeps = λ t → both (same-as (flat (oneWay t))) (both (round t) (same-as (sym (flat (otherWay t)))))
  }
  where
    open Presentation P
    same-as : ∀ {a b} → a ≡ b → _≈_ P a b
    same-as refl = same
    flat : ∀ w → playWith (λ m → m ∷ []) w ≡ w
    flat []      = refl
    flat (m ∷ w) = cong (m ∷_) (flat w)

module _ {P Q : Presentation} (c : Choice P Q) where
  private
    module P = Presentation P
    module C = Choice c

  -- A musical space for the chosen moves is one for the tiling's own moves:
  -- each kind of edge does what its sequence does.  Choices carry musical
  -- spaces backwards.
  along : Realisation Q → Realisation P
  along R = record
    { Place  = Place
    ; step   = λ m → run (C.plays m)
    ; closes = λ t x →
        trans (sym (unfold (P.oneWay t) x))
          (trans (run-resp (C.keeps t) x) (unfold (P.otherWay t) x))
    }
    where
      open Realisation R
      unfold : ∀ w x → run (C.playAll w) x ≡ runWith (λ m → run (C.plays m)) w x
      unfold []      x = refl
      unfold (m ∷ w) x =
        trans (run-++ (C.plays m) (C.playAll w) x) (unfold w (run (C.plays m) x))

  -- The lens: a label for every place of the tiling, such that stepping along
  -- an edge and then reading the label is reading it and then playing what
  -- that kind of edge was chosen to play.  That is a PK-net.
  labelled
    : (tiling : Realisation P) (music : Realisation Q)
      (label : Realisation.Place tiling → Realisation.Place music)
    → (∀ m x → label (Realisation.step tiling m x)
               ≡ Realisation.run music (C.plays m) (label x))
    → PKNet (asForm P tiling) (asContext Q music)
  labelled tiling music label natural = record
    { choice = choose c
    ; lens   = ntHelper record
      { η       = λ _ → label
      ; commute = follows
      }
    }
    where
      module T = Realisation tiling
      module M = Realisation music
      follows : ∀ w x → label (T.run w x) ≡ M.run (C.playAll w) (label x)
      follows []      x = refl
      follows (m ∷ w) x =
        trans (follows w (T.step m x))
          (trans (cong (M.run (C.playAll w)) (natural m x))
            (sym (M.run-++ (C.plays m) (C.playAll w) (label x))))
