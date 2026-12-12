{-# OPTIONS --without-K --safe #-}

-- Instruments whose corners come in kinds.
--
-- Tonnetz.Presented takes every corner of a tiling to be like every other:
-- each kind of edge leaves each corner.  That holds for the rhombus tilings
-- and for the honeycomb.  It fails for the tiling of seventh chords, where six
-- edges meet at a minor seventh and four at the other chords, and an edge that
-- lowers the seventh of a major seventh chord has nothing to do at a minor
-- seventh.
--
-- So here a corner has a kind, an edge goes from one kind to another, and a
-- route is a sequence of edges that fit end to end.  A tile is still an
-- equation between two routes.  The moves with these equations form a category
-- with one object for each kind, which is the form Δ of a PK-net as the paper
-- has it, and whatever carries the moves out and satisfies the equations is a
-- functor from it to sets.
--
-- Tonnetz.Presented is the case of a single kind.
module Tonnetz.Sorted where

open import Level using (0ℓ)
open import Relation.Binary.PropositionalEquality
  using (_≡_; refl; sym; trans; cong)

open import Categories.Category.Core using (Category)
open import Categories.Category.Instance.Sets using (Sets)
open import Categories.Functor using (Functor)
open import Categories.NaturalTransformation using (ntHelper)

open import Tonnetz.PKNet using (Form; Context; PKNet)

infixr 5 _∷_

-- A route from a corner of one kind to a corner of another: edges in the
-- order they are gone along.
data Route {Kind : Set} (Move : Kind → Kind → Set) : Kind → Kind → Set where
  []  : ∀ {k} → Route Move k k
  _∷_ : ∀ {k l m} → Move k l → Route Move l m → Route Move k m

module _ {Kind : Set} {Move : Kind → Kind → Set} where

  infixr 5 _++_

  -- One route and then another.
  _++_ : ∀ {k l m} → Route Move k l → Route Move l m → Route Move k m
  []      ++ v = v
  (m ∷ u) ++ v = m ∷ (u ++ v)

  ++-assoc
    : ∀ {k l m n} (u : Route Move k l) (v : Route Move l m) (w : Route Move m n)
    → (u ++ v) ++ w ≡ u ++ (v ++ w)
  ++-assoc []      v w = refl
  ++-assoc (m ∷ u) v w = cong (m ∷_) (++-assoc u v w)

  ++-identityʳ : ∀ {k l} (u : Route Move k l) → u ++ [] ≡ u
  ++-identityʳ []      = refl
  ++-identityʳ (m ∷ u) = cong (m ∷_) (++-identityʳ u)

  -- Going along a route from a place, given what each move does.
  runWith
    : {Place : Kind → Set} → (∀ {k l} → Move k l → Place k → Place l)
    → ∀ {k l} → Route Move k l → Place k → Place l
  runWith step []      x = x
  runWith step (m ∷ w) x = runWith step w (step m x)

-- Playing each move of a route as a route of other moves.
playWith
  : {Kind Kind′ : Set} {Move : Kind → Kind → Set} {Move′ : Kind′ → Kind′ → Set}
    (kind : Kind → Kind′)
  → (∀ {k l} → Move k l → Route Move′ (kind k) (kind l))
  → ∀ {k l} → Route Move k l → Route Move′ (kind k) (kind l)
playWith kind plays []      = []
playWith kind plays (m ∷ w) = plays m ++ playWith kind plays w

-- The kinds of corner, of edge and of tile, and the two ways round each tile.
record Presentation : Set₁ where
  field
    Kind     : Set
    Move     : Kind → Kind → Set
    Tile     : Set
    tileFrom : Tile → Kind
    tileTo   : Tile → Kind
    oneWay   : (t : Tile) → Route Move (tileFrom t) (tileTo t)
    otherWay : (t : Tile) → Route Move (tileFrom t) (tileTo t)

module _ (P : Presentation) where
  open Presentation P

  infix 4 _≈_
  infixr 5 _then_

  -- Two routes that the tiles make equal.
  data _≈_ : ∀ {k l} → Route Move k l → Route Move k l → Set where
    round  : ∀ t → oneWay t ≈ otherWay t
    same   : ∀ {k l} {u : Route Move k l} → u ≈ u
    back   : ∀ {k l} {u v : Route Move k l} → u ≈ v → v ≈ u
    both   : ∀ {k l} {u v w : Route Move k l} → u ≈ v → v ≈ w → u ≈ w
    _then_ : ∀ {k l m} {u u′ : Route Move k l} {v v′ : Route Move l m}
           → u ≈ u′ → v ≈ v′ → (u ++ v) ≈ (u′ ++ v′)

  private
    same-as : ∀ {k l} {u v : Route Move k l} → u ≡ v → u ≈ v
    same-as refl = same

  -- The moves as a category with one object for each kind of corner.
  -- Composing goes along the first route and then the second.
  Moves : Category 0ℓ 0ℓ 0ℓ
  Moves = record
    { Obj       = Kind
    ; _⇒_       = Route Move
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

  -- Something that carries the moves out and satisfies every tile: places of
  -- each kind, and what each move does to them.
  record Realisation : Set₁ where
    field
      Place : Kind → Set
      step  : ∀ {k l} → Move k l → Place k → Place l

    run : ∀ {k l} → Route Move k l → Place k → Place l
    run = runWith {Place = Place} step

    field
      closes : ∀ t x → run (oneWay t) x ≡ run (otherWay t) x

    run-++
      : ∀ {k l m} (u : Route Move k l) (v : Route Move l m) x
      → run (u ++ v) x ≡ run v (run u x)
    run-++ []      v x = refl
    run-++ (m ∷ u) v x = run-++ u v (step m x)

    -- Routes the tiles make equal end in the same place.
    run-resp : ∀ {k l} {u v : Route Move k l} → u ≈ v → ∀ x → run u x ≡ run v x
    run-resp (round t) x = closes t x
    run-resp same x = refl
    run-resp (back p) x = sym (run-resp p x)
    run-resp (both p q) x = trans (run-resp p x) (run-resp q x)
    run-resp (_then_ {u = u} {u′} {v} {v′} p q) x =
      trans (run-++ u v x)
        (trans (cong (run v) (run-resp p x))
          (trans (run-resp q (run u′ x)) (sym (run-++ u′ v′ x))))

  -- A realisation is a functor from the moves to sets.
  realise : Realisation → Functor Moves (Sets 0ℓ)
  realise R = record
    { F₀           = Place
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

-- A choice: each kind of corner of one presentation is read as a kind of the
-- other, and each kind of edge is played as a route, so that every tile of the
-- first still closes.
record Choice (P Q : Presentation) : Set where
  private
    module P = Presentation P
    module Q = Presentation Q
  field
    kind  : P.Kind → Q.Kind
    plays : ∀ {k l} → P.Move k l → Route Q.Move (kind k) (kind l)

  playAll : ∀ {k l} → Route P.Move k l → Route Q.Move (kind k) (kind l)
  playAll = playWith kind plays

  field
    keeps : ∀ t → _≈_ Q (playAll (P.oneWay t)) (playAll (P.otherWay t))

  playAll-++
    : ∀ {k l m} (u : Route P.Move k l) (v : Route P.Move l m)
    → playAll (u ++ v) ≡ playAll u ++ playAll v
  playAll-++ []      v = refl
  playAll-++ (m ∷ u) v =
    trans (cong (plays m ++_) (playAll-++ u v))
      (sym (++-assoc (plays m) (playAll u) (playAll v)))

  private
    same-as : ∀ {k l} {u v : Route Q.Move k l} → u ≡ v → _≈_ Q u v
    same-as refl = same

  playAll-resp
    : ∀ {k l} {u v : Route P.Move k l} → _≈_ P u v → _≈_ Q (playAll u) (playAll v)
  playAll-resp (round t) = keeps t
  playAll-resp same = same
  playAll-resp (back p) = back (playAll-resp p)
  playAll-resp (both p q) = both (playAll-resp p) (playAll-resp q)
  playAll-resp (_then_ {u = u} {u′} {v} {v′} p q) =
    both (same-as (playAll-++ u v))
      (both (playAll-resp p then playAll-resp q) (same-as (sym (playAll-++ u′ v′))))

-- A choice is a functor between the categories of moves.
choose : {P Q : Presentation} → Choice P Q → Functor (Moves P) (Moves Q)
choose {P} {Q} c = record
  { F₀           = kind
  ; F₁           = playAll
  ; identity     = same
  ; homomorphism = λ {_} {_} {_} {f} {g} → same-as (playAll-++ f g)
  ; F-resp-≈     = playAll-resp
  }
  where
    open Choice c
    same-as : ∀ {k l} {u v : Route (Presentation.Move Q) k l} → u ≡ v → _≈_ Q u v
    same-as refl = same

-- Every kind of edge plays itself.
asItself : (P : Presentation) → Choice P P
asItself P = record
  { kind  = λ k → k
  ; plays = λ m → m ∷ []
  ; keeps = λ t →
      both (same-as (flat (oneWay t))) (both (round t) (same-as (sym (flat (otherWay t)))))
  }
  where
    open Presentation P
    same-as : ∀ {k l} {u v : Route Move k l} → u ≡ v → _≈_ P u v
    same-as refl = same
    flat : ∀ {k l} (w : Route Move k l) → playWith (λ k → k) (λ m → m ∷ []) w ≡ w
    flat []      = refl
    flat (m ∷ w) = cong (m ∷_) (flat w)

module _ {P Q : Presentation} (c : Choice P Q) where
  private
    module P = Presentation P
    module C = Choice c

  -- A musical space for the chosen moves is one for the tiling's own moves:
  -- each kind of edge does what its route does.  Choices carry musical spaces
  -- backwards.
  along : Realisation Q → Realisation P
  along R = record
    { Place  = λ k → Place (C.kind k)
    ; step   = λ m → run (C.plays m)
    ; closes = λ t x →
        trans (sym (unfold (P.oneWay t) x))
          (trans (run-resp (C.keeps t) x) (unfold (P.otherWay t) x))
    }
    where
      open Realisation R
      unfold
        : ∀ {k l} (w : Route P.Move k l) x
        → run (C.playAll w) x
        ≡ runWith {Place = λ k → Place (C.kind k)} (λ m → run (C.plays m)) w x
      unfold []      x = refl
      unfold (m ∷ w) x =
        trans (run-++ (C.plays m) (C.playAll w) x) (unfold w (run (C.plays m) x))

  -- The lens: a label for every place of the tiling, such that going along an
  -- edge and then reading the label is reading it and then playing what that
  -- kind of edge was chosen to play.  That is a PK-net.
  labelled
    : (tiling : Realisation P) (music : Realisation Q)
      (label : ∀ k → Realisation.Place tiling k → Realisation.Place music (C.kind k))
    → (∀ {k l} (m : P.Move k l) x
        → label l (Realisation.step tiling m x)
        ≡ Realisation.run music (C.plays m) (label k x))
    → PKNet (asForm P tiling) (asContext Q music)
  labelled tiling music label natural = record
    { choice = choose c
    ; lens   = ntHelper record
      { η       = label
      ; commute = follows
      }
    }
    where
      module T = Realisation tiling
      module M = Realisation music
      follows
        : ∀ {k l} (w : Route P.Move k l) x
        → label l (T.run w x) ≡ M.run (C.playAll w) (label k x)
      follows []      x = refl
      follows (m ∷ w) x =
        trans (follows w (T.step m x))
          (trans (cong (M.run (C.playAll w)) (natural m x))
            (sym (M.run-++ (C.plays m) (C.playAll w) (label _ x))))
