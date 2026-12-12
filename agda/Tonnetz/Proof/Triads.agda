{-# OPTIONS --erasure #-}

-- The honeycomb of triads is a PK-net whose moves do not commute.
--
--   * The honeycomb as moves and tiles (`honeycomb`): three kinds of edge;
--     going along an edge twice returns, and a hexagon is First, Second,
--     Third, First, Second, Third.
--   * The drawn corners satisfy this (`corners`), and so do the triads under
--     P, L and R (`triads`), with roots as pitches and nothing modulo 12.
--   * The label is natural (`triadAt-natural`), so it is a PK-net
--     (`honeycombNet`).
--   * A hexagon is six corners joined by First, Second, Third twice over
--     (`hexagon-round`), every one of its six triads contains its note
--     (`hexagon-shares`), and a corner lies on the three hexagons said to
--     meet at it (`corner-meets`).  So pressing a hexagon can sound that one
--     note.
--   * P and L do not commute (`not-commuting`), so no rhombus tiling carries
--     them on its axes.  Going P, L three times round returns to the same
--     chord an octave lower (`hexatonic-octave`): that cycle closes only for
--     pitch classes, and the honeycomb does not contain it as a tile.
module Tonnetz.Proof.Triads where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer
  using (addInteger-assoc; addInteger-comm; mulInteger-distributeˡ-addInteger)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong; cong₂)
open import Relation.Nullary using (¬_)
open import Data.List.Membership.Propositional using (_∈_)
open import Data.List.Relation.Unary.Any using (here; there)
import Data.List.Relation.Unary.All as Every

open import Tonnetz.PKNet using (PKNet)
open import Tonnetz.Presented
open import Tonnetz.Proof.Arith using (add-sub; sub-cancel)
open import Tonnetz.Triads

data HexTile : Set where
  twice   : Edge → HexTile
  hexagon : HexTile

honeycomb : Presentation
honeycomb = record
  { Move     = Edge
  ; Tile     = HexTile
  ; oneWay   = λ where
      (twice e) → e ∷ e ∷ []
      hexagon   → First ∷ Second ∷ Third ∷ First ∷ Second ∷ Third ∷ []
  ; otherWay = λ _ → []
  }

private
  swap-last : (x y z : Integer) → (x + y) + z ≡ (x + z) + y
  swap-last x y z =
    trans (addInteger-assoc x y z)
      (trans (cong (x +_) (addInteger-comm y z)) (sym (addInteger-assoc x z y)))

-- The drawn honeycomb: every edge leads back, and every hexagon closes.
corners : Realisation honeycomb
corners = record { Place = Corner ; step = cross ; closes = closes }
  where
    closes : ∀ t x → runWith cross (Presentation.oneWay honeycomb t) x ≡ x
    closes (twice First) (MkCorner i j True) = refl
    closes (twice First) (MkCorner i j False) = refl
    closes (twice Second) (MkCorner i j True) = cong (λ k → MkCorner k j True) (add-sub i 1)
    closes (twice Second) (MkCorner i j False) = cong (λ k → MkCorner k j False) (sub-cancel i 1)
    closes (twice Third) (MkCorner i j True) = cong (λ k → MkCorner i k True) (sub-cancel j 1)
    closes (twice Third) (MkCorner i j False) = cong (λ k → MkCorner i k False) (add-sub j 1)
    closes hexagon (MkCorner i j True) =
      cong₂ (λ k l → MkCorner k l True) (sub-cancel i 1) (sub-cancel j 1)
    closes hexagon (MkCorner i j False) =
      cong₂ (λ k l → MkCorner k l False) (add-sub i 1) (add-sub j 1)

-- Triads under P, L and R satisfy the same equations.
triads : Realisation honeycomb
triads = record { Place = Triad ; step = transform ; closes = closes }
  where
    closes : ∀ t x → runWith transform (Presentation.oneWay honeycomb t) x ≡ x
    closes (twice First) (MkTriad r True) = refl
    closes (twice First) (MkTriad r False) = refl
    closes (twice Second) (MkTriad r True) = cong (λ k → MkTriad k True) (add-sub r 4)
    closes (twice Second) (MkTriad r False) = cong (λ k → MkTriad k False) (sub-cancel r 4)
    closes (twice Third) (MkTriad r True) = cong (λ k → MkTriad k True) (sub-cancel r 3)
    closes (twice Third) (MkTriad r False) = cong (λ k → MkTriad k False) (add-sub r 3)
    closes hexagon (MkTriad r True) =
      cong (λ k → MkTriad k True)
        (trans (swap-last ((r - 4) - 3) 4 3)
          (trans (cong (_+ 4) (sub-cancel (r - 4) 3)) (sub-cancel r 4)))
    closes hexagon (MkTriad r False) =
      cong (λ k → MkTriad k False)
        (trans (swap-last ((r + 4) + 3) (negate 4) (negate 3))
          (trans (cong (_+ negate 4) (add-sub (r + 4) 3)) (add-sub r 4)))

-- Going along an edge and reading the triad is reading it and transforming.
triadAt-natural
  : (base : Integer) (e : Edge) (c : Corner)
  → triadAt base (cross e c) ≡ transform e (triadAt base c)
triadAt-natural base First (MkCorner i j u) = refl
triadAt-natural base Second (MkCorner i j True) =
  cong (λ k → MkTriad k False)
    (trans (cong ((base + 3 * j) +_) (mulInteger-distributeˡ-addInteger 4 i 1))
      (sym (addInteger-assoc (base + 3 * j) (4 * i) 4)))
triadAt-natural base Second (MkCorner i j False) =
  cong (λ k → MkTriad k True)
    (trans (cong ((base + 3 * j) +_) (mulInteger-distributeˡ-addInteger 4 i (negate 1)))
      (sym (addInteger-assoc (base + 3 * j) (4 * i) (negate 4))))
triadAt-natural base Third (MkCorner i j True) =
  cong (λ k → MkTriad k False)
    (trans
      (cong (λ k → (base + k) + 4 * i) (mulInteger-distributeˡ-addInteger 3 j (negate 1)))
      (trans (cong (_+ 4 * i) (sym (addInteger-assoc base (3 * j) (negate 3))))
        (swap-last (base + 3 * j) (negate 3) (4 * i))))
triadAt-natural base Third (MkCorner i j False) =
  cong (λ k → MkTriad k True)
    (trans
      (cong (λ k → (base + k) + 4 * i) (mulInteger-distributeˡ-addInteger 3 j 1))
      (trans (cong (_+ 4 * i) (sym (addInteger-assoc base (3 * j) 3)))
        (swap-last (base + 3 * j) 3 (4 * i))))

-- The honeycomb of triads: the classical Tonnetz seen from its chords.
honeycombNet : Integer → PKNet (asForm honeycomb corners) (asContext honeycomb triads)
honeycombNet base =
  labelled (asItself honeycomb) corners triads (triadAt base) (triadAt-natural base)

-- The corners visited from a corner by a list of edges, the last one left out.
visited : Corner → List Edge → List Corner
visited c [] = []
visited c (e ∷ es) = c ∷ visited (cross e c) es

-- A hexagon's corners are the ones visited going First, Second, Third twice
-- over.  The walk returns to its start by `closes corners hexagon`.
hexagon-round
  : (h : Hexagon)
  → hexagonCorners h
  ≡ visited (MkCorner (hexagonColumn h) (hexagonRow h) True)
      (First ∷ Second ∷ Third ∷ First ∷ Second ∷ Third ∷ [])
hexagon-round (MkHexagon p q) =
  cong
    (λ k →
      MkCorner p q True
        ∷ MkCorner p q False
        ∷ MkCorner (p - 1) q True
        ∷ MkCorner (p - 1) (q - 1) False
        ∷ MkCorner (p - 1) (q - 1) True
        ∷ MkCorner k (q - 1) False
        ∷ [])
    (sym (sub-cancel p 1))

private
  pair-up : (a b c d : Integer) → (a + b) + (c + d) ≡ (a + c) + (b + d)
  pair-up a b c d =
    trans (addInteger-assoc a b (c + d))
      (trans
        (cong (a +_)
          (trans (sym (addInteger-assoc b c d))
            (trans (cong (_+ d) (addInteger-comm b c)) (addInteger-assoc c b d))))
        (sym (addInteger-assoc a c (b + d))))

  four-back : (p : Integer) → 4 * (p - 1) + 4 ≡ 4 * p
  four-back p =
    trans (cong (_+ 4) (mulInteger-distributeˡ-addInteger 4 p (negate 1)))
      (sub-cancel (4 * p) 4)

  three-back : (q : Integer) → 3 * (q - 1) + 3 ≡ 3 * q
  three-back q =
    trans (cong (_+ 3) (mulInteger-distributeˡ-addInteger 3 q (negate 1)))
      (sub-cancel (3 * q) 3)

  row-back : (base q : Integer) → (base + 3 * (q - 1)) + 3 ≡ base + 3 * q
  row-back base q =
    trans (addInteger-assoc base (3 * (q - 1)) 3) (cong (base +_) (three-back q))

  -- The third of the major triad one column back.
  as-third : (base p q : Integer) → ((base + 3 * q) + 4 * (p - 1)) + 4 ≡ (base + 3 * q) + 4 * p
  as-third base p q =
    trans (addInteger-assoc (base + 3 * q) (4 * (p - 1)) 4)
      (cong ((base + 3 * q) +_) (four-back p))

  -- The third of the minor triad one row back.
  as-minor-third
    : (base p q : Integer) → ((base + 3 * (q - 1)) + 4 * p) + 3 ≡ (base + 3 * q) + 4 * p
  as-minor-third base p q =
    trans (swap-last (base + 3 * (q - 1)) (4 * p) 3) (cong (_+ 4 * p) (row-back base q))

  -- The fifth of both triads one column and one row back.
  as-fifth
    : (base p q : Integer)
    → ((base + 3 * (q - 1)) + 4 * (p - 1)) + 7 ≡ (base + 3 * q) + 4 * p
  as-fifth base p q =
    trans (pair-up (base + 3 * (q - 1)) (4 * (p - 1)) 3 4)
      (cong₂ _+_ (row-back base q) (four-back p))

-- Every corner of a hexagon holds a triad that contains the hexagon's note:
-- as root of two of them, as third of two and as fifth of two.
hexagon-shares
  : (base : Integer) (h : Hexagon)
  → Every.All (λ c → hexagonNote base h ∈ triadNotes (triadAt base c)) (hexagonCorners h)
hexagon-shares base (MkHexagon p q) =
  here refl
    Every.∷ here refl
    Every.∷ there (here (sym (as-third base p q)))
    Every.∷ there (there (here (sym (as-fifth base p q))))
    Every.∷ there (there (here (sym (as-fifth base p q))))
    Every.∷ there (here (sym (as-minor-third base p q)))
    Every.∷ Every.[]

-- A corner is one of the corners of each of the three hexagons that meet at
-- it.
corner-meets
  : (c : Corner) → Every.All (λ h → c ∈ hexagonCorners h) (cornerHexagons c)
corner-meets (MkCorner i j True) =
  here refl
    Every.∷ there (there (here (cong (λ k → MkCorner k j True) (sym (add-sub i 1)))))
    Every.∷ there (there (there (there (here
      (cong₂ (λ k l → MkCorner k l True) (sym (add-sub i 1)) (sym (add-sub j 1)))))))
    Every.∷ Every.[]
corner-meets (MkCorner i j False) =
  there (here refl)
    Every.∷ there (there (there (here
      (cong₂ (λ k l → MkCorner k l False) (sym (add-sub i 1)) (sym (add-sub j 1))))))
    Every.∷ there (there (there (there (there (here
      (cong (λ l → MkCorner i l False) (sym (add-sub j 1))))))))
    Every.∷ Every.[]

-- Round one hexagon from C major: the six triads that contain the note C.
hexagon-of-C
  : triadNotes (triadAt 60 (MkCorner 0 0 True)) ≡ 60 ∷ 64 ∷ 67 ∷ []
  × triadNotes (triadAt 60 (cross First (MkCorner 0 0 True))) ≡ 60 ∷ 63 ∷ 67 ∷ []
  × triadNotes (triadAt 60 (cross Second (cross First (MkCorner 0 0 True)))) ≡ 56 ∷ 60 ∷ 63 ∷ []
  × triadNotes (triadAt 60 (cross Third (cross Second (cross First (MkCorner 0 0 True)))))
      ≡ 53 ∷ 56 ∷ 60 ∷ []
hexagon-of-C = refl , refl , refl , refl

-- P then L is not L then P: from C major one reaches A flat major, the other
-- E major.
not-commuting
  : ¬ (leading (parallel (MkTriad 60 True)) ≡ parallel (leading (MkTriad 60 True)))
not-commuting ()

-- P, L three times over returns to the chord an octave lower.
hexatonic-octave
  : runWith transform (First ∷ Second ∷ First ∷ Second ∷ First ∷ Second ∷ []) (MkTriad 60 True)
  ≡ MkTriad 48 True
hexatonic-octave = refl
