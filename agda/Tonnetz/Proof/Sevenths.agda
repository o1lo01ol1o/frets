{-# OPTIONS --erasure #-}

-- Seventh chords under single-voice moves are a PK-net on a tiling of
-- triangles and squares.
--
--   * The tiling as kinds of corner, moves and tiles (`sevenths`): four kinds
--     of chord, nine kinds of edge gone along either way, and five tiles.
--     Going along an edge and back returns, and each tile closes.
--   * The drawn corners satisfy this (`corners`), and so do the chords as
--     four voices (`chords`), with every voice a pitch and nothing modulo 12.
--     So going round a tile brings every voice back to where it started.
--   * The chord at a corner follows the edges (`natural-along`,
--     `natural-against`), so it is a PK-net (`seventhsNet`).
--   * Every chord at a corner of a tile holds the notes the tile sounds
--     (`tile-shares`): a triad for a triangle, two notes for a square.
--   * The edges listed at each kind of chord are all of them
--     (`leaves-listed`, `reaches-listed`).
--   * From D minor seventh, four edges reach C major seventh by way of
--     G seventh (`two-five-one`).
module Tonnetz.Proof.Sevenths where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer using (addInteger-assoc)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong; cong₂)
open import Data.List.Membership.Propositional using (_∈_)
open import Data.List.Relation.Unary.Any using (here; there)
import Data.List.Relation.Unary.All as Every

open import Tonnetz.PKNet using (PKNet)
open import Tonnetz.Sorted
  using ( Route; Presentation; Realisation; asForm; asContext; asItself; labelled )
  renaming ([] to arrived; _∷_ to _▸_)
open import Tonnetz.Proof.Arith using (add-sub; sub-cancel)
open import Tonnetz.Sevenths

-- An edge gone along in the direction it is named for, or against it.
data Step : Kind → Kind → Set where
  along   : (e : Edge) → Step (edgeFrom e) (edgeTo e)
  against : (e : Edge) → Step (edgeTo e) (edgeFrom e)

data Round : Set where
  thereAndBack : Edge → Round
  backAndThere : Edge → Round
  face         : TileShape → Round

private
  roundKind : Round → Kind
  roundKind (thereAndBack e) = edgeFrom e
  roundKind (backAndThere e) = edgeTo e
  roundKind (face q)         = tileKind q

  roundRoute : (t : Round) → Route Step (roundKind t) (roundKind t)
  roundRoute (thereAndBack e) = along e ▸ against e ▸ arrived
  roundRoute (backAndThere e) = against e ▸ along e ▸ arrived
  roundRoute (face TriangleBelow) =
    along SeventhFalls ▸ against MinorToDominant ▸ along MinorToMajor ▸ arrived
  roundRoute (face TriangleAbove) =
    along HalfToMinor ▸ against MajorToMinor ▸ along RootRises ▸ arrived
  roundRoute (face SquareOfFifth) =
    against ThirdFalls ▸ along DominantToHalf ▸ against RootRises ▸ against MinorToMajor
      ▸ arrived
  roundRoute (face SquareOfThird) =
    against SeventhFalls ▸ along MajorToMinor ▸ along FifthFalls ▸ against DominantToHalf
      ▸ arrived
  roundRoute (face SquareOfRoots) =
    along MinorToDominant ▸ along ThirdFalls ▸ against HalfToMinor ▸ against FifthFalls
      ▸ arrived

-- The tiling: every route round a tile is the same as staying.
sevenths : Presentation
sevenths = record
  { Kind     = Kind
  ; Move     = Step
  ; Tile     = Round
  ; tileFrom = roundKind
  ; tileTo   = roundKind
  ; oneWay   = roundRoute
  ; otherWay = λ _ → arrived
  }

stepCell : ∀ {k l} → Step k l → Cell → Cell
stepCell (along e)   = forward e
stepCell (against e) = backward e

stepVoicing : ∀ {k l} → Step k l → Voicing → Voicing
stepVoicing (along e)   = lead e
stepVoicing (against e) = leadBack e

private
  before-after : (v : Lowest) → lowestBefore (lowestAfter v) ≡ v
  before-after RootLowest    = refl
  before-after SeventhLowest = refl
  before-after FifthLowest   = refl
  before-after ThirdLowest   = refl

  after-before : (v : Lowest) → lowestAfter (lowestBefore v) ≡ v
  after-before RootLowest    = refl
  after-before SeventhLowest = refl
  after-before FifthLowest   = refl
  after-before ThirdLowest   = refl

-- Along an edge and back again is where one started, for corners.
backward-forward : (e : Edge) (c : Cell) → backward e (forward e c) ≡ c
backward-forward SeventhFalls    (MkCell x v) = refl
backward-forward ThirdFalls      (MkCell x v) = refl
backward-forward FifthFalls      (MkCell x v) = refl
backward-forward RootRises       (MkCell x v) = cong (λ k → MkCell k v) (add-sub x 1)
backward-forward MinorToDominant (MkCell x v) = cong (MkCell x) (before-after v)
backward-forward MinorToMajor    (MkCell x v) = cong (MkCell x) (before-after v)
backward-forward HalfToMinor     (MkCell x v) = cong (MkCell x) (before-after v)
backward-forward DominantToHalf  (MkCell x v) = cong₂ MkCell (add-sub x 1) (before-after v)
backward-forward MajorToMinor    (MkCell x v) = cong₂ MkCell (add-sub x 1) (before-after v)

forward-backward : (e : Edge) (c : Cell) → forward e (backward e c) ≡ c
forward-backward SeventhFalls    (MkCell x v) = refl
forward-backward ThirdFalls      (MkCell x v) = refl
forward-backward FifthFalls      (MkCell x v) = refl
forward-backward RootRises       (MkCell x v) = cong (λ k → MkCell k v) (sub-cancel x 1)
forward-backward MinorToDominant (MkCell x v) = cong (MkCell x) (after-before v)
forward-backward MinorToMajor    (MkCell x v) = cong (MkCell x) (after-before v)
forward-backward HalfToMinor     (MkCell x v) = cong (MkCell x) (after-before v)
forward-backward DominantToHalf  (MkCell x v) = cong₂ MkCell (sub-cancel x 1) (after-before v)
forward-backward MajorToMinor    (MkCell x v) = cong₂ MkCell (sub-cancel x 1) (after-before v)

-- The drawn tiling: every edge leads back, and every triangle and square
-- closes.
corners : Realisation sevenths
corners = record { Place = λ _ → Cell ; step = stepCell ; closes = closes }
  where
    closes : ∀ t x → Tonnetz.Sorted.runWith {Place = λ _ → Cell} stepCell (roundRoute t) x ≡ x
    closes (thereAndBack e) c = backward-forward e c
    closes (backAndThere e) c = forward-backward e c
    closes (face TriangleBelow) (MkCell x v) = cong (MkCell x) (after-before v)
    closes (face TriangleAbove) (MkCell x v) = cong₂ MkCell (sub-cancel x 1) (before-after v)
    closes (face SquareOfFifth) (MkCell x v) = cong₂ MkCell (add-sub x 1) (before-after v)
    closes (face SquareOfThird) (MkCell x v) = cong₂ MkCell (add-sub x 1) (before-after v)
    closes (face SquareOfRoots) (MkCell x v) = cong (MkCell x) (before-after v)

-- Along an edge and back again is the chord one started on, voice for voice.
leadBack-lead : (e : Edge) (w : Voicing) → leadBack e (lead e w) ≡ w
leadBack-lead SeventhFalls (MkVoicing r t f s) = cong (MkVoicing r t f) (sub-cancel s 1)
leadBack-lead ThirdFalls (MkVoicing r t f s) = cong (λ k → MkVoicing r k f s) (sub-cancel t 1)
leadBack-lead FifthFalls (MkVoicing r t f s) = cong (λ k → MkVoicing r t k s) (sub-cancel f 1)
leadBack-lead RootRises (MkVoicing r t f s) = cong (λ k → MkVoicing k t f s) (add-sub r 1)
leadBack-lead MinorToDominant (MkVoicing r t f s) = cong (λ k → MkVoicing k t f s) (add-sub r 1)
leadBack-lead MinorToMajor (MkVoicing r t f s) = cong (λ k → MkVoicing k t f s) (add-sub r 2)
leadBack-lead HalfToMinor (MkVoicing r t f s) = cong (λ k → MkVoicing k t f s) (add-sub r 1)
leadBack-lead DominantToHalf (MkVoicing r t f s) = cong (λ k → MkVoicing k t f s) (add-sub r 2)
leadBack-lead MajorToMinor (MkVoicing r t f s) = cong (λ k → MkVoicing k t f s) (add-sub r 2)

lead-leadBack : (e : Edge) (w : Voicing) → lead e (leadBack e w) ≡ w
lead-leadBack SeventhFalls (MkVoicing r t f s) = cong (MkVoicing r t f) (add-sub s 1)
lead-leadBack ThirdFalls (MkVoicing r t f s) = cong (λ k → MkVoicing r k f s) (add-sub t 1)
lead-leadBack FifthFalls (MkVoicing r t f s) = cong (λ k → MkVoicing r t k s) (add-sub f 1)
lead-leadBack RootRises (MkVoicing r t f s) = cong (λ k → MkVoicing k t f s) (sub-cancel r 1)
lead-leadBack MinorToDominant (MkVoicing r t f s) = cong (MkVoicing r t f) (sub-cancel s 1)
lead-leadBack MinorToMajor (MkVoicing r t f s) = cong (MkVoicing r t f) (sub-cancel s 2)
lead-leadBack HalfToMinor (MkVoicing r t f s) = cong (MkVoicing r t f) (sub-cancel s 1)
lead-leadBack DominantToHalf (MkVoicing r t f s) = cong (MkVoicing r t f) (sub-cancel s 2)
lead-leadBack MajorToMinor (MkVoicing r t f s) = cong (MkVoicing r t f) (sub-cancel s 2)

-- Seventh chords as four voices satisfy the same equations: round a tile,
-- every voice is back on the pitch it started on.
chords : Realisation sevenths
chords = record { Place = λ _ → Voicing ; step = stepVoicing ; closes = closes }
  where
    closes
      : ∀ t w → Tonnetz.Sorted.runWith {Place = λ _ → Voicing} stepVoicing (roundRoute t) w ≡ w
    closes (thereAndBack e) w = leadBack-lead e w
    closes (backAndThere e) w = lead-leadBack e w
    closes (face TriangleBelow) (MkVoicing r t f s) =
      cong (MkVoicing r t f)
        (trans (addInteger-assoc (s - 1) (negate 1) 2) (sub-cancel s 1))
    closes (face TriangleAbove) (MkVoicing r t f s) =
      cong (λ k → MkVoicing k t f s)
        (trans (addInteger-assoc (r + 1) (negate 2) 1) (add-sub r 1))
    closes (face SquareOfFifth) (MkVoicing r t f s) =
      cong₂ (λ k l → MkVoicing k l f s) (add-sub r 2) (add-sub t 1)
    closes (face SquareOfThird) (MkVoicing r t f s) =
      cong₂ (λ k l → MkVoicing k t f l) (add-sub r 2) (add-sub s 1)
    closes (face SquareOfRoots) (MkVoicing r t f s) =
      cong₂ (λ k l → MkVoicing k t l s) (add-sub r 1) (sub-cancel f 1)

private
  same-voicing
    : {r r′ t t′ f f′ s s′ : Integer}
    → r ≡ r′ → t ≡ t′ → f ≡ f′ → s ≡ s′ → MkVoicing r t f s ≡ MkVoicing r′ t′ f′ s′
  same-voicing refl refl refl refl = refl

  shift-one : (base x d n : Integer) → (base + (x + d)) + n ≡ (base + x) + (d + n)
  shift-one base x d n =
    trans (cong (_+ n) (sym (addInteger-assoc base x d))) (addInteger-assoc (base + x) d n)

-- Moving one voice of a chord set higher is setting higher the chord with
-- that voice moved.
lead-raise : (e : Edge) (low : Integer) (w : Voicing) → lead e (raise low w) ≡ raise low (lead e w)
lead-raise SeventhFalls low (MkVoicing r t f s) =
  cong (MkVoicing (low + r) (low + t) (low + f)) (addInteger-assoc low s (negate 1))
lead-raise ThirdFalls low (MkVoicing r t f s) =
  cong (λ k → MkVoicing (low + r) k (low + f) (low + s)) (addInteger-assoc low t (negate 1))
lead-raise FifthFalls low (MkVoicing r t f s) =
  cong (λ k → MkVoicing (low + r) (low + t) k (low + s)) (addInteger-assoc low f (negate 1))
lead-raise RootRises low (MkVoicing r t f s) =
  cong (λ k → MkVoicing k (low + t) (low + f) (low + s)) (addInteger-assoc low r 1)
lead-raise MinorToDominant low (MkVoicing r t f s) =
  cong (MkVoicing (low + t) (low + f) (low + s)) (addInteger-assoc low r 1)
lead-raise MinorToMajor low (MkVoicing r t f s) =
  cong (MkVoicing (low + t) (low + f) (low + s)) (addInteger-assoc low r 2)
lead-raise HalfToMinor low (MkVoicing r t f s) =
  cong (MkVoicing (low + t) (low + f) (low + s)) (addInteger-assoc low r 1)
lead-raise DominantToHalf low (MkVoicing r t f s) =
  cong (MkVoicing (low + t) (low + f) (low + s)) (addInteger-assoc low r 2)
lead-raise MajorToMinor low (MkVoicing r t f s) =
  cong (MkVoicing (low + t) (low + f) (low + s)) (addInteger-assoc low r 2)

leadBack-raise
  : (e : Edge) (low : Integer) (w : Voicing) → leadBack e (raise low w) ≡ raise low (leadBack e w)
leadBack-raise SeventhFalls low (MkVoicing r t f s) =
  cong (MkVoicing (low + r) (low + t) (low + f)) (addInteger-assoc low s 1)
leadBack-raise ThirdFalls low (MkVoicing r t f s) =
  cong (λ k → MkVoicing (low + r) k (low + f) (low + s)) (addInteger-assoc low t 1)
leadBack-raise FifthFalls low (MkVoicing r t f s) =
  cong (λ k → MkVoicing (low + r) (low + t) k (low + s)) (addInteger-assoc low f 1)
leadBack-raise RootRises low (MkVoicing r t f s) =
  cong (λ k → MkVoicing k (low + t) (low + f) (low + s)) (addInteger-assoc low r (negate 1))
leadBack-raise MinorToDominant low (MkVoicing r t f s) =
  cong (λ k → MkVoicing k (low + r) (low + t) (low + f)) (addInteger-assoc low s (negate 1))
leadBack-raise MinorToMajor low (MkVoicing r t f s) =
  cong (λ k → MkVoicing k (low + r) (low + t) (low + f)) (addInteger-assoc low s (negate 2))
leadBack-raise HalfToMinor low (MkVoicing r t f s) =
  cong (λ k → MkVoicing k (low + r) (low + t) (low + f)) (addInteger-assoc low s (negate 1))
leadBack-raise DominantToHalf low (MkVoicing r t f s) =
  cong (λ k → MkVoicing k (low + r) (low + t) (low + f)) (addInteger-assoc low s (negate 2))
leadBack-raise MajorToMinor low (MkVoicing r t f s) =
  cong (λ k → MkVoicing k (low + r) (low + t) (low + f)) (addInteger-assoc low s (negate 2))

-- A chord set above a note some columns further on is the chord moved by
-- that much, set above the nearer note.
raise-shift
  : (base x d : Integer) (w : Voicing) → raise (base + (x + d)) w ≡ raise (base + x) (raise d w)
raise-shift base x d (MkVoicing r t f s) =
  same-voicing (shift-one base x d r) (shift-one base x d t) (shift-one base x d f)
    (shift-one base x d s)

-- Going along an edge and reading the chord is reading it and moving the
-- voice.  Each line below is one edge with one voice lowest; the shapes on
-- the two sides are equal by computing them.
natural-along
  : (base : Integer) (e : Edge) (c : Cell)
  → voicingAt base (edgeTo e) (forward e c) ≡ lead e (voicingAt base (edgeFrom e) c)
natural-along base SeventhFalls (MkCell x RootLowest) =
  sym (lead-raise SeventhFalls (base + x) (shape RootLowest MajorSeventh))
natural-along base SeventhFalls (MkCell x SeventhLowest) =
  sym (lead-raise SeventhFalls (base + x) (shape SeventhLowest MajorSeventh))
natural-along base SeventhFalls (MkCell x FifthLowest) =
  sym (lead-raise SeventhFalls (base + x) (shape FifthLowest MajorSeventh))
natural-along base SeventhFalls (MkCell x ThirdLowest) =
  sym (lead-raise SeventhFalls (base + x) (shape ThirdLowest MajorSeventh))
natural-along base ThirdFalls (MkCell x RootLowest) =
  sym (lead-raise ThirdFalls (base + x) (shape RootLowest DominantSeventh))
natural-along base ThirdFalls (MkCell x SeventhLowest) =
  sym (lead-raise ThirdFalls (base + x) (shape SeventhLowest DominantSeventh))
natural-along base ThirdFalls (MkCell x FifthLowest) =
  sym (lead-raise ThirdFalls (base + x) (shape FifthLowest DominantSeventh))
natural-along base ThirdFalls (MkCell x ThirdLowest) =
  sym (lead-raise ThirdFalls (base + x) (shape ThirdLowest DominantSeventh))
natural-along base FifthFalls (MkCell x RootLowest) =
  sym (lead-raise FifthFalls (base + x) (shape RootLowest MinorSeventh))
natural-along base FifthFalls (MkCell x SeventhLowest) =
  sym (lead-raise FifthFalls (base + x) (shape SeventhLowest MinorSeventh))
natural-along base FifthFalls (MkCell x FifthLowest) =
  sym (lead-raise FifthFalls (base + x) (shape FifthLowest MinorSeventh))
natural-along base FifthFalls (MkCell x ThirdLowest) =
  sym (lead-raise FifthFalls (base + x) (shape ThirdLowest MinorSeventh))
natural-along base RootRises (MkCell x RootLowest) =
  trans (raise-shift base x 1 (shape RootLowest HalfDiminished))
    (sym (lead-raise RootRises (base + x) (shape RootLowest MajorSeventh)))
natural-along base RootRises (MkCell x SeventhLowest) =
  trans (raise-shift base x 1 (shape SeventhLowest HalfDiminished))
    (sym (lead-raise RootRises (base + x) (shape SeventhLowest MajorSeventh)))
natural-along base RootRises (MkCell x FifthLowest) =
  trans (raise-shift base x 1 (shape FifthLowest HalfDiminished))
    (sym (lead-raise RootRises (base + x) (shape FifthLowest MajorSeventh)))
natural-along base RootRises (MkCell x ThirdLowest) =
  trans (raise-shift base x 1 (shape ThirdLowest HalfDiminished))
    (sym (lead-raise RootRises (base + x) (shape ThirdLowest MajorSeventh)))
natural-along base MinorToDominant (MkCell x RootLowest) =
  sym (lead-raise MinorToDominant (base + x) (shape RootLowest MinorSeventh))
natural-along base MinorToDominant (MkCell x SeventhLowest) =
  sym (lead-raise MinorToDominant (base + x) (shape SeventhLowest MinorSeventh))
natural-along base MinorToDominant (MkCell x FifthLowest) =
  sym (lead-raise MinorToDominant (base + x) (shape FifthLowest MinorSeventh))
natural-along base MinorToDominant (MkCell x ThirdLowest) =
  sym (lead-raise MinorToDominant (base + x) (shape ThirdLowest MinorSeventh))
natural-along base MinorToMajor (MkCell x RootLowest) =
  sym (lead-raise MinorToMajor (base + x) (shape RootLowest MinorSeventh))
natural-along base MinorToMajor (MkCell x SeventhLowest) =
  sym (lead-raise MinorToMajor (base + x) (shape SeventhLowest MinorSeventh))
natural-along base MinorToMajor (MkCell x FifthLowest) =
  sym (lead-raise MinorToMajor (base + x) (shape FifthLowest MinorSeventh))
natural-along base MinorToMajor (MkCell x ThirdLowest) =
  sym (lead-raise MinorToMajor (base + x) (shape ThirdLowest MinorSeventh))
natural-along base HalfToMinor (MkCell x RootLowest) =
  sym (lead-raise HalfToMinor (base + x) (shape RootLowest HalfDiminished))
natural-along base HalfToMinor (MkCell x SeventhLowest) =
  sym (lead-raise HalfToMinor (base + x) (shape SeventhLowest HalfDiminished))
natural-along base HalfToMinor (MkCell x FifthLowest) =
  sym (lead-raise HalfToMinor (base + x) (shape FifthLowest HalfDiminished))
natural-along base HalfToMinor (MkCell x ThirdLowest) =
  sym (lead-raise HalfToMinor (base + x) (shape ThirdLowest HalfDiminished))
natural-along base DominantToHalf (MkCell x RootLowest) =
  trans (raise-shift base x 1 (shape SeventhLowest HalfDiminished))
    (sym (lead-raise DominantToHalf (base + x) (shape RootLowest DominantSeventh)))
natural-along base DominantToHalf (MkCell x SeventhLowest) =
  trans (raise-shift base x 1 (shape FifthLowest HalfDiminished))
    (sym (lead-raise DominantToHalf (base + x) (shape SeventhLowest DominantSeventh)))
natural-along base DominantToHalf (MkCell x FifthLowest) =
  trans (raise-shift base x 1 (shape ThirdLowest HalfDiminished))
    (sym (lead-raise DominantToHalf (base + x) (shape FifthLowest DominantSeventh)))
natural-along base DominantToHalf (MkCell x ThirdLowest) =
  trans (raise-shift base x 1 (shape RootLowest HalfDiminished))
    (sym (lead-raise DominantToHalf (base + x) (shape ThirdLowest DominantSeventh)))
natural-along base MajorToMinor (MkCell x RootLowest) =
  trans (raise-shift base x 1 (shape SeventhLowest MinorSeventh))
    (sym (lead-raise MajorToMinor (base + x) (shape RootLowest MajorSeventh)))
natural-along base MajorToMinor (MkCell x SeventhLowest) =
  trans (raise-shift base x 1 (shape FifthLowest MinorSeventh))
    (sym (lead-raise MajorToMinor (base + x) (shape SeventhLowest MajorSeventh)))
natural-along base MajorToMinor (MkCell x FifthLowest) =
  trans (raise-shift base x 1 (shape ThirdLowest MinorSeventh))
    (sym (lead-raise MajorToMinor (base + x) (shape FifthLowest MajorSeventh)))
natural-along base MajorToMinor (MkCell x ThirdLowest) =
  trans (raise-shift base x 1 (shape RootLowest MinorSeventh))
    (sym (lead-raise MajorToMinor (base + x) (shape ThirdLowest MajorSeventh)))

natural-against
  : (base : Integer) (e : Edge) (c : Cell)
  → voicingAt base (edgeFrom e) (backward e c) ≡ leadBack e (voicingAt base (edgeTo e) c)
natural-against base SeventhFalls (MkCell x RootLowest) =
  sym (leadBack-raise SeventhFalls (base + x) (shape RootLowest DominantSeventh))
natural-against base SeventhFalls (MkCell x SeventhLowest) =
  sym (leadBack-raise SeventhFalls (base + x) (shape SeventhLowest DominantSeventh))
natural-against base SeventhFalls (MkCell x FifthLowest) =
  sym (leadBack-raise SeventhFalls (base + x) (shape FifthLowest DominantSeventh))
natural-against base SeventhFalls (MkCell x ThirdLowest) =
  sym (leadBack-raise SeventhFalls (base + x) (shape ThirdLowest DominantSeventh))
natural-against base ThirdFalls (MkCell x RootLowest) =
  sym (leadBack-raise ThirdFalls (base + x) (shape RootLowest MinorSeventh))
natural-against base ThirdFalls (MkCell x SeventhLowest) =
  sym (leadBack-raise ThirdFalls (base + x) (shape SeventhLowest MinorSeventh))
natural-against base ThirdFalls (MkCell x FifthLowest) =
  sym (leadBack-raise ThirdFalls (base + x) (shape FifthLowest MinorSeventh))
natural-against base ThirdFalls (MkCell x ThirdLowest) =
  sym (leadBack-raise ThirdFalls (base + x) (shape ThirdLowest MinorSeventh))
natural-against base FifthFalls (MkCell x RootLowest) =
  sym (leadBack-raise FifthFalls (base + x) (shape RootLowest HalfDiminished))
natural-against base FifthFalls (MkCell x SeventhLowest) =
  sym (leadBack-raise FifthFalls (base + x) (shape SeventhLowest HalfDiminished))
natural-against base FifthFalls (MkCell x FifthLowest) =
  sym (leadBack-raise FifthFalls (base + x) (shape FifthLowest HalfDiminished))
natural-against base FifthFalls (MkCell x ThirdLowest) =
  sym (leadBack-raise FifthFalls (base + x) (shape ThirdLowest HalfDiminished))
natural-against base RootRises (MkCell x RootLowest) =
  trans (raise-shift base x (negate 1) (shape RootLowest MajorSeventh))
    (sym (leadBack-raise RootRises (base + x) (shape RootLowest HalfDiminished)))
natural-against base RootRises (MkCell x SeventhLowest) =
  trans (raise-shift base x (negate 1) (shape SeventhLowest MajorSeventh))
    (sym (leadBack-raise RootRises (base + x) (shape SeventhLowest HalfDiminished)))
natural-against base RootRises (MkCell x FifthLowest) =
  trans (raise-shift base x (negate 1) (shape FifthLowest MajorSeventh))
    (sym (leadBack-raise RootRises (base + x) (shape FifthLowest HalfDiminished)))
natural-against base RootRises (MkCell x ThirdLowest) =
  trans (raise-shift base x (negate 1) (shape ThirdLowest MajorSeventh))
    (sym (leadBack-raise RootRises (base + x) (shape ThirdLowest HalfDiminished)))
natural-against base MinorToDominant (MkCell x RootLowest) =
  sym (leadBack-raise MinorToDominant (base + x) (shape RootLowest DominantSeventh))
natural-against base MinorToDominant (MkCell x SeventhLowest) =
  sym (leadBack-raise MinorToDominant (base + x) (shape SeventhLowest DominantSeventh))
natural-against base MinorToDominant (MkCell x FifthLowest) =
  sym (leadBack-raise MinorToDominant (base + x) (shape FifthLowest DominantSeventh))
natural-against base MinorToDominant (MkCell x ThirdLowest) =
  sym (leadBack-raise MinorToDominant (base + x) (shape ThirdLowest DominantSeventh))
natural-against base MinorToMajor (MkCell x RootLowest) =
  sym (leadBack-raise MinorToMajor (base + x) (shape RootLowest MajorSeventh))
natural-against base MinorToMajor (MkCell x SeventhLowest) =
  sym (leadBack-raise MinorToMajor (base + x) (shape SeventhLowest MajorSeventh))
natural-against base MinorToMajor (MkCell x FifthLowest) =
  sym (leadBack-raise MinorToMajor (base + x) (shape FifthLowest MajorSeventh))
natural-against base MinorToMajor (MkCell x ThirdLowest) =
  sym (leadBack-raise MinorToMajor (base + x) (shape ThirdLowest MajorSeventh))
natural-against base HalfToMinor (MkCell x RootLowest) =
  sym (leadBack-raise HalfToMinor (base + x) (shape RootLowest MinorSeventh))
natural-against base HalfToMinor (MkCell x SeventhLowest) =
  sym (leadBack-raise HalfToMinor (base + x) (shape SeventhLowest MinorSeventh))
natural-against base HalfToMinor (MkCell x FifthLowest) =
  sym (leadBack-raise HalfToMinor (base + x) (shape FifthLowest MinorSeventh))
natural-against base HalfToMinor (MkCell x ThirdLowest) =
  sym (leadBack-raise HalfToMinor (base + x) (shape ThirdLowest MinorSeventh))
natural-against base DominantToHalf (MkCell x RootLowest) =
  trans (raise-shift base x (negate 1) (shape ThirdLowest DominantSeventh))
    (sym (leadBack-raise DominantToHalf (base + x) (shape RootLowest HalfDiminished)))
natural-against base DominantToHalf (MkCell x SeventhLowest) =
  trans (raise-shift base x (negate 1) (shape RootLowest DominantSeventh))
    (sym (leadBack-raise DominantToHalf (base + x) (shape SeventhLowest HalfDiminished)))
natural-against base DominantToHalf (MkCell x FifthLowest) =
  trans (raise-shift base x (negate 1) (shape SeventhLowest DominantSeventh))
    (sym (leadBack-raise DominantToHalf (base + x) (shape FifthLowest HalfDiminished)))
natural-against base DominantToHalf (MkCell x ThirdLowest) =
  trans (raise-shift base x (negate 1) (shape FifthLowest DominantSeventh))
    (sym (leadBack-raise DominantToHalf (base + x) (shape ThirdLowest HalfDiminished)))
natural-against base MajorToMinor (MkCell x RootLowest) =
  trans (raise-shift base x (negate 1) (shape ThirdLowest MajorSeventh))
    (sym (leadBack-raise MajorToMinor (base + x) (shape RootLowest MinorSeventh)))
natural-against base MajorToMinor (MkCell x SeventhLowest) =
  trans (raise-shift base x (negate 1) (shape RootLowest MajorSeventh))
    (sym (leadBack-raise MajorToMinor (base + x) (shape SeventhLowest MinorSeventh)))
natural-against base MajorToMinor (MkCell x FifthLowest) =
  trans (raise-shift base x (negate 1) (shape SeventhLowest MajorSeventh))
    (sym (leadBack-raise MajorToMinor (base + x) (shape FifthLowest MinorSeventh)))
natural-against base MajorToMinor (MkCell x ThirdLowest) =
  trans (raise-shift base x (negate 1) (shape FifthLowest MajorSeventh))
    (sym (leadBack-raise MajorToMinor (base + x) (shape ThirdLowest MinorSeventh)))

-- The seventh chords of a major scale on their tiling.
seventhsNet : Integer → PKNet (asForm sevenths corners) (asContext sevenths chords)
seventhsNet base =
  labelled (asItself sevenths) corners chords (voicingAt base) natural
  where
    natural
      : ∀ {k l} (m : Step k l) (c : Cell)
      → voicingAt base l (stepCell m c) ≡ stepVoicing m (voicingAt base k c)
    natural (along e)   c = natural-along base e c
    natural (against e) c = natural-against base e c

-- A chord has all of some notes among its four.
Holds : Voicing → List Integer → Set
Holds w notes = Every.All (λ n → n ∈ voicingNotes w) notes

private
  carry : {w w′ : Voicing} {notes : List Integer} → w′ ≡ w → Holds w notes → Holds w′ notes
  carry refl held = held

  pattern first  = here refl
  pattern second = there (here refl)
  pattern third  = there (there (here refl))
  pattern fourth = there (there (there (here refl)))

  -- The notes of each tile in the chord at each of its corners, for any chord
  -- at the first corner.
  below₀ : ∀ w → Holds w (heldNotes TriangleBelow w)
  below₀ (MkVoicing r t f s) = first Every.∷ second Every.∷ third Every.∷ Every.[]

  below₁ : ∀ w → Holds (lead SeventhFalls w) (heldNotes TriangleBelow w)
  below₁ (MkVoicing r t f s) = first Every.∷ second Every.∷ third Every.∷ Every.[]

  below₂
    : ∀ w → Holds (leadBack MinorToDominant (lead SeventhFalls w)) (heldNotes TriangleBelow w)
  below₂ (MkVoicing r t f s) = second Every.∷ third Every.∷ fourth Every.∷ Every.[]

  above₀ : ∀ w → Holds w (heldNotes TriangleAbove w)
  above₀ (MkVoicing r t f s) = second Every.∷ third Every.∷ fourth Every.∷ Every.[]

  above₁ : ∀ w → Holds (lead HalfToMinor w) (heldNotes TriangleAbove w)
  above₁ (MkVoicing r t f s) = first Every.∷ second Every.∷ third Every.∷ Every.[]

  above₂ : ∀ w → Holds (leadBack MajorToMinor (lead HalfToMinor w)) (heldNotes TriangleAbove w)
  above₂ (MkVoicing r t f s) = second Every.∷ third Every.∷ fourth Every.∷ Every.[]

  fifth₀ : ∀ w → Holds w (heldNotes SquareOfFifth w)
  fifth₀ (MkVoicing r t f s) = third Every.∷ fourth Every.∷ Every.[]

  fifth₁ : ∀ w → Holds (leadBack ThirdFalls w) (heldNotes SquareOfFifth w)
  fifth₁ (MkVoicing r t f s) = third Every.∷ fourth Every.∷ Every.[]

  fifth₂ : ∀ w → Holds (lead DominantToHalf (leadBack ThirdFalls w)) (heldNotes SquareOfFifth w)
  fifth₂ (MkVoicing r t f s) = second Every.∷ third Every.∷ Every.[]

  fifth₃
    : ∀ w
    → Holds (leadBack RootRises (lead DominantToHalf (leadBack ThirdFalls w)))
        (heldNotes SquareOfFifth w)
  fifth₃ (MkVoicing r t f s) = second Every.∷ third Every.∷ Every.[]

  third₀ : ∀ w → Holds w (heldNotes SquareOfThird w)
  third₀ (MkVoicing r t f s) = second Every.∷ third Every.∷ Every.[]

  third₁ : ∀ w → Holds (leadBack SeventhFalls w) (heldNotes SquareOfThird w)
  third₁ (MkVoicing r t f s) = second Every.∷ third Every.∷ Every.[]

  third₂ : ∀ w → Holds (lead MajorToMinor (leadBack SeventhFalls w)) (heldNotes SquareOfThird w)
  third₂ (MkVoicing r t f s) = first Every.∷ second Every.∷ Every.[]

  third₃
    : ∀ w
    → Holds (lead FifthFalls (lead MajorToMinor (leadBack SeventhFalls w)))
        (heldNotes SquareOfThird w)
  third₃ (MkVoicing r t f s) = first Every.∷ second Every.∷ Every.[]

  roots₀ : ∀ w → Holds w (heldNotes SquareOfRoots w)
  roots₀ (MkVoicing r t f s) = second Every.∷ fourth Every.∷ Every.[]

  roots₁ : ∀ w → Holds (lead MinorToDominant w) (heldNotes SquareOfRoots w)
  roots₁ (MkVoicing r t f s) = first Every.∷ third Every.∷ Every.[]

  roots₂ : ∀ w → Holds (lead ThirdFalls (lead MinorToDominant w)) (heldNotes SquareOfRoots w)
  roots₂ (MkVoicing r t f s) = first Every.∷ third Every.∷ Every.[]

  roots₃
    : ∀ w
    → Holds (leadBack HalfToMinor (lead ThirdFalls (lead MinorToDominant w)))
        (heldNotes SquareOfRoots w)
  roots₃ (MkVoicing r t f s) = second Every.∷ fourth Every.∷ Every.[]

-- Every chord at a corner of a tile holds the notes the tile sounds, at the
-- same pitches: the three notes of a triad round a triangle and two notes
-- round a square.  So pressing a tile can sound them.
tile-shares
  : (base : Integer) (t : Tile)
  → Every.All (λ corner → Holds (cornerVoicing base corner) (tileNotes base t)) (tileCorners t)
tile-shares base (MkTile TriangleBelow (MkCell x v)) =
  below₀ chord
    Every.∷ carry one (below₁ chord)
    Every.∷ carry two (below₂ chord)
    Every.∷ Every.[]
  where
    place = MkCell x v
    chord = voicingAt base MajorSeventh place
    one = natural-along base SeventhFalls place
    two =
      trans (natural-against base MinorToDominant (forward SeventhFalls place))
        (cong (leadBack MinorToDominant) one)
tile-shares base (MkTile TriangleAbove (MkCell x v)) =
  above₀ chord
    Every.∷ carry one (above₁ chord)
    Every.∷ carry two (above₂ chord)
    Every.∷ Every.[]
  where
    place = MkCell x v
    chord = voicingAt base HalfDiminished place
    one = natural-along base HalfToMinor place
    two =
      trans (natural-against base MajorToMinor (forward HalfToMinor place))
        (cong (leadBack MajorToMinor) one)
tile-shares base (MkTile SquareOfFifth (MkCell x v)) =
  fifth₀ chord
    Every.∷ carry one (fifth₁ chord)
    Every.∷ carry two (fifth₂ chord)
    Every.∷ carry three (fifth₃ chord)
    Every.∷ Every.[]
  where
    place = MkCell x v
    chord = voicingAt base MinorSeventh place
    one = natural-against base ThirdFalls place
    two =
      trans (natural-along base DominantToHalf (backward ThirdFalls place))
        (cong (lead DominantToHalf) one)
    three =
      trans (natural-against base RootRises (forward DominantToHalf (backward ThirdFalls place)))
        (cong (leadBack RootRises) two)
tile-shares base (MkTile SquareOfThird (MkCell x v)) =
  third₀ chord
    Every.∷ carry one (third₁ chord)
    Every.∷ carry two (third₂ chord)
    Every.∷ carry three (third₃ chord)
    Every.∷ Every.[]
  where
    place = MkCell x v
    chord = voicingAt base DominantSeventh place
    one = natural-against base SeventhFalls place
    two =
      trans (natural-along base MajorToMinor (backward SeventhFalls place))
        (cong (lead MajorToMinor) one)
    three =
      trans (natural-along base FifthFalls (forward MajorToMinor (backward SeventhFalls place)))
        (cong (lead FifthFalls) two)
tile-shares base (MkTile SquareOfRoots (MkCell x v)) =
  roots₀ chord
    Every.∷ carry one (roots₁ chord)
    Every.∷ carry two (roots₂ chord)
    Every.∷ carry three (roots₃ chord)
    Every.∷ Every.[]
  where
    place = MkCell x v
    chord = voicingAt base MinorSeventh place
    one = natural-along base MinorToDominant place
    two =
      trans (natural-along base ThirdFalls (forward MinorToDominant place))
        (cong (lead ThirdFalls) one)
    three =
      trans (natural-against base HalfToMinor (forward ThirdFalls (forward MinorToDominant place)))
        (cong (leadBack HalfToMinor) two)

-- Every edge is listed at the kind of chord it leaves and at the kind it
-- reaches, so `neighbours` misses none.
leaves-listed : (e : Edge) → e ∈ edgesFrom (edgeFrom e)
leaves-listed SeventhFalls    = first
leaves-listed ThirdFalls      = first
leaves-listed FifthFalls      = first
leaves-listed RootRises       = second
leaves-listed MinorToDominant = second
leaves-listed MinorToMajor    = third
leaves-listed HalfToMinor     = first
leaves-listed DominantToHalf  = second
leaves-listed MajorToMinor    = third

reaches-listed : (e : Edge) → e ∈ edgesTo (edgeTo e)
reaches-listed SeventhFalls    = first
reaches-listed ThirdFalls      = first
reaches-listed FifthFalls      = first
reaches-listed RootRises       = second
reaches-listed MinorToDominant = second
reaches-listed MinorToMajor    = first
reaches-listed HalfToMinor     = second
reaches-listed DominantToHalf  = third
reaches-listed MajorToMinor    = third

-- D minor seventh in root position above middle C, and four edges on: B
-- half-diminished, G seventh, E minor seventh, C major seventh.  One voice
-- moves each time, and the last chord is in root position on middle C.
two-five-one
  : voicingNotes (voicingAt 60 MinorSeventh (MkCell 2 RootLowest)) ≡ 62 ∷ 65 ∷ 69 ∷ 72 ∷ []
  × voicingNotes (voicingAt 60 HalfDiminished (backward HalfToMinor (MkCell 2 RootLowest)))
      ≡ 71 ∷ 62 ∷ 65 ∷ 69 ∷ []
  × voicingNotes
      (voicingAt 60 DominantSeventh
        (backward DominantToHalf (backward HalfToMinor (MkCell 2 RootLowest))))
      ≡ 67 ∷ 71 ∷ 62 ∷ 65 ∷ []
  × voicingNotes
      (voicingAt 60 MinorSeventh
        (backward MinorToDominant
          (backward DominantToHalf (backward HalfToMinor (MkCell 2 RootLowest)))))
      ≡ 64 ∷ 67 ∷ 71 ∷ 62 ∷ []
  × voicingNotes
      (voicingAt 60 MajorSeventh
        (backward MajorToMinor
          (backward MinorToDominant
            (backward DominantToHalf (backward HalfToMinor (MkCell 2 RootLowest))))))
      ≡ 60 ∷ 64 ∷ 67 ∷ 71 ∷ []
two-five-one = refl , refl , refl , refl , refl
