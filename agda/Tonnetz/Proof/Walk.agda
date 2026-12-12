{-# OPTIONS --erasure #-}
-- Tiles of any shape, and maps of lattices.
--
--   * The chord on a tile is its first note walked along the labelled edges
--     (`walkChord-walks`); in sharps, the positions are walked and then
--     sounded (`walkChordInSharps-walks`).  This is the rhombus theorem of
--     Tonnetz.Proof.Tiling for every shape.
--   * Round any tile the intervals add up to nothing, whatever the choice
--     (`closed-total`).
--   * A map of lattices acts on choices backwards: reading a mapped point
--     with a choice is reading the point with the pulled-back choice
--     (`pullChoice-reads`).  Maps compose, and both points and choices
--     follow the composite (`applyMap-compose`, `pullChoice-compose`); a map
--     keeps sums (`applyMap-add`).
--   * Any steps followed by the same steps back are a closed walk
--     (`zonogon-closes`): the tiles of a multigrid, with as many sides as
--     twice the number of lines that meet.
--   * With a fifth and a major third on two axes, the two triangles on them
--     are the major and the minor triad (`major-triangle`, `minor-triangle`).
module Tonnetz.Proof.Walk where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer
  using ( addInteger-assoc; addInteger-comm; addInteger-idˡ; addInteger-idʳ
        ; mulInteger-comm; mulInteger-idˡ; mulInteger-zeroˡ )
open import Agda.Builtin.Int using (negsuc)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong; cong₂)

open import Tonnetz.Lattice
open import Tonnetz.Proof.Arith using (add-sub; negate-add; negate-cancel)
open import Tonnetz.Proof.Lattice using (label-add; label-zero; addAxes-assoc; addAxes-idˡ)
open import Tonnetz.Proof.Signature using (label-scale)
open import Tonnetz.Signature using (scaleAxes; signatureAt; sound)
open import Tonnetz.Tiling using (pitchAt)
open import Tonnetz.Walk

private
  -- Any reading that is a label plus a constant walks along the edges.
  reading-walks
    : (choice : Axes4 Integer) (constant : Integer)
      (edges : List (Axes4 Integer)) (point : Axes4 Integer)
    → map (λ corner → label choice corner + constant) (corners edges point)
      ≡ walk (map (label choice) edges) (label choice point + constant)
  reading-walks choice constant []            point = refl
  reading-walks choice constant (edge ∷ rest) point =
    cong (label choice point + constant ∷_)
      (trans (reading-walks choice constant rest (addAxes edge point))
        (cong (walk (map (label choice) rest))
          (trans (cong (_+ constant) (label-add choice edge point))
            (addInteger-assoc (label choice edge) (label choice point) constant))))

  map-map
    : (f : Integer → Integer) (g : Axes4 Integer → Integer) (points : List (Axes4 Integer))
    → map (λ point → f (g point)) points ≡ map f (map g points)
  map-map f g []             = refl
  map-map f g (point ∷ rest) = cong (f (g point) ∷_) (map-map f g rest)

-- The chord on a tile is its first note walked along the labelled edges.  So
-- under the semitone labelling a tile's chord type depends on its shape only.
walkChord-walks
  : (choice : Axes4 Integer) (base : Integer)
    (edges : List (Axes4 Integer)) (point : Axes4 Integer)
  → walkChord choice base edges point
    ≡ walk (map (label choice) edges) (pitchAt choice base point)
walkChord-walks choice base = reading-walks choice base

-- In sharps the positions are walked and then sounded, so the chord type can
-- depend on where the tile is.
walkChordInSharps-walks
  : (choice : Axes4 Integer) (offset base : Integer)
    (edges : List (Axes4 Integer)) (point : Axes4 Integer)
  → walkChordInSharps choice offset base edges point
    ≡ map (λ position → sound position + base)
        (walk (map (label choice) edges) (signatureAt choice offset point))
walkChordInSharps-walks choice offset base edges point =
  trans
    (map-map (λ position → sound position + base) (signatureAt choice offset)
      (corners edges point))
    (cong (map (λ position → sound position + base))
      (reading-walks choice offset edges point))

-- The label where a walk ends is the label where it started plus its
-- intervals.
walkEnd-label
  : (choice : Axes4 Integer) (edges : List (Axes4 Integer)) (point : Axes4 Integer)
  → label choice (walkEnd edges point)
    ≡ total (map (label choice) edges) + label choice point
walkEnd-label choice []            point = sym (addInteger-idˡ (label choice point))
walkEnd-label choice (edge ∷ rest) point =
  trans (walkEnd-label choice rest (addAxes edge point))
    (trans
      (cong (total (map (label choice) rest) +_) (label-add choice edge point))
      (sym
        (addInteger-assoc (total (map (label choice) rest)) (label choice edge)
          (label choice point))))

-- Round a tile the intervals add up to nothing, whatever the choice: reading
-- a tile never depends on which way round it is walked to a corner.
closed-total
  : (choice : Axes4 Integer) (edges : List (Axes4 Integer)) (point : Axes4 Integer)
  → walkEnd edges point ≡ point
  → total (map (label choice) edges) ≡ 0
closed-total choice edges point closed =
  trans (sym (add-sub intervals here))
    (trans
      (cong (_- here) (trans (sym (walkEnd-label choice edges point)) (cong (label choice) closed)))
      (n-n≡0 here))
  where
    open import Haskell.Law.Num.Integer using () renaming (n-n≡0-Integer to n-n≡0)
    intervals = total (map (label choice) edges)
    here      = label choice point

private
  axes-≡ : {a a′ b b′ c c′ d d′ : Integer}
         → a ≡ a′ → b ≡ b′ → c ≡ c′ → d ≡ d′
         → MkAxes4 a b c d ≡ MkAxes4 a′ b′ c′ d′
  axes-≡ refl refl refl refl = refl

  -- All the steps of a walk as one displacement.
  shift : List (Axes4 Integer) → Axes4 Integer
  shift []            = zeroAxes
  shift (edge ∷ rest) = addAxes (shift rest) edge

  walkEnd-shift
    : (edges : List (Axes4 Integer)) (point : Axes4 Integer)
    → walkEnd edges point ≡ addAxes (shift edges) point
  walkEnd-shift []            point = sym (addAxes-idˡ point)
  walkEnd-shift (edge ∷ rest) point =
    trans (walkEnd-shift rest (addAxes edge point))
      (sym (addAxes-assoc (shift rest) edge point))

  walkEnd-++
    : (first second : List (Axes4 Integer)) (point : Axes4 Integer)
    → walkEnd (first ++ second) point ≡ walkEnd second (walkEnd first point)
  walkEnd-++ []            second point = refl
  walkEnd-++ (edge ∷ rest) second point = walkEnd-++ rest second (addAxes edge point)

  negateAxes-add
    : (x y : Axes4 Integer)
    → negateAxes (addAxes x y) ≡ addAxes (negateAxes y) (negateAxes x)
  negateAxes-add (MkAxes4 a b c d) (MkAxes4 w x y z) =
    axes-≡ (negate-add a w) (negate-add b x) (negate-add c y) (negate-add d z)

  negateAxes-cancel : (x : Axes4 Integer) → addAxes (negateAxes x) x ≡ zeroAxes
  negateAxes-cancel (MkAxes4 a b c d) =
    axes-≡ (negate-cancel a) (negate-cancel b) (negate-cancel c) (negate-cancel d)

  shift-back
    : (edges : List (Axes4 Integer))
    → shift (map negateAxes edges) ≡ negateAxes (shift edges)
  shift-back []            = refl
  shift-back (edge ∷ rest) =
    trans (cong (λ s → addAxes s (negateAxes edge)) (shift-back rest))
      (trans (addAxes-comm (negateAxes (shift rest)) (negateAxes edge))
        (sym (negateAxes-add (shift rest) edge)))
    where
      addAxes-comm : (x y : Axes4 Integer) → addAxes x y ≡ addAxes y x
      addAxes-comm (MkAxes4 a b c d) (MkAxes4 w x y z) =
        axes-≡ (addInteger-comm a w) (addInteger-comm b x) (addInteger-comm c y)
          (addInteger-comm d z)

-- Any steps, then the same steps back, return to the start.  So the tile a
-- multigrid has where several lines meet is a closed walk, whatever the steps
-- of those lines are and however many meet.
zonogon-closes
  : (steps : List (Axes4 Integer)) (point : Axes4 Integer)
  → walkEnd (zonogon steps) point ≡ point
zonogon-closes steps point =
  trans (walkEnd-++ steps (map negateAxes steps) point)
    (trans (walkEnd-shift (map negateAxes steps) (walkEnd steps point))
      (trans
        (cong₂ addAxes (shift-back steps) (walkEnd-shift steps point))
        (trans (sym (addAxes-assoc (negateAxes (shift steps)) (shift steps) point))
          (trans (cong (λ s → addAxes s point) (negateAxes-cancel (shift steps)))
            (addAxes-idˡ point)))))

-- Round such a tile the intervals add up to nothing, whatever the choice.
zonogon-total
  : (choice : Axes4 Integer) (steps : List (Axes4 Integer))
  → total (map (label choice) (zonogon steps)) ≡ 0
zonogon-total choice steps =
  closed-total choice (zonogon steps) zeroAxes (zonogon-closes steps zeroAxes)

-- A label is the same whichever of the two is called the choice.
label-comm : (x y : Axes4 Integer) → label x y ≡ label y x
label-comm (MkAxes4 a b c d) (MkAxes4 w x y z) =
  cong₂ _+_
    (cong₂ _+_
      (cong₂ _+_ (mulInteger-comm a w) (mulInteger-comm b x))
      (mulInteger-comm c y))
    (mulInteger-comm d z)

private
  -- The label of a point taken a number of times, times first.
  label-times
    : (choice : Axes4 Integer) (times : Integer) (point : Axes4 Integer)
    → label choice (scaleAxes times point) ≡ label choice point * times
  label-times choice times point =
    trans (label-comm choice (scaleAxes times point))
      (trans (label-scale times point choice)
        (trans (cong (times *_) (label-comm point choice))
          (mulInteger-comm times (label choice point))))

-- A map of lattices acts on choices backwards: reading where a point goes is
-- reading the point with the pulled-back choice.
pullChoice-reads
  : (m : LatticeMap) (choice point : Axes4 Integer)
  → label choice (applyMap m point) ≡ label (pullChoice m choice) point
pullChoice-reads (MkLatticeMap a b c d) choice (MkAxes4 w x y z) =
  trans
    (trans (label-add choice (scaleAxes w a) restB)
      (cong₂ _+_ (label-times choice w a)
        (trans (label-add choice (scaleAxes x b) restC)
          (cong₂ _+_ (label-times choice x b)
            (trans (label-add choice (scaleAxes y c) (scaleAxes z d))
              (cong₂ _+_ (label-times choice y c) (label-times choice z d)))))))
    (trans (sym (addInteger-assoc la (lb * x) (lc * y + ld * z)))
      (sym (addInteger-assoc (la + lb * x) (lc * y) (ld * z))))
  where
    restC = addAxes (scaleAxes y c) (scaleAxes z d)
    restB = addAxes (scaleAxes x b) restC
    la = label choice a * w
    lb = label choice b
    lc = label choice c
    ld = label choice d

-- Reading one coordinate of a point is labelling it with a unit choice, so
-- two points with the same four unit labels are the same point.
private
  unitA unitB unitC unitD : Axes4 Integer
  unitA = MkAxes4 1 0 0 0
  unitB = MkAxes4 0 1 0 0
  unitC = MkAxes4 0 0 1 0
  unitD = MkAxes4 0 0 0 1

  read-A : (point : Axes4 Integer) → label unitA point ≡ axisA point
  read-A (MkAxes4 a b c d) =
    trans
      (cong₂ _+_
        (cong₂ _+_ (cong₂ _+_ (mulInteger-idˡ a) (mulInteger-zeroˡ b)) (mulInteger-zeroˡ c))
        (mulInteger-zeroˡ d))
      (trans (addInteger-idʳ ((a + 0) + 0))
        (trans (addInteger-idʳ (a + 0)) (addInteger-idʳ a)))

  read-B : (point : Axes4 Integer) → label unitB point ≡ axisB point
  read-B (MkAxes4 a b c d) =
    trans
      (cong₂ _+_
        (cong₂ _+_ (cong₂ _+_ (mulInteger-zeroˡ a) (mulInteger-idˡ b)) (mulInteger-zeroˡ c))
        (mulInteger-zeroˡ d))
      (trans (addInteger-idʳ ((0 + b) + 0))
        (trans (addInteger-idʳ (0 + b)) (addInteger-idˡ b)))

  read-C : (point : Axes4 Integer) → label unitC point ≡ axisC point
  read-C (MkAxes4 a b c d) =
    trans
      (cong₂ _+_
        (cong₂ _+_ (cong₂ _+_ (mulInteger-zeroˡ a) (mulInteger-zeroˡ b)) (mulInteger-idˡ c))
        (mulInteger-zeroˡ d))
      (trans (addInteger-idʳ (0 + c)) (addInteger-idˡ c))

  read-D : (point : Axes4 Integer) → label unitD point ≡ axisD point
  read-D (MkAxes4 a b c d) =
    trans
      (cong₂ _+_
        (cong₂ _+_ (cong₂ _+_ (mulInteger-zeroˡ a) (mulInteger-zeroˡ b)) (mulInteger-zeroˡ c))
        (mulInteger-idˡ d))
      (addInteger-idˡ d)

  by-coordinates
    : (x y : Axes4 Integer)
    → label unitA x ≡ label unitA y → label unitB x ≡ label unitB y
    → label unitC x ≡ label unitC y → label unitD x ≡ label unitD y
    → x ≡ y
  by-coordinates x@(MkAxes4 _ _ _ _) y@(MkAxes4 _ _ _ _) sameA sameB sameC sameD =
    axes-≡
      (trans (sym (read-A x)) (trans sameA (read-A y)))
      (trans (sym (read-B x)) (trans sameB (read-B y)))
      (trans (sym (read-C x)) (trans sameC (read-C y)))
      (trans (sym (read-D x)) (trans sameD (read-D y)))

-- The first coordinate of a point, as a label.
first-coordinate : (point : Axes4 Integer) → label (MkAxes4 1 0 0 0) point ≡ axisA point
first-coordinate = read-A

-- Choices follow a composite map one map at a time, the later map first.
pullChoice-compose
  : (after before : LatticeMap) (choice : Axes4 Integer)
  → pullChoice (composeMap after before) choice ≡ pullChoice before (pullChoice after choice)
pullChoice-compose after (MkLatticeMap a b c d) choice =
  axes-≡
    (pullChoice-reads after choice a) (pullChoice-reads after choice b)
    (pullChoice-reads after choice c) (pullChoice-reads after choice d)

-- Points follow a composite map one map at a time, the earlier map first.
applyMap-compose
  : (after before : LatticeMap) (point : Axes4 Integer)
  → applyMap (composeMap after before) point ≡ applyMap after (applyMap before point)
applyMap-compose after before point =
  by-coordinates _ _ (along unitA) (along unitB) (along unitC) (along unitD)
  where
    along
      : (unit : Axes4 Integer)
      → label unit (applyMap (composeMap after before) point)
        ≡ label unit (applyMap after (applyMap before point))
    along unit =
      trans (pullChoice-reads (composeMap after before) unit point)
        (trans (cong (λ choice → label choice point) (pullChoice-compose after before unit))
          (trans (sym (pullChoice-reads before (pullChoice after unit) point))
            (sym (pullChoice-reads after unit (applyMap before point)))))

-- The map that moves nothing moves nothing.
applyMap-identity : (point : Axes4 Integer) → applyMap identityMap point ≡ point
applyMap-identity point =
  by-coordinates _ _
    (pullChoice-reads identityMap unitA point) (pullChoice-reads identityMap unitB point)
    (pullChoice-reads identityMap unitC point) (pullChoice-reads identityMap unitD point)

-- A map keeps sums and the origin: it is a homomorphism of lattices.
applyMap-add
  : (m : LatticeMap) (x y : Axes4 Integer)
  → applyMap m (addAxes x y) ≡ addAxes (applyMap m x) (applyMap m y)
applyMap-add m x y =
  by-coordinates _ _ (along unitA) (along unitB) (along unitC) (along unitD)
  where
    along
      : (unit : Axes4 Integer)
      → label unit (applyMap m (addAxes x y))
        ≡ label unit (addAxes (applyMap m x) (applyMap m y))
    along unit =
      trans (pullChoice-reads m unit (addAxes x y))
        (trans (label-add (pullChoice m unit) x y)
          (trans
            (cong₂ _+_ (sym (pullChoice-reads m unit x)) (sym (pullChoice-reads m unit y)))
            (sym (label-add unit (applyMap m x) (applyMap m y)))))

applyMap-zero : (m : LatticeMap) → applyMap m zeroAxes ≡ zeroAxes
applyMap-zero m =
  by-coordinates _ _ (along unitA) (along unitB) (along unitC) (along unitD)
  where
    along : (unit : Axes4 Integer) → label unit (applyMap m zeroAxes) ≡ label unit zeroAxes
    along unit =
      trans (pullChoice-reads m unit zeroAxes)
        (trans (label-zero (pullChoice m unit)) (sym (label-zero unit)))

-- Triangles.  With a fifth on the first axis and a major third on the third,
-- the triangle that walks up the fifth and back by the third is a major
-- triad, and the one that walks them the other way is a minor triad.  The
-- third side of each is a lattice vector, not an axis.
private
  fifthAndThird : Axes4 Integer
  fifthAndThird = MkAxes4 7 0 4 0

  upTriangle : List (Axes4 Integer)
  upTriangle = MkAxes4 1 0 0 0 ∷ MkAxes4 (negsuc 0) 0 1 0 ∷ MkAxes4 0 0 (negsuc 0) 0 ∷ []

  downTriangle : List (Axes4 Integer)
  downTriangle = MkAxes4 (negsuc 0) 0 0 0 ∷ MkAxes4 1 0 (negsuc 0) 0 ∷ MkAxes4 0 0 1 0 ∷ []

triangles-close
  : (walkEnd upTriangle zeroAxes ≡ zeroAxes) × (walkEnd downTriangle zeroAxes ≡ zeroAxes)
triangles-close = refl , refl

-- C, G, E.
major-triangle : walkChord fifthAndThird 60 upTriangle zeroAxes ≡ 60 ∷ 67 ∷ 64 ∷ []
major-triangle = refl

-- C, F, A flat: the F minor triad, with C its fifth.
minor-triangle : walkChord fifthAndThird 60 downTriangle zeroAxes ≡ 60 ∷ 53 ∷ 56 ∷ []
minor-triangle = refl
