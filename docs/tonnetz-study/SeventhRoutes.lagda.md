# When do two paths on the seventh-chord board mean the same arrow?

For two routes with the same source and target **kinds**, the five faces
and edge cancellations identify them exactly when they have the same
integer column and unrolled line displacement. Every pair of integers
occurs. There is no bound on path length in this statement.

This is a proof about the existing `sevenths` presentation. The integer
line records every change of lowest role, even after four changes bring
the sounding chord back. A route is played from left to right.

```agda
{-# OPTIONS --erasure #-}
module SeventhRoutes where

open import Data.Nat.Base using (ℕ; zero; suc)
open import Data.Integer.Base using (ℤ; +_; -[1+_]; pred) renaming (suc to inc)
open import Data.Integer.Properties using (suc-pred; pred-suc)
open import Data.Product using (_×_; _,_)
open import Relation.Binary.PropositionalEquality using (_≡_; refl; cong; sym; trans)
open import Tonnetz.Sevenths
open import Tonnetz.Proof.Sevenths using (Step; along; against; Round; thereAndBack;
  backAndThere; face; sevenths)
import Tonnetz.Sorted as T
open T using (_∷_; []; _++_; ++-assoc; ++-identityʳ)
open T.Presentation sevenths using (oneWay; tileFrom)

Point = ℤ × ℤ
origin : Point
origin = + 0 , + 0

shift : (ℤ → ℤ) → Edge → Point → Point
shift f SeventhFalls   p = p
shift f ThirdFalls     p = p
shift f FifthFalls     p = p
shift f RootRises      (x , y) = f x , y
shift f MinorToDominant (x , y) = x , f y
shift f MinorToMajor    (x , y) = x , f y
shift f HalfToMinor     (x , y) = x , f y
shift f DominantToHalf  (x , y) = f x , f y
shift f MajorToMinor    (x , y) = f x , f y

undo-shift : ∀ f g → (∀ n → g (f n) ≡ n) → ∀ e p → shift g e (shift f e p) ≡ p
undo-shift f g law SeventhFalls p = refl
undo-shift f g law ThirdFalls p = refl
undo-shift f g law FifthFalls p = refl
undo-shift f g law RootRises (x , y) rewrite law x = refl
undo-shift f g law MinorToDominant (x , y) rewrite law y = refl
undo-shift f g law MinorToMajor (x , y) rewrite law y = refl
undo-shift f g law HalfToMinor (x , y) rewrite law y = refl
undo-shift f g law DominantToHalf (x , y) rewrite law x | law y = refl
undo-shift f g law MajorToMinor (x , y) rewrite law x | law y = refl

advance : ∀ {i j} → Step i j → Point → Point
advance (along e) = shift inc e
advance (against e) = shift pred e

unrolled : T.Realisation sevenths
unrolled = record
  { Place = λ _ → Point
  ; step = advance
  ; closes = closes
  }
  where
    closes : ∀ t p → T.runWith {Place = λ _ → Point} advance (oneWay t) p ≡ p
    closes (thereAndBack e) p = undo-shift inc pred pred-suc e p
    closes (backAndThere e) p = undo-shift pred inc suc-pred e p
    closes (face TriangleBelow) (x , y) rewrite suc-pred y = refl
    closes (face TriangleAbove) (x , y) rewrite suc-pred x | pred-suc y = refl
    closes (face SquareOfFifth) (x , y) rewrite pred-suc x | pred-suc y = refl
    closes (face SquareOfThird) (x , y) rewrite pred-suc x | pred-suc y = refl
    closes (face SquareOfRoots) (x , y) rewrite pred-suc y = refl

open T.Realisation unrolled using (run; run-++; run-resp)

R = T.Route Step
infix 4 _∼_
_∼_ : ∀ {i j} → R i j → R i j → Set
_∼_ = T._≈_ sevenths

sound : ∀ {i j} {p q : R i j} → p ∼ q → ∀ z → run p z ≡ run q z
sound = run-resp
```

## Reversible paths

An edge may be moved across an equation by reversing it. Everything in
this section is derived from the two backtracking relations.

```agda
infixr 1 _∙_
infixr 3 _◁_

_∙_ : ∀ {i j} {p q r : R i j} → p ∼ q → q ∼ r → p ∼ r
_∙_ = T.both

rev : ∀ {i j} → Step i j → Step j i
rev (along e) = against e
rev (against e) = along e

_◁_ : ∀ {i j k} (e : Step i j) {p q : R j k} → p ∼ q → (e ∷ p) ∼ (e ∷ q)
e ◁ w = T._then_ {u = e ∷ []} T.same w

at-face : ∀ t {j} (p : R (tileFrom t) j) → oneWay t ++ p ∼ p
at-face t p = T._then_ (T.round t) (T.same {u = p})

pop : ∀ {i j k} (e : Step i j) (p : R i k) → (e ∷ rev e ∷ p) ∼ p
pop (along e) = at-face (thereAndBack e)
pop (against e) = at-face (backAndThere e)

peel : ∀ {i j k} (e : Step i j) {p : R j k} {q : R i k} → (e ∷ p) ∼ q → p ∼ (rev e ∷ q)
peel (along e) {p} w = T.back (pop (against e) p) ∙ against e ◁ w
peel (against e) {p} w = T.back (pop (along e) p) ∙ along e ◁ w
```

```agda
unwind : ∀ {i j k} → R i j → R i k → R j k
unwind [] p = p
unwind (e ∷ w) p = unwind w (rev e ∷ p)

unwind-resp : ∀ {i j k} (w : R i j) {p q : R i k} → p ∼ q → unwind w p ∼ unwind w q
unwind-resp [] eq = eq
unwind-resp (e ∷ w) eq = unwind-resp w (rev e ◁ eq)

out-back : ∀ {i j k} (w : R i j) (p : R i k) → w ++ unwind w p ∼ p
out-back [] p = T.same
out-back (e ∷ w) p = e ◁ out-back w (rev e ∷ p) ∙ pop e p

back-out : ∀ {i j k} (w : R i j) (p : R j k) → unwind w (w ++ p) ∼ p
back-out [] p = T.same
back-out (e ∷ w) p = unwind-resp w (T.back (peel e T.same)) ∙ back-out w p

by-equality : ∀ {i j} {p q : R i j} → p ≡ q → p ∼ q
by-equality refl = T.same

cancel-tail : ∀ {i j k} (p : R i j) (w : R j k) → (p ++ w) ++ unwind w [] ∼ p
cancel-tail p w =
  by-equality (++-assoc p w (unwind w [])) ∙
  T._then_ (T.same {u = p}) (out-back w []) ∙ by-equality (++-identityʳ p)
```

## What the five faces say

Use the three falling edges `a b c` as a spanning tree from major seventh
to dominant, minor and half-diminished. With that tree collapsed the
remaining moves have these relations, in the order proved below.

| Face | Relation |
| --- | --- |
| Lower triangle | `z = d` |
| Square of roots | `d = h` |
| Square of fifth | `v = z x` |
| Square of third | `u = v` |
| Upper triangle | `x h = u` |

This leaves `x d = d x`. The next steps justify the calculation without
actually collapsing the tree. Each equation accepts an arbitrary suffix.

```agda
pattern M = MajorSeventh
pattern D = DominantSeventh
pattern m = MinorSeventh
pattern H = HalfDiminished
pattern a = along SeventhFalls
pattern b = along ThirdFalls
pattern c = along FifthFalls
pattern x = along RootRises
pattern d = along MinorToDominant
pattern z = along MinorToMajor
pattern h = along HalfToMinor
pattern v = along DominantToHalf
pattern u = along MajorToMinor

below : (p : R M M) → (z ∷ p) ∼ (d ∷ rev a ∷ p)
below p = peel (rev d) (peel a (at-face (face TriangleBelow) p))

roots : (p : R D M) → (rev c ∷ d ∷ p) ∼ (h ∷ rev b ∷ p)
roots p = peel (rev h) (peel b (peel d (at-face (face SquareOfRoots) (d ∷ p)) ∙ pop (rev d) p))

fifth : (p : R H M) → (v ∷ p) ∼ (b ∷ z ∷ x ∷ p)
fifth p =
  v ◁ T.back (rev x ◁ pop (rev z) (x ∷ p) ∙ pop (rev x) p) ∙
  peel (rev b) (at-face (face SquareOfFifth) (z ∷ x ∷ p))

third : (p : R m M) → (u ∷ p) ∼ (a ∷ v ∷ rev c ∷ p)
third p =
  u ◁ T.back (c ◁ pop (rev v) (rev c ∷ p) ∙ pop c p) ∙
  peel (rev a) (at-face (face SquareOfThird) (v ∷ rev c ∷ p))

above : (p : R m M) → (x ∷ h ∷ p) ∼ (u ∷ p)
above p = peel (rev u) (peel h (at-face (face TriangleAbove) (h ∷ p)) ∙ pop (rev h) p)

Loop = R M M

X Y : Loop
X = x ∷ rev c ∷ rev b ∷ rev a ∷ []
Y = a ∷ b ∷ z ∷ []

tree : (i : Kind) → R i M
tree M = []
tree D = rev a ∷ []
tree m = rev b ∷ rev a ∷ []
tree H = rev c ∷ rev b ∷ rev a ∷ []

minor : (p : Loop) → tree m ++ (Y ++ p) ∼ (z ∷ p)
minor p = rev b ◁ pop (rev a) (b ∷ z ∷ p) ∙ pop (rev b) (z ∷ p)

commute : ∀ p → X ++ (Y ++ p) ∼ Y ++ (X ++ p)
commute p =
  x ◁ rev c ◁ (minor p ∙ below p) ∙
  x ◁ roots (rev a ∷ p) ∙
  above (tree m ++ p) ∙
  third (tree m ++ p) ∙
  a ◁ fifth (tree H ++ p)
```

## A path home from every point

At coordinates `(i,j)`, go back along the tree, take the inverse of `i`
copies of `X` and then the inverse of `j` copies of `Y`. The commutation
just proved lets a vertical step pass an arbitrary horizontal offset.

```agda
rep : (Loop → Loop) → ℕ → Loop → Loop
rep f zero p = p
rep f (suc n) p = f (rep f n p)

offset : Loop → ℤ → Loop → Loop
offset w (+ n) = rep (unwind w) n
offset w -[1+ n ] = rep (w ++_) (suc n)

advance-offset : ∀ w i p → w ++ offset w (inc i) p ∼ offset w i p
advance-offset w (+ n) p = out-back w (rep (unwind w) n p)
advance-offset w -[1+ zero ] p = T.same
advance-offset w -[1+ suc n ] p = T.same

move-past : ∀ i p → Y ++ offset X i p ∼ offset X i (Y ++ p)
move-past (+ n) p = positive n
  where
    positive : ∀ k → Y ++ rep (unwind X) k p ∼ rep (unwind X) k (Y ++ p)
    positive zero = T.same
    positive (suc k) =
      let q = rep (unwind X) k p in
      T.back (back-out X (Y ++ unwind X q)) ∙
      unwind-resp X (commute (unwind X q) ∙
        T._then_ (T.same {u = Y}) (out-back X q) ∙ positive k)
move-past -[1+ n ] p = negative (suc n)
  where
    negative : ∀ k → Y ++ rep (X ++_) k p ∼ rep (X ++_) k (Y ++ p)
    negative zero = T.same
    negative (suc k) = T.back (commute (rep (X ++_) k p)) ∙
      T._then_ (T.same {u = X}) (negative k)

offset-resp : ∀ i {p q} → p ∼ q → offset X i p ∼ offset X i q
offset-resp (+ zero) eq = eq
offset-resp (+ suc n) eq = unwind-resp X (offset-resp (+ n) eq)
offset-resp -[1+ zero ] eq = T._then_ (T.same {u = X}) eq
offset-resp -[1+ suc n ] eq = T._then_ (T.same {u = X}) (offset-resp -[1+ n ] eq)

home : ∀ k → Point → R k M
home k (i , j) = tree k ++ offset X i (offset Y j [])

east : ∀ i j → X ++ home M (inc i , j) ∼ home M (i , j)
east i j = advance-offset X i (offset Y j [])

north : ∀ i j → Y ++ home M (i , inc j) ∼ home M (i , j)
north i j = move-past i (offset Y (inc j) []) ∙ offset-resp i (advance-offset Y j [])

-- Taking a step and going home is equivalent to going straight home.
Follows : Edge → Set
Follows e = ∀ p → (along e ∷ home (edgeTo e) (shift inc e p)) ∼ home (edgeFrom e) p

via-z : Follows MinorToMajor
via-z (i , j) =
  T.back (minor (home M (i , inc j))) ∙ rev b ◁ rev a ◁ north i j

via-d : Follows MinorToDominant
via-d (i , j) = T.back (below (home M (i , inc j))) ∙ via-z (i , j)

via-h : Follows HalfToMinor
via-h (i , j) = T.back (roots (home D (i , inc j))) ∙ rev c ◁ via-d (i , j)

forward-law : ∀ e → Follows e
forward-law SeventhFalls p = pop a (home M p)
forward-law ThirdFalls p = pop b (home D p)
forward-law FifthFalls p = pop c (home m p)
forward-law RootRises (i , j) = east i j
forward-law MinorToMajor = via-z
forward-law MinorToDominant = via-d
forward-law HalfToMinor = via-h
forward-law DominantToHalf (i , j) =
  fifth (home H (inc i , inc j)) ∙
  b ◁ (z ◁ east i (inc j) ∙ via-z (i , j)) ∙ pop b (home D (i , j))
forward-law MajorToMinor (i , j) =
  T.back (above (home m (inc i , inc j))) ∙
  x ◁ via-h (inc i , j) ∙ east i j
```

```agda
step-law : ∀ {i j} (e : Step i j) p → (e ∷ home j (advance e p)) ∼ home i p
step-law (along e) p = forward-law e p
step-law (against e) p =
  T.back (peel (along e) (forward-law e (shift pred e p))) ∙
  by-equality (cong (home (edgeTo e)) (undo-shift pred inc suc-pred e p))

normalize : ∀ {i j} (w : R i j) p → w ++ home j (run w p) ∼ home i p
normalize [] p = T.same
normalize (e ∷ w) p = e ◁ normalize w (advance e p) ∙ step-law e p
```

## Completeness

The same final point gives the same suffix home. Cancel that suffix on
the right. Together with `sound` this is a decision criterion for paths
of arbitrary length, including paths that visit a chord more than once.

```agda
complete : ∀ {i j} (r s : R i j) p → run r p ≡ run s p → r ∼ s
complete {j = j} r s p eq =
  let w = home j (run s p)
      prefix = by-equality (cong (λ t → r ++ home j t) (sym eq)) ∙
               normalize r p ∙ T.back (normalize s p)
  in T.back (cancel-tail r w) ∙
     T._then_ prefix (T.same {u = unwind w []}) ∙ cancel-tail s w
```

## Realizing an arbitrary requested endpoint

The path home actually reaches the origin. First check that its endpoint
is unchanged by adding one to either starting coordinate. Then use
induction in both directions from zero.

```agda
constant : ∀ (f : ℤ → Point) → (∀ n → f (inc n) ≡ f n) → ∀ n → f n ≡ f (+ 0)
constant f law (+ zero) = refl
constant f law (+ suc n) = trans (law (+ n)) (constant f law (+ n))
constant f law -[1+ zero ] = sym (law -[1+ zero ])
constant f law -[1+ suc n ] = trans (sym (law -[1+ suc n ])) (constant f law -[1+ n ])

arrival : ∀ k p → run (home k p) p ≡ origin
arrival M (i , j) =
  let end = λ r s → run (home M (r , s)) (r , s)
  in trans (constant (λ r → end r j) (λ r → sound (east r j) (r , j)) i)
           (constant (end (+ 0)) (λ s → sound (north (+ 0) s) (+ 0 , s)) j)
arrival D p = arrival M p
arrival m p = arrival M p
arrival H p = arrival M p

canonical : ∀ i j → Point → Point → R i j
canonical i j p q = home i p ++ unwind (home j q) []

reaches : ∀ i j p q → run (canonical i j p q) p ≡ q
reaches i j p q =
  let w = home j q
      from-origin = unwind w []
  in trans (run-++ (home i p) from-origin p)
     (trans (cong (run from-origin) (trans (arrival i p) (sym (arrival j q))))
     (trans (sym (run-++ w from-origin q)) (sound (out-back w []) q)))

canonical-represents : ∀ {i j} (r : R i j) p → r ∼ canonical i j p (run r p)
canonical-represents {i} {j} r p = complete r _ p (sym (reaches i j p (run r p)))
```

This classification is for the unrestricted presentation. A canonical
representative may leave the visible patch, lose a pinned chord, or take
too many beats. To answer a constrained editing question we still need
the graph of permitted performances and permitted individual edits.

## Connecting the invariant to the existing instrument

Projection keeps the column and cycles the lowest role on each line. It
commutes with every route of the original `corners` realization. In the
last example four copies of `Y` have exactly the same corner and voicing
as doing nothing, but different line displacement.

```agda
open import Data.Empty using (⊥)
open import Haskell.Prim.Integer using (addInteger)
open import Haskell.Law.Num.Integer using (addInteger-comm)
open import Tonnetz.Proof.Sevenths using (corners; chords; forward-backward; backward-forward; stepCell)
open T.Realisation corners renaming (run to play) using ()
open T.Realisation chords renaming (run to voice) using ()

role : ℤ → Lowest
role (+ zero) = RootLowest
role (+ suc n) = lowestAfter (role (+ n))
role -[1+ zero ] = lowestBefore RootLowest
role -[1+ suc n ] = lowestBefore (role -[1+ n ])

role-next : ∀ i → role (inc i) ≡ lowestAfter (role i)
role-next (+ n) = refl
role-next -[1+ zero ] = refl
role-next -[1+ suc n ] =
  sym (cong cellLowest (forward-backward MinorToMajor (MkCell (+ 0) (role -[1+ n ]))))

column-next : ∀ i → inc i ≡ addInteger i (+ 1)
column-next (+ n) = addInteger-comm (+ 1) (+ n)
column-next -[1+ zero ] = refl
column-next -[1+ suc n ] = refl

project : Point → Cell
project (i , j) = MkCell i (role j)

project-forward : ∀ e p → project (shift inc e p) ≡ forward e (project p)
project-forward SeventhFalls (i , j) = refl
project-forward ThirdFalls (i , j) = refl
project-forward FifthFalls (i , j) = refl
project-forward RootRises (i , j) rewrite column-next i = refl
project-forward MinorToDominant (i , j) rewrite role-next j = refl
project-forward MinorToMajor (i , j) rewrite role-next j = refl
project-forward HalfToMinor (i , j) rewrite role-next j = refl
project-forward DominantToHalf (i , j) rewrite column-next i | role-next j = refl
project-forward MajorToMinor (i , j) rewrite column-next i | role-next j = refl

project-step : ∀ {i j} (e : Step i j) p → project (advance e p) ≡ stepCell e (project p)
project-step (along e) = project-forward e
project-step (against e) p =
  trans (sym (backward-forward e (project (shift pred e p))))
    (cong (backward e) (trans (sym (project-forward e (shift pred e p)))
      (cong project (undo-shift pred inc suc-pred e p))))

project-route : ∀ {i j} (w : R i j) p → project (run w p) ≡ play w (project p)
project-route [] p = refl
project-route (e ∷ w) p = trans (project-route w (advance e p)) (cong (play w) (project-step e p))

one-turn : Loop
one-turn = Y ++ (Y ++ (Y ++ Y))

same-corner : play one-turn (project origin) ≡ project origin
same-corner = refl

Cmaj7 = voicingAt (+ 60) M (project origin)

same-voicing : voice one-turn Cmaj7 ≡ Cmaj7
same-voicing = refl

different-arrow : one-turn ∼ [] → ⊥
different-arrow eq with sound eq origin
... | ()
```

## A movable crossing between two seventh-chord parts

Five kinds of edge change the lowest role. Read these edges from left
to right between two consecutive lines. The two endpoints give two
melodic parts made of seventh chords. A triangle holds one part still.
Sliding the crossing past a single beat preserves the arrow. This is the
naturality square for a generator of a free path category, so it extends
to any phrase by composition.

```agda
data Phase : Set where
  major9 dominant9 minor9 flat9 half9 : Phase

next : Phase → Phase
next major9 = dominant9
next dominant9 = minor9
next minor9 = flat9
next flat9 = half9
next half9 = major9

bridge : Phase → Edge
bridge major9 = MajorToMinor
bridge dominant9 = DominantToHalf
bridge minor9 = MinorToMajor
bridge flat9 = MinorToDominant
bridge half9 = HalfToMinor

low high : Phase → Kind
low t = edgeFrom (bridge t)
high t = edgeTo (bridge t)

bottom : ∀ t → R (low t) (low (next t))
bottom major9 = a ∷ []
bottom dominant9 = b ∷ []
bottom minor9 = []
bottom flat9 = c ∷ []
bottom half9 = rev x ∷ []

top : ∀ t → R (high t) (high (next t))
top major9 = c ∷ []
top dominant9 = rev x ∷ []
top minor9 = a ∷ []
top flat9 = b ∷ []
top half9 = []

early late : ∀ t → R (low t) (high (next t))
early t = along (bridge t) ∷ top t
late t = bottom t ++ (along (bridge (next t)) ∷ [])

crossing : ∀ t → early t ∼ late t
crossing major9 = complete _ _ origin refl
crossing dominant9 = complete _ _ origin refl
crossing minor9 = complete _ _ origin refl
crossing flat9 = complete _ _ origin refl
crossing half9 = complete _ _ origin refl

sliding-sounds : ∀ t w → voice (early t) w ≡ voice (late t) w
sliding-sounds t = T.Realisation.run-resp chords (crossing t)
```

`sliding-sounds` compares **all four final pitches** for every starting
voicing. It makes no claim that the intermediate attacks or durations
are the same. The Haskell experiment checks the additional claim that
the union of the two ends of each crossing traces the ninth-chord cycle.

## Crossing a phrase of any length

The bottom and top steps compose along a common phase sequence. Use
naturality one tile at a time to push the crossing to the end of the
phrase. Intermediate slider positions follow by keeping the surrounding
path fixed.

```agda
after : ℕ → Phase → Phase
after zero t = t
after (suc n) t = after n (next t)

part : (kind : Phase → Kind) → (∀ t → R (kind t) (kind (next t)))
     → ∀ n t → R (kind t) (kind (after n t))
part kind single zero t = []
part kind single (suc n) t = single t ++ part kind single n (next t)

lower = part low bottom
upper = part high top

over : ∀ t → R (low t) (high t)
over t = along (bridge t) ∷ []

slide : ∀ n t → over t ++ upper n t ∼ lower n t ++ over (after n t)
slide zero t = T.same
slide (suc n) t =
  let rest = upper n (next t)
      start = bottom t
  in by-equality (sym (++-assoc (over t) (top t) rest)) ∙
     T._then_ (crossing t) (T.same {u = rest}) ∙
     by-equality (++-assoc start (over (next t)) rest) ∙
     T._then_ (T.same {u = start}) (slide n (next t)) ∙
     by-equality (sym (++-assoc start (lower n (next t)) (over (after (suc n) t))))

phrase-sounds : ∀ n t w → voice (over t ++ upper n t) w ≡ voice (lower n t ++ over (after n t)) w
phrase-sounds n t = T.Realisation.run-resp chords (slide n t)

-- Ascending the bridge raises the line once. Both five-beat parts
-- return to their starting kind one column lower.
lap-bottom : run (lower 5 major9) origin ≡ (-[1+ 0 ] , + 0)
lap-bottom = refl

lap-top : run (upper 5 major9) origin ≡ (-[1+ 0 ] , + 0)
lap-top = refl
```

## Composing route summaries

The two integers add when paths concatenate. Thus the editor can cache
a summary for any section, still retaining the timed word for playback.

```agda
open import Data.Integer.Base using (_+_)
open import Data.Integer.Properties using (+-assoc; +-comm; +-identityˡ)
open import Relation.Binary.PropositionalEquality using (cong₂)

infixl 6 _⊞_
_⊞_ : Point → Point → Point
(i , j) ⊞ (k , l) = (i + k) , (j + l)

translate-shift : ∀ f → (∀ i k → f (i + k) ≡ f i + k)
                → ∀ e p q → shift f e (p ⊞ q) ≡ shift f e p ⊞ q
translate-shift f law SeventhFalls p q = refl
translate-shift f law ThirdFalls p q = refl
translate-shift f law FifthFalls p q = refl
translate-shift f law RootRises (i , j) (k , l) rewrite law i k = refl
translate-shift f law MinorToDominant (i , j) (k , l) rewrite law j l = refl
translate-shift f law MinorToMajor (i , j) (k , l) rewrite law j l = refl
translate-shift f law HalfToMinor (i , j) (k , l) rewrite law j l = refl
translate-shift f law DominantToHalf (i , j) (k , l) rewrite law i k | law j l = refl
translate-shift f law MajorToMinor (i , j) (k , l) rewrite law i k | law j l = refl

translate-step : ∀ {i j} (e : Step i j) p q → advance e (p ⊞ q) ≡ advance e p ⊞ q
translate-step (along e) = translate-shift inc (λ i k → sym (+-assoc (+ 1) i k)) e
translate-step (against e) = translate-shift pred (λ i k → sym (+-assoc -[1+ 0 ] i k)) e

translate-run : ∀ {i j} (r : R i j) p q → run r (p ⊞ q) ≡ run r p ⊞ q
translate-run [] p q = refl
translate-run (e ∷ r) p q =
  trans (cong (run r) (translate-step e p q)) (translate-run r (advance e p) q)

displacement : ∀ {i j} → R i j → Point
displacement r = run r origin

acts-by-translation : ∀ {i j} (r : R i j) p → run r p ≡ p ⊞ displacement r
acts-by-translation r (k , l) =
  trans (cong (run r) (sym (cong₂ _,_ (+-identityˡ k) (+-identityˡ l))))
   (trans (translate-run r origin (k , l)) (swap (displacement r)))
  where
    swap : ∀ q → q ⊞ (k , l) ≡ (k , l) ⊞ q
    swap (i , j) = cong₂ _,_ (+-comm i k) (+-comm j l)

additive : ∀ {i j k} (r : R i j) (s : R j k)
         → displacement (r ++ s) ≡ displacement r ⊞ displacement s
additive r s = trans (run-++ r s origin) (acts-by-translation s (displacement r))
```
