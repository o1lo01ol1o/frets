{-# OPTIONS --erasure #-}
-- Pure tuning and equal temperament.
--
--   * Tempering adds up: it is a labelling of the lattice of pure intervals
--     (`temper-add`).  The named intervals get the semitones expected, and
--     the three commas get none.
--   * Every pure interval is a number of semitones and of the three commas,
--     in exactly one way (`commas-rebuild`, `commas-unique`), and the number
--     of semitones is what tempering gives (`commas-semitones`).  So equal
--     temperament forgets the commas and nothing else: an interval tempers to
--     nothing exactly when it is a stack of commas (`tempered-out`,
--     `commas-temper`).
--   * Tempering a pure choice gives a semitone choice, and reading a point
--     pure and then tempering is reading it with that choice
--     (`temper-reads`).  The pure stack of thirds tempers to 10, 7, 4, 12.
--   * As PK-nets: the pure labelling is one (`pureNet`), tempering is a map
--     of musical spaces (`tempering`), and the semitone labelling is the pure
--     one carried along it (`temperedNet`).
--   * Moving a pure interval by octaves moves its tempered note by twelve
--     semitones each (`shift-tempers`), so a tempered note and its pure
--     pitch fold together (`fold-tempers`).
--   * Drift: four fifths up, then a third and two octaves down, is the same
--     note in equal temperament and a syntonic comma higher in pure tuning
--     (`fifths-drift`).
module Tonnetz.Proof.Tuning where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer using (addInteger-assoc; addInteger-idʳ)
open import Level using (0ℓ)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong)

open import Categories.Category.Instance.Sets using (Sets)
open import Categories.NaturalTransformation using (ntHelper)

open import Tonnetz.Action
  using (Hom; homFunctor; actionForm; actionContext; equivariantNet)
open import Tonnetz.Lattice
open import Tonnetz.PKNet using (PKNet; ContextMap; changeContext)
open import Tonnetz.Proof.Lattice
  using ( label-add; addAxes-assoc; displacements; latticePoints; pitches; choiceHom )
open import Tonnetz.Proof.Register using (fold-by-octaves)
open import Tonnetz.Proof.Walk
  using ( pullChoice-reads; applyMap-compose; applyMap-identity; applyMap-add
        ; applyMap-zero; first-coordinate )
open import Tonnetz.Register using (foldNote; foldOctaves)
open import Tonnetz.Tuning
open import Tonnetz.Walk

temper-add : (x y : Axes4 Integer) → temper (addAxes x y) ≡ temper x + temper y
temper-add = label-add equalSteps

-- What the named intervals become.
named-intervals
  : (temper octave ≡ 12) × (temper fifth ≡ 7) × (temper majorThird ≡ 4)
  × (temper minorThird ≡ 3) × (temper harmonicSeventh ≡ 10)
  × (temper majorSeventh ≡ 11) × (temper semitone ≡ 1)
named-intervals = refl , refl , refl , refl , refl , refl , refl

commas-vanish
  : (temper syntonicComma ≡ 0) × (temper diesis ≡ 0) × (temper septimalComma ≡ 0)
commas-vanish = refl , refl , refl

-- Semitones and commas are another set of axes for the same lattice.
from-to : composeMap fromCommas toCommas ≡ identityMap
from-to = refl

to-from : composeMap toCommas fromCommas ≡ identityMap
to-from = refl

-- Every pure interval is its semitones and commas stacked up.
commas-rebuild
  : (interval : Axes4 Integer) → applyMap fromCommas (commasOf interval) ≡ interval
commas-rebuild interval =
  trans (sym (applyMap-compose fromCommas toCommas interval))
    (applyMap-identity interval)

-- And in one way only: a stack of semitones and commas has those counts.
commas-unique
  : (counts : Axes4 Integer) → commasOf (applyMap fromCommas counts) ≡ counts
commas-unique counts =
  trans (sym (applyMap-compose toCommas fromCommas counts))
    (applyMap-identity counts)

-- The number of semitones is what tempering gives.
commas-semitones
  : (interval : Axes4 Integer) → axisA (commasOf interval) ≡ temper interval
commas-semitones interval =
  trans (sym (first-coordinate (commasOf interval)))
    (pullChoice-reads toCommas (MkAxes4 1 0 0 0) interval)

private
  no-semitones : Axes4 Integer → Axes4 Integer
  no-semitones counts = MkAxes4 0 (axisB counts) (axisC counts) (axisD counts)

  drop-zero : (counts : Axes4 Integer) → axisA counts ≡ 0 → counts ≡ no-semitones counts
  drop-zero (MkAxes4 a b c d) refl = refl

-- An interval that tempers to nothing is a stack of commas.
tempered-out
  : (interval : Axes4 Integer) → temper interval ≡ 0
  → interval ≡ applyMap fromCommas (no-semitones (commasOf interval))
tempered-out interval nothing =
  trans (sym (commas-rebuild interval))
    (cong (applyMap fromCommas)
      (drop-zero (commasOf interval) (trans (commas-semitones interval) nothing)))

-- A stack of commas tempers to nothing.
commas-temper
  : (syntonic dieses septimal : Integer)
  → temper (applyMap fromCommas (MkAxes4 0 syntonic dieses septimal)) ≡ 0
commas-temper syntonic dieses septimal =
  trans (pullChoice-reads fromCommas equalSteps counts) (first-coordinate counts)
  where
    counts = MkAxes4 0 syntonic dieses septimal

-- Reading a point pure and then tempering is reading it with the tempered
-- choice.
temper-reads
  : (choice : LatticeMap) (point : Axes4 Integer)
  → temper (intervalAt choice point) ≡ label (temperChoice choice) point
temper-reads choice point = pullChoice-reads choice equalSteps point

pureTetrads-tempers : temperChoice pureTetrads ≡ MkAxes4 10 7 4 12
pureTetrads-tempers = refl

-- A pure choice as a homomorphism from displacements of the tiling's lattice
-- to pure intervals.
pureHom : LatticeMap → Hom displacements displacements
pureHom choice = record
  { map   = applyMap choice
  ; map-ε = applyMap-zero choice
  ; map-∙ = applyMap-add choice
  }

-- The pure labelling: the pure pitch at a point is its interval above a base.
-- Pure pitches are the lattice of pure intervals acting on itself.
pureNet
  : (choice : LatticeMap) (base : Axes4 Integer)
  → PKNet (actionForm latticePoints) (actionContext latticePoints)
pureNet choice base =
  equivariantNet (pureHom choice) latticePoints latticePoints
    (λ point → addAxes (applyMap choice point) base)
    (λ move point →
      trans (cong (λ here → addAxes here base) (applyMap-add choice move point))
        (addAxes-assoc (applyMap choice move) (applyMap choice point) base))

-- Tempering as a map of musical spaces, from pure intervals acting on pure
-- pitches to semitones acting on pitches.  The pitch of the pure base is
-- given.
tempering
  : (base : Integer)
  → ContextMap (actionContext latticePoints) (actionContext pitches)
tempering base = record
  { onTransformations = homFunctor (choiceHom equalSteps)
  ; onObjects         = ntHelper record
    { η       = λ _ pure → temper pure + base
    ; commute = λ move pure →
        trans (cong (_+ base) (temper-add move pure))
          (addInteger-assoc (temper move) (temper pure) base)
    }
  }

-- The semitone labelling is the pure one with the commas forgotten.
temperedNet
  : (choice : LatticeMap) (base : Integer)
  → PKNet (actionForm latticePoints) (actionContext pitches)
temperedNet choice base = changeContext (tempering base) (pureNet choice zeroAxes)

-- Four fifths up, then a major third and two octaves down: the same note in
-- equal temperament, a syntonic comma higher in pure tuning.
private
  round-trip : Axes4 Integer
  round-trip = MkAxes4 0 4 (-1) (-2)

fifths-drift
  : (intervalAt pureTetrads round-trip ≡ syntonicComma)
  × (label (temperChoice pureTetrads) round-trip ≡ 0)
fifths-drift = refl , refl

-- Octaves are twelve semitones each.
shift-tempers
  : (octaves : Integer) (interval : Axes4 Integer)
  → temper (shiftOctaves octaves interval) ≡ 12 * octaves + temper interval
shift-tempers octaves interval =
  trans (temper-add (MkAxes4 octaves 0 0 0) interval)
    (cong (_+ temper interval)
      (trans (addInteger-idʳ ((12 * octaves + 0) + 0))
        (trans (addInteger-idʳ (12 * octaves + 0)) (addInteger-idʳ (12 * octaves)))))

-- Folding a pure interval by its tempered note gives the folded note.
fold-tempers
  : (interval : Axes4 Integer)
  → temper (foldInterval (temper interval) interval) ≡ foldNote (temper interval)
fold-tempers interval =
  trans (shift-tempers (foldOctaves (temper interval)) interval)
    (fold-by-octaves (temper interval))
