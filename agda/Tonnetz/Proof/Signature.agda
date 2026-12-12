{-# OPTIONS --erasure #-}
-- What the line of sharps proves.
--
--   * The readout commutes with every semitone transposition
--     (`sound-semitones`, `soundNet`), not only with octaves.
--   * Reading a seven-note scale off the line gives the scale's own readout
--     (`evenScale-reads`); the major scale is the one at offset 5.
--   * Twelve sharps are one step of the same scale, and seven sharps are the
--     same mode a semitone higher (`twelve-sharps`, `seven-sharps`).
--   * The two labellings the instrument has are the two special cases: axes
--     in multiples of 12 give the diatonic labelling, axes in multiples of 7
--     the semitone labelling (`diatonic-is-signature`, `semitone-is-signature`).
--   * Sizes in between give chord maps that neither has (`perfect-fifth-chords`,
--     `mixture-tile`).
module Tonnetz.Proof.Signature where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer
  using ( addInteger-assoc; addInteger-comm; addInteger-idˡ; addInteger-idʳ
        ; mulInteger-assoc; mulInteger-distributeˡ-addInteger )
open import Agda.Builtin.Int using (pos; negsuc)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong; cong₂)

open import Tonnetz.Action using (Hom; actionForm; actionContext; equivariantNet)
open import Tonnetz.Diatonic
open import Tonnetz.Lattice
open import Tonnetz.PKNet using (PKNet)
open import Tonnetz.Prim.Steps
open import Tonnetz.Proof.Arith using (add-sub)
open import Tonnetz.Proof.Diatonic using (strides)
open import Tonnetz.Proof.Lattice using (transpositions; pitches)
open import Tonnetz.Proof.Steps using (stepOctave-shift; steps-rebuild)
open import Tonnetz.Signature
open import Tonnetz.Tiling

-- Seven sharps down is a semitone down.
sound-down : (position : Integer) → sound (negsuc 6 + position) ≡ negsuc 0 + sound position
sound-down (pos 0) = refl
sound-down (pos 1) = refl
sound-down (pos 2) = refl
sound-down (pos 3) = refl
sound-down (pos 4) = refl
sound-down (pos 5) = refl
sound-down (pos 6) = refl
sound-down (pos (7+ n)) = refl
sound-down (negsuc n)   = refl

-- Seven sharps are a semitone, any number of times: the readout commutes with
-- every semitone transposition.
sound-semitones
  : (semitones position : Integer)
  → sound (7 * semitones + position) ≡ semitones + sound position
sound-semitones (pos zero) position =
  trans (cong sound (addInteger-idˡ position)) (sym (addInteger-idˡ (sound position)))
sound-semitones (pos (suc k)) position =
  trans
    (cong sound
      (trans (cong (_+ position) (mulInteger-distributeˡ-addInteger 7 1 (pos k)))
        (addInteger-assoc 7 (7 * pos k) position)))
    (trans (stepOctave-shift (7 * pos k + position))
      (trans (cong (1 +_) (sound-semitones (pos k) position))
        (sym (addInteger-assoc 1 (pos k) (sound position)))))
sound-semitones (negsuc zero) position = sound-down position
sound-semitones (negsuc (suc k)) position =
  trans
    (cong sound
      (trans
        (cong (_+ position) (mulInteger-distributeˡ-addInteger 7 (negsuc 0) (negsuc k)))
        (addInteger-assoc (negsuc 6) (7 * negsuc k) position)))
    (trans (sound-down (7 * negsuc k + position))
      (trans (cong (negsuc 0 +_) (sound-semitones (negsuc k) position))
        (sym (addInteger-assoc (negsuc 0) (negsuc k) (sound position)))))

-- So the readout is a PK-net for semitones: positions moved seven sharps at a
-- time, read as pitches moved a semitone at a time.
soundNet : PKNet (actionForm (strides 7)) (actionContext pitches)
soundNet =
  equivariantNet
    (record { map = λ semitones → semitones ; map-ε = refl ; map-∙ = λ _ _ → refl })
    (strides 7) pitches sound sound-semitones

-- A degree index, known to be one of 0 to 6.
data Below7 : Integer → Set where
  b0 : Below7 0
  b1 : Below7 1
  b2 : Below7 2
  b3 : Below7 3
  b4 : Below7 4
  b5 : Below7 5
  b6 : Below7 6

stepIndex-view : (step : Integer) → Below7 (stepIndex step)
stepIndex-view (pos 0) = b0
stepIndex-view (pos 1) = b1
stepIndex-view (pos 2) = b2
stepIndex-view (pos 3) = b3
stepIndex-view (pos 4) = b4
stepIndex-view (pos 5) = b5
stepIndex-view (pos 6) = b6
stepIndex-view (pos (7+ n)) = stepIndex-view (pos n)
stepIndex-view (negsuc 0) = b6
stepIndex-view (negsuc 1) = b5
stepIndex-view (negsuc 2) = b4
stepIndex-view (negsuc 3) = b3
stepIndex-view (negsuc 4) = b2
stepIndex-view (negsuc 5) = b1
stepIndex-view (negsuc 6) = b0
stepIndex-view (negsuc (7+ n)) = stepIndex-view (negsuc n)

private
  -- The tone of a degree of the scale at an offset is the sound twelve sharps
  -- per degree further on.
  tone-even
    : (offset : Integer) {index : Integer} → Below7 index
    → tone (evenScale offset) index ≡ sound (12 * index + offset)
  tone-even offset b0 = cong sound (sym (addInteger-idˡ offset))
  tone-even offset b1 = refl
  tone-even offset b2 = refl
  tone-even offset b3 = refl
  tone-even offset b4 = refl
  tone-even offset b5 = refl
  tone-even offset b6 = refl

  octaves-out
    : (octave index offset : Integer)
    → 7 * (12 * octave) + (12 * index + offset) ≡ 12 * (7 * octave + index) + offset
  octaves-out octave index offset =
    trans (sym (addInteger-assoc (7 * (12 * octave)) (12 * index) offset))
      (cong (_+ offset)
        (trans
          (cong (_+ 12 * index)
            (trans (sym (mulInteger-assoc 7 12 octave)) (mulInteger-assoc 12 7 octave)))
          (sym (mulInteger-distributeˡ-addInteger 12 (7 * octave) index))))

-- Reading a scale off the line is the scale's own readout: step n of the
-- scale at an offset sounds at twelve sharps per step from that offset.
evenScale-reads
  : (offset step : Integer)
  → realise (evenScale offset) step ≡ sound (12 * step + offset)
evenScale-reads offset step =
  trans
    (cong (12 * stepOctave step +_) (tone-even offset (stepIndex-view step)))
    (trans (sym (sound-semitones (12 * stepOctave step) (12 * stepIndex step + offset)))
      (cong sound
        (trans (octaves-out (stepOctave step) (stepIndex step) offset)
          (cong (λ here → 12 * here + offset) (steps-rebuild step)))))

-- The major scale is the scale at offset 5.
major-is-even : evenScale majorOffset ≡ major
major-is-even = refl

-- Twelve sharps are one step: the scale twelve sharps on is the same scale
-- begun one degree later.
twelve-sharps
  : (offset step : Integer)
  → realise (evenScale (12 + offset)) step ≡ realise (evenScale offset) (1 + step)
twelve-sharps offset step =
  trans (evenScale-reads (12 + offset) step)
    (trans
      (cong sound
        (trans (sym (addInteger-assoc (12 * step) 12 offset))
          (cong (_+ offset)
            (trans (addInteger-comm (12 * step) 12)
              (sym (mulInteger-distributeˡ-addInteger 12 1 step))))))
      (sym (evenScale-reads offset (1 + step))))

-- Seven sharps are a semitone: the scale seven sharps on is the same mode a
-- semitone higher.
seven-sharps
  : (offset step : Integer)
  → realise (evenScale (7 + offset)) step ≡ 1 + realise (evenScale offset) step
seven-sharps offset step =
  trans (evenScale-reads (7 + offset) step)
    (trans
      (cong sound
        (trans (sym (addInteger-assoc (12 * step) 7 offset))
          (trans (cong (_+ offset) (addInteger-comm (12 * step) 7))
            (addInteger-assoc 7 (12 * step) offset))))
      (trans (sound-semitones 1 (12 * step + offset))
        (cong (1 +_) (sym (evenScale-reads offset step)))))

-- The mode on a degree is the scale at `modeOffset`: its notes are the notes
-- of the first scale counted from that degree.
mode-on-degree
  : (offset degree step : Integer)
  → realise (evenScale (modeOffset offset degree)) step
    ≡ intervalSize (evenScale offset) step degree
mode-on-degree offset degree step =
  sym
    (trans
      (cong₂ (λ upper lower → upper - lower)
        (trans (evenScale-reads offset (step + degree)) (cong sound split))
        (evenScale-reads offset degree))
      (trans
        (cong (_- sound start) (sound-semitones (sound start) (12 * step + mode)))
        (trans
          (cong (_- sound start) (addInteger-comm (sound start) (sound (12 * step + mode))))
          (trans (add-sub (sound (12 * step + mode)) (sound start))
            (sym (evenScale-reads mode step))))))
  where
    start = 12 * degree + offset
    mode  = modeOffset offset degree

    split : 12 * (step + degree) + offset ≡ 7 * sound start + (12 * step + mode)
    split =
      trans (cong (_+ offset) (mulInteger-distributeˡ-addInteger 12 step degree))
        (trans (addInteger-assoc (12 * step) (12 * degree) offset)
          (trans (cong (12 * step +_) (sym (steps-rebuild start)))
            (trans (sym (addInteger-assoc (12 * step) (7 * sound start) mode))
              (trans (cong (_+ mode) (addInteger-comm (12 * step) (7 * sound start)))
                (addInteger-assoc (7 * sound start) (12 * step) mode)))))

-- Multiplying every axis of a choice multiplies every label.
label-scale
  : (units : Integer) (choice point : Axes4 Integer)
  → label (scaleAxes units choice) point ≡ units * label choice point
label-scale k (MkAxes4 a b c d) (MkAxes4 w x y z) =
  trans
    (cong₂ _+_
      (cong₂ _+_
        (cong₂ _+_ (mulInteger-assoc k a w) (mulInteger-assoc k b x))
        (mulInteger-assoc k c y))
      (mulInteger-assoc k d z))
    (trans
      (cong (λ here → (here + k * (c * y)) + k * (d * z))
        (sym (mulInteger-distributeˡ-addInteger k (a * w) (b * x))))
      (trans
        (cong (_+ k * (d * z))
          (sym (mulInteger-distributeˡ-addInteger k (a * w + b * x) (c * y))))
        (sym (mulInteger-distributeˡ-addInteger k ((a * w + b * x) + c * y) (d * z)))))

-- The diatonic labelling is the line of sharps with every axis a multiple of
-- twelve.
diatonic-is-signature
  : (offset : Integer) (choice : Axes4 Integer) (base : Integer) (point : Axes4 Integer)
  → diatonicPitchAt (evenScale offset) choice base point
    ≡ signaturePitchAt (scaleAxes 12 choice) offset base point
diatonic-is-signature offset choice base point =
  cong (_+ base)
    (trans (evenScale-reads offset (label choice point))
      (cong (λ here → sound (here + offset)) (sym (label-scale 12 choice point))))

-- The semitone labelling is the line of sharps with every axis a multiple of
-- seven.
semitone-is-signature
  : (choice : Axes4 Integer) (base : Integer) (point : Axes4 Integer)
  → pitchAt choice base point ≡ signaturePitchAt (scaleAxes 7 choice) 0 base point
semitone-is-signature choice base point =
  sym
    (cong (_+ base)
      (trans (cong (λ here → sound (here + 0)) (label-scale 7 choice point))
        (trans (sound-semitones (label choice point) 0)
          (addInteger-idʳ (label choice point)))))

-- A tile of the line of sharps, as semitones above its first corner.
signatureChord : Axes4 Integer → Integer → Axis → Axis → List Integer
signatureChord choice position first second =
  intervalsAbove (map sound (tileChord choice position first second zeroAxes))

-- Between the two: thirds that stay in the scale (24) and fifths that are
-- always perfect (49).  Read from each degree of the major scale, the tile is
-- a major or a minor seventh chord and never a dominant or half-diminished
-- one.  The semitone labelling gives one type and the diatonic one four.
perfect-fifth-chords
  : map (λ position → signatureChord (MkAxes4 73 49 24 0) position AxisC AxisB)
      (5 ∷ 17 ∷ 29 ∷ 41 ∷ 53 ∷ 65 ∷ 77 ∷ [])
    ≡ (0 ∷ 4 ∷ 7 ∷ 11 ∷ [])
    ∷ (0 ∷ 3 ∷ 7 ∷ 10 ∷ [])
    ∷ (0 ∷ 3 ∷ 7 ∷ 10 ∷ [])
    ∷ (0 ∷ 4 ∷ 7 ∷ 11 ∷ [])
    ∷ (0 ∷ 4 ∷ 7 ∷ 11 ∷ [])
    ∷ (0 ∷ 3 ∷ 7 ∷ 10 ∷ [])
    ∷ (0 ∷ 3 ∷ 7 ∷ 10 ∷ [])
    ∷ []
perfect-fifth-chords = refl

-- An axis of three flats is the parallel minor.  The tile across it and a
-- third, on the tonic of the major scale, holds the major and the minor third
-- on one root.
mixture-tile : signatureChord (MkAxes4 0 0 24 (negsuc 2)) 5 AxisC AxisD ≡ 0 ∷ 4 ∷ 0 ∷ 3 ∷ []
mixture-tile = refl
