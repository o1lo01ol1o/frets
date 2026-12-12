{-# OPTIONS --erasure #-}
-- What the diatonic readout preserves, and what it does not.
--
-- Labelled in scale steps, the lattice and its tiles are the PK-nets of
-- Tonnetz.Proof.Lattice and Tonnetz.Proof.Tiling with a different choice; no
-- new proof is needed for that.  This module is about `realise`, the map from
-- steps to pitches:
--
--   * it commutes with the octave (`realise-octaves`, packaged as `octaveNet`);
--   * it commutes with no other move, for any assignment of transpositions to
--     steps (`realise-not-natural`);
--   * so one tile shape sounds different chord types at different degrees
--     (`seventh-chords`), which a semitone labelling cannot do
--     (Tonnetz.Proof.Tiling.tileChord-shape).
module Tonnetz.Proof.Diatonic where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer
  using ( addInteger-assoc; addInteger-idˡ; addInteger-idʳ
        ; mulInteger-zeroʳ; mulInteger-distributeˡ-addInteger )
open import Agda.Builtin.Int using (pos; negsuc)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong; cong₂)

open import Tonnetz.Action using (Action; Hom; actionForm; actionContext; equivariantNet)
open import Tonnetz.Diatonic
open import Tonnetz.Lattice
open import Tonnetz.PKNet using (PKNet)
open import Tonnetz.Prim.Steps using (stepOctave; stepIndex)
open import Tonnetz.Proof.Lattice using (transpositions)
open import Tonnetz.Proof.Steps using (stepOctave-shift; stepIndex-shift)
open import Tonnetz.Tiling

-- Seven steps up sounds an octave higher, in any seven-note scale.
realise-octave
  : (scale : Heptatonic) (step : Integer)
  → realise scale (7 + step) ≡ 12 + realise scale step
realise-octave scale step =
  trans
    (cong₂ (λ octave index → 12 * octave + tone scale index)
      (stepOctave-shift step) (stepIndex-shift step))
    (trans
      (cong (_+ tone scale (stepIndex step))
        (mulInteger-distributeˡ-addInteger 12 1 (stepOctave step)))
      (addInteger-assoc 12 (12 * stepOctave step) (tone scale (stepIndex step))))

-- Seven steps down sounds an octave lower.
realise-octave-down
  : (scale : Heptatonic) (step : Integer)
  → realise scale (negsuc 6 + step) ≡ negsuc 11 + realise scale step
realise-octave-down scale step =
  trans (sym (addInteger-idˡ (realise scale below)))
    (trans (addInteger-assoc (negsuc 11) 12 (realise scale below))
      (cong (negsuc 11 +_)
        (trans (sym (realise-octave scale below)) (cong (realise scale) back))))
  where
    below = negsuc 6 + step

    back : 7 + below ≡ step
    back = trans (sym (addInteger-assoc 7 (negsuc 6) step)) (addInteger-idˡ step)

-- Any whole number of octaves.
realise-octaves
  : (scale : Heptatonic) (octaves step : Integer)
  → realise scale (7 * octaves + step) ≡ 12 * octaves + realise scale step
realise-octaves scale (pos zero) step =
  trans (cong (realise scale) (addInteger-idˡ step))
    (sym (addInteger-idˡ (realise scale step)))
realise-octaves scale (pos (suc k)) step =
  trans
    (cong (realise scale)
      (trans (cong (_+ step) (mulInteger-distributeˡ-addInteger 7 1 (pos k)))
        (addInteger-assoc 7 (7 * pos k) step)))
    (trans (realise-octave scale (7 * pos k + step))
      (trans (cong (12 +_) (realise-octaves scale (pos k) step))
        (trans (sym (addInteger-assoc 12 (12 * pos k) (realise scale step)))
          (cong (_+ realise scale step)
            (sym (mulInteger-distributeˡ-addInteger 12 1 (pos k)))))))
realise-octaves scale (negsuc zero) step = realise-octave-down scale step
realise-octaves scale (negsuc (suc k)) step =
  trans
    (cong (realise scale)
      (trans
        (cong (_+ step) (mulInteger-distributeˡ-addInteger 7 (negsuc 0) (negsuc k)))
        (addInteger-assoc (negsuc 6) (7 * negsuc k) step)))
    (trans (realise-octave-down scale (7 * negsuc k + step))
      (trans (cong (negsuc 11 +_) (realise-octaves scale (negsuc k) step))
        (trans (sym (addInteger-assoc (negsuc 11) (12 * negsuc k) (realise scale step)))
          (cong (_+ realise scale step)
            (sym (mulInteger-distributeˡ-addInteger 12 (negsuc 0) (negsuc k)))))))

-- Whole numbers acting by moving a fixed stride at a time: octaves on steps
-- with stride 7, octaves on pitches with stride 12.
strides : Integer → Action transpositions
strides stride = record
  { Points = Integer
  ; act    = λ count x → stride * count + x
  ; act-ε  = λ x → trans (cong (_+ x) (mulInteger-zeroʳ stride)) (addInteger-idˡ x)
  ; act-∙  = λ g f x →
      trans (cong (_+ x) (mulInteger-distributeˡ-addInteger stride g f))
        (addInteger-assoc (stride * g) (stride * f) x)
  }

-- The readout is natural for octaves: steps moved by octaves, labelled by
-- their pitches, form a PK-net over pitches moved by octaves.
octaveNet : Heptatonic → PKNet (actionForm (strides 7)) (actionContext (strides 12))
octaveNet scale =
  equivariantNet
    (record { map = λ octaves → octaves ; map-ε = refl ; map-∙ = λ _ _ → refl })
    (strides 7) (strides 12)
    (realise scale)
    (realise-octaves scale)

-- The readout is natural for nothing finer.  No assignment of a transposition
-- to each number of steps makes it commute with stepping: in the major scale a
-- third from the tonic spans 4 semitones and a third from the second degree
-- spans 3.
realise-not-natural
  : (transpose : Integer → Integer)
  → ((steps from : Integer)
      → realise major (steps + from) ≡ transpose steps + realise major from)
  → ⊥
realise-not-natural transpose natural =
  impossible (trans (natural 2 1) (cong (_+ 2) third))
  where
    third : transpose 2 ≡ 4
    third = trans (sym (addInteger-idʳ (transpose 2))) (sym (natural 2 0))

    impossible : pos 5 ≡ pos 6 → ⊥
    impossible ()

-- How far from natural, interval by interval: the semitones spanned from each
-- degree of the major scale.  Only the octave row is constant.
major-thirds : intervalSizes major 2 ≡ 4 ∷ 3 ∷ 3 ∷ 4 ∷ 4 ∷ 3 ∷ 3 ∷ []
major-thirds = refl

major-fifths : intervalSizes major 4 ≡ 7 ∷ 7 ∷ 7 ∷ 7 ∷ 7 ∷ 7 ∷ 6 ∷ []
major-fifths = refl

major-octaves : intervalSizes major 7 ≡ 12 ∷ 12 ∷ 12 ∷ 12 ∷ 12 ∷ 12 ∷ 12 ∷ []
major-octaves = refl

-- The pitch the instrument plays at a corner of a tile is the readout of the
-- step that `cornerPitch` gives it, above the base pitch.  So the chords the
-- instrument sounds are those of `diatonicTileChord`, moved by the base pitch.
diatonicPitchAt-corner
  : (scale : Heptatonic) (choice : Axes4 Integer) (base : Integer)
    (first second : Axis) (point : Axes4 Integer) (corner : Corner)
  → diatonicPitchAt scale choice base (addAxes (rhombusOffset first second corner) point)
    ≡ realise scale (cornerPitch choice 0 first second point corner) + base
diatonicPitchAt-corner scale choice base first second point corner =
  cong (λ step → realise scale step + base)
    (sym (addInteger-idʳ (label choice (addAxes (rhombusOffset first second corner) point))))

-- The tile on the third and fifth axes, labelled in steps and based on a
-- degree of the major scale, as semitones above its base: root, third, fifth,
-- seventh.
seventhChordOn : Integer → List Integer
seventhChordOn degree =
  intervalsAbove (diatonicTileChord major tetradSteps degree AxisC AxisB zeroAxes)

-- One tile shape, four chord types: major seventh on I and IV, minor seventh
-- on II, III and VI, dominant seventh on V, half-diminished on VII.
seventh-chords
  : map seventhChordOn (0 ∷ 1 ∷ 2 ∷ 3 ∷ 4 ∷ 5 ∷ 6 ∷ [])
    ≡ (0 ∷ 4 ∷ 7 ∷ 11 ∷ [])
    ∷ (0 ∷ 3 ∷ 7 ∷ 10 ∷ [])
    ∷ (0 ∷ 3 ∷ 7 ∷ 10 ∷ [])
    ∷ (0 ∷ 4 ∷ 7 ∷ 11 ∷ [])
    ∷ (0 ∷ 4 ∷ 7 ∷ 10 ∷ [])
    ∷ (0 ∷ 3 ∷ 7 ∷ 10 ∷ [])
    ∷ (0 ∷ 3 ∷ 6 ∷ 10 ∷ [])
    ∷ []
seventh-chords = refl
