{-# OPTIONS --erasure #-}
-- One line for mode, key, scale step and semitone.
--
-- Count positions in sharps.  One unit adds a sharp to the signature and
-- leaves the written note alone; seven units raise the note a semitone; twelve
-- units move it one step up its scale.  The pitch at a position is the
-- position divided by seven, rounded down (`sound`), which is the formula for
-- maximally even scales.
--
-- A lattice labelled in these units covers the labellings the instrument
-- already has and everything between them: an axis whose size is a multiple of
-- 12 stays in the scale, one whose size is a multiple of 7 transposes exactly,
-- and any other size changes the signature as it moves.
--
-- Extracted to Haskell.  Tonnetz.Proof.Signature proves the claims above.
module Tonnetz.Signature where

open import Haskell.Prelude

open import Tonnetz.Diatonic
open import Tonnetz.Lattice
open import Tonnetz.Prim.Steps using (stepOctave; stepIndex)

-- The pitch at a position counted in sharps.
sound : Integer → Integer
sound position = stepOctave position

{-# COMPILE AGDA2HS sound #-}

-- The seven-note scale that starts at a position: every twelfth position
-- from there.  Offsets 0 to 6 are the seven modes on one tonic, from Locrian
-- (0) to Lydian (6); the major scale is 5.
evenScale : Integer → Heptatonic
evenScale offset =
  MkHeptatonic
    (sound offset)
    (sound (12 + offset))
    (sound (24 + offset))
    (sound (36 + offset))
    (sound (48 + offset))
    (sound (60 + offset))
    (sound (72 + offset))

{-# COMPILE AGDA2HS evenScale #-}

-- The offset of the major scale.
majorOffset : Integer
majorOffset = 5

{-# COMPILE AGDA2HS majorOffset #-}

-- A number of scale steps, and a number of semitones, in sharps.
stepsInSharps : Integer → Integer
stepsInSharps steps = 12 * steps

{-# COMPILE AGDA2HS stepsInSharps #-}

semitonesInSharps : Integer → Integer
semitonesInSharps semitones = 7 * semitones

{-# COMPILE AGDA2HS semitonesInSharps #-}

-- The offset of the mode that starts on a degree of the scale at an offset,
-- on the same tonic.  From the major scale (5): Dorian is 3, Phrygian 1,
-- Lydian 6, Mixolydian 4, Aeolian 2, Locrian 0.
modeOffset : Integer → Integer → Integer
modeOffset offset degree = stepIndex (12 * degree + offset)

{-# COMPILE AGDA2HS modeOffset #-}

-- A choice with every axis multiplied by a number of units: 12 to read a
-- choice given in scale steps, 7 to read one given in semitones.
scaleAxes : Integer → Axes4 Integer → Axes4 Integer
scaleAxes units choice =
  MkAxes4
    (units * axisA choice)
    (units * axisB choice)
    (units * axisC choice)
    (units * axisD choice)

{-# COMPILE AGDA2HS scaleAxes #-}

-- The position of a lattice point: its label in sharps, from an offset.
signatureAt : Axes4 Integer → Integer → Axes4 Integer → Integer
signatureAt choice offset point = label choice point + offset

{-# COMPILE AGDA2HS signatureAt #-}

-- The pitch at a lattice point labelled in sharps, above a base pitch.
signaturePitchAt : Axes4 Integer → Integer → Integer → Axes4 Integer → Integer
signaturePitchAt choice offset base point = sound (signatureAt choice offset point) + base

{-# COMPILE AGDA2HS signaturePitchAt #-}
