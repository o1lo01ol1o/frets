module Tonnetz.Signature where

import Tonnetz.Diatonic (Heptatonic (MkHeptatonic))
import Tonnetz.Lattice (Axes4 (MkAxes4, axisA, axisB, axisC, axisD), label)
import Tonnetz.Prim.Steps (stepIndex, stepOctave)

sound :: Integer -> Integer
sound position = stepOctave position

evenScale :: Integer -> Heptatonic
evenScale offset =
  MkHeptatonic
    (sound offset)
    (sound (12 + offset))
    (sound (24 + offset))
    (sound (36 + offset))
    (sound (48 + offset))
    (sound (60 + offset))
    (sound (72 + offset))

majorOffset :: Integer
majorOffset = 5

stepsInSharps :: Integer -> Integer
stepsInSharps steps = 12 * steps

semitonesInSharps :: Integer -> Integer
semitonesInSharps semitones = 7 * semitones

modeOffset :: Integer -> Integer -> Integer
modeOffset offset degree = stepIndex (12 * degree + offset)

scaleAxes :: Integer -> Axes4 Integer -> Axes4 Integer
scaleAxes units choice =
  MkAxes4
    (units * axisA choice)
    (units * axisB choice)
    (units * axisC choice)
    (units * axisD choice)

signatureAt :: Axes4 Integer -> Integer -> Axes4 Integer -> Integer
signatureAt choice offset point = label choice point + offset

signaturePitchAt ::
  Axes4 Integer -> Integer -> Integer -> Axes4 Integer -> Integer
signaturePitchAt choice offset base point =
  sound (signatureAt choice offset point) + base
