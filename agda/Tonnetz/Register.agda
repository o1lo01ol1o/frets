{-# OPTIONS --erasure #-}
-- Keeping notes in the piano's range.
--
-- A labelling can give a note far below or above anything an instrument
-- sounds.  Folding moves a note outside the piano's range, A0 to C8 (MIDI 21
-- to 108), by whole octaves into the nearest octave of that range, and leaves
-- every other note alone.
--
-- Extracted to Haskell.  Tonnetz.Proof.Register proves that folding keeps the
-- pitch class, lands in the range, changes nothing already there, and moves a
-- note by the octaves `foldOctaves` counts.
module Tonnetz.Register where

open import Haskell.Prelude

open import Tonnetz.Prim.Octaves using (noteClass; noteOctave)

-- The lowest and highest notes kept as they are.
lowestNote : Integer
lowestNote = 21

{-# COMPILE AGDA2HS lowestNote #-}

highestNote : Integer
highestNote = 108

{-# COMPILE AGDA2HS highestNote #-}

-- A note below the range goes to its lowest octave, 21 to 32.  A note above
-- it goes to its highest octave, 97 to 108.
foldNote : Integer → Integer
foldNote note =
  if note < 21
    then 21 + noteClass (note - 21)
    else (if 108 < note then 97 + noteClass (note - 97) else note)

{-# COMPILE AGDA2HS foldNote #-}

-- The whole octaves folding moves a note by: none inside the range.
foldOctaves : Integer → Integer
foldOctaves note =
  if note < 21
    then negate (noteOctave (note - 21))
    else (if 108 < note then negate (noteOctave (note - 97)) else 0)

{-# COMPILE AGDA2HS foldOctaves #-}
