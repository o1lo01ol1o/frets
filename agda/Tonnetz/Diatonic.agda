{-# OPTIONS --erasure #-}
-- A diatonic musical space: positions counted in scale steps, and the readout
-- that turns a step into a pitch.
--
-- Labelling the lattice in steps uses the same functions as labelling it in
-- semitones (Tonnetz.Lattice, Tonnetz.Tiling); only the choice differs, a
-- third being 2 steps and a fifth 4.  What is new is `realise`, which is not a
-- transposition-preserving map: the same number of steps spans a different
-- number of semitones depending on where it starts.
--
-- Extracted to Haskell.  Tonnetz.Proof.Diatonic proves what `realise` does and
-- does not preserve.
module Tonnetz.Diatonic where

open import Haskell.Prelude

open import Tonnetz.Lattice
open import Tonnetz.Prim.Steps using (stepOctave; stepIndex)
open import Tonnetz.Tiling

-- A seven-note scale: the semitones of each degree above the tonic.
record Heptatonic : Type where
  no-eta-equality; pattern
  constructor MkHeptatonic
  field
    degree1 : Integer
    degree2 : Integer
    degree3 : Integer
    degree4 : Integer
    degree5 : Integer
    degree6 : Integer
    degree7 : Integer

open Heptatonic public

{-# COMPILE AGDA2HS Heptatonic #-}

major : Heptatonic
major = MkHeptatonic 0 2 4 5 7 9 11

{-# COMPILE AGDA2HS major #-}

-- The tetrad choice in steps: a seventh, a fifth, a third and a unison.
tetradSteps : Axes4 Integer
tetradSteps = MkAxes4 6 4 2 0

{-# COMPILE AGDA2HS tetradSteps #-}

-- The tone at a degree index from 0 to 6.
tone : Heptatonic → Integer → Integer
tone scale index =
  if index == 0 then degree1 scale
  else if index == 1 then degree2 scale
  else if index == 2 then degree3 scale
  else if index == 3 then degree4 scale
  else if index == 4 then degree5 scale
  else if index == 5 then degree6 scale
  else degree7 scale

{-# COMPILE AGDA2HS tone #-}

-- The pitch of a step: twelve semitones for each whole octave, plus the tone
-- of the degree it falls on.
realise : Heptatonic → Integer → Integer
realise scale step = 12 * stepOctave step + tone scale (stepIndex step)

{-# COMPILE AGDA2HS realise #-}

-- The pitch at a lattice point labelled in steps: the readout of its step
-- label, above a base pitch.  The origin sounds the base pitch plus the tonic.
diatonicPitchAt : Heptatonic → Axes4 Integer → Integer → Axes4 Integer → Integer
diatonicPitchAt scale choice base point = realise scale (label choice point) + base

{-# COMPILE AGDA2HS diatonicPitchAt #-}

-- The semitones spanned by a number of steps starting from a given step.
intervalSize : Heptatonic → Integer → Integer → Integer
intervalSize scale steps from = realise scale (steps + from) - realise scale from

{-# COMPILE AGDA2HS intervalSize #-}

-- The semitones spanned by a number of steps from each of the seven degrees.
-- A row with one repeated value is an interval the readout preserves.
intervalSizes : Heptatonic → Integer → List Integer
intervalSizes scale steps =
  map (intervalSize scale steps) (0 ∷ 1 ∷ 2 ∷ 3 ∷ 4 ∷ 5 ∷ 6 ∷ [])

{-# COMPILE AGDA2HS intervalSizes #-}

-- The chord of a tile labelled in steps, read out as pitches.
diatonicTileChord
  : Heptatonic → Axes4 Integer → Integer → Axis → Axis → Axes4 Integer → List Integer
diatonicTileChord scale choice base first second point =
  map (realise scale) (tileChord choice base first second point)

{-# COMPILE AGDA2HS diatonicTileChord #-}

-- A chord as semitones above its first note.
intervalsAbove : List Integer → List Integer
intervalsAbove []            = []
intervalsAbove (root ∷ rest) = map (λ note → note - root) (root ∷ rest)

{-# COMPILE AGDA2HS intervalsAbove #-}
