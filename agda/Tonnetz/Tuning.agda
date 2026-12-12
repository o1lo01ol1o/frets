{-# OPTIONS --erasure #-}
-- Pure tuning.
--
-- A pure interval is a ratio of whole numbers.  With no prime above 7 it is a
-- product of powers of 2, 3, 5 and 7, and the four powers are its coordinates
-- in a four-axis lattice: the fifth, 3:2, is one power of 3 and minus one
-- power of 2.  Stacking two intervals adds their coordinates.
--
-- A choice in pure tuning gives each axis of the tiling a pure interval, so it
-- is a map of lattices (Tonnetz.Walk), and the interval at a point is where
-- the map sends it.  Twelve-tone equal temperament is a labelling of the
-- lattice of pure intervals: 12 semitones for the 2, 19 for the 3, 28 for the
-- 5 and 34 for the 7.  The intervals it labels 0 are the commas.
--
-- Extracted to Haskell.  Tonnetz.Proof.Tuning proves that every pure interval
-- is a number of semitones and three commas in exactly one way, and that
-- tempering a pure choice gives a semitone choice.
module Tonnetz.Tuning where

open import Haskell.Prelude

open import Tonnetz.Lattice
open import Tonnetz.Register using (foldOctaves)
open import Tonnetz.Walk

-- The semitones equal temperament gives to 2, 3, 5 and 7.
equalSteps : Axes4 Integer
equalSteps = MkAxes4 12 19 28 34

{-# COMPILE AGDA2HS equalSteps #-}

-- The semitones a pure interval becomes in equal temperament.
temper : Axes4 Integer → Integer
temper interval = label equalSteps interval

{-# COMPILE AGDA2HS temper #-}

-- 2:1.
octave : Axes4 Integer
octave = MkAxes4 1 0 0 0

{-# COMPILE AGDA2HS octave #-}

-- 3:2.
fifth : Axes4 Integer
fifth = MkAxes4 (-1) 1 0 0

{-# COMPILE AGDA2HS fifth #-}

-- 5:4.
majorThird : Axes4 Integer
majorThird = MkAxes4 (-2) 0 1 0

{-# COMPILE AGDA2HS majorThird #-}

-- 6:5, a fifth less a major third.
minorThird : Axes4 Integer
minorThird = MkAxes4 1 1 (-1) 0

{-# COMPILE AGDA2HS minorThird #-}

-- 7:4, the seventh of the harmonic series.
harmonicSeventh : Axes4 Integer
harmonicSeventh = MkAxes4 (-2) 0 0 1

{-# COMPILE AGDA2HS harmonicSeventh #-}

-- 15:8, a fifth and a major third.
majorSeventh : Axes4 Integer
majorSeventh = MkAxes4 (-3) 1 1 0

{-# COMPILE AGDA2HS majorSeventh #-}

-- 16:15, the semitone between a major third and a fourth.
semitone : Axes4 Integer
semitone = MkAxes4 4 (-1) (-1) 0

{-# COMPILE AGDA2HS semitone #-}

-- 81:80, four fifths against a major third and two octaves.
syntonicComma : Axes4 Integer
syntonicComma = MkAxes4 (-4) 4 (-1) 0

{-# COMPILE AGDA2HS syntonicComma #-}

-- 128:125, an octave against three major thirds.
diesis : Axes4 Integer
diesis = MkAxes4 7 0 (-3) 0

{-# COMPILE AGDA2HS diesis #-}

-- 64:63, two fourths against a harmonic seventh.
septimalComma : Axes4 Integer
septimalComma = MkAxes4 6 (-2) 0 (-1)

{-# COMPILE AGDA2HS septimalComma #-}

-- A number of semitones and of each comma, as the pure interval they stack
-- up to.
fromCommas : LatticeMap
fromCommas = MkLatticeMap semitone syntonicComma diesis septimalComma

{-# COMPILE AGDA2HS fromCommas #-}

-- The other way: 2, 3, 5 and 7 as semitones and commas.
toCommas : LatticeMap
toCommas =
  MkLatticeMap
    (MkAxes4 12 3 (-5) 0)
    (MkAxes4 19 5 (-8) 0)
    (MkAxes4 28 7 (-12) 0)
    (MkAxes4 34 8 (-14) (-1))

{-# COMPILE AGDA2HS toCommas #-}

-- A pure interval as its semitones, then its syntonic commas, dieses and
-- septimal commas.
commasOf : Axes4 Integer → Axes4 Integer
commasOf interval = applyMap toCommas interval

{-# COMPILE AGDA2HS commasOf #-}

-- The pure interval at a point of the tiling's lattice.
intervalAt : LatticeMap → Axes4 Integer → Axes4 Integer
intervalAt choice point = applyMap choice point

{-# COMPILE AGDA2HS intervalAt #-}

-- The semitone choice a pure choice becomes in equal temperament.
temperChoice : LatticeMap → Axes4 Integer
temperChoice choice = pullChoice choice equalSteps

{-# COMPILE AGDA2HS temperChoice #-}

-- The stack of thirds in pure tuning: a harmonic seventh, a fifth, a major
-- third and an octave.
pureTetrads : LatticeMap
pureTetrads = MkLatticeMap harmonicSeventh fifth majorThird octave

{-# COMPILE AGDA2HS pureTetrads #-}

-- A pure interval moved by whole octaves.
shiftOctaves : Integer → Axes4 Integer → Axes4 Integer
shiftOctaves octaves interval = addAxes (MkAxes4 octaves 0 0 0) interval

{-# COMPILE AGDA2HS shiftOctaves #-}

-- A pure pitch kept in the piano's range.  It is given with a note, the
-- equal-tempered note it sounds nearest to, and moves by the octaves that
-- folding moves that note.
foldInterval : Integer → Axes4 Integer → Axes4 Integer
foldInterval note interval = shiftOctaves (foldOctaves note) interval

{-# COMPILE AGDA2HS foldInterval #-}
