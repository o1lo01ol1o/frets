{-# OPTIONS --erasure #-}

-- Chords at the corners of the four-axis tilings.
--
-- A corner holds four voices, and an axis is a voice-leading move: how far
-- each voice goes when the corner is crossed along it.  The four numbers of a
-- lattice map, read before as powers of primes (Tonnetz.Tuning), are read
-- here as the four voices.  An edge is then one voice-leading move, and a
-- tile is four chords joined by two moves made in either order.
--
-- The voices are counted in steps of a scale or in semitones; `inScale` reads
-- steps as pitches.
module Tonnetz.Voices where

open import Haskell.Prelude

open import Tonnetz.Diatonic using (Heptatonic; realise)
open import Tonnetz.Lattice
open import Tonnetz.Walk using (LatticeMap; applyMap; identityMap)

-- The chord at a corner: the chord at the start, with every voice moved as
-- the walk to the corner says.
chordAt : LatticeMap → Axes4 Integer → Axes4 Integer → Axes4 Integer
chordAt leading start point = addAxes (applyMap leading point) start
{-# COMPILE AGDA2HS chordAt #-}

-- Each axis moves one voice by one step and leaves the others.
oneVoiceEach : LatticeMap
oneVoiceEach = identityMap
{-# COMPILE AGDA2HS oneVoiceEach #-}

-- The four voices as a list.
voices : Axes4 Integer → List Integer
voices (MkAxes4 a b c d) = a ∷ b ∷ c ∷ d ∷ []
{-# COMPILE AGDA2HS voices #-}

-- Voices counted in steps of a scale, as pitches above a tonic.
inScale : Heptatonic → Integer → Axes4 Integer → Axes4 Integer
inScale scale tonic (MkAxes4 a b c d) =
  MkAxes4
    (tonic + realise scale a)
    (tonic + realise scale b)
    (tonic + realise scale c)
    (tonic + realise scale d)
{-# COMPILE AGDA2HS inScale #-}
