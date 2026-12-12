{-# OPTIONS --erasure #-}
-- Keys that depend on what was played.
--
-- A key says which tile is the tonic and what pitch it sounds.  Tonicising a
-- tile makes it the new tonic without changing its pitch; every other tile is
-- then read from there.  A path is a list of tonicisations, each given as a
-- number of steps from the current tonic.
--
-- Extracted to Haskell.  Tonnetz.Proof.KeyPath proves that the key reached
-- depends on the path and not only on where the path ends.
module Tonnetz.KeyPath where

open import Haskell.Prelude

open import Tonnetz.Diatonic

record KeyState : Type where
  no-eta-equality; pattern
  constructor MkKeyState
  field
    -- The step label of the tile that is the tonic.
    anchor : Integer
    -- The pitch that tile sounds, less the scale's first tone.
    tonic  : Integer

open KeyState public

{-# COMPILE AGDA2HS KeyState #-}

-- The key before anything is played: the tile labelled 0 is the tonic.
initialKey : Integer → KeyState
initialKey base = MkKeyState 0 base

{-# COMPILE AGDA2HS initialKey #-}

-- The number of steps from the tonic to a tile.
stepInKey : KeyState → Integer → Integer
stepInKey state tile = tile - anchor state

{-# COMPILE AGDA2HS stepInKey #-}

-- The pitch a tile sounds in a key.
pitchInKey : Heptatonic → KeyState → Integer → Integer
pitchInKey scale state tile = realise scale (stepInKey state tile) + tonic state

{-# COMPILE AGDA2HS pitchInKey #-}

-- Make the note a number of steps above the tonic the new tonic.
tonicise : Heptatonic → Integer → KeyState → KeyState
tonicise scale steps state =
  MkKeyState (steps + anchor state) (intervalSize scale steps 0 + tonic state)

{-# COMPILE AGDA2HS tonicise #-}

-- Make a tile the new tonic.
toniciseAt : Heptatonic → Integer → KeyState → KeyState
toniciseAt scale tile state = tonicise scale (stepInKey state tile) state

{-# COMPILE AGDA2HS toniciseAt #-}

-- Tonicise along a path, first entry first.
tonicisePath : Heptatonic → List Integer → KeyState → KeyState
tonicisePath _     []             state = state
tonicisePath scale (steps ∷ rest) state = tonicisePath scale rest (tonicise scale steps state)

{-# COMPILE AGDA2HS tonicisePath #-}

-- How far a path moves the tonic's pitch.
keyShift : Heptatonic → List Integer → Integer
keyShift _     []             = 0
keyShift scale (steps ∷ rest) = keyShift scale rest + intervalSize scale steps 0

{-# COMPILE AGDA2HS keyShift #-}

-- How many steps a path moves the tonic across the tiles.
travelled : List Integer → Integer
travelled []             = 0
travelled (steps ∷ rest) = travelled rest + steps

{-# COMPILE AGDA2HS travelled #-}
