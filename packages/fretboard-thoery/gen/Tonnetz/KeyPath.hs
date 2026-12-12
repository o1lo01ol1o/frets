module Tonnetz.KeyPath where

import Tonnetz.Diatonic (Heptatonic, intervalSize, realise)

data KeyState = MkKeyState {anchor :: Integer, tonic :: Integer}

initialKey :: Integer -> KeyState
initialKey base = MkKeyState 0 base

stepInKey :: KeyState -> Integer -> Integer
stepInKey state tile = tile - anchor state

pitchInKey :: Heptatonic -> KeyState -> Integer -> Integer
pitchInKey scale state tile =
  realise scale (stepInKey state tile) + tonic state

tonicise :: Heptatonic -> Integer -> KeyState -> KeyState
tonicise scale steps state =
  MkKeyState
    (steps + anchor state)
    (intervalSize scale steps 0 + tonic state)

toniciseAt :: Heptatonic -> Integer -> KeyState -> KeyState
toniciseAt scale tile state =
  tonicise scale (stepInKey state tile) state

tonicisePath :: Heptatonic -> [Integer] -> KeyState -> KeyState
tonicisePath _ [] state = state
tonicisePath scale (steps : rest) state =
  tonicisePath scale rest (tonicise scale steps state)

keyShift :: Heptatonic -> [Integer] -> Integer
keyShift _ [] = 0
keyShift scale (steps : rest) =
  keyShift scale rest + intervalSize scale steps 0

travelled :: [Integer] -> Integer
travelled [] = 0
travelled (steps : rest) = travelled rest + steps
