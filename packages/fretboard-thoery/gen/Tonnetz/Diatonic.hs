module Tonnetz.Diatonic where

import Tonnetz.Lattice (Axes4 (MkAxes4), label)
import Tonnetz.Prim.Steps (stepIndex, stepOctave)
import Tonnetz.Tiling (Axis, tileChord)

data Heptatonic = MkHeptatonic
  { degree1 :: Integer,
    degree2 :: Integer,
    degree3 :: Integer,
    degree4 :: Integer,
    degree5 :: Integer,
    degree6 :: Integer,
    degree7 :: Integer
  }

major :: Heptatonic
major = MkHeptatonic 0 2 4 5 7 9 11

tetradSteps :: Axes4 Integer
tetradSteps = MkAxes4 6 4 2 0

tone :: Heptatonic -> Integer -> Integer
tone scale index =
  if index == 0
    then degree1 scale
    else
      if index == 1
        then degree2 scale
        else
          if index == 2
            then degree3 scale
            else
              if index == 3
                then degree4 scale
                else
                  if index == 4
                    then degree5 scale
                    else
                      if index == 5 then degree6 scale else degree7 scale

realise :: Heptatonic -> Integer -> Integer
realise scale step =
  12 * stepOctave step + tone scale (stepIndex step)

diatonicPitchAt ::
  Heptatonic -> Axes4 Integer -> Integer -> Axes4 Integer -> Integer
diatonicPitchAt scale choice base point =
  realise scale (label choice point) + base

intervalSize :: Heptatonic -> Integer -> Integer -> Integer
intervalSize scale steps from =
  realise scale (steps + from) - realise scale from

intervalSizes :: Heptatonic -> Integer -> [Integer]
intervalSizes scale steps =
  map (intervalSize scale steps) [0, 1, 2, 3, 4, 5, 6]

diatonicTileChord ::
  Heptatonic ->
  Axes4 Integer ->
  Integer ->
  Axis ->
  Axis ->
  Axes4 Integer ->
  [Integer]
diatonicTileChord scale choice base first second point =
  map (realise scale) (tileChord choice base first second point)

intervalsAbove :: [Integer] -> [Integer]
intervalsAbove [] = []
intervalsAbove (root : rest) =
  map (\note -> note - root) (root : rest)
