module Tonnetz.Register where

import Tonnetz.Prim.Octaves (noteClass, noteOctave)

lowestNote :: Integer
lowestNote = 21

highestNote :: Integer
highestNote = 108

foldNote :: Integer -> Integer
foldNote note =
  if note < 21
    then 21 + noteClass (note - 21)
    else
      if 108 < note then 97 + noteClass (note - 97) else note

foldOctaves :: Integer -> Integer
foldOctaves note =
  if note < 21
    then negate (noteOctave (note - 21))
    else
      if 108 < note then negate (noteOctave (note - 97)) else 0
