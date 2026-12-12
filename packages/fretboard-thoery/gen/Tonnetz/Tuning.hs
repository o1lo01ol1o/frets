module Tonnetz.Tuning where

import Tonnetz.Lattice (Axes4 (MkAxes4), addAxes, label)
import Tonnetz.Register (foldOctaves)
import Tonnetz.Walk (LatticeMap (MkLatticeMap), applyMap, pullChoice)

equalSteps :: Axes4 Integer
equalSteps = MkAxes4 12 19 28 34

temper :: Axes4 Integer -> Integer
temper interval = label equalSteps interval

octave :: Axes4 Integer
octave = MkAxes4 1 0 0 0

fifth :: Axes4 Integer
fifth = MkAxes4 (-1) 1 0 0

majorThird :: Axes4 Integer
majorThird = MkAxes4 (-2) 0 1 0

minorThird :: Axes4 Integer
minorThird = MkAxes4 1 1 (-1) 0

harmonicSeventh :: Axes4 Integer
harmonicSeventh = MkAxes4 (-2) 0 0 1

majorSeventh :: Axes4 Integer
majorSeventh = MkAxes4 (-3) 1 1 0

semitone :: Axes4 Integer
semitone = MkAxes4 4 (-1) (-1) 0

syntonicComma :: Axes4 Integer
syntonicComma = MkAxes4 (-4) 4 (-1) 0

diesis :: Axes4 Integer
diesis = MkAxes4 7 0 (-3) 0

septimalComma :: Axes4 Integer
septimalComma = MkAxes4 6 (-2) 0 (-1)

fromCommas :: LatticeMap
fromCommas =
  MkLatticeMap semitone syntonicComma diesis septimalComma

toCommas :: LatticeMap
toCommas =
  MkLatticeMap
    (MkAxes4 12 3 (-5) 0)
    (MkAxes4 19 5 (-8) 0)
    (MkAxes4 28 7 (-12) 0)
    (MkAxes4 34 8 (-14) (-1))

commasOf :: Axes4 Integer -> Axes4 Integer
commasOf interval = applyMap toCommas interval

intervalAt :: LatticeMap -> Axes4 Integer -> Axes4 Integer
intervalAt choice point = applyMap choice point

temperChoice :: LatticeMap -> Axes4 Integer
temperChoice choice = pullChoice choice equalSteps

pureTetrads :: LatticeMap
pureTetrads = MkLatticeMap harmonicSeventh fifth majorThird octave

shiftOctaves :: Integer -> Axes4 Integer -> Axes4 Integer
shiftOctaves octaves interval =
  addAxes (MkAxes4 octaves 0 0 0) interval

foldInterval :: Integer -> Axes4 Integer -> Axes4 Integer
foldInterval note interval =
  shiftOctaves (foldOctaves note) interval
