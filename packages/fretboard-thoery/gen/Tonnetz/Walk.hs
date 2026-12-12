module Tonnetz.Walk where

import Tonnetz.Lattice (Axes4 (MkAxes4, axisA, axisB, axisC, axisD), addAxes, label)
import Tonnetz.Signature (scaleAxes, signatureAt, sound)
import Tonnetz.Tiling (pitchAt)

corners :: [Axes4 Integer] -> Axes4 Integer -> [Axes4 Integer]
corners [] _ = []
corners (edge : rest) point =
  point : corners rest (addAxes edge point)

walkEnd :: [Axes4 Integer] -> Axes4 Integer -> Axes4 Integer
walkEnd [] point = point
walkEnd (edge : rest) point = walkEnd rest (addAxes edge point)

negateAxes :: Axes4 Integer -> Axes4 Integer
negateAxes point =
  MkAxes4
    (negate (axisA point))
    (negate (axisB point))
    (negate (axisC point))
    (negate (axisD point))

zonogon :: [Axes4 Integer] -> [Axes4 Integer]
zonogon steps = steps ++ map negateAxes steps

walk :: [Integer] -> Integer -> [Integer]
walk [] _ = []
walk (interval : rest) note = note : walk rest (interval + note)

total :: [Integer] -> Integer
total [] = 0
total (interval : rest) = total rest + interval

walkChord ::
  Axes4 Integer ->
  Integer ->
  [Axes4 Integer] ->
  Axes4 Integer ->
  [Integer]
walkChord choice base edges point =
  map (pitchAt choice base) (corners edges point)

walkChordInSharps ::
  Axes4 Integer ->
  Integer ->
  Integer ->
  [Axes4 Integer] ->
  Axes4 Integer ->
  [Integer]
walkChordInSharps choice offset base edges point =
  map
    (\corner -> sound (signatureAt choice offset corner) + base)
    (corners edges point)

data LatticeMap = MkLatticeMap
  { onA :: Axes4 Integer,
    onB :: Axes4 Integer,
    onC :: Axes4 Integer,
    onD :: Axes4 Integer
  }

applyMap :: LatticeMap -> Axes4 Integer -> Axes4 Integer
applyMap m point =
  addAxes
    (scaleAxes (axisA point) (onA m))
    ( addAxes
        (scaleAxes (axisB point) (onB m))
        ( addAxes
            (scaleAxes (axisC point) (onC m))
            (scaleAxes (axisD point) (onD m))
        )
    )

pullChoice :: LatticeMap -> Axes4 Integer -> Axes4 Integer
pullChoice m choice =
  MkAxes4
    (label choice (onA m))
    (label choice (onB m))
    (label choice (onC m))
    (label choice (onD m))

identityMap :: LatticeMap
identityMap =
  MkLatticeMap
    (MkAxes4 1 0 0 0)
    (MkAxes4 0 1 0 0)
    (MkAxes4 0 0 1 0)
    (MkAxes4 0 0 0 1)

composeMap :: LatticeMap -> LatticeMap -> LatticeMap
composeMap after before =
  MkLatticeMap
    (applyMap after (onA before))
    (applyMap after (onB before))
    (applyMap after (onC before))
    (applyMap after (onD before))
