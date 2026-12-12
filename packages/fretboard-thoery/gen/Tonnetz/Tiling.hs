module Tonnetz.Tiling where

import Tonnetz.Lattice (Axes4 (MkAxes4), addAxes, label, zeroAxes)

data Axis
  = AxisA
  | AxisB
  | AxisC
  | AxisD

unitAxes :: Axis -> Axes4 Integer
unitAxes AxisA = MkAxes4 1 0 0 0
unitAxes AxisB = MkAxes4 0 1 0 0
unitAxes AxisC = MkAxes4 0 0 1 0
unitAxes AxisD = MkAxes4 0 0 0 1

data Corner
  = Near
  | AlongFirst
  | AlongSecond
  | Far

rhombusOffset :: Axis -> Axis -> Corner -> Axes4 Integer
rhombusOffset first second Near = zeroAxes
rhombusOffset first second AlongFirst = unitAxes first
rhombusOffset first second AlongSecond = unitAxes second
rhombusOffset first second Far =
  addAxes (unitAxes first) (unitAxes second)

pitchAt :: Axes4 Integer -> Integer -> Axes4 Integer -> Integer
pitchAt choice base point = label choice point + base

cornerPitch ::
  Axes4 Integer ->
  Integer ->
  Axis ->
  Axis ->
  Axes4 Integer ->
  Corner ->
  Integer
cornerPitch choice base first second point corner =
  pitchAt
    choice
    base
    (addAxes (rhombusOffset first second corner) point)

tileChord ::
  Axes4 Integer ->
  Integer ->
  Axis ->
  Axis ->
  Axes4 Integer ->
  [Integer]
tileChord choice base first second point =
  map
    (cornerPitch choice base first second point)
    [Near, AlongFirst, AlongSecond, Far]
