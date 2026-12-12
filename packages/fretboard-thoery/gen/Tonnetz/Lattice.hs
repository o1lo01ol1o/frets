module Tonnetz.Lattice where

data Axes4 a = MkAxes4
  { axisA :: a,
    axisB :: a,
    axisC :: a,
    axisD :: a
  }
  deriving (Eq, Ord, Show)

zeroAxes :: Axes4 Integer
zeroAxes = MkAxes4 0 0 0 0

addAxes :: Axes4 Integer -> Axes4 Integer -> Axes4 Integer
addAxes d p =
  MkAxes4
    (axisA d + axisA p)
    (axisB d + axisB p)
    (axisC d + axisC p)
    (axisD d + axisD p)

label :: Axes4 Integer -> Axes4 Integer -> Integer
label choice point =
  axisA choice * axisA point
    + axisB choice * axisB point
    + axisC choice * axisC point
    + axisD choice * axisD point
