module Tonnetz.Agda2HsSmoke where

import Tonnetz.Lattice (Axes4 (MkAxes4), label)

smokeChoice :: Axes4 Integer
smokeChoice = MkAxes4 11 7 4 0

smokePoint :: Axes4 Integer
smokePoint = MkAxes4 0 1 1 0

smokeLabel :: Integer
smokeLabel = label smokeChoice smokePoint
