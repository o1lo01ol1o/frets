{-# OPTIONS --erasure #-}
-- Extraction root.  agda2hs compiles this module and everything it imports, so
-- a module is extracted exactly when it is imported here.  Extracted modules
-- may depend only on agda2hs-base.
module Tonnetz.Extract where

import Tonnetz.Agda2HsSmoke
import Tonnetz.Diatonic
import Tonnetz.Inflation
import Tonnetz.KeyPath
import Tonnetz.Lattice
import Tonnetz.Register
import Tonnetz.Sevenths
import Tonnetz.Signature
import Tonnetz.Tiling
import Tonnetz.Triads
import Tonnetz.Tuning
import Tonnetz.Walk
