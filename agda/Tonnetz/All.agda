{-# OPTIONS --erasure #-}
-- Typecheck root.  `agda-check` loads this module and fails if any module
-- under agda/ is missing from the imports below.
module Tonnetz.All where

import Tonnetz.Action
import Tonnetz.Agda2HsSmoke
import Tonnetz.Diatonic
import Tonnetz.Extract
import Tonnetz.History
import Tonnetz.Indexed
import Tonnetz.Inflation
import Tonnetz.KeyPath
import Tonnetz.Lattice
import Tonnetz.Lens
import Tonnetz.Patch
import Tonnetz.PKNet
import Tonnetz.Presented
import Tonnetz.Prim.Octaves
import Tonnetz.Prim.Steps
import Tonnetz.Proof.Arith
import Tonnetz.Proof.Diatonic
import Tonnetz.Proof.Inflation
import Tonnetz.Proof.KeyPath
import Tonnetz.Proof.Lattice
import Tonnetz.Proof.Octaves
import Tonnetz.Proof.Presented
import Tonnetz.Proof.PitchClass
import Tonnetz.Proof.Readout
import Tonnetz.Proof.Register
import Tonnetz.Proof.Sevenths
import Tonnetz.Proof.Signature
import Tonnetz.Proof.Smoke
import Tonnetz.Proof.Steps
import Tonnetz.Proof.Tiling
import Tonnetz.Proof.Triads
import Tonnetz.Proof.Tuning
import Tonnetz.Proof.Voices
import Tonnetz.Proof.Walk
import Tonnetz.Register
import Tonnetz.Sevenths
import Tonnetz.Signature
import Tonnetz.Sorted
import Tonnetz.Tiling
import Tonnetz.Triads
import Tonnetz.Tuning
import Tonnetz.Voices
import Tonnetz.Walk
