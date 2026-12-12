{-# OPTIONS --erasure #-}

-- Chords at corners form a PK-net, and an edge is a voice-leading move.
--
--   * `chordNet`: the lattice acting on its points, the voice-leading moves
--     acting on chords of four voices, and the chord at each corner.  It is
--     the pure-tuning net (`Tonnetz.Proof.Tuning.pureNet`) with the four
--     numbers read as voices.
--   * `edge-leads`: crossing an edge moves the voices by that edge's move and
--     nothing else.  `one-voice-moves` is the case where each axis moves one
--     voice.
--   * `tile-of-chords`: the four chords of a tile are the start, the start
--     moved each way, and the start moved both ways.
--   * Worked in C major from C, E, G, B (`from-major-seventh`).
module Tonnetz.Proof.Voices where

open import Haskell.Prelude
open import Relation.Binary.PropositionalEquality using (sym; trans; cong)

open import Tonnetz.Action using (actionForm; actionContext)
open import Tonnetz.Diatonic using (major)
open import Tonnetz.Lattice
open import Tonnetz.PKNet using (PKNet)
open import Tonnetz.Proof.Lattice using (addAxes-assoc; latticePoints)
open import Tonnetz.Proof.Tuning using (pureNet)
open import Tonnetz.Proof.Walk using (applyMap-add; applyMap-identity)
open import Tonnetz.Voices
open import Tonnetz.Walk using (LatticeMap; applyMap)

chordNet
  : (leading : LatticeMap) (start : Axes4 Integer)
  → PKNet (actionForm latticePoints) (actionContext latticePoints)
chordNet = pureNet

edge-leads
  : (leading : LatticeMap) (start move point : Axes4 Integer)
  → chordAt leading start (addAxes move point)
  ≡ addAxes (applyMap leading move) (chordAt leading start point)
edge-leads leading start move point =
  trans (cong (λ here → addAxes here start) (applyMap-add leading move point))
    (addAxes-assoc (applyMap leading move) (applyMap leading point) start)

one-voice-moves
  : (start move point : Axes4 Integer)
  → chordAt oneVoiceEach start (addAxes move point)
  ≡ addAxes move (chordAt oneVoiceEach start point)
one-voice-moves start move point =
  trans (edge-leads oneVoiceEach start move point)
    (cong (λ moved → addAxes moved (chordAt oneVoiceEach start point)) (applyMap-identity move))

tile-of-chords
  : (leading : LatticeMap) (start a b point : Axes4 Integer)
  → chordAt leading start (addAxes a (addAxes b point))
  ≡ addAxes (applyMap leading a) (addAxes (applyMap leading b) (chordAt leading start point))
tile-of-chords leading start a b point =
  trans (edge-leads leading start a (addAxes b point))
    (cong (addAxes (applyMap leading a)) (edge-leads leading start b point))

-- C, E, G, B as steps of C major, and the chords one edge away along each
-- axis: each moves one voice up a step.
from-major-seventh
  : voices (inScale major 60 (chordAt oneVoiceEach (MkAxes4 0 2 4 6) zeroAxes))
      ≡ 60 ∷ 64 ∷ 67 ∷ 71 ∷ []
  × voices (inScale major 60 (chordAt oneVoiceEach (MkAxes4 0 2 4 6) (MkAxes4 1 0 0 0)))
      ≡ 62 ∷ 64 ∷ 67 ∷ 71 ∷ []
  × voices (inScale major 60 (chordAt oneVoiceEach (MkAxes4 0 2 4 6) (MkAxes4 0 1 0 0)))
      ≡ 60 ∷ 65 ∷ 67 ∷ 71 ∷ []
  × voices (inScale major 60 (chordAt oneVoiceEach (MkAxes4 0 2 4 6) (MkAxes4 0 0 0 1)))
      ≡ 60 ∷ 64 ∷ 67 ∷ 72 ∷ []
from-major-seventh = refl , refl , refl , refl
