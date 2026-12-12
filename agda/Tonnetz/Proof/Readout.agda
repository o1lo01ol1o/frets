{-# OPTIONS --erasure #-}
-- The diatonic readout as a PK-net in the paper's strict sense.
--
-- Tonnetz.Proof.Diatonic shows there is no PK-net when a move is only a
-- number of steps: no single transposition goes with "up a third".  The cause
-- is that such a move does not know where it starts.  Let a move know its
-- starting step and the obstruction disappears:
--
--   * the semitones a move spans, given where it starts, compose correctly
--     (`sizeFunctor`), so they are a choice in the sense of Definition 1;
--   * the readout is natural for that choice (`readoutNet`).
--
-- This also answers how the readout sits in the relational framework of the
-- paper.  A functor that is faithful, as `sizeFunctor` is, corresponds by the
-- paper's annex to a lax functor to relations.  Here that lax functor sends a
-- number of semitones to the relation "is that many semitones above, within
-- the scale" (`Above`), and it composes in the paper's direction
-- (`above-then`): chromatic transpositions act on the notes of a scale, but
-- only partly.  The opposite inclusion met earlier came from asking the
-- question the other way round, sending a number of steps to all the sizes it
-- can have.
module Tonnetz.Proof.Readout where

open import Haskell.Prelude hiding (Functor)
open import Haskell.Law.Num.Integer
  using (addInteger-assoc; addInteger-idˡ; n-n≡0-Integer)
open import Level using (0ℓ)
open import Data.Unit using (tt) renaming (⊤ to Unit)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong; cong₂)

open import Categories.Category.Instance.Sets using (Sets)
open import Categories.Functor using (Functor)
open import Categories.Functor.Properties using (Faithful)
open import Categories.NaturalTransformation using (ntHelper)

open import Tonnetz.Action using (Action; asCategory; actionContext)
open import Tonnetz.Diatonic
open import Tonnetz.History using (Leads; reached; historyForm)
open import Tonnetz.Indexed using (IndexedForm)
open import Tonnetz.PKNet using (Form; PKNet)
open import Tonnetz.Proof.Arith using (add-sub; sub-cancel; sub-sub)
open import Tonnetz.Proof.Lattice using (transpositions; pitches)

open Leads

-- Scale steps, moved by whole numbers of steps.
steps : Action transpositions
steps = pitches

-- A move of no steps spans no semitones.
intervalSize-zero
  : (scale : Heptatonic) (from : Integer) → intervalSize scale 0 from ≡ 0
intervalSize-zero scale from =
  trans (cong (λ here → realise scale here - realise scale from) (addInteger-idˡ from))
    (n-n≡0-Integer (realise scale from))

-- Two moves in a row span the sum of what each spans from where it starts.
intervalSize-then
  : (scale : Heptatonic) (second first from : Integer)
  → intervalSize scale (second + first) from
    ≡ intervalSize scale second (first + from) + intervalSize scale first from
intervalSize-then scale second first from =
  trans
    (cong (λ here → realise scale here - realise scale from)
      (addInteger-assoc second first from))
    (sym
      (sub-sub (realise scale (second + (first + from)))
        (realise scale (first + from)) (realise scale from)))

-- The choice: each move between steps performs the transposition it spans.
sizeFunctor : Heptatonic → Functor (reached steps) (asCategory transpositions)
sizeFunctor scale = record
  { F₀           = λ _ → _
  ; F₁           = λ {from} move → intervalSize scale (by move) from
  ; identity     = λ {from} → intervalSize-zero scale from
  ; homomorphism = λ {from} {_} {_} {first} {second} →
      trans (intervalSize-then scale (by second) (by first) from)
        (cong (λ here → intervalSize scale (by second) here + intervalSize scale (by first) from)
          (arrives first))
  ; F-resp-≈     = λ {from} same → cong (λ move → intervalSize scale move from) same
  }

-- Only one move leads from one step to another, so the choice loses nothing.
sizeFaithful : (scale : Heptatonic) → Faithful (sizeFunctor scale)
sizeFaithful scale {from} {x = f} {y = g} _ =
  trans (sym (add-sub (by f) from))
    (trans (cong (_- from) (trans (arrives f) (sym (arrives g))))
      (add-sub (by g) from))

-- One voice that is on some step.
voice : Form (Sets 0ℓ) 0ℓ 0ℓ 0ℓ
voice = IndexedForm.form (historyForm steps Unit)

-- The readout is a PK-net: move and then read the pitch, or read the pitch
-- and then transpose by what the move spans.
readoutNet : Heptatonic → Integer → PKNet voice (actionContext pitches)
readoutNet scale base = record
  { choice = sizeFunctor scale
  ; lens   = ntHelper record
    { η       = λ step _ → realise scale step + base
    ; commute = λ {from} move _ →
        trans (cong (λ here → realise scale here + base) (sym (arrives move)))
          (trans
            (cong (_+ base)
              (sym (sub-cancel (realise scale (by move + from)) (realise scale from))))
            (addInteger-assoc (intervalSize scale (by move) from) (realise scale from) base))
    }
  }

-- "The step `to` is `semitones` above the step `from`."  Not every number of
-- semitones leads somewhere: the relation is partial.
record Above (scale : Heptatonic) (semitones from to : Integer) : Set where
  field
    move  : Integer
    lands : move + from ≡ to
    spans : intervalSize scale move from ≡ semitones

above-nothing : (scale : Heptatonic) (from : Integer) → Above scale 0 from from
above-nothing scale from = record
  { move = 0 ; lands = addInteger-idˡ from ; spans = intervalSize-zero scale from }

-- Relations compose in the direction of the paper's Definition 8: related by
-- s and then by t implies related by t + s.  The converse fails, because the
-- step in between need not exist: D is two semitones above C in C major and
-- nothing is one semitone above C.  (The failure is not proved here.)
above-then
  : (scale : Heptatonic) {s t from via to : Integer}
  → Above scale s from via → Above scale t via to → Above scale (t + s) from to
above-then scale {from = from} first second = record
  { move  = Above.move second + Above.move first
  ; lands =
      trans (addInteger-assoc (Above.move second) (Above.move first) from)
        (trans (cong (Above.move second +_) (Above.lands first)) (Above.lands second))
  ; spans =
      trans (intervalSize-then scale (Above.move second) (Above.move first) from)
        (cong₂ _+_
          (trans (cong (intervalSize scale (Above.move second)) (Above.lands first))
            (Above.spans second))
          (Above.spans first))
  }
