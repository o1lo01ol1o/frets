{-# OPTIONS --erasure #-}

-- The four-axis tilings as moves and tiles.
--
-- Their tiles state one thing: any two moves can be made in either order
-- (and a step forth and back is nothing).  Transposing satisfies that for
-- every choice of four intervals (`transposing`), which is the instrument so
-- far.  Any other musical space on these tilings must also have commuting
-- moves; one whose moves do not commute needs tiles that state something
-- else (Tonnetz.Proof.Triads).
module Tonnetz.Proof.Presented where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer using (addInteger-assoc; addInteger-comm)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong)

open import Tonnetz.Lattice
open import Tonnetz.Presented
open import Tonnetz.Proof.Arith using (add-sub; sub-cancel)

data Axis : Set where
  onA onB onC onD : Axis

data Step : Set where
  forth backward : Axis → Step

data RhombTile : Set where
  eitherOrder : Step → Step → RhombTile
  thereAndBack : Axis → RhombTile
  backAndThere : Axis → RhombTile

fourAxes : Presentation
fourAxes = record
  { Move     = Step
  ; Tile     = RhombTile
  ; oneWay   = λ where
      (eitherOrder m n) → m ∷ n ∷ []
      (thereAndBack x)  → forth x ∷ backward x ∷ []
      (backAndThere x)  → backward x ∷ forth x ∷ []
  ; otherWay = λ where
      (eitherOrder m n) → n ∷ m ∷ []
      (thereAndBack x)  → []
      (backAndThere x)  → []
  }

private
  size : Axes4 Integer → Axis → Integer
  size choice onA = axisA choice
  size choice onB = axisB choice
  size choice onC = axisC choice
  size choice onD = axisD choice

  shift : Axes4 Integer → Step → Integer
  shift choice (forth x)    = size choice x
  shift choice (backward x) = negate (size choice x)

-- Four intervals: each move transposes, and transpositions commute.
transposing : Axes4 Integer → Realisation fourAxes
transposing choice = record
  { Place  = Integer
  ; step   = λ m x → x + shift choice m
  ; closes = λ where
      (eitherOrder m n) x →
        trans (addInteger-assoc x (shift choice m) (shift choice n))
          (trans (cong (x +_) (addInteger-comm (shift choice m) (shift choice n)))
            (sym (addInteger-assoc x (shift choice n) (shift choice m))))
      (thereAndBack y) x → add-sub x (size choice y)
      (backAndThere y) x → sub-cancel x (size choice y)
  }
