{-# OPTIONS --erasure #-}
-- Checks on the substitution of Tonnetz.Inflation.
--
--   * Eight eighth-turns move nothing, and inflation commutes with turning
--     and with mirroring.  So a rule written for one tile applies to every
--     turned or mirrored copy of it.
--   * Every tile in a rule, and every tile of the seed, is a closed walk.
--   * Deflating undoes inflating, for each of the three stars.
--   * Inflating acts on choices backwards: playing the inflated tiling with a
--     choice is playing the original with the pulled-back choice.  Each axis
--     gets its own interval plus those of its two neighbours.
--
-- Not proved here: that the small tiles fill the inflated tile without gaps
-- or overlaps.  A Haskell test checks the result against the cut-and-project
-- tiling instead.
module Tonnetz.Proof.Inflation where

open import Haskell.Prelude
open import Agda.Builtin.Int using (negsuc)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong)

open import Tonnetz.Inflation
open import Tonnetz.Lattice
open import Tonnetz.Proof.Walk using (pullChoice-reads)
open import Tonnetz.Walk

eight-turns : composeMap turn4 turn4 ≡ identityMap
eight-turns = refl

mirror-twice : composeMap mirror mirror ≡ identityMap
mirror-twice = refl

-- Mirroring a turn is turning the other way.
mirror-turn : composeMap mirror turn ≡ composeMap turn7 mirror
mirror-turn = refl

inflate-turn : composeMap inflate turn ≡ composeMap turn inflate
inflate-turn = refl

inflate-mirror : composeMap inflate mirror ≡ composeMap mirror inflate
inflate-mirror = refl

-- Inflation is the identity plus a turn each way.
inflate-is-three
  : inflate ≡ MkLatticeMap
      (addAxes (onA identityMap) (addAxes (onA turn) (onA turn7)))
      (addAxes (onB identityMap) (addAxes (onB turn) (onB turn7)))
      (addAxes (onC identityMap) (addAxes (onC turn) (onC turn7)))
      (addAxes (onD identityMap) (addAxes (onD turn) (onD turn7)))
inflate-is-three = refl

-- Deflating undoes inflating, both ways round.  So the levels of the
-- instrument go down as well as up, and going up then down changes nothing.
deflate-inflate : composeMap deflate inflate ≡ identityMap
deflate-inflate = refl

inflate-deflate : composeMap inflate deflate ≡ identityMap
inflate-deflate = refl

-- The same for the other two stars.  Each scale map is built from the turn of
-- its own star and commutes with it.
private
  twice : LatticeMap → LatticeMap
  twice m = composeMap m m

five-turns : composeMap turnFive (twice (twice turnFive)) ≡ identityMap
five-turns = refl

twelve-turns : twice (twice (composeMap turnTwelve (twice turnTwelve))) ≡ identityMap
twelve-turns = refl

inflateFive-turn : composeMap inflateFive turnFive ≡ composeMap turnFive inflateFive
inflateFive-turn = refl

inflateTwelve-turn : composeMap inflateTwelve turnTwelve ≡ composeMap turnTwelve inflateTwelve
inflateTwelve-turn = refl

deflateFive-inflateFive : composeMap deflateFive inflateFive ≡ identityMap
deflateFive-inflateFive = refl

inflateFive-deflateFive : composeMap inflateFive deflateFive ≡ identityMap
inflateFive-deflateFive = refl

deflateTwelve-inflateTwelve : composeMap deflateTwelve inflateTwelve ≡ identityMap
deflateTwelve-inflateTwelve = refl

inflateTwelve-deflateTwelve : composeMap inflateTwelve deflateTwelve ≡ identityMap
inflateTwelve-deflateTwelve = refl

-- Fivefold inflation is the identity plus a turn each way, like the
-- eightfold one.
inflateFive-is-three
  : inflateFive ≡ MkLatticeMap
      (addAxes (onA identityMap) (addAxes (onA turnFive) (onA (twice (twice turnFive)))))
      (addAxes (onB identityMap) (addAxes (onB turnFive) (onB (twice (twice turnFive)))))
      (addAxes (onC identityMap) (addAxes (onC turnFive) (onC (twice (twice turnFive)))))
      (addAxes (onD identityMap) (addAxes (onD turnFive) (onD (twice (twice turnFive)))))
inflateFive-is-three = refl

-- Going down a level and reading is reading with the choice pulled back by
-- deflation; pulling back by inflation afterwards gives the choice again.
deflate-reads
  : (choice point : Axes4 Integer)
  → label choice (applyMap deflate point) ≡ label (pullChoice deflate choice) point
deflate-reads = pullChoice-reads deflate

-- The stack of thirds one level down: 11, 7, 4 and 0 become -4, 8, 3 and -7.
deflated-thirds : pullChoice deflate (MkAxes4 11 7 4 0) ≡ MkAxes4 (negsuc 3) 8 3 (negsuc 6)
deflated-thirds = refl

private
  closes : Tile → Axes4 Integer
  closes tile = walkEnd (tileEdges tile) (tilePlace tile)

rhombus-rule-closes : map closes (children Rhombus) ≡ map tilePlace (children Rhombus)
rhombus-rule-closes = refl

half-rule-closes : map closes (children Half) ≡ map tilePlace (children Half)
half-rule-closes = refl

seed-closes : map closes seed ≡ map tilePlace seed
seed-closes = refl

-- Playing the inflated tiling with a choice is playing the original with the
-- pulled-back choice.
inflate-reads
  : (choice point : Axes4 Integer)
  → label choice (applyMap inflate point) ≡ label (pullChoice inflate choice) point
inflate-reads = pullChoice-reads inflate

-- The stack of thirds in semitones, pulled back: a major seventh, a fifth, a
-- major third and nothing become 18, 22, 11 and -7.
inflated-thirds : pullChoice inflate (MkAxes4 11 7 4 0) ≡ MkAxes4 18 22 11 (negsuc 6)
inflated-thirds = refl
