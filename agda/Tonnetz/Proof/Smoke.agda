{-# OPTIONS --erasure #-}
-- Toolchain smoke test for the proof side: agda-categories, the standard
-- library and an extracted module resolve together, and a closed fact about
-- extracted code checks by computation.
module Tonnetz.Proof.Smoke where

open import Haskell.Prelude
open import Level using (0ℓ)
open import Categories.Category.Core using (Category)
open import Categories.Category.Instance.Sets using (Sets)

open import Tonnetz.Agda2HsSmoke

smokeLabelIsEleven : smokeLabel ≡ 11
smokeLabelIsEleven = refl

setsIsACategory : Category _ _ _
setsIsACategory = Sets 0ℓ
