{-# OPTIONS --erasure #-}
-- Facts about subtracting whole numbers that agda2hs-base does not provide.
module Tonnetz.Proof.Arith where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer
  using ( addInteger-assoc; addInteger-comm; addInteger-idˡ; addInteger-idʳ
        ; n-n≡0-Integer )
open import Relation.Binary.PropositionalEquality using (sym; trans; cong)

negate-cancel : (x : Integer) → negate x + x ≡ 0
negate-cancel x = trans (addInteger-comm (negate x) x) (n-n≡0-Integer x)

add-sub : (a b : Integer) → (a + b) - b ≡ a
add-sub a b =
  trans (addInteger-assoc a b (negate b))
    (trans (cong (a +_) (n-n≡0-Integer b)) (addInteger-idʳ a))

sub-cancel : (a b : Integer) → (a - b) + b ≡ a
sub-cancel a b =
  trans (addInteger-assoc a (negate b) b)
    (trans (cong (a +_) (negate-cancel b)) (addInteger-idʳ a))

sub-add : (a b : Integer) → b + (a - b) ≡ a
sub-add a b =
  trans (sym (addInteger-assoc b a (negate b)))
    (trans (cong (_+ negate b) (addInteger-comm b a)) (add-sub a b))

sub-sub : (a b c : Integer) → (a - b) + (b - c) ≡ a - c
sub-sub a b c =
  trans (addInteger-assoc a (negate b) (b + negate c))
    (cong (a +_)
      (trans (sym (addInteger-assoc (negate b) b (negate c)))
        (trans (cong (_+ negate c) (negate-cancel b)) (addInteger-idˡ (negate c)))))

negate-add : (n a : Integer) → negate (n + a) ≡ negate a + negate n
negate-add n a =
  trans (sym (addInteger-idʳ (negate (n + a))))
    (trans (cong (negate (n + a) +_) (sym inverse))
      (trans (sym (addInteger-assoc (negate (n + a)) (n + a) (negate a + negate n)))
        (trans (cong (_+ (negate a + negate n)) (negate-cancel (n + a)))
          (addInteger-idˡ (negate a + negate n)))))
  where
    inverse : (n + a) + (negate a + negate n) ≡ 0
    inverse =
      trans (addInteger-assoc n a (negate a + negate n))
        (trans
          (cong (n +_)
            (trans (sym (addInteger-assoc a (negate a) (negate n)))
              (trans (cong (_+ negate n) (n-n≡0-Integer a)) (addInteger-idˡ (negate n)))))
          (n-n≡0-Integer n))

sub-shift : (x n a : Integer) → x - (n + a) ≡ (x - a) - n
sub-shift x n a =
  trans (cong (x +_) (negate-add n a))
    (sym (addInteger-assoc x (negate a) (negate n)))
