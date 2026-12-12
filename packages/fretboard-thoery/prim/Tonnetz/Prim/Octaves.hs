-- | Hand-written twins of the Agda functions in
--   @agda/Tonnetz/Prim/Octaves.agda@.
--
--   agda2hs cannot extract those, so extracted code is pointed here by
--   @agda/agda2hs-rewrites.yaml@.  The Agda definitions are proved to satisfy
--   @12 * noteOctave n + noteClass n == n@ and @0 <= noteClass n < 12@;
--   @Spec.TonnetzRegister@ checks the same of these, and those two facts
--   determine both functions.
module Tonnetz.Prim.Octaves
  ( noteOctave,
    noteClass,
  )
where

-- | Whole octaves below a note: the floor of @note / 12@.
noteOctave :: Integer -> Integer
noteOctave note = note `div` 12

-- | The pitch class of a note, from 0 to 11.
noteClass :: Integer -> Integer
noteClass note = note `mod` 12
