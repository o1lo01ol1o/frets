-- | Hand-written twins of the Agda functions in @agda/Tonnetz/Prim/Steps.agda@.
--
--   agda2hs cannot extract those, so extracted code is pointed here by
--   @agda/agda2hs-rewrites.yaml@.  The Agda definitions are proved to satisfy
--   @7 * stepOctave n + stepIndex n == n@ and @0 <= stepIndex n < 7@;
--   @Spec.TonnetzDiatonic@ checks the same of these, and those two facts
--   determine both functions.
module Tonnetz.Prim.Steps
  ( stepOctave,
    stepIndex,
  )
where

-- | Whole octaves below a step: the floor of @step / 7@.
stepOctave :: Integer -> Integer
stepOctave step = step `div` 7

-- | The degree of a step within its octave, from 0 to 6.
stepIndex :: Integer -> Integer
stepIndex step = step `mod` 7
