module Spec.Agda2HsSmoke (tests) where

import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Agda2HsSmoke (smokeLabel)

-- | The extracted code must compute what Agda proved about its source:
--   @Tonnetz.Proof.Smoke.smokeLabelIsEleven@.
tests :: TestTree
tests =
  testGroup
    "agda2hs extraction"
    [ testCase "extracted label equals the value proved in Agda" $
        smokeLabel @?= 11
    ]
