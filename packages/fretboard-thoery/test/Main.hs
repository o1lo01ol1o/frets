module Main (main) where

import qualified Spec.Agda2HsSmoke as Agda2HsSmokeSpec
import qualified Spec.Fretboard as FretboardSpec
import qualified Spec.HarmonicAnalysis as HarmonicAnalysis
import qualified Spec.HarmonicAnalysisHMatrix as HarmonicAnalysisHMatrix
import qualified Spec.Playback as PlaybackSpec
import qualified Spec.TonnetzDiatonic as TonnetzDiatonicSpec
import qualified Spec.TonnetzKeyPath as TonnetzKeyPathSpec
import qualified Spec.TonnetzRegister as TonnetzRegisterSpec
import qualified Spec.TonnetzSequencer as TonnetzSequencerSpec
import qualified Spec.TonnetzSignature as TonnetzSignatureSpec
import qualified Spec.TonnetzTiling as TonnetzTilingSpec
import qualified Spec.TonnetzTilings as TonnetzTilingsSpec
import qualified Spec.TonnetzHoneycomb as TonnetzHoneycombSpec
import qualified Spec.TonnetzSevenths as TonnetzSeventhsSpec
import qualified Spec.TonnetzTuning as TonnetzTuningSpec
import qualified Spec.TonnetzWalk as TonnetzWalkSpec
import Test.Tasty

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "fretboard-thoery tests"
    [ Agda2HsSmokeSpec.tests,
      FretboardSpec.tests,
      HarmonicAnalysis.tests,
      HarmonicAnalysisHMatrix.tests,
      PlaybackSpec.tests,
      TonnetzDiatonicSpec.tests,
      TonnetzHoneycombSpec.tests,
      TonnetzSeventhsSpec.tests,
      TonnetzKeyPathSpec.tests,
      TonnetzRegisterSpec.tests,
      TonnetzSequencerSpec.tests,
      TonnetzSignatureSpec.tests,
      TonnetzTilingSpec.tests,
      TonnetzTilingsSpec.tests,
      TonnetzTuningSpec.tests,
      TonnetzWalkSpec.tests
    ]
