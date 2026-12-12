module Spec.TonnetzKeyPath (tests) where

import Data.Tonnetz.AmmannBeekner (modeHeptatonic)
import Modulation (Degree)
import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Diatonic (Heptatonic, major, realise)
import Tonnetz.KeyPath
  ( KeyState (..),
    initialKey,
    keyShift,
    pitchInKey,
    toniciseAt,
    tonicisePath,
    travelled,
  )

-- | The key-path functions extracted from Agda.  @Tonnetz.Proof.KeyPath@
--   proves each fact below; these tests check that the extracted Haskell
--   computes the same, on every mode the instrument offers.
tests :: TestTree
tests =
  testGroup
    "Tonnetz key paths"
    [ testCase "two paths to the same tile reach keys a semitone apart" $ do
        let viaThirds = tonicisePath major [2, 2, 3] (initialKey 60)
            viaOctave = tonicisePath major [7] (initialKey 60)
        anchor viaThirds @?= anchor viaOctave
        (tonic viaThirds, tonic viaOctave) @?= (73, 72)
        (pitchInKey major viaThirds 9, pitchInKey major viaOctave 9) @?= (77, 76),
      testCase "a fifth and then a fourth is an octave" $
        tonic (tonicisePath major [4, 3] (initialKey 60))
          @?= tonic (tonicisePath major [7] (initialKey 60)),
      testCase "before anything is played a tile sounds its diatonic pitch" $
        mapM_
          ( \(scale, tile) ->
              pitchInKey scale (initialKey 60) tile @?= realise scale tile + 60
          )
          [(scale, tile) | scale <- scales, tile <- tiles],
      testCase "tonicising a tile does not change its pitch" $
        mapM_
          ( \(scale, state, tile) ->
              pitchInKey scale (toniciseAt scale tile state) tile
                @?= pitchInKey scale state tile
          )
          [(scale, state, tile) | scale <- scales, state <- states scale, tile <- tiles],
      testCase "a path moves the tonic by its key shift and its tile by the steps travelled" $
        mapM_
          ( \(scale, path) -> do
              let reached = tonicisePath scale path (initialKey 60)
              tonic reached @?= keyShift scale path + 60
              anchor reached @?= travelled path
          )
          [(scale, path) | scale <- scales, path <- paths],
      testCase "paths of octaves shift the key by octaves" $
        mapM_
          ( \(scale, octaves) ->
              keyShift scale (fmap (7 *) octaves) @?= 12 * sum octaves
          )
          [(scale, octaves) | scale <- scales, octaves <- paths]
    ]

-- | Every mode the instrument offers.
scales :: [Heptatonic]
scales = fmap modeHeptatonic ([minBound .. maxBound] :: [Degree])

tiles :: [Integer]
tiles = [-15 .. 15]

-- | Every path of up to three tonicisations by up to an octave either way.
paths :: [[Integer]]
paths = concatMap pathsOf [0 .. 3 :: Int]
  where
    pathsOf 0 = [[]]
    pathsOf n = [steps : rest | steps <- [-7 .. 7], rest <- pathsOf (n - 1)]

-- | The keys reached by short paths.
states :: Heptatonic -> [KeyState]
states scale =
  [tonicisePath scale path (initialKey 60) | path <- concatMap pathsOf [0 .. 2 :: Int]]
  where
    pathsOf 0 = [[]]
    pathsOf n = [steps : rest | steps <- [-3, 2, 5], rest <- pathsOf (n - 1)]
