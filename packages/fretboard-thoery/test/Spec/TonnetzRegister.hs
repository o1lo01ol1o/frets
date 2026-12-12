module Spec.TonnetzRegister (tests) where

import Control.Monad (forM_)
import Data.Tonnetz.AmmannBeekner
  ( PolygonSummary (..),
    TonnetzComputation (..),
    VertexNote (..),
    computeSharpsTilingWith,
  )
import Data.Tonnetz.Geometry (loadAmmannBeeknerGeometry)
import Data.Tonnetz.Tilings (allLevels, allTilings, levelChoice, tilingFaces)
import Modulation (Degree (I))
import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Prim.Octaves (noteClass, noteOctave)
import Tonnetz.Register (foldNote, highestNote, lowestNote)

-- | Folding notes into the piano's range, extracted from Agda, and the
--   hand-written primitives it calls.  @Tonnetz.Proof.Register@ proves the
--   three facts about folding for every note.
tests :: TestTree
tests =
  testGroup
    "Tonnetz register"
    [ testGroup
        "hand-written octave primitives meet the contract proved in Agda"
        [ testCase "octave and pitch class give the note back" $
            forM_ notes $ \note ->
              assertEqual (show note) note (12 * noteOctave note + noteClass note),
          testCase "the pitch class lies between 0 and 11" $
            forM_ notes $ \note ->
              assertBool (show note) (0 <= noteClass note && noteClass note < 12)
        ],
      testCase "folding keeps the pitch class" $
        forM_ notes $ \note ->
          noteClass (foldNote note) @?= noteClass note,
      testCase "the range is the piano's, A0 to C8" $
        (lowestNote, highestNote) @?= (21, 108),
      testCase "folding lands in the range" $
        forM_ notes $ \note ->
          assertBool (show note) (inRange (foldNote note)),
      testCase "folding leaves notes in the range alone" $
        forM_ [lowestNote .. highestNote] $ \note ->
          foldNote note @?= note,
      testCase "notes outside the range go to its nearest octave" $ do
        fmap foldNote [20, 9, -1, 109, 120, 400] @?= [32, 21, 23, 97, 108, 100]
        forM_ [n | n <- notes, n < lowestNote] $ \note ->
          assertBool (show note) (foldNote note < lowestNote + 12)
        forM_ [n | n <- notes, n > highestNote] $ \note ->
          assertBool (show note) (foldNote note > highestNote - 12),
      testCase "every note of every tiling at every level is in the range" $ do
        shipped <- loadAmmannBeeknerGeometry >>= either assertFailure pure
        forM_ allTilings $ \tiling ->
          forM_ allLevels $ \level -> do
            let computation =
                  computeSharpsTilingWith
                    (levelChoice tiling level)
                    I
                    (72, 48, 24, -3)
                    60
                    (tilingFaces shipped tiling)
            forM_ (tcVertexNotes computation) $ \note ->
              assertBool (show (tiling, level, vnMidi note)) (inRange (toInteger (vnMidi note)))
            forM_ (tcPolygons computation) $ \polygon ->
              assertBool
                (show (tiling, level))
                (all (inRange . toInteger) (psMidiNotes polygon))
    ]

inRange :: Integer -> Bool
inRange note = lowestNote <= note && note <= highestNote

notes :: [Integer]
notes = [-3000 .. 3000]
