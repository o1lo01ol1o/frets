{-# LANGUAGE OverloadedStrings #-}

module Spec.TonnetzSequencer (tests) where

import qualified Data.Map.Strict as Map
import Data.Ratio ((%))
import Data.Tonnetz.Sequencer
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Tonnetz sequencer"
    [ testCase "parses named duration beats" $
        durationSpecBeats (DurationNamed "dotted eighth") @?= Right (3 % 4),
      testCase "normalises coordinates before assigning onsets" $
        case compileSequencer basicState of
          Left err -> assertFailure ("Unexpected error: " <> show err)
          Right response -> do
            tsrTotalBeats response @?= 4 % 1
            fmap sosDimension (tsrOnsetSets response)
              @?= [DimensionA, DimensionB, DimensionC, DimensionD],
      testCase "applies set operations" $
        case applySequencerOperation toggleRequest of
          Left err -> assertFailure ("Unexpected error: " <> show err)
          Right response ->
            tssSelectedVertices (tsrState response)
              @?= [[0, 0, 0, 0], [1, 1, 0, 0]],
      testCase "routes grouped pitch gates as deduped unions" $
        case compileSequencer routedState of
          Left err -> assertFailure ("Unexpected error: " <> show err)
          Right response -> do
            tsrPitchGateOnsets response @?= [1, 2, 3]
            fmap spgePitchSlots (tsrPitchGateEvents response)
              @?= [[0, 1], [0, 1], [0, 1]]
            fmap spgePitchGateDurations (tsrPitchGateEvents response)
              @?= [[(0, 1 % 8), (1, 1 % 8)], [(0, 1 % 8), (1, 1 % 8)], [(0, 1 % 8), (1, 1 % 8)]],
      testCase "builds per-dimension midi trigger events" $
        case compileSequencer midiState of
          Left err -> assertFailure ("Unexpected error: " <> show err)
          Right response -> do
            fmap smeOnsetBeats (tsrMidiEvents response) @?= [1, 2]
            fmap smeDurationBeats (tsrMidiEvents response) @?= [1 % 8, 1 % 8],
      testCase "labels every display vertex with absolute onset beats" $
        case compileSequencer basicState of
          Left err -> assertFailure ("Unexpected error: " <> show err)
          Right response -> do
            fmap svoCoordinate (tsrVertexOnsets response)
              @?= [[-1, 0, 0, 0], [2, 1, 2, 0]]
            fmap svoBeats (tsrVertexOnsets response)
              @?= [[0], [19 % 4]]
    ]

basicState :: TonnetzSequencerState
basicState =
  TonnetzSequencerState
    { tssEnabled = True,
      tssSelectedVertices =
          [ [-1, 0, 0, 0],
            [0, 1, 0, 0],
            [1, 1, 2, 0]
          ],
      tssLabelVertices =
        [ [-1, 0, 0, 0],
          [2, 1, 2, 0]
        ],
      tssCoordinateMinima = Just [-1, 0, 0, 0],
      tssCoordinateMaxima = Just [2, 1, 2, 0],
      tssDurations =
        Map.fromList
          [ (DimensionA, DurationNamed "quarter"),
            (DimensionB, DurationNamed "dotted eighth"),
            (DimensionC, DurationNamed "eighth"),
            (DimensionD, DurationNamed "sextuplet")
          ],
      tssGates =
        Map.fromList
          [ (DimensionA, DurationRational 1 8),
            (DimensionB, DurationRational 1 16),
            (DimensionC, DurationRational 1 12),
            (DimensionD, DurationRational 1 24)
          ],
      tssPitchRoute = replicate 4 (SequencerRouteSlot []),
      tssMidiRoutes = Map.empty
    }

toggleRequest :: TonnetzSequencerApplyRequest
toggleRequest =
  TonnetzSequencerApplyRequest
    { tsarState =
        basicState
          { tssSelectedVertices =
              [ [0, 0, 0, 0],
                [1, 0, 0, 0]
              ]
          },
      tsarOperation = SequencerToggle,
      tsarTileVertexCoordinates =
        [ [1, 0, 0, 0],
          [1, 1, 0, 0]
        ]
    }

routedState :: TonnetzSequencerState
routedState =
  basicState
    { tssSelectedVertices =
        [ [0, 0, 0, 0],
          [1, 0, 0, 0],
          [2, 0, 0, 0]
        ],
      tssDurations = Map.fromList [(DimensionA, DurationNamed "quarter")],
      tssPitchRoute =
        [ SequencerRouteSlot [DimensionA],
          SequencerRouteSlot [DimensionA],
          SequencerRouteSlot [DimensionB, DimensionC],
          SequencerRouteSlot []
        ]
    }

midiState :: TonnetzSequencerState
midiState =
  routedState
    { tssSelectedVertices =
        [ [0, 0, 0, 0],
          [1, 0, 0, 0]
        ],
      tssMidiRoutes =
        Map.fromList
          [ ( DimensionA,
              SequencerMidiRoute
                { smrEnabled = True,
                  smrNote = 36,
                  smrChannel = 9,
                  smrVelocity = 110,
                  smrGateBeats = DurationRational 1 16
                }
            )
          ]
    }
