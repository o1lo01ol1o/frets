{-# LANGUAGE OverloadedStrings #-}

module Spec.TonnetzHoneycomb (tests) where

import Control.Monad (forM_)
import Data.HarmonicAnalysis.API.Handlers
  ( ApiError (..),
    ServerContext (..),
    handleTonnetzOptions,
    handleTonnetzTiling,
  )
import Data.HarmonicAnalysis.API.Types
  ( TonnetzOptionsResponse (..),
    TonnetzPolygonResponse (..),
    TonnetzTilingOptionResponse (..),
    TonnetzTilingRequest (..),
    TonnetzTilingResponse (..),
    TonnetzVertexResponse (..),
  )
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Tonnetz.AmmannBeekner
  ( PolygonSummary (..),
    TonnetzComputation (..),
    VertexNote (..),
  )
import Data.Tonnetz.Boards
  ( Board (..),
    allBoards,
    boardFromText,
    boardHasLevels,
    boardId,
    boardStructures,
  )
import Data.Tonnetz.Geometry (TonnetzPoint (..), loadAmmannBeeknerGeometry)
import Data.Tonnetz.Honeycomb
  ( computeHoneycomb,
    cornerCoordinate,
    cornerPoint,
    hexagonCentre,
    honeycombCorners,
    honeycombHexagons,
  )
import Data.Tonnetz.Structures (TonnetzStructure (..), intervalOptionLabel, intervalOptions)
import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Triads

-- | The honeycomb of triads.  The first group checks, on the extracted code,
--   what @Tonnetz.Proof.Triads@ proves; the others check the board drawn from
--   it and how the API offers it.
tests :: TestTree
tests =
  testGroup
    "Tonnetz honeycomb"
    [ testGroup
        "triads under P, L and R"
        [ testCase "going along an edge twice returns" $
            forM_ edges $ \edge -> do
              forM_ sampleCorners $ \corner ->
                cross edge (cross edge corner) @?= corner
              forM_ sampleTriads $ \triad ->
                transform edge (transform edge triad) @?= triad,
          testCase "First, Second, Third twice over returns" $ do
            forM_ sampleCorners $ \corner ->
              foldl (flip cross) corner (edges <> edges) @?= corner
            forM_ sampleTriads $ \triad ->
              foldl (flip transform) triad (edges <> edges) @?= triad,
          testCase "going along an edge transforms the triad" $
            forM_ [(base, edge, corner) | base <- [0, 60, 61], edge <- edges, corner <- sampleCorners] $
              \(base, edge, corner) ->
                triadAt base (cross edge corner) @?= transform edge (triadAt base corner),
          testCase "each edge keeps two notes of the triad" $
            forM_ [(edge, triad) | edge <- edges, triad <- sampleTriads] $ \(edge, triad) ->
              Set.size
                ( Set.intersection
                    (Set.fromList (triadNotes triad))
                    (Set.fromList (triadNotes (transform edge triad)))
                )
                @?= 2,
          testCase "a hexagon's corners are joined by First, Second, Third twice over" $
            forM_ sampleHexagons $ \hexagon ->
              hexagonCorners hexagon
                @?= take
                  6
                  ( scanl
                      (flip cross)
                      (MkCorner (hexagonColumn hexagon) (hexagonRow hexagon) True)
                      (edges <> edges)
                  ),
          testCase "the six triads of a hexagon share its note" $
            forM_ [(base, hexagon) | base <- [0, 60, 61], hexagon <- sampleHexagons] $
              \(base, hexagon) ->
                forM_ (hexagonCorners hexagon) $ \corner ->
                  assertBool
                    (show (hexagon, corner))
                    (hexagonNote base hexagon `elem` triadNotes (triadAt base corner)),
          testCase "a corner lies on the three hexagons that meet at it" $
            forM_ sampleCorners $ \corner -> do
              length (cornerHexagons corner) @?= 3
              forM_ (cornerHexagons corner) $ \hexagon ->
                assertBool (show (corner, hexagon)) (corner `elem` hexagonCorners hexagon),
          testCase "P and L do not commute" $ do
            leading (parallel (MkTriad 60 True)) @?= MkTriad 56 True
            parallel (leading (MkTriad 60 True)) @?= MkTriad 64 True,
          testCase "P, L three times over returns an octave lower" $
            foldl (flip transform) (MkTriad 60 True) [First, Second, First, Second, First, Second]
              @?= MkTriad 48 True
        ],
      testGroup
        "the board"
        [ testCase "three rings: 37 hexagons and 96 corners" $ do
            length honeycombHexagons @?= 37
            length honeycombCorners @?= 96
            Set.size (Set.fromList (fmap cornerCoordinate honeycombCorners)) @?= 96,
          testCase "every hexagon is regular, with edges as long as the other tilings'" $
            forM_ honeycombHexagons $ \hexagon -> do
              let centre = hexagonCentre hexagon
                  drawn = fmap cornerPoint (hexagonCorners hexagon)
              forM_ drawn $ \point ->
                assertNear "corner to centre" edgeLength (distance centre point)
              forM_ (zip drawn (drop 1 drawn <> take 1 drawn)) $ \(here, next) ->
                assertNear "corner to corner" edgeLength (distance here next),
          testCase "P edges are upright, L edges rise to the right, R edges to the left" $
            forM_ honeycombCorners $ \corner@(MkCorner _ _ up) ->
              if up
                then do
                  direction corner First `near` (0, negate edgeLength)
                  direction corner Second `near` (edgeLength * sqrt 3 / 2, edgeLength / 2)
                  direction corner Third `near` (negate edgeLength * sqrt 3 / 2, edgeLength / 2)
                else pure (),
          testCase "the middle corner is C major and its neighbours are C, E and A minor" $ do
            soundedAt (MkCorner 0 0 True) @?= Just [60, 64, 67]
            soundedAt (cross First (MkCorner 0 0 True)) @?= Just [60, 63, 67]
            soundedAt (cross Second (MkCorner 0 0 True)) @?= Just [64, 67, 71]
            soundedAt (cross Third (MkCorner 0 0 True)) @?= Just [57, 60, 64],
          testCase "a corner is named by its root, with m at a minor triad" $
            forM_ honeycombCorners $ \corner -> do
              let note = board Map.! cornerCoordinate corner
                  triad = triadAt 60 corner
              toInteger (vnMidi note) @?= triadRoot triad
              vnSuffix note @?= (if triadMajor triad then "" else "m")
              fmap (fmap toInteger . psMidiNotes) (vnKey note) @?= Just (triadNotes triad),
          testCase "a hexagon sounds the one note its six corners share" $
            forM_ (tcPolygons honeycomb) $ \polygon -> do
              length (psFacePoints polygon) @?= 6
              length (psVertexCoords polygon) @?= 6
              [note] <- pure (psMidiNotes polygon)
              psOwnNotes polygon @?= True
              forM_ (psVertexCoords polygon) $ \coordinate ->
                assertBool
                  (show coordinate)
                  (maybe False ((note `elem`) . psMidiNotes) (vnKey (board Map.! coordinate))),
          testCase "the middle hexagon sounds the base note" $
            length [() | polygon <- tcPolygons honeycomb, psMidiNotes polygon == [60]] @?= 1,
          testCase "every note is on the piano, from any base note" $
            forM_ [0, 21, 60, 108, 127] $ \base -> do
              let computed = computeHoneycomb base
                  notes =
                    concatMap psMidiNotes (tcPolygons computed)
                      <> concatMap (maybe [] psMidiNotes . vnKey) (Map.elems (tcVertexNotes computed))
              assertBool (show base) (all (\note -> note >= 21 && note <= 108) notes)
        ],
      testGroup
        "the API"
        [ testCase "the honeycomb takes triads and nothing else takes them" $ do
            boardStructures BoardHoneycomb @?= [TonnetzStructureTriads]
            boardHasLevels BoardHoneycomb @?= False
            forM_ allBoards $ \offered -> do
              boardFromText (boardId offered) @?= Just offered
              (TonnetzStructureTriads `elem` boardStructures offered)
                @?= (offered == BoardHoneycomb)
              (TonnetzStructureSevenths `elem` boardStructures offered)
                @?= (offered == BoardSevenths),
          testCase "triads have one choice, P, L, R" $ do
            intervalOptions TonnetzStructureTriads @?= [[]]
            intervalOptionLabel TonnetzStructureTriads [] @?= "P, L, R",
          testCase "the options say what each tiling takes" $ do
            Right options <- handleTonnetzOptions
            let offered = [(ttoId tiling, (ttoStructures tiling, ttoLevels tiling)) | tiling <- torTilings options]
            lookup "honeycomb" offered @?= Just (["triads"], False)
            fmap (elem "triads" . fst) (lookup "penrose" offered) @?= Just False
            fmap snd (lookup "penrose" offered) @?= Just True,
          testCase "the honeycomb is served with corners as keys" $ do
            Right faces <- loadAmmannBeeknerGeometry
            Right response <-
              handleTonnetzTiling (ServerContext faces Nothing) (request "Triads" [] "honeycomb" 0)
            ttvTiling response @?= "honeycomb"
            length (ttvVertices response) @?= 96
            length (ttvPolygons response) @?= 37
            [middle] <- pure [vertex | vertex <- ttvVertices response, tvrCoordinate vertex == [0, 0, 1, 0]]
            fmap tprMidiNotes (tvrKey middle) @?= Just [60, 64, 67]
            fmap tprVertexCoordinates (tvrKey middle) @?= Just [[0, 0, 1, 0]]
            tvrSuffix middle @?= "",
          testCase "the four-axis tilings are served as before, with no keys at corners" $ do
            Right faces <- loadAmmannBeeknerGeometry
            Right response <-
              handleTonnetzTiling
                (ServerContext faces Nothing)
                (request "Tetrads" [0, 2, 4, 6] "ammann-beenker" 0)
            assertBool "no keys" (all ((== Nothing) . fmap tprMidiNotes . tvrKey) (ttvVertices response))
            assertBool "no notes of their own" (not (any tprOwnNotes (ttvPolygons response)))
            assertBool "no suffixes" (all ((== "") . tvrSuffix) (ttvVertices response)),
          testCase "a tiling refuses what it cannot carry" $ do
            Right faces <- loadAmmannBeeknerGeometry
            let context = ServerContext faces Nothing
                refused sent = do
                  answer <- handleTonnetzTiling context sent
                  pure (either aeMessage (const "accepted") answer)
            wrongType <- refused (request "Tetrads" [0, 2, 4, 6] "honeycomb" 0)
            wrongType @?= "That Tonnetz type cannot be put on that tiling"
            wrongTiling <- refused (request "Triads" [] "penrose" 0)
            wrongTiling @?= "That Tonnetz type cannot be put on that tiling"
            wrongLevel <- refused (request "Triads" [] "honeycomb" 1)
            wrongLevel @?= "The honeycomb has no other levels"
            wrongInterval <- refused (request "Triads" [1] "honeycomb" 0)
            wrongInterval @?= "Triads take no interval"
        ]
    ]
  where
    honeycomb = computeHoneycomb 60
    board = tcVertexNotes honeycomb
    soundedAt corner = fmap psMidiNotes (vnKey =<< Map.lookup (cornerCoordinate corner) board)

edges :: [Edge]
edges = [First, Second, Third]

sampleCorners :: [Corner]
sampleCorners = [MkCorner i j up | i <- [-3 .. 3], j <- [-3 .. 3], up <- [True, False]]

sampleTriads :: [Triad]
sampleTriads = [MkTriad root major | root <- [-13 .. 13] <> [60, 61], major <- [True, False]]

sampleHexagons :: [Hexagon]
sampleHexagons = [MkHexagon p q | p <- [-3 .. 3], q <- [-3 .. 3]]

-- | The length of an edge of the four-axis tilings.
edgeLength :: Double
edgeLength = sqrt 2 / 2

distance :: TonnetzPoint -> TonnetzPoint -> Double
distance (TonnetzPoint x y) (TonnetzPoint x' y') = sqrt ((x - x') ^ (2 :: Int) + (y - y') ^ (2 :: Int))

-- | From a corner to the corner across an edge.
direction :: Corner -> Edge -> (Double, Double)
direction corner along =
  (tpX there - tpX here, tpY there - tpY here)
  where
    here = cornerPoint corner
    there = cornerPoint (cross along corner)

near :: (Double, Double) -> (Double, Double) -> Assertion
near (x, y) (x', y') = do
  assertNear "across" x' x
  assertNear "up" y' y

assertNear :: String -> Double -> Double -> Assertion
assertNear what expected actual =
  assertBool
    (what <> ": expected " <> show expected <> ", got " <> show actual)
    (abs (expected - actual) < 1e-9)

request :: Text -> [Int] -> Text -> Int -> TonnetzTilingRequest
request structure interval tiling level =
  TonnetzTilingRequest
    { ttrStructure = structure,
      ttrInterval = interval,
      ttrDegree = "I",
      ttrBaseMidi = Just 60,
      ttrTiling = Just tiling,
      ttrLevel = Just level
    }
