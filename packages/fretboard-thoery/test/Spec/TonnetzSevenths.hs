{-# LANGUAGE OverloadedStrings #-}

module Spec.TonnetzSevenths (tests) where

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
import Data.List (sort, (\\))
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
    boardHasLevels,
    boardId,
    boardLabel,
    boardStructures,
  )
import Data.Tonnetz.Geometry (TonnetzPoint (..), loadAmmannBeeknerGeometry)
import Data.Tonnetz.SeventhChords
  ( Drawn (..),
    computeSevenths,
    drawnCoordinate,
    drawnCorner,
    drawnNeighbours,
    drawnPoint,
    drawnTileCorners,
    kindSuffix,
    lineLowest,
    seventhCorners,
    seventhTiles,
  )
import Data.Tonnetz.Structures (TonnetzStructure (..), intervalOptionLabel, intervalOptions)
import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Sevenths

-- | The triangles and squares of seventh chords.  The first group checks, on
--   the extracted code, what @Tonnetz.Proof.Sevenths@ proves and a little
--   more; the others check the board drawn from it and how the API offers it.
tests :: TestTree
tests =
  testGroup
    "Tonnetz sevenths"
    [ testGroup
        "seventh chords under single-voice moves"
        [ testCase "along an edge and back returns, for corners and for voices" $
            forM_ edges $ \edge -> do
              forM_ sampleCells $ \cell -> do
                backward edge (forward edge cell) @?= cell
                forward edge (backward edge cell) @?= cell
              forM_ sampleVoicings $ \voicing -> do
                leadBack edge (lead edge voicing) @?= voicing
                lead edge (leadBack edge voicing) @?= voicing,
          testCase "going along an edge and reading the chord is moving the voice" $
            forM_ edges $ \edge ->
              forM_ sampleCells $ \cell -> do
                voicingAt 60 (edgeTo edge) (forward edge cell)
                  @?= lead edge (voicingAt 60 (edgeFrom edge) cell)
                voicingAt 60 (edgeFrom edge) (backward edge cell)
                  @?= leadBack edge (voicingAt 60 (edgeTo edge) cell),
          testCase "the chord at a corner is of its kind, within the octave above its column" $
            forM_ sampleCorners $ \corner@(MkCorner kind (MkCell column _)) -> do
              let MkVoicing root third fifth seventh = cornerVoicing 60 corner
              (third - root) `mod` 12 @?= thirdAbove kind
              (fifth - root) `mod` 12 @?= fifthAbove kind
              (seventh - root) `mod` 12 @?= seventhAbove kind
              forM_ [root, third, fifth, seventh] $ \note ->
                assertBool (show (corner, note)) (note >= 60 + column && note < 72 + column),
          testCase "four edges meet at a chord, and six at a minor seventh" $
            forM_ sampleCorners $ \corner -> do
              let joined = neighbours corner
              length joined @?= (if cornerKind corner == MinorSeventh then 6 else 4)
              Set.size (Set.fromList joined) @?= length joined
              forM_ joined $ \other ->
                assertBool (show (corner, other)) (corner `elem` neighbours other),
          testCase "an edge moves one voice a semitone or a tone and the others stay" $
            forM_ sampleCorners $ \corner ->
              forM_ (neighbours corner) $ \other -> do
                let here = soundedBy corner
                    there = soundedBy other
                [left] <- pure (here \\ there)
                [arrived] <- pure (there \\ here)
                assertBool (show (corner, other)) (abs (arrived - left) `elem` [1, 2]),
          testCase "round a tile each corner is joined to the next" $
            forM_ sampleTiles $ \tile -> do
              let corners = tileCorners tile
              length corners @?= (if isTriangle (tileShape tile) then 3 else 4)
              fmap cornerKind (take 1 corners) @?= [tileKind (tileShape tile)]
              forM_ (zip corners (drop 1 corners <> take 1 corners)) $ \(here, next) ->
                assertBool (show (tile, here, next)) (next `elem` neighbours here),
          testCase "every chord of a tile holds the tile's notes" $
            forM_ sampleTiles $ \tile -> do
              let notes = tileNotes 60 tile
              length notes @?= (if isTriangle (tileShape tile) then 3 else 2)
              forM_ (tileCorners tile) $ \corner ->
                assertBool (show (tile, corner)) (all (`elem` soundedBy corner) notes),
          testCase "a triangle's notes are a major or minor triad" $
            forM_ [tile | tile <- sampleTiles, isTriangle (tileShape tile)] $ \tile -> do
              [root, third, fifth] <- pure (tileNotes 60 tile)
              assertBool (show tile) ((third - root) `mod` 12 `elem` [3, 4])
              (fifth - root) `mod` 12 @?= 7,
          testCase "every edge lies on exactly two tiles" $
            forM_ sampleCorners $ \corner ->
              forM_ (neighbours corner) $ \other -> do
                let onIt tile =
                      let corners = tileCorners tile
                          sides = zip corners (drop 1 corners <> take 1 corners)
                       in (corner, other) `elem` sides || (other, corner) `elem` sides
                    column = cellColumn (cornerCell corner)
                    near =
                      [ MkTile tile (MkCell x lowest)
                        | tile <- shapes,
                          x <- [column - 2 .. column + 2],
                          lowest <- lowests
                      ]
                length (filter onIt near) @?= 2,
          testCase "three columns on and a line back is the chord an inversion higher" $
            forM_ sampleCorners $ \corner@(MkCorner kind (MkCell column lowest)) -> do
              let lower = sort (soundedBy corner)
                  higher = sort (soundedBy (MkCorner kind (MkCell (column + 3) (lowestBefore lowest))))
              higher @?= drop 1 lower <> fmap (+ 12) (take 1 lower),
          testCase "D minor seventh to C major seventh by way of G seventh, a voice at a time" $ do
            let dMinor = MkCell 2 RootLowest
                bHalf = backward HalfToMinor dMinor
                gSeventh = backward DominantToHalf bHalf
                eMinor = backward MinorToDominant gSeventh
                cMajor = backward MajorToMinor eMinor
            voicingNotes (voicingAt 60 MinorSeventh dMinor) @?= [62, 65, 69, 72]
            voicingNotes (voicingAt 60 HalfDiminished bHalf) @?= [71, 62, 65, 69]
            voicingNotes (voicingAt 60 DominantSeventh gSeventh) @?= [67, 71, 62, 65]
            voicingNotes (voicingAt 60 MinorSeventh eMinor) @?= [64, 67, 71, 62]
            voicingNotes (voicingAt 60 MajorSeventh cMajor) @?= [60, 64, 67, 71]
        ],
      testGroup
        "the board"
        [ testCase "the corners drawn are all different" $ do
            Set.size (Set.fromList (fmap drawnCoordinate seventhCorners)) @?= length seventhCorners
            Set.size (Set.fromList seventhTiles) @?= length seventhTiles,
          testCase "four lines on, the same chord is drawn again" $
            forM_ seventhCorners $ \drawn ->
              drawnCorner drawn {drawnLine = drawnLine drawn + 4} @?= drawnCorner drawn,
          testCase "every corner sits in the middle of the corners joined to it" $
            forM_ seventhCorners $ \drawn -> do
              let joined = fmap drawnPoint (drawnNeighbours drawn)
                  count = fromIntegral (length joined)
                  TonnetzPoint x y = drawnPoint drawn
              assertNear "across" (sum (fmap tpX joined) / count) x
              assertNear "up" (sum (fmap tpY joined) / count) y,
          testCase "the edges are spread evenly over all directions" $ do
            let sides =
                  [ (tpX there - tpX here, tpY there - tpY here)
                    | kind <- kinds,
                      let drawn = Drawn kind 0 0,
                      let here = drawnPoint drawn,
                      there <- fmap drawnPoint (drawnNeighbours drawn)
                  ]
            assertNear "leaning" 0 (sum [x * y | (x, y) <- sides])
            assertNear "across and up" (sum [x * x | (x, _) <- sides]) (sum [y * y | (_, y) <- sides]),
          testCase "a line runs down to the left and the next line is to the right" $ do
            let from here there =
                  (tpX (drawnPoint there) - tpX (drawnPoint here), tpY (drawnPoint there) - tpY (drawnPoint here))
                (alongX, alongY) = from (Drawn MinorSeventh 0 0) (Drawn MinorSeventh 1 0)
                (acrossX, acrossY) = from (Drawn MinorSeventh 0 0) (Drawn MinorSeventh 0 1)
            assertBool "down to the left" (alongX < 0 && alongY < 0)
            assertBool "to the right" (acrossX > 0)
            assertNear "level" 0 acrossY,
          testCase "no two corners are close enough for their names to collide" $ do
            let points = fmap drawnPoint seventhCorners
                gaps = [distance here there | (index, here) <- zip [0 :: Int ..] points, there <- drop (index + 1) points]
            assertBool (show (minimum gaps)) (minimum gaps > 0.54),
          testCase "the sides of a drawn tile are edges" $
            forM_ seventhTiles $ \tile -> do
              let corners = drawnTileCorners tile
              forM_ (zip corners (drop 1 corners <> take 1 corners)) $ \(here, next) ->
                assertBool (show (tile, here, next)) (next `elem` drawnNeighbours here),
          testCase "the middle corner is C major seventh and its neighbours are a voice away" $ do
            soundedAt (Drawn MajorSeventh 0 0) @?= Just [60, 64, 67, 71]
            soundedAt (Drawn DominantSeventh 0 0) @?= Just [60, 64, 67, 70]
            soundedAt (Drawn HalfDiminished 1 0) @?= Just [61, 64, 67, 71]
            soundedAt (Drawn MinorSeventh 1 1) @?= Just [62, 64, 67, 71]
            soundedAt (Drawn MinorSeventh 0 (-1)) @?= Just [60, 64, 67, 69],
          testCase "a corner is named by its root and its kind of chord" $
            forM_ seventhCorners $ \drawn -> do
              let note = board Map.! drawnCoordinate drawn
                  voicing = cornerVoicing 60 (drawnCorner drawn)
              toInteger (vnMidi note) @?= voicingRoot voicing
              vnSuffix note @?= kindSuffix (drawnKind drawn)
              fmap (fmap toInteger . psMidiNotes) (vnKey note) @?= Just (sort (voicingNotes voicing)),
          testCase "a tile sounds the notes its corners share" $
            forM_ (tcPolygons sevenths) $ \polygon -> do
              let corners = length (psVertexCoords polygon)
              length (psFacePoints polygon) @?= corners
              length (psMidiNotes polygon) @?= (if corners == 3 then 3 else 2)
              psOwnNotes polygon @?= True
              forM_ (psVertexCoords polygon) $ \coordinate ->
                assertBool
                  (show coordinate)
                  ( maybe
                      False
                      (\key -> all (`elem` psMidiNotes key) (psMidiNotes polygon))
                      (vnKey (board Map.! coordinate))
                  ),
          testCase "the triangle at the middle sounds C major" $
            assertBool
              "C E G"
              ([60, 64, 67] `elem` fmap psMidiNotes (tcPolygons sevenths)),
          testCase "every note is on the piano, from any base note" $
            forM_ [0, 21, 60, 108, 127] $ \base -> do
              let computed = computeSevenths base
                  notes =
                    concatMap psMidiNotes (tcPolygons computed)
                      <> concatMap (maybe [] psMidiNotes . vnKey) (Map.elems (tcVertexNotes computed))
              assertBool (show base) (all (\note -> note >= 21 && note <= 108) notes)
        ],
      testGroup
        "the API"
        [ testCase "the triangles and squares take sevenths and nothing else" $ do
            boardStructures BoardSevenths @?= [TonnetzStructureSevenths]
            boardHasLevels BoardSevenths @?= False
            boardId BoardSevenths @?= "triangles-and-squares"
            boardLabel BoardSevenths @?= "Triangles and Squares",
          testCase "sevenths have one choice, one voice one step" $ do
            intervalOptions TonnetzStructureSevenths @?= [[]]
            intervalOptionLabel TonnetzStructureSevenths [] @?= "One voice, one step",
          testCase "the options say what the tiling takes" $ do
            Right options <- handleTonnetzOptions
            let offered = [(ttoId tiling, (ttoStructures tiling, ttoLevels tiling)) | tiling <- torTilings options]
            lookup "triangles-and-squares" offered @?= Just (["sevenths"], False)
            fmap (elem "sevenths" . fst) (lookup "penrose" offered) @?= Just False
            fmap (elem "sevenths" . fst) (lookup "honeycomb" offered) @?= Just False,
          testCase "the tiling is served with corners as keys and tiles with their own notes" $ do
            Right faces <- loadAmmannBeeknerGeometry
            Right response <-
              handleTonnetzTiling
                (ServerContext faces Nothing)
                (request "Sevenths" [] "triangles-and-squares" 0)
            ttvTiling response @?= "triangles-and-squares"
            length (ttvVertices response) @?= length seventhCorners
            length (ttvPolygons response) @?= length seventhTiles
            [middle] <- pure [vertex | vertex <- ttvVertices response, tvrCoordinate vertex == [0, 0, 0, 0]]
            fmap tprMidiNotes (tvrKey middle) @?= Just [60, 64, 67, 71]
            tvrSuffix middle @?= "maj7"
            assertBool "own notes" (all tprOwnNotes (ttvPolygons response)),
          testCase "the tiling refuses what it cannot carry" $ do
            Right faces <- loadAmmannBeeknerGeometry
            let context = ServerContext faces Nothing
                refused sent = do
                  answer <- handleTonnetzTiling context sent
                  pure (either aeMessage (const "accepted") answer)
            wrongType <- refused (request "Triads" [] "triangles-and-squares" 0)
            wrongType @?= "That Tonnetz type cannot be put on that tiling"
            wrongTiling <- refused (request "Sevenths" [] "honeycomb" 0)
            wrongTiling @?= "That Tonnetz type cannot be put on that tiling"
            wrongLevel <- refused (request "Sevenths" [] "triangles-and-squares" 1)
            wrongLevel @?= "The triangles and squares have no other levels"
            wrongInterval <- refused (request "Sevenths" [1] "triangles-and-squares" 0)
            wrongInterval @?= "Sevenths take no interval"
        ]
    ]
  where
    sevenths = computeSevenths 60
    board = tcVertexNotes sevenths
    soundedAt drawn = fmap psMidiNotes (vnKey =<< Map.lookup (drawnCoordinate drawn) board)
    soundedBy = voicingNotes . cornerVoicing 60

edges :: [Edge]
edges =
  [ SeventhFalls,
    ThirdFalls,
    FifthFalls,
    RootRises,
    MinorToDominant,
    MinorToMajor,
    HalfToMinor,
    DominantToHalf,
    MajorToMinor
  ]

kinds :: [Kind]
kinds = [MajorSeventh, DominantSeventh, MinorSeventh, HalfDiminished]

lowests :: [Lowest]
lowests = fmap lineLowest [0 .. 3]

shapes :: [TileShape]
shapes = [TriangleBelow, TriangleAbove, SquareOfFifth, SquareOfThird, SquareOfRoots]

isTriangle :: TileShape -> Bool
isTriangle tile = tile `elem` [TriangleBelow, TriangleAbove]

sampleCells :: [Cell]
sampleCells = [MkCell column lowest | column <- [-14 .. 14], lowest <- lowests]

sampleCorners :: [Corner]
sampleCorners = [MkCorner kind cell | kind <- kinds, cell <- sampleCells]

sampleTiles :: [Tile]
sampleTiles = [MkTile tile cell | tile <- shapes, cell <- sampleCells]

sampleVoicings :: [Voicing]
sampleVoicings =
  [ MkVoicing root (root + third) (root + fifth) (root + seventh)
    | root <- [-13, 0, 60, 61],
      third <- [-9, 3, 4],
      fifth <- [-6, 6, 7],
      seventh <- [-2, 10, 11]
  ]

distance :: TonnetzPoint -> TonnetzPoint -> Double
distance (TonnetzPoint x y) (TonnetzPoint x' y') = sqrt ((x - x') ^ (2 :: Int) + (y - y') ^ (2 :: Int))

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
