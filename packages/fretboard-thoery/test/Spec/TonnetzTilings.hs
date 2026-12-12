module Spec.TonnetzTilings (tests) where

import Control.Monad (forM_)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Tonnetz.AmmannBeekner
  ( PolygonSummary (..),
    TonnetzComputation (..),
    computeSharpsTiling,
    computeSharpsTilingWith,
  )
import Data.Tonnetz.Geometry
  ( TonnetzCoordinate (..),
    TonnetzFace (..),
    TonnetzPoint (..),
    loadAmmannBeeknerGeometry,
  )
import Data.Tonnetz.Multigrid (Grid (..), multigridTiles)
import Data.Tonnetz.Substitution (substitutionTiles)
import Data.Tonnetz.Tilings
  ( Star,
    TonnetzTiling (..),
    allLevels,
    allTilings,
    drawPoint,
    levelChoice,
    levelMap,
    pictureRadius,
    tilingCorners,
    tilingFaces,
    tilingFromText,
    tilingId,
    tilingScale,
    tilingStar,
  )
import Modulation (Degree (I))
import Test.Tasty
import Test.Tasty.HUnit
import Tonnetz.Inflation (inflate, mirror, turn, turn3)
import Tonnetz.Lattice (Axes4 (MkAxes4))
import Tonnetz.Register (foldNote)
import Tonnetz.Signature (signaturePitchAt)
import Tonnetz.Walk (applyMap, composeMap, negateAxes, walkEnd, zonogon)

-- | The tilings the instrument offers, and the two engines behind the new
--   ones.  The shipped cut-and-project patch is the reference: both engines
--   must reproduce it.
tests :: TestTree
tests =
  testGroup
    "Tonnetz tilings"
    [ testCase "four grids shifted by a half give the shipped tiling exactly" $ do
        shipped <- loadFaces
        let tiles =
              filter
                (inside (tilingStar TilingCutAndProject))
                (multigridTiles 9 [Grid angle 1 0.5 step | (angle, step) <- zip [0, 45, 90, 135] axes])
        Set.fromList (fmap Set.fromList tiles) @?= shippedTiles shipped,
      testCase "substitution contains every tile of the shipped tiling" $ do
        shipped <- loadFaces
        let grown = Set.fromList (fmap Set.fromList (substitutionTiles 3))
        Set.filter (`Set.notMember` grown) (shippedTiles shipped) @?= Set.empty,
      testCase "substitution, cut to the picture, is the shipped tiling" $ do
        shipped <- loadFaces
        Set.fromList (fmap Set.fromList (tilingCorners shipped TilingSubstitution))
          @?= shippedTiles shipped,
      testCase "one map after another applies the second, then the first" $
        forM_ samplePoints $ \point -> do
          applyMap (composeMap inflate turn3) point @?= applyMap inflate (applyMap turn3 point)
          applyMap (composeMap mirror turn) point @?= applyMap mirror (applyMap turn point),
      testCase "steps and the same steps back always close" $
        forM_ [take n (cycle (axes <> fmap negateAxes axes)) | n <- [0 .. 9]] $ \steps ->
          forM_ samplePoints $ \point ->
            walkEnd (zonogon steps) point @?= point,
      testCase "every tiling has a name the API finds again" $
        forM_ allTilings $ \tiling ->
          tilingFromText (tilingId tiling) @?= Just tiling,
      testGroup
        "every tiling is a patch without gaps or overlaps"
        [ testCase (show tiling) $ do
            shipped <- loadFaces
            -- The shipped file lists each tile several times; count it once.
            let ordered =
                  Map.elems
                    (Map.fromList [(sort tile, tile) | tile <- tilingCorners shipped tiling])
                tiles = ordered
                points = Set.fromList (concat tiles)
                edges = Map.fromListWith (+) [(edge, 1 :: Int) | tile <- ordered, edge <- edgesOf tile]
                drawn = Set.map (rounded . drawPoint (tilingStar tiling)) points
            assertBool "no tiles" (not (null tiles))
            -- No edge belongs to more than two tiles.
            filter (> 2) (Map.elems edges) @?= []
            -- Different lattice points are drawn at different places.
            Set.size drawn @?= Set.size points
            -- A patch without holes: points - edges + tiles = 1.
            Set.size points - Map.size edges + length tiles @?= 1
          | tiling <- allTilings
        ],
      testCase "the tiles have the shapes their names say" $ do
        shipped <- loadFaces
        let sizes tiling = Set.fromList (fmap length (tilingCorners shipped tiling))
        sizes TilingCutAndProject @?= Set.fromList [4]
        sizes TilingSubstitution @?= Set.fromList [4]
        sizes TilingOctagonsSquares @?= Set.fromList [4, 8]
        sizes TilingPenrose @?= Set.fromList [4]
        sizes TilingTwelvefoldRhombs @?= Set.fromList [4]
        sizes TilingDodecagons @?= Set.fromList [4, 6, 12],
      testCase "a labelling reads every corner of every tile, whatever its shape" $ do
        shipped <- loadFaces
        forM_ allTilings $ \tiling -> do
          let faces = tilingFaces shipped tiling
              computation = computeSharpsTiling I (72, 48, 24, -3) 60 faces
          forM_ (tcPolygons computation) $ \polygon ->
            fmap toInteger (psMidiNotes polygon)
              @?= fmap
                (foldNote . signaturePitchAt (MkAxes4 72 48 24 (-3)) 5 60 . toPoint)
                (psVertexCoords polygon),
      testGroup
        "scale levels"
        [ testCase "one scale up enlarges the picture by the ratio of the star" $ do
            shipped <- loadFaces
            forM_ allTilings $ \tiling -> do
              let star = tilingStar tiling
                  (up, _) = tilingScale tiling
              forM_ (take 40 (concat (tilingCorners shipped tiling))) $ \point -> do
                let TonnetzPoint x y = drawPoint star point
                    TonnetzPoint x' y' = drawPoint star (applyMap up point)
                assertBool
                  (show (tiling, point))
                  (abs (x' - ratio tiling * x) < 1e-9 && abs (y' - ratio tiling * y) < 1e-9),
          testCase "going up and then down returns every point" $
            forM_ allTilings $ \tiling -> do
              let (up, down) = tilingScale tiling
              forM_ samplePoints $ \point -> do
                applyMap down (applyMap up point) @?= point
                applyMap up (applyMap down point) @?= point,
          testCase "a corner of Ammann–Beenker one scale up is again a corner" $ do
            shipped <- loadFaces
            let corners = Set.fromList (concat (substitutionTiles 4))
                moved = [applyMap inflate (toPoint coord) | face <- shipped, coord <- tfVertexCoords face]
            filter (`Set.notMember` corners) moved @?= [],
          testCase "at a level every corner sounds what the scaled corner sounded, folded" $ do
            shipped <- loadFaces
            forM_ allTilings $ \tiling ->
              forM_ allLevels $ \level -> do
                let faces = tilingFaces shipped tiling
                    computation =
                      computeSharpsTilingWith (levelChoice tiling level) I (72, 48, 24, -3) 60 faces
                forM_ (take 30 (tcPolygons computation)) $ \polygon ->
                  fmap toInteger (psMidiNotes polygon)
                    @?= fmap
                      ( foldNote
                          . signaturePitchAt (MkAxes4 72 48 24 (-3)) 5 60
                          . applyMap (levelMap tiling level)
                          . toPoint
                      )
                      (psVertexCoords polygon),
          testCase "level 0 changes nothing" $ do
            shipped <- loadFaces
            forM_ allTilings $ \tiling -> do
              let faces = tilingFaces shipped tiling
              computeSharpsTilingWith (levelChoice tiling 0) I (72, 48, 24, -3) 60 faces
                @?= computeSharpsTiling I (72, 48, 24, -3) 60 faces
        ]
    ]

-- | How much one scale up enlarges the picture of each tiling.
ratio :: TonnetzTiling -> Double
ratio TilingCutAndProject = 1 + sqrt 2
ratio TilingSubstitution = 1 + sqrt 2
ratio TilingOctagonsSquares = 1 + sqrt 2
ratio TilingPenrose = (1 + sqrt 5) / 2
ratio TilingTwelvefoldRhombs = 2 + sqrt 3
ratio TilingDodecagons = 2 + sqrt 3

axes :: [Axes4 Integer]
axes = [MkAxes4 1 0 0 0, MkAxes4 0 1 0 0, MkAxes4 0 0 1 0, MkAxes4 0 0 0 1]

samplePoints :: [Axes4 Integer]
samplePoints = [MkAxes4 a b c d | a <- [-2, 1], b <- [0, 3], c <- [-1, 2], d <- [-3, 1]]

loadFaces :: IO [TonnetzFace]
loadFaces = do
  faces <- loadAmmannBeeknerGeometry >>= either assertFailure pure
  assertBool "the geometry has no tiles" (not (null faces))
  pure faces

shippedTiles :: [TonnetzFace] -> Set.Set (Set.Set (Axes4 Integer))
shippedTiles = Set.fromList . fmap (Set.fromList . fmap toPoint . tfVertexCoords)

toPoint :: TonnetzCoordinate -> Axes4 Integer
toPoint (TonnetzCoordinate a b c d) =
  MkAxes4 (toInteger a) (toInteger b) (toInteger c) (toInteger d)

inside :: Star -> [Axes4 Integer] -> Bool
inside star tile =
  middle tpX * middle tpX + middle tpY * middle tpY <= pictureRadius * pictureRadius
  where
    drawn = fmap (drawPoint star) tile
    middle part = sum (fmap part drawn) / fromIntegral (length drawn)

rounded :: TonnetzPoint -> (Integer, Integer)
rounded (TonnetzPoint x y) = (round (x * 1e5), round (y * 1e5))

-- | The sides of a tile, each as its two ends in a fixed order.
edgesOf :: [Axes4 Integer] -> [(Axes4 Integer, Axes4 Integer)]
edgesOf tile =
  [ (min from to, max from to)
    | (from, to) <- zip tile (drop 1 tile <> take 1 tile)
  ]
