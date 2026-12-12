-- Finite experiments for the Tonnetz research note. No new board is registered.
module Study
  ( checkStudy,
    Chord,
    classes,
    ring,
    hub,
    pedalCells,
    pedalPaths,
    transport,
    cadence,
    cadences,
    edits,
    neighboursIn,
    dominant,
    ascending,
    guide,
    spiral,
    ninths,
    scaleWheel,
    ribbon,
    crossAt,
    held,
    sounding,
    suns,
    penrosePoint,
    interlocks,
    loops,
    starPoint,
    patch,
    around,
    require,
  )
where

import Control.Monad (foldM, forM_, guard, unless)
import Data.Foldable (toList)
import Data.Graph (flattenSCC, stronglyConnComp)
import Data.List (findIndices, inits, sort, stripPrefix, tails)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Set (Set, (\\))
import qualified Data.Set as Set
import Data.Tonnetz.Geometry (TonnetzPoint)
import Data.Tonnetz.SeventhChords
  ( Drawn (..),
    DrawnTile (..),
    drawnCorner,
    drawnNeighbours,
    drawnTileCorners,
    seventhTiles,
  )
import Data.Tonnetz.Tilings
  ( TonnetzTiling (TilingPenrose, TilingTwelvefoldRhombs),
    drawPoint,
    tilingCorners,
    tilingStar,
  )
import qualified Tonnetz.Diatonic as D
import Tonnetz.Inflation (turnFive, turnTwelve)
import Tonnetz.Lattice (Axes4 (..), addAxes, label, zeroAxes)
import qualified Tonnetz.Sevenths as S
import qualified Tonnetz.Triads as T
import Tonnetz.Walk (applyMap, corners, negateAxes, walkEnd)

require :: String -> Bool -> IO ()
require message ok = unless ok (fail message)

type Chord = Set Integer

type Graph a = M.Map a (Set a)

type Face = NonEmpty Chord

classes :: [Integer] -> Chord
classes = Set.fromList . map (`mod` 12)

-- All transpositions of stacks of k thirds in one major scale.
palette :: Int -> Set Chord
palette k =
  Set.fromList
    [ classes [base + D.realise D.major i | i <- take k [d, d + 2 ..]]
    | d <- [0 .. 6],
      base <- [0 .. 11]
    ]

-- The arrow retains the moving pitch and the signed small interval.
step :: Chord -> Chord -> Maybe (Integer, Integer)
step a b = do
  [x] <- pure (Set.toList (a \\ b))
  [y] <- pure (Set.toList (b \\ a))
  let delta = (y - x + 6) `mod` 12 - 6
  guard (abs delta <= 2)
  pure (x, delta)

transport :: [Integer] -> Chord -> Maybe [Integer]
transport notes target = do
  (x, delta) <- step (classes notes) target
  pure [if n `mod` 12 == x then n + delta else n | n <- notes]

graph :: Set Chord -> Graph Chord
graph vertices = M.fromSet (\a -> Set.filter (isJust . step a) vertices) vertices

adj :: (Ord a) => Graph a -> a -> [a]
adj g v = Set.toList (M.findWithDefault Set.empty v g)

around :: [a] -> [(a, a)]
around xs = zip xs (drop 1 xs ++ take 1 xs)

-- Generate each chordless 3- or 4-cycle exactly once. Start at its least
-- vertex and go first to the lesser of the two neighbours on the boundary.
cells :: Graph Chord -> [Face]
cells g = do
  a <- M.keys g
  b : later <- tails (filter (> a) (adj g a))
  d <- later
  if d `elem` adj g b
    then pure (a :| [b, d])
    else do
      c <- adj g b
      guard (c > a && c `notElem` adj g a && c `elem` adj g d)
      pure (a :| [b, c, d])

ordered :: (Ord a) => (a, a) -> (a, a)
ordered (a, b) = (min a b, max a b)

boundary :: (Ord a) => [a] -> Set (a, a)
boundary = Set.fromList . map ordered . around

connected :: (Ord a) => Graph a -> Bool
connected g = case M.lookupMin g of
  Nothing -> False
  Just (v, _) -> go Set.empty [v] == M.keysSet g
  where
    go seen [] = seen
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = go (Set.insert x seen) (adj g x ++ xs)

-- The link of a vertex has one edge for each consecutive pair of incident
-- edges on a face. Counting incidences alone misses pinched vertices.
linkCycle :: Graph Chord -> [Face] -> Chord -> Bool
linkCycle g faces a =
  let link =
        M.fromListWith
          Set.union
          [ (u, Set.singleton v)
          | face <- faces,
            let es = Set.toList (boundary (toList face)),
            let ns = [if x == a then y else x | (x, y) <- es, x == a || y == a],
            (u, v) <- around ns
          ]
   in M.keys link == adj g a && all ((== 2) . Set.size) link && connected link

-- Propagate orientations from a face. Neighbours must traverse each
-- shared edge in opposite directions, and all faces must be reached.
orientable :: [Face] -> Bool
orientable [] = False
orientable faces@(start : _) = go M.empty [(start, True)]
  where
    incidences =
      M.fromListWith
        (++)
        [(ordered e, [(f, e)]) | f <- faces, e <- around (toList f)]
    go seen [] = M.size seen == length faces
    go seen ((f, b) : rest) = case M.lookup f seen of
      Just c -> b == c && go seen rest
      Nothing ->
        go
          (M.insert f b seen)
          ( [ (h, if e == d then not b else b)
            | e <- around (toList f),
              (h, d) <- M.findWithDefault [] (ordered e) incidences,
              h /= f
            ]
              ++ rest
          )

-- The list order tracks individual voices, even when their chord roles change.
closes :: Face -> Bool
closes f@(a :| _) = foldM transport voices (map snd (around (toList f))) == Just voices
  where
    voices = Set.toList a

checkSurface :: Int -> (Int, Int, Int, Int) -> IO ()
checkSurface k expected = do
  let g = graph (palette k)
      fs = cells g
      es = [(a, b) | a <- M.keys g, b <- adj g a, a < b]
      counts = M.fromListWith (+) [(e, 1 :: Int) | f <- fs, e <- Set.toList (boundary (toList f))]
      sizes =
        ( M.size g,
          length es,
          length (filter ((== 3) . length) fs),
          length (filter ((== 4) . length) fs)
        )
  require "unexpected cell counts" (sizes == expected)
  require "Euler characteristic" (M.size g + length fs == length es)
  require "notes held" (and [Set.size (foldr1 Set.intersection f) == k + 2 - length f | f <- fs])
  require "edge incidence" (counts == M.fromList [(e, 2) | e <- es])
  require "link or connectivity" (connected g && all (linkCycle g fs) (M.keys g))
  require "orientation or voice transport" (orientable fs && all closes fs)
  putStrLn ("Stack size " ++ show k ++ " (vertices, edges, triangles, squares) " ++ show sizes)

-- A refinement of the honeycomb. Each site is named by the common tone.
ringAt :: Integer -> [T.Triad]
ringAt pitch = map (T.triadAt pitch) (T.hexagonCorners (T.MkHexagon 0 0))

ring :: [T.Triad]
ring = ringAt 60

hub :: Integer -> Chord
hub pitch = classes [pitch - 3, pitch, pitch + 3]

pedalCells :: Integer -> [Face]
pedalCells pitch = [f | f <- cells (graph (palette 3)), hub pitch `elem` f]

-- A downbeat at the first triad, and a fixed sense of rotation. The
-- inner path replaces a contiguous section between two spokes.
pedalPaths :: [[Chord]]
pedalPaths = case map triad ring of
  [] -> []
  rim@(first : rest) ->
    let c = hub 60
        neighbours = adj (graph (palette 3)) c
     in (rim ++ [first])
          : [ first : before ++ [x, c, y] ++ after ++ [first]
            | (before, x : xs) <- zip (inits rest) (tails rest),
              x `elem` neighbours,
              y : after <- tails xs,
              y `elem` neighbours
            ]

triad :: T.Triad -> Chord
triad = classes . T.triadNotes

seventh :: S.Corner -> Chord
seventh = classes . S.voicingNotes . S.cornerVoicing 60

shapes :: [S.TileShape]
shapes = [S.TriangleBelow, S.TriangleAbove, S.SquareOfFifth, S.SquareOfThird, S.SquareOfRoots]

kinds :: [S.Kind]
kinds = [S.MajorSeventh, S.DominantSeventh, S.MinorSeventh, S.HalfDiminished]

-- Compare two independently constructed boundaries, ignoring only cyclic
-- starting point, orientation and octave.
checkBoards :: IO ()
checkBoards = do
  let refined = concatMap pedalCells [0 .. 11]
  require
    "diminished subdivision"
    ( Set.fromList refined == Set.fromList (cells (graph (palette 3)))
        && length refined == 48
    )
  forM_ [0 .. 11] $ \p -> do
    let rim = map triad (ringAt p)
        oddEdges =
          M.keysSet $
            M.filter odd $
              M.fromListWith
                (+)
                [(e, 1 :: Int) | f <- pedalCells p, e <- Set.toList (boundary (toList f))]
    require
      "rim"
      ( oddEdges == boundary rim
          && all (Set.member p) (hub p : rim)
          && sort (map length (pedalCells p)) == [3, 3, 4, 4]
      )
  require
    "pedal loops"
    ( length pedalPaths == 7
        && all (\xs -> foldM transport [60, 64, 67] (drop 1 xs) == Just [60, 64, 67]) pedalPaths
    )
  let g = graph (palette 4)
      fs = cells g
      reps =
        [ S.MkCorner k (S.MkCell x S.RootLowest)
        | k <- kinds,
          x <- [0 .. 11]
        ]
      extracted =
        [ map seventh (S.tileCorners (S.MkTile q (S.MkCell x S.RootLowest)))
        | q <- shapes,
          x <- [0 .. 11]
        ]
  require "seventh edges" (g == M.fromList [(seventh c, Set.fromList (map seventh (S.neighbours c))) | c <- reps])
  require
    "seventh faces"
    ( Set.fromList (map boundary extracted)
        == Set.fromList (map (boundary . toList) fs)
    )
  let triangles = [(foldr1 Set.intersection f, Set.fromList (toList f)) | f <- fs, length f == 3]
      ts = [T.MkTriad r q | r <- [0 .. 11], q <- [False, True]]
  require "triangle labels" (Set.fromList (map fst triangles) == Set.fromList (map triad ts))
  forM_ ts $ \t -> do
    let x = triad t
        neighbours = [y | (y, _) <- triangles, Set.size (Set.intersection x y) == 2]
        moves = [T.First, T.Second, T.Third]
    require "PLR adjacency" (Set.fromList neighbours == Set.fromList [triad (T.transform e t) | e <- moves])
    forM_ moves $ \e -> do
      let y = triad (T.transform e t)
          meeting = [a | (z, a) <- triangles, z == x || z == y]
      case meeting of
        [a, b] -> do
          let pivots = Set.intersection a b
              links = [(u, v) | u <- Set.toList a, v <- adj g u, Set.member v b]
              orbit kind = Set.fromList [seventh (S.MkCorner kind (S.MkCell i S.RootLowest)) | i <- [0 .. 11]]
          require "PLR bridges" $ case e of
            T.First -> Set.null pivots && length links == 2
            T.Second -> Set.size pivots == 1 && pivots `Set.isSubsetOf` orbit S.MajorSeventh
            T.Third -> Set.size pivots == 1 && pivots `Set.isSubsetOf` orbit S.MinorSeventh
        _ -> fail "expected two distinct triangles"

-- Match one oriented boundary arc, replacing it by its complement. Keep
-- the face as the witness. The prefix and suffix are literally unchanged.
edits :: (Eq a) => [[a]] -> [a] -> [([a], [a])]
edits faces path = do
  (pre, rest@(x : _)) <- zip (inits path) (tails path)
  f <- faces
  guard (x `elem` f)
  order <- [f, reverse f]
  let (end, start) = break (== x) order
      boundaryPath = start ++ end
  (arc, y : after) <- zip (inits boundaryPath) (tails boundaryPath)
  guard (not (null arc))
  Just suffix <- pure (stripPrefix (arc ++ [y]) rest)
  pure (f, pre ++ [x] ++ reverse after ++ [y] ++ suffix)

-- A finite family of permitted performances, e.g. all the simple paths
-- that fit a fixed time budget and pass through a required chord.
neighboursIn :: (Ord a) => [[a]] -> [[a]] -> [a] -> [([a], Int)]
neighboursIn faces paths =
  let indices = M.fromList (zip paths [0 ..])
   in \p -> [(f, i) | (f, q) <- edits faces p, Just i <- [M.lookup q indices]]

checkEdits :: (Ord a) => [[a]] -> [[a]] -> [Int] -> Int -> IO ()
checkEdits faces paths sizes count = do
  let moves = neighboursIn faces paths
      arcs = Set.fromList [(i, f, j) | (i, p) <- zip [0 ..] paths, (f, j) <- moves p]
      components = stronglyConnComp [(p, i, map snd (moves p)) | (i, p) <- zip [0 ..] paths]
  require
    "reversible edits"
    ( Set.size arcs == 2 * count
        && all (\(i, f, j) -> i /= j && Set.member (j, f, i) arcs) arcs
    )
  require "reachability" (sort (map (length . flattenSCC) components) == sizes)

-- Enumerate simple paths on the cylinder while retaining the drawn lift.
cadence :: Int -> [NonEmpty Drawn]
cadence n = go n Set.empty (Drawn S.MinorSeventh 2 4)
  where
    end = drawnCorner (Drawn S.MajorSeventh 0 0)
    go remaining past here
      | remaining < 0 || Set.member c past = []
      | c == end = [here :| [] | remaining == 0]
      | remaining == 0 = []
      | otherwise =
          [ NE.cons here rest
          | there <- drawnNeighbours here,
            rest <- go (remaining - 1) (Set.insert c past) there
          ]
      where
        c = drawnCorner here

dominant :: Drawn -> Bool
dominant d = drawnCorner d == drawnCorner (Drawn S.DominantSeventh 1 2)

cadences :: [[Drawn]]
cadences = concatMap (map toList . cadence) [4 .. 6]

-- A Fano line consists of the root, third and seventh in a single key.
diatonic :: [(Chord, Chord)]
diatonic =
  [ (classes (map readStep [0, 2, 6]), classes (map readStep [0, 2, 4, 6]))
  | r <- [0 .. 6],
    let readStep j = D.realise D.major (r + j)
  ]

guide :: Integer -> Integer -> [Chord]
guide a b = [full | (shell, full) <- diatonic, a /= b, Set.fromList [a, b] `Set.isSubsetOf` shell]

ascending :: S.Corner -> [S.Corner]
ascending c = [d | d <- S.neighbours c, seventh d `elem` map snd diatonic, height d > height c]
  where
    height = sum . S.voicingNotes . S.cornerVoicing 60

spiral :: [[S.Corner]]
spiral = take 29 (iterate (>>= ascending) [S.MkCorner S.MajorSeventh (S.MkCell 0 S.RootLowest)])

checkPaths :: IO ()
checkPaths = do
  let faces = map drawnTileCorners seventhTiles
      drawnEdges = Set.unions (map boundary faces)
  checkEdits (map toList (pedalCells 60)) pedalPaths [7] 9
  checkEdits faces cadences [1, 42] 66
  checkEdits faces (filter (any dominant) cadences) [19] 26
  require "shortest" (all (null . cadence) [0 .. 3])
  forM_ [(4, 1, 1, 1), (5, 8, 4, 8), (6, 34, 14, 33)] $ \(n, total, pinned, winding) -> do
    let ps = cadence n
        stats =
          ( length ps,
            length (filter (any dominant) ps),
            length (filter ((== 0) . drawnLine . NE.last) ps)
          )
    require "cadence counts" (stats == (total, pinned, winding))
    require "line lifts" (all ((`elem` [0, 4]) . drawnLine . NE.last) ps)
    require
      "drawn patch"
      ( and
          [ Set.member (ordered e) drawnEdges
          | path <- ps,
            e <- zip (toList path) (NE.tail path)
          ]
      )
    putStrLn (show n ++ " moves (all, pinned G7, winding -1) " ++ show stats)
  let degrees = map (D.realise D.major) [0 .. 6]
  require "Fano pairs" (and [length (guide a b) == 1 | a <- degrees, b <- degrees, a < b])
  require
    "guide-tone cadence"
    ( concat [guide a b | (a, b) <- zip [2, 5, 11] [5, 11, 4]]
        == map classes [[2, 5, 9, 0], [7, 11, 2, 5], [0, 4, 7, 11]]
    )
  let at i = [c | (j, [c]) <- zip [0 :: Int ..] spiral, i == j]
  require "one ascending lift" (all ((== 1) . length) spiral)
  require
    "inversion spiral"
    ( and
        [ at (7 * i) == [S.MkCorner S.MajorSeventh (S.MkCell (3 * fromIntegral i) v)]
        | (i, v) <- zip [0 .. 4] (iterate S.lowestBefore S.RootLowest)
        ]
    )
  require
    "in-key ascent"
    ( map seventh (take 7 (concat spiral))
        == map (snd . (diatonic !!)) [0, 2, 4, 6, 1, 3, 5]
    )
  require
    "cadence is a reversed ascent"
    ( map (map drawnCorner . toList) (cadence 4)
        == [reverse (take 5 (concat spiral))]
    )

type Point = Axes4 Integer

-- Mark an edge whenever the union of its endpoints is a stack with
-- one more voice. Join the two marked edges across each face. Retain the
-- edges themselves as states, since several can have the same union.
type Link = (Chord, Chord)

together :: Link -> Chord
together = uncurry Set.union

track :: Int -> Maybe (Graph Link)
track k = do
  let g = graph (palette k)
      larger = palette (k + 1)
      marked =
        Set.fromList
          [ (a, b)
          | a <- M.keys g,
            b <- adj g a,
            a < b,
            Set.member (together (a, b)) larger
          ]
      across f = do
        [e, h] <- pure (Set.toList (Set.intersection marked (boundary (toList f))))
        pure [(e, Set.singleton h), (h, Set.singleton e)]
  cycleGraph <- M.fromListWith Set.union . concat <$> traverse across (cells g)
  guard (M.keysSet cycleGraph == marked && all ((== 2) . Set.size) cycleGraph && connected cycleGraph)
  pure cycleGraph

-- Follow the unique descending neighbour. The order of the changed
-- voices is a result of the search.
descend :: Graph Chord -> Int -> [Integer] -> Maybe [[Integer]]
descend g = go
  where
    go :: Int -> [Integer] -> Maybe [[Integer]]
    go 0 ns = Just [ns]
    go k ns = do
      [next] <- pure [vs | c <- adj g (classes ns), Just vs <- [transport ns c], sum vs < sum ns]
      (ns :) <$> go (k - 1) next

ninths :: Maybe [[Integer]]
ninths = descend (graph (palette 5)) 60 [60 + D.realise D.major i | i <- [0, 2 .. 8]]

scaleWheel :: Maybe [[Integer]]
scaleWheel = descend (graph (palette 7)) 84 [60 + D.realise D.major i | i <- [0 .. 6]]

checkTracks :: IO ()
checkTracks = do
  forM_ [3, 4, 6] $ \k -> do
    Just t <- pure (track k)
    let g = graph (palette (k + 1))
        sizes = M.fromListWith (+) [(together e, 1 :: Int) | e <- M.keys t]
        next e = [f | f <- adj t e, Just (_, -1) <- [step (together e) (together f)]]
        oneLine =
          M.fromList
            [ ( seventh (drawnCorner v),
                Set.fromList
                  [seventh (drawnCorner d) | d <- drawnNeighbours v, drawnLine d == 0]
              )
            | kind <- kinds,
              col <- [0 .. 11],
              let v = Drawn kind col 0
            ]
        neighbours c =
          if k == 3
            then M.findWithDefault Set.empty c oneLine
            else Set.fromList (adj g c)
    require
      "marked circuit"
      ( M.size t == 12 * (k + 1)
          && M.keysSet sizes == M.keysSet g
          && all (== if k == 6 then 7 else 1) sizes
          && all ((== 1) . length . next) (M.keys t)
      )
    require
      "adjacent unions"
      ( and
          [ Set.map together ns == neighbours (together e)
          | (e, ns) <- M.toList t
          ]
      )
    putStrLn ("Stack size " ++ show k ++ " gives a circuit of " ++ show (M.size t) ++ " marked edges")
  Just down <- pure scaleWheel
  let changes = [findIndices id (zipWith (/=) x y) | (x, y) <- zip down (drop 1 down)]
  require
    "seven-pointed star"
    ( changes == concat (replicate 12 [[6], [2], [5], [1], [4], [0], [3]])
        && and (zipWith (\x y -> map (subtract 1) x == y) down (drop 7 down))
    )

-- A bridge is an existing single-voice edge from one line to the next.
-- Its two ends sound a ninth chord in union and a triad in intersection.
type Bridge = (Drawn, Drawn)

sounding :: Drawn -> [Integer]
sounding = sort . S.voicingNotes . S.cornerVoicing 60 . drawnCorner

held :: Bridge -> Chord
held (a, b) = Set.intersection (Set.fromList (sounding a)) (Set.fromList (sounding b))

joined :: Bridge -> Chord
joined (a, b) = classes (sounding a ++ sounding b)

bridges :: Integer -> [Bridge]
bridges col = [(a, b) | k <- kinds, let a = Drawn k col 0, b <- drawnNeighbours a, drawnLine b == 1]

ribbon :: Maybe [Bridge]
ribbon = ninths >>= traverse at
  where
    at ns = do
      [e] <- pure [e | e <- bridges (minimum ns - 60), joined e == classes ns]
      pure e

crossAt :: [Bridge] -> Int -> [Drawn]
crossAt strip i = map fst (take (i + 1) strip) ++ map snd (drop i strip)

checkRibbon :: IO ()
checkRibbon = do
  let turns = concatMap bridges [0 .. 11]
      tiles =
        [ drawnTileCorners (DrawnTile q col line)
        | q <- shapes,
          col <- [0 .. 11],
          line <- [0, 1]
        ]
      strip = [t | t <- tiles, Set.fromList (map drawnLine t) == Set.fromList [0, 1]]
      across t =
        [ (a, b)
        | (p, q) <- around t,
          drawnLine p /= drawnLine q,
          let (a, b) = if drawnLine p == 0 then (p, q) else (q, p)
        ]
      pairs = [ordered (joined e, joined f) | t <- strip, [e, f] <- [across t]]
      g = graph (palette 5)
  require
    "unions and intersections"
    ( length turns == 60
        && all ((== 3) . Set.size . held) turns
        && Set.fromList (map joined turns) == palette 5
        && Set.fromList (map (classes . Set.toList . held) turns) == palette 3
    )
  require
    "the dual circuit visits every face once"
    ( length strip == 60
        && length pairs == 60
        && sort pairs == [(a, b) | a <- M.keys g, b <- adj g a, a < b]
    )
  Just bs <- pure ribbon
  Just ns <- pure ninths
  let rowMove a b = a == b || b `elem` drawnNeighbours a
      core = classes . Set.toList . held
      coreMove a b = a == b || isJust (step a b)
  forM_ (zip ns bs) $ \(notes, (a, b)) -> do
    require
      "open ninth"
      ( length notes == 5
          && Set.fromList (take 4 notes ++ map (subtract 12) (drop 4 notes))
            == Set.fromList (sounding a ++ sounding b)
      )
  forM_ (zip bs (drop 1 bs)) $ \(e@(a, b), f@(c, d)) -> do
    require "projection of a ninth step" (rowMove a c && rowMove b d && coreMove (core e) (core f))
    let rim = Set.fromList [a, b, c, d]
    require
      "one tile per step"
      ( length
          [ ()
          | col <- [drawnColumn a, drawnColumn a + 1, drawnColumn a - 1],
            q <- shapes,
            line <- [0, 1],
            Set.fromList (drawnTileCorners (DrawnTile q col line)) == rim
          ]
          == 1
      )
  let paths = map (crossAt (take 6 bs)) [0 .. 5]
  require
    "six performances"
    ( Set.size (Set.fromList paths) == 6
        && and [rowMove a b | p <- paths, (a, b) <- zip p (drop 1 p)]
    )

penrosePoint :: Point -> TonnetzPoint
penrosePoint = drawPoint (tilingStar TilingPenrose)

-- Five actual spokes of a Penrose sun. A pentagram overlay between
-- their tips selects voices across the underlying rhombus edges.
suns :: [([Point], [[Point]])]
suns = do
  let tiles = tilingCorners [] TilingPenrose
      rays = take 5 (iterate (applyMap turnFive) (MkAxes4 1 0 0 0))
  directions <- [rays, map negateAxes rays]
  centre <- Set.toList (Set.fromList (concat tiles))
  let near = filter (elem centre) tiles
      spokes = Set.unions (map boundary near)
  guard (length near == 5 && all ((== 4) . length) near)
  let tips = map (addAxes centre) directions
  guard (all (\v -> Set.member (ordered (centre, v)) spokes) tips)
  guard (all (\(u, v) -> any (\f -> u `elem` f && v `elem` f) near) (around tips))
  pure (tips, near)

checkNinths :: IO ()
checkNinths = do
  let g = graph (palette 5)
  require "ninths graph" (M.size g == 60 && all ((== 2) . Set.size) g && connected g)
  Just ns <- pure ninths
  let roles = [findIndices id (zipWith (/=) x y) | (x, y) <- zip ns (drop 1 ns)]
  require "pentagram" (roles == concat (replicate 12 [[3], [1], [4], [2], [0]]))
  require
    "ninths winding"
    ( Set.fromList (map classes ns) == M.keysSet g
        && and (zipWith (\x y -> map (subtract 1) x == y) ns (drop 5 ns))
    )
  require "Penrose suns" (length suns == 8)
  putStrLn ("Ninths form a 60-cycle. Five-spoke Penrose sites " ++ show (length suns))

starPoint :: Point -> TonnetzPoint
starPoint = drawPoint (tilingStar TilingTwelvefoldRhombs)

patch :: [[Point]]
patch = tilingCorners [] TilingTwelvefoldRhombs

onPatch :: [Point] -> Bool
onPatch = (`Set.isSubsetOf` edges) . boundary
  where
    edges = Set.unions (map boundary patch)

-- At pulse i, move in direction zeta^i. The corner just before that move
-- supplies the sound. The second player enters three pulses later.
direction :: Int -> Point
direction i = foldr (const (applyMap turnTwelve)) (MkAxes4 1 0 0 0) [1 .. i `mod` 12]

rhythm :: [Int]
rhythm = [0, 1, 2, 6, 7, 8]

loops :: [(Point, [Int])]
loops = [(direction 3, rhythm), (zeroAxes, map (+ 3) rhythm)]

-- Every starting corner and orientation of the extracted PLR hexagon.
readings :: [[T.Triad]]
readings =
  [ ys ++ xs
  | order <- [ring, reverse ring],
    (xs, ys) <- zip (inits order) (tails order),
    not (null ys)
  ]

-- Four basis values are forced by the first three steps of one loop and
-- the first step of the other. Check the remaining eight constraints too.
candidates :: [(Point, [[(Point, T.Triad)]])]
candidates = do
  left <- readings
  right <- readings
  a : b : c : _ <- pure (deltas left)
  d : _ <- pure (deltas right)
  let w = MkAxes4 a b c d
  tracks <-
    sequence
      [ do
          let steps = map direction times
          guard (map (label w) steps == deltas ts)
          pure
            [ (p, T.MkTriad (64 + label w p) (T.triadMajor t))
            | (p, t) <- zip (corners steps origin) ts
            ]
      | ((origin, times), ts) <- zip loops [left, right]
      ]
  pure (w, tracks)
  where
    deltas ts = [T.triadRoot y - T.triadRoot x | (x, y) <- around ts]

interlocks :: [(Point, [[(Point, T.Triad)]])]
interlocks =
  [ (w, tracks)
  | (w, tracks) <- candidates,
    all
      ((== 1) . Set.size)
      (M.fromListWith Set.union [(p, Set.singleton t) | (p, t) <- concat tracks])
  ]

checkStudy :: IO ()
checkStudy = do
  checkSurface 3 (36, 84, 24, 24)
  checkSurface 4 (48, 108, 24, 36)
  checkSurface 6 (72, 156, 24, 60)
  checkNinths
  checkTracks
  checkRibbon
  let diminished = Set.fromList [classes [r, r + 3, r + 6, r + 9] | r <- [0 .. 11]]
      extra = cells (graph (Set.union (palette 4) diminished))
      counts = M.fromListWith (+) [(e, 1 :: Int) | f <- extra, e <- Set.toList (boundary (toList f))]
  require
    "branched diminished sevenths"
    (M.fromListWith (+) [(n, 1 :: Int) | n <- M.elems counts] == M.fromList [(2, 24), (3, 84), (4, 24)])
  checkBoards
  checkPaths
  require
    "rhythm"
    ( Set.fromList (concatMap snd loops) == Set.fromList [0 .. 11]
        && sum (map (length . snd) loops) == 12
    )
  forM_ loops $ \(origin, times) -> do
    let steps = map direction times
    require "closed and playable" (walkEnd steps origin == origin && onPatch (corners steps origin))
    case steps of
      a : b : c : _ -> do
        let u = addAxes origin b
            v = addAxes origin (addAxes a c)
            (old, new) = if u `elem` concat patch then (u, v) else (v, u)
            cellsHere = filter (elem old) patch
            rim = Set.fromList (corners steps origin)
        require
          "three rhombi"
          ( length cellsHere == 3
              && all ((== 4) . length) cellsHere
              && Set.fromList (concat cellsHere) == Set.insert old rim
              && new `notElem` concat patch
          )
        require
          "flip by a semitone"
          ( label (MkAxes4 0 (-4) (-3) (-4)) new
              == 1 + label (MkAxes4 0 (-4) (-3) (-4)) old
          )
      _ -> fail "short loop"
  require
    "one shared point"
    ( Set.size
        ( Set.fromList
            (concat [corners (map direction times) origin | (origin, times) <- loops])
        )
        == 11
    )
  require "pitch and quality constraints" (length candidates == 8 && length interlocks == 4)
  let other = [0, 1, 4, 5, 8, 9]
      walk = map direction other
  require
    "closed but absent"
    ( sort (other ++ map (+ 2) other) == [0 .. 11]
        && walkEnd walk zeroAxes == zeroAxes
        && not (any (onPatch . corners walk) (Set.fromList (concat patch)))
    )
  putStrLn ("Shared PLR readings " ++ show (map fst interlocks))
