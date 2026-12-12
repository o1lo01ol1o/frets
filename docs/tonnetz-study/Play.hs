{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- Run from the repository root. See README.md for the Cabal command.
module Main (main) where

import Control.Monad (forM, forM_, when)
import Data.Aeson (Result (..), Value, encode, fromJSON, object, (.=))
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.HarmonicAnalysis.Playback
  ( RenderedChordSpan (..),
    RenderedPlayback (..),
    renderPlayback,
  )
import Data.List (findIndex, nub, sort, sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as UTF8
import qualified Data.Text.IO as Text
import Data.Tonnetz.Geometry (TonnetzPoint (..))
import Data.Tonnetz.Honeycomb (cornerPoint, hexagonCentre)
import Data.Tonnetz.SeventhChords
  ( Drawn (..),
    drawnCorner,
    drawnPoint,
    drawnTileCorners,
    kindSuffix,
    seventhTiles,
  )
import qualified Sound.MIDI.File.Load as Midi
import qualified Sound.MIDI.File.Save as Midi
import qualified Sound.MIDI.Parser.Report as Report
import Study
import System.Directory (createDirectoryIfMissing)
import qualified Tonnetz.Sevenths as S
import qualified Tonnetz.Triads as T
import qualified "base64-bytestring" Data.ByteString.Base64 as Base64

out :: FilePath
out = "generated/tonnetz-study/"

shown :: (Show a) => a -> Text
shown = Text.pack . show

-- Enharmonic display choices for this study.
pitch :: Integer -> Text
pitch n = ["C", "D♭", "D", "E♭", "E", "F", "F♯", "G", "A♭", "A", "B♭", "B"] !! fromInteger (n `mod` 12)

note :: Integer -> Text
note n = pitch n <> shown (n `div` 12 - 1)

triadName :: T.Triad -> Text
triadName t
  | T.triadRoot t `mod` 12 == 1 && not (T.triadMajor t) = "C♯m"
  | otherwise = pitch (T.triadRoot t) <> if T.triadMajor t then "" else "m"

-- Render the performance through the existing recording / MIDI boundary.
-- In legato mode the intersection of consecutive voicings is sustained.
render :: Bool -> [[Integer]] -> IO RenderedPlayback
render reattack parts = do
  let beat = if reattack then 375 else 600 :: Int
      frame i = i * beat
      changes = zip3 [0 ..] ([] : parts) (parts ++ [[]])
      intervals n
        | reattack = [(frame i, frame (i + 1)) | (i, _, ns) <- changes, n `elem` ns]
        | otherwise =
            zip
              [frame i | (i, ps, ns) <- changes, n `elem` ns, n `notElem` ps]
              [frame i | (i, ps, ns) <- changes, n `elem` ps, n `notElem` ns]
      switch t what n = (t, object ["at" .= t, "type" .= (what :: Text), "id" .= shown n, "notes" .= [n]])
      events =
        concat
          [ [switch a "chord-on" n, switch b "chord-off" n]
          | n <- nub (concat parts),
            (a, b) <- intervals n
          ]
      boundary k i = object ["at" .= frame i, "type" .= (k :: Text)]
      input =
        object
          [ "events"
              .= ( boundary "start" 0
                     : map snd (sortOn fst events)
                     ++ [boundary "stop" (length parts)]
                 ),
            "options" .= object ["tempoBpm" .= (if reattack then 80 else 100 :: Int)]
          ]
  case fromJSON input of
    Error msg -> fail msg
    Success req -> do
      score <- either (fail . show) pure (renderPlayback req)
      forM_ (zip [0 ..] parts) $ \(i, ns) -> do
        let t = toRational (frame i + 1) / 1000
        require
          "rendered notes"
          ( sort ns
              == sort
                [ fromIntegral n
                | e <- rpEvents score,
                  rcsOnsetSeconds e <= t,
                  t < rcsOnsetSeconds e + rcsDurationSeconds e,
                  n <- rcsMidiNotes e
                ]
          )
      pure score

writeMidi :: FilePath -> RenderedPlayback -> IO ()
writeMidi file score = do
  bytes <- either fail pure (Base64.decode (UTF8.encodeUtf8 (rpMidiBase64 score)))
  -- The renderer supplies EndOfTrack and the MIDI writer appends one.
  -- Round-trip the parsed events to give these clips one final marker.
  let Report.Cons warnings result = Midi.maybeFromByteString (BL.fromStrict bytes)
  require "MIDI warnings" (null warnings || warnings == ["EndOfTrack inside a track"])
  events <- either fail pure result
  let output = Midi.toByteString events
      Report.Cons problems check = Midi.maybeFromByteString output
  require "MIDI round-trip" (null problems && check == Right events)
  BL.writeFile (out ++ file ++ ".mid") output

type XY = (Int, Int)

xy :: TonnetzPoint -> XY
xy (TonnetzPoint x y) = (round (1000 * x), round (-1000 * y))

type Frame = (Int, XY, Text, [Integer])

record :: Bool -> [Frame] -> [FilePath] -> IO Value
record reattack frames files = do
  score <- render reattack [ns | (_, _, _, ns) <- frames]
  mapM_ (`writeMidi` score) files
  let seconds = realToFrac (rpTotalSeconds score) :: Double
      times =
        [ (seconds * fromIntegral i / fromIntegral (length frames), k, p, n, Text.unwords (map note (sort ns)))
        | (i, (k, p, n, ns)) <- zip [0 :: Int ..] frames
        ]
      hz n = 440 * 2 ** ((n - 69) / 12)
      tones =
        [ (realToFrac (rcsOnsetSeconds e) :: Double, realToFrac (rcsDurationSeconds e) :: Double, hz n)
        | e <- rpEvents score,
          n <- rcsPitches e
        ]
  pure $ object ["frames" .= times, "tones" .= tones, "seconds" .= seconds]

-- The smallest changed subword gives each available edit its button label.
describe :: (Eq a) => (a -> Text) -> [a] -> [a] -> Text
describe name p q =
  let common xs ys = length (takeWhile id (zipWith (==) xs ys))
      pre = common p q
      post = common (reverse p) (reverse q)
      middle xs = map name (drop pre (take (length xs - post) xs))
      phrase = Text.intercalate " · "
   in case (middle p, middle q, reverse (take pre p)) of
        ([], ns, prior : _) -> "+ " <> phrase ns <> " after " <> name prior
        (ns, [], _) -> "− " <> phrase ns
        (as, bs, _) -> phrase as <> " → " <> phrase bs

data Editor a = Editor
  { editorTitle :: Text,
    editorFaces :: [[a]],
    editorPaths :: [[a]],
    position :: a -> XY,
    nodeName :: a -> Text,
    realise :: [a] -> IO [[Integer]],
    passesPin :: [a] -> Bool,
    description :: [a] -> Text,
    midiNames :: [a] -> [FilePath],
    otherClass :: [a] -> Maybe (Text, Int)
  }

routes :: (Ord a) => Editor a -> IO Value
routes spec = do
  let paths = editorPaths spec
      faces = editorFaces spec
      pos = position spec
      name = nodeName spec
  let moves = neighboursIn faces paths
      sites = Set.fromList (concat paths)
      mesh = [map pos f | f <- faces, any (`Set.member` sites) f]
  items <- forM paths $ \p -> do
    notes <- realise spec p
    require "voiced every node" (length p == length notes)
    score <- record False [(1, pos v, name v, ns) | (v, ns) <- zip p notes] (midiNames spec p)
    let actions = [(describe name p (paths !! i), i, map pos f) | (f, i) <- moves p]
    pure $
      object
        [ "score" .= score,
          "lines" .= [map pos p],
          "edits" .= actions,
          "info" .= description spec p,
          "pin" .= passesPin spec p,
          "jump" .= otherClass spec p
        ]
  pure $
    object
      [ "title" .= editorTitle spec,
        "mesh" .= mesh,
        "items" .= items,
        "labels" .= [(pos v, name v) | v <- Set.toList sites]
      ]

pedal :: IO Value
pedal =
  let hex = T.MkHexagon 0 0
      sites =
        M.fromList
          ( (hub 60, (xy (hexagonCentre hex), "A°"))
              : [ (classes (T.triadNotes t), (xy (cornerPoint c), triadName t))
                | (c, t) <- zip (T.hexagonCorners hex) ring
                ]
          )
      voice [] = fail "empty path"
      voice (_ : xs) = scan [60, 64, 67] xs
      scan ns [] = pure [ns]
      scan ns (x : xs) = case transport ns x of
        Nothing -> fail "no voice-leading edge"
        Just next -> (ns :) <$> scan next xs
   in routes
        Editor
          { editorTitle = "C pedal",
            editorFaces = map toList (pedalCells 60),
            editorPaths = pedalPaths,
            position = fst . (sites M.!),
            nodeName = snd . (sites M.!),
            realise = voice,
            passesPin = const False,
            description = \p -> "C4 held · " <> shown (length p - 1) <> " moves",
            midiNames = \p -> ["c-pedal" | length p == 5],
            otherClass = const Nothing
          }

seventhName :: Drawn -> Text
seventhName v = pitch (S.voicingRoot (S.cornerVoicing 60 (drawnCorner v))) <> kindSuffix (drawnKind v)

sevenths :: IO Value
sevenths =
  let -- Rigidly turn the unrolled drawing so the cadence reads left to right.
      pos v =
        let TonnetzPoint x y = drawnPoint v
         in xy (TonnetzPoint ((4 * y - 3 * x) / 5) ((-4 * x - 3 * y) / 5))
      winds p = any (\v -> drawnKind v == S.MajorSeventh && drawnColumn v == 0 && drawnLine v == 0) p
      info p = shown (length p - 1) <> " moves · " <> if winds p then "one turn" else "no turn"
      files p = ["cadence" | length p == 5] ++ ["chromatic" | not (winds p)]
      jump p
        | winds p = (,) "No turn" <$> findIndex (not . winds) cadences
        | otherwise = Just ("One turn", 0)
   in routes
        Editor
          { editorTitle = "Cadence",
            editorFaces = map drawnTileCorners seventhTiles,
            editorPaths = cadences,
            position = pos,
            nodeName = seventhName,
            realise = pure . map sounding,
            passesPin = any dominant,
            description = info,
            midiNames = files,
            otherClass = jump
          }

clock :: IO Value
clock = do
  options <- forM (zip [0 :: Int ..] interlocks) $ \(i, (_, tracks)) -> do
    let pos = xy . starPoint
        paths = [map (pos . fst) ts ++ take 1 (map (pos . fst) ts) | ts <- tracks]
        schedule =
          [ (pulse, (k, pos p, triadName t, T.triadNotes t))
          | (k, (_, times), ts) <- zip3 [1 ..] loops tracks,
            (pulse, (p, t)) <- zip times ts
          ]
        common ts = Set.toList (foldr1 Set.intersection [Set.fromList (T.triadNotes t) | (_, t) <- ts])
    require "one common note per circuit" (all ((== 1) . length . common) tracks)
    score <- record True (map snd (sortOn fst schedule)) ["interlock" | i == 0]
    pure $
      object
        [ "score" .= score,
          "lines" .= paths,
          "info" .= Text.intercalate " / " (map note (concatMap common tracks))
        ]
  let sites = Set.fromList [p | (_, ts) <- interlocks, (p, _) <- concat ts]
      mesh = [map (xy . starPoint) f | f <- patch, any (`Set.member` sites) f]
  pure $ object ["title" .= ("12 pulses" :: Text), "mesh" .= mesh, "items" .= options]

ninthNames :: [[Integer]] -> [Text]
ninthNames notes =
  zipWith
    (\ns suffix -> pitch (minimum ns) <> suffix)
    notes
    (cycle ["maj9", "9", "m9", "m7♭9", "ø7♭9"])

-- Draw the two lines horizontally. At a triangle one line waits a beat.
-- Keep the repeated frame for the player, and one site for the drawing.
crossing :: IO Value
crossing = do
  Just bs <- pure ribbon
  Just notes <- pure ninths
  let strip = take 6 bs
      row y vs = zip (nub vs) [(i, y) | i <- [0, 1000 ..]]
      sites = row 1400 (map fst strip) ++ row 0 (map snd strip)
      pos = (M.fromList sites M.!)
      mesh = [map pos (nub [a, b, d, c]) | ((a, b), (c, d)) <- zip strip (drop 1 strip)]
  items <- forM (zip3 [0 ..] strip (ninthNames notes)) $ \(i, e@(a, b), title) -> do
    let path = crossAt strip i
        (x, y) = pos a
        (u, v) = pos b
        centre = ((x + u) `div` 2, (y + v) `div` 2)
        name = "crossing-" ++ show (i + 1)
    score <- record False [(1, pos d, seventhName d, sounding d) | d <- path] [name]
    pure $
      object
        [ "score" .= score,
          "lines" .= [map pos path],
          "rung" .= (centre, title),
          "info" .= ("Held · " <> Text.unwords (map note (Set.toList (held e)))),
          "slider" .= ("Cross at " <> title <> " · " <> seventhName a <> " → " <> seventhName b)
        ]
  pure $
    object
      [ "title" .= ("Crossing" :: Text),
        "mesh" .= mesh,
        "items" .= items,
        "labels" .= [(p, seventhName d) | (d, p) <- sites],
        "start" .= (2 :: Int)
      ]

-- A turn changes all five voices exactly once. Draw the voice that
-- changes at each step, using the five tips in tertian order.
wheel :: IO Value
wheel = do
  Just notes <- pure ninths
  (tips, faces) : _ <- pure suns
  render False notes >>= writeMidi "ninths"
  let project p =
        let TonnetzPoint x y = penrosePoint p
            a = -7 * pi / 10
         in xy (TonnetzPoint (cos a * x - sin a * y) (sin a * x + cos a * y))
      vertices = map project tips
      named = zip (ninthNames notes) notes
      turns = [(i, reverseIt) | i <- [0 .. 11 :: Int], reverseIt <- [False, True]]
  items <- forM turns $ \(i, reverseIt) -> do
    let order = if reverseIt then reverse else id
        walk = order (take 6 (drop (5 * i) named))
        delta = if reverseIt then -1 else 1
        buttons =
          [ (label, j)
          | (label, dest) <-
              [ ("Next turn" :: Text, (i + delta, reverseIt)),
                ("Reverse", (i, not reverseIt)),
                ("Previous turn", (i - delta, reverseIt))
              ],
            Just j <- [findIndex (== dest) turns]
          ]
    stops <- forM (zip3 [1 :: Int ..] walk (drop 1 walk)) $ \(j, (_, ns), (_, ms)) -> do
      let roles = zip vertices ["Root", "3rd", "5th", "7th", "9th"]
      [((p, role), a, b)] <- pure [(v, x, y) | (v, x, y) <- zip3 roles ns ms, x /= y]
      pure (p, (shown j <> " · " <> role, note a <> " → " <> note b))
    let sites = map fst stops
        points = drop 4 sites ++ sites
        frames = [(1, p, title, ns) | (p, (title, ns)) <- zip points walk]
    score <- record False frames ["ninths-turn" | (i, reverseIt) == (0, False)]
    pure $
      object
        [ "score" .= score,
          "lines" .= [points],
          "stops" .= stops,
          "info"
            .= ( (if reverseIt then "Up" else "Down")
                   <> " · turn "
                   <> shown (if reverseIt then 12 - i else i + 1)
                   <> " of 12"
               ),
          "buttons" .= buttons
        ]
  pure $ object ["title" .= ("Ninths" :: Text), "mesh" .= map (map project) faces, "items" .= items]

-- In contrary motion a five-step turn lowers a ninth by one semitone
-- and a seven-step turn raises a scale by one. Play just the moving
-- voices, with an open ninth to frame each end of the phrase.
contrary :: IO ()
contrary = do
  Just down <- pure ninths
  Just scales <- pure scaleWheel
  let up = reverse (map (map (+ 12)) scales)
      lower = map (map (subtract 12)) down
      frames = take 36 (zip lower up)
      changes (a, b) (c, d) = do
        [lo] <- pure (filter (`notElem` a) c)
        [hi] <- pure (filter (`notElem` b) d)
        pure [lo, hi]
      bookend (ns, scale) = ns ++ [minimum scale + 12]
  case (frames, reverse frames) of
    (start@(a, b) : _, end@(c, d) : _) -> do
      require "contrary fifths" (map (subtract 7) a == c && map (+ 5) b == d)
      Just linesOfTwo <- pure (sequence (zipWith changes frames (drop 1 frames)))
      render True ([bookend start] ++ linesOfTwo ++ [bookend end]) >>= writeMidi "five-seven"
    _ -> fail "empty contrary motion"
  render False (take 13 scales) >>= writeMidi "heptagram"

main :: IO ()
main = do
  checkStudy
  createDirectoryIfMissing True out
  modes <- sequence [crossing, wheel, pedal, sevenths, clock]
  contrary
  render False (map (sort . S.voicingNotes . S.cornerVoicing 60) (concat spiral)) >>= writeMidi "spiral"
  source <- Text.readFile "docs/tonnetz-study/Player.html.in"
  let dataText = UTF8.decodeUtf8 (BL.toStrict (encode modes))
  when (Text.count "__SCORE__" source /= 1 || Text.isInfixOf "<" dataText) (fail "unsafe score insertion")
  Text.writeFile (out ++ "tonnetz-paths.html") (Text.replace "__SCORE__" dataText source)
