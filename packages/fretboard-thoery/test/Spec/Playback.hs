module Spec.Playback (tests) where

import Data.Aeson (eitherDecodeStrict)
import qualified Data.ByteString.Char8 as B
import Data.HarmonicAnalysis.Playback
  ( LoopMeter (..),
    MidiNote (..),
    PlaybackError (..),
    PlaybackOptions (..),
    PlaybackRequest (..),
    QuantizationGrid (..),
    RecordingEvent,
    RenderedChordSpan (..),
    RenderedPlayback (..),
    VoicedNote (..),
    assignBendChannels,
    assignMpeChannels,
    mpeKeyAndBend,
    noteBend,
    renderPlayback,
  )
import Control.Monad (forM_)
import Data.List (nub)
import Data.Maybe (isJust, isNothing)
import Data.Ratio ((%))
import qualified Data.ByteString.Base64 as Base64
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Playback"
    [ testCase "a recording keeps the tuning of its notes" $
        case renderPlayback (PlaybackRequest tunedEvents defaultOptions) of
          Left err -> assertFailure $ "Unexpected error: " <> show err
          Right playback ->
            case rpEvents playback of
              [chord] -> do
                rcsMidiNotes chord @?= [60, 64, 67, 71]
                rcsPitches chord @?= [60, 63.86314, 67.01955, 70.88269]
                -- No keys were given, so each is the nearest note.
                rcsKeys chord @?= [60, 64, 67, 71]
              other -> assertFailure $ "Expected one chord, got " <> show (length other),
      testCase "a recording keeps the notes equal temperament gives" $
        case renderPlayback (PlaybackRequest driftedEvents defaultOptions) of
          Left err -> assertFailure $ "Unexpected error: " <> show err
          Right playback ->
            fmap (\chord -> (rcsMidiNotes chord, rcsKeys chord)) (rpEvents playback)
              @?= [([62, 70], [60, 72])],
      testCase "a recording must give one key for each note" $
        (eitherDecodeStrict (B.pack "[{\"type\":\"chord-on\",\"at\":0,\"id\":\"c\",\"notes\":[60,64],\"keys\":[60]}]") :: Either String [RecordingEvent])
          @?= Left "Error in $[0]: Chord-on event must give one key for each note",
      testCase "an MPE note is the note equal temperament gives it, bent the whole way" $ do
        -- 48 semitones are 8192 bend steps.
        mpeKeyAndBend (MidiNote 71 (-11.731) 71) @?= (71, -20)
        mpeKeyAndBend (MidiNote 71 (-11.731) 72) @?= (72, -191)
        mpeKeyAndBend (MidiNote 62 14.5 60) @?= (60, 366)
        -- A key MIDI cannot send, or one out of the bend's reach: the nearest note.
        mpeKeyAndBend (MidiNote 100 25 140) @?= (100, 43)
        mpeKeyAndBend (MidiNote 100 25 (-3)) @?= (100, 43)
        mpeKeyAndBend (MidiNote 100 25 40) @?= (100, 43),
      testCase "MPE gives every note a channel of its own, tuned or not" $ do
        let voiced = assignMpeChannels [(0, 480, note) | note <- pureMajorSeventh]
        fmap vnChannel voiced @?= [1, 2, 3, 4]
        fmap vnKey voiced @?= [60, 64, 67, 71]
        fmap vnNewBend voiced @?= [Nothing, Just (-23), Just 3, Just (-20)],
      testCase "MPE takes the channel silent longest and bends it only when the bend changes" $ do
        let voiced =
              assignMpeChannels
                ( [(0, 100 + fromIntegral member, MidiNote 60 10 60) | member <- [1 .. 15 :: Int]]
                    <> [(200, 300, MidiNote 62 10 62), (200, 300, MidiNote 64 20 64)]
                )
        -- Channel 1 fell silent first and is already bent by 10 cents.
        fmap (\note -> (vnChannel note, vnNewBend note)) (drop 15 voiced)
          @?= [(1, Nothing), (2, Just 34)],
      testCase "with all fifteen MPE channels sounding, a note shares the closest and nothing is retuned" $ do
        let held = [(0, 480, MidiNote (fromIntegral (40 + n)) (fromIntegral n * 3) (40 + n)) | n <- [1 .. 15 :: Int]]
            voiced = assignMpeChannels (held <> [(10, 480, MidiNote 70 31 70)])
        length (nub (fmap vnChannel (take 15 voiced))) @?= 15
        -- The channel bent by 30 cents is the closest to 31.
        fmap (\note -> (vnChannel note, vnKey note, vnNewBend note)) (drop 15 voiced)
          @?= [(10, 70, Nothing)],
      testCase "the MPE file declares its channels, sets a range of 48 and bends before each note" $
        case renderPlayback (PlaybackRequest driftedEvents defaultOptions) of
          Left err -> assertFailure $ "Unexpected error: " <> show err
          Right playback -> do
            let bytes = B.unpack (decodeBase64 (rpMidiMpeBase64 playback))
                slice = fmap toEnum
                found numbers = isJust (findSlice (slice numbers) bytes)
                -- 62.145 sent as 60: 2.145 semitones of 48.
                bend = 8192 + 366
            assertBool "the first channel declares fifteen member channels" $
              found [0xB0, 101, 0, 0, 100, 6, 0, 6, 15] || found [0xB0, 101, 0, 0, 0xB0, 100, 6, 0, 0xB0, 6, 15]
            assertBool "the member channel gets a range of 48 semitones" $
              found [0xB1, 101, 0, 0, 100, 0, 0, 6, 48] || found [0xB1, 101, 0, 0, 0xB1, 100, 0, 0, 0xB1, 6, 48]
            case (findSlice (slice [0xE1, bend `mod` 128, bend `div` 128]) bytes, findSlice (slice [0x91, 60]) bytes) of
              (Just bentAt, Just startsAt) ->
                assertBool "the bend comes first" (bentAt < startsAt)
              other -> assertFailure $ "bend and note not both found: " <> show other
            assertBool "the standard file declares no MPE channels" $
              let standard = B.unpack (decodeBase64 (rpMidiBase64 playback))
               in isNothing (findSlice (slice [0xB0, 101, 0, 0, 100, 6]) standard)
                    && isNothing (findSlice (slice [0xB0, 101, 0, 0, 0xB0, 100, 6]) standard),
      testCase "a pitch outside the keyboard is refused" $
        (eitherDecodeStrict (B.pack "[{\"type\":\"chord-on\",\"at\":0,\"id\":\"c\",\"notes\":[127.6]}]") :: Either String [RecordingEvent])
          @?= Left "Error in $[0]: Invalid MIDI note (expected 0-127): 127.6",
      testCase "notes without tuning stay on the first channel, unbent" $
        fmap (\note -> (vnChannel note, vnNewBend note)) (assignBendChannels [(0, 480, plain 60), (0, 480, plain 64)])
          @?= [(0, Nothing), (0, Nothing)],
      testCase "each tuning in a chord gets its own bent channel" $ do
        let voiced = assignBendChannels [(0, 480, note) | note <- pureMajorSeventh]
        fmap vnChannel (take 1 voiced) @?= [0]
        length (nub (fmap vnChannel voiced)) @?= 4
        assertBool "no bent note uses the first or the drum channel" $
          all ((`notElem` [0, 9]) . vnChannel) (drop 1 voiced)
        fmap vnNewBend (drop 1 voiced) @?= fmap (Just . noteBend) (drop 1 pureMajorSeventh)
        noteBend (MidiNote 64 (-13.686) 64) @?= -561,
      testCase "notes with one tuning share a channel, which is bent once" $ do
        let voiced = assignBendChannels [(0, 480, MidiNote 62 (-31.174) 62), (0, 480, MidiNote 74 (-31.174) 74)]
        length (nub (fmap vnChannel voiced)) @?= 1
        fmap vnNewBend voiced @?= [Just (noteBend (MidiNote 62 (-31.174) 62)), Nothing],
      testCase "a new tuning takes the channel silent longest" $ do
        let voiced =
              assignBendChannels
                [ (0, 100, MidiNote 60 10 60),
                  (0, 300, MidiNote 62 20 62),
                  (400, 500, MidiNote 64 30 64)
                ]
        -- Channels 1 and 2 have sounded; the third note takes one never used.
        fmap vnChannel voiced @?= [1, 2, 3],
      testCase "with every channel sounding, a note joins the closest bend and nothing is retuned" $ do
        let notes = [(0, 480, MidiNote (fromIntegral (40 + n)) (fromIntegral n * 2) (40 + n)) | n <- [1 .. 15 :: Int]]
            voiced = assignBendChannels notes
        length (nub (fmap vnChannel (take 14 voiced))) @?= 14
        fmap (\note -> (vnChannel note, vnNewBend note)) (drop 14 voiced)
          @?= [(vnChannel (voiced !! 13), Nothing)],
      testCase "the MIDI file bends a channel before the tuned note starts on it" $
        case renderPlayback (PlaybackRequest tunedEvents defaultOptions) of
          Left err -> assertFailure $ "Unexpected error: " <> show err
          Right playback -> do
            let bytes = B.unpack (decodeBase64 (rpMidiBase64 playback))
                bend = 8192 + noteBend (MidiNote 64 (-13.686) 64)
                bendMessage = fmap toEnum [0xE1, bend `mod` 128, bend `div` 128]
                noteMessage = fmap toEnum [0x91, 64]
            case (findSlice bendMessage bytes, findSlice noteMessage bytes) of
              (Just bentAt, Just startsAt) ->
                assertBool "the bend comes first" (bentAt < startsAt)
              found -> assertFailure $ "bend and note not both found: " <> show found,
      testCase "the MIDI file of a recording without tuning has its notes and sets no bend range" $
        case renderPlayback (PlaybackRequest simpleEvents defaultOptions) of
          Left err -> assertFailure $ "Unexpected error: " <> show err
          Right playback -> do
            let bytes = B.unpack (decodeBase64 (rpMidiBase64 playback))
            forM_ [60, 64, 67] $ \note -> do
              assertBool ("note " <> show note <> " starts") $
                isJust (findSlice (fmap toEnum [0x90, note]) bytes)
              assertBool ("note " <> show note <> " ends") $
                isJust (findSlice (fmap toEnum [0x80, note]) bytes)
            forM_ [1 .. 15] $ \channel ->
              assertBool ("channel " <> show channel <> " gets no bend range") $
                isNothing (findSlice (fmap toEnum [0xB0 + channel, 101, 0]) bytes),
      testCase "rejects empty recording" $
        renderPlayback (PlaybackRequest [] defaultOptions)
          @?= Left PlaybackErrorEmpty,
      testCase "requires start event" $
        renderPlayback (PlaybackRequest missingStartEvents defaultOptions)
          @?= Left PlaybackErrorMissingStart,
      testCase "produces timeline without quantisation" $
        case renderPlayback (PlaybackRequest simpleEvents defaultOptions) of
          Left err -> assertFailure $ "Unexpected error: " <> show err
          Right playback -> assertSimplePlayback playback,
      testCase "applies sixteenth-note quantisation" $
        case
            renderPlayback
              ( PlaybackRequest
                  quantizedEvents
                  defaultOptions {playbackQuantization = Just QuantizeSixteenth}
              )
          of
            Left err -> assertFailure $ "Unexpected error: " <> show err
            Right playback -> assertQuantizedPlayback playback,
      testCase "applies quarter-note quantisation" $
        case
            renderPlayback
              ( PlaybackRequest
                  quarterEvents
                  defaultOptions {playbackQuantization = Just QuantizeQuarter}
              )
          of
            Left err -> assertFailure $ "Unexpected error: " <> show err
            Right playback -> assertQuarterPlayback playback,
      testCase "pads loop to full measures" $
        case
            renderPlayback
              ( PlaybackRequest
                  simpleEvents
                  defaultOptions
                    { playbackLoopMeter = Just LoopMeter {meterBeats = 4, meterBeatUnit = 4}
                    }
              )
          of
            Left err -> assertFailure $ "Unexpected error: " <> show err
            Right playback -> rpTotalSeconds playback @?= 2
    ]

assertSimplePlayback :: RenderedPlayback -> Assertion
assertSimplePlayback playback = do
  assertBool "Expected non-empty MIDI payload" (not (T.null (rpMidiBase64 playback)))
  rpTotalSeconds playback @?= 1 % 2
  rpEvents playback @?= [RenderedChordSpan (T.pack "c1") 0 (1 % 2) [60, 64, 67] [60, 64, 67] [60, 64, 67]]

assertQuantizedPlayback :: RenderedPlayback -> Assertion
assertQuantizedPlayback playback = do
  rpTotalSeconds playback @?= 1 % 2
  rpEvents playback
    @?= [RenderedChordSpan (T.pack "c2") (1 % 4) (1 % 4) [60, 64, 67] [60, 64, 67] [60, 64, 67]]

assertQuarterPlayback :: RenderedPlayback -> Assertion
assertQuarterPlayback playback = do
  rpTotalSeconds playback @?= 101 % 100
  rpEvents playback
    @?= [RenderedChordSpan (T.pack "c3") 0 (1 % 1) [60, 64, 67] [60, 64, 67] [60, 64, 67]]

defaultOptions :: PlaybackOptions
defaultOptions =
  PlaybackOptions
    { playbackQuantization = Nothing,
      playbackLoopMeter = Nothing,
      playbackTempoBpm = Nothing,
      playbackWindow = Nothing
    }

plain :: Int -> MidiNote
plain note = MidiNote (fromIntegral note) 0 note

-- | C, E, G and B in the ratios 8:10:12:15.
pureMajorSeventh :: [MidiNote]
pureMajorSeventh = [MidiNote 60 0 60, MidiNote 64 (-13.686) 64, MidiNote 67 1.955 67, MidiNote 71 (-11.731) 71]

tunedEvents :: [RecordingEvent]
tunedEvents =
  decodeEvents $
    B.pack
      "[\
      \ {\"type\":\"start\",\"at\":0},\
      \ {\"type\":\"chord-on\",\"at\":0,\"id\":\"c1\",\"notes\":[60,63.86314,67.01955,70.88269]},\
      \ {\"type\":\"chord-off\",\"at\":500,\"id\":\"c1\"},\
      \ {\"type\":\"stop\",\"at\":500}\
      \]"

-- | Two notes far from the start of a pure tiling: each sounds near one note
--   and is the corner equal temperament calls another.
driftedEvents :: [RecordingEvent]
driftedEvents =
  decodeEvents $
    B.pack
      "[\
      \ {\"type\":\"start\",\"at\":0},\
      \ {\"type\":\"chord-on\",\"at\":0,\"id\":\"c1\",\"notes\":[62.145,69.6],\"keys\":[60,72]},\
      \ {\"type\":\"chord-off\",\"at\":500,\"id\":\"c1\"},\
      \ {\"type\":\"stop\",\"at\":500}\
      \]"

decodeBase64 :: T.Text -> B.ByteString
decodeBase64 = either (error . ("not base64: " <>)) id . Base64.decode . TE.encodeUtf8

-- | Where a run of bytes first appears.
findSlice :: String -> String -> Maybe Int
findSlice wanted = go 0
  where
    go _ [] = Nothing
    go at rest@(_ : more)
      | take (length wanted) rest == wanted = Just at
      | otherwise = go (at + 1) more

simpleEvents :: [RecordingEvent]
simpleEvents =
  decodeEvents $
    B.pack
      "[\
      \ {\"type\":\"start\",\"at\":0},\
      \ {\"type\":\"chord-on\",\"at\":0,\"id\":\"c1\",\"notes\":[60,64,67]},\
      \ {\"type\":\"chord-off\",\"at\":500,\"id\":\"c1\"},\
      \ {\"type\":\"stop\",\"at\":500}\
      \]"

missingStartEvents :: [RecordingEvent]
missingStartEvents =
  decodeEvents $
    B.pack
      "[\
      \ {\"type\":\"chord-on\",\"at\":0,\"id\":\"c1\",\"notes\":[60,64,67]},\
      \ {\"type\":\"chord-off\",\"at\":500,\"id\":\"c1\"},\
      \ {\"type\":\"stop\",\"at\":500}\
      \]"

quantizedEvents :: [RecordingEvent]
quantizedEvents =
  decodeEvents $
    B.pack
      "[\
      \ {\"type\":\"start\",\"at\":0},\
      \ {\"type\":\"chord-on\",\"at\":200,\"id\":\"c2\",\"notes\":[60,64,67]},\
      \ {\"type\":\"chord-off\",\"at\":450,\"id\":\"c2\"},\
      \ {\"type\":\"stop\",\"at\":450}\
      \]"

quarterEvents :: [RecordingEvent]
quarterEvents =
  decodeEvents $
    B.pack
      "[\
      \ {\"type\":\"start\",\"at\":0},\
      \ {\"type\":\"chord-on\",\"at\":10,\"id\":\"c3\",\"notes\":[60,64,67]},\
      \ {\"type\":\"chord-off\",\"at\":1010,\"id\":\"c3\"},\
      \ {\"type\":\"stop\",\"at\":1010}\
      \]"

decodeEvents :: B.ByteString -> [RecordingEvent]
decodeEvents bytes =
  case eitherDecodeStrict bytes of
    Left err -> error $ "Failed to decode events: " <> err
    Right events -> events
