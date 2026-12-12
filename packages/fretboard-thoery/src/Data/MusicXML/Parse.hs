{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Data.MusicXML.Parse
  ( MusicXmlError (..),
    ParsedMusicXml (..),
    VoiceData (..),
    VoiceNote (..),
    VoiceSummary (..),
    parseMusicXml,
    sliceVoiceNotes,
    voiceKeyText,
    noteEnd,
  )
where

import Data.Char (isSpace)
import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Modulation (Chromatic (..))
import Text.Read (readMaybe)
import Text.XML.Light
  ( Element (..),
    QName (qName),
    elContent,
    findAttr,
    findChild,
    findChildren,
    onlyElems,
    strContent,
    unqual,
  )
import qualified Text.XML.Light as XML

newtype MusicXmlError = MusicXmlError {unMusicXmlError :: Text}
  deriving (Eq, Show)

data ParsedMusicXml = ParsedMusicXml
  { pmVoices :: !(Map Text VoiceData),
    pmSummaries :: ![VoiceSummary]
  }
  deriving (Show, Eq)

data VoiceData = VoiceData
  { vdSummary :: !VoiceSummary,
    vdNotes :: ![VoiceNote]
  }
  deriving (Show, Eq)

data VoiceSummary = VoiceSummary
  { vsVoiceId :: !Text,
    vsPartId :: !Text,
    vsPartName :: !Text,
    vsVoiceNumber :: !Text,
    vsLabel :: !Text,
    vsNoteCount :: !Int,
    vsStart :: !Rational,
    vsEnd :: !Rational,
    vsTotalDuration :: !Rational,
    vsFirstMeasure :: !(Maybe Int),
    vsLastMeasure :: !(Maybe Int),
    vsLowestMidi :: !(Maybe Int),
    vsHighestMidi :: !(Maybe Int)
  }
  deriving (Show, Eq)

data VoiceNote = VoiceNote
  { vnIndex :: !Int,
    vnStart :: !Rational,
    vnDuration :: !Rational,
    vnMidi :: !Int,
    vnChromatic :: !Chromatic,
    vnPitchClass :: !Int,
    vnMeasure :: !Int,
    vnOctave :: !(Maybe Int),
    vnNoteName :: !Text,
    vnPartId :: !Text,
    vnPartName :: !Text,
    vnVoiceNumber :: !Text
  }
  deriving (Show, Eq)

data VoiceKey = VoiceKey
  { vkPartId :: !Text,
    vkVoiceNumber :: !Text
  }
  deriving (Eq, Ord, Show)

voiceKeyText :: VoiceKey -> Text
voiceKeyText VoiceKey {..} = vkPartId <> ":" <> vkVoiceNumber

data PartInfo = PartInfo
  { piId :: !Text,
    piName :: !Text
  }
  deriving (Show, Eq)

data PartState = PartState
  { psDivisions :: !Int,
    psVoiceOffsets :: !(Map VoiceKey Rational),
    psVoiceLastStarts :: !(Map VoiceKey Rational),
    psVoiceNotes :: !(Map VoiceKey [VoiceNote]),
    psVoiceCounters :: !(Map VoiceKey Int),
    psVoiceOrder :: ![VoiceKey],
    psLastMeasure :: !Int
  }

parseMusicXml :: Text -> Either MusicXmlError ParsedMusicXml
parseMusicXml rawText =
  case parseXmlStrict rawText of
    Nothing ->
      Left $
        MusicXmlError "Unable to parse MusicXML document"
    Just root ->
      let partInfos = Map.fromList [(piId info, info) | info <- extractPartInfos root]
          partElems = zip [0 ..] (findChildren (unqual "part") root)
          (voiceMap, order) =
            foldl'
              ( \(accMap, accOrder) (idx, partEl) ->
                  let partId = partIdentifier idx partEl
                      partInfo =
                        Map.findWithDefault
                          PartInfo {piId = partId, piName = partId}
                          partId
                          partInfos
                      parsed = parsePart partInfo partEl
                      combinedMap = Map.unionWith (<>) accMap (psVoiceNotes parsed)
                      newOrder = accOrder <> psVoiceOrder parsed
                   in (combinedMap, newOrder)
              )
              (Map.empty, [])
              partElems
          distinctOrder = deduplicate order
          voiceDatas =
            fmap
              ( \key ->
                  let voiceNotes = Map.findWithDefault [] key voiceMap
                      summary = summarizeVoice key voiceNotes (Map.lookup (vkPartId key) partInfos)
                   in (voiceKeyText key, VoiceData {vdSummary = summary, vdNotes = voiceNotes})
              )
              distinctOrder
          voiceMapFinal = Map.fromList voiceDatas
          summaries = fmap (vdSummary . snd) voiceDatas
       in Right
            ParsedMusicXml
              { pmVoices = voiceMapFinal,
                pmSummaries = summaries
              }

sliceVoiceNotes :: VoiceData -> Rational -> Rational -> [VoiceNote]
sliceVoiceNotes VoiceData {..} start duration
  | duration <= 0 = vdNotes
  | otherwise =
      let endTime = start + duration
       in filter (\note -> vnStart note < endTime && noteEnd note > start) vdNotes

noteEnd :: VoiceNote -> Rational
noteEnd VoiceNote {..} = vnStart + vnDuration

parsePart :: PartInfo -> Element -> PartState
parsePart PartInfo {..} partEl =
  foldl' processMeasure initialState (zip [1 ..] (findChildren (unqual "measure") partEl))
  where
    initialState =
      PartState
        { psDivisions = 1,
          psVoiceOffsets = Map.empty,
          psVoiceLastStarts = Map.empty,
          psVoiceNotes = Map.empty,
          psVoiceCounters = Map.empty,
          psVoiceOrder = [],
          psLastMeasure = 0
        }

    processMeasure :: PartState -> (Int, Element) -> PartState
    processMeasure state (seqIndex, measureEl) =
      let newDivisions =
            fromMaybe (psDivisions state) (extractDivisions measureEl)
          declaredNumber = extractMeasureNumber measureEl
          measureNumber =
            fromMaybe
              (max (psLastMeasure state + 1) seqIndex)
              declaredNumber
          noteElements = onlyElems (elContent measureEl)
          stateWithMeasure =
            state
              { psDivisions = newDivisions,
                psLastMeasure = measureNumber
              }
       in foldl' (processElement newDivisions measureNumber) stateWithMeasure noteElements

    processElement :: Int -> Int -> PartState -> Element -> PartState
    processElement divisions measureNumber state el
      | elementName el == "note" = processNote divisions measureNumber state el
      | otherwise = state

    processNote :: Int -> Int -> PartState -> Element -> PartState
    processNote divisions measureNumber state noteEl =
      let rawVoice = textChild "voice" noteEl
          voiceNumber =
            case rawVoice of
              Nothing -> "1"
              Just txt | T.null (T.strip txt) -> "1"
              Just txt -> T.strip txt
          voiceKey = VoiceKey {vkPartId = piId, vkVoiceNumber = voiceNumber}
          durationValue = fromMaybe 0 (intChild "duration" noteEl)
          durationBeats =
            if divisions > 0
              then fromIntegral durationValue / fromIntegral divisions
              else 0
          isChord = anyChildNamed "chord" noteEl
          isRest = anyChildNamed "rest" noteEl
          currentOffset = Map.findWithDefault 0 voiceKey (psVoiceOffsets state)
          startTime =
            if isChord
              then Map.findWithDefault currentOffset voiceKey (psVoiceLastStarts state)
              else currentOffset
          nextOffset =
            if isChord
              then currentOffset
              else currentOffset + durationBeats
          stateWithVoiceOrder =
            if Map.member voiceKey (psVoiceOffsets state)
              then state
              else
                state
                  { psVoiceOrder = psVoiceOrder state <> [voiceKey]
                  }
          stateOffsets =
            stateWithVoiceOrder
              { psVoiceOffsets = Map.insert voiceKey nextOffset (psVoiceOffsets stateWithVoiceOrder),
                psVoiceLastStarts = Map.insert voiceKey startTime (psVoiceLastStarts stateWithVoiceOrder)
              }
       in if isRest
            then stateOffsets
            else
              case parsePitch noteEl of
                Nothing -> stateOffsets
                Just pitchInfo ->
                  let (midiValue, chromatic, pitchClass, octave, noteLabel) = pitchInfo
                      (noteIndex, counters') =
                        let currentIndex = Map.findWithDefault 0 voiceKey (psVoiceCounters stateOffsets)
                         in (currentIndex, Map.insert voiceKey (currentIndex + 1) (psVoiceCounters stateOffsets))
                      voiceNote =
                        VoiceNote
                          { vnIndex = noteIndex,
                            vnStart = startTime,
                            vnDuration = durationBeats,
                            vnMidi = midiValue,
                            vnChromatic = chromatic,
                            vnPitchClass = pitchClass,
                            vnMeasure = measureNumber,
                            vnOctave = octave,
                            vnNoteName = noteLabel,
                            vnPartId = piId,
                            vnPartName = piName,
                            vnVoiceNumber = voiceNumber
                          }
                      updatedNotes =
                        Map.insertWith
                          (flip (++))
                          voiceKey
                          [voiceNote]
                          (psVoiceNotes stateOffsets)
                   in stateOffsets
                        { psVoiceNotes = updatedNotes,
                          psVoiceCounters = counters'
                        }

    extractMeasureNumber :: Element -> Maybe Int
    extractMeasureNumber measureEl =
      case findAttr (unqual "number") measureEl of
        Nothing -> Nothing
        Just raw ->
          let trimmed = T.strip (T.pack raw)
           in case readMaybe (T.unpack trimmed) of
                Just value | value > 0 -> Just value
                _ -> Nothing

extractPartInfos :: Element -> [PartInfo]
extractPartInfos root =
  case findChild (unqual "part-list") root of
    Nothing -> []
    Just partList ->
      mapMaybe parseScorePart (findChildren (unqual "score-part") partList)
  where
    parseScorePart el = do
      ident <- fmap T.pack (findAttr (unqual "id") el)
      let partName =
            case textChild "part-name" el of
              Just nameTxt | not (T.null (T.strip nameTxt)) -> T.strip nameTxt
              _ -> ident
      pure PartInfo {piId = ident, piName = partName}

partIdentifier :: Int -> Element -> Text
partIdentifier idx partEl =
  case findAttr (unqual "id") partEl of
    Nothing -> fallback
    Just attr ->
      let trimmed = T.strip (T.pack attr)
       in if T.null trimmed then fallback else trimmed
  where
    fallback = T.pack ("part-" <> show (idx + 1))

parsePitch ::
  Element ->
  Maybe (Int, Chromatic, Int, Maybe Int, Text)
parsePitch noteEl = do
  pitchEl <- findChild (unqual "pitch") noteEl
  stepTxt <- textChild "step" pitchEl
  octaveVal <- intChild "octave" pitchEl
  let alterVal = fromMaybe 0 (intChild "alter" pitchEl)
      baseSemitone =
        case T.toUpper (T.strip stepTxt) of
          "C" -> 0
          "D" -> 2
          "E" -> 4
          "F" -> 5
          "G" -> 7
          "A" -> 9
          "B" -> 11
          _ -> 0
      totalSemitone = baseSemitone + alterVal
      pitchClass = mod12 totalSemitone
      chromatic = toEnum pitchClass
      midiValue = (octaveVal + 1) * 12 + pitchClass
      noteLabel = formatPitchLabel stepTxt alterVal octaveVal
  pure (midiValue, chromatic, pitchClass, Just octaveVal, noteLabel)

summarizeVoice ::
  VoiceKey ->
  [VoiceNote] ->
  Maybe PartInfo ->
  VoiceSummary
summarizeVoice voiceKey notes mbInfo =
  let partId = vkPartId voiceKey
      partName =
        maybe partId piName mbInfo
      voiceNumber = vkVoiceNumber voiceKey
      voiceId = voiceKeyText voiceKey
      noteCount = length notes
      (startTime, endTime, totalDur) =
        if null notes
          then (0, 0, 0)
          else
            let starts = fmap vnStart notes
                ends = fmap noteEnd notes
             in (minimum starts, maximum ends, sum (fmap vnDuration notes))
      midiValues = fmap vnMidi notes
      measureValues = fmap vnMeasure notes
      lowestMidi = if null midiValues then Nothing else Just (minimum midiValues)
      highestMidi = if null midiValues then Nothing else Just (maximum midiValues)
      firstMeasure = if null measureValues then Nothing else Just (minimum measureValues)
      lastMeasure = if null measureValues then Nothing else Just (maximum measureValues)
      label =
        T.intercalate
          " • "
          [partName, "Voice " <> voiceNumber]
   in VoiceSummary
        { vsVoiceId = voiceId,
          vsPartId = partId,
          vsPartName = partName,
          vsVoiceNumber = voiceNumber,
          vsLabel = label,
          vsNoteCount = noteCount,
          vsStart = startTime,
          vsEnd = endTime,
          vsTotalDuration = totalDur,
          vsFirstMeasure = firstMeasure,
          vsLastMeasure = lastMeasure,
          vsLowestMidi = lowestMidi,
          vsHighestMidi = highestMidi
        }

extractDivisions :: Element -> Maybe Int
extractDivisions measureEl = do
  attributes <- findChild (unqual "attributes") measureEl
  intChild "divisions" attributes

mod12 :: Int -> Int
mod12 n =
  let r = n `mod` 12
   in if r < 0 then r + 12 else r

formatPitchLabel :: Text -> Int -> Int -> Text
formatPitchLabel stepTxt alterVal octaveVal =
  let accidental
        | alterVal < 0 = T.replicate (abs alterVal) "b"
        | alterVal > 0 = T.replicate alterVal "#"
        | otherwise = ""
   in T.concat
        [ T.toUpper (T.strip stepTxt),
          accidental,
          T.pack (show octaveVal)
        ]

textChild :: String -> Element -> Maybe Text
textChild name el =
  case findChild (unqual name) el of
    Nothing -> Nothing
    Just child ->
      let txt = stripText (strContent child)
       in if T.null txt then Nothing else Just txt

intChild :: String -> Element -> Maybe Int
intChild name el =
  textChild name el >>= readMaybe . T.unpack

anyChildNamed :: String -> Element -> Bool
anyChildNamed name el =
  any ((== name) . elementName) (findChildren (unqual name) el)

elementName :: Element -> String
elementName = qName . elName

stripText :: String -> Text
stripText = T.strip . T.pack

parseXmlStrict :: Text -> Maybe Element
parseXmlStrict txt
  | T.all isSpace txt = Nothing
  | otherwise = XML.parseXMLDoc (T.unpack txt)

deduplicate :: (Ord a) => [a] -> [a]
deduplicate =
  snd
    . foldl'
      ( \(seen, acc) item ->
          if Map.member item seen
            then (seen, acc)
            else (Map.insert item () seen, acc <> [item])
      )
      (Map.empty, [])
