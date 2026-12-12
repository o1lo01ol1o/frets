{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Data.HarmonicAnalysis.FFI where

import Data.Aeson (FromJSON, ToJSON (toJSON))
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.HarmonicAnalysis.API.Handlers
import Data.HarmonicAnalysis.API.Types
import Data.HarmonicAnalysis.Playback
  ( PlaybackRequest,
    RenderedPlayback,
  )
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import Foreign.C.String (CString, newCString, peekCString)
import Foreign.C.Types (CInt (..))
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)

foreign export ccall hs_load_resources :: CString -> IO CInt
foreign export ccall hs_analyze :: CString -> IO CString
foreign export ccall hs_voice_leading :: CString -> IO CString
foreign export ccall hs_scale_notes :: CString -> IO CString
foreign export ccall hs_fretboard_occurrences :: CString -> IO CString
foreign export ccall hs_fretboard_chord_names :: CString -> IO CString
foreign export ccall hs_fretboard_optimal_tuning :: CString -> IO CString
foreign export ccall hs_tonnetz_options :: IO CString
foreign export ccall hs_tonnetz_tiling :: CString -> IO CString
foreign export ccall hs_tonnetz_recording_render :: CString -> IO CString
foreign export ccall hs_musicxml_search :: CString -> IO CString
foreign export ccall hs_musicxml_lookup :: CString -> IO CString
foreign export ccall hs_musicxml_render :: CString -> IO CString

{-# NOINLINE serverContextRef #-}
serverContextRef :: IORef (Maybe ServerContext)
serverContextRef = unsafePerformIO (newIORef Nothing)

hs_load_resources :: CString -> IO CInt
hs_load_resources bundlePathPtr = do
  bundlePath <- peekCString bundlePathPtr
  let geometryPath = bundlePath </> bundleGeometryFileName
      catalogPath = bundlePath </> bundleCatalogFileName
  hasCatalog <- doesFileExist catalogPath
  result <-
    loadServerContextFromPaths
      geometryPath
      (if hasCatalog then Just catalogPath else Nothing)
  case result of
    Left _ -> do
      writeIORef serverContextRef Nothing
      pure 0
    Right (ctx, _) -> do
      writeIORef serverContextRef (Just ctx)
      pure 1

hs_analyze :: CString -> IO CString
hs_analyze = runJsonEndpoint handleAnalyze

hs_voice_leading :: CString -> IO CString
hs_voice_leading = runJsonEndpoint handleVoiceLeading

hs_scale_notes :: CString -> IO CString
hs_scale_notes = runJsonEndpoint handleScaleNotes

hs_fretboard_occurrences :: CString -> IO CString
hs_fretboard_occurrences = runJsonEndpoint handleFretboardOccurrences

hs_fretboard_chord_names :: CString -> IO CString
hs_fretboard_chord_names = runJsonEndpoint handleFretboardChordNames

hs_fretboard_optimal_tuning :: CString -> IO CString
hs_fretboard_optimal_tuning = runJsonEndpoint handleOptimalTuning

hs_tonnetz_options :: IO CString
hs_tonnetz_options = runNoArgEndpoint handleTonnetzOptions

hs_tonnetz_tiling :: CString -> IO CString
hs_tonnetz_tiling = runContextJsonEndpoint handleTonnetzTiling

hs_tonnetz_recording_render :: CString -> IO CString
hs_tonnetz_recording_render = runJsonEndpoint handleTonnetzRecordingRender

hs_musicxml_search :: CString -> IO CString
hs_musicxml_search = runContextJsonEndpoint handleMusicXmlSearch

hs_musicxml_lookup :: CString -> IO CString
hs_musicxml_lookup = runContextJsonEndpoint handleMusicXmlLookup

hs_musicxml_render :: CString -> IO CString
hs_musicxml_render = runContextJsonEndpoint handleMusicXmlRender

runJsonEndpoint ::
  (FromJSON req, ToJSON resp) =>
  (req -> IO (Either ApiError resp)) ->
  CString ->
  IO CString
runJsonEndpoint endpoint reqPtr = do
  requestBytes <- readStrictCString reqPtr
  case Aeson.eitherDecodeStrict' requestBytes of
    Left err ->
      encodeError (ApiError ApiBadRequest (fromString err))
    Right request ->
      endpoint request >>= encodeResult

runContextJsonEndpoint ::
  (FromJSON req, ToJSON resp) =>
  (ServerContext -> req -> IO (Either ApiError resp)) ->
  CString ->
  IO CString
runContextJsonEndpoint endpoint reqPtr = do
  mContext <- readIORef serverContextRef
  case mContext of
    Nothing ->
      encodeError (ApiError ApiInternalError (Text.pack "Bridge resources are not loaded"))
    Just ctx -> do
      requestBytes <- readStrictCString reqPtr
      case Aeson.eitherDecodeStrict' requestBytes of
        Left err ->
          encodeError (ApiError ApiBadRequest (fromString err))
        Right request ->
          endpoint ctx request >>= encodeResult

runNoArgEndpoint ::
  ToJSON resp =>
  IO (Either ApiError resp) ->
  IO CString
runNoArgEndpoint action =
  action >>= encodeResult

readStrictCString :: CString -> IO ByteString
readStrictCString = BS.packCString

encodeResult :: ToJSON a => Either ApiError a -> IO CString
encodeResult (Left err) = encodeError err
encodeResult (Right value) =
  newCString . BL8.unpack $ Aeson.encode (toJSON value)

encodeError :: ApiError -> IO CString
encodeError =
  newCString . BL8.unpack . Aeson.encode . apiErrorValue

fromString :: String -> Text
fromString = Text.pack
