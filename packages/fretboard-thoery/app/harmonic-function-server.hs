{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import qualified Data.Aeson as Aeson
import Data.HarmonicAnalysis.API.Handlers
import Data.HarmonicAnalysis.API.Types
import Data.HarmonicAnalysis.Playback
  ( PlaybackRequest,
    RenderedPlayback,
  )
import Data.Tonnetz.Sequencer
  ( TonnetzSequencerApplyRequest,
    TonnetzSequencerResponse,
    TonnetzSequencerState,
  )
import Data.Maybe (fromMaybe)
import Data.MusicXML.Catalog (catalogSize)
import Control.Monad.IO.Class (liftIO)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setPort)
import Network.Wai.Middleware.Cors
  ( CorsResourcePolicy (..),
    cors,
    corsRequestHeaders,
    simpleCorsResourcePolicy,
  )
import Servant
  ( Get,
    Handler,
    JSON,
    Post,
    Proxy (..),
    ReqBody,
    Server,
    ServerError (..),
    err400,
    err500,
    serve,
    throwError,
    (:<|>) (..),
    type (:>),
  )
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

main :: IO ()
main = do
  port <- maybe defaultPort parsePort <$> lookupEnv "PORT"
  catalogPathEnv <- lookupEnv "MUSIC21_CATALOG_PATH"
  contextResult <- loadServerContext catalogPathEnv
  (context, warnings) <-
    case contextResult of
      Left err ->
        fail (show err)
      Right loaded ->
        pure loaded
  mapM_ (putStrLn . ("Warning: " <>) . show) warnings
  case scCatalog context of
    Nothing ->
      putStrLn "MusicXML catalog unavailable; MusicXML endpoints will return errors."
    Just catalog ->
      putStrLn $
        "Loaded music21 catalog with "
          <> show (catalogSize catalog)
          <> " pieces from "
          <> fromMaybe defaultCatalogPath catalogPathEnv
  putStrLn $ "Starting harmonic-function server on port " <> show port
  runSettings (setPort port defaultSettings) $
    corsMiddleware (serve harmonicAPI (server context))
  where
    parsePort :: String -> Int
    parsePort str =
      case readMaybe str of
        Just p | p > 0 -> p
        _ -> defaultPort

    defaultPort :: Int
    defaultPort = 8081

    corsMiddleware = cors (const $ Just policy)
    policy =
      simpleCorsResourcePolicy
        { corsOrigins = Nothing,
          corsMethods = ["GET", "POST", "OPTIONS"],
          corsRequestHeaders =
            "Authorization" : "Content-Type" : corsRequestHeaders simpleCorsResourcePolicy,
          corsRequireOrigin = False,
          corsIgnoreFailures = False
        }

type HarmonicAPI =
  "analyze"
    :> ReqBody '[JSON] AnalyzeRequest
    :> Post '[JSON] AnalyzeResponse
    :<|> "voice-leading"
      :> ReqBody '[JSON] VoiceLeadingRequest
      :> Post '[JSON] VoiceLeadingResponse
    :<|> "scale-notes"
      :> ReqBody '[JSON] ScaleNotesRequest
      :> Post '[JSON] ScaleNotesResponse
    :<|> "fretboard"
      :> "occurrences"
      :> ReqBody '[JSON] FretboardOccurrencesRequest
      :> Post '[JSON] FretboardOccurrencesResponse
    :<|> "fretboard"
      :> "chord-names"
      :> ReqBody '[JSON] FretboardChordNamesRequest
      :> Post '[JSON] FretboardChordNamesResponse
    :<|> "fretboard"
      :> "optimal-tuning"
      :> ReqBody '[JSON] OptimalTuningRequest
      :> Post '[JSON] OptimalTuningResponse
    :<|> "musicxml"
      :> MusicXmlAPI
    :<|> "tonnetz"
      :> TonnetzAPI

type MusicXmlAPI =
  "search"
    :> ReqBody '[JSON] MusicXmlSearchRequest
    :> Post '[JSON] MusicXmlSearchResponse
    :<|> "lookup"
      :> ReqBody '[JSON] MusicXmlLookupRequest
      :> Post '[JSON] MusicXmlLookupResponse
    :<|> "render"
      :> ReqBody '[JSON] MusicXmlRenderRequest
      :> Post '[JSON] MusicXmlRenderResponse

type TonnetzAPI =
  "options" :> Get '[JSON] TonnetzOptionsResponse
    :<|> "tiling"
      :> ReqBody '[JSON] TonnetzTilingRequest
      :> Post '[JSON] TonnetzTilingResponse
    :<|> "recording"
      :> "render"
      :> ReqBody '[JSON] PlaybackRequest
      :> Post '[JSON] RenderedPlayback
    :<|> "sequencer"
      :> "compile"
      :> ReqBody '[JSON] TonnetzSequencerState
      :> Post '[JSON] TonnetzSequencerResponse
    :<|> "sequencer"
      :> "apply-operation"
      :> ReqBody '[JSON] TonnetzSequencerApplyRequest
      :> Post '[JSON] TonnetzSequencerResponse

harmonicAPI :: Proxy HarmonicAPI
harmonicAPI = Proxy

server :: ServerContext -> Server HarmonicAPI
server ctx =
  toHandler handleAnalyze
    :<|> toHandler handleVoiceLeading
    :<|> toHandler handleScaleNotes
    :<|> toHandler handleFretboardOccurrences
    :<|> toHandler handleFretboardChordNames
    :<|> toHandler handleOptimalTuning
    :<|> musicXmlServer ctx
    :<|> tonnetzServer ctx

musicXmlServer :: ServerContext -> Server MusicXmlAPI
musicXmlServer ctx =
  toHandler (handleMusicXmlSearch ctx)
    :<|> toHandler (handleMusicXmlLookup ctx)
    :<|> toHandler (handleMusicXmlRender ctx)

tonnetzServer :: ServerContext -> Server TonnetzAPI
tonnetzServer ctx =
  toHandlerNoArg handleTonnetzOptions
    :<|> toHandler (handleTonnetzTiling ctx)
    :<|> toHandler handleTonnetzRecordingRender
    :<|> toHandler handleTonnetzSequencerCompile
    :<|> toHandler handleTonnetzSequencerApplyOperation

toHandler ::
  (req -> IO (Either ApiError resp)) ->
  req ->
  Handler resp
toHandler endpoint req = do
  result <- liftIO (endpoint req)
  either throwApiError pure result

toHandlerNoArg :: IO (Either ApiError resp) -> Handler resp
toHandlerNoArg action = do
  result <- liftIO action
  either throwApiError pure result

throwApiError :: ApiError -> Handler a
throwApiError err@ApiError {..} =
  throwError
    baseErr
      { errBody = Aeson.encode (apiErrorValue err),
        errHeaders = ("Content-Type", "application/json") : errHeaders baseErr
      }
  where
    baseErr =
      case aeKind of
        ApiBadRequest -> err400
        ApiInternalError -> err500
