{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Data.MusicXML.Catalog
  ( MusicCatalog (..),
    CatalogEntry (..),
    CatalogSearchParams (..),
    loadCatalog,
    lookupPiece,
    searchCatalog,
    catalogSize,
  )
where

import Data.Aeson
  ( FromJSON (parseJSON),
    eitherDecode',
    withObject,
    (.:),
    (.:?),
  )
import Data.Aeson.Types (Value (Array, Object))
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString.Lazy as BL
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Directory (doesFileExist)

data CatalogEntry = CatalogEntry
  { ceComposer :: !Text,
    ceComposerNormalized :: !Text,
    ceTitle :: !Text,
    ceTitleNormalized :: !Text,
    ceIdentifier :: !Text,
    ceAbsolutePath :: !Text,
    ceFileSuffix :: !Text,
    ceXml :: !Text
  }
  deriving (Show, Eq, Generic)

instance FromJSON CatalogEntry where
  parseJSON = withObject "CatalogEntry" $ \obj ->
    CatalogEntry
      <$> obj .: "composer"
      <*> obj .: "composer_normalized"
      <*> obj .: "title"
      <*> obj .: "title_normalized"
      <*> obj .: "identifier"
      <*> obj .: "absolute_path"
      <*> obj .: "file_suffix"
      <*> obj .: "xml"

newtype CatalogPayload = CatalogPayload
  { cpEntries :: [CatalogEntry]
  }
  deriving (Show, Eq)

instance FromJSON CatalogPayload where
  parseJSON value =
    case value of
      Object obj -> do
        version <- obj .:? "version"
        case version of
          Just v | (v :: Int) <= 0 ->
            fail "Catalog version must be positive"
          _ -> CatalogPayload <$> obj .: "entries"
      Array arr ->
        pure $
          CatalogPayload
            (mapMaybe (Aeson.parseMaybe parseJSON) (toList arr))
      _ -> fail "Catalog payload must be an object or an array"

data MusicCatalog = MusicCatalog
  { mcEntries :: !(Map (Text, Text) CatalogEntry),
    mcAllEntries :: ![CatalogEntry]
  }
  deriving (Show, Eq)

data CatalogSearchParams = CatalogSearchParams
  { cspComposer :: !(Maybe Text),
    cspTitle :: !(Maybe Text),
    cspLimit :: !(Maybe Int)
  }
  deriving (Show, Eq)

loadCatalog :: FilePath -> IO (Either String MusicCatalog)
loadCatalog path = do
  exists <- doesFileExist path
  if not exists
    then pure (Left ("Catalog not found at " <> path))
    else do
      raw <- BL.readFile path
      case eitherDecode' raw of
        Left err -> pure (Left err)
        Right payload ->
          pure (Right (catalogFromEntries (cpEntries (payload :: CatalogPayload))))

catalogFromEntries :: [CatalogEntry] -> MusicCatalog
catalogFromEntries entries =
  let normalizedEntries =
        fmap
          ( \entry@CatalogEntry {..} ->
              let composerNorm = normalizeField ceComposerNormalized ceComposer
                  titleNorm = normalizeField ceTitleNormalized ceTitle
               in entry
                    { ceComposerNormalized = composerNorm,
                      ceTitleNormalized = titleNorm
                    }
          )
          entries
      buildMap =
        foldr
          ( \entry@CatalogEntry {..} acc ->
              let key = (ceComposerNormalized, ceTitleNormalized)
               in Map.insertWith (\_ old -> old) key entry acc
          )
          Map.empty
          normalizedEntries
   in MusicCatalog
        { mcEntries = buildMap,
          mcAllEntries = normalizedEntries
        }

lookupPiece :: MusicCatalog -> Text -> Text -> Maybe CatalogEntry
lookupPiece MusicCatalog {..} rawComposer rawTitle =
  let key = (normalizeText rawComposer, normalizeText rawTitle)
   in Map.lookup key mcEntries

searchCatalog :: MusicCatalog -> CatalogSearchParams -> [CatalogEntry]
searchCatalog MusicCatalog {..} CatalogSearchParams {..} =
  take limit $
    filter composerMatches $
      filter titleMatches mcAllEntries
  where
    limit = max 1 (fromMaybe 50 cspLimit)
    composerFilter = fmap normalizeText cspComposer
    titleFilter = fmap normalizeText cspTitle
    composerMatches entry =
      maybe True (`T.isInfixOf` ceComposerNormalized entry) composerFilter
    titleMatches entry =
      maybe True (`T.isInfixOf` ceTitleNormalized entry) titleFilter

catalogSize :: MusicCatalog -> Int
catalogSize = length . mcAllEntries

normalizeField :: Text -> Text -> Text
normalizeField stored fallback =
  let base =
        if T.null (T.strip stored)
          then fallback
          else stored
   in normalizeText base

normalizeText :: Text -> Text
normalizeText =
  T.toCaseFold . T.dropAround isSpace
