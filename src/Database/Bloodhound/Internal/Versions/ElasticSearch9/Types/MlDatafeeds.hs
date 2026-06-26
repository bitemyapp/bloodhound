{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlDatafeeds
-- Description : Types for the Elasticsearch ML datafeed APIs
--
-- Defines the request and response shapes for the Elasticsearch X-Pack ML
-- datafeed endpoints (under @\/_ml\/datafeeds/*@). A datafeed retrieves
-- data from Elasticsearch and forwards it to an anomaly detection job.
--
-- * @PUT /_ml/datafeeds/{feed_id}@ — create ('MlDatafeed').
-- * @GET /_ml/datafeeds[/{feed_id}]@ — 'MlDatafeedsResponse'.
-- * @POST /_ml/datafeeds/{feed_id}/_update@ — update ('MlDatafeedUpdate').
-- * @DELETE /_ml/datafeeds/{feed_id}@ — returns 'Acknowledged'.
-- * @POST /_ml/datafeeds/{feed_id}/_start@ — returns 'Acknowledged'.
-- * @POST /_ml/datafeeds/{feed_id}/_stop@ — returns 'Acknowledged'.
-- * @GET /_ml/datafeeds/{feed_id}/_preview@ — 'MlDatafeedPreviewResponse'.
--
-- The query and aggregation sub-objects are carried as opaque 'Value's;
-- only the stable envelope (@indices@, @job_id@, @frequency@, …) is
-- typed.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/group/endpoint-ml-anomaly>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlDatafeeds
  ( -- * Identity
    MlDatafeedId (..),
    unMlDatafeedId,

    -- * Request bodies
    MlDatafeed (..),
    defaultMlDatafeed,
    mlDatafeedJobIdLens,
    mlDatafeedIndicesLens,
    mlDatafeedQueryLens,
    mlDatafeedAggregationsLens,
    mlDatafeedChunkingConfigLens,
    mlDatafeedFrequencyLens,
    mlDatafeedDelayedDataCheckConfigLens,
    mlDatafeedIndicesOptionsLens,
    mlDatafeedScrollSizeLens,
    mlDatafeedRuntimeMappingsLens,
    MlDatafeedUpdate (..),
    defaultMlDatafeedUpdate,
    mlDatafeedUpdateIndicesLens,
    mlDatafeedUpdateQueryLens,
    mlDatafeedUpdateAggregationsLens,
    mlDatafeedUpdateChunkingConfigLens,
    mlDatafeedUpdateFrequencyLens,
    mlDatafeedUpdateDelayedDataCheckConfigLens,
    mlDatafeedUpdateIndicesOptionsLens,
    mlDatafeedUpdateScrollSizeLens,
    mlDatafeedUpdateRuntimeMappingsLens,

    -- * Query options
    MlDatafeedOptions (..),
    defaultMlDatafeedOptions,
    mlDatafeedOptionsParams,

    -- * Responses
    MlDatafeedDocument (..),
    mlDatafeedDocumentIdLens,
    mlDatafeedDocumentJobIdLens,
    mlDatafeedDocumentExtrasLens,
    MlDatafeedsResponse (..),
    mlDatafeedsResponseCountLens,
    mlDatafeedsResponseDatafeedsLens,
    MlDatafeedPreviewResponse (..),
    mlDatafeedPreviewResponseBodyLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (catMaybes)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- | The @<feed_id>@ path segment of @\/_ml\/datafeeds\/<feed_id>@.
-- Forwarded verbatim.
newtype MlDatafeedId = MlDatafeedId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unMlDatafeedId :: MlDatafeedId -> Text
unMlDatafeedId (MlDatafeedId x) = x

-- | The PUT request body for @PUT \/_ml\/datafeeds\/{feed_id}@. @job_id@
-- is required (the anomaly job this feed serves); the search sub-objects
-- (@query@, @aggregations@, @chunking_config@,
-- @delayed_data_check_config@, @indices_options@, @runtime_mappings@) are
-- carried as opaque 'Value's.
data MlDatafeed = MlDatafeed
  { mldfJobId :: Text,
    mldfIndices :: Maybe [Text],
    mldfQuery :: Maybe Value,
    mldfAggregations :: Maybe Value,
    mldfChunkingConfig :: Maybe Value,
    mldfFrequency :: Maybe Int,
    mldfDelayedDataCheckConfig :: Maybe Value,
    mldfIndicesOptions :: Maybe Value,
    mldfScrollSize :: Maybe Int,
    mldfRuntimeMappings :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | A datafeed body with only the required @job_id@ set and every
-- optional field 'Nothing'.
defaultMlDatafeed :: MlDatafeed
defaultMlDatafeed =
  MlDatafeed
    { mldfJobId = "",
      mldfIndices = Nothing,
      mldfQuery = Nothing,
      mldfAggregations = Nothing,
      mldfChunkingConfig = Nothing,
      mldfFrequency = Nothing,
      mldfDelayedDataCheckConfig = Nothing,
      mldfIndicesOptions = Nothing,
      mldfScrollSize = Nothing,
      mldfRuntimeMappings = Nothing
    }

instance ToJSON MlDatafeed where
  toJSON MlDatafeed {..} =
    omitNulls
      [ "job_id" .= mldfJobId,
        "indices" .= mldfIndices,
        "query" .= mldfQuery,
        "aggregations" .= mldfAggregations,
        "chunking_config" .= mldfChunkingConfig,
        "frequency" .= mldfFrequency,
        "delayed_data_check_config" .= mldfDelayedDataCheckConfig,
        "indices_options" .= mldfIndicesOptions,
        "scroll_size" .= mldfScrollSize,
        "runtime_mappings" .= mldfRuntimeMappings
      ]

instance FromJSON MlDatafeed where
  parseJSON = withObject "MlDatafeed" $ \o ->
    MlDatafeed
      <$> o .:? "job_id" .!= ""
      <*> o .:? "indices"
      <*> o .:? "query"
      <*> o .:? "aggregations"
      <*> o .:? "chunking_config"
      <*> o .:? "frequency"
      <*> o .:? "delayed_data_check_config"
      <*> o .:? "indices_options"
      <*> o .:? "scroll_size"
      <*> o .:? "runtime_mappings"

mlDatafeedJobIdLens :: Lens' MlDatafeed Text
mlDatafeedJobIdLens =
  lens mldfJobId (\x y -> x {mldfJobId = y})

mlDatafeedIndicesLens :: Lens' MlDatafeed (Maybe [Text])
mlDatafeedIndicesLens =
  lens mldfIndices (\x y -> x {mldfIndices = y})

mlDatafeedQueryLens :: Lens' MlDatafeed (Maybe Value)
mlDatafeedQueryLens =
  lens mldfQuery (\x y -> x {mldfQuery = y})

mlDatafeedAggregationsLens :: Lens' MlDatafeed (Maybe Value)
mlDatafeedAggregationsLens =
  lens mldfAggregations (\x y -> x {mldfAggregations = y})

mlDatafeedChunkingConfigLens :: Lens' MlDatafeed (Maybe Value)
mlDatafeedChunkingConfigLens =
  lens mldfChunkingConfig (\x y -> x {mldfChunkingConfig = y})

mlDatafeedFrequencyLens :: Lens' MlDatafeed (Maybe Int)
mlDatafeedFrequencyLens =
  lens mldfFrequency (\x y -> x {mldfFrequency = y})

mlDatafeedDelayedDataCheckConfigLens :: Lens' MlDatafeed (Maybe Value)
mlDatafeedDelayedDataCheckConfigLens =
  lens mldfDelayedDataCheckConfig (\x y -> x {mldfDelayedDataCheckConfig = y})

mlDatafeedIndicesOptionsLens :: Lens' MlDatafeed (Maybe Value)
mlDatafeedIndicesOptionsLens =
  lens mldfIndicesOptions (\x y -> x {mldfIndicesOptions = y})

mlDatafeedScrollSizeLens :: Lens' MlDatafeed (Maybe Int)
mlDatafeedScrollSizeLens =
  lens mldfScrollSize (\x y -> x {mldfScrollSize = y})

mlDatafeedRuntimeMappingsLens :: Lens' MlDatafeed (Maybe Value)
mlDatafeedRuntimeMappingsLens =
  lens mldfRuntimeMappings (\x y -> x {mldfRuntimeMappings = y})

-- | The POST body for
-- @POST \/_ml\/datafeeds\/{feed_id}/_update@. Every field is optional.
data MlDatafeedUpdate = MlDatafeedUpdate
  { mldfuIndices :: Maybe [Text],
    mldfuQuery :: Maybe Value,
    mldfuAggregations :: Maybe Value,
    mldfuChunkingConfig :: Maybe Value,
    mldfuFrequency :: Maybe Int,
    mldfuDelayedDataCheckConfig :: Maybe Value,
    mldfuIndicesOptions :: Maybe Value,
    mldfuScrollSize :: Maybe Int,
    mldfuRuntimeMappings :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | An empty update body — encodes to @{}@.
defaultMlDatafeedUpdate :: MlDatafeedUpdate
defaultMlDatafeedUpdate =
  MlDatafeedUpdate
    { mldfuIndices = Nothing,
      mldfuQuery = Nothing,
      mldfuAggregations = Nothing,
      mldfuChunkingConfig = Nothing,
      mldfuFrequency = Nothing,
      mldfuDelayedDataCheckConfig = Nothing,
      mldfuIndicesOptions = Nothing,
      mldfuScrollSize = Nothing,
      mldfuRuntimeMappings = Nothing
    }

instance ToJSON MlDatafeedUpdate where
  toJSON MlDatafeedUpdate {..} =
    omitNulls
      [ "indices" .= mldfuIndices,
        "query" .= mldfuQuery,
        "aggregations" .= mldfuAggregations,
        "chunking_config" .= mldfuChunkingConfig,
        "frequency" .= mldfuFrequency,
        "delayed_data_check_config" .= mldfuDelayedDataCheckConfig,
        "indices_options" .= mldfuIndicesOptions,
        "scroll_size" .= mldfuScrollSize,
        "runtime_mappings" .= mldfuRuntimeMappings
      ]

instance FromJSON MlDatafeedUpdate where
  parseJSON = withObject "MlDatafeedUpdate" $ \o ->
    MlDatafeedUpdate
      <$> o .:? "indices"
      <*> o .:? "query"
      <*> o .:? "aggregations"
      <*> o .:? "chunking_config"
      <*> o .:? "frequency"
      <*> o .:? "delayed_data_check_config"
      <*> o .:? "indices_options"
      <*> o .:? "scroll_size"
      <*> o .:? "runtime_mappings"

mlDatafeedUpdateIndicesLens :: Lens' MlDatafeedUpdate (Maybe [Text])
mlDatafeedUpdateIndicesLens =
  lens mldfuIndices (\x y -> x {mldfuIndices = y})

mlDatafeedUpdateQueryLens :: Lens' MlDatafeedUpdate (Maybe Value)
mlDatafeedUpdateQueryLens =
  lens mldfuQuery (\x y -> x {mldfuQuery = y})

mlDatafeedUpdateAggregationsLens :: Lens' MlDatafeedUpdate (Maybe Value)
mlDatafeedUpdateAggregationsLens =
  lens mldfuAggregations (\x y -> x {mldfuAggregations = y})

mlDatafeedUpdateChunkingConfigLens :: Lens' MlDatafeedUpdate (Maybe Value)
mlDatafeedUpdateChunkingConfigLens =
  lens mldfuChunkingConfig (\x y -> x {mldfuChunkingConfig = y})

mlDatafeedUpdateFrequencyLens :: Lens' MlDatafeedUpdate (Maybe Int)
mlDatafeedUpdateFrequencyLens =
  lens mldfuFrequency (\x y -> x {mldfuFrequency = y})

mlDatafeedUpdateDelayedDataCheckConfigLens :: Lens' MlDatafeedUpdate (Maybe Value)
mlDatafeedUpdateDelayedDataCheckConfigLens =
  lens mldfuDelayedDataCheckConfig (\x y -> x {mldfuDelayedDataCheckConfig = y})

mlDatafeedUpdateIndicesOptionsLens :: Lens' MlDatafeedUpdate (Maybe Value)
mlDatafeedUpdateIndicesOptionsLens =
  lens mldfuIndicesOptions (\x y -> x {mldfuIndicesOptions = y})

mlDatafeedUpdateScrollSizeLens :: Lens' MlDatafeedUpdate (Maybe Int)
mlDatafeedUpdateScrollSizeLens =
  lens mldfuScrollSize (\x y -> x {mldfuScrollSize = y})

mlDatafeedUpdateRuntimeMappingsLens :: Lens' MlDatafeedUpdate (Maybe Value)
mlDatafeedUpdateRuntimeMappingsLens =
  lens mldfuRuntimeMappings (\x y -> x {mldfuRuntimeMappings = y})

-- | Optional URI query parameters shared across the datafeed endpoints:
-- @from@ \/ @size@ (list pagination). 'defaultMlDatafeedOptions' renders
-- no query string.
data MlDatafeedOptions = MlDatafeedOptions
  { mldoFrom :: Maybe Int,
    mldoSize :: Maybe Int
  }
  deriving stock (Eq, Show)

defaultMlDatafeedOptions :: MlDatafeedOptions
defaultMlDatafeedOptions =
  MlDatafeedOptions
    { mldoFrom = Nothing,
      mldoSize = Nothing
    }

mlDatafeedOptionsParams :: MlDatafeedOptions -> [(Text, Maybe Text)]
mlDatafeedOptionsParams MlDatafeedOptions {..} =
  catMaybes
    [ (("from",) . Just . intText) <$> mldoFrom,
      (("size",) . Just . intText) <$> mldoSize
    ]
  where
    intText = T.pack . show

-- | The stored configuration of a single datafeed, as returned by
-- @GET \/_ml\/datafeeds[\/{feed_id}]@. @datafeed_id@ and @job_id@ are
-- typed; everything else is folded into 'mldfdExtras'.
data MlDatafeedDocument = MlDatafeedDocument
  { mldfdId :: Maybe Text,
    mldfdJobId :: Maybe Text,
    mldfdExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownDatafeedKeys :: [Key]
knownDatafeedKeys = ["datafeed_id", "job_id"]

instance ToJSON MlDatafeedDocument where
  toJSON MlDatafeedDocument {..} =
    omitNulls $
      [ "datafeed_id" .= mldfdId,
        "job_id" .= mldfdJobId
      ]
        ++ maybe [] KeyMap.toList mldfdExtras

instance FromJSON MlDatafeedDocument where
  parseJSON = withObject "MlDatafeedDocument" $ \o -> do
    mldfdId <- o .:? "datafeed_id"
    mldfdJobId <- o .:? "job_id"
    let extras = deleteSeveral knownDatafeedKeys o
        mldfdExtras = if null extras then Nothing else Just extras
    pure MlDatafeedDocument {..}

mlDatafeedDocumentIdLens :: Lens' MlDatafeedDocument (Maybe Text)
mlDatafeedDocumentIdLens =
  lens mldfdId (\x y -> x {mldfdId = y})

mlDatafeedDocumentJobIdLens :: Lens' MlDatafeedDocument (Maybe Text)
mlDatafeedDocumentJobIdLens =
  lens mldfdJobId (\x y -> x {mldfdJobId = y})

mlDatafeedDocumentExtrasLens :: Lens' MlDatafeedDocument (Maybe (KeyMap.KeyMap Value))
mlDatafeedDocumentExtrasLens =
  lens mldfdExtras (\x y -> x {mldfdExtras = y})

-- | Response body of @GET \/_ml\/datafeeds[\/{feed_id}]@. The @count@
-- defaults to the length of @datafeeds@ when absent.
data MlDatafeedsResponse = MlDatafeedsResponse
  { mldfrCount :: Maybe Int,
    mldfrDatafeeds :: [MlDatafeedDocument]
  }
  deriving stock (Eq, Show)

instance ToJSON MlDatafeedsResponse where
  toJSON MlDatafeedsResponse {..} =
    omitNulls
      [ "count" .= mldfrCount,
        "datafeeds" .= mldfrDatafeeds
      ]

instance FromJSON MlDatafeedsResponse where
  parseJSON = withObject "MlDatafeedsResponse" $ \o -> do
    mldfrDatafeeds <- o .:? "datafeeds" .!= []
    mCount <- o .:? "count"
    let mldfrCount = mCount <|> Just (length mldfrDatafeeds)
    pure MlDatafeedsResponse {..}

mlDatafeedsResponseCountLens :: Lens' MlDatafeedsResponse (Maybe Int)
mlDatafeedsResponseCountLens =
  lens mldfrCount (\x y -> x {mldfrCount = y})

mlDatafeedsResponseDatafeedsLens :: Lens' MlDatafeedsResponse [MlDatafeedDocument]
mlDatafeedsResponseDatafeedsLens =
  lens mldfrDatafeeds (\x y -> x {mldfrDatafeeds = y})

-- | Response body of @GET \/_ml\/datafeeds\/{feed_id}/_preview@ — the
-- documents the datafeed would send to the job. Carried verbatim as an
-- opaque 'Value'.
data MlDatafeedPreviewResponse = MlDatafeedPreviewResponse
  { mldprBody :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON MlDatafeedPreviewResponse where
  toJSON MlDatafeedPreviewResponse {..} = mldprBody

instance FromJSON MlDatafeedPreviewResponse where
  parseJSON v = pure $ MlDatafeedPreviewResponse v

mlDatafeedPreviewResponseBodyLens :: Lens' MlDatafeedPreviewResponse Value
mlDatafeedPreviewResponseBodyLens =
  lens mldprBody (\x y -> x {mldprBody = y})
