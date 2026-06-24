{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.DataStream
-- Description : Types for representing Elasticsearch Data Streams
--
-- Defines the request/response shapes for ES Data Streams ('DataStream',
-- 'DataStreamName', 'DataStreamStatus', 'DataStreamTimestampField',
-- 'DataStreamIndex', 'GetDataStreamsResponse'). 'DataStreamInfo' is a
-- type alias for 'DataStream' matching the naming used by the
-- @GET /_data_stream@ endpoint (see 'Database.Bloodhound.ElasticSearch7.Client.getDataStreams').
--
-- The 'DataStreamStat' and 'DataStreamStats' types model the
-- @GET /_data_stream/_stats@ response (see
-- 'Database.Bloodhound.ElasticSearch7.Client.getDataStreamStats').
--
-- The wire format for Data Streams is identical across ES 7.x, 8.x and
-- 9.x, so these types are re-exported unchanged from
-- "Database.Bloodhound.ElasticSearch8.Types" and
-- "Database.Bloodhound.ElasticSearch9.Types". The full Data Streams API
-- (PUT, POST, HEAD, DELETE, _stats, _migrate, _promote, lifecycle) is
-- implemented in
-- "Database.Bloodhound.ElasticSearch7.Requests" and re-exported by the
-- ES8 and ES9 client modules.
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.DataStream
  ( DataStreamName (..),
    DataStream (..),
    DataStreamInfo,
    DataStreamStatus (..),
    DataStreamTimestampField (..),
    DataStreamIndex (..),
    GetDataStreamsResponse (..),
    DataStreamStat (..),
    DataStreamStats (..),
    DataStreamLifecycleDownsampling (..),
    DataStreamLifecycleDownsamplingMethod (..),
    DataStreamLifecycle (..),
    DataStreamLifecycleInfo (..),
    DataStreamGlobalRetention (..),
    GetDataStreamLifecyclesResponse (..),
    ModifyDataStreamAction (..),
    ModifyDataStreamRequest (..),
    PutDataStreamsLifecycleRequest (..),
    DataStreamFailureStoreLifecycle (..),
    DataStreamFailureStore (..),
    UpdateDataStreamOptionsRequest (..),
    DataStreamOptions (..),
    DataStreamOptionsEntry (..),
    GetDataStreamOptionsResponse (..),
    dataStreamNameLens,
    dataStreamTimestampFieldLens,
    dataStreamIndicesLens,
    dataStreamGenerationLens,
    dataStreamStatusLens,
    dataStreamTemplateLens,
    dataStreamIlmPolicyLens,
    dataStreamHiddenLens,
    dataStreamStatNameLens,
    dataStreamStatBackingIndicesLens,
    dataStreamStatStoreSizeBytesLens,
    dataStreamStatStoreSizeLens,
    dataStreamStatMaximumTimestampLens,
    dataStreamStatsShardsLens,
    dataStreamStatsCountLens,
    dataStreamStatsBackingIndicesLens,
    dataStreamStatsTotalStoreSizeBytesLens,
    dataStreamStatsTotalStoreSizeLens,
    dataStreamStatsDataStreamsLens,
    dataStreamLifecycleDownsamplingAfterLens,
    dataStreamLifecycleDownsamplingFixedIntervalLens,
    dataStreamLifecycleDataRetentionLens,
    dataStreamLifecycleEnabledLens,
    dataStreamLifecycleDownsamplingLens,
    dataStreamLifecycleDownsamplingMethodLens,
    dataStreamLifecycleEffectiveRetentionLens,
    dataStreamLifecycleRetentionDeterminedByLens,
    dataStreamLifecycleInfoNameLens,
    dataStreamLifecycleInfoLifecycleLens,
    dataStreamLifecyclesLens,
    dataStreamGlobalRetentionMaxRetentionLens,
    dataStreamGlobalRetentionDefaultRetentionLens,
    dataStreamLifecyclesGlobalRetentionLens,
    modifyDataStreamActionsLens,
    putDataStreamsLifecycleRequestStreamsLens,
    dataStreamFailureStoreLifecycleDataRetentionLens,
    dataStreamFailureStoreLifecycleEnabledLens,
    dataStreamFailureStoreEnabledLens,
    dataStreamFailureStoreLifecycleLens,
    updateDataStreamOptionsRequestFailureStoreLens,
    dataStreamOptionsFailureStoreLens,
    dataStreamOptionsEntryNameLens,
    dataStreamOptionsEntryOptionsLens,
    getDataStreamOptionsResponseDataStreamsLens,
  )
where

import Data.Int (Int64)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Indices (TemplateName)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes (IndexName)
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes (ShardResult)
import GHC.Generics

newtype DataStreamName = DataStreamName Text deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Health status of a data stream. Elasticsearch emits this as the
-- @_types.HealthStatus@ enum, which accepts both lower- and upper-case
-- spellings of @green@\/@yellow@\/@red@ plus the degenerate @unknown@ and
-- @unavailable@ states (seen during cluster startup, when stats are
-- missing, or when a failure store is involved). Both casings decode to
-- the same constructor; on encode the primary colours use the uppercase
-- wire form and the degenerate states use lowercase, matching the ES
-- spec examples.
data DataStreamStatus = Green | Yellow | Red | Unknown | Unavailable
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamStatus where
  parseJSON = withText "DataStreamStatus" $ \case
    "green" -> pure Green
    "GREEN" -> pure Green
    "yellow" -> pure Yellow
    "YELLOW" -> pure Yellow
    "red" -> pure Red
    "RED" -> pure Red
    "unknown" -> pure Unknown
    "unavailable" -> pure Unavailable
    _ -> fail "Invalid DataStreamStatus"

instance ToJSON DataStreamStatus where
  toJSON Green = "GREEN"
  toJSON Yellow = "YELLOW"
  toJSON Red = "RED"
  toJSON Unknown = "unknown"
  toJSON Unavailable = "unavailable"

newtype DataStreamTimestampField = DataStreamTimestampField
  { dataStreamTimestampFieldName :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamTimestampField where
  parseJSON = withObject "DataStreamTimestampField" $ \o ->
    DataStreamTimestampField <$> o .: "name"

instance ToJSON DataStreamTimestampField where
  toJSON (DataStreamTimestampField name) = object ["name" .= name]

data DataStreamIndex = DataStreamIndex
  { dataStreamIndexName :: IndexName,
    dataStreamIndexUuid :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamIndex where
  parseJSON = withObject "DataStreamIndex" $ \o ->
    DataStreamIndex
      <$> o .: "index_name"
      <*> o .: "index_uuid"

instance ToJSON DataStreamIndex where
  toJSON DataStreamIndex {..} =
    object
      [ "index_name" .= dataStreamIndexName,
        "index_uuid" .= dataStreamIndexUuid
      ]

data DataStream = DataStream
  { dataStreamName :: DataStreamName,
    dataStreamTimestampField :: DataStreamTimestampField,
    dataStreamIndices :: [DataStreamIndex],
    dataStreamGeneration :: Int,
    dataStreamStatus :: DataStreamStatus,
    dataStreamTemplate :: TemplateName,
    dataStreamIlmPolicy :: Maybe Text,
    dataStreamHidden :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStream where
  parseJSON = withObject "DataStream" $ \o ->
    DataStream
      <$> o .: "name"
      <*> o .: "timestamp_field"
      <*> o .: "indices"
      <*> o .: "generation"
      <*> o .: "status"
      <*> o .: "template"
      <*> o .:? "ilm_policy"
      <*> o .: "hidden"

instance ToJSON DataStream where
  toJSON DataStream {..} =
    object
      [ "name" .= dataStreamName,
        "timestamp_field" .= dataStreamTimestampField,
        "indices" .= dataStreamIndices,
        "generation" .= dataStreamGeneration,
        "status" .= dataStreamStatus,
        "template" .= dataStreamTemplate,
        "ilm_policy" .= dataStreamIlmPolicy,
        "hidden" .= dataStreamHidden
      ]

-- | Convenience alias for 'DataStream' matching the @GET /_data_stream@
-- response vocabulary (each entry in the @data_streams@ array is an
-- \"info\" record for one stream). The two names refer to the same type
-- and are interchangeable.
type DataStreamInfo = DataStream

newtype GetDataStreamsResponse = GetDataStreamsResponse
  { dataStreams :: [DataStream]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON GetDataStreamsResponse where
  parseJSON = withObject "GetDataStreamsResponse" $ \o ->
    GetDataStreamsResponse <$> o .: "data_streams"

instance ToJSON GetDataStreamsResponse where
  toJSON (GetDataStreamsResponse streams) = object ["data_streams" .= streams]

-- | Per-stream statistics returned inside the @data_streams@ array of a
-- 'DataStreamStats' response from @GET /_data_stream/_stats@. The
-- @data_stream@ field carries the stream's name (re-exported here as a
-- 'DataStreamName' for consistency with the rest of the API); the size
-- fields are reported both as a raw byte count ('Int64') and as a
-- human-readable string, mirroring what Elasticsearch emits. The
-- human-readable 'dataStreamStatStoreSize' is only sent by ES when the
-- request carries @human=true@; it is decoded as 'Nothing' otherwise
-- (the byte count in 'dataStreamStatStoreSizeBytes' is always present).
data DataStreamStat = DataStreamStat
  { dataStreamStatName :: DataStreamName,
    dataStreamStatBackingIndices :: Int,
    dataStreamStatStoreSizeBytes :: Int64,
    dataStreamStatStoreSize :: Maybe Text,
    dataStreamStatMaximumTimestamp :: Int64
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamStat where
  parseJSON = withObject "DataStreamStat" $ \o ->
    DataStreamStat
      <$> (DataStreamName <$> o .: "data_stream")
      <*> o .: "backing_indices"
      <*> o .: "store_size_bytes"
      <*> o .:? "store_size"
      <*> o .: "maximum_timestamp"

instance ToJSON DataStreamStat where
  toJSON DataStreamStat {..} =
    object
      [ "data_stream" .= dataStreamStatName,
        "backing_indices" .= dataStreamStatBackingIndices,
        "store_size_bytes" .= dataStreamStatStoreSizeBytes,
        "store_size" .= dataStreamStatStoreSize,
        "maximum_timestamp" .= dataStreamStatMaximumTimestamp
      ]

-- | Top-level response of @GET /_data_stream/_stats@. Carries the
-- @_shards@ summary, cluster-wide aggregates (@data_stream_count@,
-- @backing_indices@, @total_store_size_bytes@, @total_store_size@) and
-- the per-stream breakdown in @data_streams@. The @_shards@ field is
-- decoded strictly: Elasticsearch always returns it for this endpoint.
-- Like 'dataStreamStatStoreSize', the human-readable
-- 'dataStreamStatsTotalStoreSize' is only emitted when @human=true@ and
-- is decoded as 'Nothing' otherwise ('dataStreamStatsTotalStoreSizeBytes'
-- is always present).
data DataStreamStats = DataStreamStats
  { dataStreamStatsShards :: ShardResult,
    dataStreamStatsCount :: Int,
    dataStreamStatsBackingIndices :: Int,
    dataStreamStatsTotalStoreSizeBytes :: Int64,
    dataStreamStatsTotalStoreSize :: Maybe Text,
    dataStreamStatsDataStreams :: [DataStreamStat]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamStats where
  parseJSON = withObject "DataStreamStats" $ \o ->
    DataStreamStats
      <$> o .: "_shards"
      <*> o .: "data_stream_count"
      <*> o .: "backing_indices"
      <*> o .: "total_store_size_bytes"
      <*> o .:? "total_store_size"
      <*> o .: "data_streams"

instance ToJSON DataStreamStats where
  toJSON DataStreamStats {..} =
    object
      [ "_shards" .= dataStreamStatsShards,
        "data_stream_count" .= dataStreamStatsCount,
        "backing_indices" .= dataStreamStatsBackingIndices,
        "total_store_size_bytes" .= dataStreamStatsTotalStoreSizeBytes,
        "total_store_size" .= dataStreamStatsTotalStoreSize,
        "data_streams" .= dataStreamStatsDataStreams
      ]

-- $dataStreamLifecycle
--
-- /Data Stream Lifecycle/ (ES 8.x+) manages retention and downsampling
-- for a data stream without a full ILM policy. The wire format is
-- identical across ES 7.x, 8.x and 9.x (the lifecycle API was
-- back-filled to ES 7.17.x), so these types live alongside the rest of
-- the Data Stream types and are re-exported unchanged from the ES8 and
-- ES9 type modules. See "Database.Bloodhound.ElasticSearch7.Requests"
-- for the request builders.

-- | Per-rollover downsampling configuration executed for the managed
-- backing index after rollover. Both fields are optional: @after@ is
-- the time after which downsampling should be performed (e.g.
-- @\"10d\"@), @fixed_interval@ is the fixed interval for the downsampled
-- data (e.g. @\"1h\"@).
data DataStreamLifecycleDownsampling = DataStreamLifecycleDownsampling
  { dataStreamLifecycleDownsamplingAfter :: Maybe Text,
    dataStreamLifecycleDownsamplingFixedInterval :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamLifecycleDownsampling where
  parseJSON = withObject "DataStreamLifecycleDownsampling" $ \o ->
    DataStreamLifecycleDownsampling
      <$> o .:? "after"
      <*> o .:? "fixed_interval"

instance ToJSON DataStreamLifecycleDownsampling where
  toJSON DataStreamLifecycleDownsampling {..} =
    omitNulls
      [ "after" .= dataStreamLifecycleDownsamplingAfter,
        "fixed_interval" .= dataStreamLifecycleDownsamplingFixedInterval
      ]

-- | Downsampling method used when 'dataStreamLifecycleDownsampling' is
-- defined. @aggregate@ is the default; @last_value@ requires the
-- downsampling array to be present.
data DataStreamLifecycleDownsamplingMethod
  = DslDownsamplingAggregate
  | DslDownsamplingLastValue
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamLifecycleDownsamplingMethod where
  parseJSON = withText "DataStreamLifecycleDownsamplingMethod" $ \case
    "aggregate" -> pure DslDownsamplingAggregate
    "last_value" -> pure DslDownsamplingLastValue
    _ -> fail "Invalid DataStreamLifecycleDownsamplingMethod (expected 'aggregate' or 'last_value')"

instance ToJSON DataStreamLifecycleDownsamplingMethod where
  toJSON DslDownsamplingAggregate = "aggregate"
  toJSON DslDownsamplingLastValue = "last_value"

-- | Lifecycle configuration for a data stream. Used both as the PUT
-- request body (path carries the stream name) and as the @lifecycle@
-- field inside a 'DataStreamLifecycleInfo' from @GET
-- /_data_stream/{name}/_lifecycle@. All fields are optional: an empty
-- 'DataStreamLifecycle' is a valid PUT body that toggles the lifecycle
-- on for the named stream (per ES docs, @enabled@ defaults to @true@
-- when the lifecycle is set).
data DataStreamLifecycle = DataStreamLifecycle
  { dataStreamLifecycleDataRetention :: Maybe Text,
    dataStreamLifecycleEnabled :: Maybe Bool,
    dataStreamLifecycleDownsampling :: Maybe [DataStreamLifecycleDownsampling],
    dataStreamLifecycleDownsamplingMethod :: Maybe DataStreamLifecycleDownsamplingMethod,
    -- | Read-only field set by ES on GET responses. The effective
    -- retention actually applied to the stream, which may differ from
    -- 'dataStreamLifecycleDataRetention' when 'global_retention'
    -- overrides it. Never sent on PUT.
    dataStreamLifecycleEffectiveRetention :: Maybe Text,
    -- | Read-only field set by ES on GET responses. Identifies which
    -- source determined 'dataStreamLifecycleEffectiveRetention':
    -- @data_stream_configuration@, @default_global_retention@,
    -- @max_global_retention@ or @default_failures_retention@. Never
    -- sent on PUT.
    dataStreamLifecycleRetentionDeterminedBy :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamLifecycle where
  parseJSON = withObject "DataStreamLifecycle" $ \o ->
    DataStreamLifecycle
      <$> o .:? "data_retention"
      <*> o .:? "enabled"
      <*> o .:? "downsampling"
      <*> o .:? "downsampling_method"
      <*> o .:? "effective_retention"
      <*> o .:? "retention_determined_by"

instance ToJSON DataStreamLifecycle where
  toJSON DataStreamLifecycle {..} =
    omitNulls
      [ "data_retention" .= dataStreamLifecycleDataRetention,
        "enabled" .= dataStreamLifecycleEnabled,
        "downsampling" .= dataStreamLifecycleDownsampling,
        "downsampling_method" .= dataStreamLifecycleDownsamplingMethod,
        "effective_retention" .= dataStreamLifecycleEffectiveRetention,
        "retention_determined_by" .= dataStreamLifecycleRetentionDeterminedBy
      ]

-- | One entry inside the @data_streams@ array of a
-- 'GetDataStreamLifecyclesResponse'. The per-stream name is read from
-- the @name@ JSON key. The 'lifecycle' field is 'Nothing' when the
-- stream is not managed by a lifecycle: ES omits the @lifecycle@ key
-- entirely for unmanaged streams; we additionally tolerate an explicit
-- @null@ for robustness (both decode to 'Nothing').
data DataStreamLifecycleInfo = DataStreamLifecycleInfo
  { dataStreamLifecycleInfoName :: DataStreamName,
    dataStreamLifecycleInfoLifecycle :: Maybe DataStreamLifecycle
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamLifecycleInfo where
  parseJSON = withObject "DataStreamLifecycleInfo" $ \o ->
    DataStreamLifecycleInfo
      <$> (DataStreamName <$> o .: "name")
      <*> o .:? "lifecycle"

instance ToJSON DataStreamLifecycleInfo where
  toJSON DataStreamLifecycleInfo {..} =
    omitNulls
      [ "name" .= dataStreamLifecycleInfoName,
        "lifecycle" .= dataStreamLifecycleInfoLifecycle
      ]

-- | Cluster-wide retention bounds returned at the top level of a
-- 'GetDataStreamLifecyclesResponse'. The @max_retention@ caps any
-- per-stream retention; @default_retention@ applies when a stream has
-- no explicit 'dataStreamLifecycleDataRetention'. Either field may be
-- absent (Nothing) when the cluster has not configured global retention.
data DataStreamGlobalRetention = DataStreamGlobalRetention
  { dataStreamGlobalRetentionMaxRetention :: Maybe Text,
    dataStreamGlobalRetentionDefaultRetention :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamGlobalRetention where
  parseJSON = withObject "DataStreamGlobalRetention" $ \o ->
    DataStreamGlobalRetention
      <$> o .:? "max_retention"
      <*> o .:? "default_retention"

instance ToJSON DataStreamGlobalRetention where
  toJSON DataStreamGlobalRetention {..} =
    omitNulls
      [ "max_retention" .= dataStreamGlobalRetentionMaxRetention,
        "default_retention" .= dataStreamGlobalRetentionDefaultRetention
      ]

-- | Top-level response of @GET /_data_stream/{name}/_lifecycle@.
-- Carries a flat list of 'DataStreamLifecycleInfo' entries in the
-- @data_streams@ array plus the cluster-wide 'global_retention' bounds.
-- Per the ES docs, @global_retention@ is documented as Required on the
-- response, but we decode it leniently as 'Maybe' to tolerate clusters
-- where it is not yet configured.
data GetDataStreamLifecyclesResponse = GetDataStreamLifecyclesResponse
  { dataStreamLifecycles :: [DataStreamLifecycleInfo],
    dataStreamLifecyclesGlobalRetention :: Maybe DataStreamGlobalRetention
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON GetDataStreamLifecyclesResponse where
  parseJSON = withObject "GetDataStreamLifecyclesResponse" $ \o ->
    GetDataStreamLifecyclesResponse
      <$> o .: "data_streams"
      <*> o .:? "global_retention"

instance ToJSON GetDataStreamLifecyclesResponse where
  toJSON GetDataStreamLifecyclesResponse {..} =
    omitNulls
      [ "data_streams" .= dataStreamLifecycles,
        "global_retention" .= dataStreamLifecyclesGlobalRetention
      ]

-- | Request body for the bulk @PUT /_data_stream/_lifecycle@ endpoint
-- (ES 8.11+, back-filled to ES 7.17.x). Carries a flat list of
-- 'DataStreamLifecycleInfo' entries (one per stream) in the
-- @data_streams@ array; each entry pairs the stream name with its
-- 'DataStreamLifecycle' configuration. The wire format is identical to
-- the body of 'GetDataStreamLifecyclesResponse' minus the
-- @global_retention@ field, which is never sent on PUT.
newtype PutDataStreamsLifecycleRequest = PutDataStreamsLifecycleRequest
  { putDataStreamsLifecycleRequestStreams :: [DataStreamLifecycleInfo]
  }
  deriving stock (Eq, Show, Generic)
  deriving newtype (Semigroup, Monoid)

instance FromJSON PutDataStreamsLifecycleRequest where
  parseJSON = withObject "PutDataStreamsLifecycleRequest" $ \o ->
    PutDataStreamsLifecycleRequest <$> o .: "data_streams"

instance ToJSON PutDataStreamsLifecycleRequest where
  toJSON (PutDataStreamsLifecycleRequest streams) =
    object ["data_streams" .= streams]

-- Lenses

dataStreamNameLens :: Lens' DataStream DataStreamName
dataStreamNameLens = lens dataStreamName (\x y -> x {dataStreamName = y})

dataStreamTimestampFieldLens :: Lens' DataStream DataStreamTimestampField
dataStreamTimestampFieldLens = lens dataStreamTimestampField (\x y -> x {dataStreamTimestampField = y})

dataStreamIndicesLens :: Lens' DataStream [DataStreamIndex]
dataStreamIndicesLens = lens dataStreamIndices (\x y -> x {dataStreamIndices = y})

dataStreamGenerationLens :: Lens' DataStream Int
dataStreamGenerationLens = lens dataStreamGeneration (\x y -> x {dataStreamGeneration = y})

dataStreamStatusLens :: Lens' DataStream DataStreamStatus
dataStreamStatusLens = lens dataStreamStatus (\x y -> x {dataStreamStatus = y})

dataStreamTemplateLens :: Lens' DataStream TemplateName
dataStreamTemplateLens = lens dataStreamTemplate (\x y -> x {dataStreamTemplate = y})

dataStreamIlmPolicyLens :: Lens' DataStream (Maybe Text)
dataStreamIlmPolicyLens = lens dataStreamIlmPolicy (\x y -> x {dataStreamIlmPolicy = y})

dataStreamHiddenLens :: Lens' DataStream Bool
dataStreamHiddenLens = lens dataStreamHidden (\x y -> x {dataStreamHidden = y})

dataStreamStatNameLens :: Lens' DataStreamStat DataStreamName
dataStreamStatNameLens = lens dataStreamStatName (\x y -> x {dataStreamStatName = y})

dataStreamStatBackingIndicesLens :: Lens' DataStreamStat Int
dataStreamStatBackingIndicesLens = lens dataStreamStatBackingIndices (\x y -> x {dataStreamStatBackingIndices = y})

dataStreamStatStoreSizeBytesLens :: Lens' DataStreamStat Int64
dataStreamStatStoreSizeBytesLens = lens dataStreamStatStoreSizeBytes (\x y -> x {dataStreamStatStoreSizeBytes = y})

dataStreamStatStoreSizeLens :: Lens' DataStreamStat (Maybe Text)
dataStreamStatStoreSizeLens = lens dataStreamStatStoreSize (\x y -> x {dataStreamStatStoreSize = y})

dataStreamStatMaximumTimestampLens :: Lens' DataStreamStat Int64
dataStreamStatMaximumTimestampLens = lens dataStreamStatMaximumTimestamp (\x y -> x {dataStreamStatMaximumTimestamp = y})

dataStreamStatsShardsLens :: Lens' DataStreamStats ShardResult
dataStreamStatsShardsLens = lens dataStreamStatsShards (\x y -> x {dataStreamStatsShards = y})

dataStreamStatsCountLens :: Lens' DataStreamStats Int
dataStreamStatsCountLens = lens dataStreamStatsCount (\x y -> x {dataStreamStatsCount = y})

dataStreamStatsBackingIndicesLens :: Lens' DataStreamStats Int
dataStreamStatsBackingIndicesLens = lens dataStreamStatsBackingIndices (\x y -> x {dataStreamStatsBackingIndices = y})

dataStreamStatsTotalStoreSizeBytesLens :: Lens' DataStreamStats Int64
dataStreamStatsTotalStoreSizeBytesLens = lens dataStreamStatsTotalStoreSizeBytes (\x y -> x {dataStreamStatsTotalStoreSizeBytes = y})

dataStreamStatsTotalStoreSizeLens :: Lens' DataStreamStats (Maybe Text)
dataStreamStatsTotalStoreSizeLens = lens dataStreamStatsTotalStoreSize (\x y -> x {dataStreamStatsTotalStoreSize = y})

dataStreamStatsDataStreamsLens :: Lens' DataStreamStats [DataStreamStat]
dataStreamStatsDataStreamsLens = lens dataStreamStatsDataStreams (\x y -> x {dataStreamStatsDataStreams = y})

-- Data Stream Lifecycle lenses

dataStreamLifecycleDownsamplingAfterLens :: Lens' DataStreamLifecycleDownsampling (Maybe Text)
dataStreamLifecycleDownsamplingAfterLens = lens dataStreamLifecycleDownsamplingAfter (\x y -> x {dataStreamLifecycleDownsamplingAfter = y})

dataStreamLifecycleDownsamplingFixedIntervalLens :: Lens' DataStreamLifecycleDownsampling (Maybe Text)
dataStreamLifecycleDownsamplingFixedIntervalLens = lens dataStreamLifecycleDownsamplingFixedInterval (\x y -> x {dataStreamLifecycleDownsamplingFixedInterval = y})

dataStreamLifecycleDataRetentionLens :: Lens' DataStreamLifecycle (Maybe Text)
dataStreamLifecycleDataRetentionLens = lens dataStreamLifecycleDataRetention (\x y -> x {dataStreamLifecycleDataRetention = y})

dataStreamLifecycleEnabledLens :: Lens' DataStreamLifecycle (Maybe Bool)
dataStreamLifecycleEnabledLens = lens dataStreamLifecycleEnabled (\x y -> x {dataStreamLifecycleEnabled = y})

dataStreamLifecycleDownsamplingLens :: Lens' DataStreamLifecycle (Maybe [DataStreamLifecycleDownsampling])
dataStreamLifecycleDownsamplingLens = lens dataStreamLifecycleDownsampling (\x y -> x {dataStreamLifecycleDownsampling = y})

dataStreamLifecycleDownsamplingMethodLens :: Lens' DataStreamLifecycle (Maybe DataStreamLifecycleDownsamplingMethod)
dataStreamLifecycleDownsamplingMethodLens = lens dataStreamLifecycleDownsamplingMethod (\x y -> x {dataStreamLifecycleDownsamplingMethod = y})

dataStreamLifecycleInfoNameLens :: Lens' DataStreamLifecycleInfo DataStreamName
dataStreamLifecycleInfoNameLens = lens dataStreamLifecycleInfoName (\x y -> x {dataStreamLifecycleInfoName = y})

dataStreamLifecycleInfoLifecycleLens :: Lens' DataStreamLifecycleInfo (Maybe DataStreamLifecycle)
dataStreamLifecycleInfoLifecycleLens = lens dataStreamLifecycleInfoLifecycle (\x y -> x {dataStreamLifecycleInfoLifecycle = y})

dataStreamLifecyclesLens :: Lens' GetDataStreamLifecyclesResponse [DataStreamLifecycleInfo]
dataStreamLifecyclesLens = lens dataStreamLifecycles (\x y -> x {dataStreamLifecycles = y})

-- Additional Data Stream Lifecycle lenses

dataStreamLifecycleEffectiveRetentionLens :: Lens' DataStreamLifecycle (Maybe Text)
dataStreamLifecycleEffectiveRetentionLens = lens dataStreamLifecycleEffectiveRetention (\x y -> x {dataStreamLifecycleEffectiveRetention = y})

dataStreamLifecycleRetentionDeterminedByLens :: Lens' DataStreamLifecycle (Maybe Text)
dataStreamLifecycleRetentionDeterminedByLens = lens dataStreamLifecycleRetentionDeterminedBy (\x y -> x {dataStreamLifecycleRetentionDeterminedBy = y})

dataStreamGlobalRetentionMaxRetentionLens :: Lens' DataStreamGlobalRetention (Maybe Text)
dataStreamGlobalRetentionMaxRetentionLens = lens dataStreamGlobalRetentionMaxRetention (\x y -> x {dataStreamGlobalRetentionMaxRetention = y})

dataStreamGlobalRetentionDefaultRetentionLens :: Lens' DataStreamGlobalRetention (Maybe Text)
dataStreamGlobalRetentionDefaultRetentionLens = lens dataStreamGlobalRetentionDefaultRetention (\x y -> x {dataStreamGlobalRetentionDefaultRetention = y})

dataStreamLifecyclesGlobalRetentionLens :: Lens' GetDataStreamLifecyclesResponse (Maybe DataStreamGlobalRetention)
dataStreamLifecyclesGlobalRetentionLens = lens dataStreamLifecyclesGlobalRetention (\x y -> x {dataStreamLifecyclesGlobalRetention = y})

-- $modifyDataStream
--
-- /Modify data stream/ (ES 7.16+) changes the backing indices of one or
-- more data streams in a single batched request. The wire format is
-- identical across ES 7.x, 8.x and 9.x, so the request builder lives
-- in "Database.Bloodhound.ElasticSearch7.Requests" and is re-exported
-- by the ES8 and ES9 client modules.

-- | One action inside a 'ModifyDataStreamRequest'. Each action
-- references a single ('DataStreamName', 'IndexName') pair: either
-- adding an existing index as a backing index for the named stream, or
-- removing a backing index from it.
--
-- Per the ES docs, adding indices with @add_backing_index@ can
-- potentially result in improper data stream behavior; this is
-- considered an expert-level API.
data ModifyDataStreamAction
  = AddBackingIndex DataStreamName IndexName
  | RemoveBackingIndex DataStreamName IndexName
  deriving stock (Eq, Show, Generic)

instance FromJSON ModifyDataStreamAction where
  parseJSON = withObject "ModifyDataStreamAction" $ \o -> do
    mAdd <- o .:? "add_backing_index"
    mRem <- o .:? "remove_backing_index"
    case (mAdd, mRem) of
      (Just _, Just _) ->
        fail
          "Invalid ModifyDataStreamAction: 'add_backing_index' and 'remove_backing_index' are mutually exclusive"
      (Just innerVal, Nothing) -> inner AddBackingIndex innerVal
      (Nothing, Just innerVal) -> inner RemoveBackingIndex innerVal
      (Nothing, Nothing) ->
        fail
          "Invalid ModifyDataStreamAction (expected exactly one of 'add_backing_index' or 'remove_backing_index')"
    where
      inner ctor = withObject "ModifyDataStreamAction target" $ \t ->
        ctor <$> t .: "data_stream" <*> t .: "index"

instance ToJSON ModifyDataStreamAction where
  toJSON (AddBackingIndex dsName ixName) =
    object
      [ "add_backing_index"
          .= object ["data_stream" .= dsName, "index" .= ixName]
      ]
  toJSON (RemoveBackingIndex dsName ixName) =
    object
      [ "remove_backing_index"
          .= object ["data_stream" .= dsName, "index" .= ixName]
      ]

-- | Request body for @POST /_data_stream/_modify@ (see
-- 'Database.Bloodhound.ElasticSearch7.Client.modifyDataStream'). Wraps
-- a list of 'ModifyDataStreamAction's. ES evaluates the actions
-- atomically and in order; an empty list is rejected by the server
-- (surfaced as an 'EsError' via 'StatusDependant').
newtype ModifyDataStreamRequest = ModifyDataStreamRequest
  { modifyDataStreamActions :: [ModifyDataStreamAction]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ModifyDataStreamRequest where
  parseJSON = withObject "ModifyDataStreamRequest" $ \o ->
    ModifyDataStreamRequest <$> o .: "actions"

instance ToJSON ModifyDataStreamRequest where
  toJSON (ModifyDataStreamRequest actions) =
    object ["actions" .= actions]

modifyDataStreamActionsLens :: Lens' ModifyDataStreamRequest [ModifyDataStreamAction]
modifyDataStreamActionsLens = lens modifyDataStreamActions (\x y -> x {modifyDataStreamActions = y})

putDataStreamsLifecycleRequestStreamsLens :: Lens' PutDataStreamsLifecycleRequest [DataStreamLifecycleInfo]
putDataStreamsLifecycleRequestStreamsLens = lens putDataStreamsLifecycleRequestStreams (\x y -> x {putDataStreamsLifecycleRequestStreams = y})

-- $dataStreamOptions
--
-- /Data Stream Options/ (ES 8.19+, also in ES 9.x) expose per-stream
-- feature toggles that live outside the lifecycle and ILM machinery.
-- The only documented option today is the @failure_store@, but the
-- wire shape is open-ended (@options@ is an arbitrary object), so the
-- 'DataStreamOptions' wrapper is structured to admit further fields
-- later without breaking the public API.
--
-- The wire format is identical across ES 8.19+ and 9.x, so the
-- request builders live in
-- "Database.Bloodhound.ElasticSearch7.Requests" (the shared
-- version-agnostic home) and are re-exported by the ES8 and ES9
-- client modules. Note: the endpoints do NOT exist in ES 7.x; the
-- shared placement follows the project's \"one wire format, one
-- builder\" convention rather than the actual server availability.

-- | Lifecycle configuration for the failure store of a data stream.
-- This is a strict subset of 'DataStreamLifecycle' (no downsampling,
-- no read-only fields) — the failure store lifecycle only honours the
-- @data_retention@ and @enabled@ keys.
data DataStreamFailureStoreLifecycle = DataStreamFailureStoreLifecycle
  { dataStreamFailureStoreLifecycleDataRetention :: Maybe Text,
    dataStreamFailureStoreLifecycleEnabled :: Maybe Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamFailureStoreLifecycle where
  parseJSON = withObject "DataStreamFailureStoreLifecycle" $ \o ->
    DataStreamFailureStoreLifecycle
      <$> o .:? "data_retention"
      <*> o .:? "enabled"

instance ToJSON DataStreamFailureStoreLifecycle where
  toJSON DataStreamFailureStoreLifecycle {..} =
    omitNulls
      [ "data_retention" .= dataStreamFailureStoreLifecycleDataRetention,
        "enabled" .= dataStreamFailureStoreLifecycleEnabled
      ]

-- | Configuration for the failure store of a data stream. Used both as
-- the interior of 'UpdateDataStreamOptionsRequest' (PUT) and as the
-- @options.failure_store@ field of a 'DataStreamOptions' (GET). All
-- fields are optional: an empty 'DataStreamFailureStore' is a valid
-- PUT body that simply clears any explicit @enabled@ override (per ES
-- docs, @enabled@ defaults to @true@ when set).
data DataStreamFailureStore = DataStreamFailureStore
  { dataStreamFailureStoreEnabled :: Maybe Bool,
    dataStreamFailureStoreLifecycle :: Maybe DataStreamFailureStoreLifecycle
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamFailureStore where
  parseJSON = withObject "DataStreamFailureStore" $ \o ->
    DataStreamFailureStore
      <$> o .:? "enabled"
      <*> o .:? "lifecycle"

instance ToJSON DataStreamFailureStore where
  toJSON DataStreamFailureStore {..} =
    omitNulls
      [ "enabled" .= dataStreamFailureStoreEnabled,
        "lifecycle" .= dataStreamFailureStoreLifecycle
      ]

-- | Request body for @PUT /_data_stream\/{name}/_options@ (see
-- 'Database.Bloodhound.ElasticSearch7.Client.updateDataStreamOptions').
-- Carries at most one 'DataStreamFailureStore'; the @failure_store@
-- key is omitted from the encoded body when the value is 'Nothing'.
--
-- The wire format of the wrapped 'DataStreamFailureStore' is
-- intentionally identical to that of the @failure_store@ field inside
-- a 'DataStreamOptions' (GET response side); the two newtypes are
-- kept distinct so the PUT-request and GET-response shapes can
-- diverge in future without breaking the public API.
--
-- The ES docs mark the PUT body as Required but do not specify the
-- server's reaction to an empty body (@{ }@, no @failure_store@
-- key); callers should prefer sending an explicit
-- 'DataStreamFailureStore'.
newtype UpdateDataStreamOptionsRequest = UpdateDataStreamOptionsRequest
  { updateDataStreamOptionsRequestFailureStore :: Maybe DataStreamFailureStore
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON UpdateDataStreamOptionsRequest where
  parseJSON = withObject "UpdateDataStreamOptionsRequest" $ \o ->
    UpdateDataStreamOptionsRequest <$> o .:? "failure_store"

instance ToJSON UpdateDataStreamOptionsRequest where
  toJSON (UpdateDataStreamOptionsRequest mFailureStore) =
    omitNulls ["failure_store" .= mFailureStore]

-- | Per-stream options returned inside the @data_streams@ array of a
-- 'GetDataStreamOptionsResponse' from
-- @GET /_data_stream\/{name}/_options@. The @failure_store@ field is
-- the only documented option today; it is decoded as 'Nothing' when
-- the stream has no options set (ES omits the key entirely for
-- unoptioned streams).
--
-- The @options@ object is open-ended on the server side; this type
-- silently ignores unknown keys (via 'aeson''s default
-- 'withObject' behaviour) so that future ES options decode without
-- breaking clients. The wire format of the wrapped
-- 'DataStreamFailureStore' is intentionally identical to that inside
-- an 'UpdateDataStreamOptionsRequest' (PUT request side); the two
-- newtypes are kept distinct so the GET-response and PUT-request
-- shapes can diverge in future without breaking the public API.
newtype DataStreamOptions = DataStreamOptions
  { dataStreamOptionsFailureStore :: Maybe DataStreamFailureStore
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamOptions where
  parseJSON = withObject "DataStreamOptions" $ \o ->
    DataStreamOptions <$> o .:? "failure_store"

instance ToJSON DataStreamOptions where
  toJSON (DataStreamOptions mFailureStore) =
    omitNulls ["failure_store" .= mFailureStore]

-- | One entry inside the @data_streams@ array of a
-- 'GetDataStreamOptionsResponse'. The per-stream name is read from
-- the @name@ JSON key. The @options@ field is 'Nothing' when the
-- stream has no options set: ES omits the @options@ key entirely for
-- unoptioned streams; we additionally tolerate an explicit @null@ for
-- robustness (both decode to 'Nothing').
data DataStreamOptionsEntry = DataStreamOptionsEntry
  { dataStreamOptionsEntryName :: DataStreamName,
    dataStreamOptionsEntryOptions :: Maybe DataStreamOptions
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamOptionsEntry where
  parseJSON = withObject "DataStreamOptionsEntry" $ \o ->
    DataStreamOptionsEntry
      <$> (DataStreamName <$> o .: "name")
      <*> o .:? "options"

instance ToJSON DataStreamOptionsEntry where
  toJSON DataStreamOptionsEntry {..} =
    omitNulls
      [ "name" .= dataStreamOptionsEntryName,
        "options" .= dataStreamOptionsEntryOptions
      ]

-- | Top-level response of @GET /_data_stream\/{name}/_options@.
-- Carries a flat list of 'DataStreamOptionsEntry' values in the
-- @data_streams@ array. An entry with @options = Nothing@ indicates
-- the corresponding stream has no options set.
newtype GetDataStreamOptionsResponse = GetDataStreamOptionsResponse
  { getDataStreamOptionsResponseDataStreams :: [DataStreamOptionsEntry]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON GetDataStreamOptionsResponse where
  parseJSON = withObject "GetDataStreamOptionsResponse" $ \o ->
    GetDataStreamOptionsResponse <$> o .: "data_streams"

instance ToJSON GetDataStreamOptionsResponse where
  toJSON (GetDataStreamOptionsResponse entries) =
    object ["data_streams" .= entries]

-- Data Stream Options lenses

dataStreamFailureStoreLifecycleDataRetentionLens :: Lens' DataStreamFailureStoreLifecycle (Maybe Text)
dataStreamFailureStoreLifecycleDataRetentionLens = lens dataStreamFailureStoreLifecycleDataRetention (\x y -> x {dataStreamFailureStoreLifecycleDataRetention = y})

dataStreamFailureStoreLifecycleEnabledLens :: Lens' DataStreamFailureStoreLifecycle (Maybe Bool)
dataStreamFailureStoreLifecycleEnabledLens = lens dataStreamFailureStoreLifecycleEnabled (\x y -> x {dataStreamFailureStoreLifecycleEnabled = y})

dataStreamFailureStoreEnabledLens :: Lens' DataStreamFailureStore (Maybe Bool)
dataStreamFailureStoreEnabledLens = lens dataStreamFailureStoreEnabled (\x y -> x {dataStreamFailureStoreEnabled = y})

dataStreamFailureStoreLifecycleLens :: Lens' DataStreamFailureStore (Maybe DataStreamFailureStoreLifecycle)
dataStreamFailureStoreLifecycleLens = lens dataStreamFailureStoreLifecycle (\x y -> x {dataStreamFailureStoreLifecycle = y})

updateDataStreamOptionsRequestFailureStoreLens :: Lens' UpdateDataStreamOptionsRequest (Maybe DataStreamFailureStore)
updateDataStreamOptionsRequestFailureStoreLens = lens updateDataStreamOptionsRequestFailureStore (\x y -> x {updateDataStreamOptionsRequestFailureStore = y})

dataStreamOptionsFailureStoreLens :: Lens' DataStreamOptions (Maybe DataStreamFailureStore)
dataStreamOptionsFailureStoreLens = lens dataStreamOptionsFailureStore (\x y -> x {dataStreamOptionsFailureStore = y})

dataStreamOptionsEntryNameLens :: Lens' DataStreamOptionsEntry DataStreamName
dataStreamOptionsEntryNameLens = lens dataStreamOptionsEntryName (\x y -> x {dataStreamOptionsEntryName = y})

dataStreamOptionsEntryOptionsLens :: Lens' DataStreamOptionsEntry (Maybe DataStreamOptions)
dataStreamOptionsEntryOptionsLens = lens dataStreamOptionsEntryOptions (\x y -> x {dataStreamOptionsEntryOptions = y})

getDataStreamOptionsResponseDataStreamsLens :: Lens' GetDataStreamOptionsResponse [DataStreamOptionsEntry]
getDataStreamOptionsResponseDataStreamsLens = lens getDataStreamOptionsResponseDataStreams (\x y -> x {getDataStreamOptionsResponseDataStreams = y})
