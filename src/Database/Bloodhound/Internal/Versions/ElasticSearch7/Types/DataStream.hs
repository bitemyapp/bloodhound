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
    SamplingMethod (..),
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
    dataStreamSystemLens,
    dataStreamReplicatedLens,
    dataStreamMetaLens,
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

    -- * Data stream lifecycle stats (GET /_lifecycle/stats)
    DataStreamLifecycleStats (..),
    DataStreamLifecycleStatsEntry (..),
    dataStreamLifecycleStatsLastRunDurationInMillisLens,
    dataStreamLifecycleStatsLastRunDurationLens,
    dataStreamLifecycleStatsTimeBetweenStartsInMillisLens,
    dataStreamLifecycleStatsTimeBetweenStartsLens,
    dataStreamLifecycleStatsCountLens,
    dataStreamLifecycleStatsDataStreamsLens,
    dataStreamLifecycleStatsEntryNameLens,
    dataStreamLifecycleStatsEntryBackingIndicesInTotalLens,
    dataStreamLifecycleStatsEntryBackingIndicesInErrorLens,

    -- * Explain data stream lifecycle (GET /{index}/_lifecycle/explain)
    ExplainDataStreamLifecycleResponse (..),
    ExplainDataStreamLifecycleIndex (..),
    explainDataStreamLifecycleResponseIndicesLens,
    explainDataStreamLifecycleIndexIndexLens,
    explainDataStreamLifecycleIndexManagedByLifecycleLens,
    explainDataStreamLifecycleIndexCreationDateMillisLens,
    explainDataStreamLifecycleIndexTimeSinceIndexCreationLens,
    explainDataStreamLifecycleIndexRolloverDateMillisLens,
    explainDataStreamLifecycleIndexTimeSinceRolloverLens,
    explainDataStreamLifecycleIndexLifecycleLens,
    explainDataStreamLifecycleIndexGenerationTimeLens,
    explainDataStreamLifecycleIndexErrorLens,
    ExplainDataStreamLifecycleOptions (..),
    defaultExplainDataStreamLifecycleOptions,
    GetDataStreamMappingsOptions (..),
    defaultGetDataStreamMappingsOptions,
    UpdateDataStreamMappingsOptions (..),
    defaultUpdateDataStreamMappingsOptions,
    GetDataStreamSettingsOptions (..),
    defaultGetDataStreamSettingsOptions,
    UpdateDataStreamSettingsOptions (..),
    defaultUpdateDataStreamSettingsOptions,

    -- * Data stream mappings (GET/PUT /_data_stream/{name}/_mappings)
    GetDataStreamMappingsResponse (..),
    GetDataStreamMappingsEntry (..),
    UpdateDataStreamMappingsResponse (..),
    UpdateDataStreamMappingsEntry (..),
    getDataStreamMappingsResponseDataStreamsLens,
    getDataStreamMappingsEntryNameLens,
    getDataStreamMappingsEntryMappingsLens,
    getDataStreamMappingsEntryEffectiveMappingsLens,
    updateDataStreamMappingsResponseDataStreamsLens,
    updateDataStreamMappingsEntryNameLens,
    updateDataStreamMappingsEntryAppliedToDataStreamLens,
    updateDataStreamMappingsEntryErrorLens,
    updateDataStreamMappingsEntryMappingsLens,
    updateDataStreamMappingsEntryEffectiveMappingsLens,

    -- * Data stream settings (GET/PUT /_data_stream/{name}/_settings)
    GetDataStreamSettingsResponse (..),
    GetDataStreamSettingsEntry (..),
    UpdateDataStreamSettingsResponse (..),
    UpdateDataStreamSettingsEntry (..),
    IndexSettingsResults (..),
    IndexSettingError (..),
    getDataStreamSettingsResponseDataStreamsLens,
    getDataStreamSettingsEntryNameLens,
    getDataStreamSettingsEntrySettingsLens,
    getDataStreamSettingsEntryEffectiveSettingsLens,
    updateDataStreamSettingsResponseDataStreamsLens,
    updateDataStreamSettingsEntryNameLens,
    updateDataStreamSettingsEntryAppliedToDataStreamLens,
    updateDataStreamSettingsEntryErrorLens,
    updateDataStreamSettingsEntrySettingsLens,
    updateDataStreamSettingsEntryEffectiveSettingsLens,
    updateDataStreamSettingsEntryIndexSettingsResultsLens,
    indexSettingsResultsAppliedToDataStreamOnlyLens,
    indexSettingsResultsAppliedToDataStreamAndBackingIndicesLens,
    indexSettingsResultsErrorsLens,
    indexSettingErrorIndexLens,
    indexSettingErrorErrorLens,
  )
where

import Data.Int (Int64)
import Data.Map.Strict qualified as M
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Indices (SamplingMethod (..), TemplateName)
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
    -- NB: @hidden@ is strict 'Bool' because ES documents it as
    -- always-present on the @GET /_data_stream@ response; the
    -- @system@\/@replicated@ flags below are documented as optional
    -- informational fields and are therefore 'Maybe'.
    dataStreamHidden :: Bool,
    -- | @system@ (Boolean). If @true@ the stream is created and managed
    -- by an Elastic stack component and cannot be modified through
    -- normal user interaction. Informational, response-only; emitted by
    -- ES on the @GET /_data_stream@ response and parsed as 'Nothing'
    -- when the server omits it (older ES 7.x patch releases).
    dataStreamSystem :: Maybe Bool,
    -- | @replicated@ (Boolean). If @true@ the stream is created and
    -- managed by cross-cluster replication and the local cluster cannot
    -- write into it or change its mappings. Informational,
    -- response-only; 'Nothing' when the server omits it.
    dataStreamReplicated :: Maybe Bool,
    -- | @_meta@ (object). Custom metadata copied from the @_meta@ object
    -- of the stream's matching index template. Per the ES docs this
    -- property is omitted by the server when empty, so it is decoded as
    -- 'Nothing' in that case (and when explicitly @null@). Typed as
    -- 'Object' (not 'Value') to match both the documented \"(object)\"
    -- wire type and the closest existing precedent
    -- 'ComponentTemplate.cpMeta' — the index-template @_meta@ is the
    -- exact source of this field, so a non-object payload would be a
    -- server bug we surface as a decode failure rather than paper over.
    dataStreamMeta :: Maybe Object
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
      <*> o .:? "system"
      <*> o .:? "replicated"
      <*> o .:? "_meta"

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
        "hidden" .= dataStreamHidden,
        "system" .= dataStreamSystem,
        "replicated" .= dataStreamReplicated,
        "_meta" .= dataStreamMeta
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
-- downsampling array to be present. This is the shared 'SamplingMethod'
-- enum from "Database.Bloodhound.Internal.Versions.Common.Types.Indices",
-- re-exported here so callers of the ES7 data-stream lifecycle API can
-- spell it next to 'DataStreamLifecycle'.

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
    dataStreamLifecycleDownsamplingMethod :: Maybe SamplingMethod,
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

dataStreamSystemLens :: Lens' DataStream (Maybe Bool)
dataStreamSystemLens = lens dataStreamSystem (\x y -> x {dataStreamSystem = y})

dataStreamReplicatedLens :: Lens' DataStream (Maybe Bool)
dataStreamReplicatedLens = lens dataStreamReplicated (\x y -> x {dataStreamReplicated = y})

dataStreamMetaLens :: Lens' DataStream (Maybe Object)
dataStreamMetaLens = lens dataStreamMeta (\x y -> x {dataStreamMeta = y})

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

dataStreamLifecycleDownsamplingMethodLens :: Lens' DataStreamLifecycle (Maybe SamplingMethod)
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

-- $dataStreamLifecycleStats
--
-- /Data Stream Lifecycle Stats/ (ES 8.12+, also in ES 9.x) returns
-- runtime statistics about the data stream lifecycle service across
-- the cluster. The endpoint is @GET /_lifecycle/stats@ — note that
-- the path lives at the index level (no @_data_stream@ segment),
-- because the lifecycle service manages the backing indices rather
-- than the streams directly.
--
-- The wire format is identical across ES 8.x and 9.x, so the request
-- builder lives in "Database.Bloodhound.ElasticSearch8.Requests" and
-- is re-exported by the ES9 client module.

-- | Per-stream entry inside the @data_streams@ array of a
-- 'DataStreamLifecycleStats' response from @GET /_lifecycle/stats@.
-- The @backing_indices_in_total@ \/ @backing_indices_in_error@ pair
-- summarises the health of the stream's backing indices at query
-- time.
data DataStreamLifecycleStatsEntry = DataStreamLifecycleStatsEntry
  { dataStreamLifecycleStatsEntryName :: DataStreamName,
    dataStreamLifecycleStatsEntryBackingIndicesInTotal :: Int,
    dataStreamLifecycleStatsEntryBackingIndicesInError :: Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamLifecycleStatsEntry where
  parseJSON = withObject "DataStreamLifecycleStatsEntry" $ \o ->
    DataStreamLifecycleStatsEntry
      <$> (DataStreamName <$> o .: "name")
      <*> o .: "backing_indices_in_total"
      <*> o .: "backing_indices_in_error"

instance ToJSON DataStreamLifecycleStatsEntry where
  toJSON DataStreamLifecycleStatsEntry {..} =
    object
      [ "name" .= dataStreamLifecycleStatsEntryName,
        "backing_indices_in_total" .= dataStreamLifecycleStatsEntryBackingIndicesInTotal,
        "backing_indices_in_error" .= dataStreamLifecycleStatsEntryBackingIndicesInError
      ]

-- | Top-level response of @GET /_lifecycle/stats@. Carries aggregate
-- timing information about the lifecycle service's run loop plus a
-- per-stream breakdown of backing-index health in @data_streams@.
--
-- /Field-name note/: the ES OpenAPI schema lists the stream-count
-- field as @data_stream_count@ (singular), but the documented JSON
-- example and observed server responses emit @data_streams_count@
-- (plural). We accept either key on decode to tolerate both; on
-- encode we emit the plural form, matching the documented example.
--
-- The human-readable @last_run_duration@ and @time_between_starts@
-- strings are only emitted by ES when the request carries
-- @human=true@; they are decoded as 'Nothing' otherwise (the
-- @..._in_millis@ numeric variants are always present on a populated
-- response, but are decoded leniently as 'Maybe' to tolerate the
-- empty-cluster response shape).
data DataStreamLifecycleStats = DataStreamLifecycleStats
  { dataStreamLifecycleStatsLastRunDurationInMillis :: Maybe Int64,
    dataStreamLifecycleStatsLastRunDuration :: Maybe Text,
    dataStreamLifecycleStatsTimeBetweenStartsInMillis :: Maybe Int64,
    dataStreamLifecycleStatsTimeBetweenStarts :: Maybe Text,
    dataStreamLifecycleStatsCount :: Int,
    dataStreamLifecycleStatsDataStreams :: [DataStreamLifecycleStatsEntry]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamLifecycleStats where
  parseJSON = withObject "DataStreamLifecycleStats" $ \o -> do
    mSingular <- o .:? "data_stream_count"
    mPlural <- o .:? "data_streams_count"
    count <- case (mSingular, mPlural) of
      (Just c, _) -> pure c
      (_, Just c) -> pure c
      (Nothing, Nothing) -> fail "Missing key \"data_streams_count\" (or \"data_stream_count\")"
    DataStreamLifecycleStats
      <$> o .:? "last_run_duration_in_millis"
      <*> o .:? "last_run_duration"
      <*> o .:? "time_between_starts_in_millis"
      <*> o .:? "time_between_starts"
      <*> pure count
      <*> o .:? "data_streams" .!= []

instance ToJSON DataStreamLifecycleStats where
  toJSON DataStreamLifecycleStats {..} =
    omitNulls
      [ "last_run_duration_in_millis" .= dataStreamLifecycleStatsLastRunDurationInMillis,
        "last_run_duration" .= dataStreamLifecycleStatsLastRunDuration,
        "time_between_starts_in_millis" .= dataStreamLifecycleStatsTimeBetweenStartsInMillis,
        "time_between_starts" .= dataStreamLifecycleStatsTimeBetweenStarts,
        "data_streams_count" .= dataStreamLifecycleStatsCount,
        "data_streams" .= dataStreamLifecycleStatsDataStreams
      ]

-- $explainDataStreamLifecycle
--
-- /Explain Data Stream Lifecycle/ (ES 8.11+, also in ES 9.x) returns
-- the per-index lifecycle status for one or more backing indices. The
-- endpoint is @GET /{index}/_lifecycle/explain@ — note that the path
-- parameter is an @index@ (typically a backing index of the form
-- @.ds-<stream>-<date>-<generation>@), not a data-stream name; the
-- @index@ path parameter accepts a comma-separated list, matching the
-- rest of the indices API.
--
-- The wire format is identical across ES 8.x and 9.x, so the request
-- builder lives in "Database.Bloodhound.ElasticSearch8.Requests" and
-- is re-exported by the ES9 client module.

-- | Per-index entry inside the @indices@ map of an
-- 'ExplainDataStreamLifecycleResponse' from
-- @GET /{index}/_lifecycle/explain@.
--
-- The @error@ field is 'Nothing' on success; on lifecycle execution
-- errors ES emits it as a string (often itself a JSON object
-- stringified), so callers needing structured access must decode it
-- themselves. Almost all timing fields are optional and are
-- mutually-absent when the index is not lifecycle-managed.
data ExplainDataStreamLifecycleIndex = ExplainDataStreamLifecycleIndex
  { explainDataStreamLifecycleIndexIndex :: IndexName,
    explainDataStreamLifecycleIndexManagedByLifecycle :: Bool,
    explainDataStreamLifecycleIndexCreationDateMillis :: Maybe Int64,
    explainDataStreamLifecycleIndexTimeSinceIndexCreation :: Maybe Text,
    explainDataStreamLifecycleIndexRolloverDateMillis :: Maybe Int64,
    explainDataStreamLifecycleIndexTimeSinceRollover :: Maybe Text,
    explainDataStreamLifecycleIndexLifecycle :: Maybe DataStreamLifecycle,
    explainDataStreamLifecycleIndexGenerationTime :: Maybe Text,
    explainDataStreamLifecycleIndexError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ExplainDataStreamLifecycleIndex where
  parseJSON = withObject "ExplainDataStreamLifecycleIndex" $ \o ->
    ExplainDataStreamLifecycleIndex
      <$> o .: "index"
      <*> o .: "managed_by_lifecycle"
      <*> o .:? "index_creation_date_millis"
      <*> o .:? "time_since_index_creation"
      <*> o .:? "rollover_date_millis"
      <*> o .:? "time_since_rollover"
      <*> o .:? "lifecycle"
      <*> o .:? "generation_time"
      <*> o .:? "error"

instance ToJSON ExplainDataStreamLifecycleIndex where
  toJSON ExplainDataStreamLifecycleIndex {..} =
    omitNulls
      [ "index" .= explainDataStreamLifecycleIndexIndex,
        "managed_by_lifecycle" .= explainDataStreamLifecycleIndexManagedByLifecycle,
        "index_creation_date_millis" .= explainDataStreamLifecycleIndexCreationDateMillis,
        "time_since_index_creation" .= explainDataStreamLifecycleIndexTimeSinceIndexCreation,
        "rollover_date_millis" .= explainDataStreamLifecycleIndexRolloverDateMillis,
        "time_since_rollover" .= explainDataStreamLifecycleIndexTimeSinceRollover,
        "lifecycle" .= explainDataStreamLifecycleIndexLifecycle,
        "generation_time" .= explainDataStreamLifecycleIndexGenerationTime,
        "error" .= explainDataStreamLifecycleIndexError
      ]

-- | Top-level response of @GET /{index}/_lifecycle/explain@. The
-- @indices@ field is a 'Map' keyed by index name (the same name as
-- the entry's @index@ field). Map keys are decoded via the
-- 'FromJSONKey' instance on 'IndexName' and are therefore /not/
-- subject to the value-level 'mkIndexNameSystem' validation that
-- 'IndexName'\'s 'FromJSON' performs — the server may legitimately
-- echo back indices whose names the client would refuse to create.
-- An entry with @managed_by_lifecycle = False@ indicates the
-- corresponding backing index is not under DSL management.
newtype ExplainDataStreamLifecycleResponse = ExplainDataStreamLifecycleResponse
  { explainDataStreamLifecycleResponseIndices :: M.Map IndexName ExplainDataStreamLifecycleIndex
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ExplainDataStreamLifecycleResponse where
  parseJSON = withObject "ExplainDataStreamLifecycleResponse" $ \o ->
    ExplainDataStreamLifecycleResponse <$> o .: "indices"

instance ToJSON ExplainDataStreamLifecycleResponse where
  toJSON (ExplainDataStreamLifecycleResponse indices) =
    object ["indices" .= indices]

-- | URI query parameters accepted by
-- @GET /{index}/_lifecycle/explain@. Each field maps 1:1 to a
-- query-string parameter documented at
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-indices-explain-data-lifecycle>.
data ExplainDataStreamLifecycleOptions = ExplainDataStreamLifecycleOptions
  { -- | @include_defaults@ — when @'Just' 'True'@, return default
    -- lifecycle values for entries that have no explicit configuration.
    explainDataStreamLifecycleOptionsIncludeDefaults :: Maybe Bool,
    -- | @master_timeout@ — time to wait for the master node to respond
    -- (e.g. @\"30s\"@, @\"1m\"@). 'Nothing' uses the server default.
    explainDataStreamLifecycleOptionsMasterTimeout :: Maybe Text
  }

-- | 'ExplainDataStreamLifecycleOptions' with every parameter set to
-- 'Nothing'. Produces no query string, so a call made with this value
-- is byte-identical to a parameterless call.
defaultExplainDataStreamLifecycleOptions :: ExplainDataStreamLifecycleOptions
defaultExplainDataStreamLifecycleOptions =
  ExplainDataStreamLifecycleOptions
    { explainDataStreamLifecycleOptionsIncludeDefaults = Nothing,
      explainDataStreamLifecycleOptionsMasterTimeout = Nothing
    }

-- | URI query parameters accepted by
-- @GET /_data_stream\/{name}/_mappings@ (ES 9.1+).
data GetDataStreamMappingsOptions = GetDataStreamMappingsOptions
  { -- | @master_timeout@ — time to wait for the master node to respond.
    getDataStreamMappingsOptionsMasterTimeout :: Maybe Text
  }

-- | 'GetDataStreamMappingsOptions' with every parameter set to
-- 'Nothing'. Produces no query string.
defaultGetDataStreamMappingsOptions :: GetDataStreamMappingsOptions
defaultGetDataStreamMappingsOptions =
  GetDataStreamMappingsOptions
    { getDataStreamMappingsOptionsMasterTimeout = Nothing
    }

-- | URI query parameters accepted by
-- @PUT /_data_stream\/{name}/_mappings@ (ES 9.2+).
data UpdateDataStreamMappingsOptions = UpdateDataStreamMappingsOptions
  { -- | @dry_run@ — when @'Just' 'True'@, simulate the update without
    -- applying it. The response carries the @mappings@\/@effective_mappings@
    -- that /would/ result from the change.
    updateDataStreamMappingsOptionsDryRun :: Maybe Bool,
    -- | @master_timeout@ — time to wait for the master node to respond.
    updateDataStreamMappingsOptionsMasterTimeout :: Maybe Text,
    -- | @timeout@ — time to wait for the update to take effect on each
    -- backing index.
    updateDataStreamMappingsOptionsTimeout :: Maybe Text
  }

-- | 'UpdateDataStreamMappingsOptions' with every parameter set to
-- 'Nothing'. Produces no query string.
defaultUpdateDataStreamMappingsOptions :: UpdateDataStreamMappingsOptions
defaultUpdateDataStreamMappingsOptions =
  UpdateDataStreamMappingsOptions
    { updateDataStreamMappingsOptionsDryRun = Nothing,
      updateDataStreamMappingsOptionsMasterTimeout = Nothing,
      updateDataStreamMappingsOptionsTimeout = Nothing
    }

-- | URI query parameters accepted by
-- @GET /_data_stream\/{name}/_settings@ (ES 9.1+).
data GetDataStreamSettingsOptions = GetDataStreamSettingsOptions
  { -- | @master_timeout@ — time to wait for the master node to respond.
    getDataStreamSettingsOptionsMasterTimeout :: Maybe Text
  }

-- | 'GetDataStreamSettingsOptions' with every parameter set to
-- 'Nothing'. Produces no query string.
defaultGetDataStreamSettingsOptions :: GetDataStreamSettingsOptions
defaultGetDataStreamSettingsOptions =
  GetDataStreamSettingsOptions
    { getDataStreamSettingsOptionsMasterTimeout = Nothing
    }

-- | URI query parameters accepted by
-- @PUT /_data_stream\/{name}/_settings@ (ES 9.1+, also documented as
-- available in 8.19).
data UpdateDataStreamSettingsOptions = UpdateDataStreamSettingsOptions
  { -- | @dry_run@ — when @'Just' 'True'@, simulate the update without
    -- applying it.
    updateDataStreamSettingsOptionsDryRun :: Maybe Bool,
    -- | @master_timeout@ — time to wait for the master node to respond.
    updateDataStreamSettingsOptionsMasterTimeout :: Maybe Text,
    -- | @timeout@ — time to wait for the update to take effect on each
    -- backing index.
    updateDataStreamSettingsOptionsTimeout :: Maybe Text
  }

-- | 'UpdateDataStreamSettingsOptions' with every parameter set to
-- 'Nothing'. Produces no query string.
defaultUpdateDataStreamSettingsOptions :: UpdateDataStreamSettingsOptions
defaultUpdateDataStreamSettingsOptions =
  UpdateDataStreamSettingsOptions
    { updateDataStreamSettingsOptionsDryRun = Nothing,
      updateDataStreamSettingsOptionsMasterTimeout = Nothing,
      updateDataStreamSettingsOptionsTimeout = Nothing
    }

-- $dataStreamMappings
--
-- /Data Stream Mappings/ (ES 9.1+ for GET, 9.2+ for PUT) expose and
-- override the mapping configuration that lives at the data-stream
-- level rather than on the backing indices or the index template.
-- The wire format is specific to ES 9.x, so the request builders
-- live in "Database.Bloodhound.ElasticSearch9.Requests". Note that
-- ES uses the plural @_mappings@ path segment for both endpoints
-- (not the singular @_mapping@ used by the indices API), matching
-- the documented operation paths
-- (operation-indices-get-data-stream-mappings,
-- operation-indices-put-data-stream-mappings).
--
-- The @mappings@ and @effective_mappings@ objects are kept opaque as
-- 'Value' because the ES mapping object is schema-unstable across
-- releases; callers needing structured access should decode 'Value'
-- into their own type. The PUT request body is similarly polymorphic
-- (see 'Database.Bloodhound.ElasticSearch9.Requests.putDataStreamMappings').

-- | Per-stream entry in a 'GetDataStreamMappingsResponse'. The
-- @mappings@ object is the user-provided mapping override for the
-- stream; @effective_mappings@ is the merge of @mappings@ with the
-- template's mappings (what will be applied on the next rollover).
data GetDataStreamMappingsEntry = GetDataStreamMappingsEntry
  { getDataStreamMappingsEntryName :: DataStreamName,
    getDataStreamMappingsEntryMappings :: Value,
    getDataStreamMappingsEntryEffectiveMappings :: Value
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON GetDataStreamMappingsEntry where
  parseJSON = withObject "GetDataStreamMappingsEntry" $ \o ->
    GetDataStreamMappingsEntry
      <$> (DataStreamName <$> o .: "name")
      <*> o .: "mappings"
      <*> o .: "effective_mappings"

instance ToJSON GetDataStreamMappingsEntry where
  toJSON GetDataStreamMappingsEntry {..} =
    object
      [ "name" .= getDataStreamMappingsEntryName,
        "mappings" .= getDataStreamMappingsEntryMappings,
        "effective_mappings" .= getDataStreamMappingsEntryEffectiveMappings
      ]

-- | Top-level response of @GET /_data_stream\/{name}/_mappings@.
-- Carries a flat list of 'GetDataStreamMappingsEntry' values in the
-- @data_streams@ array.
newtype GetDataStreamMappingsResponse = GetDataStreamMappingsResponse
  { getDataStreamMappingsResponseDataStreams :: [GetDataStreamMappingsEntry]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON GetDataStreamMappingsResponse where
  parseJSON = withObject "GetDataStreamMappingsResponse" $ \o ->
    GetDataStreamMappingsResponse <$> o .: "data_streams"

instance ToJSON GetDataStreamMappingsResponse where
  toJSON (GetDataStreamMappingsResponse streams) =
    object ["data_streams" .= streams]

-- | Per-stream entry in an 'UpdateDataStreamMappingsResponse'. The
-- @applied_to_data_stream@ flag is the success signal: ES returns
-- HTTP 200 regardless, surfacing per-stream failures via
-- @applied_to_data_stream = False@ plus a populated @error@ string
-- (rather than via an HTTP error status). The @mappings@ and
-- @effective_mappings@ objects are present even on failure (possibly
-- as empty objects), mirroring 'GetDataStreamMappingsEntry'.
data UpdateDataStreamMappingsEntry = UpdateDataStreamMappingsEntry
  { updateDataStreamMappingsEntryName :: DataStreamName,
    updateDataStreamMappingsEntryAppliedToDataStream :: Bool,
    updateDataStreamMappingsEntryError :: Maybe Text,
    updateDataStreamMappingsEntryMappings :: Value,
    updateDataStreamMappingsEntryEffectiveMappings :: Value
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON UpdateDataStreamMappingsEntry where
  parseJSON = withObject "UpdateDataStreamMappingsEntry" $ \o ->
    UpdateDataStreamMappingsEntry
      <$> (DataStreamName <$> o .: "name")
      <*> o .: "applied_to_data_stream"
      <*> o .:? "error"
      <*> o .:? "mappings" .!= Object mempty
      <*> o .:? "effective_mappings" .!= Object mempty

instance ToJSON UpdateDataStreamMappingsEntry where
  toJSON UpdateDataStreamMappingsEntry {..} =
    omitNulls
      [ "name" .= updateDataStreamMappingsEntryName,
        "applied_to_data_stream" .= updateDataStreamMappingsEntryAppliedToDataStream,
        "error" .= updateDataStreamMappingsEntryError,
        "mappings" .= updateDataStreamMappingsEntryMappings,
        "effective_mappings" .= updateDataStreamMappingsEntryEffectiveMappings
      ]

-- | Top-level response of @PUT /_data_stream\/{name}/_mappings@.
newtype UpdateDataStreamMappingsResponse = UpdateDataStreamMappingsResponse
  { updateDataStreamMappingsResponseDataStreams :: [UpdateDataStreamMappingsEntry]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON UpdateDataStreamMappingsResponse where
  parseJSON = withObject "UpdateDataStreamMappingsResponse" $ \o ->
    UpdateDataStreamMappingsResponse <$> o .: "data_streams"

instance ToJSON UpdateDataStreamMappingsResponse where
  toJSON (UpdateDataStreamMappingsResponse streams) =
    object ["data_streams" .= streams]

-- $dataStreamSettings
--
-- /Data Stream Settings/ (ES 9.1+ for GET, 9.1+ for PUT; PUT also
-- documented as available in 8.19) expose and override the
-- index-settings configuration that lives at the data-stream level
-- rather than on the backing indices or the index template. The
-- wire format is specific to ES 9.x, so the request builders live
-- in "Database.Bloodhound.ElasticSearch9.Requests".
--
-- Like the mappings endpoints, the @settings@ and
-- @effective_settings@ objects are kept opaque as 'Value'. The PUT
-- request body is polymorphic.
--
-- /Numeric-as-string/: ES returns numeric settings values (e.g.
-- @number_of_shards@) as JSON strings inside the @settings@ object.
-- 'Value' preserves these verbatim without coercion; callers should
-- decode with that in mind.

-- | Per-stream entry in a 'GetDataStreamSettingsResponse'. The
-- @settings@ object is the user-provided settings override for the
-- stream; @effective_settings@ is the merge of @settings@ with the
-- template's settings (what will be applied on the next rollover).
data GetDataStreamSettingsEntry = GetDataStreamSettingsEntry
  { getDataStreamSettingsEntryName :: DataStreamName,
    getDataStreamSettingsEntrySettings :: Value,
    getDataStreamSettingsEntryEffectiveSettings :: Value
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON GetDataStreamSettingsEntry where
  parseJSON = withObject "GetDataStreamSettingsEntry" $ \o ->
    GetDataStreamSettingsEntry
      <$> (DataStreamName <$> o .: "name")
      <*> o .: "settings"
      <*> o .: "effective_settings"

instance ToJSON GetDataStreamSettingsEntry where
  toJSON GetDataStreamSettingsEntry {..} =
    object
      [ "name" .= getDataStreamSettingsEntryName,
        "settings" .= getDataStreamSettingsEntrySettings,
        "effective_settings" .= getDataStreamSettingsEntryEffectiveSettings
      ]

-- | Top-level response of @GET /_data_stream\/{name}/_settings@.
newtype GetDataStreamSettingsResponse = GetDataStreamSettingsResponse
  { getDataStreamSettingsResponseDataStreams :: [GetDataStreamSettingsEntry]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON GetDataStreamSettingsResponse where
  parseJSON = withObject "GetDataStreamSettingsResponse" $ \o ->
    GetDataStreamSettingsResponse <$> o .: "data_streams"

instance ToJSON GetDataStreamSettingsResponse where
  toJSON (GetDataStreamSettingsResponse streams) =
    object ["data_streams" .= streams]

-- | Per-setting application breakdown returned inside an
-- 'UpdateDataStreamSettingsEntry'. The two lists classify the
-- requested settings by where they were actually applied: live
-- settings (e.g. @index.number_of_replicas@) are applied to both
-- the data stream and its backing indices immediately
-- ('appliedToDataStreamAndBackingIndices'); rollover-only settings
-- (e.g. @index.number_of_shards@) are applied to the stream and
-- take effect on the next rollover
-- ('appliedToDataStreamOnly'). Per-index errors, when present, are
-- reported in 'indexSettingsResultsErrors'.
data IndexSettingsResults = IndexSettingsResults
  { indexSettingsResultsAppliedToDataStreamOnly :: [Text],
    indexSettingsResultsAppliedToDataStreamAndBackingIndices :: [Text],
    indexSettingsResultsErrors :: [IndexSettingError]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON IndexSettingsResults where
  parseJSON = withObject "IndexSettingsResults" $ \o ->
    IndexSettingsResults
      <$> o .:? "applied_to_data_stream_only" .!= []
      <*> o .:? "applied_to_data_stream_and_backing_indices" .!= []
      <*> o .:? "errors" .!= []

instance ToJSON IndexSettingsResults where
  toJSON IndexSettingsResults {..} =
    omitNulls
      [ "applied_to_data_stream_only" .= indexSettingsResultsAppliedToDataStreamOnly,
        "applied_to_data_stream_and_backing_indices" .= indexSettingsResultsAppliedToDataStreamAndBackingIndices,
        "errors" .= indexSettingsResultsErrors
      ]

-- | Per-index error inside 'indexSettingsResultsErrors'. The @index@
-- field names the backing index that rejected the setting; @error@
-- is the server-supplied error string.
data IndexSettingError = IndexSettingError
  { indexSettingErrorIndex :: Text,
    indexSettingErrorError :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON IndexSettingError where
  parseJSON = withObject "IndexSettingError" $ \o ->
    IndexSettingError
      <$> o .: "index"
      <*> o .: "error"

instance ToJSON IndexSettingError where
  toJSON IndexSettingError {..} =
    object
      [ "index" .= indexSettingErrorIndex,
        "error" .= indexSettingErrorError
      ]

-- | Per-stream entry in an 'UpdateDataStreamSettingsResponse'. Mirrors
-- 'GetDataStreamSettingsEntry' but adds the success signal
-- @applied_to_data_stream@ (ES returns HTTP 200 regardless,
-- surfacing per-stream failures via @applied_to_data_stream = False@
-- plus a populated @error@), the optional top-level @error@ string
-- for whole-stream rejection, and the per-setting application
-- breakdown in 'updateDataStreamSettingsEntryIndexSettingsResults'.
data UpdateDataStreamSettingsEntry = UpdateDataStreamSettingsEntry
  { updateDataStreamSettingsEntryName :: DataStreamName,
    updateDataStreamSettingsEntryAppliedToDataStream :: Bool,
    updateDataStreamSettingsEntryError :: Maybe Text,
    updateDataStreamSettingsEntrySettings :: Value,
    updateDataStreamSettingsEntryEffectiveSettings :: Value,
    updateDataStreamSettingsEntryIndexSettingsResults :: Maybe IndexSettingsResults
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON UpdateDataStreamSettingsEntry where
  parseJSON = withObject "UpdateDataStreamSettingsEntry" $ \o ->
    UpdateDataStreamSettingsEntry
      <$> (DataStreamName <$> o .: "name")
      <*> o .: "applied_to_data_stream"
      <*> o .:? "error"
      <*> o .:? "settings" .!= Object mempty
      <*> o .:? "effective_settings" .!= Object mempty
      <*> o .:? "index_settings_results"

instance ToJSON UpdateDataStreamSettingsEntry where
  toJSON UpdateDataStreamSettingsEntry {..} =
    omitNulls
      [ "name" .= updateDataStreamSettingsEntryName,
        "applied_to_data_stream" .= updateDataStreamSettingsEntryAppliedToDataStream,
        "error" .= updateDataStreamSettingsEntryError,
        "settings" .= updateDataStreamSettingsEntrySettings,
        "effective_settings" .= updateDataStreamSettingsEntryEffectiveSettings,
        "index_settings_results" .= updateDataStreamSettingsEntryIndexSettingsResults
      ]

-- | Top-level response of @PUT /_data_stream\/{name}/_settings@.
newtype UpdateDataStreamSettingsResponse = UpdateDataStreamSettingsResponse
  { updateDataStreamSettingsResponseDataStreams :: [UpdateDataStreamSettingsEntry]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON UpdateDataStreamSettingsResponse where
  parseJSON = withObject "UpdateDataStreamSettingsResponse" $ \o ->
    UpdateDataStreamSettingsResponse <$> o .: "data_streams"

instance ToJSON UpdateDataStreamSettingsResponse where
  toJSON (UpdateDataStreamSettingsResponse streams) =
    object ["data_streams" .= streams]

-- Data Stream Lifecycle Stats lenses

dataStreamLifecycleStatsLastRunDurationInMillisLens :: Lens' DataStreamLifecycleStats (Maybe Int64)
dataStreamLifecycleStatsLastRunDurationInMillisLens = lens dataStreamLifecycleStatsLastRunDurationInMillis (\x y -> x {dataStreamLifecycleStatsLastRunDurationInMillis = y})

dataStreamLifecycleStatsLastRunDurationLens :: Lens' DataStreamLifecycleStats (Maybe Text)
dataStreamLifecycleStatsLastRunDurationLens = lens dataStreamLifecycleStatsLastRunDuration (\x y -> x {dataStreamLifecycleStatsLastRunDuration = y})

dataStreamLifecycleStatsTimeBetweenStartsInMillisLens :: Lens' DataStreamLifecycleStats (Maybe Int64)
dataStreamLifecycleStatsTimeBetweenStartsInMillisLens = lens dataStreamLifecycleStatsTimeBetweenStartsInMillis (\x y -> x {dataStreamLifecycleStatsTimeBetweenStartsInMillis = y})

dataStreamLifecycleStatsTimeBetweenStartsLens :: Lens' DataStreamLifecycleStats (Maybe Text)
dataStreamLifecycleStatsTimeBetweenStartsLens = lens dataStreamLifecycleStatsTimeBetweenStarts (\x y -> x {dataStreamLifecycleStatsTimeBetweenStarts = y})

dataStreamLifecycleStatsCountLens :: Lens' DataStreamLifecycleStats Int
dataStreamLifecycleStatsCountLens = lens dataStreamLifecycleStatsCount (\x y -> x {dataStreamLifecycleStatsCount = y})

dataStreamLifecycleStatsDataStreamsLens :: Lens' DataStreamLifecycleStats [DataStreamLifecycleStatsEntry]
dataStreamLifecycleStatsDataStreamsLens = lens dataStreamLifecycleStatsDataStreams (\x y -> x {dataStreamLifecycleStatsDataStreams = y})

dataStreamLifecycleStatsEntryNameLens :: Lens' DataStreamLifecycleStatsEntry DataStreamName
dataStreamLifecycleStatsEntryNameLens = lens dataStreamLifecycleStatsEntryName (\x y -> x {dataStreamLifecycleStatsEntryName = y})

dataStreamLifecycleStatsEntryBackingIndicesInTotalLens :: Lens' DataStreamLifecycleStatsEntry Int
dataStreamLifecycleStatsEntryBackingIndicesInTotalLens = lens dataStreamLifecycleStatsEntryBackingIndicesInTotal (\x y -> x {dataStreamLifecycleStatsEntryBackingIndicesInTotal = y})

dataStreamLifecycleStatsEntryBackingIndicesInErrorLens :: Lens' DataStreamLifecycleStatsEntry Int
dataStreamLifecycleStatsEntryBackingIndicesInErrorLens = lens dataStreamLifecycleStatsEntryBackingIndicesInError (\x y -> x {dataStreamLifecycleStatsEntryBackingIndicesInError = y})

-- Explain Data Stream Lifecycle lenses

explainDataStreamLifecycleResponseIndicesLens :: Lens' ExplainDataStreamLifecycleResponse (M.Map IndexName ExplainDataStreamLifecycleIndex)
explainDataStreamLifecycleResponseIndicesLens = lens explainDataStreamLifecycleResponseIndices (\x y -> x {explainDataStreamLifecycleResponseIndices = y})

explainDataStreamLifecycleIndexIndexLens :: Lens' ExplainDataStreamLifecycleIndex IndexName
explainDataStreamLifecycleIndexIndexLens = lens explainDataStreamLifecycleIndexIndex (\x y -> x {explainDataStreamLifecycleIndexIndex = y})

explainDataStreamLifecycleIndexManagedByLifecycleLens :: Lens' ExplainDataStreamLifecycleIndex Bool
explainDataStreamLifecycleIndexManagedByLifecycleLens = lens explainDataStreamLifecycleIndexManagedByLifecycle (\x y -> x {explainDataStreamLifecycleIndexManagedByLifecycle = y})

explainDataStreamLifecycleIndexCreationDateMillisLens :: Lens' ExplainDataStreamLifecycleIndex (Maybe Int64)
explainDataStreamLifecycleIndexCreationDateMillisLens = lens explainDataStreamLifecycleIndexCreationDateMillis (\x y -> x {explainDataStreamLifecycleIndexCreationDateMillis = y})

explainDataStreamLifecycleIndexTimeSinceIndexCreationLens :: Lens' ExplainDataStreamLifecycleIndex (Maybe Text)
explainDataStreamLifecycleIndexTimeSinceIndexCreationLens = lens explainDataStreamLifecycleIndexTimeSinceIndexCreation (\x y -> x {explainDataStreamLifecycleIndexTimeSinceIndexCreation = y})

explainDataStreamLifecycleIndexRolloverDateMillisLens :: Lens' ExplainDataStreamLifecycleIndex (Maybe Int64)
explainDataStreamLifecycleIndexRolloverDateMillisLens = lens explainDataStreamLifecycleIndexRolloverDateMillis (\x y -> x {explainDataStreamLifecycleIndexRolloverDateMillis = y})

explainDataStreamLifecycleIndexTimeSinceRolloverLens :: Lens' ExplainDataStreamLifecycleIndex (Maybe Text)
explainDataStreamLifecycleIndexTimeSinceRolloverLens = lens explainDataStreamLifecycleIndexTimeSinceRollover (\x y -> x {explainDataStreamLifecycleIndexTimeSinceRollover = y})

explainDataStreamLifecycleIndexLifecycleLens :: Lens' ExplainDataStreamLifecycleIndex (Maybe DataStreamLifecycle)
explainDataStreamLifecycleIndexLifecycleLens = lens explainDataStreamLifecycleIndexLifecycle (\x y -> x {explainDataStreamLifecycleIndexLifecycle = y})

explainDataStreamLifecycleIndexGenerationTimeLens :: Lens' ExplainDataStreamLifecycleIndex (Maybe Text)
explainDataStreamLifecycleIndexGenerationTimeLens = lens explainDataStreamLifecycleIndexGenerationTime (\x y -> x {explainDataStreamLifecycleIndexGenerationTime = y})

explainDataStreamLifecycleIndexErrorLens :: Lens' ExplainDataStreamLifecycleIndex (Maybe Text)
explainDataStreamLifecycleIndexErrorLens = lens explainDataStreamLifecycleIndexError (\x y -> x {explainDataStreamLifecycleIndexError = y})

-- Data Stream Mappings lenses

getDataStreamMappingsResponseDataStreamsLens :: Lens' GetDataStreamMappingsResponse [GetDataStreamMappingsEntry]
getDataStreamMappingsResponseDataStreamsLens = lens getDataStreamMappingsResponseDataStreams (\x y -> x {getDataStreamMappingsResponseDataStreams = y})

getDataStreamMappingsEntryNameLens :: Lens' GetDataStreamMappingsEntry DataStreamName
getDataStreamMappingsEntryNameLens = lens getDataStreamMappingsEntryName (\x y -> x {getDataStreamMappingsEntryName = y})

getDataStreamMappingsEntryMappingsLens :: Lens' GetDataStreamMappingsEntry Value
getDataStreamMappingsEntryMappingsLens = lens getDataStreamMappingsEntryMappings (\x y -> x {getDataStreamMappingsEntryMappings = y})

getDataStreamMappingsEntryEffectiveMappingsLens :: Lens' GetDataStreamMappingsEntry Value
getDataStreamMappingsEntryEffectiveMappingsLens = lens getDataStreamMappingsEntryEffectiveMappings (\x y -> x {getDataStreamMappingsEntryEffectiveMappings = y})

updateDataStreamMappingsResponseDataStreamsLens :: Lens' UpdateDataStreamMappingsResponse [UpdateDataStreamMappingsEntry]
updateDataStreamMappingsResponseDataStreamsLens = lens updateDataStreamMappingsResponseDataStreams (\x y -> x {updateDataStreamMappingsResponseDataStreams = y})

updateDataStreamMappingsEntryNameLens :: Lens' UpdateDataStreamMappingsEntry DataStreamName
updateDataStreamMappingsEntryNameLens = lens updateDataStreamMappingsEntryName (\x y -> x {updateDataStreamMappingsEntryName = y})

updateDataStreamMappingsEntryAppliedToDataStreamLens :: Lens' UpdateDataStreamMappingsEntry Bool
updateDataStreamMappingsEntryAppliedToDataStreamLens = lens updateDataStreamMappingsEntryAppliedToDataStream (\x y -> x {updateDataStreamMappingsEntryAppliedToDataStream = y})

updateDataStreamMappingsEntryErrorLens :: Lens' UpdateDataStreamMappingsEntry (Maybe Text)
updateDataStreamMappingsEntryErrorLens = lens updateDataStreamMappingsEntryError (\x y -> x {updateDataStreamMappingsEntryError = y})

updateDataStreamMappingsEntryMappingsLens :: Lens' UpdateDataStreamMappingsEntry Value
updateDataStreamMappingsEntryMappingsLens = lens updateDataStreamMappingsEntryMappings (\x y -> x {updateDataStreamMappingsEntryMappings = y})

updateDataStreamMappingsEntryEffectiveMappingsLens :: Lens' UpdateDataStreamMappingsEntry Value
updateDataStreamMappingsEntryEffectiveMappingsLens = lens updateDataStreamMappingsEntryEffectiveMappings (\x y -> x {updateDataStreamMappingsEntryEffectiveMappings = y})

-- Data Stream Settings lenses

getDataStreamSettingsResponseDataStreamsLens :: Lens' GetDataStreamSettingsResponse [GetDataStreamSettingsEntry]
getDataStreamSettingsResponseDataStreamsLens = lens getDataStreamSettingsResponseDataStreams (\x y -> x {getDataStreamSettingsResponseDataStreams = y})

getDataStreamSettingsEntryNameLens :: Lens' GetDataStreamSettingsEntry DataStreamName
getDataStreamSettingsEntryNameLens = lens getDataStreamSettingsEntryName (\x y -> x {getDataStreamSettingsEntryName = y})

getDataStreamSettingsEntrySettingsLens :: Lens' GetDataStreamSettingsEntry Value
getDataStreamSettingsEntrySettingsLens = lens getDataStreamSettingsEntrySettings (\x y -> x {getDataStreamSettingsEntrySettings = y})

getDataStreamSettingsEntryEffectiveSettingsLens :: Lens' GetDataStreamSettingsEntry Value
getDataStreamSettingsEntryEffectiveSettingsLens = lens getDataStreamSettingsEntryEffectiveSettings (\x y -> x {getDataStreamSettingsEntryEffectiveSettings = y})

updateDataStreamSettingsResponseDataStreamsLens :: Lens' UpdateDataStreamSettingsResponse [UpdateDataStreamSettingsEntry]
updateDataStreamSettingsResponseDataStreamsLens = lens updateDataStreamSettingsResponseDataStreams (\x y -> x {updateDataStreamSettingsResponseDataStreams = y})

updateDataStreamSettingsEntryNameLens :: Lens' UpdateDataStreamSettingsEntry DataStreamName
updateDataStreamSettingsEntryNameLens = lens updateDataStreamSettingsEntryName (\x y -> x {updateDataStreamSettingsEntryName = y})

updateDataStreamSettingsEntryAppliedToDataStreamLens :: Lens' UpdateDataStreamSettingsEntry Bool
updateDataStreamSettingsEntryAppliedToDataStreamLens = lens updateDataStreamSettingsEntryAppliedToDataStream (\x y -> x {updateDataStreamSettingsEntryAppliedToDataStream = y})

updateDataStreamSettingsEntryErrorLens :: Lens' UpdateDataStreamSettingsEntry (Maybe Text)
updateDataStreamSettingsEntryErrorLens = lens updateDataStreamSettingsEntryError (\x y -> x {updateDataStreamSettingsEntryError = y})

updateDataStreamSettingsEntrySettingsLens :: Lens' UpdateDataStreamSettingsEntry Value
updateDataStreamSettingsEntrySettingsLens = lens updateDataStreamSettingsEntrySettings (\x y -> x {updateDataStreamSettingsEntrySettings = y})

updateDataStreamSettingsEntryEffectiveSettingsLens :: Lens' UpdateDataStreamSettingsEntry Value
updateDataStreamSettingsEntryEffectiveSettingsLens = lens updateDataStreamSettingsEntryEffectiveSettings (\x y -> x {updateDataStreamSettingsEntryEffectiveSettings = y})

updateDataStreamSettingsEntryIndexSettingsResultsLens :: Lens' UpdateDataStreamSettingsEntry (Maybe IndexSettingsResults)
updateDataStreamSettingsEntryIndexSettingsResultsLens = lens updateDataStreamSettingsEntryIndexSettingsResults (\x y -> x {updateDataStreamSettingsEntryIndexSettingsResults = y})

indexSettingsResultsAppliedToDataStreamOnlyLens :: Lens' IndexSettingsResults [Text]
indexSettingsResultsAppliedToDataStreamOnlyLens = lens indexSettingsResultsAppliedToDataStreamOnly (\x y -> x {indexSettingsResultsAppliedToDataStreamOnly = y})

indexSettingsResultsAppliedToDataStreamAndBackingIndicesLens :: Lens' IndexSettingsResults [Text]
indexSettingsResultsAppliedToDataStreamAndBackingIndicesLens = lens indexSettingsResultsAppliedToDataStreamAndBackingIndices (\x y -> x {indexSettingsResultsAppliedToDataStreamAndBackingIndices = y})

indexSettingsResultsErrorsLens :: Lens' IndexSettingsResults [IndexSettingError]
indexSettingsResultsErrorsLens = lens indexSettingsResultsErrors (\x y -> x {indexSettingsResultsErrors = y})

indexSettingErrorIndexLens :: Lens' IndexSettingError Text
indexSettingErrorIndexLens = lens indexSettingErrorIndex (\x y -> x {indexSettingErrorIndex = y})

indexSettingErrorErrorLens :: Lens' IndexSettingError Text
indexSettingErrorErrorLens = lens indexSettingErrorError (\x y -> x {indexSettingErrorError = y})
