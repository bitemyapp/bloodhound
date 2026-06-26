{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- \$caveat
--
-- The @index@ fields are typed as 'IndexName' to match the ES
-- @_types.IndexName@ schema. Note that 'IndexName' rejects names
-- containing a colon (@:@); data streams whose names contain a colon
-- (e.g. @logs:apache@) and their backing indices cannot therefore be
-- round-tripped through these bindings. This is a known limitation of
-- using the typed 'IndexName' over a raw 'Data.Text.Text'.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/group/endpoint-migration>.

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.MigrationReindex
-- Description : Types for the Elasticsearch migration reindex APIs
--
-- Defines the request and response shapes for the four Elasticsearch
-- "migration reindex" endpoints (GA since ES 8.18.0, unchanged in 9.x),
-- used to upgrade the legacy backing indices of a data stream as part of
-- a major-version migration:
--
-- * @POST /_migration/reindex@ — 'mkMigrateReindexRequest' body, returns
--   'Acknowledged' (the reindex itself runs in a persistent task).
-- * @POST /_migration/reindex/{index}/_cancel@ — no body, returns
--   'Acknowledged'.
-- * @GET /_migration/reindex/{index}/_status@ — no body, returns
--   'MigrateReindexStatus'.
-- * @POST /_create_from/{source}/{dest}@ — optional 'CreateIndexFromBody',
--   returns 'CreateIndexFromResponse'.
--
-- These are distinct from the deprecations \/ system_features types in
-- "Database.Bloodhound.Internal.Versions.Common.Types.Migration" (which
-- cover @GET /_migration/deprecations@ and @*\/_migration/system_features@).
--
-- The wire shape is identical across ES 8.18+ and 9.x, so the types live
-- in the ES8 layer and are re-exported by the ES9 layer (the same
-- arrangement used for inference and the other 8.x-origin endpoints).
module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.MigrationReindex
  ( -- * Reindex (POST /_migration/reindex)
    MigrateReindexMode (..),
    MigrateReindexSource (..),
    MigrateReindexRequest (..),
    mkMigrateReindexRequest,

    -- * Status (GET /_migration/reindex/{index}/_status)
    MigrateReindexInProgress (..),
    MigrateReindexError (..),
    MigrateReindexStatus (..),

    -- * Create from source (POST /_create_from/{source}/{dest})
    CreateIndexFromBody (..),
    defaultCreateIndexFromBody,
    CreateIndexFromResponse (..),

    -- * Optics
    migrateReindexSourceIndexLens,
    migrateReindexRequestSourceLens,
    migrateReindexRequestModeLens,
    migrateReindexInProgressIndexLens,
    migrateReindexInProgressTotalDocCountLens,
    migrateReindexInProgressReindexedDocCountLens,
    migrateReindexErrorIndexLens,
    migrateReindexErrorMessageLens,
    migrateReindexStatusStartTimeLens,
    migrateReindexStatusStartTimeMillisLens,
    migrateReindexStatusCompleteLens,
    migrateReindexStatusTotalIndicesInDataStreamLens,
    migrateReindexStatusTotalIndicesRequiringUpgradeLens,
    migrateReindexStatusSuccessesLens,
    migrateReindexStatusInProgressLens,
    migrateReindexStatusPendingLens,
    migrateReindexStatusErrorsLens,
    migrateReindexStatusExceptionLens,
    createIndexFromBodyMappingsOverrideLens,
    createIndexFromBodySettingsOverrideLens,
    createIndexFromBodyRemoveIndexBlocksLens,
    createIndexFromResponseAcknowledgedLens,
    createIndexFromResponseIndexLens,
    createIndexFromResponseShardsAcknowledgedLens,
  )
where

import Data.Aeson
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName,
  )

-- | The @mode@ field of 'MigrateReindexRequest'. Elasticsearch currently
-- exposes a single value, @upgrade@; it is modelled as a sum type so that
-- adding future modes is a non-breaking change. An unknown value fails to
-- decode (a deliberate signal that a new mode warrants a constructor
-- here).
data MigrateReindexMode
  = MigrateReindexModeUpgrade
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON MigrateReindexMode where
  toJSON MigrateReindexModeUpgrade = String "upgrade"

instance FromJSON MigrateReindexMode where
  parseJSON = withText "MigrateReindexMode" $ \case
    "upgrade" -> pure MigrateReindexModeUpgrade
    other ->
      fail ("unknown migrate reindex mode: " <> show other)

-- | The @source@ object of 'MigrateReindexRequest', carrying the single
-- required @index@ field: the data stream (or index) whose legacy backing
-- indices should be reindexed.
data MigrateReindexSource = MigrateReindexSource
  { migrateReindexSourceIndex :: IndexName
  }
  deriving stock (Eq, Show)

instance FromJSON MigrateReindexSource where
  parseJSON = withObject "MigrateReindexSource" $ \o -> do
    migrateReindexSourceIndex <- o .: "index"
    return MigrateReindexSource {..}

instance ToJSON MigrateReindexSource where
  toJSON MigrateReindexSource {..} =
    object ["index" .= migrateReindexSourceIndex]

-- | Request body of @POST /_migration/reindex@. The reindex runs in a
-- persistent task; the endpoint returns 'Acknowledged' immediately rather
-- than a 'Database.Bloodhound.Internal.Client.BHRequest.ReindexResponse'.
data MigrateReindexRequest = MigrateReindexRequest
  { migrateReindexRequestSource :: MigrateReindexSource,
    migrateReindexRequestMode :: MigrateReindexMode
  }
  deriving stock (Eq, Show)

instance FromJSON MigrateReindexRequest where
  parseJSON = withObject "MigrateReindexRequest" $ \o -> do
    migrateReindexRequestSource <- o .: "source"
    migrateReindexRequestMode <- o .: "mode"
    return MigrateReindexRequest {..}

instance ToJSON MigrateReindexRequest where
  toJSON MigrateReindexRequest {..} =
    object
      [ "source" .= migrateReindexRequestSource,
        "mode" .= migrateReindexRequestMode
      ]

-- | Smart constructor for 'MigrateReindexRequest': reindex the given data
-- stream \/ index in the only currently-supported @upgrade@ mode.
mkMigrateReindexRequest :: IndexName -> MigrateReindexRequest
mkMigrateReindexRequest index =
  MigrateReindexRequest
    { migrateReindexRequestSource =
        MigrateReindexSource {migrateReindexSourceIndex = index},
      migrateReindexRequestMode = MigrateReindexModeUpgrade
    }

-- | One entry of 'MigrateReindexStatus'\'s @in_progress@ array: a backing
-- index currently being reindexed, with its document counters.
data MigrateReindexInProgress = MigrateReindexInProgress
  { migrateReindexInProgressIndex :: IndexName,
    migrateReindexInProgressTotalDocCount :: Int,
    migrateReindexInProgressReindexedDocCount :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON MigrateReindexInProgress where
  parseJSON = withObject "MigrateReindexInProgress" $ \o -> do
    migrateReindexInProgressIndex <- o .: "index"
    migrateReindexInProgressTotalDocCount <- o .: "total_doc_count"
    migrateReindexInProgressReindexedDocCount <- o .: "reindexed_doc_count"
    return MigrateReindexInProgress {..}

instance ToJSON MigrateReindexInProgress where
  toJSON MigrateReindexInProgress {..} =
    object
      [ "index" .= migrateReindexInProgressIndex,
        "total_doc_count" .= migrateReindexInProgressTotalDocCount,
        "reindexed_doc_count" .= migrateReindexInProgressReindexedDocCount
      ]

-- | One entry of 'MigrateReindexStatus'\'s @errors@ array: a backing
-- index whose reindex attempt failed, with the human-readable reason.
data MigrateReindexError = MigrateReindexError
  { migrateReindexErrorIndex :: IndexName,
    migrateReindexErrorMessage :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON MigrateReindexError where
  parseJSON = withObject "MigrateReindexError" $ \o -> do
    migrateReindexErrorIndex <- o .: "index"
    migrateReindexErrorMessage <- o .: "message"
    return MigrateReindexError {..}

instance ToJSON MigrateReindexError where
  toJSON MigrateReindexError {..} =
    object
      [ "index" .= migrateReindexErrorIndex,
        "message" .= migrateReindexErrorMessage
      ]

-- | Response body of @GET /_migration/reindex/{index}/_status@. Reports
-- the progress of a migration reindex attempt for a data stream \/ index:
-- how many backing indices exist, how many needed upgrading, and how many
-- have succeeded \/ are in progress \/ pending \/ errored.
--
-- @start_time@ is an ES @_types.DateTime@, which may be either an
-- ISO-8601 string or an epoch-millis number; it is surfaced as an opaque
-- 'Value' so both wire forms decode cleanly. The companion
-- @start_time_millis@ is always a number. @exception@ is present only
-- when the overall attempt errored.
--
-- The @in_progress@ and @errors@ arrays are tolerated as absent
-- (defaulting to @[]@) so the decoder survives older responses that omit
-- them.
data MigrateReindexStatus = MigrateReindexStatus
  { migrateReindexStatusStartTime :: Maybe Value,
    migrateReindexStatusStartTimeMillis :: Int,
    migrateReindexStatusComplete :: Bool,
    migrateReindexStatusTotalIndicesInDataStream :: Int,
    migrateReindexStatusTotalIndicesRequiringUpgrade :: Int,
    migrateReindexStatusSuccesses :: Int,
    migrateReindexStatusInProgress :: [MigrateReindexInProgress],
    migrateReindexStatusPending :: Int,
    migrateReindexStatusErrors :: [MigrateReindexError],
    migrateReindexStatusException :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON MigrateReindexStatus where
  parseJSON = withObject "MigrateReindexStatus" $ \o -> do
    migrateReindexStatusStartTime <- o .:? "start_time"
    migrateReindexStatusStartTimeMillis <- o .: "start_time_millis"
    migrateReindexStatusComplete <- o .: "complete"
    migrateReindexStatusTotalIndicesInDataStream <- o .: "total_indices_in_data_stream"
    migrateReindexStatusTotalIndicesRequiringUpgrade <- o .: "total_indices_requiring_upgrade"
    migrateReindexStatusSuccesses <- o .: "successes"
    migrateReindexStatusInProgress <- o .:? "in_progress" .!= []
    migrateReindexStatusPending <- o .: "pending"
    migrateReindexStatusErrors <- o .:? "errors" .!= []
    migrateReindexStatusException <- o .:? "exception"
    return MigrateReindexStatus {..}

instance ToJSON MigrateReindexStatus where
  toJSON MigrateReindexStatus {..} =
    omitNulls $
      catMaybes
        [ fmap ("start_time" .=) migrateReindexStatusStartTime,
          Just ("start_time_millis" .= migrateReindexStatusStartTimeMillis),
          Just ("complete" .= migrateReindexStatusComplete),
          Just ("total_indices_in_data_stream" .= migrateReindexStatusTotalIndicesInDataStream),
          Just ("total_indices_requiring_upgrade" .= migrateReindexStatusTotalIndicesRequiringUpgrade),
          Just ("successes" .= migrateReindexStatusSuccesses),
          Just ("in_progress" .= migrateReindexStatusInProgress),
          Just ("pending" .= migrateReindexStatusPending),
          Just ("errors" .= migrateReindexStatusErrors),
          fmap ("exception" .=) migrateReindexStatusException
        ]

-- | Optional request body of @POST /_create_from/{source}/{dest}@. All
-- three fields are optional: @mappings_override@ and @settings_override@
-- are free-form JSON objects (ES @_types.mapping.TypeMapping@ and index
-- settings) surfaced as 'Value' for the caller to assemble, and
-- @remove_index_blocks@ defaults to @true@ on the server when omitted.
data CreateIndexFromBody = CreateIndexFromBody
  { createIndexFromBodyMappingsOverride :: Maybe Value,
    createIndexFromBodySettingsOverride :: Maybe Value,
    createIndexFromBodyRemoveIndexBlocks :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON CreateIndexFromBody where
  parseJSON = withObject "CreateIndexFromBody" $ \o -> do
    createIndexFromBodyMappingsOverride <- o .:? "mappings_override"
    createIndexFromBodySettingsOverride <- o .:? "settings_override"
    createIndexFromBodyRemoveIndexBlocks <- o .:? "remove_index_blocks"
    return CreateIndexFromBody {..}

instance ToJSON CreateIndexFromBody where
  toJSON CreateIndexFromBody {..} =
    omitNulls $
      catMaybes
        [ fmap ("mappings_override" .=) createIndexFromBodyMappingsOverride,
          fmap ("settings_override" .=) createIndexFromBodySettingsOverride,
          fmap ("remove_index_blocks" .=) createIndexFromBodyRemoveIndexBlocks
        ]

-- | 'CreateIndexFromBody' with every override set to 'Nothing'. Sending
-- it is equivalent to omitting the body entirely (the server applies its
-- own defaults, including @remove_index_blocks = true@).
defaultCreateIndexFromBody :: CreateIndexFromBody
defaultCreateIndexFromBody =
  CreateIndexFromBody
    { createIndexFromBodyMappingsOverride = Nothing,
      createIndexFromBodySettingsOverride = Nothing,
      createIndexFromBodyRemoveIndexBlocks = Nothing
    }

-- | Response body of @POST /_create_from/{source}/{dest}@. Mirrors the
-- standard index-creation acknowledgement: @acknowledged@ that the
-- request was received, @shards_acknowledged@ that the requisite shards
-- responded, and @index@ echoing the destination name.
data CreateIndexFromResponse = CreateIndexFromResponse
  { createIndexFromResponseAcknowledged :: Bool,
    createIndexFromResponseIndex :: IndexName,
    createIndexFromResponseShardsAcknowledged :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON CreateIndexFromResponse where
  parseJSON = withObject "CreateIndexFromResponse" $ \o -> do
    createIndexFromResponseAcknowledged <- o .: "acknowledged"
    createIndexFromResponseIndex <- o .: "index"
    createIndexFromResponseShardsAcknowledged <- o .: "shards_acknowledged"
    return CreateIndexFromResponse {..}

instance ToJSON CreateIndexFromResponse where
  toJSON CreateIndexFromResponse {..} =
    object
      [ "acknowledged" .= createIndexFromResponseAcknowledged,
        "index" .= createIndexFromResponseIndex,
        "shards_acknowledged" .= createIndexFromResponseShardsAcknowledged
      ]

-- Lenses

migrateReindexSourceIndexLens :: Lens' MigrateReindexSource IndexName
migrateReindexSourceIndexLens =
  lens migrateReindexSourceIndex (\x y -> x {migrateReindexSourceIndex = y})

migrateReindexRequestSourceLens :: Lens' MigrateReindexRequest MigrateReindexSource
migrateReindexRequestSourceLens =
  lens migrateReindexRequestSource (\x y -> x {migrateReindexRequestSource = y})

migrateReindexRequestModeLens :: Lens' MigrateReindexRequest MigrateReindexMode
migrateReindexRequestModeLens =
  lens migrateReindexRequestMode (\x y -> x {migrateReindexRequestMode = y})

migrateReindexInProgressIndexLens :: Lens' MigrateReindexInProgress IndexName
migrateReindexInProgressIndexLens =
  lens migrateReindexInProgressIndex (\x y -> x {migrateReindexInProgressIndex = y})

migrateReindexInProgressTotalDocCountLens :: Lens' MigrateReindexInProgress Int
migrateReindexInProgressTotalDocCountLens =
  lens migrateReindexInProgressTotalDocCount (\x y -> x {migrateReindexInProgressTotalDocCount = y})

migrateReindexInProgressReindexedDocCountLens :: Lens' MigrateReindexInProgress Int
migrateReindexInProgressReindexedDocCountLens =
  lens migrateReindexInProgressReindexedDocCount (\x y -> x {migrateReindexInProgressReindexedDocCount = y})

migrateReindexErrorIndexLens :: Lens' MigrateReindexError IndexName
migrateReindexErrorIndexLens =
  lens migrateReindexErrorIndex (\x y -> x {migrateReindexErrorIndex = y})

migrateReindexErrorMessageLens :: Lens' MigrateReindexError Text
migrateReindexErrorMessageLens =
  lens migrateReindexErrorMessage (\x y -> x {migrateReindexErrorMessage = y})

migrateReindexStatusStartTimeLens :: Lens' MigrateReindexStatus (Maybe Value)
migrateReindexStatusStartTimeLens =
  lens migrateReindexStatusStartTime (\x y -> x {migrateReindexStatusStartTime = y})

migrateReindexStatusStartTimeMillisLens :: Lens' MigrateReindexStatus Int
migrateReindexStatusStartTimeMillisLens =
  lens migrateReindexStatusStartTimeMillis (\x y -> x {migrateReindexStatusStartTimeMillis = y})

migrateReindexStatusCompleteLens :: Lens' MigrateReindexStatus Bool
migrateReindexStatusCompleteLens =
  lens migrateReindexStatusComplete (\x y -> x {migrateReindexStatusComplete = y})

migrateReindexStatusTotalIndicesInDataStreamLens :: Lens' MigrateReindexStatus Int
migrateReindexStatusTotalIndicesInDataStreamLens =
  lens migrateReindexStatusTotalIndicesInDataStream (\x y -> x {migrateReindexStatusTotalIndicesInDataStream = y})

migrateReindexStatusTotalIndicesRequiringUpgradeLens :: Lens' MigrateReindexStatus Int
migrateReindexStatusTotalIndicesRequiringUpgradeLens =
  lens migrateReindexStatusTotalIndicesRequiringUpgrade (\x y -> x {migrateReindexStatusTotalIndicesRequiringUpgrade = y})

migrateReindexStatusSuccessesLens :: Lens' MigrateReindexStatus Int
migrateReindexStatusSuccessesLens =
  lens migrateReindexStatusSuccesses (\x y -> x {migrateReindexStatusSuccesses = y})

migrateReindexStatusInProgressLens :: Lens' MigrateReindexStatus [MigrateReindexInProgress]
migrateReindexStatusInProgressLens =
  lens migrateReindexStatusInProgress (\x y -> x {migrateReindexStatusInProgress = y})

migrateReindexStatusPendingLens :: Lens' MigrateReindexStatus Int
migrateReindexStatusPendingLens =
  lens migrateReindexStatusPending (\x y -> x {migrateReindexStatusPending = y})

migrateReindexStatusErrorsLens :: Lens' MigrateReindexStatus [MigrateReindexError]
migrateReindexStatusErrorsLens =
  lens migrateReindexStatusErrors (\x y -> x {migrateReindexStatusErrors = y})

migrateReindexStatusExceptionLens :: Lens' MigrateReindexStatus (Maybe Text)
migrateReindexStatusExceptionLens =
  lens migrateReindexStatusException (\x y -> x {migrateReindexStatusException = y})

createIndexFromBodyMappingsOverrideLens :: Lens' CreateIndexFromBody (Maybe Value)
createIndexFromBodyMappingsOverrideLens =
  lens createIndexFromBodyMappingsOverride (\x y -> x {createIndexFromBodyMappingsOverride = y})

createIndexFromBodySettingsOverrideLens :: Lens' CreateIndexFromBody (Maybe Value)
createIndexFromBodySettingsOverrideLens =
  lens createIndexFromBodySettingsOverride (\x y -> x {createIndexFromBodySettingsOverride = y})

createIndexFromBodyRemoveIndexBlocksLens :: Lens' CreateIndexFromBody (Maybe Bool)
createIndexFromBodyRemoveIndexBlocksLens =
  lens createIndexFromBodyRemoveIndexBlocks (\x y -> x {createIndexFromBodyRemoveIndexBlocks = y})

createIndexFromResponseAcknowledgedLens :: Lens' CreateIndexFromResponse Bool
createIndexFromResponseAcknowledgedLens =
  lens createIndexFromResponseAcknowledged (\x y -> x {createIndexFromResponseAcknowledged = y})

createIndexFromResponseIndexLens :: Lens' CreateIndexFromResponse IndexName
createIndexFromResponseIndexLens =
  lens createIndexFromResponseIndex (\x y -> x {createIndexFromResponseIndex = y})

createIndexFromResponseShardsAcknowledgedLens :: Lens' CreateIndexFromResponse Bool
createIndexFromResponseShardsAcknowledgedLens =
  lens createIndexFromResponseShardsAcknowledged (\x y -> x {createIndexFromResponseShardsAcknowledged = y})
