{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.CCR
  ( -- * Requests
    ReplicationUseRoles (..),
    StartReplicationRequest (..),
    UpdateReplicationSettingsRequest (..),
    CreateAutoFollowPatternRequest (..),
    DeleteAutoFollowPatternRequest (..),

    -- * Status
    ReplicationStatus (..),
    replicationStatusText,
    SyncingDetails (..),
    ReplicationStatusResponse (..),
    ReplicationStatusOptions (..),
    defaultReplicationStatusOptions,
    replicationStatusOptionsParams,

    -- * Leader stats
    LeaderIndexStats (..),
    LeaderStatsResponse (..),

    -- * Follower stats
    FollowerIndexStats (..),
    FollowerStatsResponse (..),

    -- * Auto-follow stats
    AutoFollowRuleStats (..),
    AutoFollowStatsResponse (..),
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- $ccrSchema
--
-- The Cross-Cluster Replication (CCR) plugin (see
-- <https://docs.opensearch.org/2.18/tuning-your-cluster/replication-plugin/api/>)
-- replicates indexes from a /leader/ cluster to a /follower/ cluster in
-- near real-time. The follower cluster pulls changes from the leader's
-- translog; the follower index stays read-only while replication is
-- active. The plugin has shipped with OpenSearch since 1.1, hence this
-- module exists for OS1, OS2 and OS3.
--
-- The REST surface lives under @\/_plugins\/_replication\/*@ on both
-- clusters. Follower-lifecycle operations (start\/stop\/pause\/resume\/
-- update) and the per-index @\/_status@ are sent to the /follower/
-- cluster; the leader cluster only serves @leader_stats@. The
-- @follower_stats@ and @autofollow_stats@ endpoints, plus the
-- auto-follow pattern create\/delete, are sent to the follower cluster.
--
-- Most mutation endpoints return the trivial
-- @{\"acknowledged\":true}@ envelope, modelled by the shared
-- 'Database.Bloodhound.Internal.Client.BHRequest.Acknowledged' type
-- (re-exported via "Database.Bloodhound.Common.Types"). The interesting
-- wire shapes are the status and the three stats responses, modelled
-- below as dedicated records.

-- | The @use_roles@ object embedded in 'StartReplicationRequest' and
-- 'CreateAutoFollowPatternRequest'. Required when the Security plugin is
-- enabled (the common case); the plugin uses these roles to authorize
-- cross-cluster reads on the leader and writes on the follower.
data ReplicationUseRoles = ReplicationUseRoles
  { replicationUseRolesLeaderClusterRole :: Text,
    replicationUseRolesFollowerClusterRole :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ReplicationUseRoles where
  parseJSON = withObject "ReplicationUseRoles" $ \v -> do
    replicationUseRolesLeaderClusterRole <- v .: "leader_cluster_role"
    replicationUseRolesFollowerClusterRole <- v .: "follower_cluster_role"
    pure ReplicationUseRoles {..}

instance ToJSON ReplicationUseRoles where
  toJSON ReplicationUseRoles {..} =
    object
      [ "leader_cluster_role" .= replicationUseRolesLeaderClusterRole,
        "follower_cluster_role" .= replicationUseRolesFollowerClusterRole
      ]

-- | The request body for @PUT \/_plugins\/_replication\/{follower-index}\/_start@.
-- @leader_alias@ names the cross-cluster connection (configured via the
-- cluster settings @cluster.remote.<alias>.seeds@), and @leader_index@ is
-- the source index on the leader cluster.
data StartReplicationRequest = StartReplicationRequest
  { startReplicationRequestLeaderAlias :: Text,
    startReplicationRequestLeaderIndex :: Text,
    startReplicationRequestUseRoles :: Maybe ReplicationUseRoles
  }
  deriving stock (Eq, Show)

instance FromJSON StartReplicationRequest where
  parseJSON = withObject "StartReplicationRequest" $ \v -> do
    startReplicationRequestLeaderAlias <- v .: "leader_alias"
    startReplicationRequestLeaderIndex <- v .: "leader_index"
    startReplicationRequestUseRoles <- v .:? "use_roles"
    pure StartReplicationRequest {..}

instance ToJSON StartReplicationRequest where
  toJSON StartReplicationRequest {..} =
    omitNulls
      [ "leader_alias" .= startReplicationRequestLeaderAlias,
        "leader_index" .= startReplicationRequestLeaderIndex,
        "use_roles" .= startReplicationRequestUseRoles
      ]

-- | The request body for
-- @PUT \/_plugins\/_replication\/{follower-index}\/_update@. Carries an
-- arbitrary map of index-level settings (e.g.
-- @index.number_of_replicas@) to apply to the follower index. Values are
-- kept as aeson 'Value's because settings may be numbers, strings, or
-- booleans and the plugin forwards them verbatim.
newtype UpdateReplicationSettingsRequest = UpdateReplicationSettingsRequest
  { updateReplicationSettingsRequestSettings :: Map Text Value
  }
  deriving stock (Eq, Show)

instance FromJSON UpdateReplicationSettingsRequest where
  parseJSON = withObject "UpdateReplicationSettingsRequest" $ \v -> do
    updateReplicationSettingsRequestSettings <- v .: "settings"
    pure UpdateReplicationSettingsRequest {..}

instance ToJSON UpdateReplicationSettingsRequest where
  toJSON UpdateReplicationSettingsRequest {..} =
    object ["settings" .= updateReplicationSettingsRequestSettings]

-- | The request body for @POST \/_plugins\/_replication\/_autofollow@.
-- Creates (or, re-POSTed with the same @name@, updates) an auto-follow
-- rule that automatically starts replication on any existing /and/
-- future leader indexes whose names match @pattern@.
data CreateAutoFollowPatternRequest = CreateAutoFollowPatternRequest
  { createAutoFollowPatternRequestLeaderAlias :: Text,
    createAutoFollowPatternRequestName :: Text,
    createAutoFollowPatternRequestPattern :: Text,
    createAutoFollowPatternRequestUseRoles :: Maybe ReplicationUseRoles
  }
  deriving stock (Eq, Show)

instance FromJSON CreateAutoFollowPatternRequest where
  parseJSON = withObject "CreateAutoFollowPatternRequest" $ \v -> do
    createAutoFollowPatternRequestLeaderAlias <- v .: "leader_alias"
    createAutoFollowPatternRequestName <- v .: "name"
    createAutoFollowPatternRequestPattern <- v .: "pattern"
    createAutoFollowPatternRequestUseRoles <- v .:? "use_roles"
    pure CreateAutoFollowPatternRequest {..}

instance ToJSON CreateAutoFollowPatternRequest where
  toJSON CreateAutoFollowPatternRequest {..} =
    omitNulls
      [ "leader_alias" .= createAutoFollowPatternRequestLeaderAlias,
        "name" .= createAutoFollowPatternRequestName,
        "pattern" .= createAutoFollowPatternRequestPattern,
        "use_roles" .= createAutoFollowPatternRequestUseRoles
      ]

-- | The request body for @DELETE \/_plugins\/_replication\/_autofollow@.
-- Deletes an auto-follow rule. This prevents /new/ indexes from being
-- replicated but does /not/ stop replication already initiated by the
-- rule (stop those individually with 'stopReplication').
data DeleteAutoFollowPatternRequest = DeleteAutoFollowPatternRequest
  { deleteAutoFollowPatternRequestLeaderAlias :: Text,
    deleteAutoFollowPatternRequestName :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteAutoFollowPatternRequest where
  parseJSON = withObject "DeleteAutoFollowPatternRequest" $ \v -> do
    deleteAutoFollowPatternRequestLeaderAlias <- v .: "leader_alias"
    deleteAutoFollowPatternRequestName <- v .: "name"
    pure DeleteAutoFollowPatternRequest {..}

instance ToJSON DeleteAutoFollowPatternRequest where
  toJSON DeleteAutoFollowPatternRequest {..} =
    object
      [ "leader_alias" .= deleteAutoFollowPatternRequestLeaderAlias,
        "name" .= deleteAutoFollowPatternRequestName
      ]

-- | The @status@ enum reported by
-- @GET \/_plugins\/_replication\/{follower-index}\/_status@. Modelled as
-- an /open/ enum: the four documented values map to dedicated
-- constructors, and any unknown status string round-trips through
-- 'ReplicationStatusOther'. This guards against plugin releases adding a
-- fifth state (or undocumented intermediate states) surfacing as a
-- silent parse failure. Note the documented @REPLICATION NOT IN
-- PROGRESS@ value contains spaces.
data ReplicationStatus
  = ReplicationStatusSyncing
  | ReplicationStatusBootstrapping
  | ReplicationStatusPaused
  | ReplicationStatusNotInProgress
  | ReplicationStatusOther Text
  deriving stock (Eq, Show)

instance FromJSON ReplicationStatus where
  parseJSON = withText "ReplicationStatus" $ \t ->
    pure $ case t of
      "SYNCING" -> ReplicationStatusSyncing
      "BOOTSTRAPPING" -> ReplicationStatusBootstrapping
      "PAUSED" -> ReplicationStatusPaused
      "REPLICATION NOT IN PROGRESS" -> ReplicationStatusNotInProgress
      other -> ReplicationStatusOther other

instance ToJSON ReplicationStatus where
  toJSON = toJSON . replicationStatusText

-- | The wire string for a 'ReplicationStatus', exposed as plain 'Text'
-- for callers that need the wire value without going through a
-- 'Data.Aeson.Value'. 'ReplicationStatusOther' round-trips its payload.
replicationStatusText :: ReplicationStatus -> Text
replicationStatusText = \case
  ReplicationStatusSyncing -> "SYNCING"
  ReplicationStatusBootstrapping -> "BOOTSTRAPPING"
  ReplicationStatusPaused -> "PAUSED"
  ReplicationStatusNotInProgress -> "REPLICATION NOT IN PROGRESS"
  ReplicationStatusOther t -> t

-- | The @syncing_details@ object embedded in 'ReplicationStatusResponse'
-- when the status is @SYNCING@. Checkpoints start negative (-1 per
-- shard) and increment with each change; equal leader\/follower
-- checkpoints mean the indexes are fully synced.
data SyncingDetails = SyncingDetails
  { syncingDetailsLeaderCheckpoint :: Int,
    syncingDetailsFollowerCheckpoint :: Int,
    syncingDetailsSeqNo :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON SyncingDetails where
  parseJSON = withObject "SyncingDetails" $ \v -> do
    syncingDetailsLeaderCheckpoint <- v .: "leader_checkpoint"
    syncingDetailsFollowerCheckpoint <- v .: "follower_checkpoint"
    syncingDetailsSeqNo <- v .: "seq_no"
    pure SyncingDetails {..}

instance ToJSON SyncingDetails where
  toJSON SyncingDetails {..} =
    object
      [ "leader_checkpoint" .= syncingDetailsLeaderCheckpoint,
        "follower_checkpoint" .= syncingDetailsFollowerCheckpoint,
        "seq_no" .= syncingDetailsSeqNo
      ]

-- | The response of
-- @GET \/_plugins\/_replication\/{follower-index}\/_status@. The
-- @syncing_details@ object is only present when @status@ is @SYNCING@;
-- it is 'Nothing' for the other states.
data ReplicationStatusResponse = ReplicationStatusResponse
  { replicationStatusResponseStatus :: ReplicationStatus,
    replicationStatusResponseReason :: Text,
    replicationStatusResponseLeaderAlias :: Text,
    replicationStatusResponseLeaderIndex :: Text,
    replicationStatusResponseFollowerIndex :: Text,
    replicationStatusResponseSyncingDetails :: Maybe SyncingDetails
  }
  deriving stock (Eq, Show)

instance FromJSON ReplicationStatusResponse where
  parseJSON = withObject "ReplicationStatusResponse" $ \v -> do
    replicationStatusResponseStatus <- v .: "status"
    replicationStatusResponseReason <- v .: "reason"
    replicationStatusResponseLeaderAlias <- v .: "leader_alias"
    replicationStatusResponseLeaderIndex <- v .: "leader_index"
    replicationStatusResponseFollowerIndex <- v .: "follower_index"
    replicationStatusResponseSyncingDetails <- v .:? "syncing_details"
    pure ReplicationStatusResponse {..}

instance ToJSON ReplicationStatusResponse where
  toJSON ReplicationStatusResponse {..} =
    omitNulls
      [ "status" .= replicationStatusResponseStatus,
        "reason" .= replicationStatusResponseReason,
        "leader_alias" .= replicationStatusResponseLeaderAlias,
        "leader_index" .= replicationStatusResponseLeaderIndex,
        "follower_index" .= replicationStatusResponseFollowerIndex,
        "syncing_details" .= replicationStatusResponseSyncingDetails
      ]

-- | Query-string options for
-- 'Database.Bloodhound.OpenSearch2.Requests.getReplicationStatus'. The
-- plugin documents only @verbose@: when @true@, the response includes
-- shard-level @syncing_details@; when omitted or @false@, the details
-- are absent.
data ReplicationStatusOptions = ReplicationStatusOptions
  { replicationStatusOptionsVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | No query-string parameters — the plain @GET ...\/_status@.
defaultReplicationStatusOptions :: ReplicationStatusOptions
defaultReplicationStatusOptions =
  ReplicationStatusOptions
    { replicationStatusOptionsVerbose = Nothing
    }

-- | Render 'ReplicationStatusOptions' as query-string pairs for
-- 'withQueries'.
replicationStatusOptionsParams :: ReplicationStatusOptions -> [(Text, Maybe Text)]
replicationStatusOptionsParams ReplicationStatusOptions {..} =
  catMaybes
    [ (("verbose",) . Just . \case True -> "true"; False -> "false") <$> replicationStatusOptionsVerbose
    ]

-- | Per-index leader statistics, the value entries of the
-- @index_stats@ map in 'LeaderStatsResponse'. These are the read-side
-- counters the leader cluster reports for a single replicated index.
data LeaderIndexStats = LeaderIndexStats
  { leaderIndexStatsOperationsRead :: Int,
    leaderIndexStatsTranslogSizeBytes :: Int,
    leaderIndexStatsOperationsReadLucene :: Int,
    leaderIndexStatsOperationsReadTranslog :: Int,
    leaderIndexStatsTotalReadTimeLuceneMillis :: Int,
    leaderIndexStatsTotalReadTimeTranslogMillis :: Int,
    leaderIndexStatsBytesRead :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON LeaderIndexStats where
  parseJSON = withObject "LeaderIndexStats" $ \v -> do
    leaderIndexStatsOperationsRead <- v .: "operations_read"
    leaderIndexStatsTranslogSizeBytes <- v .: "translog_size_bytes"
    leaderIndexStatsOperationsReadLucene <- v .: "operations_read_lucene"
    leaderIndexStatsOperationsReadTranslog <- v .: "operations_read_translog"
    leaderIndexStatsTotalReadTimeLuceneMillis <- v .: "total_read_time_lucene_millis"
    leaderIndexStatsTotalReadTimeTranslogMillis <- v .: "total_read_time_translog_millis"
    leaderIndexStatsBytesRead <- v .: "bytes_read"
    pure LeaderIndexStats {..}

instance ToJSON LeaderIndexStats where
  toJSON LeaderIndexStats {..} =
    object
      [ "operations_read" .= leaderIndexStatsOperationsRead,
        "translog_size_bytes" .= leaderIndexStatsTranslogSizeBytes,
        "operations_read_lucene" .= leaderIndexStatsOperationsReadLucene,
        "operations_read_translog" .= leaderIndexStatsOperationsReadTranslog,
        "total_read_time_lucene_millis" .= leaderIndexStatsTotalReadTimeLuceneMillis,
        "total_read_time_translog_millis" .= leaderIndexStatsTotalReadTimeTranslogMillis,
        "bytes_read" .= leaderIndexStatsBytesRead
      ]

-- | The response of @GET \/_plugins\/_replication\/leader_stats@ (sent
-- to the /leader/ cluster). Aggregates read-side counters across all
-- replicated indexes, plus a per-index breakdown under @index_stats@.
-- The per-index values reuse 'LeaderIndexStats'. The @index_stats@ map
-- defaults to empty when the plugin omits it (e.g. no replication
-- configured).
data LeaderStatsResponse = LeaderStatsResponse
  { leaderStatsResponseNumReplicatedIndices :: Int,
    leaderStatsResponseOperationsRead :: Int,
    leaderStatsResponseTranslogSizeBytes :: Int,
    leaderStatsResponseOperationsReadLucene :: Int,
    leaderStatsResponseOperationsReadTranslog :: Int,
    leaderStatsResponseTotalReadTimeLuceneMillis :: Int,
    leaderStatsResponseTotalReadTimeTranslogMillis :: Int,
    leaderStatsResponseBytesRead :: Int,
    leaderStatsResponseIndexStats :: Map Text LeaderIndexStats
  }
  deriving stock (Eq, Show)

instance FromJSON LeaderStatsResponse where
  parseJSON = withObject "LeaderStatsResponse" $ \v -> do
    leaderStatsResponseNumReplicatedIndices <- v .: "num_replicated_indices"
    leaderStatsResponseOperationsRead <- v .: "operations_read"
    leaderStatsResponseTranslogSizeBytes <- v .: "translog_size_bytes"
    leaderStatsResponseOperationsReadLucene <- v .: "operations_read_lucene"
    leaderStatsResponseOperationsReadTranslog <- v .: "operations_read_translog"
    leaderStatsResponseTotalReadTimeLuceneMillis <- v .: "total_read_time_lucene_millis"
    leaderStatsResponseTotalReadTimeTranslogMillis <- v .: "total_read_time_translog_millis"
    leaderStatsResponseBytesRead <- v .: "bytes_read"
    leaderStatsResponseIndexStats <- v .:? "index_stats" .!= mempty
    pure LeaderStatsResponse {..}

instance ToJSON LeaderStatsResponse where
  toJSON LeaderStatsResponse {..} =
    object
      [ "num_replicated_indices" .= leaderStatsResponseNumReplicatedIndices,
        "operations_read" .= leaderStatsResponseOperationsRead,
        "translog_size_bytes" .= leaderStatsResponseTranslogSizeBytes,
        "operations_read_lucene" .= leaderStatsResponseOperationsReadLucene,
        "operations_read_translog" .= leaderStatsResponseOperationsReadTranslog,
        "total_read_time_lucene_millis" .= leaderStatsResponseTotalReadTimeLuceneMillis,
        "total_read_time_translog_millis" .= leaderStatsResponseTotalReadTimeTranslogMillis,
        "bytes_read" .= leaderStatsResponseBytesRead,
        "index_stats" .= leaderStatsResponseIndexStats
      ]

-- | Per-index follower statistics, the value entries of the
-- @index_stats@ map in 'FollowerStatsResponse'. These are the write-side
-- counters the follower cluster reports for a single syncing index.
data FollowerIndexStats = FollowerIndexStats
  { followerIndexStatsOperationsWritten :: Int,
    followerIndexStatsOperationsRead :: Int,
    followerIndexStatsFailedReadRequests :: Int,
    followerIndexStatsThrottledReadRequests :: Int,
    followerIndexStatsFailedWriteRequests :: Int,
    followerIndexStatsThrottledWriteRequests :: Int,
    followerIndexStatsFollowerCheckpoint :: Int,
    followerIndexStatsLeaderCheckpoint :: Int,
    followerIndexStatsTotalWriteTimeMillis :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON FollowerIndexStats where
  parseJSON = withObject "FollowerIndexStats" $ \v -> do
    followerIndexStatsOperationsWritten <- v .: "operations_written"
    followerIndexStatsOperationsRead <- v .: "operations_read"
    followerIndexStatsFailedReadRequests <- v .: "failed_read_requests"
    followerIndexStatsThrottledReadRequests <- v .: "throttled_read_requests"
    followerIndexStatsFailedWriteRequests <- v .: "failed_write_requests"
    followerIndexStatsThrottledWriteRequests <- v .: "throttled_write_requests"
    followerIndexStatsFollowerCheckpoint <- v .: "follower_checkpoint"
    followerIndexStatsLeaderCheckpoint <- v .: "leader_checkpoint"
    followerIndexStatsTotalWriteTimeMillis <- v .: "total_write_time_millis"
    pure FollowerIndexStats {..}

instance ToJSON FollowerIndexStats where
  toJSON FollowerIndexStats {..} =
    object
      [ "operations_written" .= followerIndexStatsOperationsWritten,
        "operations_read" .= followerIndexStatsOperationsRead,
        "failed_read_requests" .= followerIndexStatsFailedReadRequests,
        "throttled_read_requests" .= followerIndexStatsThrottledReadRequests,
        "failed_write_requests" .= followerIndexStatsFailedWriteRequests,
        "throttled_write_requests" .= followerIndexStatsThrottledWriteRequests,
        "follower_checkpoint" .= followerIndexStatsFollowerCheckpoint,
        "leader_checkpoint" .= followerIndexStatsLeaderCheckpoint,
        "total_write_time_millis" .= followerIndexStatsTotalWriteTimeMillis
      ]

-- | The response of @GET \/_plugins\/_replication\/follower_stats@ (sent
-- to the /follower/ cluster). Reports counts of follower indexes by
-- state (syncing\/bootstrapping\/paused\/failed), shard- and index-level
-- task counts, and aggregate write-side throughput, plus a per-index
-- breakdown under @index_stats@. The @index_stats@ map defaults to
-- empty when the plugin omits it.
data FollowerStatsResponse = FollowerStatsResponse
  { followerStatsResponseNumSyncingIndices :: Int,
    followerStatsResponseNumBootstrappingIndices :: Int,
    followerStatsResponseNumPausedIndices :: Int,
    followerStatsResponseNumFailedIndices :: Int,
    followerStatsResponseNumShardTasks :: Int,
    followerStatsResponseNumIndexTasks :: Int,
    followerStatsResponseOperationsWritten :: Int,
    followerStatsResponseOperationsRead :: Int,
    followerStatsResponseFailedReadRequests :: Int,
    followerStatsResponseThrottledReadRequests :: Int,
    followerStatsResponseFailedWriteRequests :: Int,
    followerStatsResponseThrottledWriteRequests :: Int,
    followerStatsResponseFollowerCheckpoint :: Int,
    followerStatsResponseLeaderCheckpoint :: Int,
    followerStatsResponseTotalWriteTimeMillis :: Int,
    followerStatsResponseIndexStats :: Map Text FollowerIndexStats
  }
  deriving stock (Eq, Show)

instance FromJSON FollowerStatsResponse where
  parseJSON = withObject "FollowerStatsResponse" $ \v -> do
    followerStatsResponseNumSyncingIndices <- v .: "num_syncing_indices"
    followerStatsResponseNumBootstrappingIndices <- v .: "num_bootstrapping_indices"
    followerStatsResponseNumPausedIndices <- v .: "num_paused_indices"
    followerStatsResponseNumFailedIndices <- v .: "num_failed_indices"
    followerStatsResponseNumShardTasks <- v .: "num_shard_tasks"
    followerStatsResponseNumIndexTasks <- v .: "num_index_tasks"
    followerStatsResponseOperationsWritten <- v .: "operations_written"
    followerStatsResponseOperationsRead <- v .: "operations_read"
    followerStatsResponseFailedReadRequests <- v .: "failed_read_requests"
    followerStatsResponseThrottledReadRequests <- v .: "throttled_read_requests"
    followerStatsResponseFailedWriteRequests <- v .: "failed_write_requests"
    followerStatsResponseThrottledWriteRequests <- v .: "throttled_write_requests"
    followerStatsResponseFollowerCheckpoint <- v .: "follower_checkpoint"
    followerStatsResponseLeaderCheckpoint <- v .: "leader_checkpoint"
    followerStatsResponseTotalWriteTimeMillis <- v .: "total_write_time_millis"
    followerStatsResponseIndexStats <- v .:? "index_stats" .!= mempty
    pure FollowerStatsResponse {..}

instance ToJSON FollowerStatsResponse where
  toJSON FollowerStatsResponse {..} =
    object
      [ "num_syncing_indices" .= followerStatsResponseNumSyncingIndices,
        "num_bootstrapping_indices" .= followerStatsResponseNumBootstrappingIndices,
        "num_paused_indices" .= followerStatsResponseNumPausedIndices,
        "num_failed_indices" .= followerStatsResponseNumFailedIndices,
        "num_shard_tasks" .= followerStatsResponseNumShardTasks,
        "num_index_tasks" .= followerStatsResponseNumIndexTasks,
        "operations_written" .= followerStatsResponseOperationsWritten,
        "operations_read" .= followerStatsResponseOperationsRead,
        "failed_read_requests" .= followerStatsResponseFailedReadRequests,
        "throttled_read_requests" .= followerStatsResponseThrottledReadRequests,
        "failed_write_requests" .= followerStatsResponseFailedWriteRequests,
        "throttled_write_requests" .= followerStatsResponseThrottledWriteRequests,
        "follower_checkpoint" .= followerStatsResponseFollowerCheckpoint,
        "leader_checkpoint" .= followerStatsResponseLeaderCheckpoint,
        "total_write_time_millis" .= followerStatsResponseTotalWriteTimeMillis,
        "index_stats" .= followerStatsResponseIndexStats
      ]

-- | Per-rule auto-follow statistics, the list entries of the
-- @autofollow_stats@ array in 'AutoFollowStatsResponse'. Each entry
-- describes one auto-follow rule (its name and match pattern) and its
-- success\/failure counters. The @failed_indices@ array lists the
-- leader index names that failed to start replicating under this rule.
data AutoFollowRuleStats = AutoFollowRuleStats
  { autoFollowRuleStatsName :: Text,
    autoFollowRuleStatsPattern :: Text,
    autoFollowRuleStatsNumSuccessStartReplication :: Int,
    autoFollowRuleStatsNumFailedStartReplication :: Int,
    autoFollowRuleStatsNumFailedLeaderCalls :: Int,
    autoFollowRuleStatsFailedIndices :: [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON AutoFollowRuleStats where
  parseJSON = withObject "AutoFollowRuleStats" $ \v -> do
    autoFollowRuleStatsName <- v .: "name"
    autoFollowRuleStatsPattern <- v .: "pattern"
    autoFollowRuleStatsNumSuccessStartReplication <- v .: "num_success_start_replication"
    autoFollowRuleStatsNumFailedStartReplication <- v .: "num_failed_start_replication"
    autoFollowRuleStatsNumFailedLeaderCalls <- v .: "num_failed_leader_calls"
    autoFollowRuleStatsFailedIndices <- v .:? "failed_indices" .!= []
    pure AutoFollowRuleStats {..}

instance ToJSON AutoFollowRuleStats where
  toJSON AutoFollowRuleStats {..} =
    object
      [ "name" .= autoFollowRuleStatsName,
        "pattern" .= autoFollowRuleStatsPattern,
        "num_success_start_replication" .= autoFollowRuleStatsNumSuccessStartReplication,
        "num_failed_start_replication" .= autoFollowRuleStatsNumFailedStartReplication,
        "num_failed_leader_calls" .= autoFollowRuleStatsNumFailedLeaderCalls,
        "failed_indices" .= autoFollowRuleStatsFailedIndices
      ]

-- | The response of @GET \/_plugins\/_replication\/autofollow_stats@
-- (sent to the /follower/ cluster). Aggregates auto-follow activity
-- across all rules, plus a per-rule breakdown under @autofollow_stats@.
-- The docs note there is no dedicated \"list patterns\" endpoint — this
-- stats response is the only way to discover existing auto-follow rules,
-- hence each rule carries its @name@ and @pattern@. Both @failed_indices@
-- and @autofollow_stats@ default to empty when the plugin omits them.
data AutoFollowStatsResponse = AutoFollowStatsResponse
  { autoFollowStatsResponseNumSuccessStartReplication :: Int,
    autoFollowStatsResponseNumFailedStartReplication :: Int,
    autoFollowStatsResponseNumFailedLeaderCalls :: Int,
    autoFollowStatsResponseFailedIndices :: [Text],
    autoFollowStatsResponseAutoFollowStats :: [AutoFollowRuleStats]
  }
  deriving stock (Eq, Show)

instance FromJSON AutoFollowStatsResponse where
  parseJSON = withObject "AutoFollowStatsResponse" $ \v -> do
    autoFollowStatsResponseNumSuccessStartReplication <- v .: "num_success_start_replication"
    autoFollowStatsResponseNumFailedStartReplication <- v .: "num_failed_start_replication"
    autoFollowStatsResponseNumFailedLeaderCalls <- v .: "num_failed_leader_calls"
    autoFollowStatsResponseFailedIndices <- v .:? "failed_indices" .!= []
    autoFollowStatsResponseAutoFollowStats <- v .:? "autofollow_stats" .!= []
    pure AutoFollowStatsResponse {..}

instance ToJSON AutoFollowStatsResponse where
  toJSON AutoFollowStatsResponse {..} =
    object
      [ "num_success_start_replication" .= autoFollowStatsResponseNumSuccessStartReplication,
        "num_failed_start_replication" .= autoFollowStatsResponseNumFailedStartReplication,
        "num_failed_leader_calls" .= autoFollowStatsResponseNumFailedLeaderCalls,
        "failed_indices" .= autoFollowStatsResponseFailedIndices,
        "autofollow_stats" .= autoFollowStatsResponseAutoFollowStats
      ]
