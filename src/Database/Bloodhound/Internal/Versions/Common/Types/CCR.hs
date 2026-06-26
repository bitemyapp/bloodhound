{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.CCR
-- Description : Types for the Elasticsearch Cross-Cluster Replication (CCR) API
--
-- Defines the request and response shapes for the ES X-Pack CCR API:
--
-- * @PUT /_ccr/auto_follow/{name}@ — 'AutoFollowPattern' request body.
-- * @DELETE /_ccr/auto_follow/{name}@ — no body (returns 'Acknowledged').
-- * @GET /_ccr/auto_follow@ — 'AutoFollowPatterns' response.
-- * @POST /{index}/_ccr/follow@ — 'FollowRequest' request body.
-- * @POST /{index}/_ccr/unfollow@ — no body (returns 'Acknowledged').
-- * @POST /{index}/_ccr/forget_follower@ — 'ForgetFollowerRequest' body
--   (returns 'Acknowledged').
-- * @GET /_ccr/stats@ — 'CCRStats' response (cluster-wide: auto-follow
--   counters plus the nested 'CCRFollowStats').
-- * @GET /{index}/_ccr/stats@ — 'CCRFollowStats' response (per-index
--   follower shard stats).
--
-- CCR ships in Elasticsearch 7.x\/8.x\/9.x (X-Pack, gold licence or
-- above), which is why these types live in the Common layer. OpenSearch
-- does @not@ implement the @\/_ccr\/*@ surface — it exposes a separate
-- @_plugins\/_replication@ plugin handled by the
-- "Database.Bloodhound.Internal.Versions.OpenSearch*.Types.CCR" modules.
--
-- The 'AutoFollowPattern' (PUT) and 'FollowRequest' (POST) bodies are
-- carried as opaque 'Value's that 'ToJSON' emits verbatim and 'FromJSON'
-- accepts verbatim, mirroring the treatment already used for
-- 'Database.Bloodhound.Internal.Versions.Common.Types.SLM.SLMPolicy'. A
-- typed schema for these bodies is tracked as a follow-up. The response
-- types ('AutoFollowPatterns', 'CCRStats', 'CCRFollowStats') are typed
-- with 'Maybe' fields for forward-compatibility — unknown future fields
-- are ignored by the decoders by design. In particular the per-shard
-- follower telemetry ('CCRFollowShardStats') exposes the most useful
-- identifying and progress fields; the long tail (@read_exceptions@,
-- @write_buffer_*@, ...) is deliberately ignored.
--
-- Note that the follower-stats endpoint is @GET /{index}/_ccr/stats@
-- (there is @no@ @\/_ccr\/follow_stats@ path): ES reuses the @_ccr/stats@
-- suffix for both the cluster-wide stats call and the per-index follower
-- stats call, distinguishing them only by the leading @\/{index}@ segment.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/ccr-api.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.CCR
  ( AutoFollowPatternName (..),
    AutoFollowPattern (..),
    AutoFollowPatternInfo (..),
    AutoFollowPatterns (..),
    FollowRequest (..),
    ForgetFollowerRequest (..),
    CCRAutoFollowStats (..),
    CCRStats (..),
    CCRFollowStats (..),
    CCRFollowIndexStats (..),
    CCRFollowShardStats (..),

    -- * Optics
    autoFollowPatternBodyLens,
    autoFollowPatternInfoNameLens,
    autoFollowPatternInfoPatternLens,
    autoFollowPatternsListLens,
    followRequestBodyLens,
    forgetFollowerRequestBodyLens,
    ccrAutoFollowStatsNumberOfFailedFollowIndicesLens,
    ccrAutoFollowStatsNumberOfFailedRemoteClusterStateRequestsLens,
    ccrAutoFollowStatsNumberOfSuccessfulFollowIndicesLens,
    ccrAutoFollowStatsRecentAutoFollowErrorsLens,
    ccrAutoFollowStatsAutoFollowedClustersLens,
    ccrStatsAutoFollowStatsLens,
    ccrStatsFollowStatsLens,
    ccrFollowStatsIndicesLens,
    ccrFollowIndexStatsIndexLens,
    ccrFollowIndexStatsShardsLens,
    ccrFollowShardStatsShardIdLens,
    ccrFollowShardStatsRemoteClusterLens,
    ccrFollowShardStatsLeaderIndexLens,
    ccrFollowShardStatsFollowerIndexLens,
    ccrFollowShardStatsOperationsReadLens,
    ccrFollowShardStatsOperationsWrittenLens,
    ccrFollowShardStatsLeaderGlobalCheckpointLens,
    ccrFollowShardStatsFollowerGlobalCheckpointLens,
  )
where

import Data.Aeson
import Database.Bloodhound.Internal.Utils.Imports

-- | Identifies an auto-follow pattern in the @\/_ccr\/auto_follow\/{name}@@
-- URL path. Wraps 'Text' so it round-trips through JSON as a bare string
-- but is distinct at the Haskell type level from a follower 'IndexName'.
newtype AutoFollowPatternName = AutoFollowPatternName {unAutoFollowPatternName :: Text}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Request body of @PUT /_ccr/auto_follow/{name}@. ES expects the
-- auto-follow configuration (@remote_cluster@, @leader_index_patterns@,
-- optional @follow_index_pattern@, @leader_index_exclusion_patterns@,
-- @settings@, ...) at the top level of the body. The body is carried as
-- an opaque 'Value' that 'ToJSON' emits verbatim, mirroring
-- 'Database.Bloodhound.Internal.Versions.Common.Types.SLM.SLMPolicy'.
newtype AutoFollowPattern = AutoFollowPattern {unAutoFollowPattern :: Value}
  deriving stock (Eq, Show)

instance ToJSON AutoFollowPattern where
  toJSON (AutoFollowPattern body) = body

instance FromJSON AutoFollowPattern where
  -- Auto-follow request bodies are JSON objects. Reject non-objects so
  -- @decode "42"@ yields 'Nothing', protecting callers from trivially
  -- malformed input.
  parseJSON = withObject "AutoFollowPattern" (pure . AutoFollowPattern . Object)

-- | A single auto-follow pattern entry as returned by
-- @GET /_ccr/auto_follow@. The @pattern@ sub-object is the full
-- auto-follow configuration (@remote_cluster@, @leader_index_patterns@,
-- ...) and is carried as an opaque 'Value' pending a typed schema.
data AutoFollowPatternInfo = AutoFollowPatternInfo
  { autoFollowPatternInfoName :: AutoFollowPatternName,
    autoFollowPatternInfoPattern :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON AutoFollowPatternInfo where
  parseJSON = withObject "AutoFollowPatternInfo" $ \o -> do
    autoFollowPatternInfoName <- o .: "name"
    autoFollowPatternInfoPattern <- o .: "pattern"
    return AutoFollowPatternInfo {..}

instance ToJSON AutoFollowPatternInfo where
  toJSON AutoFollowPatternInfo {..} =
    object
      [ "name" .= autoFollowPatternInfoName,
        "pattern" .= autoFollowPatternInfoPattern
      ]

-- | Response body of @GET /_ccr/auto_follow@. ES wraps the list of
-- patterns under a @patterns@ key; the 'FromJSON' unwraps it and the
-- 'ToJSON' re-wraps it for a clean round-trip.
newtype AutoFollowPatterns = AutoFollowPatterns {unAutoFollowPatterns :: [AutoFollowPatternInfo]}
  deriving stock (Eq, Show)

instance FromJSON AutoFollowPatterns where
  parseJSON = withObject "AutoFollowPatterns" $ \o ->
    AutoFollowPatterns <$> o .: "patterns"

instance ToJSON AutoFollowPatterns where
  toJSON (AutoFollowPatterns ps) =
    object ["patterns" .= ps]

-- | Request body of @POST /{index}/_ccr/follow@. ES expects the follower
-- configuration (@remote_cluster@, @leader_index@, optional @max_read_request_operation_count@,
-- @settings@, ...) at the top level of the body. Carried as an opaque
-- 'Value', matching the treatment of 'AutoFollowPattern'.
newtype FollowRequest = FollowRequest {unFollowRequest :: Value}
  deriving stock (Eq, Show)

instance ToJSON FollowRequest where
  toJSON (FollowRequest body) = body

instance FromJSON FollowRequest where
  parseJSON = withObject "FollowRequest" (pure . FollowRequest . Object)

-- | Request body of @POST /{index}/_ccr/forget_follower@. ES expects a
-- @follower_cluster@, @follower_index@ and @follower_index_uuid@ triplet
-- identifying the follower to forget. Carried as an opaque 'Value' since
-- the field set has evolved across ES versions; the caller is responsible
-- for shaping the body.
newtype ForgetFollowerRequest = ForgetFollowerRequest {unForgetFollowerRequest :: Value}
  deriving stock (Eq, Show)

instance ToJSON ForgetFollowerRequest where
  toJSON (ForgetFollowerRequest body) = body

instance FromJSON ForgetFollowerRequest where
  parseJSON =
    withObject "ForgetFollowerRequest" (pure . ForgetFollowerRequest . Object)

-- | The @auto_follow_stats@ sub-object of 'CCRStats'. The three counters
-- documented for ES 7.17 are typed here; the @recent_auto_follow_errors@
-- and @auto_followed_clusters@ arrays are carried as opaque 'Value's
-- pending a typed schema (their inner shapes have grown across ES
-- versions). Unknown future counters are ignored by the decoder.
data CCRAutoFollowStats = CCRAutoFollowStats
  { ccrAutoFollowStatsNumberOfFailedFollowIndices :: Maybe Int,
    ccrAutoFollowStatsNumberOfFailedRemoteClusterStateRequests :: Maybe Int,
    ccrAutoFollowStatsNumberOfSuccessfulFollowIndices :: Maybe Int,
    ccrAutoFollowStatsRecentAutoFollowErrors :: Maybe Value,
    ccrAutoFollowStatsAutoFollowedClusters :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON CCRAutoFollowStats where
  parseJSON = withObject "CCRAutoFollowStats" $ \o -> do
    ccrAutoFollowStatsNumberOfFailedFollowIndices <-
      o .:? "number_of_failed_follow_indices"
    ccrAutoFollowStatsNumberOfFailedRemoteClusterStateRequests <-
      o .:? "number_of_failed_remote_cluster_state_requests"
    ccrAutoFollowStatsNumberOfSuccessfulFollowIndices <-
      o .:? "number_of_successful_follow_indices"
    ccrAutoFollowStatsRecentAutoFollowErrors <- o .:? "recent_auto_follow_errors"
    ccrAutoFollowStatsAutoFollowedClusters <- o .:? "auto_followed_clusters"
    return CCRAutoFollowStats {..}

instance ToJSON CCRAutoFollowStats where
  toJSON CCRAutoFollowStats {..} =
    -- 'object' (not 'omitNulls'): the @recent_auto_follow_errors@ and
    -- @auto_followed_clusters@ arrays may legitimately be empty, and
    -- 'omitNulls' would drop an empty array — breaking the round-trip
    -- (@Just (Array [])@ would re-decode to 'Nothing'). 'catMaybes' still
    -- drops genuinely-absent ('Nothing') fields.
    object $
      catMaybes
        [ fmap ("number_of_failed_follow_indices" .=) ccrAutoFollowStatsNumberOfFailedFollowIndices,
          fmap
            ("number_of_failed_remote_cluster_state_requests" .=)
            ccrAutoFollowStatsNumberOfFailedRemoteClusterStateRequests,
          fmap
            ("number_of_successful_follow_indices" .=)
            ccrAutoFollowStatsNumberOfSuccessfulFollowIndices,
          fmap ("recent_auto_follow_errors" .=) ccrAutoFollowStatsRecentAutoFollowErrors,
          fmap ("auto_followed_clusters" .=) ccrAutoFollowStatsAutoFollowedClusters
        ]

-- | Response body of @GET /_ccr/stats@. Combines the cluster-wide
-- 'CCRAutoFollowStats' with the per-shard 'CCRFollowStats' (which reuses
-- the exact shape returned by the per-index follower-stats endpoint). Any
-- field ES adds in future is ignored by the decoder — the wire format is
-- forward-compatible by design.
data CCRStats = CCRStats
  { ccrStatsAutoFollowStats :: Maybe CCRAutoFollowStats,
    ccrStatsFollowStats :: Maybe CCRFollowStats
  }
  deriving stock (Eq, Show)

instance FromJSON CCRStats where
  parseJSON = withObject "CCRStats" $ \o -> do
    ccrStatsAutoFollowStats <- o .:? "auto_follow_stats"
    ccrStatsFollowStats <- o .:? "follow_stats"
    return CCRStats {..}

instance ToJSON CCRStats where
  toJSON CCRStats {..} =
    object $
      catMaybes
        [ fmap ("auto_follow_stats" .=) ccrStatsAutoFollowStats,
          fmap ("follow_stats" .=) ccrStatsFollowStats
        ]

-- | The @follow_stats@ object: the outer shape of both the per-index
-- follower-stats response (@GET /{index}/_ccr/stats@) and the
-- @follow_stats@ sub-object of 'CCRStats'. ES wraps the per-index entries
-- under an @indices@ key; the 'FromJSON' unwraps it and the 'ToJSON'
-- re-wraps it.
newtype CCRFollowStats = CCRFollowStats {unCCRFollowStats :: [CCRFollowIndexStats]}
  deriving stock (Eq, Show)

instance FromJSON CCRFollowStats where
  parseJSON = withObject "CCRFollowStats" $ \o ->
    CCRFollowStats <$> o .: "indices"

instance ToJSON CCRFollowStats where
  toJSON (CCRFollowStats is) =
    object ["indices" .= is]

-- | A per-index entry inside 'CCRFollowStats'. Carries the follower index
-- name alongside its per-shard stats. (The shard-level telemetry lives one
-- level deeper, in 'CCRFollowShardStats' — ES nests follower stats as
-- @indices[].shards[]@.)
data CCRFollowIndexStats = CCRFollowIndexStats
  { ccrFollowIndexStatsIndex :: Maybe Text,
    ccrFollowIndexStatsShards :: [CCRFollowShardStats]
  }
  deriving stock (Eq, Show)

instance FromJSON CCRFollowIndexStats where
  parseJSON = withObject "CCRFollowIndexStats" $ \o -> do
    ccrFollowIndexStatsIndex <- o .:? "index"
    ccrFollowIndexStatsShards <- o .:? "shards" .!= []
    return CCRFollowIndexStats {..}

instance ToJSON CCRFollowIndexStats where
  toJSON CCRFollowIndexStats {..} =
    object $
      catMaybes
        [ fmap ("index" .=) ccrFollowIndexStatsIndex,
          if null ccrFollowIndexStatsShards
            then Nothing
            else Just ("shards" .= ccrFollowIndexStatsShards)
        ]

-- | A per-shard entry inside 'CCRFollowIndexStats'. The most useful
-- identifying and progress fields are typed (with 'Maybe' because a field
-- may be absent in edge cases); the long telemetry tail
-- (@read_exceptions@, @write_buffer_*@, @total_*_time_millis@,
-- @successful_*_requests@, ...) is deliberately ignored by the decoder to
-- stay forward-compatible. Callers needing those fields should decode the
-- raw response.
data CCRFollowShardStats = CCRFollowShardStats
  { ccrFollowShardStatsShardId :: Maybe Int,
    ccrFollowShardStatsRemoteCluster :: Maybe Text,
    ccrFollowShardStatsLeaderIndex :: Maybe Text,
    ccrFollowShardStatsFollowerIndex :: Maybe Text,
    ccrFollowShardStatsOperationsRead :: Maybe Int,
    ccrFollowShardStatsOperationsWritten :: Maybe Int,
    ccrFollowShardStatsLeaderGlobalCheckpoint :: Maybe Int,
    ccrFollowShardStatsFollowerGlobalCheckpoint :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON CCRFollowShardStats where
  parseJSON = withObject "CCRFollowShardStats" $ \o -> do
    ccrFollowShardStatsShardId <- o .:? "shard_id"
    ccrFollowShardStatsRemoteCluster <- o .:? "remote_cluster"
    ccrFollowShardStatsLeaderIndex <- o .:? "leader_index"
    ccrFollowShardStatsFollowerIndex <- o .:? "follower_index"
    ccrFollowShardStatsOperationsRead <- o .:? "operations_read"
    ccrFollowShardStatsOperationsWritten <- o .:? "operations_written"
    ccrFollowShardStatsLeaderGlobalCheckpoint <- o .:? "leader_global_checkpoint"
    ccrFollowShardStatsFollowerGlobalCheckpoint <- o .:? "follower_global_checkpoint"
    return CCRFollowShardStats {..}

instance ToJSON CCRFollowShardStats where
  toJSON CCRFollowShardStats {..} =
    object $
      catMaybes
        [ fmap ("shard_id" .=) ccrFollowShardStatsShardId,
          fmap ("remote_cluster" .=) ccrFollowShardStatsRemoteCluster,
          fmap ("leader_index" .=) ccrFollowShardStatsLeaderIndex,
          fmap ("follower_index" .=) ccrFollowShardStatsFollowerIndex,
          fmap ("operations_read" .=) ccrFollowShardStatsOperationsRead,
          fmap ("operations_written" .=) ccrFollowShardStatsOperationsWritten,
          fmap ("leader_global_checkpoint" .=) ccrFollowShardStatsLeaderGlobalCheckpoint,
          fmap ("follower_global_checkpoint" .=) ccrFollowShardStatsFollowerGlobalCheckpoint
        ]

-- Lenses

autoFollowPatternBodyLens :: Lens' AutoFollowPattern Value
autoFollowPatternBodyLens =
  lens unAutoFollowPattern (\x y -> x {unAutoFollowPattern = y})

autoFollowPatternInfoNameLens ::
  Lens' AutoFollowPatternInfo AutoFollowPatternName
autoFollowPatternInfoNameLens =
  lens
    autoFollowPatternInfoName
    (\x y -> x {autoFollowPatternInfoName = y})

autoFollowPatternInfoPatternLens :: Lens' AutoFollowPatternInfo Value
autoFollowPatternInfoPatternLens =
  lens
    autoFollowPatternInfoPattern
    (\x y -> x {autoFollowPatternInfoPattern = y})

autoFollowPatternsListLens ::
  Lens' AutoFollowPatterns [AutoFollowPatternInfo]
autoFollowPatternsListLens =
  lens unAutoFollowPatterns (\(AutoFollowPatterns _) y -> AutoFollowPatterns y)

followRequestBodyLens :: Lens' FollowRequest Value
followRequestBodyLens =
  lens unFollowRequest (\x y -> x {unFollowRequest = y})

forgetFollowerRequestBodyLens :: Lens' ForgetFollowerRequest Value
forgetFollowerRequestBodyLens =
  lens
    unForgetFollowerRequest
    (\x y -> x {unForgetFollowerRequest = y})

ccrAutoFollowStatsNumberOfFailedFollowIndicesLens ::
  Lens' CCRAutoFollowStats (Maybe Int)
ccrAutoFollowStatsNumberOfFailedFollowIndicesLens =
  lens
    ccrAutoFollowStatsNumberOfFailedFollowIndices
    (\x y -> x {ccrAutoFollowStatsNumberOfFailedFollowIndices = y})

ccrAutoFollowStatsNumberOfFailedRemoteClusterStateRequestsLens ::
  Lens' CCRAutoFollowStats (Maybe Int)
ccrAutoFollowStatsNumberOfFailedRemoteClusterStateRequestsLens =
  lens
    ccrAutoFollowStatsNumberOfFailedRemoteClusterStateRequests
    ( \x y ->
        x
          { ccrAutoFollowStatsNumberOfFailedRemoteClusterStateRequests = y
          }
    )

ccrAutoFollowStatsNumberOfSuccessfulFollowIndicesLens ::
  Lens' CCRAutoFollowStats (Maybe Int)
ccrAutoFollowStatsNumberOfSuccessfulFollowIndicesLens =
  lens
    ccrAutoFollowStatsNumberOfSuccessfulFollowIndices
    (\x y -> x {ccrAutoFollowStatsNumberOfSuccessfulFollowIndices = y})

ccrAutoFollowStatsRecentAutoFollowErrorsLens ::
  Lens' CCRAutoFollowStats (Maybe Value)
ccrAutoFollowStatsRecentAutoFollowErrorsLens =
  lens
    ccrAutoFollowStatsRecentAutoFollowErrors
    (\x y -> x {ccrAutoFollowStatsRecentAutoFollowErrors = y})

ccrAutoFollowStatsAutoFollowedClustersLens ::
  Lens' CCRAutoFollowStats (Maybe Value)
ccrAutoFollowStatsAutoFollowedClustersLens =
  lens
    ccrAutoFollowStatsAutoFollowedClusters
    (\x y -> x {ccrAutoFollowStatsAutoFollowedClusters = y})

ccrStatsAutoFollowStatsLens :: Lens' CCRStats (Maybe CCRAutoFollowStats)
ccrStatsAutoFollowStatsLens =
  lens ccrStatsAutoFollowStats (\x y -> x {ccrStatsAutoFollowStats = y})

ccrStatsFollowStatsLens :: Lens' CCRStats (Maybe CCRFollowStats)
ccrStatsFollowStatsLens =
  lens ccrStatsFollowStats (\x y -> x {ccrStatsFollowStats = y})

ccrFollowStatsIndicesLens ::
  Lens' CCRFollowStats [CCRFollowIndexStats]
ccrFollowStatsIndicesLens =
  lens unCCRFollowStats (\(CCRFollowStats _) y -> CCRFollowStats y)

ccrFollowIndexStatsIndexLens :: Lens' CCRFollowIndexStats (Maybe Text)
ccrFollowIndexStatsIndexLens =
  lens
    ccrFollowIndexStatsIndex
    (\x y -> x {ccrFollowIndexStatsIndex = y})

ccrFollowIndexStatsShardsLens ::
  Lens' CCRFollowIndexStats [CCRFollowShardStats]
ccrFollowIndexStatsShardsLens =
  lens
    ccrFollowIndexStatsShards
    (\x y -> x {ccrFollowIndexStatsShards = y})

ccrFollowShardStatsShardIdLens :: Lens' CCRFollowShardStats (Maybe Int)
ccrFollowShardStatsShardIdLens =
  lens
    ccrFollowShardStatsShardId
    (\x y -> x {ccrFollowShardStatsShardId = y})

ccrFollowShardStatsRemoteClusterLens ::
  Lens' CCRFollowShardStats (Maybe Text)
ccrFollowShardStatsRemoteClusterLens =
  lens
    ccrFollowShardStatsRemoteCluster
    (\x y -> x {ccrFollowShardStatsRemoteCluster = y})

ccrFollowShardStatsLeaderIndexLens :: Lens' CCRFollowShardStats (Maybe Text)
ccrFollowShardStatsLeaderIndexLens =
  lens
    ccrFollowShardStatsLeaderIndex
    (\x y -> x {ccrFollowShardStatsLeaderIndex = y})

ccrFollowShardStatsFollowerIndexLens ::
  Lens' CCRFollowShardStats (Maybe Text)
ccrFollowShardStatsFollowerIndexLens =
  lens
    ccrFollowShardStatsFollowerIndex
    (\x y -> x {ccrFollowShardStatsFollowerIndex = y})

ccrFollowShardStatsOperationsReadLens ::
  Lens' CCRFollowShardStats (Maybe Int)
ccrFollowShardStatsOperationsReadLens =
  lens
    ccrFollowShardStatsOperationsRead
    (\x y -> x {ccrFollowShardStatsOperationsRead = y})

ccrFollowShardStatsOperationsWrittenLens ::
  Lens' CCRFollowShardStats (Maybe Int)
ccrFollowShardStatsOperationsWrittenLens =
  lens
    ccrFollowShardStatsOperationsWritten
    (\x y -> x {ccrFollowShardStatsOperationsWritten = y})

ccrFollowShardStatsLeaderGlobalCheckpointLens ::
  Lens' CCRFollowShardStats (Maybe Int)
ccrFollowShardStatsLeaderGlobalCheckpointLens =
  lens
    ccrFollowShardStatsLeaderGlobalCheckpoint
    (\x y -> x {ccrFollowShardStatsLeaderGlobalCheckpoint = y})

ccrFollowShardStatsFollowerGlobalCheckpointLens ::
  Lens' CCRFollowShardStats (Maybe Int)
ccrFollowShardStatsFollowerGlobalCheckpointLens =
  lens
    ccrFollowShardStatsFollowerGlobalCheckpoint
    (\x y -> x {ccrFollowShardStatsFollowerGlobalCheckpoint = y})
