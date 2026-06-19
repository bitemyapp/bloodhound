{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.ClusterStats
  ( -- * Cluster stats response
    ClusterStats (..),
    ClusterStatsNodeSummary (..),

    -- * Indices breakdown
    ClusterStatsIndices (..),
    ClusterStatsShards (..),
    ClusterStatsDocs (..),
    ClusterStatsStore (..),
    ClusterStatsIndexVersion (..),

    -- * Nodes breakdown
    ClusterStatsNodes (..),
    ClusterStatsNodeCount (..),

    -- * Optics
    clusterStatsTimestampLens,
    clusterStatsClusterNameLens,
    clusterStatsClusterUuidLens,
    clusterStatsStatusLens,
    clusterStatsNodesSummaryLens,
    clusterStatsIndicesLens,
    clusterStatsNodesLens,
    clusterStatsNodeSummaryTotalLens,
    clusterStatsNodeSummarySuccessfulLens,
    clusterStatsNodeSummaryFailedLens,
    clusterStatsIndicesCountLens,
    clusterStatsIndicesShardsLens,
    clusterStatsIndicesDocsLens,
    clusterStatsIndicesStoreLens,
    clusterStatsIndicesVersionsLens,
    clusterStatsIndicesOtherLens,
    clusterStatsIndexVersionVersionLens,
    clusterStatsIndexVersionIndexCountLens,
    clusterStatsIndexVersionPrimaryShardCountLens,
    clusterStatsIndexVersionTotalPrimaryBytesLens,
    clusterStatsIndexVersionOtherLens,
    clusterStatsShardsTotalLens,
    clusterStatsShardsPrimariesLens,
    clusterStatsShardsReplicationLens,
    clusterStatsShardsOtherLens,
    clusterStatsDocsCountLens,
    clusterStatsDocsDeletedLens,
    clusterStatsStoreSizeInBytesLens,
    clusterStatsStoreOtherLens,
    clusterStatsNodesCountLens,
    clusterStatsNodesVersionsLens,
    clusterStatsNodesOtherLens,
    clusterStatsNodeCountTotalLens,
    clusterStatsNodeCountByRoleLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Word (Word64)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Cluster (ClusterHealthStatus)

-- | Top-level envelope of the @GET /_cluster/stats@ response
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-stats.html>).
--
-- The endpoint returns a large payload describing the cluster as a whole:
-- indices counts/shards/docs/store/versions/segments/mappings/... and
-- per-node aggregates (count by role, JVM, FS, OS, plugins, ingest, ...).
-- Only the universally useful top-level fields, the @indices.count@,
-- @indices.shards@, @indices.docs@, @indices.store@ and @indices.versions@
-- blocks, and the @nodes.count@ and @nodes.versions@ blocks are typed on
-- this first cut; everything else is preserved verbatim in
-- 'clusterStatsIndicesOther' and 'clusterStatsNodesOther' so callers can
-- navigate any not-yet-typed section with aeson while later beads promote
-- individual sections to typed records. This mirrors the strategy used by
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Indices.IndexStats'.
data ClusterStats = ClusterStats
  { clusterStatsTimestamp :: Word64,
    clusterStatsClusterName :: Text,
    clusterStatsClusterUuid :: Text,
    clusterStatsStatus :: ClusterHealthStatus,
    clusterStatsNodesSummary :: ClusterStatsNodeSummary,
    clusterStatsIndices :: ClusterStatsIndices,
    clusterStatsNodes :: ClusterStatsNodes
  }
  deriving stock (Eq, Show)

-- | The @_nodes@ sub-object carried by every cluster-level ES response:
-- the total / successful / failed node counts that the server touched
-- while building the reply.
data ClusterStatsNodeSummary = ClusterStatsNodeSummary
  { clusterStatsNodeSummaryTotal :: Int,
    clusterStatsNodeSummarySuccessful :: Int,
    clusterStatsNodeSummaryFailed :: Int
  }
  deriving stock (Eq, Show)

-- | The @indices@ sub-object of 'ClusterStats'. Models @count@, the
-- universally-useful @shards@ summary (@total@, @primaries@,
-- @replication@), the @docs@ and @store@ blocks (same shape as
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Indices.IndexStatDocs'
-- and the @size_in_bytes@ projection of
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Indices.IndexStatStore')
-- and the @versions@ array; everything else (segments, mappings,
-- fielddata, query_cache, completion, analysis, stack_versions, ...) is
-- preserved verbatim in 'clusterStatsIndicesOther'.
data ClusterStatsIndices = ClusterStatsIndices
  { clusterStatsIndicesCount :: Int,
    clusterStatsIndicesShards :: ClusterStatsShards,
    clusterStatsIndicesDocs :: Maybe ClusterStatsDocs,
    clusterStatsIndicesStore :: Maybe ClusterStatsStore,
    clusterStatsIndicesVersions :: [ClusterStatsIndexVersion],
    clusterStatsIndicesOther :: Value
  }
  deriving stock (Eq, Show)

-- | Summary shard counts for the cluster. The server reports @total@,
-- @primaries@ and a @replication@ ratio; additional sub-objects (@index@,
-- @primaries@' neighbours) are preserved verbatim in
-- 'clusterStatsShardsOther'.
data ClusterStatsShards = ClusterStatsShards
  { clusterStatsShardsTotal :: Int,
    clusterStatsShardsPrimaries :: Int,
    clusterStatsShardsReplication :: Maybe Double,
    clusterStatsShardsOther :: Value
  }
  deriving stock (Eq, Show)

-- | @docs@ block: live document count and deleted document count for the
-- whole cluster.
data ClusterStatsDocs = ClusterStatsDocs
  { clusterStatsDocsCount :: Word64,
    clusterStatsDocsDeleted :: Word64
  }
  deriving stock (Eq, Show)

-- | @store@ block: physical store size in bytes plus the additional
-- total/free/reserved counters reported on modern ES versions. The
-- typed 'clusterStatsStoreSizeInBytes' field is authoritative; the full
-- original object is preserved in 'clusterStatsStoreOther' so callers
-- can read @total_data_set_size_in_bytes@, @reserved_in_bytes@, etc.
-- without waiting for a typed model.
data ClusterStatsStore = ClusterStatsStore
  { clusterStatsStoreSizeInBytes :: Word64,
    clusterStatsStoreOther :: Value
  }
  deriving stock (Eq, Show)

-- | A single entry of the @indices.versions@ array. ES 7.x and earlier
-- emit a bare string (@\"7.17.25\"@); modern ES (and the
-- @indices.stack_versions@ sibling) emit an object carrying the version
-- plus per-version rollups (@index_count@, @primary_shard_count@,
-- @total_primary_bytes@). Both shapes decode to this type — when the
-- server emits a bare string only 'clusterStatsIndexVersionVersion' is
-- populated and the other fields stay 'Nothing'.
data ClusterStatsIndexVersion = ClusterStatsIndexVersion
  { clusterStatsIndexVersionVersion :: Text,
    clusterStatsIndexVersionIndexCount :: Maybe Int,
    clusterStatsIndexVersionPrimaryShardCount :: Maybe Int,
    clusterStatsIndexVersionTotalPrimaryBytes :: Maybe Word64,
    clusterStatsIndexVersionOther :: Value
  }
  deriving stock (Eq, Show)

-- | The @nodes@ sub-object of 'ClusterStats'. Models the per-role
-- @count@ breakdown and the @versions@ array; everything else (@os@,
-- @process@, @jvm@, @fs@, @plugins@, @network_types@, @discovery_types@,
-- @packaging_types@, @ingest@, @indexing_pressure@, ...) is preserved
-- verbatim in 'clusterStatsNodesOther'.
data ClusterStatsNodes = ClusterStatsNodes
  { clusterStatsNodesCount :: ClusterStatsNodeCount,
    clusterStatsNodesVersions :: [Text],
    clusterStatsNodesOther :: Value
  }
  deriving stock (Eq, Show)

-- | Per-role node count breakdown. 'clusterStatsNodeCountTotal' is the
-- authoritative total; the role-keyed counts (decoded in document order
-- into a list of @(role, count)@ pairs) cover the standard ES roles
-- (@data@, @data_hot@, @data_warm@, @data_cold@, @data_frozen@,
-- @data_content@, @master@, @ingest@, @coordinating_only@, @ml@,
-- @remote_cluster_client@, @transform@, @voting_only@, @index@, ...).
-- Unknown roles are preserved so the cluster_stats response stays
-- forward-compatible with new ES roles without a library release.
data ClusterStatsNodeCount = ClusterStatsNodeCount
  { clusterStatsNodeCountTotal :: Int,
    clusterStatsNodeCountByRole :: [(Text, Int)]
  }
  deriving stock (Eq, Show)

clusterStatsTimestampLens :: Lens' ClusterStats Word64
clusterStatsTimestampLens = lens clusterStatsTimestamp (\x y -> x {clusterStatsTimestamp = y})

clusterStatsClusterNameLens :: Lens' ClusterStats Text
clusterStatsClusterNameLens = lens clusterStatsClusterName (\x y -> x {clusterStatsClusterName = y})

clusterStatsClusterUuidLens :: Lens' ClusterStats Text
clusterStatsClusterUuidLens = lens clusterStatsClusterUuid (\x y -> x {clusterStatsClusterUuid = y})

clusterStatsStatusLens :: Lens' ClusterStats ClusterHealthStatus
clusterStatsStatusLens = lens clusterStatsStatus (\x y -> x {clusterStatsStatus = y})

clusterStatsNodesSummaryLens :: Lens' ClusterStats ClusterStatsNodeSummary
clusterStatsNodesSummaryLens = lens clusterStatsNodesSummary (\x y -> x {clusterStatsNodesSummary = y})

clusterStatsIndicesLens :: Lens' ClusterStats ClusterStatsIndices
clusterStatsIndicesLens = lens clusterStatsIndices (\x y -> x {clusterStatsIndices = y})

clusterStatsNodesLens :: Lens' ClusterStats ClusterStatsNodes
clusterStatsNodesLens = lens clusterStatsNodes (\x y -> x {clusterStatsNodes = y})

clusterStatsNodeSummaryTotalLens :: Lens' ClusterStatsNodeSummary Int
clusterStatsNodeSummaryTotalLens =
  lens clusterStatsNodeSummaryTotal (\x y -> x {clusterStatsNodeSummaryTotal = y})

clusterStatsNodeSummarySuccessfulLens :: Lens' ClusterStatsNodeSummary Int
clusterStatsNodeSummarySuccessfulLens =
  lens clusterStatsNodeSummarySuccessful (\x y -> x {clusterStatsNodeSummarySuccessful = y})

clusterStatsNodeSummaryFailedLens :: Lens' ClusterStatsNodeSummary Int
clusterStatsNodeSummaryFailedLens =
  lens clusterStatsNodeSummaryFailed (\x y -> x {clusterStatsNodeSummaryFailed = y})

clusterStatsIndicesCountLens :: Lens' ClusterStatsIndices Int
clusterStatsIndicesCountLens = lens clusterStatsIndicesCount (\x y -> x {clusterStatsIndicesCount = y})

clusterStatsIndicesShardsLens :: Lens' ClusterStatsIndices ClusterStatsShards
clusterStatsIndicesShardsLens = lens clusterStatsIndicesShards (\x y -> x {clusterStatsIndicesShards = y})

clusterStatsIndicesDocsLens :: Lens' ClusterStatsIndices (Maybe ClusterStatsDocs)
clusterStatsIndicesDocsLens = lens clusterStatsIndicesDocs (\x y -> x {clusterStatsIndicesDocs = y})

clusterStatsIndicesStoreLens :: Lens' ClusterStatsIndices (Maybe ClusterStatsStore)
clusterStatsIndicesStoreLens = lens clusterStatsIndicesStore (\x y -> x {clusterStatsIndicesStore = y})

clusterStatsIndicesVersionsLens :: Lens' ClusterStatsIndices [ClusterStatsIndexVersion]
clusterStatsIndicesVersionsLens =
  lens clusterStatsIndicesVersions (\x y -> x {clusterStatsIndicesVersions = y})

clusterStatsIndicesOtherLens :: Lens' ClusterStatsIndices Value
clusterStatsIndicesOtherLens = lens clusterStatsIndicesOther (\x y -> x {clusterStatsIndicesOther = y})

clusterStatsIndexVersionVersionLens :: Lens' ClusterStatsIndexVersion Text
clusterStatsIndexVersionVersionLens =
  lens clusterStatsIndexVersionVersion (\x y -> x {clusterStatsIndexVersionVersion = y})

clusterStatsIndexVersionIndexCountLens :: Lens' ClusterStatsIndexVersion (Maybe Int)
clusterStatsIndexVersionIndexCountLens =
  lens clusterStatsIndexVersionIndexCount (\x y -> x {clusterStatsIndexVersionIndexCount = y})

clusterStatsIndexVersionPrimaryShardCountLens :: Lens' ClusterStatsIndexVersion (Maybe Int)
clusterStatsIndexVersionPrimaryShardCountLens =
  lens clusterStatsIndexVersionPrimaryShardCount (\x y -> x {clusterStatsIndexVersionPrimaryShardCount = y})

clusterStatsIndexVersionTotalPrimaryBytesLens :: Lens' ClusterStatsIndexVersion (Maybe Word64)
clusterStatsIndexVersionTotalPrimaryBytesLens =
  lens clusterStatsIndexVersionTotalPrimaryBytes (\x y -> x {clusterStatsIndexVersionTotalPrimaryBytes = y})

clusterStatsIndexVersionOtherLens :: Lens' ClusterStatsIndexVersion Value
clusterStatsIndexVersionOtherLens =
  lens clusterStatsIndexVersionOther (\x y -> x {clusterStatsIndexVersionOther = y})

clusterStatsShardsTotalLens :: Lens' ClusterStatsShards Int
clusterStatsShardsTotalLens = lens clusterStatsShardsTotal (\x y -> x {clusterStatsShardsTotal = y})

clusterStatsShardsPrimariesLens :: Lens' ClusterStatsShards Int
clusterStatsShardsPrimariesLens =
  lens clusterStatsShardsPrimaries (\x y -> x {clusterStatsShardsPrimaries = y})

clusterStatsShardsReplicationLens :: Lens' ClusterStatsShards (Maybe Double)
clusterStatsShardsReplicationLens =
  lens clusterStatsShardsReplication (\x y -> x {clusterStatsShardsReplication = y})

clusterStatsShardsOtherLens :: Lens' ClusterStatsShards Value
clusterStatsShardsOtherLens = lens clusterStatsShardsOther (\x y -> x {clusterStatsShardsOther = y})

clusterStatsDocsCountLens :: Lens' ClusterStatsDocs Word64
clusterStatsDocsCountLens = lens clusterStatsDocsCount (\x y -> x {clusterStatsDocsCount = y})

clusterStatsDocsDeletedLens :: Lens' ClusterStatsDocs Word64
clusterStatsDocsDeletedLens = lens clusterStatsDocsDeleted (\x y -> x {clusterStatsDocsDeleted = y})

clusterStatsStoreSizeInBytesLens :: Lens' ClusterStatsStore Word64
clusterStatsStoreSizeInBytesLens =
  lens clusterStatsStoreSizeInBytes (\x y -> x {clusterStatsStoreSizeInBytes = y})

clusterStatsStoreOtherLens :: Lens' ClusterStatsStore Value
clusterStatsStoreOtherLens = lens clusterStatsStoreOther (\x y -> x {clusterStatsStoreOther = y})

clusterStatsNodesCountLens :: Lens' ClusterStatsNodes ClusterStatsNodeCount
clusterStatsNodesCountLens = lens clusterStatsNodesCount (\x y -> x {clusterStatsNodesCount = y})

clusterStatsNodesVersionsLens :: Lens' ClusterStatsNodes [Text]
clusterStatsNodesVersionsLens =
  lens clusterStatsNodesVersions (\x y -> x {clusterStatsNodesVersions = y})

clusterStatsNodesOtherLens :: Lens' ClusterStatsNodes Value
clusterStatsNodesOtherLens = lens clusterStatsNodesOther (\x y -> x {clusterStatsNodesOther = y})

clusterStatsNodeCountTotalLens :: Lens' ClusterStatsNodeCount Int
clusterStatsNodeCountTotalLens =
  lens clusterStatsNodeCountTotal (\x y -> x {clusterStatsNodeCountTotal = y})

clusterStatsNodeCountByRoleLens :: Lens' ClusterStatsNodeCount [(Text, Int)]
clusterStatsNodeCountByRoleLens =
  lens clusterStatsNodeCountByRole (\x y -> x {clusterStatsNodeCountByRole = y})

instance FromJSON ClusterStats where
  parseJSON = withObject "ClusterStats" $ \o ->
    ClusterStats
      <$> o .:? "timestamp" .!= 0
      <*> o .: "cluster_name"
      <*> o .: "cluster_uuid"
      <*> o .: "status"
      <*> o .:? "_nodes" .!= defaultNodeSummary
      <*> o .:? "indices" .!= defaultIndices
      <*> o .:? "nodes" .!= defaultNodes

instance ToJSON ClusterStats where
  toJSON ClusterStats {..} =
    object
      [ "timestamp" .= clusterStatsTimestamp,
        "cluster_name" .= clusterStatsClusterName,
        "cluster_uuid" .= clusterStatsClusterUuid,
        "status" .= clusterStatsStatus,
        "_nodes" .= clusterStatsNodesSummary,
        "indices" .= clusterStatsIndices,
        "nodes" .= clusterStatsNodes
      ]

instance FromJSON ClusterStatsNodeSummary where
  parseJSON = withObject "ClusterStatsNodeSummary" $ \o ->
    ClusterStatsNodeSummary
      <$> o .:? "total" .!= 0
      <*> o .:? "successful" .!= 0
      <*> o .:? "failed" .!= 0

instance ToJSON ClusterStatsNodeSummary where
  toJSON ClusterStatsNodeSummary {..} =
    object
      [ "total" .= clusterStatsNodeSummaryTotal,
        "successful" .= clusterStatsNodeSummarySuccessful,
        "failed" .= clusterStatsNodeSummaryFailed
      ]

instance FromJSON ClusterStatsIndices where
  parseJSON = withObject "ClusterStatsIndices" $ \o ->
    ClusterStatsIndices
      <$> o .:? "count" .!= 0
      <*> parseShardsOrDefault (o .:? "shards")
      <*> o .:? "docs"
      <*> o .:? "store"
      <*> o .:? "versions" .!= []
      <*> pure (Object o)

instance ToJSON ClusterStatsIndices where
  toJSON ci =
    case clusterStatsIndicesOther ci of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "count" .= clusterStatsIndicesCount ci,
          "shards" .= clusterStatsIndicesShards ci,
          "docs" .= clusterStatsIndicesDocs ci,
          "store" .= clusterStatsIndicesStore ci,
          "versions" .= clusterStatsIndicesVersions ci
        ]

instance FromJSON ClusterStatsShards where
  parseJSON = withObject "ClusterStatsShards" $ \o ->
    ClusterStatsShards
      <$> o .:? "total" .!= 0
      <*> o .:? "primaries" .!= 0
      <*> o .:? "replication"
      <*> pure (Object o)

instance ToJSON ClusterStatsShards where
  toJSON sh =
    case clusterStatsShardsOther sh of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "total" .= clusterStatsShardsTotal sh,
          "primaries" .= clusterStatsShardsPrimaries sh,
          "replication" .= clusterStatsShardsReplication sh
        ]

instance FromJSON ClusterStatsDocs where
  parseJSON = withObject "ClusterStatsDocs" $ \o ->
    ClusterStatsDocs
      <$> o .:? "count" .!= 0
      <*> o .:? "deleted" .!= 0

instance ToJSON ClusterStatsDocs where
  toJSON ClusterStatsDocs {..} =
    object
      [ "count" .= clusterStatsDocsCount,
        "deleted" .= clusterStatsDocsDeleted
      ]

-- | Parse the @store@ block: capture @size_in_bytes@ as the typed
-- projection while preserving the original object (including
-- @total_data_set_size_in_bytes@, @reserved_in_bytes@, ...) in
-- 'clusterStatsStoreOther' for forward compatibility.
instance FromJSON ClusterStatsStore where
  parseJSON = withObject "ClusterStatsStore" $ \o -> do
    size <- o .:? "size_in_bytes" .!= 0
    pure $ ClusterStatsStore size (Object o)

instance ToJSON ClusterStatsStore where
  toJSON store =
    case clusterStatsStoreOther store of
      Object o ->
        Object (mergeIgnoringNulls [k .= v] o)
      _ -> object [k .= v]
    where
      k = "size_in_bytes"
      v = clusterStatsStoreSizeInBytes store

-- | Decode a single @indices.versions@ entry. Accepts both the legacy
-- bare-string form (@\"7.17.25\"@) and the modern object form
-- (@{version, index_count, primary_shard_count, total_primary_bytes}@).
-- The full original value is preserved in 'clusterStatsIndexVersionOther'
-- for forward compatibility with extra keys ES may add later.
instance FromJSON ClusterStatsIndexVersion where
  parseJSON (String t) =
    pure $
      ClusterStatsIndexVersion
        { clusterStatsIndexVersionVersion = t,
          clusterStatsIndexVersionIndexCount = Nothing,
          clusterStatsIndexVersionPrimaryShardCount = Nothing,
          clusterStatsIndexVersionTotalPrimaryBytes = Nothing,
          clusterStatsIndexVersionOther = String t
        }
  parseJSON v@(Object o) =
    ClusterStatsIndexVersion
      <$> o .: "version"
      <*> o .:? "index_count"
      <*> o .:? "primary_shard_count"
      <*> o .:? "total_primary_bytes"
      <*> pure v
  parseJSON v = fail ("ClusterStatsIndexVersion: expected String or Object, got " <> show v)

instance ToJSON ClusterStatsIndexVersion where
  toJSON v =
    case clusterStatsIndexVersionOther v of
      Object o ->
        Object (mergeIgnoringNulls [k .= val] o)
      _ -> toJSON val
    where
      k = "version"
      val = clusterStatsIndexVersionVersion v

instance FromJSON ClusterStatsNodes where
  parseJSON = withObject "ClusterStatsNodes" $ \o ->
    ClusterStatsNodes
      <$> parseNodeCountOrDefault (o .:? "count")
      <*> o .:? "versions" .!= []
      <*> pure (Object o)

instance ToJSON ClusterStatsNodes where
  toJSON ns =
    case clusterStatsNodesOther ns of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "count" .= clusterStatsNodesCount ns,
          "versions" .= clusterStatsNodesVersions ns
        ]

-- | Parse the @nodes.count@ sub-object. @total@ is always present; every
-- other key (whatever the server reports — @data@, @master@, @ingest@,
-- @ml@, future ES roles, ...) is captured into a list of @(role, count)@
-- pairs in document order so unknown roles survive a round trip.
instance FromJSON ClusterStatsNodeCount where
  parseJSON = withObject "ClusterStatsNodeCount" $ \o -> do
    total <- o .:? "total" .!= 0
    let byRole =
          [ (K.toText k, n)
            | (k, v) <- KM.toList o,
              k /= "total",
              Just n <- [toInt v]
          ]
    pure $ ClusterStatsNodeCount total byRole
    where
      toInt (Number s) = Just (round s)
      toInt _ = Nothing

instance ToJSON ClusterStatsNodeCount where
  toJSON count =
    Object $
      KM.insert "total" (toJSON (clusterStatsNodeCountTotal count)) $
        kmFromRoleCounts (clusterStatsNodeCountByRole count)

-- ------------------------------------------------------------------ --
-- Internal helpers                                                    --
-- ------------------------------------------------------------------ --

-- | Decode an optional @indices.shards@ block, falling back to a zeroed
-- 'ClusterStatsShards' when the server omits the key (closed indices or
-- degraded cluster state). Mirrors the @parseOrDefault@ helper used by
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Indices.IndexStatMetrics'.
parseShardsOrDefault :: Parser (Maybe Value) -> Parser ClusterStatsShards
parseShardsOrDefault p = do
  mv <- p
  case mv of
    Just v@(Object _) -> parseJSON v
    _ -> pure defaultShards

-- | Decode an optional @nodes.count@ block, falling back to a zeroed
-- 'ClusterStatsNodeCount' when the server omits the key.
parseNodeCountOrDefault :: Parser (Maybe Value) -> Parser ClusterStatsNodeCount
parseNodeCountOrDefault p = do
  mv <- p
  case mv of
    Just v@(Object _) -> parseJSON v
    _ -> pure defaultNodeCount

-- | Build the role-keyed 'KM.KeyMap' for 'ToJSON ClusterStatsNodeCount'.
-- Keys are inserted in document order so round-tripping preserves the
-- server's original ordering.
kmFromRoleCounts :: [(Text, Int)] -> KM.KeyMap Value
kmFromRoleCounts = KM.fromList . fmap (\(role, n) -> (K.fromText role, toJSON n))

-- | Merge a list of @(key, value)@ pairs into a 'KM.KeyMap', dropping
-- any pair whose value is 'Null' (matching 'omitNulls' semantics). The
-- typed pairs take precedence over any stale duplicates already present
-- in the @Other@ blob captured at decode time, ensuring that round
-- trips overwrite the verbatim entries with the typed projections
-- rather than the other way around.
mergeIgnoringNulls :: [(Key, Value)] -> KM.KeyMap Value -> KM.KeyMap Value
mergeIgnoringNulls kvs o = KM.union (KM.fromList (filter notNull kvs)) o
  where
    notNull (_, Null) = False
    notNull _ = True

defaultNodeSummary :: ClusterStatsNodeSummary
defaultNodeSummary =
  ClusterStatsNodeSummary
    { clusterStatsNodeSummaryTotal = 0,
      clusterStatsNodeSummarySuccessful = 0,
      clusterStatsNodeSummaryFailed = 0
    }

defaultShards :: ClusterStatsShards
defaultShards =
  ClusterStatsShards
    { clusterStatsShardsTotal = 0,
      clusterStatsShardsPrimaries = 0,
      clusterStatsShardsReplication = Nothing,
      clusterStatsShardsOther = emptyObject
    }

defaultNodeCount :: ClusterStatsNodeCount
defaultNodeCount =
  ClusterStatsNodeCount
    { clusterStatsNodeCountTotal = 0,
      clusterStatsNodeCountByRole = []
    }

defaultIndices :: ClusterStatsIndices
defaultIndices =
  ClusterStatsIndices
    { clusterStatsIndicesCount = 0,
      clusterStatsIndicesShards = defaultShards,
      clusterStatsIndicesDocs = Nothing,
      clusterStatsIndicesStore = Nothing,
      clusterStatsIndicesVersions = [],
      clusterStatsIndicesOther = emptyObject
    }

defaultNodes :: ClusterStatsNodes
defaultNodes =
  ClusterStatsNodes
    { clusterStatsNodesCount = defaultNodeCount,
      clusterStatsNodesVersions = [],
      clusterStatsNodesOther = emptyObject
    }
