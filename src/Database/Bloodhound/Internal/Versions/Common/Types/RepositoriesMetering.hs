{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.RepositoriesMetering
-- Description : Types for the Elasticsearch X-Pack repositories metering API
--
-- Defines the response shape for the ES X-Pack repositories metering
-- endpoints (under @\/_nodes\/_repositories_metering@). Repositories
-- metering tracks the throttled throughput of snapshot repository
-- operations (creation and deletion) on each node, surfaced as a
-- per-repository rate-limit report. It is a backing observability hook
-- for searchable snapshots and the snapshot lifecycle's cloud-backed
-- repositories.
--
-- * @GET /_nodes/_repositories_metering@ — 'RepositoriesMeteringResponse'
--   (cluster-wide); @GET /_nodes\/{selection}\/_repositories_metering@
--   scopes to a node selection.
-- * @DELETE /_nodes/_repositories_metering@ — 'Acknowledged'; resets the
--   metering counters (same node-scoping variant).
--
-- Repositories metering ships in Elasticsearch 7.x\/8.x\/9.x and lives
-- behind the (free, basic) X-Pack license; ES7\/ES8\/ES9 share the same
-- wire surface, which is why these types live in the Common layer
-- alongside SLM\/DiskUsage. OpenSearch does not implement this API, so
-- calls against an OpenSearch cluster will fail at runtime — the types
-- are still hosted under @Common@ to match the project's SLM\/DiskUsage
-- precedent.
--
-- The per-repository payload is modelled with the documented typed
-- fields plus an @rmiExtras@ 'KeyMap' catch-all so unknown sibling
-- fields survive a @encode . decode@ round-trip (the same strategy used
-- by "Database.Bloodhound.Internal.Versions.Common.Types.Enrich" and the
-- SMSnapshotConfig precedent).
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/repository-metering-api.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.RepositoriesMetering
  ( -- * Response types
    RepositoriesMeteringResponse (..),
    NodeRepositoriesMetering (..),
    RepositoryMeteringInfo (..),
    RepositoriesMeteringNodesSummary (..),

    -- * Optics
    rmrNodesSummaryLens,
    rmrClusterNameLens,
    rmrNodesLens,
    nrmRepositoriesLens,
    rmiCloudProviderLens,
    rmiRepoTypeLens,
    rmiRepoEndpointLens,
    rmiRepoBucketLens,
    rmiRepoBasePathLens,
    rmiCreationCurrentRateLimitLens,
    rmiDeletionCurrentRateLimitLens,
    rmiCreationTotalCountLens,
    rmiDeletionTotalCountLens,
    rmiExtrasLens,
    rmnsTotalLens,
    rmnsSuccessfulLens,
    rmnsFailedLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens, omitNulls)

-- | Top-level response of @GET /_nodes\/_repositories_metering@. Carries
-- the canonical @_nodes@ summary, the cluster name, and a @nodes@ map
-- keyed by node id whose values are 'NodeRepositoriesMetering'. The
-- shape mirrors the async-search stats envelope (and every other
-- @\/_nodes\/...@ stats endpoint): the per-node entries are nested under
-- a top-level @nodes@ key, distinct from the index-as-top-level-key
-- shape used by @\/{target}/_disk_usage@.
data RepositoriesMeteringResponse = RepositoriesMeteringResponse
  { -- | @_nodes@ — the total\/successful\/failed node counts touched
    -- while building the reply. Absent in some degenerate responses, so
    -- 'Maybe'.
    rmrNodesSummary :: Maybe RepositoriesMeteringNodesSummary,
    -- | @cluster_name@ — the cluster name. 'Maybe' for forward-compat.
    rmrClusterName :: Maybe Text,
    -- | @nodes@ — per-node metering, keyed by node id.
    rmrNodes :: KeyMap NodeRepositoriesMetering
  }
  deriving stock (Eq, Show)

instance FromJSON RepositoriesMeteringResponse where
  parseJSON = withObject "RepositoriesMeteringResponse" $ \o -> do
    nodesSummary <- o .:? "_nodes"
    clusterName <- o .:? "cluster_name"
    rawNodes <- o .:? "nodes" .!= mempty
    parsedNodes <- traverse parseJSON rawNodes
    pure
      RepositoriesMeteringResponse
        { rmrNodesSummary = nodesSummary,
          rmrClusterName = clusterName,
          rmrNodes = parsedNodes
        }

instance ToJSON RepositoriesMeteringResponse where
  toJSON RepositoriesMeteringResponse {..} =
    omitNulls
      [ "_nodes" .= rmrNodesSummary,
        "cluster_name" .= rmrClusterName,
        "nodes" .= toJSON rmrNodes
      ]

-- | The per-node payload: a single @repository_metering@ object whose
-- keys are repository metering keys (a synthesised identifier for the
-- metered repository) and whose values are 'RepositoryMeteringInfo'.
data NodeRepositoriesMetering = NodeRepositoriesMetering
  { -- | @repository_metering@ — the per-repository metering map, keyed
    -- by the repository metering key. A node with no metered
    -- repositories reports an empty object.
    nrmRepositories :: KeyMap RepositoryMeteringInfo
  }
  deriving stock (Eq, Show)

instance FromJSON NodeRepositoriesMetering where
  parseJSON = withObject "NodeRepositoriesMetering" $ \o -> do
    repos <- o .:? "repository_metering" .!= mempty
    parsed <- traverse parseJSON repos
    pure $ NodeRepositoriesMetering parsed

instance ToJSON NodeRepositoriesMetering where
  toJSON NodeRepositoriesMetering {..} =
    omitNulls ["repository_metering" .= toJSON nrmRepositories]

-- | The metering report for a single repository. The stable
-- cloud-repository descriptor fields are typed; the creation\/deletion
-- rate limits are carried as opaque 'Value's because their inner shape
-- (@{type, value}@, e.g. @{"type":"bytes_per_second","value":...}@) is
-- not stable across ES versions, and unknown sibling fields are
-- preserved in 'rmiExtras' so the structure round-trips through
-- @encode . decode@.
data RepositoryMeteringInfo = RepositoryMeteringInfo
  { -- | @cloud_provider@ — the cloud provider backing the repository
    -- (@aws@, @gcp@, @azure@).
    rmiCloudProvider :: Maybe Text,
    -- | @repo_type@ — the repository type (@s3@, @gcs@, @azure@).
    rmiRepoType :: Maybe Text,
    -- | @repo_endpoint@ — the cloud storage endpoint URL.
    rmiRepoEndpoint :: Maybe Text,
    -- | @repo_bucket@ — the cloud storage bucket (or container).
    rmiRepoBucket :: Maybe Text,
    -- | @repo_base_path@ — the repository's base path within the bucket.
    rmiRepoBasePath :: Maybe Text,
    -- | @creation_current_rate_limit@ — the throttled creation
    -- throughput as an opaque object (@{type, value}@).
    rmiCreationCurrentRateLimit :: Maybe Value,
    -- | @deletion_current_rate_limit@ — the throttled deletion
    -- throughput as an opaque object (@{type, value}@).
    rmiDeletionCurrentRateLimit :: Maybe Value,
    -- | @creation_total_count@ — cumulative snapshot-creation requests
    -- metered against this repository on this node.
    rmiCreationTotalCount :: Maybe Integer,
    -- | @deletion_total_count@ — cumulative snapshot-deletion requests
    -- metered against this repository on this node.
    rmiDeletionTotalCount :: Maybe Integer,
    -- | Catch-all for every other sibling field ES adds in future so
    -- decode is forward-compatible and @encode . decode@ round-trips.
    rmiExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- Known keys inside the per-repository object — used to split the
-- decoded 'Object' into the typed fields and the @rmiExtras@ catch-all.
repoInfoKnownKeys :: [Key]
repoInfoKnownKeys =
  [ "cloud_provider",
    "repo_type",
    "repo_endpoint",
    "repo_bucket",
    "repo_base_path",
    "creation_current_rate_limit",
    "deletion_current_rate_limit",
    "creation_total_count",
    "deletion_total_count"
  ]

instance FromJSON RepositoryMeteringInfo where
  parseJSON = withObject "RepositoryMeteringInfo" $ \o -> do
    cloudProvider <- o .:? "cloud_provider"
    repoType <- o .:? "repo_type"
    repoEndpoint <- o .:? "repo_endpoint"
    repoBucket <- o .:? "repo_bucket"
    repoBasePath <- o .:? "repo_base_path"
    creationRateLimit <- o .:? "creation_current_rate_limit"
    deletionRateLimit <- o .:? "deletion_current_rate_limit"
    creationTotalCount <- o .:? "creation_total_count"
    deletionTotalCount <- o .:? "deletion_total_count"
    let extras =
          KM.fromList $
            filter ((`notElem` repoInfoKnownKeys) . fst) $
              KM.toList o
    pure
      RepositoryMeteringInfo
        { rmiCloudProvider = cloudProvider,
          rmiRepoType = repoType,
          rmiRepoEndpoint = repoEndpoint,
          rmiRepoBucket = repoBucket,
          rmiRepoBasePath = repoBasePath,
          rmiCreationCurrentRateLimit = creationRateLimit,
          rmiDeletionCurrentRateLimit = deletionRateLimit,
          rmiCreationTotalCount = creationTotalCount,
          rmiDeletionTotalCount = deletionTotalCount,
          rmiExtras = extras
        }

instance ToJSON RepositoryMeteringInfo where
  toJSON RepositoryMeteringInfo {..} =
    -- 'object' (not 'omitNulls') so the @rmiExtras@ catch-all survives a
    -- round-trip even when it carries a @null@ or empty-array value — the
    -- documented forward-compat guarantee. The known fields are
    -- pre-filtered by 'catMaybes' (stripping 'Nothing's), so they never
    -- contribute a 'Null' here, and the extras have already had the
    -- known keys stripped on decode.
    object $
      catMaybes
        [ ("cloud_provider" .=) <$> rmiCloudProvider,
          ("repo_type" .=) <$> rmiRepoType,
          ("repo_endpoint" .=) <$> rmiRepoEndpoint,
          ("repo_bucket" .=) <$> rmiRepoBucket,
          ("repo_base_path" .=) <$> rmiRepoBasePath,
          ("creation_current_rate_limit" .=) <$> rmiCreationCurrentRateLimit,
          ("deletion_current_rate_limit" .=) <$> rmiDeletionCurrentRateLimit,
          ("creation_total_count" .=) <$> rmiCreationTotalCount,
          ("deletion_total_count" .=) <$> rmiDeletionTotalCount
        ]
        <> [toPair kv | kv <- KM.toList rmiExtras]
    where
      toPair (k, v) = k .= v

-- | The @_nodes@ sub-object carried by every cluster-level ES response:
-- the total / successful / failed node counts that the server touched
-- while building the reply. Matches the
-- 'Database.Bloodhound.Internal.Versions.Common.Types.AsyncSearch.AsyncSearchStatsNodes'
-- and
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ClusterStats.ClusterStatsNodeSummary'
-- shapes; a dedicated type is defined here (per the project's per-module
-- precedent) so the module is self-contained.
data RepositoriesMeteringNodesSummary = RepositoriesMeteringNodesSummary
  { rmnsTotal :: Int,
    rmnsSuccessful :: Int,
    rmnsFailed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON RepositoriesMeteringNodesSummary where
  parseJSON = withObject "RepositoriesMeteringNodesSummary" $ \o ->
    RepositoriesMeteringNodesSummary
      <$> o .:? "total" .!= 0
      <*> o .:? "successful" .!= 0
      <*> o .:? "failed" .!= 0

instance ToJSON RepositoriesMeteringNodesSummary where
  toJSON RepositoriesMeteringNodesSummary {..} =
    object
      [ "total" .= rmnsTotal,
        "successful" .= rmnsSuccessful,
        "failed" .= rmnsFailed
      ]

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

rmrNodesSummaryLens ::
  Lens' RepositoriesMeteringResponse (Maybe RepositoriesMeteringNodesSummary)
rmrNodesSummaryLens =
  lens rmrNodesSummary (\x y -> x {rmrNodesSummary = y})

rmrClusterNameLens :: Lens' RepositoriesMeteringResponse (Maybe Text)
rmrClusterNameLens =
  lens rmrClusterName (\x y -> x {rmrClusterName = y})

rmrNodesLens ::
  Lens' RepositoriesMeteringResponse (KeyMap NodeRepositoriesMetering)
rmrNodesLens =
  lens rmrNodes (\x y -> x {rmrNodes = y})

nrmRepositoriesLens ::
  Lens' NodeRepositoriesMetering (KeyMap RepositoryMeteringInfo)
nrmRepositoriesLens =
  lens nrmRepositories (\x y -> x {nrmRepositories = y})

rmiCloudProviderLens :: Lens' RepositoryMeteringInfo (Maybe Text)
rmiCloudProviderLens =
  lens rmiCloudProvider (\x y -> x {rmiCloudProvider = y})

rmiRepoTypeLens :: Lens' RepositoryMeteringInfo (Maybe Text)
rmiRepoTypeLens =
  lens rmiRepoType (\x y -> x {rmiRepoType = y})

rmiRepoEndpointLens :: Lens' RepositoryMeteringInfo (Maybe Text)
rmiRepoEndpointLens =
  lens rmiRepoEndpoint (\x y -> x {rmiRepoEndpoint = y})

rmiRepoBucketLens :: Lens' RepositoryMeteringInfo (Maybe Text)
rmiRepoBucketLens =
  lens rmiRepoBucket (\x y -> x {rmiRepoBucket = y})

rmiRepoBasePathLens :: Lens' RepositoryMeteringInfo (Maybe Text)
rmiRepoBasePathLens =
  lens rmiRepoBasePath (\x y -> x {rmiRepoBasePath = y})

rmiCreationCurrentRateLimitLens ::
  Lens' RepositoryMeteringInfo (Maybe Value)
rmiCreationCurrentRateLimitLens =
  lens rmiCreationCurrentRateLimit (\x y -> x {rmiCreationCurrentRateLimit = y})

rmiDeletionCurrentRateLimitLens ::
  Lens' RepositoryMeteringInfo (Maybe Value)
rmiDeletionCurrentRateLimitLens =
  lens rmiDeletionCurrentRateLimit (\x y -> x {rmiDeletionCurrentRateLimit = y})

rmiCreationTotalCountLens :: Lens' RepositoryMeteringInfo (Maybe Integer)
rmiCreationTotalCountLens =
  lens rmiCreationTotalCount (\x y -> x {rmiCreationTotalCount = y})

rmiDeletionTotalCountLens :: Lens' RepositoryMeteringInfo (Maybe Integer)
rmiDeletionTotalCountLens =
  lens rmiDeletionTotalCount (\x y -> x {rmiDeletionTotalCount = y})

rmiExtrasLens :: Lens' RepositoryMeteringInfo (KeyMap Value)
rmiExtrasLens =
  lens rmiExtras (\x y -> x {rmiExtras = y})

rmnsTotalLens :: Lens' RepositoriesMeteringNodesSummary Int
rmnsTotalLens =
  lens rmnsTotal (\x y -> x {rmnsTotal = y})

rmnsSuccessfulLens :: Lens' RepositoriesMeteringNodesSummary Int
rmnsSuccessfulLens =
  lens rmnsSuccessful (\x y -> x {rmnsSuccessful = y})

rmnsFailedLens :: Lens' RepositoriesMeteringNodesSummary Int
rmnsFailedLens =
  lens rmnsFailed (\x y -> x {rmnsFailed = y})
