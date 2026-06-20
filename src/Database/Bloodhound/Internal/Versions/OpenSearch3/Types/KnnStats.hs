{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.KnnStats
  ( KnnNodeId (..),
    KnnStatName (..),
    KnnStats (..),
  )
where

import qualified Data.Map.Strict as Map
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The @GET /_plugins/_knn/stats@ endpoint
-- (<https://docs.opensearch.org/latest/search-plugins/knn/api/#stats>) returns
-- a single top-level section:
--
-- @
-- {
--   "nodes": { "<22-char-node-id>": { "<stat-name>": <number>, ... } }
-- }
-- @
--
-- Each per-node value is a flat object of k-NN plugin counters
-- (@hit_count@, @miss_count@, @knn_query_cache_size@, @knn_query_cache_eviction_count@, ...).
-- The stat-name set is large and version-gated by the plugin — each stat
-- carries the OpenSearch version that introduced it. Modelling every stat as a
-- typed Haskell record field would lock the client to one plugin version and
-- require churn on every release, so the per-node bodies are intentionally
-- kept as aeson 'Value's — callers get a typed envelope and navigate the
-- dynamic stat body with the aeson combinators they already use elsewhere
-- (same shape as 'Database.Bloodhound.OpenSearch3.Types.NeuralStats').

-- | A node ID for the k-NN plugin's
-- @\/_plugins\/_knn\/{nodeId}\/stats@ path segment. OpenSearch uses
-- 22-character opaque node IDs (the same identifiers returned by
-- @GET \/_nodes@); we wrap 'Text' so the value round-trips through JSON as a
-- bare string but is distinct from 'NodeName' \/ 'FullNodeId' \/ 'NeuralNodeId'
-- at the type level.
newtype KnnNodeId = KnnNodeId {unKnnNodeId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | A stat name filter for the
-- @\/_plugins\/_knn\/stats\/{stat}@ path segment. Each value matches one of
-- the plugin's documented @StatName@ constants (@hit_count@, @miss_count@,
-- @knn_query_cache_size@, ...); the full set changes across OpenSearch
-- releases, so this is intentionally a thin 'Text' newtype rather than a
-- closed enum.
newtype KnnStatName = KnnStatName {unKnnStatName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | Response of @GET /_plugins/_knn/stats@. The @nodes@ field is 'Maybe'
-- because an absent @nodes@ key round-trips as 'Nothing' rather than failing
-- (a server returning @{}@ decodes cleanly; a server returning an explicit
-- empty @{"nodes":{}}@ decodes as @'Just' 'Map.empty'@).
data KnnStats = KnnStats
  { knnStatsNodes :: Maybe (Map.Map Text Value)
  }
  deriving stock (Eq, Show)

instance FromJSON KnnStats where
  parseJSON = withObject "KnnStats" $ \o -> do
    knnStatsNodes <- o .:? "nodes"
    return KnnStats {..}

instance ToJSON KnnStats where
  toJSON KnnStats {..} =
    omitNulls
      [ "nodes" .= knnStatsNodes
      ]
