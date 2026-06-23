{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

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
-- @
-- {
--   "<cluster-level-stat>": <scalar>,
--   ...,
--   "nodes": { "<22-char-node-id>": { "<stat-name>": <number>, ... } }
-- }
-- @
--
-- The @GET /_plugins/_knn/stats@ endpoint
-- (<https://docs.opensearch.org/docs/latest/vector-search/api/knn/#stats>)
-- returns both cluster-level statistics (a single value for the entire
-- cluster, e.g. @total_load_time@, @hit_count@, @circuit_breaker_triggered@)
-- and node-level statistics (a single value per node, nested under the
-- literal @nodes@ key keyed by opaque node ID). The same stat name can
-- appear either as a cluster-level top-level key or nested under a
-- per-node entry, and the stat-name set is large and version-gated by the
-- plugin — each stat carries the OpenSearch version that introduced it.
-- Modelling every stat as a typed Haskell record field would lock the
-- client to one plugin version and require churn on every release, so the
-- body is kept as a flat 'Map.Map Text Value' — callers get a typed
-- envelope and navigate to the per-node map (via @'Map.lookup' \"nodes\"@)
-- or to any individual cluster stat with the aeson combinators they
-- already use elsewhere (same shape as
-- 'Database.Bloodhound.OpenSearch3.Types.MLStats').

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

-- | Response of @GET /_plugins/_knn/stats@. The body is a JSON object whose
-- top-level keys are either cluster-level stat names (mapping to scalars) or
-- the literal key @nodes@ (mapping to a per-node map keyed by opaque node
-- ID); see the module docs for why the entries are kept as aeson 'Value's
-- rather than modelled per-stat. The 'Map.Map' round-trips a flat JSON
-- object via its aeson instances, so no custom 'ToJSON' \/ 'FromJSON' is
-- needed. To reach per-node stats, decode the @nodes@ value, e.g.:
--
-- @
-- case 'Map.lookup' \"nodes\" (knnStatsEntries stats) of
--   'Just' ('Object' m) -> ... navigate m with aeson KeyMap combinators ...
--   _                   -> 'Nothing'
-- @
newtype KnnStats = KnnStats {knnStatsEntries :: Map.Map Text Value}
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)
