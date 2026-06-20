{-# LANGUAGE DerivingStrategies #-}

module Database.Bloodhound.Internal.Versions.OpenSearch1.Types.MLStats
  ( MLNodeId (..),
    MLStatName (..),
    MLStats (..),
  )
where

import qualified Data.Map.Strict as Map
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The @GET /_plugins/_ml\/stats@ endpoint (ML Commons plugin, see
-- <https://docs.opensearch.org/latest/ml-commons-plugin/api/stats/>) returns
-- a JSON object whose top-level keys are either cluster-level stat names
-- (mapping to scalars, e.g. @ml_model_count@, @ml_connector_count@,
-- @ml_model_index_status@) or the literal key @nodes@, whose value is a
-- per-node map keyed by opaque node ID. The stat-name set is large and
-- explicitly version-gated by the plugin (each stat carries the OpenSearch
-- version that introduced it), and the cluster-level stat keys are not
-- syntactically distinguishable from the @nodes@ key (both are bare JSON
-- object keys). Modelling the body as a typed record would lock the client
-- to one plugin version and require churn on every release, so the body is
-- kept as a flat 'Map.Map Text Value' — callers get a typed envelope and
-- navigate to the per-node map (via @'Map.lookup' \"nodes\"@) or to any
-- individual cluster stat with the aeson combinators they already use
-- elsewhere.
--
-- Unlike the Neural Search plugin's @\/_plugins\/_neural\/stats@ endpoint,
-- this endpoint is always available whenever the ML Commons plugin is
-- installed; no cluster setting needs to be enabled.

-- | A node ID for the ML Commons plugin's
-- @\/_plugins\/_ml\/{nodeId}\/stats@ path segment. OpenSearch uses
-- 22-character opaque node IDs (the same identifiers returned by
-- @GET \/_nodes@); we wrap 'Text' so the value round-trips through JSON as a
-- bare string but is distinct from 'NodeName' \/ 'FullNodeId' /
-- 'NeuralNodeId' at the type level.
newtype MLNodeId = MLNodeId {unMLNodeId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | A stat name filter for the
-- @\/_plugins\/_ml\/stats\/{stat}@ path segment. Each value matches one of
-- the plugin's stat-name constants (case-insensitive on the server); the
-- full set changes across OpenSearch releases, so this is intentionally a
-- thin 'Text' newtype rather than a closed enum. Representative values
-- include @ml_executing_task_count@, @ml_request_count@, @ml_failure_count@,
-- @ml_jvm_heap_usage@, @ml_deployed_model_count@,
-- @ml_circuit_breaker_trigger_count@ (node-level), and @ml_model_count@,
-- @ml_connector_count@, @ml_model_index_status@ (cluster-level).
newtype MLStatName = MLStatName {unMLStatName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | Response of @GET /_plugins/_ml/stats@. The body is a JSON object whose
-- top-level keys are either cluster-level stat names (mapping to scalars) or
-- the literal key @nodes@ (mapping to a per-node map keyed by opaque node
-- ID); see the module docs for why the entries are kept as aeson 'Value's
-- rather than modelled per-stat. The 'Map.Map' round-trips a flat JSON
-- object via its aeson instances, so no custom 'ToJSON' \/ 'FromJSON' is
-- needed. To reach per-node stats, decode the @nodes@ value, e.g.:
--
-- @
-- case 'Map.lookup' \"nodes\" (mlStatsEntries stats) of
--   'Just' ('Object' m) -> ... navigate m with aeson KeyMap combinators ...
--   _                   -> 'Nothing'
-- @
newtype MLStats = MLStats {mlStatsEntries :: Map.Map Text Value}
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)
