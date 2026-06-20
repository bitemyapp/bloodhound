{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.NeuralStats
  ( NeuralNodeId (..),
    NeuralStatName (..),
    NeuralStats (..),
  )
where

import qualified Data.Map.Strict as Map
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The @GET /_plugins/_neural\/stats@ endpoint
-- (<https://github.com/opensearch-project/neural-search>) returns a body with
-- up to three top-level sections, each individually optional and toggled by
-- the @include_info@, @include_all_nodes@ and @include_individual_nodes@
-- query parameters:
--
-- @
-- {
--   "info":      { ... cluster-wide info stats ... },
--   "all_nodes": { ... event/metric stats aggregated across nodes ... },
--   "nodes":     { "<22-char-node-id>": { ... same shape as all_nodes ... } }
-- }
-- @
--
-- The stat-name set is large (50+ entries as of OS 3.5) and explicitly
-- version-gated by the plugin (each stat carries the OpenSearch version that
-- introduced it). Modelling each stat as a typed Haskell record would lock
-- the client to one plugin version and require churn on every release, so
-- the section bodies are intentionally kept as aeson 'Value's — callers get
-- a typed envelope and navigate the dynamic stat body with the aeson
-- combinators they already use elsewhere.
--
-- The endpoint is disabled by default and returns HTTP 403 until the cluster
-- setting @plugins.neural_search.neural_stats_enabled@ is set to @true@.

-- | A node ID for the Neural Search plugin's
-- @\/_plugins\/_neural\/{nodeId}\/stats@ path segment. OpenSearch uses
-- 22-character opaque node IDs (the same identifiers returned by
-- @GET \/_nodes@); we wrap 'Text' so the value round-trips through JSON as a
-- bare string but is distinct from 'NodeName' \/ 'FullNodeId' at the type
-- level.
newtype NeuralNodeId = NeuralNodeId {unNeuralNodeId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | A stat name filter for the
-- @\/_plugins\/_neural\/stats\/{stat}@ path segment. Each value matches one
-- of the plugin's @StatName@ constants (case-insensitive); the full set
-- changes across OpenSearch releases, so this is intentionally a thin
-- 'Text' newtype rather than a closed enum.
newtype NeuralStatName = NeuralStatName {unNeuralStatName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | Response of @GET /_plugins/_neural/stats@. Each section is optional
-- because the request's @include_*@ query parameters control which sections
-- the server emits; absent sections decode as 'Nothing' rather than failing.
data NeuralStats = NeuralStats
  { neuralStatsInfo :: Maybe Value,
    neuralStatsAllNodes :: Maybe Value,
    neuralStatsNodes :: Maybe (Map.Map Text Value)
  }
  deriving stock (Eq, Show)

instance FromJSON NeuralStats where
  parseJSON = withObject "NeuralStats" $ \o -> do
    neuralStatsInfo <- o .:? "info"
    neuralStatsAllNodes <- o .:? "all_nodes"
    neuralStatsNodes <- o .:? "nodes"
    return NeuralStats {..}

instance ToJSON NeuralStats where
  toJSON NeuralStats {..} =
    omitNulls
      [ "info" .= neuralStatsInfo,
        "all_nodes" .= neuralStatsAllNodes,
        "nodes" .= neuralStatsNodes
      ]
