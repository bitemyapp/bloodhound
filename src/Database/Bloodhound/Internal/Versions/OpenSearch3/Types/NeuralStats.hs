{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.NeuralStats
  ( NeuralNodeId (..),
    NeuralStatName (..),
    NeuralStats (..),

    -- * URI parameters
    NeuralStatsOptions (..),
    defaultNeuralStatsOptions,
    neuralStatsOptionsParams,

    -- * Optics
    nsoIncludeInfoLens,
    nsoIncludeAllNodesLens,
    nsoIncludeIndividualNodesLens,
  )
where

import Data.Map.Strict qualified as Map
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
-- The endpoint is disabled by default and returns HTTP 403 (plain-text body
-- @Stats endpoint is disabled@) until the cluster setting
-- @plugins.neural_search.stats_enabled@ is set to @true@. The route and the
-- three-section wire shape are live-verified on OS 3.7.0 (bead
-- bloodhound-6py); the OpenSearch docs site does not document this endpoint.
-- A live response also prepends an @_nodes@ \/ @cluster_name@ envelope that
-- the 'NeuralStats' decoder ignores.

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

-- | URI parameters accepted by the Neural Search plugin Stats API
-- (@GET /_plugins/_neural\/[\/{nodeId}]\/stats[\/{stat}]@). Each field maps
-- 1:1 to one of the three documented @include_*@ query parameters that
-- toggle which top-level sections (@info@, @all_nodes@, @nodes@) the server
-- emits in the response.
--
-- The fields are tri-state: 'Nothing' (the default) omits the parameter so
-- the server applies its own defaults; 'Just' 'True' emits
-- @include_X=true@ and 'Just' 'False' emits @include_X=false@, letting the
-- caller explicitly request or suppress each section. See
-- <https://github.com/opensearch-project/neural-search> (RestNeuralStatsAction).
data NeuralStatsOptions = NeuralStatsOptions
  { -- | @include_info@ — toggles the cluster-wide @info@ section.
    nsoIncludeInfo :: Maybe Bool,
    -- | @include_all_nodes@ — toggles the aggregated @all_nodes@ section.
    nsoIncludeAllNodes :: Maybe Bool,
    -- | @include_individual_nodes@ — toggles the per-node @nodes@ map.
    nsoIncludeIndividualNodes :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'NeuralStatsOptions' with every parameter set to 'Nothing'. Produces no
-- query string, so a call made with this value is byte-identical to the
-- legacy 'Database.Bloodhound.OpenSearch3.Requests.getNeuralStats' wire
-- shape (no @include_*@ parameters).
defaultNeuralStatsOptions :: NeuralStatsOptions
defaultNeuralStatsOptions =
  NeuralStatsOptions
    { nsoIncludeInfo = Nothing,
      nsoIncludeAllNodes = Nothing,
      nsoIncludeIndividualNodes = Nothing
    }

nsoIncludeInfoLens :: Lens' NeuralStatsOptions (Maybe Bool)
nsoIncludeInfoLens = lens nsoIncludeInfo (\x y -> x {nsoIncludeInfo = y})

nsoIncludeAllNodesLens :: Lens' NeuralStatsOptions (Maybe Bool)
nsoIncludeAllNodesLens = lens nsoIncludeAllNodes (\x y -> x {nsoIncludeAllNodes = y})

nsoIncludeIndividualNodesLens :: Lens' NeuralStatsOptions (Maybe Bool)
nsoIncludeIndividualNodesLens =
  lens nsoIncludeIndividualNodes (\x y -> x {nsoIncludeIndividualNodes = y})

-- | Render a 'NeuralStatsOptions' as the query-string pairs accepted by the
-- Neural Search Stats API. 'Nothing' fields are omitted, so
-- 'defaultNeuralStatsOptions' produces an empty list. The order of the
-- returned list is stable but /unspecified/ — callers (including tests)
-- should treat it as a set and not pattern-match on the head. The
-- underlying 'withQueries' is order-insensitive.
neuralStatsOptionsParams :: NeuralStatsOptions -> [(Text, Maybe Text)]
neuralStatsOptionsParams NeuralStatsOptions {..} =
  catMaybes
    [ flag "include_info" nsoIncludeInfo,
      flag "include_all_nodes" nsoIncludeAllNodes,
      flag "include_individual_nodes" nsoIncludeIndividualNodes
    ]
  where
    flag k (Just b) = Just (k, Just (if b then "true" else "false"))
    flag _ Nothing = Nothing
