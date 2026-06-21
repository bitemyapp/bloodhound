{-# LANGUAGE DerivingStrategies #-}

module Database.Bloodhound.Internal.Versions.OpenSearch1.Types.SQLStats
  ( SQLPluginStats (..),
  )
where

import qualified Data.Map.Strict as Map
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The @GET /_plugins/_sql/stats@ endpoint (SQL plugin, see
-- <https://docs.opensearch.org/latest/sql-and-ppl/sql-and-ppl-api/index/>)
-- returns a JSON object whose keys are metric names (@request_total@,
-- @request_count@, @default_cursor_request_total@,
-- @default_cursor_request_count@, @failed_request_count_syserr@,
-- @failed_request_count_cuserr@, @failed_request_count_cb@,
-- @circuit_breaker@) and whose values are integers. The endpoint is
-- node-level only (the plugin explicitly documents that cluster-level
-- stats are not implemented), so unlike 'MLStats' there is no @nodes@
-- sub-key and no cluster-level envelope — the body is one flat object
-- describing the node you hit.
--
-- The metric-name set is large and grows across OpenSearch releases
-- (eight keys on 1.x; @ppl_*@, @datasource_*@, @async_query_*@, @emr_*@
-- and @streaming_*@ keys land in later versions). Modelling the body as
-- a typed record would lock the client to one plugin version and
-- require churn on every release, so the body is kept as a flat
-- 'Map.Map Text Value' — callers get a typed envelope and navigate to
-- any individual metric with the aeson combinators they already use
-- elsewhere (e.g. @'Map.lookup' \"request_total\"@ followed by
-- @'fromJSON'@ into a 'Integer'). Every value the plugin emits today is
-- a JSON integer, but 'Value' is preferred over 'Integer' for forward
-- compatibility: if the plugin ever introduces a non-integer metric
-- (a string state, a floating-point ratio), the decoder does not need
-- to change.

-- | Response of @GET /_plugins/_sql/stats@. The body is a flat JSON
-- object mapping metric names to integer values; see the module docs
-- for why the entries are kept as aeson 'Value's rather than modelled
-- per-metric. The 'Map.Map' round-trips a flat JSON object via its
-- aeson instances, so no custom 'ToJSON' \/ 'FromJSON' is needed. To
-- read an individual metric, decode the value with aeson, e.g.:
--
-- @
-- case 'Map.lookup' \"request_total\" (sqlPluginStatsEntries stats) of
--   'Just' ('Number' n) -> ... n is a 'Scientific' ...
--   _                   -> 'Nothing'
-- @
newtype SQLPluginStats = SQLPluginStats
  { sqlPluginStatsEntries :: Map.Map Text Value
  }
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)
