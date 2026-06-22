{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Reroute
  ( -- * Reroute commands
    RerouteCommand (..),

    -- * Reroute options
    RerouteOptions (..),
    defaultRerouteOptions,
    rerouteOptionsParams,

    -- * Reroute response
    RerouteResponse (..),

    -- * Optics
    roDryRunLens,
    roExplainLens,
    roMetricLens,
    roMasterTimeoutLens,
    roTimeoutLens,
    rrAcknowledgedLens,
    rrStateLens,
    rrExplanationsLens,
    rrOtherLens,
  )
where

import Data.Aeson
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName,
    ShardId (..),
    unIndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
  ( NodeName (..),
    nodeName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( TimeUnits,
    timeUnitsSuffix,
  )

-- | A single command carried in the @commands@ array of a
-- @POST /_cluster/reroute@ request body. Each variant renders on the
-- wire as a single-key object @{ \<type\> : { \<params\> } }@, matching
-- the Elasticsearch\/OpenSearch reroute schema.
--
-- The five enumerated constructors cover every command ES\/OS
-- document; commands introduced by future versions can be sent verbatim
-- via 'RerouteCmdOther' (which holds the whole single-key object
-- unchanged).
--
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-reroute.html>)
data RerouteCommand
  = -- | @move@ — manually move a started shard between nodes.
    RerouteMove
      { rmIndex :: IndexName,
        rmShard :: ShardId,
        rmFromNode :: NodeName,
        rmToNode :: NodeName
      }
  | -- | @cancel@ — cancel an in-progress shard relocation or recovery.
    -- 'rcAllowPrimary' maps to @allow_primary@; 'Nothing' omits the key.
    RerouteCancel
      { rcIndex :: IndexName,
        rcShard :: ShardId,
        rcNode :: NodeName,
        rcAllowPrimary :: Maybe Bool
      }
  | -- | @allocate_replica@ — allocate an unassigned replica shard to a
    -- node.
    RerouteAllocateReplica
      { rarIndex :: IndexName,
        rarShard :: ShardId,
        rarNode :: NodeName
      }
  | -- | @allocate_stale_primary@ — allocate a primary shard using stale
    -- data. @accept_data_loss@ is mandatory on the wire.
    RerouteAllocateStalePrimary
      { raspIndex :: IndexName,
        raspShard :: ShardId,
        raspNode :: NodeName,
        raspAcceptDataLoss :: Bool
      }
  | -- | @allocate_empty_primary@ — allocate an empty primary shard with
    -- no data. @accept_data_loss@ is mandatory on the wire.
    RerouteAllocateEmptyPrimary
      { raepIndex :: IndexName,
        raepShard :: ShardId,
        raepNode :: NodeName,
        raepAcceptDataLoss :: Bool
      }
  | -- | An unrecognised command, sent verbatim. The 'Value' should be
    -- the whole single-key command object (e.g.
    -- @{"allocate\":{...}}@). Kept for forward compatibility with
    -- commands the typed constructors above do not model.
    RerouteCmdOther Value
  deriving stock (Eq, Show)

instance ToJSON RerouteCommand where
  toJSON = \case
    RerouteMove {..} ->
      wrapped "move" $
        [ "index" .= unIndexName rmIndex,
          "shard" .= shardId rmShard,
          "from_node" .= nodeName rmFromNode,
          "to_node" .= nodeName rmToNode
        ]
    RerouteCancel {..} ->
      wrapped "cancel" $
        [ "index" .= unIndexName rcIndex,
          "shard" .= shardId rcShard,
          "node" .= nodeName rcNode
        ]
          ++ maybe [] (pure . ("allow_primary" .=)) rcAllowPrimary
    RerouteAllocateReplica {..} ->
      wrapped "allocate_replica" $
        [ "index" .= unIndexName rarIndex,
          "shard" .= shardId rarShard,
          "node" .= nodeName rarNode
        ]
    RerouteAllocateStalePrimary {..} ->
      wrapped "allocate_stale_primary" $
        [ "index" .= unIndexName raspIndex,
          "shard" .= shardId raspShard,
          "node" .= nodeName raspNode,
          "accept_data_loss" .= raspAcceptDataLoss
        ]
    RerouteAllocateEmptyPrimary {..} ->
      wrapped "allocate_empty_primary" $
        [ "index" .= unIndexName raepIndex,
          "shard" .= shardId raepShard,
          "node" .= nodeName raepNode,
          "accept_data_loss" .= raepAcceptDataLoss
        ]
    RerouteCmdOther v -> v
    where
      -- Wrap a parameter list as @{ <type> : { <params> } }@. The typed
      -- constructors never emit a 'Null' (Maybe fields are appended only
      -- when 'Just'), so a plain 'object' suffices.
      wrapped :: Key -> [Pair] -> Value
      wrapped typeKey params = object [typeKey .= object params]

-- | URI parameters accepted by @POST /_cluster/reroute@. Every field is
-- optional so 'defaultRerouteOptions' renders to no query string at all
-- — byte-for-byte identical to a parameterless call.
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ClusterSettings.ClusterSettingsUpdateOptions'
-- and the cat options, the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias).
data RerouteOptions = RerouteOptions
  { -- | Simulate the reroute without applying it. When @Just True@ the
    -- response carries the resulting cluster state in 'rrState'.
    roDryRun :: Maybe Bool,
    -- | Return an explanation of the reroute decisions (implies
    -- @dry_run@). Populates 'rrExplanations' (and 'rrState').
    roExplain :: Maybe Bool,
    -- | Limit the returned cluster @state@ to the given metrics (the
    -- @metric@ parameter, e.g. @["blocks"]@). Only meaningful with
    -- @dry_run\@/explain@.
    roMetric :: Maybe (NonEmpty Text),
    -- | Master-node timeout, rendered via 'timeUnitsSuffix'.
    roMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Overall operation timeout, rendered via 'timeUnitsSuffix'.
    roTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'RerouteOptions' with every parameter set to 'Nothing'. Produces no
-- query string, so @'rerouteClusterWith' 'defaultRerouteOptions'@ emits a
-- request identical (modulo the richer response decoder) to
-- 'rerouteCluster'.
defaultRerouteOptions :: RerouteOptions
defaultRerouteOptions =
  RerouteOptions
    { roDryRun = Nothing,
      roExplain = Nothing,
      roMetric = Nothing,
      roMasterTimeout = Nothing,
      roTimeout = Nothing
    }

roDryRunLens :: Lens' RerouteOptions (Maybe Bool)
roDryRunLens = lens roDryRun (\x y -> x {roDryRun = y})

roExplainLens :: Lens' RerouteOptions (Maybe Bool)
roExplainLens = lens roExplain (\x y -> x {roExplain = y})

roMetricLens :: Lens' RerouteOptions (Maybe (NonEmpty Text))
roMetricLens = lens roMetric (\x y -> x {roMetric = y})

roMasterTimeoutLens :: Lens' RerouteOptions (Maybe (TimeUnits, Word32))
roMasterTimeoutLens = lens roMasterTimeout (\x y -> x {roMasterTimeout = y})

roTimeoutLens :: Lens' RerouteOptions (Maybe (TimeUnits, Word32))
roTimeoutLens = lens roTimeout (\x y -> x {roTimeout = y})

-- | Render 'RerouteOptions' as a list of @(key, value)@ pairs suitable
-- for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultRerouteOptions' produces an empty list (and therefore no
-- query string).
rerouteOptionsParams :: RerouteOptions -> [(Text, Maybe Text)]
rerouteOptionsParams opts =
  catMaybes
    [ ("dry_run",) . Just . boolQP <$> roDryRun opts,
      ("explain",) . Just . boolQP <$> roExplain opts,
      ("metric",) . Just . T.intercalate "," . NE.toList <$> roMetric opts,
      ("master_timeout",) . Just . renderDuration <$> roMasterTimeout opts,
      ("timeout",) . Just . renderDuration <$> roTimeout opts
    ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u

-- | Response of @POST /_cluster/reroute@. The 'rrAcknowledged' field is
-- always present. 'rrState' is populated only when the request carried
-- @dry_run\@true@ (or @explain\@true@); 'rrExplanations' is populated
-- only with @explain\@true@.
--
-- 'rrState' is kept as an opaque 'Value' rather than a typed
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ClusterState.ClusterState':
-- the cluster-state object embedded in a reroute response is /not/ the
-- same shape as @GET /_cluster/state@ (it omits @cluster_name@ and adds
-- @routing_nodes@ \/ @security_tokens@), so the typed view would not
-- round-trip. Callers can navigate the verbatim blob directly or feed
-- the relevant sub-object to a dedicated decoder. This mirrors the
-- shallow-\@Value@ approach used by
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Cluster.AllocationExplanation'.
--
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-reroute.html>)
data RerouteResponse = RerouteResponse
  { rrAcknowledged :: Bool,
    rrState :: Maybe Value,
    rrExplanations :: Maybe [Value],
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'pendingTaskOther' / 'aeOther'.
    rrOther :: Value
  }
  deriving stock (Eq, Show)

rrAcknowledgedLens :: Lens' RerouteResponse Bool
rrAcknowledgedLens = lens rrAcknowledged (\x y -> x {rrAcknowledged = y})

rrStateLens :: Lens' RerouteResponse (Maybe Value)
rrStateLens = lens rrState (\x y -> x {rrState = y})

rrExplanationsLens :: Lens' RerouteResponse (Maybe [Value])
rrExplanationsLens = lens rrExplanations (\x y -> x {rrExplanations = y})

rrOtherLens :: Lens' RerouteResponse Value
rrOtherLens = lens rrOther (\x y -> x {rrOther = y})

instance FromJSON RerouteResponse where
  parseJSON = withObject "RerouteResponse" $ \o ->
    RerouteResponse
      <$> o .: "acknowledged"
      <*> o .:? "state"
      <*> o .:? "explanations"
      <*> pure (Object o)
