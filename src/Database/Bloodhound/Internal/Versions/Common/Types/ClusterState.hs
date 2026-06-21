{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.Common.Types.ClusterState
  ( ClusterState (..),
    ClusterStateNode (..),
    ClusterStateMetadata (..),
    ClusterStateRoutingTable (..),

    -- * @GET /_cluster/state@ options
    ClusterStateMetric (..),
    renderClusterStateMetric,
    ClusterStateOptions (..),
    defaultClusterStateOptions,
    clusterStateOptionsParams,
    clusterStateOptionsPathSegments,

    -- * Optics
    clusterStateClusterNameLens,
    clusterStateClusterUuidLens,
    clusterStateVersionLens,
    clusterStateStateUuidLens,
    clusterStateMasterNodeLens,
    clusterStateNodesLens,
    clusterStateMetadataLens,
    clusterStateRoutingTableLens,
    cstoMetricsLens,
    cstoIndicesLens,
    cstoLocalLens,
    cstoMasterTimeoutLens,
    cstoWaitForMetadataVersionLens,
    cstoFilterPathLens,
  )
where

import Data.Aeson
import Data.HashMap.Strict (HashMap)
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName,
    unIndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( TimeUnits,
    timeUnitsSuffix,
  )

newtype ClusterStateRoutingTable = ClusterStateRoutingTable
  { clusterStateRoutingTableIndices :: HashMap Text Value
  }
  deriving stock (Eq, Show)

instance FromJSON ClusterStateRoutingTable where
  parseJSON = withObject "ClusterStateRoutingTable" $ \o ->
    ClusterStateRoutingTable <$> o .:? "indices" .!= mempty

instance ToJSON ClusterStateRoutingTable where
  toJSON (ClusterStateRoutingTable indices) = object ["indices" .= indices]

newtype ClusterStateMetadata = ClusterStateMetadata
  { clusterStateMetadataIndices :: HashMap Text Value
  }
  deriving stock (Eq, Show)

instance FromJSON ClusterStateMetadata where
  parseJSON = withObject "ClusterStateMetadata" $ \o ->
    ClusterStateMetadata <$> o .:? "indices" .!= mempty

instance ToJSON ClusterStateMetadata where
  toJSON (ClusterStateMetadata indices) = object ["indices" .= indices]

data ClusterStateNode = ClusterStateNode
  { clusterStateNodeName :: Text,
    clusterStateNodeEphemeralId :: Text,
    clusterStateNodeTransportAddress :: Text,
    clusterStateNodeAttributes :: HashMap Text Value
  }
  deriving stock (Eq, Show)

instance FromJSON ClusterStateNode where
  parseJSON = withObject "ClusterStateNode" $ \o ->
    ClusterStateNode
      <$> o .: "name"
      <*> o .: "ephemeral_id"
      <*> o .: "transport_address"
      <*> o .:? "attributes" .!= mempty

instance ToJSON ClusterStateNode where
  toJSON ClusterStateNode {..} =
    object
      [ "name" .= clusterStateNodeName,
        "ephemeral_id" .= clusterStateNodeEphemeralId,
        "transport_address" .= clusterStateNodeTransportAddress,
        "attributes" .= clusterStateNodeAttributes
      ]

data ClusterState = ClusterState
  { clusterStateClusterName :: Text,
    clusterStateClusterUuid :: Text,
    clusterStateVersion :: Int,
    clusterStateStateUuid :: Text,
    clusterStateMasterNode :: Maybe Text,
    clusterStateNodes :: HashMap Text ClusterStateNode,
    clusterStateMetadata :: Maybe ClusterStateMetadata,
    clusterStateRoutingTable :: Maybe ClusterStateRoutingTable
  }
  deriving stock (Eq, Show)

clusterStateClusterNameLens :: Lens' ClusterState Text
clusterStateClusterNameLens = lens clusterStateClusterName (\x y -> x {clusterStateClusterName = y})

clusterStateClusterUuidLens :: Lens' ClusterState Text
clusterStateClusterUuidLens = lens clusterStateClusterUuid (\x y -> x {clusterStateClusterUuid = y})

clusterStateVersionLens :: Lens' ClusterState Int
clusterStateVersionLens = lens clusterStateVersion (\x y -> x {clusterStateVersion = y})

clusterStateStateUuidLens :: Lens' ClusterState Text
clusterStateStateUuidLens = lens clusterStateStateUuid (\x y -> x {clusterStateStateUuid = y})

clusterStateMasterNodeLens :: Lens' ClusterState (Maybe Text)
clusterStateMasterNodeLens = lens clusterStateMasterNode (\x y -> x {clusterStateMasterNode = y})

clusterStateNodesLens :: Lens' ClusterState (HashMap Text ClusterStateNode)
clusterStateNodesLens = lens clusterStateNodes (\x y -> x {clusterStateNodes = y})

clusterStateMetadataLens :: Lens' ClusterState (Maybe ClusterStateMetadata)
clusterStateMetadataLens = lens clusterStateMetadata (\x y -> x {clusterStateMetadata = y})

clusterStateRoutingTableLens :: Lens' ClusterState (Maybe ClusterStateRoutingTable)
clusterStateRoutingTableLens = lens clusterStateRoutingTable (\x y -> x {clusterStateRoutingTable = y})

instance FromJSON ClusterState where
  parseJSON = withObject "ClusterState" $ \o ->
    ClusterState
      <$> o .: "cluster_name"
      <*> o .: "cluster_uuid"
      <*> o .: "version"
      <*> o .: "state_uuid"
      <*> o .:? "master_node"
      <*> o .:? "nodes" .!= mempty
      <*> o .:? "metadata"
      <*> o .:? "routing_table"

instance ToJSON ClusterState where
  toJSON ClusterState {..} =
    object $
      [ "cluster_name" .= clusterStateClusterName,
        "cluster_uuid" .= clusterStateClusterUuid,
        "version" .= clusterStateVersion,
        "state_uuid" .= clusterStateStateUuid,
        "nodes" .= clusterStateNodes
      ]
        ++ ["master_node" .= clusterStateMasterNode | Just _ <- [clusterStateMasterNode]]
        ++ ["metadata" .= clusterStateMetadata | Just _ <- [clusterStateMetadata]]
        ++ ["routing_table" .= clusterStateRoutingTable | Just _ <- [clusterStateRoutingTable]]

-- | Metric filter segment for @GET /_cluster/state\/{metric}@. Each
-- constructor renders to the wire name ES\/OS expect between the
-- @state@ and @index@ path segments. The full set documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-state.html>
-- is modelled except for the catch-all @_all@, which is what
-- 'ClusterStateOptions' emits by omission (when 'cstoMetrics' is
-- 'Nothing'). The enum is closed — no @OtherClusterStateMetric Text@
-- constructor — so 'Enum' and 'Bounded' are sound derivations. The
-- library never enumerates the full set at runtime; the test suite
-- uses @[minBound .. maxBound]@ to verify the wire-name mapping is
-- total and injective.
data ClusterStateMetric
  = ClusterStateMetricBlocks
  | ClusterStateMetricCustomMetadata
  | ClusterStateMetricMasterNode
  | ClusterStateMetricMetadata
  | ClusterStateMetricNodes
  | ClusterStateMetricRoutingNodes
  | ClusterStateMetricRoutingTable
  | ClusterStateMetricSettings
  | ClusterStateMetricVersion
  deriving stock (Eq, Show, Enum, Bounded)

-- | Render a single 'ClusterStateMetric' as its wire name. Stable
-- across every supported backend (ES 7\/8\/9, OS 1\/2\/3).
renderClusterStateMetric :: ClusterStateMetric -> Text
renderClusterStateMetric m = case m of
  ClusterStateMetricBlocks -> "blocks"
  ClusterStateMetricCustomMetadata -> "custom_metadata"
  ClusterStateMetricMasterNode -> "master_node"
  ClusterStateMetricMetadata -> "metadata"
  ClusterStateMetricNodes -> "nodes"
  ClusterStateMetricRoutingNodes -> "routing_nodes"
  ClusterStateMetricRoutingTable -> "routing_table"
  ClusterStateMetricSettings -> "settings"
  ClusterStateMetricVersion -> "version"

-- | The URI shape of @GET /_cluster/state@: a 'Nothing' field is
-- omitted (the server then applies its default — @\"_all\"@ on both
-- metric and index filters). Every field is optional so
-- 'defaultClusterStateOptions' produces a parameterless request
-- byte-for-byte identical to the legacy 'getClusterState'.
--
-- /Path components./ The ES API takes the metric and index filters as
-- additional path segments (@GET /_cluster/state/{metric}/{index}@)
-- rather than query parameters. They are therefore rendered into the
-- endpoint path by 'clusterStateOptionsPathSegments'; only the
-- remaining parameters stay on the query string via
-- 'clusterStateOptionsParams'.
--
-- /Index filter./ Comma-separated when multiple are given, mirroring
-- the metric filter. The server accepts index expressions (wildcards,
-- @-@ exclusions); they are passed through verbatim via 'IndexName'.
data ClusterStateOptions = ClusterStateOptions
  { -- | @GET /_cluster/state/{metric}@ — limit which top-level sections
    -- come back. 'Nothing' renders as the server default (@_all@).
    cstoMetrics :: Maybe (NonEmpty ClusterStateMetric),
    -- | @GET /_cluster/state/{metric}/{index}@ — only meaningful when
    -- 'cstoMetrics' includes 'ClusterStateMetricMetadata' or
    -- 'ClusterStateMetricRoutingTable' (otherwise the server ignores
    -- it). 'Nothing' renders as @_all@.
    cstoIndices :: Maybe (NonEmpty IndexName),
    -- | @local=true@ — return the local node's view of the cluster
    -- state instead of the master's. Cheaper, eventually consistent.
    cstoLocal :: Maybe Bool,
    -- | @master_timeout@ — time to wait for the master. The pre-7.16
    -- alias of @cluster_manager_timeout@, still accepted by every
    -- supported backend.
    cstoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | @wait_for_metadata_version@ — block until the cluster's
    -- metadata version reaches at least this value (ES 7.9+).
    cstoWaitForMetadataVersion :: Maybe Word64,
    -- | @filter_path@ — comma-separated list of dotted filters that
    -- restrict which fields come back in the response. Comma-joined
    -- when multiple are given. /Note:/ individual filters must not
    -- themselves contain commas — no escaping is performed.
    cstoFilterPath :: Maybe (NonEmpty Text)
  }
  deriving stock (Eq, Show)

-- | 'ClusterStateOptions' with every parameter set to 'Nothing'.
-- Produces no path segments beyond @/_cluster/state@ and no query
-- string, so @'getClusterStateWith' 'defaultClusterStateOptions'@
-- emits a request identical to 'getClusterState'.
defaultClusterStateOptions :: ClusterStateOptions
defaultClusterStateOptions =
  ClusterStateOptions
    { cstoMetrics = Nothing,
      cstoIndices = Nothing,
      cstoLocal = Nothing,
      cstoMasterTimeout = Nothing,
      cstoWaitForMetadataVersion = Nothing,
      cstoFilterPath = Nothing
    }

cstoMetricsLens :: Lens' ClusterStateOptions (Maybe (NonEmpty ClusterStateMetric))
cstoMetricsLens = lens cstoMetrics (\x y -> x {cstoMetrics = y})

cstoIndicesLens :: Lens' ClusterStateOptions (Maybe (NonEmpty IndexName))
cstoIndicesLens = lens cstoIndices (\x y -> x {cstoIndices = y})

cstoLocalLens :: Lens' ClusterStateOptions (Maybe Bool)
cstoLocalLens = lens cstoLocal (\x y -> x {cstoLocal = y})

cstoMasterTimeoutLens :: Lens' ClusterStateOptions (Maybe (TimeUnits, Word32))
cstoMasterTimeoutLens = lens cstoMasterTimeout (\x y -> x {cstoMasterTimeout = y})

cstoWaitForMetadataVersionLens :: Lens' ClusterStateOptions (Maybe Word64)
cstoWaitForMetadataVersionLens =
  lens cstoWaitForMetadataVersion (\x y -> x {cstoWaitForMetadataVersion = y})

cstoFilterPathLens :: Lens' ClusterStateOptions (Maybe (NonEmpty Text))
cstoFilterPathLens = lens cstoFilterPath (\x y -> x {cstoFilterPath = y})

-- | Render the path-segment portion of 'ClusterStateOptions' — i.e.
-- the @{metric}@ and @{index}@ filters of
-- @GET /_cluster/state/{metric}/{index}@. Returns the empty list when
-- neither filter is set, so the caller can prepend @["_cluster", "state"]@
-- and concatenate without further branching. Multiple metrics or
-- indices are comma-joined per the ES API contract.
--
-- /Note:/ the @index@ segment is only meaningful when @metric@ is
-- present (the server routes @GET /_cluster/state//foo@ to a 400).
-- The renderer therefore emits the index segment only when the metric
-- segment is also present; if a caller sets 'cstoIndices' without
-- 'cstoMetrics' the index filter is silently dropped. The drop is
-- total (no exception) because it is behaviourally inert: with no
-- metric segment the server applies its @_all@ default, which
-- already spans every index, so the dropped filter could not have
-- narrowed the response anyway.
clusterStateOptionsPathSegments :: ClusterStateOptions -> [Text]
clusterStateOptionsPathSegments opts =
  catMaybes
    [ metricSeg,
      indexSeg
    ]
  where
    metricSeg =
      csv renderClusterStateMetric <$> cstoMetrics opts
    indexSeg
      | Just _ <- cstoMetrics opts = csv unIndexName <$> cstoIndices opts
      | otherwise = Nothing
    csv render = T.intercalate "," . map render . toList

-- | Render the query-string portion of 'ClusterStateOptions' —
-- everything that is /not/ a path segment — as a list of
-- @(key, value)@ pairs suitable for 'withQueries'. 'Nothing' fields
-- are omitted, so 'defaultClusterStateOptions' produces the empty
-- list (and therefore no query string).
clusterStateOptionsParams :: ClusterStateOptions -> [(Text, Maybe Text)]
clusterStateOptionsParams opts =
  catMaybes
    [ ("local",) . Just . renderBool <$> cstoLocal opts,
      ("master_timeout",) . Just . renderDuration <$> cstoMasterTimeout opts,
      ("wait_for_metadata_version",) . Just . showText <$> cstoWaitForMetadataVersion opts,
      ("filter_path",) . Just . T.intercalate "," . toList <$> cstoFilterPath opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderBool True = "true"
    renderBool False = "false"
