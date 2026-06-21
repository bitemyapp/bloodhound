{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Cluster
  ( -- * Cluster Health
    ClusterHealth (..),
    ClusterHealthStatus (..),

    -- * Cluster Health request options
    ClusterHealthLevel (..),
    ClusterHealthOptions (..),
    defaultClusterHealthOptions,
    renderClusterHealthLevel,

    -- * Cluster allocation explain
    AllocationExplainRequest (..),
    defaultAllocationExplainRequest,
    mkAllocationExplainRequest,
    AllocationExplanation (..),

    -- * Optics
    clusterHealthClusterNameLens,
    clusterHealthStatusLens,
    clusterHealthTimedOutLens,
    clusterHealthNumberOfNodesLens,
    clusterHealthNumberOfDataNodesLens,
    clusterHealthActivePrimaryShardsLens,
    clusterHealthActiveShardsLens,
    clusterHealthRelocatingShardsLens,
    clusterHealthInitializingShardsLens,
    clusterHealthUnassignedShardsLens,
    clusterHealthDelayedUnassignedShardsLens,
    clusterHealthNumberOfPendingTasksLens,
    clusterHealthNumberOfInFlightFetchLens,
    clusterHealthActiveShardsPercentAsNumberLens,
    choLevelLens,
    choLocalLens,
    choMasterTimeoutLens,
    choWaitForStatusLens,
    choWaitForActiveShardsLens,
    choWaitForNodesLens,
    choWaitForNoRelocatingShardsLens,
    choWaitForNoInitializingShardsLens,
    choTimeoutLens,
    aerIndexLens,
    aerShardLens,
    aerPrimaryLens,
    aerCurrentNodeLens,
    aeIndexLens,
    aeShardLens,
    aePrimaryLens,
    aeCurrentStateLens,
    aeCurrentNodeLens,
    aeRelocatingNodeLens,
    aeShardStateLens,
    aeUnassignedInfoLens,
    aeAllocateDroningLens,
    aeClusterInfoLens,
    aeNodesLens,
    aeDecisionsLens,
  )
where

import Data.Aeson
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Indices (ActiveShardCount)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName,
    ShardId (..),
    unIndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Units (TimeUnits)

data ClusterHealthStatus
  = ClusterHealthGreen
  | ClusterHealthYellow
  | ClusterHealthRed
  deriving stock (Eq, Show)

instance FromJSON ClusterHealthStatus where
  parseJSON = withText "ClusterHealthStatus" $ \case
    "green" -> pure ClusterHealthGreen
    "yellow" -> pure ClusterHealthYellow
    "red" -> pure ClusterHealthRed
    _ -> fail "Invalid cluster health status"

instance ToJSON ClusterHealthStatus where
  toJSON ClusterHealthGreen = String "green"
  toJSON ClusterHealthYellow = String "yellow"
  toJSON ClusterHealthRed = String "red"

data ClusterHealth = ClusterHealth
  { clusterHealthClusterName :: Text,
    clusterHealthStatus :: ClusterHealthStatus,
    clusterHealthTimedOut :: Bool,
    clusterHealthNumberOfNodes :: Int,
    clusterHealthNumberOfDataNodes :: Int,
    clusterHealthActivePrimaryShards :: Int,
    clusterHealthActiveShards :: Int,
    clusterHealthRelocatingShards :: Int,
    clusterHealthInitializingShards :: Int,
    clusterHealthUnassignedShards :: Int,
    clusterHealthDelayedUnassignedShards :: Int,
    clusterHealthNumberOfPendingTasks :: Int,
    clusterHealthNumberOfInFlightFetch :: Int,
    clusterHealthActiveShardsPercentAsNumber :: Double
  }
  deriving stock (Eq, Show)

clusterHealthClusterNameLens :: Lens' ClusterHealth Text
clusterHealthClusterNameLens = lens clusterHealthClusterName (\x y -> x {clusterHealthClusterName = y})

clusterHealthStatusLens :: Lens' ClusterHealth ClusterHealthStatus
clusterHealthStatusLens = lens clusterHealthStatus (\x y -> x {clusterHealthStatus = y})

clusterHealthTimedOutLens :: Lens' ClusterHealth Bool
clusterHealthTimedOutLens = lens clusterHealthTimedOut (\x y -> x {clusterHealthTimedOut = y})

clusterHealthNumberOfNodesLens :: Lens' ClusterHealth Int
clusterHealthNumberOfNodesLens = lens clusterHealthNumberOfNodes (\x y -> x {clusterHealthNumberOfNodes = y})

clusterHealthNumberOfDataNodesLens :: Lens' ClusterHealth Int
clusterHealthNumberOfDataNodesLens = lens clusterHealthNumberOfDataNodes (\x y -> x {clusterHealthNumberOfDataNodes = y})

clusterHealthActivePrimaryShardsLens :: Lens' ClusterHealth Int
clusterHealthActivePrimaryShardsLens = lens clusterHealthActivePrimaryShards (\x y -> x {clusterHealthActivePrimaryShards = y})

clusterHealthActiveShardsLens :: Lens' ClusterHealth Int
clusterHealthActiveShardsLens = lens clusterHealthActiveShards (\x y -> x {clusterHealthActiveShards = y})

clusterHealthRelocatingShardsLens :: Lens' ClusterHealth Int
clusterHealthRelocatingShardsLens = lens clusterHealthRelocatingShards (\x y -> x {clusterHealthRelocatingShards = y})

clusterHealthInitializingShardsLens :: Lens' ClusterHealth Int
clusterHealthInitializingShardsLens = lens clusterHealthInitializingShards (\x y -> x {clusterHealthInitializingShards = y})

clusterHealthUnassignedShardsLens :: Lens' ClusterHealth Int
clusterHealthUnassignedShardsLens = lens clusterHealthUnassignedShards (\x y -> x {clusterHealthUnassignedShards = y})

clusterHealthDelayedUnassignedShardsLens :: Lens' ClusterHealth Int
clusterHealthDelayedUnassignedShardsLens = lens clusterHealthDelayedUnassignedShards (\x y -> x {clusterHealthDelayedUnassignedShards = y})

clusterHealthNumberOfPendingTasksLens :: Lens' ClusterHealth Int
clusterHealthNumberOfPendingTasksLens = lens clusterHealthNumberOfPendingTasks (\x y -> x {clusterHealthNumberOfPendingTasks = y})

clusterHealthNumberOfInFlightFetchLens :: Lens' ClusterHealth Int
clusterHealthNumberOfInFlightFetchLens = lens clusterHealthNumberOfInFlightFetch (\x y -> x {clusterHealthNumberOfInFlightFetch = y})

clusterHealthActiveShardsPercentAsNumberLens :: Lens' ClusterHealth Double
clusterHealthActiveShardsPercentAsNumberLens = lens clusterHealthActiveShardsPercentAsNumber (\x y -> x {clusterHealthActiveShardsPercentAsNumber = y})

instance FromJSON ClusterHealth where
  parseJSON = withObject "ClusterHealth" $ \o ->
    ClusterHealth
      <$> o .: "cluster_name"
      <*> o .: "status"
      <*> o .: "timed_out"
      <*> o .: "number_of_nodes"
      <*> o .: "number_of_data_nodes"
      <*> o .: "active_primary_shards"
      <*> o .: "active_shards"
      <*> o .: "relocating_shards"
      <*> o .: "initializing_shards"
      <*> o .: "unassigned_shards"
      <*> o .: "delayed_unassigned_shards"
      <*> o .: "number_of_pending_tasks"
      <*> o .: "number_of_in_flight_fetch"
      <*> o .: "active_shards_percent_as_number"

instance ToJSON ClusterHealth where
  toJSON ClusterHealth {..} =
    object
      [ "cluster_name" .= clusterHealthClusterName,
        "status" .= clusterHealthStatus,
        "timed_out" .= clusterHealthTimedOut,
        "number_of_nodes" .= clusterHealthNumberOfNodes,
        "number_of_data_nodes" .= clusterHealthNumberOfDataNodes,
        "active_primary_shards" .= clusterHealthActivePrimaryShards,
        "active_shards" .= clusterHealthActiveShards,
        "relocating_shards" .= clusterHealthRelocatingShards,
        "initializing_shards" .= clusterHealthInitializingShards,
        "unassigned_shards" .= clusterHealthUnassignedShards,
        "delayed_unassigned_shards" .= clusterHealthDelayedUnassignedShards,
        "number_of_pending_tasks" .= clusterHealthNumberOfPendingTasks,
        "number_of_in_flight_fetch" .= clusterHealthNumberOfInFlightFetch,
        "active_shards_percent_as_number" .= clusterHealthActiveShardsPercentAsNumber
      ]

-- | @level@ URI parameter for the cluster-health endpoint
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-health.html>).
-- Controls how much detail the response carries: the base fields always
-- present ('ClusterHealthLevelCluster'), plus per-index
-- ('ClusterHealthLevelIndices') or per-shard
-- ('ClusterHealthLevelShards') sub-objects.
--
-- /Note/: when @level@ is @indices@ or @shards@ the response gains extra
-- keys that the 'ClusterHealth' decoder does not currently model. As with
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Indices.CreateIndexOptions',
-- those keys are silently ignored by the existing 'FromJSON' instance;
-- full schema-typed modelling of the indices\/shards breakdown is tracked
-- as separate work. Setting the parameter still has a server-side effect
-- (it changes what the server computes and returns), so callers that
-- only need the top-level summary can safely pass any level.
data ClusterHealthLevel
  = ClusterHealthLevelCluster
  | ClusterHealthLevelIndices
  | ClusterHealthLevelShards
  deriving stock (Eq, Show)

-- | Render a 'ClusterHealthLevel' to its wire string (@cluster@, @indices@,
-- @shards@).
renderClusterHealthLevel :: ClusterHealthLevel -> Text
renderClusterHealthLevel ClusterHealthLevelCluster = "cluster"
renderClusterHealthLevel ClusterHealthLevelIndices = "indices"
renderClusterHealthLevel ClusterHealthLevelShards = "shards"

-- | The commonly-used URI parameters accepted by the @GET /_cluster/health@
-- endpoint (with or without an index segment): @level@, @local@,
-- @master_timeout@, @wait_for_status@, @wait_for_active_shards@,
-- @wait_for_nodes@, @wait_for_no_relocating_shards@,
-- @wait_for_no_initializing_shards@ and @timeout@. A few rarely-needed
-- parameters (@awareness_attribute@, @expand_wildcards@, @wait_for_events@)
-- are not modelled; @master_timeout@ is the pre-7.16 name still accepted
-- as a deprecated alias of @cluster_manager_timeout@. Every field is
-- optional so that 'defaultClusterHealthOptions' renders to no parameters
-- at all — byte-for-byte identical to the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.getClusterHealth'.
--
-- Durations are modelled as a @(unit, magnitude)@ pair, matching the
-- @time-units@ grammar shared with
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Indices.CreateIndexOptions'
-- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@). @wait_for_active_shards@
-- reuses 'ActiveShardCount' so @AllActiveShards@ renders as @all@ and
-- @ActiveShards n@ as the bare decimal. @wait_for_nodes@ accepts the ES
-- comparison grammar verbatim (e.g. @"ge(2)"@, @">=2"@, or a bare node
-- count), hence it is typed as a plain 'Text'.
data ClusterHealthOptions = ClusterHealthOptions
  { choLevel :: Maybe ClusterHealthLevel,
    choLocal :: Maybe Bool,
    choMasterTimeout :: Maybe (TimeUnits, Word32),
    choWaitForStatus :: Maybe ClusterHealthStatus,
    choWaitForActiveShards :: Maybe ActiveShardCount,
    choWaitForNodes :: Maybe Text,
    choWaitForNoRelocatingShards :: Maybe Bool,
    choWaitForNoInitializingShards :: Maybe Bool,
    choTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'ClusterHealthOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so @'getClusterHealthWith' 'defaultClusterHealthOptions'@
-- emits a request identical to 'getClusterHealth'.
defaultClusterHealthOptions :: ClusterHealthOptions
defaultClusterHealthOptions =
  ClusterHealthOptions
    { choLevel = Nothing,
      choLocal = Nothing,
      choMasterTimeout = Nothing,
      choWaitForStatus = Nothing,
      choWaitForActiveShards = Nothing,
      choWaitForNodes = Nothing,
      choWaitForNoRelocatingShards = Nothing,
      choWaitForNoInitializingShards = Nothing,
      choTimeout = Nothing
    }

choLevelLens :: Lens' ClusterHealthOptions (Maybe ClusterHealthLevel)
choLevelLens = lens choLevel (\x y -> x {choLevel = y})

choLocalLens :: Lens' ClusterHealthOptions (Maybe Bool)
choLocalLens = lens choLocal (\x y -> x {choLocal = y})

choMasterTimeoutLens :: Lens' ClusterHealthOptions (Maybe (TimeUnits, Word32))
choMasterTimeoutLens = lens choMasterTimeout (\x y -> x {choMasterTimeout = y})

choWaitForStatusLens :: Lens' ClusterHealthOptions (Maybe ClusterHealthStatus)
choWaitForStatusLens = lens choWaitForStatus (\x y -> x {choWaitForStatus = y})

choWaitForActiveShardsLens :: Lens' ClusterHealthOptions (Maybe ActiveShardCount)
choWaitForActiveShardsLens = lens choWaitForActiveShards (\x y -> x {choWaitForActiveShards = y})

choWaitForNodesLens :: Lens' ClusterHealthOptions (Maybe Text)
choWaitForNodesLens = lens choWaitForNodes (\x y -> x {choWaitForNodes = y})

choWaitForNoRelocatingShardsLens :: Lens' ClusterHealthOptions (Maybe Bool)
choWaitForNoRelocatingShardsLens = lens choWaitForNoRelocatingShards (\x y -> x {choWaitForNoRelocatingShards = y})

choWaitForNoInitializingShardsLens :: Lens' ClusterHealthOptions (Maybe Bool)
choWaitForNoInitializingShardsLens = lens choWaitForNoInitializingShards (\x y -> x {choWaitForNoInitializingShards = y})

choTimeoutLens :: Lens' ClusterHealthOptions (Maybe (TimeUnits, Word32))
choTimeoutLens = lens choTimeout (\x y -> x {choTimeout = y})

-- --------------------------------------------------------------------------
-- Cluster allocation explain
-- --------------------------------------------------------------------------

-- | Request body for the @/_cluster/allocation/explain@ endpoint. ES
-- requires that if any of 'aerIndex', 'aerShard' or 'aerPrimary' is
-- supplied then all three must be supplied together; see
-- 'mkAllocationExplainRequest' for the canonical constructor.
-- 'aerCurrentNode' may be added to any of these forms to request an
-- explanation for a shard currently on the named node (e.g. during a
-- relocation).
--
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-allocation-explain.html>
data AllocationExplainRequest = AllocationExplainRequest
  { aerIndex :: Maybe IndexName,
    aerShard :: Maybe ShardId,
    aerPrimary :: Maybe Bool,
    aerCurrentNode :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'AllocationExplainRequest' with every field set to 'Nothing'. A body
-- of @{}@ asks the server to explain the first unassigned shard it finds
-- (or return an empty explanation if the cluster is fully allocated).
defaultAllocationExplainRequest :: AllocationExplainRequest
defaultAllocationExplainRequest =
  AllocationExplainRequest
    { aerIndex = Nothing,
      aerShard = Nothing,
      aerPrimary = Nothing,
      aerCurrentNode = Nothing
    }

-- | Construct an 'AllocationExplainRequest' targeting a specific shard.
-- Per the ES contract the @index@, @shard@ and @primary@ fields must
-- appear together when any of them is present, so this constructor takes
-- all three at once. Pass 'Nothing' for 'aerCurrentNode' afterwards to
-- inspect a non-relocating shard.
mkAllocationExplainRequest ::
  IndexName ->
  ShardId ->
  Bool ->
  AllocationExplainRequest
mkAllocationExplainRequest indexName shardId primary =
  AllocationExplainRequest
    { aerIndex = Just indexName,
      aerShard = Just shardId,
      aerPrimary = Just primary,
      aerCurrentNode = Nothing
    }

instance ToJSON AllocationExplainRequest where
  toJSON AllocationExplainRequest {..} =
    omitNulls
      [ "index" .= (unIndexName <$> aerIndex),
        "shard" .= (shardId <$> aerShard),
        "primary" .= aerPrimary,
        "current_node" .= aerCurrentNode
      ]

aerIndexLens :: Lens' AllocationExplainRequest (Maybe IndexName)
aerIndexLens = lens aerIndex (\x y -> x {aerIndex = y})

aerShardLens :: Lens' AllocationExplainRequest (Maybe ShardId)
aerShardLens = lens aerShard (\x y -> x {aerShard = y})

aerPrimaryLens :: Lens' AllocationExplainRequest (Maybe Bool)
aerPrimaryLens = lens aerPrimary (\x y -> x {aerPrimary = y})

aerCurrentNodeLens :: Lens' AllocationExplainRequest (Maybe Text)
aerCurrentNodeLens = lens aerCurrentNode (\x y -> x {aerCurrentNode = y})

-- | Structured subset of the response from
-- @/_cluster/allocation/explain@. The identifying fields
-- ('aeIndex', 'aeShard', 'aePrimary', 'aeCurrentState') are typed;
-- larger nested blobs ('aeCurrentNode', 'aeUnassignedInfo',
-- 'aeClusterInfo', 'aeNodes', 'aeDecisions') are kept as 'Value' for
-- consumption with the aeson 'Data.Aeson.Lens' combinators or direct
-- decoding, since their schema varies across ES\/OS versions and is
-- primarily consumed for diagnostics rather than program logic.
--
-- Every field except 'aeCurrentState' is 'Maybe' because the server
-- omits them when they do not apply (e.g. an explanation for the
-- \"first unassigned shard\" carries no @index@\/@shard@\/@primary@
-- until one is selected, and @current_node@ is absent for unassigned
-- shards).
--
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-allocation-explain.html>
data AllocationExplanation = AllocationExplanation
  { aeIndex :: Maybe IndexName,
    aeShard :: Maybe ShardId,
    aePrimary :: Maybe Bool,
    aeCurrentState :: Text,
    aeCurrentNode :: Maybe Value,
    aeRelocatingNode :: Maybe Value,
    aeShardState :: Maybe Text,
    aeUnassignedInfo :: Maybe Value,
    aeAllocateDroning :: Maybe Bool,
    aeClusterInfo :: Maybe Value,
    aeNodes :: Maybe Value,
    aeDecisions :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON AllocationExplanation where
  parseJSON = withObject "AllocationExplanation" $ \o ->
    AllocationExplanation
      <$> o .:? "index"
      <*> o .:? "shard"
      <*> o .:? "primary"
      <*> o .: "current_state"
      <*> o .:? "current_node"
      <*> o .:? "relocating_node"
      <*> o .:? "shard_state"
      <*> o .:? "unassigned_info"
      <*> o .:? "allocate_droning"
      <*> o .:? "cluster_info"
      <*> o .:? "nodes"
      <*> o .:? "decisions"

aeIndexLens :: Lens' AllocationExplanation (Maybe IndexName)
aeIndexLens = lens aeIndex (\x y -> x {aeIndex = y})

aeShardLens :: Lens' AllocationExplanation (Maybe ShardId)
aeShardLens = lens aeShard (\x y -> x {aeShard = y})

aePrimaryLens :: Lens' AllocationExplanation (Maybe Bool)
aePrimaryLens = lens aePrimary (\x y -> x {aePrimary = y})

aeCurrentStateLens :: Lens' AllocationExplanation Text
aeCurrentStateLens = lens aeCurrentState (\x y -> x {aeCurrentState = y})

aeCurrentNodeLens :: Lens' AllocationExplanation (Maybe Value)
aeCurrentNodeLens = lens aeCurrentNode (\x y -> x {aeCurrentNode = y})

aeRelocatingNodeLens :: Lens' AllocationExplanation (Maybe Value)
aeRelocatingNodeLens = lens aeRelocatingNode (\x y -> x {aeRelocatingNode = y})

aeShardStateLens :: Lens' AllocationExplanation (Maybe Text)
aeShardStateLens = lens aeShardState (\x y -> x {aeShardState = y})

aeUnassignedInfoLens :: Lens' AllocationExplanation (Maybe Value)
aeUnassignedInfoLens = lens aeUnassignedInfo (\x y -> x {aeUnassignedInfo = y})

aeAllocateDroningLens :: Lens' AllocationExplanation (Maybe Bool)
aeAllocateDroningLens = lens aeAllocateDroning (\x y -> x {aeAllocateDroning = y})

aeClusterInfoLens :: Lens' AllocationExplanation (Maybe Value)
aeClusterInfoLens = lens aeClusterInfo (\x y -> x {aeClusterInfo = y})

aeNodesLens :: Lens' AllocationExplanation (Maybe Value)
aeNodesLens = lens aeNodes (\x y -> x {aeNodes = y})

aeDecisionsLens :: Lens' AllocationExplanation (Maybe Value)
aeDecisionsLens = lens aeDecisions (\x y -> x {aeDecisions = y})
