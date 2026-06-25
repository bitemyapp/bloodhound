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

    -- ** Typed views onto the @Value@ blobs

    --
    -- $typedViews
    AllocationCurrentNode (..),
    AllocationUnassignedInfo (..),
    AllocationDecision (..),
    NodeAllocationDecision (..),
    aeCurrentNodeTyped,
    aeUnassignedInfoTyped,
    aeDecisionsTyped,
    aeCanRemainOnCurrentNodeTyped,
    aeCanRebalanceClusterTyped,
    aeCanRebalanceToOtherNodeTyped,
    aeRebalanceExplanationTyped,
    aeNodeAllocationDecisionsTyped,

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
    clusterHealthTaskMaxWaitingInQueueMillisLens,
    clusterHealthTaskMaxWaitingInQueueLens,
    clusterHealthActiveShardsPercentAsNumberLens,
    clusterHealthUnassignedPrimariesLens,
    clusterHealthIndicesLens,
    clusterHealthDiscoveredMasterLens,
    clusterHealthDiscoveredClusterManagerLens,
    clusterHealthDiscoveredNodesLens,
    clusterHealthDiscoveredDataNodesLens,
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
    aeOtherLens,
    acnIdLens,
    acnNameLens,
    acnTransportAddressLens,
    acnAttributesLens,
    acnDecisionLens,
    acnOtherLens,
    auiReasonLens,
    auiAtLens,
    auiDetailsLens,
    auiLastAllocationStatusLens,
    auiOtherLens,
    adDeciderLens,
    adDecisionLens,
    adExplanationLens,
    adDetailsLens,
    adOtherLens,
    nadNodeIdLens,
    nadNodeNameLens,
    nadTransportAddressLens,
    nadRolesLens,
    nadNodeAttributesLens,
    nadNodeDecisionLens,
    nadWeightRankingLens,
    nadDecidersLens,
    nadOtherLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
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
    "GREEN" -> pure ClusterHealthGreen
    "yellow" -> pure ClusterHealthYellow
    "YELLOW" -> pure ClusterHealthYellow
    "red" -> pure ClusterHealthRed
    "RED" -> pure ClusterHealthRed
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
    clusterHealthTaskMaxWaitingInQueueMillis :: Maybe Int,
    clusterHealthTaskMaxWaitingInQueue :: Maybe Text,
    clusterHealthActiveShardsPercentAsNumber :: Double,
    -- | Per-index @unassigned_primaries@ value. The ES docs surface
    -- this field only on per-index sub-objects (under
    -- 'clusterHealthIndices' when @level=indices@); on the standard
    -- top-level response it is absent and this accessor always
    -- returns 'Nothing'. It is modelled here for parity with the
    -- per-index sub-object so callers can lift the field uniformly
    -- when they decode 'clusterHealthIndices' themselves.
    clusterHealthUnassignedPrimaries :: Maybe Int,
    -- | The @indices@ sub-object returned only when the request
    -- specified @level=indices@ or @level=shards@. Preserved verbatim
    -- (as an aeson 'Object') so callers needing the per-index or
    -- per-shard breakdown can decode it themselves; absent (and
    -- 'Nothing') on the default cluster-level response. Typed modelling
    -- of the per-index\/per-shard sub-objects is tracked as separate
    -- work.
    clusterHealthIndices :: Maybe Object,
    -- | Conditional fields surfaced by the cluster-health endpoint when
    -- the cluster is in the process of electing a new master (the
    -- @discovered_*@ family). All 'Nothing' on a healthy, fully-formed
    -- cluster; present during master election / cluster formation.
    clusterHealthDiscoveredMaster :: Maybe Bool,
    clusterHealthDiscoveredClusterManager :: Maybe Bool,
    clusterHealthDiscoveredNodes :: Maybe Int,
    clusterHealthDiscoveredDataNodes :: Maybe Int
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

clusterHealthTaskMaxWaitingInQueueMillisLens :: Lens' ClusterHealth (Maybe Int)
clusterHealthTaskMaxWaitingInQueueMillisLens = lens clusterHealthTaskMaxWaitingInQueueMillis (\x y -> x {clusterHealthTaskMaxWaitingInQueueMillis = y})

clusterHealthTaskMaxWaitingInQueueLens :: Lens' ClusterHealth (Maybe Text)
clusterHealthTaskMaxWaitingInQueueLens = lens clusterHealthTaskMaxWaitingInQueue (\x y -> x {clusterHealthTaskMaxWaitingInQueue = y})

clusterHealthActiveShardsPercentAsNumberLens :: Lens' ClusterHealth Double
clusterHealthActiveShardsPercentAsNumberLens = lens clusterHealthActiveShardsPercentAsNumber (\x y -> x {clusterHealthActiveShardsPercentAsNumber = y})

clusterHealthUnassignedPrimariesLens :: Lens' ClusterHealth (Maybe Int)
clusterHealthUnassignedPrimariesLens = lens clusterHealthUnassignedPrimaries (\x y -> x {clusterHealthUnassignedPrimaries = y})

clusterHealthIndicesLens :: Lens' ClusterHealth (Maybe Object)
clusterHealthIndicesLens = lens clusterHealthIndices (\x y -> x {clusterHealthIndices = y})

clusterHealthDiscoveredMasterLens :: Lens' ClusterHealth (Maybe Bool)
clusterHealthDiscoveredMasterLens = lens clusterHealthDiscoveredMaster (\x y -> x {clusterHealthDiscoveredMaster = y})

clusterHealthDiscoveredClusterManagerLens :: Lens' ClusterHealth (Maybe Bool)
clusterHealthDiscoveredClusterManagerLens = lens clusterHealthDiscoveredClusterManager (\x y -> x {clusterHealthDiscoveredClusterManager = y})

clusterHealthDiscoveredNodesLens :: Lens' ClusterHealth (Maybe Int)
clusterHealthDiscoveredNodesLens = lens clusterHealthDiscoveredNodes (\x y -> x {clusterHealthDiscoveredNodes = y})

clusterHealthDiscoveredDataNodesLens :: Lens' ClusterHealth (Maybe Int)
clusterHealthDiscoveredDataNodesLens = lens clusterHealthDiscoveredDataNodes (\x y -> x {clusterHealthDiscoveredDataNodes = y})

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
      <*> o .:? "task_max_waiting_in_queue_millis"
      <*> o .:? "task_max_waiting_in_queue"
      <*> o .: "active_shards_percent_as_number"
      <*> o .:? "unassigned_primaries"
      <*> o .:? "indices"
      <*> o .:? "discovered_master"
      <*> o .:? "discovered_cluster_manager"
      <*> o .:? "discovered_nodes"
      <*> o .:? "discovered_data_nodes"

instance ToJSON ClusterHealth where
  toJSON ClusterHealth {..} =
    object $
      catMaybes
        [ Just ("cluster_name" .= clusterHealthClusterName),
          Just ("status" .= clusterHealthStatus),
          Just ("timed_out" .= clusterHealthTimedOut),
          Just ("number_of_nodes" .= clusterHealthNumberOfNodes),
          Just ("number_of_data_nodes" .= clusterHealthNumberOfDataNodes),
          Just ("active_primary_shards" .= clusterHealthActivePrimaryShards),
          Just ("active_shards" .= clusterHealthActiveShards),
          Just ("relocating_shards" .= clusterHealthRelocatingShards),
          Just ("initializing_shards" .= clusterHealthInitializingShards),
          Just ("unassigned_shards" .= clusterHealthUnassignedShards),
          Just ("delayed_unassigned_shards" .= clusterHealthDelayedUnassignedShards),
          Just ("number_of_pending_tasks" .= clusterHealthNumberOfPendingTasks),
          Just ("number_of_in_flight_fetch" .= clusterHealthNumberOfInFlightFetch),
          ("task_max_waiting_in_queue_millis" .=) <$> clusterHealthTaskMaxWaitingInQueueMillis,
          ("task_max_waiting_in_queue" .=) <$> clusterHealthTaskMaxWaitingInQueue,
          Just ("active_shards_percent_as_number" .= clusterHealthActiveShardsPercentAsNumber),
          ("unassigned_primaries" .=) <$> clusterHealthUnassignedPrimaries,
          ("indices" .=) <$> clusterHealthIndices,
          ("discovered_master" .=) <$> clusterHealthDiscoveredMaster,
          ("discovered_cluster_manager" .=) <$> clusterHealthDiscoveredClusterManager,
          ("discovered_nodes" .=) <$> clusterHealthDiscoveredNodes,
          ("discovered_data_nodes" .=) <$> clusterHealthDiscoveredDataNodes
        ]

-- | @level@ URI parameter for the cluster-health endpoint
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cluster-health.html>).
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
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cluster-allocation-explain.html>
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
-- Every field except 'aeCurrentState' and 'aeOther' is 'Maybe' because the server
-- omits them when they do not apply (e.g. an explanation for the
-- \"first unassigned shard\" carries no @index@\/@shard@\/@primary@
-- until one is selected, and @current_node@ is absent for unassigned
-- shards). 'aeOther' captures the verbatim response object with every
-- key the typed fields above do not model (modern ES diagnostics such
-- as @can_remain_on_current_node@, @can_rebalance_cluster@,
-- @can_rebalance_to_other_node@, @rebalance_explanation@ and
-- @node_allocation_decisions@), so the payload round-trips through
-- 'ToJSON'\/'FromJSON' without loss; the 'aeXxxTyped' helpers below
-- lift the most useful of those keys into typed views.
--
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cluster-allocation-explain.html>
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
    aeDecisions :: Maybe Value,
    aeOther :: Value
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
      <*> pure (Object o)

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

aeOtherLens :: Lens' AllocationExplanation Value
aeOtherLens = lens aeOther (\x y -> x {aeOther = y})

instance ToJSON AllocationExplanation where
  toJSON ex =
    case aeOther ex of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "index" .= (unIndexName <$> aeIndex ex),
          "shard" .= (shardId <$> aeShard ex),
          "primary" .= aePrimary ex,
          "current_state" .= aeCurrentState ex,
          "current_node" .= aeCurrentNode ex,
          "relocating_node" .= aeRelocatingNode ex,
          "shard_state" .= aeShardState ex,
          "unassigned_info" .= aeUnassignedInfo ex,
          "allocate_droning" .= aeAllocateDroning ex,
          "cluster_info" .= aeClusterInfo ex,
          "nodes" .= aeNodes ex,
          "decisions" .= aeDecisions ex
        ]

-- --------------------------------------------------------------------------
-- Typed views onto the @Value@ blobs
-- --------------------------------------------------------------------------
--

-- $typedViews
--
-- The maintainer's 'AllocationExplanation' deliberately keeps the
-- nested @current_node@, @unassigned_info@ and @decisions@ sub-objects
-- as 'Value' blobs because their schema varies across ES\/OS versions
-- and is primarily consumed for diagnostics. The records below give
-- callers an /opt-in/ path to typed access: each comes with a
-- 'FromJSON' instance (and a 'ToJSON' round-trip), and the
-- @aeXxxTyped@ helpers lift the corresponding 'Value' field into the
-- typed shape via aeson. Callers who need a key the typed record does
-- not expose can still drop down to the raw 'Value' and decode with
-- aeson directly.

-- | Typed view of the @current_node@ sub-object carried by
-- 'aeCurrentNode'. The node identifier has been emitted under both
-- @id@ (modern ES\/OS) and @node_id@ (older ES, and the per-node
-- decision entries), and the display name similarly appears as @name@
-- or @node_name@. The parser tries the primary key first then falls
-- back to the legacy key via the throwing 'Data.Aeson..:' accessor
-- wrapped in 'Just' (a naive @.?: \<|\> .:?@ would be dead code because
-- @.?:@ always succeeds with 'Nothing').
data AllocationCurrentNode = AllocationCurrentNode
  { acnId :: Maybe Text,
    acnName :: Maybe Text,
    acnTransportAddress :: Maybe Text,
    acnAttributes :: Maybe Value,
    acnDecision :: Maybe Text,
    acnOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON AllocationCurrentNode where
  parseJSON = withObject "AllocationCurrentNode" $ \o ->
    AllocationCurrentNode
      <$> resolveKey o "id" "node_id"
      <*> resolveKey o "name" "node_name"
      <*> o .:? "transport_address"
      <*> o .:? "attributes"
      <*> o .:? "node_decision"
      <*> pure (Object o)
    where
      resolveKey o primary fallback =
        (Just <$> o .: primary) <|> (Just <$> o .: fallback) <|> pure Nothing

instance ToJSON AllocationCurrentNode where
  toJSON cn =
    case acnOther cn of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "id" .= acnId cn,
          "name" .= acnName cn,
          "transport_address" .= acnTransportAddress cn,
          "attributes" .= acnAttributes cn,
          "node_decision" .= acnDecision cn
        ]

acnIdLens :: Lens' AllocationCurrentNode (Maybe Text)
acnIdLens = lens acnId (\x y -> x {acnId = y})

acnNameLens :: Lens' AllocationCurrentNode (Maybe Text)
acnNameLens = lens acnName (\x y -> x {acnName = y})

acnTransportAddressLens :: Lens' AllocationCurrentNode (Maybe Text)
acnTransportAddressLens = lens acnTransportAddress (\x y -> x {acnTransportAddress = y})

acnAttributesLens :: Lens' AllocationCurrentNode (Maybe Value)
acnAttributesLens = lens acnAttributes (\x y -> x {acnAttributes = y})

acnDecisionLens :: Lens' AllocationCurrentNode (Maybe Text)
acnDecisionLens = lens acnDecision (\x y -> x {acnDecision = y})

acnOtherLens :: Lens' AllocationCurrentNode Value
acnOtherLens = lens acnOther (\x y -> x {acnOther = y})

-- | Typed view of the @unassigned_info@ sub-object carried by
-- 'aeUnassignedInfo'. Present when @current_state@ is @UNASSIGNED@;
-- carries the reason the shard became unassigned, the @at@ timestamp,
-- optional human-readable @details@, and the
-- @last_allocation_status@ the allocator last computed. Forward-compat
-- keys survive in 'auiOther'.
data AllocationUnassignedInfo = AllocationUnassignedInfo
  { auiReason :: Maybe Text,
    auiAt :: Maybe Text,
    auiDetails :: Maybe Text,
    auiLastAllocationStatus :: Maybe Text,
    auiOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON AllocationUnassignedInfo where
  parseJSON = withObject "AllocationUnassignedInfo" $ \o ->
    AllocationUnassignedInfo
      <$> o .:? "reason"
      <*> o .:? "at"
      <*> o .:? "details"
      <*> o .:? "last_allocation_status"
      <*> pure (Object o)

instance ToJSON AllocationUnassignedInfo where
  toJSON ui =
    case auiOther ui of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "reason" .= auiReason ui,
          "at" .= auiAt ui,
          "details" .= auiDetails ui,
          "last_allocation_status" .= auiLastAllocationStatus ui
        ]

auiReasonLens :: Lens' AllocationUnassignedInfo (Maybe Text)
auiReasonLens = lens auiReason (\x y -> x {auiReason = y})

auiAtLens :: Lens' AllocationUnassignedInfo (Maybe Text)
auiAtLens = lens auiAt (\x y -> x {auiAt = y})

auiDetailsLens :: Lens' AllocationUnassignedInfo (Maybe Text)
auiDetailsLens = lens auiDetails (\x y -> x {auiDetails = y})

auiLastAllocationStatusLens :: Lens' AllocationUnassignedInfo (Maybe Text)
auiLastAllocationStatusLens = lens auiLastAllocationStatus (\x y -> x {auiLastAllocationStatus = y})

auiOtherLens :: Lens' AllocationUnassignedInfo Value
auiOtherLens = lens auiOther (\x y -> x {auiOther = y})

-- | Typed view of a single entry of the @decisions@ array carried by
-- 'aeDecisions'. Each entry carries the @decider@ name (e.g. @filter@,
-- @same_shard@, @awareness@), its @decision@ (@YES@\/@NO@\/@THROTTLE@),
-- a human-readable @explanation@, and an optional decider-specific
-- @details@ sub-object. Forward-compat keys survive in 'adOther'.
--
-- This shape matches the entries of both the legacy top-level
-- @decisions@ array and the modern nested
-- @node_allocation_decisions[].deciders@ list, so callers can decode
-- either with 'Data.Aeson.fromJSON' against this type.
data AllocationDecision = AllocationDecision
  { adDecider :: Maybe Text,
    adDecision :: Maybe Text,
    adExplanation :: Maybe Text,
    adDetails :: Maybe Value,
    adOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON AllocationDecision where
  parseJSON = withObject "AllocationDecision" $ \o ->
    AllocationDecision
      <$> o .:? "decider"
      <*> o .:? "decision"
      <*> o .:? "explanation"
      <*> o .:? "details"
      <*> pure (Object o)

instance ToJSON AllocationDecision where
  toJSON d =
    case adOther d of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "decider" .= adDecider d,
          "decision" .= adDecision d,
          "explanation" .= adExplanation d,
          "details" .= adDetails d
        ]

adDeciderLens :: Lens' AllocationDecision (Maybe Text)
adDeciderLens = lens adDecider (\x y -> x {adDecider = y})

adDecisionLens :: Lens' AllocationDecision (Maybe Text)
adDecisionLens = lens adDecision (\x y -> x {adDecision = y})

adExplanationLens :: Lens' AllocationDecision (Maybe Text)
adExplanationLens = lens adExplanation (\x y -> x {adExplanation = y})

adDetailsLens :: Lens' AllocationDecision (Maybe Value)
adDetailsLens = lens adDetails (\x y -> x {adDetails = y})

adOtherLens :: Lens' AllocationDecision Value
adOtherLens = lens adOther (\x y -> x {adOther = y})

-- | Decode the 'aeCurrentNode' blob into a typed 'AllocationCurrentNode'.
-- Returns 'Nothing' when the field is absent (e.g. for an unassigned
-- shard) or when the underlying 'Value' is not a JSON object.
aeCurrentNodeTyped :: AllocationExplanation -> Maybe AllocationCurrentNode
aeCurrentNodeTyped ex = aeCurrentNode ex >>= parseMaybe parseJSON

-- | Decode the 'aeUnassignedInfo' blob into a typed
-- 'AllocationUnassignedInfo'. Returns 'Nothing' when the field is
-- absent (e.g. for an assigned shard) or when the underlying 'Value'
-- is not a JSON object.
aeUnassignedInfoTyped :: AllocationExplanation -> Maybe AllocationUnassignedInfo
aeUnassignedInfoTyped ex = aeUnassignedInfo ex >>= parseMaybe parseJSON

-- | Decode the 'aeDecisions' blob into a typed list of
-- 'AllocationDecision'. Returns 'Nothing' when the field is absent or
-- when the underlying 'Value' is not a JSON array of objects.
aeDecisionsTyped :: AllocationExplanation -> Maybe [AllocationDecision]
aeDecisionsTyped ex = aeDecisions ex >>= parseMaybe parseJSON

-- --------------------------------------------------------------------------
-- Modern ES allocation diagnostics (can_* / node_allocation_decisions)
-- --------------------------------------------------------------------------
--
-- ES 7.x+ emits a richer top-level diagnostic set alongside the legacy
-- @decisions@ array: scalar @can_remain_on_current_node@,
-- @can_rebalance_cluster@, @can_rebalance_to_other_node@ and
-- @rebalance_explanation@ fields, plus a @node_allocation_decisions@
-- array whose entries each carry per-node diagnostics (node identity,
-- @node_decision@, @weight_ranking@) and a nested @deciders@ list. The
-- @deciders@ entries share their shape with the legacy top-level
-- @decisions@ entries, so they reuse 'AllocationDecision'.
--
-- The keys survive verbatim in 'aeOther'; the helpers below lift the
-- most useful ones into typed values via aeson.

-- | Typed view of a single entry of the @node_allocation_decisions@
-- array emitted by modern ES. For entries in this array the node
-- identifier appears under @node_id@ (modern ES\/OS) with @id@ as a
-- fallback for older ES shapes, and the display name appears under
-- @node_name@ with @name@ as a fallback. (This is the reverse
-- orientation from 'AllocationCurrentNode', whose @current_node@
-- sub-object prefers @id@\/@name@ — both orientations are intentional
-- and match what real ES responses emit for their respective
-- sub-objects.) The parser tries the primary key first then falls
-- back via the throwing '.:' accessor wrapped in 'Just' (a naive
-- @.?: \<|\> .:?@ would be dead code because @.?:@ always succeeds
-- with 'Nothing'). Forward-compat keys survive in 'nadOther'.
data NodeAllocationDecision = NodeAllocationDecision
  { nadNodeId :: Maybe Text,
    nadNodeName :: Maybe Text,
    nadTransportAddress :: Maybe Text,
    nadRoles :: Maybe Value,
    nadNodeAttributes :: Maybe Value,
    nadNodeDecision :: Maybe Text,
    nadWeightRanking :: Maybe Int,
    nadDeciders :: Maybe [AllocationDecision],
    nadOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON NodeAllocationDecision where
  parseJSON = withObject "NodeAllocationDecision" $ \o ->
    NodeAllocationDecision
      <$> resolveKey o "node_id" "id"
      <*> resolveKey o "node_name" "name"
      <*> o .:? "transport_address"
      <*> o .:? "roles"
      <*> o .:? "node_attributes"
      <*> o .:? "node_decision"
      <*> o .:? "weight_ranking"
      <*> o .:? "deciders"
      <*> pure (Object o)
    where
      resolveKey o primary fallback =
        (Just <$> o .: primary) <|> (Just <$> o .: fallback) <|> pure Nothing

instance ToJSON NodeAllocationDecision where
  toJSON d =
    case nadOther d of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "node_id" .= nadNodeId d,
          "node_name" .= nadNodeName d,
          "transport_address" .= nadTransportAddress d,
          "roles" .= nadRoles d,
          "node_attributes" .= nadNodeAttributes d,
          "node_decision" .= nadNodeDecision d,
          "weight_ranking" .= nadWeightRanking d,
          "deciders" .= nadDeciders d
        ]

nadNodeIdLens :: Lens' NodeAllocationDecision (Maybe Text)
nadNodeIdLens = lens nadNodeId (\x y -> x {nadNodeId = y})

nadNodeNameLens :: Lens' NodeAllocationDecision (Maybe Text)
nadNodeNameLens = lens nadNodeName (\x y -> x {nadNodeName = y})

nadTransportAddressLens :: Lens' NodeAllocationDecision (Maybe Text)
nadTransportAddressLens = lens nadTransportAddress (\x y -> x {nadTransportAddress = y})

nadRolesLens :: Lens' NodeAllocationDecision (Maybe Value)
nadRolesLens = lens nadRoles (\x y -> x {nadRoles = y})

nadNodeAttributesLens :: Lens' NodeAllocationDecision (Maybe Value)
nadNodeAttributesLens = lens nadNodeAttributes (\x y -> x {nadNodeAttributes = y})

nadNodeDecisionLens :: Lens' NodeAllocationDecision (Maybe Text)
nadNodeDecisionLens = lens nadNodeDecision (\x y -> x {nadNodeDecision = y})

nadWeightRankingLens :: Lens' NodeAllocationDecision (Maybe Int)
nadWeightRankingLens = lens nadWeightRanking (\x y -> x {nadWeightRanking = y})

nadDecidersLens :: Lens' NodeAllocationDecision (Maybe [AllocationDecision])
nadDecidersLens = lens nadDeciders (\x y -> x {nadDeciders = y})

nadOtherLens :: Lens' NodeAllocationDecision Value
nadOtherLens = lens nadOther (\x y -> x {nadOther = y})

-- | Extract the @can_remain_on_current_node@ scalar from the
-- 'aeOther' blob. Returns 'Nothing' when the key is absent or the
-- 'aeOther' blob is not a JSON object.
aeCanRemainOnCurrentNodeTyped :: AllocationExplanation -> Maybe Text
aeCanRemainOnCurrentNodeTyped ex = aeKey ex "can_remain_on_current_node"

-- | Extract the @can_rebalance_cluster@ scalar from the 'aeOther' blob.
-- Returns 'Nothing' when the key is absent or the 'aeOther' blob is not
-- a JSON object.
aeCanRebalanceClusterTyped :: AllocationExplanation -> Maybe Text
aeCanRebalanceClusterTyped ex = aeKey ex "can_rebalance_cluster"

-- | Extract the @can_rebalance_to_other_node@ scalar from the 'aeOther'
-- blob. Returns 'Nothing' when the key is absent or the 'aeOther' blob
-- is not a JSON object.
aeCanRebalanceToOtherNodeTyped :: AllocationExplanation -> Maybe Text
aeCanRebalanceToOtherNodeTyped ex = aeKey ex "can_rebalance_to_other_node"

-- | Extract the @rebalance_explanation@ scalar from the 'aeOther' blob.
-- Returns 'Nothing' when the key is absent or the 'aeOther' blob is not
-- a JSON object.
aeRebalanceExplanationTyped :: AllocationExplanation -> Maybe Text
aeRebalanceExplanationTyped ex = aeKey ex "rebalance_explanation"

-- | Decode the @node_allocation_decisions@ array from the 'aeOther' blob
-- into a typed list of 'NodeAllocationDecision'. Returns 'Nothing' when
-- the key is absent or the underlying 'Value' is not a JSON array of
-- objects.
aeNodeAllocationDecisionsTyped :: AllocationExplanation -> Maybe [NodeAllocationDecision]
aeNodeAllocationDecisionsTyped ex = aeKey ex "node_allocation_decisions" >>= parseMaybe parseJSON

-- | Project a single key from the 'aeOther' blob as a decoded value.
-- Returns 'Nothing' when 'aeOther' is not a JSON object or the key is
-- missing. Used by the @aeCanRemainOnCurrentNodeTyped@,
-- @aeCanRebalanceClusterTyped@, @aeCanRebalanceToOtherNodeTyped@,
-- @aeRebalanceExplanationTyped@ and @aeNodeAllocationDecisionsTyped@
-- helpers above.
aeKey :: (FromJSON a) => AllocationExplanation -> Key -> Maybe a
aeKey ex key =
  case aeOther ex of
    Object o -> KM.lookup key o >>= parseMaybe parseJSON
    _ -> Nothing

-- | Merge typed @(key, value)@ pairs into a 'KM.KeyMap', dropping
-- @Null@ values (matching 'omitNulls' semantics). Typed pairs whose
-- value is non-@Null@ take precedence over stale duplicates in the
-- @*Other@ blob so round-trips overwrite the verbatim entries with the
-- typed projections; @Null@ typed values defer to the blob so that
-- round-trips preserve keys the typed record omits. Mirrors the helper
-- in
-- "Database.Bloodhound.Internal.Versions.Common.Types.PendingTask".
mergeIgnoringNulls :: [(Key, Value)] -> KM.KeyMap Value -> KM.KeyMap Value
mergeIgnoringNulls kvs o = KM.union (KM.fromList (filter notNull kvs)) o
  where
    notNull (_, Null) = False
    notNull _ = True
