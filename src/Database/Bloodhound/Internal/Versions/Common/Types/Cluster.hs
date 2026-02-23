{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE LambdaCase #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Cluster
  ( -- * Cluster Health
    ClusterHealth (..),
    ClusterHealthStatus (..),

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
  )
where

import Data.Aeson
import Database.Bloodhound.Internal.Utils.Imports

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
