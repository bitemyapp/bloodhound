{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.ClusterState
  ( ClusterState (..),
    ClusterStateNode (..),
    ClusterStateMetadata (..),
    ClusterStateRoutingTable (..),

    -- * Optics
    clusterStateClusterNameLens,
    clusterStateClusterUuidLens,
    clusterStateVersionLens,
    clusterStateStateUuidLens,
    clusterStateMasterNodeLens,
    clusterStateNodesLens,
    clusterStateMetadataLens,
    clusterStateRoutingTableLens,
  )
where

import Data.Aeson
import Data.HashMap.Strict (HashMap)
import Database.Bloodhound.Internal.Utils.Imports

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
