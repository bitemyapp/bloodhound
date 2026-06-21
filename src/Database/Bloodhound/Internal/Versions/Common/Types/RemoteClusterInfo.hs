{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.RemoteClusterInfo
  ( -- * Remote cluster info
    RemoteClustersInfo (..),
    RemoteClusterInfo (..),
    RemoteClusterMode (..),

    -- * Optics
    remoteClustersInfoClustersLens,
    remoteClusterInfoSeedsLens,
    remoteClusterInfoConnectedLens,
    remoteClusterInfoNumNodesConnectedLens,
    remoteClusterInfoMaxConnectionsPerClusterLens,
    remoteClusterInfoModeLens,
    remoteClusterInfoSkipUnavailableLens,
    remoteClusterInfoOtherLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- | The top-level payload of @GET /_cluster/remote/info@ — an object
-- keyed by remote-cluster alias, each value describing one configured
-- remote cluster. A cluster with no remotes configured returns an
-- empty object (@{}@); 'remoteClustersInfoClusters' will then be
-- 'HM.empty'. Wrapping the map at the type level means callers cannot
-- accidentally treat the alias-keyed object as a single
-- 'RemoteClusterInfo'.
newtype RemoteClustersInfo = RemoteClustersInfo
  { remoteClustersInfoClusters :: HM.HashMap Text RemoteClusterInfo
  }
  deriving stock (Eq, Show)

-- | One entry of the @GET /_cluster/remote/info@ response — the
-- connection state of a single configured remote cluster. The typed
-- fields mirror the universally-present keys of the ES response;
-- anything else the server reports (e.g. @initial_connect_timeout@,
-- @proxy_address@, @server_name@, @has_proxy@, future additions) is
-- kept verbatim in 'remoteClusterInfoOther' so new ES fields decode
-- cleanly rather than failing the whole parser.
--
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-remote-info.html>)
data RemoteClusterInfo = RemoteClusterInfo
  { remoteClusterInfoSeeds :: [Text],
    remoteClusterInfoConnected :: Bool,
    remoteClusterInfoNumNodesConnected :: Int,
    remoteClusterInfoMaxConnectionsPerCluster :: Int,
    remoteClusterInfoMode :: Maybe RemoteClusterMode,
    remoteClusterInfoSkipUnavailable :: Maybe Bool,
    remoteClusterInfoOther :: Value
  }
  deriving stock (Eq, Show)

-- | The @mode@ ES reports for a remote cluster — @sniff@ (the
-- default, seeds are probed for the full node list) or @proxy@
-- (requests are tunnelled through a fixed @proxy_address@, since ES
-- 7.16). Kept as a closed enum because the docs fix the two values;
-- parse-fails on unknowns so a future third mode surfaces loudly
-- rather than being silently dropped.
data RemoteClusterMode
  = RemoteClusterModeSniff
  | RemoteClusterModeProxy
  deriving stock (Eq, Show)

instance FromJSON RemoteClusterMode where
  parseJSON = withText "RemoteClusterMode" $ \case
    "sniff" -> pure RemoteClusterModeSniff
    "proxy" -> pure RemoteClusterModeProxy
    other -> fail ("Invalid remote cluster mode: " <> T.unpack other)

instance ToJSON RemoteClusterMode where
  toJSON RemoteClusterModeSniff = String "sniff"
  toJSON RemoteClusterModeProxy = String "proxy"

remoteClustersInfoClustersLens :: Lens' RemoteClustersInfo (HM.HashMap Text RemoteClusterInfo)
remoteClustersInfoClustersLens =
  lens
    remoteClustersInfoClusters
    (\x y -> x {remoteClustersInfoClusters = y})

remoteClusterInfoSeedsLens :: Lens' RemoteClusterInfo [Text]
remoteClusterInfoSeedsLens = lens remoteClusterInfoSeeds (\x y -> x {remoteClusterInfoSeeds = y})

remoteClusterInfoConnectedLens :: Lens' RemoteClusterInfo Bool
remoteClusterInfoConnectedLens =
  lens remoteClusterInfoConnected (\x y -> x {remoteClusterInfoConnected = y})

remoteClusterInfoNumNodesConnectedLens :: Lens' RemoteClusterInfo Int
remoteClusterInfoNumNodesConnectedLens =
  lens
    remoteClusterInfoNumNodesConnected
    (\x y -> x {remoteClusterInfoNumNodesConnected = y})

remoteClusterInfoMaxConnectionsPerClusterLens :: Lens' RemoteClusterInfo Int
remoteClusterInfoMaxConnectionsPerClusterLens =
  lens
    remoteClusterInfoMaxConnectionsPerCluster
    (\x y -> x {remoteClusterInfoMaxConnectionsPerCluster = y})

remoteClusterInfoModeLens :: Lens' RemoteClusterInfo (Maybe RemoteClusterMode)
remoteClusterInfoModeLens =
  lens remoteClusterInfoMode (\x y -> x {remoteClusterInfoMode = y})

remoteClusterInfoSkipUnavailableLens :: Lens' RemoteClusterInfo (Maybe Bool)
remoteClusterInfoSkipUnavailableLens =
  lens
    remoteClusterInfoSkipUnavailable
    (\x y -> x {remoteClusterInfoSkipUnavailable = y})

remoteClusterInfoOtherLens :: Lens' RemoteClusterInfo Value
remoteClusterInfoOtherLens =
  lens remoteClusterInfoOther (\x y -> x {remoteClusterInfoOther = y})

instance FromJSON RemoteClusterInfo where
  parseJSON = withObject "RemoteClusterInfo" $ \o ->
    RemoteClusterInfo
      <$> o .:? "seeds" .!= []
      <*> o .:? "connected" .!= False
      <*> o .:? "num_nodes_connected" .!= 0
      <*> o .:? "max_connections_per_cluster" .!= 0
      <*> o .:? "mode"
      <*> o .:? "skip_unavailable"
      <*> pure (Object o)

instance ToJSON RemoteClusterInfo where
  toJSON rci =
    case remoteClusterInfoOther rci of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "seeds" .= remoteClusterInfoSeeds rci,
          "connected" .= remoteClusterInfoConnected rci,
          "num_nodes_connected" .= remoteClusterInfoNumNodesConnected rci,
          "max_connections_per_cluster" .= remoteClusterInfoMaxConnectionsPerCluster rci,
          "mode" .= remoteClusterInfoMode rci,
          "skip_unavailable" .= remoteClusterInfoSkipUnavailable rci
        ]

instance FromJSON RemoteClustersInfo where
  parseJSON = withObject "RemoteClustersInfo" $ \o ->
    RemoteClustersInfo <$> traverse parseJSON (KM.toHashMapText o)

instance ToJSON RemoteClustersInfo where
  toJSON (RemoteClustersInfo m) =
    Object (KM.fromHashMapText (toJSON <$> m))

mergeIgnoringNulls :: [(Key, Value)] -> KM.KeyMap Value -> KM.KeyMap Value
mergeIgnoringNulls kvs o = KM.union (KM.fromList (filter notNull kvs)) o
  where
    notNull (_, Null) = False
    notNull _ = True
