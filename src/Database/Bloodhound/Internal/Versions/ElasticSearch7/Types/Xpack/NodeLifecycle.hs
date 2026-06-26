{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.NodeLifecycle
--
-- Response type for @GET /_nodes/lifecycle@. The endpoint is an
-- X-Pack-gated metric under @/_nodes@ that surfaces per-node
-- data-tier lifecycle state (used by ILM\/DLM\/searchable-snapshots).
--
-- /Important caveat:/ on a cluster running the free /basic/ license
-- (the configuration used to live-verify the other endpoints in this
-- @Xpack@ subtree), the endpoint returns @200@ with an empty @nodes@
-- map — basic license does not expose per-node lifecycle state. The
-- per-node value shape modelled here (@'NodeLifecycleInfo' = 'Value'@)
-- is therefore derived from the ES 7.17 documentation rather than
-- observed on the wire. Callers that need full type safety should
-- re-validate against an ES 7.17 cluster with a platinum\/enterprise
-- (or trial) license enabled.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cluster-nodes-info.html>
-- (the @_nodes@ family).
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.NodeLifecycle
  ( -- * Response
    NodeLifecycleResponse (..),
    NodeLifecycleInfo,

    -- * URI parameters
    NodeLifecycleOptions (..),
    defaultNodeLifecycleOptions,
    nodeLifecycleOptionsParams,

    -- * Optics
    nlrClusterNameLens,
    nlrNodesLens,
    nloMasterTimeoutLens,
    nloTimeoutLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Optics.Lens

-- | Per-node lifecycle payload. Modelled as a type alias for 'Value'
-- because the live basic-license response returns an empty @nodes@
-- map and the ES docs do not commit to a stable per-field shape.
-- Callers should narrow the 'Value' for the specific lifecycle field
-- they care about (e.g. @data_lifecycle@, @storage_watermarks@).
type NodeLifecycleInfo = Value

-- | Top-level response body of @GET /_nodes/lifecycle@. Mirrors the
-- shape of 'Database.Bloodhound.Internal.Versions.Common.Types.Nodes.NodesInfo':
-- a per-node map keyed by node id, plus the cluster name. The
-- @nodes@ map is empty on the basic-license cluster used to
-- live-verify the other endpoints in this module — see the module
-- header for the implications.
data NodeLifecycleResponse = NodeLifecycleResponse
  { -- | @cluster_name@ — name of the cluster, as configured in
    -- @cluster.name@.
    nlrClusterName :: Maybe Text,
    -- | @nodes@ — per-node lifecycle state, keyed by node id. The map
    -- is empty when the cluster's license does not entitle it to the
    -- feature.
    nlrNodes :: KeyMap NodeLifecycleInfo
  }
  deriving stock (Eq, Show)

instance FromJSON NodeLifecycleResponse where
  parseJSON = withObject "NodeLifecycleResponse" $ \o ->
    NodeLifecycleResponse
      <$> o .:? "cluster_name"
      <*> (o .:? "nodes" .!= mempty)

instance ToJSON NodeLifecycleResponse where
  toJSON NodeLifecycleResponse {..} =
    object $
      catMaybes
        [ ("cluster_name" .=) <$> nlrClusterName,
          Just ("nodes" .= nlrNodes)
        ]

-- Lenses for NodeLifecycleResponse

nlrClusterNameLens :: Lens' NodeLifecycleResponse (Maybe Text)
nlrClusterNameLens =
  lens nlrClusterName (\x y -> x {nlrClusterName = y})

nlrNodesLens :: Lens' NodeLifecycleResponse (KeyMap NodeLifecycleInfo)
nlrNodesLens = lens nlrNodes (\x y -> x {nlrNodes = y})

-- | URI parameters accepted by @GET /_nodes/lifecycle@.
data NodeLifecycleOptions = NodeLifecycleOptions
  { -- | @master_timeout@ — how long to wait for the master node.
    nloMasterTimeout :: Maybe Text,
    -- | @timeout@ — overall request timeout.
    nloTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'NodeLifecycleOptions' with every parameter set to 'Nothing',
-- which delegates to the server default.
defaultNodeLifecycleOptions :: NodeLifecycleOptions
defaultNodeLifecycleOptions =
  NodeLifecycleOptions
    { nloMasterTimeout = Nothing,
      nloTimeout = Nothing
    }

-- | Render 'NodeLifecycleOptions' as a @(key, value)@ list suitable
-- for 'withQueries'.
nodeLifecycleOptionsParams :: NodeLifecycleOptions -> [(Text, Maybe Text)]
nodeLifecycleOptionsParams NodeLifecycleOptions {..} =
  catMaybes
    [ ("master_timeout",) . Just <$> nloMasterTimeout,
      ("timeout",) . Just <$> nloTimeout
    ]

-- Lenses for NodeLifecycleOptions

nloMasterTimeoutLens :: Lens' NodeLifecycleOptions (Maybe Text)
nloMasterTimeoutLens =
  lens nloMasterTimeout (\x y -> x {nloMasterTimeout = y})

nloTimeoutLens :: Lens' NodeLifecycleOptions (Maybe Text)
nloTimeoutLens = lens nloTimeout (\x y -> x {nloTimeout = y})
