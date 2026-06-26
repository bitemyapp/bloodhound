{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.ReloadSearchAnalyzers
-- License : BSD-style (see the file LICENSE)
--
-- Types for the @POST \/{target}/_reload_search_analyzers@ endpoint,
-- shared verbatim by Elasticsearch (7.x\/8.x\/9.x) and OpenSearch
-- (1.x\/2.x\/3.x). See
--
--   * <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-reload-analyzers.html ES reload search analyzers docs>
--   * <https://docs.opensearch.org/latest/api-reference/index-apis/reload-search-analyzers/ OpenSearch reload search analyzers docs>
module Database.Bloodhound.Internal.Versions.Common.Types.ReloadSearchAnalyzers
  ( -- * Response types
    ReloadSearchAnalyzersResponse (..),
    ReloadDetail (..),

    -- * URI parameters
    ReloadSearchAnalyzersOptions (..),
    defaultReloadSearchAnalyzersOptions,
    reloadSearchAnalyzersOptionsParams,

    -- * Optics
    rsarShardsLens,
    rsarReloadDetailsLens,
    rdIndexLens,
    rdReloadedAnalyzersLens,
    rdReloadedNodeIdsLens,
    rsaoAllowNoIndicesLens,
    rsaoExpandWildcardsLens,
    rsaoIgnoreUnavailableLens,
  )
where

import Data.Aeson
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName,
    unIndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
  ( ShardResult,
  )

-- | Top-level response of @POST \/{target}/_reload_search_analyzers@.
-- The @_shards@ object summarises the per-node reload broadcast (its
-- @total@ may exceed the index shard count, since the reload runs once
-- per node hosting a shard). The @reload_details@ array carries one
-- entry per concrete index whose analyzers were actually reloaded.
data ReloadSearchAnalyzersResponse = ReloadSearchAnalyzersResponse
  { -- | Per-node reload broadcast summary. Reuses the canonical
    -- 'ShardResult' / @_shards@ envelope type shared with 'flushIndex'
    -- and friends.
    rsarShards :: ShardResult,
    -- | One entry per index whose search analyzers were reloaded.
    -- Parsed leniently as the empty list when the server omits the
    -- key (e.g. when no analyzer was eligible for reload).
    rsarReloadDetails :: [ReloadDetail]
  }
  deriving stock (Eq, Show)

instance FromJSON ReloadSearchAnalyzersResponse where
  parseJSON = withObject "ReloadSearchAnalyzersResponse" $ \o ->
    ReloadSearchAnalyzersResponse
      <$> o
        .: "_shards"
      <*> o
        .:? "reload_details"
        .!= []

instance ToJSON ReloadSearchAnalyzersResponse where
  toJSON ReloadSearchAnalyzersResponse {..} =
    object
      [ "_shards" .= rsarShards,
        "reload_details" .= rsarReloadDetails
      ]

-- | One element of the @reload_details@ array. Reports which search
-- analyzers were reloaded for a given index and the node ids on which
-- the reload took effect.
data ReloadDetail = ReloadDetail
  { -- | Index whose analyzers were reloaded.
    rdIndex :: IndexName,
    -- | Names of the search analyzers that picked up new resources
    -- (typically updateable @synonym@\/@synonym_graph@ filters).
    rdReloadedAnalyzers :: [Text],
    -- | Node ids on which the analyzer resources were reloaded.
    rdReloadedNodeIds :: [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON ReloadDetail where
  parseJSON = withObject "ReloadDetail" $ \o ->
    ReloadDetail
      <$> o
        .: "index"
      <*> o
        .:? "reloaded_analyzers"
        .!= []
      <*> o
        .:? "reloaded_node_ids"
        .!= []

instance ToJSON ReloadDetail where
  toJSON ReloadDetail {..} =
    object
      [ "index" .= unIndexName rdIndex,
        "reloaded_analyzers" .= rdReloadedAnalyzers,
        "reloaded_node_ids" .= rdReloadedNodeIds
      ]

-- Lenses for ReloadSearchAnalyzersResponse

rsarShardsLens :: Lens' ReloadSearchAnalyzersResponse ShardResult
rsarShardsLens = lens rsarShards (\x y -> x {rsarShards = y})

rsarReloadDetailsLens :: Lens' ReloadSearchAnalyzersResponse [ReloadDetail]
rsarReloadDetailsLens =
  lens rsarReloadDetails (\x y -> x {rsarReloadDetails = y})

-- Lenses for ReloadDetail

rdIndexLens :: Lens' ReloadDetail IndexName
rdIndexLens = lens rdIndex (\x y -> x {rdIndex = y})

rdReloadedAnalyzersLens :: Lens' ReloadDetail [Text]
rdReloadedAnalyzersLens =
  lens rdReloadedAnalyzers (\x y -> x {rdReloadedAnalyzers = y})

rdReloadedNodeIdsLens :: Lens' ReloadDetail [Text]
rdReloadedNodeIdsLens =
  lens rdReloadedNodeIds (\x y -> x {rdReloadedNodeIds = y})

-- | URI parameters accepted by @POST \/{target}/_reload_search_analyzers@.
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-reload-analyzers.html>.
-- Every field is 'Maybe'; 'defaultReloadSearchAnalyzersOptions' leaves
-- them all @Nothing@, which emits no query string.
data ReloadSearchAnalyzersOptions = ReloadSearchAnalyzersOptions
  { -- | @ignore_unavailable@ — return an error if the request targets a
    -- missing or closed index.
    rsaoIgnoreUnavailable :: Maybe Bool,
    -- | @allow_no_indices@ — short-circuit if no concrete index matches.
    rsaoAllowNoIndices :: Maybe Bool,
    -- | @expand_wildcards@ — wildcard-pattern expansion policy. Reuses
    -- the 'ExpandWildcards' sum type shared across the index APIs.
    rsaoExpandWildcards :: Maybe (NonEmpty ExpandWildcards)
  }
  deriving stock (Eq, Show)

-- | 'ReloadSearchAnalyzersOptions' with every field @Nothing@. Emits an
-- empty query string, preserving the wire behaviour of the
-- parameterless @POST \/{target}/_reload_search_analyzers@.
defaultReloadSearchAnalyzersOptions :: ReloadSearchAnalyzersOptions
defaultReloadSearchAnalyzersOptions =
  ReloadSearchAnalyzersOptions
    { rsaoIgnoreUnavailable = Nothing,
      rsaoAllowNoIndices = Nothing,
      rsaoExpandWildcards = Nothing
    }

-- | Render a 'ReloadSearchAnalyzersOptions' record as a @(key, value)@
-- list suitable for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'. 'Nothing'
-- fields are omitted, so 'defaultReloadSearchAnalyzersOptions' produces
-- an empty list (and therefore no query string).
reloadSearchAnalyzersOptionsParams ::
  ReloadSearchAnalyzersOptions ->
  [(Text, Maybe Text)]
reloadSearchAnalyzersOptionsParams ReloadSearchAnalyzersOptions {..} =
  catMaybes
    [ ("ignore_unavailable",) . Just . boolText <$> rsaoIgnoreUnavailable,
      ("allow_no_indices",) . Just . boolText <$> rsaoAllowNoIndices,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> rsaoExpandWildcards
    ]
  where
    boolText True = "true"
    boolText False = "false"
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList

-- Lenses for ReloadSearchAnalyzersOptions

rsaoIgnoreUnavailableLens :: Lens' ReloadSearchAnalyzersOptions (Maybe Bool)
rsaoIgnoreUnavailableLens =
  lens rsaoIgnoreUnavailable (\x y -> x {rsaoIgnoreUnavailable = y})

rsaoAllowNoIndicesLens :: Lens' ReloadSearchAnalyzersOptions (Maybe Bool)
rsaoAllowNoIndicesLens =
  lens rsaoAllowNoIndices (\x y -> x {rsaoAllowNoIndices = y})

rsaoExpandWildcardsLens ::
  Lens' ReloadSearchAnalyzersOptions (Maybe (NonEmpty ExpandWildcards))
rsaoExpandWildcardsLens =
  lens rsaoExpandWildcards (\x y -> x {rsaoExpandWildcards = y})
