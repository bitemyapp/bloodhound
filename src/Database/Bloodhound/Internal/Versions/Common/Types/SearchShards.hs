{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.SearchShards
--
-- Request and response types for the @POST \/{indices}\/_search_shards@
-- endpoint (also reachable via @GET@), which returns the shards and
-- nodes that a search /would/ be executed against — without running
-- the search itself. Useful for understanding routing, preference and
-- replica choice ahead of issuing the actual search.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/search-shards.html>
-- and
-- <https://docs.opensearch.org/latest/api-reference/search/"/>.
module Database.Bloodhound.Internal.Versions.Common.Types.SearchShards
  ( -- * Response
    SearchShardsResponse (..),
    SearchShardsNode (..),
    SearchShardsShard (..),
    SearchShardsState (..),

    -- * URI parameters
    SearchShardsOptions (..),
    defaultSearchShardsOptions,
    searchShardsOptionsParams,

    -- * Optics
    searchShardsResponseNodesLens,
    searchShardsResponseIndicesLens,
    searchShardsResponseShardsLens,
    searchShardsNodeNameLens,
    searchShardsNodeEphemeralIdLens,
    searchShardsNodeTransportAddressLens,
    searchShardsNodeHostLens,
    searchShardsNodeIpLens,
    searchShardsNodeAttributesLens,
    searchShardsNodeRolesLens,
    searchShardsNodeOtherLens,
    searchShardsShardIndexLens,
    searchShardsShardNodeLens,
    searchShardsShardPrimaryLens,
    searchShardsShardShardLens,
    searchShardsShardStateLens,
    searchShardsShardRelocatingNodeLens,
    searchShardsShardAllocationIdLens,
    searchShardsShardOtherLens,
    sshoAllowNoIndicesLens,
    sshoExpandWildcardsLens,
    sshoIgnoreUnavailableLens,
    sshoLocalLens,
    sshoMasterTimeoutLens,
    sshoPreferenceLens,
    sshoRoutingLens,
  )
where

import Data.Aeson
import Data.Aeson.Key qualified as AK
import Data.Aeson.KeyMap qualified as X
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports (showText, typeMismatch)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Search
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( TimeUnits,
    timeUnitsSuffix,
  )
import Optics.Lens

-- | Top-level response body for @/{indices}/_search_shards@. The
-- @nodes@ map is keyed by node id (an opaque ES-generated string) and
-- is empty when no shards would be touched (e.g. the requested index
-- does not exist or no shard copies are currently assigned). The
-- @indices@ map is keyed by index name; ES currently emits an empty
-- object per index but the value is kept as a 'Value' so future
-- index-level metadata is preserved rather than rejected. The
-- @shards@ array is /nested/: each outer element corresponds to one
-- shard number, and the inner array lists every copy of that shard
-- (primary followed by any assigned replicas) that the search would
-- be routed to.
data SearchShardsResponse = SearchShardsResponse
  { searchShardsResponseNodes :: M.Map Text SearchShardsNode,
    searchShardsResponseIndices :: M.Map IndexName Value,
    searchShardsResponseShards :: [[SearchShardsShard]]
  }
  deriving stock (Eq, Show)

instance FromJSON SearchShardsResponse where
  parseJSON = withObject "SearchShardsResponse" $ \o -> do
    nodes <- o .:? "nodes" .!= M.empty
    indices <- o .:? "indices" .!= M.empty
    shards <- o .:? "shards" .!= []
    pure $
      SearchShardsResponse
        { searchShardsResponseNodes = nodes,
          searchShardsResponseIndices = indices,
          searchShardsResponseShards = shards
        }

searchShardsResponseNodesLens ::
  Lens' SearchShardsResponse (M.Map Text SearchShardsNode)
searchShardsResponseNodesLens =
  lens searchShardsResponseNodes (\x y -> x {searchShardsResponseNodes = y})

searchShardsResponseIndicesLens ::
  Lens' SearchShardsResponse (M.Map IndexName Value)
searchShardsResponseIndicesLens =
  lens searchShardsResponseIndices (\x y -> x {searchShardsResponseIndices = y})

searchShardsResponseShardsLens ::
  Lens' SearchShardsResponse [[SearchShardsShard]]
searchShardsResponseShardsLens =
  lens searchShardsResponseShards (\x y -> x {searchShardsResponseShards = y})

-- | Per-node metadata emitted under the @nodes@ map. ES emits a
-- richer set of fields than OpenSearch; the typed subset below is the
-- union of both, with anything else preserved verbatim in
-- 'searchShardsNodeOther' (mirroring 'ShardStoreNode.shardStoreNodeOther').
data SearchShardsNode = SearchShardsNode
  { searchShardsNodeName :: Maybe Text,
    searchShardsNodeEphemeralId :: Maybe Text,
    searchShardsNodeTransportAddress :: Maybe Text,
    searchShardsNodeHost :: Maybe Text,
    searchShardsNodeIp :: Maybe Text,
    searchShardsNodeAttributes :: Maybe (M.Map Text Text),
    searchShardsNodeRoles :: Maybe [Text],
    searchShardsNodeOther :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON SearchShardsNode where
  parseJSON = withObject "SearchShardsNode" parse
    where
      knownKeys =
        [ "name",
          "ephemeral_id",
          "transport_address",
          "host",
          "ip",
          "attributes",
          "roles"
        ]
      parse o = do
        name <- o .:? "name"
        ephemeralId <- o .:? "ephemeral_id"
        transportAddress <- o .:? "transport_address"
        host <- o .:? "host"
        ip <- o .:? "ip"
        attributes <- o .:? "attributes"
        roles <- o .:? "roles"
        let other =
              case X.filterWithKey (\k _ -> AK.toText k `notElem` knownKeys) o of
                km | X.null km -> Nothing
                km -> Just (Object km)
        pure $
          SearchShardsNode
            name
            ephemeralId
            transportAddress
            host
            ip
            attributes
            roles
            other

searchShardsNodeNameLens :: Lens' SearchShardsNode (Maybe Text)
searchShardsNodeNameLens =
  lens searchShardsNodeName (\x y -> x {searchShardsNodeName = y})

searchShardsNodeEphemeralIdLens :: Lens' SearchShardsNode (Maybe Text)
searchShardsNodeEphemeralIdLens =
  lens searchShardsNodeEphemeralId (\x y -> x {searchShardsNodeEphemeralId = y})

searchShardsNodeTransportAddressLens :: Lens' SearchShardsNode (Maybe Text)
searchShardsNodeTransportAddressLens =
  lens
    searchShardsNodeTransportAddress
    (\x y -> x {searchShardsNodeTransportAddress = y})

searchShardsNodeHostLens :: Lens' SearchShardsNode (Maybe Text)
searchShardsNodeHostLens =
  lens searchShardsNodeHost (\x y -> x {searchShardsNodeHost = y})

searchShardsNodeIpLens :: Lens' SearchShardsNode (Maybe Text)
searchShardsNodeIpLens =
  lens searchShardsNodeIp (\x y -> x {searchShardsNodeIp = y})

searchShardsNodeAttributesLens :: Lens' SearchShardsNode (Maybe (M.Map Text Text))
searchShardsNodeAttributesLens =
  lens searchShardsNodeAttributes (\x y -> x {searchShardsNodeAttributes = y})

searchShardsNodeRolesLens :: Lens' SearchShardsNode (Maybe [Text])
searchShardsNodeRolesLens =
  lens searchShardsNodeRoles (\x y -> x {searchShardsNodeRoles = y})

searchShardsNodeOtherLens :: Lens' SearchShardsNode (Maybe Value)
searchShardsNodeOtherLens =
  lens searchShardsNodeOther (\x y -> x {searchShardsNodeOther = y})

-- | The @state@ of a shard copy within the routing table, as emitted
-- by @/_search_shards@. ES documents @INITIALIZING@, @RELOCATING@,
-- @STARTED@ and @UNASSIGNED@; OpenSearch emits the same set. Unknown
-- values (present or future) round-trip through 'SearchShardsStateOther'.
data SearchShardsState
  = SearchShardsStateInitializing
  | SearchShardsStateRelocating
  | SearchShardsStateStarted
  | SearchShardsStateUnassigned
  | SearchShardsStateOther Text
  deriving stock (Eq, Show)

instance FromJSON SearchShardsState where
  parseJSON (String "INITIALIZING") = pure SearchShardsStateInitializing
  parseJSON (String "RELOCATING") = pure SearchShardsStateRelocating
  parseJSON (String "STARTED") = pure SearchShardsStateStarted
  parseJSON (String "UNASSIGNED") = pure SearchShardsStateUnassigned
  parseJSON (String other) = pure $ SearchShardsStateOther other
  parseJSON other = typeMismatch "SearchShardsState" other

instance ToJSON SearchShardsState where
  toJSON SearchShardsStateInitializing = String "INITIALIZING"
  toJSON SearchShardsStateRelocating = String "RELOCATING"
  toJSON SearchShardsStateStarted = String "STARTED"
  toJSON SearchShardsStateUnassigned = String "UNASSIGNED"
  toJSON (SearchShardsStateOther t) = String t

-- | A single shard copy that the search would touch. The @node@ field
-- is the routing-table node id (a key of 'searchShardsResponseNodes'),
-- or 'Nothing' when the shard is currently unassigned. The
-- @relocating_node@ is non-null only while a shard copy is in flight
-- between two nodes. The @allocation_id@ object is server-shaped
-- (e.g. @{"id": "..."}@) and kept as a 'Map' for forward-compat. Any
-- future sibling field the parser does not know about is preserved
-- verbatim in 'searchShardsShardOther'.
data SearchShardsShard = SearchShardsShard
  { searchShardsShardIndex :: IndexName,
    searchShardsShardNode :: Maybe Text,
    searchShardsShardPrimary :: Bool,
    searchShardsShardShard :: Int,
    searchShardsShardState :: SearchShardsState,
    searchShardsShardRelocatingNode :: Maybe Text,
    searchShardsShardAllocationId :: Maybe (M.Map Text Text),
    searchShardsShardOther :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON SearchShardsShard where
  parseJSON = withObject "SearchShardsShard" parse
    where
      knownKeys =
        [ "index",
          "node",
          "primary",
          "shard",
          "state",
          "relocating_node",
          "allocation_id"
        ]
      parse o = do
        index <- o .: "index"
        node <- o .:? "node"
        primary <- o .:? "primary" .!= False
        shard <- o .:? "shard" .!= 0
        state <- o .: "state"
        relocatingNode <- o .:? "relocating_node"
        allocationId <- o .:? "allocation_id"
        let other =
              case X.filterWithKey (\k _ -> AK.toText k `notElem` knownKeys) o of
                km | X.null km -> Nothing
                km -> Just (Object km)
        pure $
          SearchShardsShard
            index
            node
            primary
            shard
            state
            relocatingNode
            allocationId
            other

searchShardsShardIndexLens :: Lens' SearchShardsShard IndexName
searchShardsShardIndexLens =
  lens searchShardsShardIndex (\x y -> x {searchShardsShardIndex = y})

searchShardsShardNodeLens :: Lens' SearchShardsShard (Maybe Text)
searchShardsShardNodeLens =
  lens searchShardsShardNode (\x y -> x {searchShardsShardNode = y})

searchShardsShardPrimaryLens :: Lens' SearchShardsShard Bool
searchShardsShardPrimaryLens =
  lens searchShardsShardPrimary (\x y -> x {searchShardsShardPrimary = y})

searchShardsShardShardLens :: Lens' SearchShardsShard Int
searchShardsShardShardLens =
  lens searchShardsShardShard (\x y -> x {searchShardsShardShard = y})

searchShardsShardStateLens :: Lens' SearchShardsShard SearchShardsState
searchShardsShardStateLens =
  lens searchShardsShardState (\x y -> x {searchShardsShardState = y})

searchShardsShardRelocatingNodeLens ::
  Lens' SearchShardsShard (Maybe Text)
searchShardsShardRelocatingNodeLens =
  lens
    searchShardsShardRelocatingNode
    (\x y -> x {searchShardsShardRelocatingNode = y})

searchShardsShardAllocationIdLens ::
  Lens' SearchShardsShard (Maybe (M.Map Text Text))
searchShardsShardAllocationIdLens =
  lens
    searchShardsShardAllocationId
    (\x y -> x {searchShardsShardAllocationId = y})

searchShardsShardOtherLens :: Lens' SearchShardsShard (Maybe Value)
searchShardsShardOtherLens =
  lens searchShardsShardOther (\x y -> x {searchShardsShardOther = y})

-- | URI parameters accepted by @/{indices}/_search_shards@:
-- @allow_no_indices@, @expand_wildcards@ (comma-joined on the wire),
-- @ignore_unavailable@, @local@ (deprecated but still accepted —
-- returns only information from the local node), @master_timeout@ (an
-- @(units, magnitude)@ pair rendered via 'timeUnitsSuffix', e.g.
-- @('TimeUnitSeconds', 30)@ -> @30s@), @preference@ (the
-- routing-preference hint, e.g. @_only_local@, @_primary@,
-- @_shards:2,4@) and @routing@ (a custom routing value, comma-joined
-- when more than one). Every field is optional so
-- 'defaultSearchShardsOptions' renders to no query string at all —
-- byte-for-byte identical to a parameterless call.
data SearchShardsOptions = SearchShardsOptions
  { sshoAllowNoIndices :: Maybe Bool,
    sshoExpandWildcards :: Maybe [ExpandWildcards],
    sshoIgnoreUnavailable :: Maybe Bool,
    sshoLocal :: Maybe Bool,
    sshoMasterTimeout :: Maybe (TimeUnits, Word32),
    sshoPreference :: Maybe Text,
    sshoRouting :: Maybe [Text]
  }
  deriving stock (Eq, Show)

-- | 'SearchShardsOptions' with every parameter set to 'Nothing'.
-- Produces no query string, so a call made with this value is
-- byte-identical to a parameterless call.
defaultSearchShardsOptions :: SearchShardsOptions
defaultSearchShardsOptions =
  SearchShardsOptions
    { sshoAllowNoIndices = Nothing,
      sshoExpandWildcards = Nothing,
      sshoIgnoreUnavailable = Nothing,
      sshoLocal = Nothing,
      sshoMasterTimeout = Nothing,
      sshoPreference = Nothing,
      sshoRouting = Nothing
    }

sshoAllowNoIndicesLens :: Lens' SearchShardsOptions (Maybe Bool)
sshoAllowNoIndicesLens =
  lens sshoAllowNoIndices (\x y -> x {sshoAllowNoIndices = y})

sshoExpandWildcardsLens ::
  Lens' SearchShardsOptions (Maybe [ExpandWildcards])
sshoExpandWildcardsLens =
  lens sshoExpandWildcards (\x y -> x {sshoExpandWildcards = y})

sshoIgnoreUnavailableLens :: Lens' SearchShardsOptions (Maybe Bool)
sshoIgnoreUnavailableLens =
  lens sshoIgnoreUnavailable (\x y -> x {sshoIgnoreUnavailable = y})

sshoLocalLens :: Lens' SearchShardsOptions (Maybe Bool)
sshoLocalLens =
  lens sshoLocal (\x y -> x {sshoLocal = y})

sshoMasterTimeoutLens :: Lens' SearchShardsOptions (Maybe (TimeUnits, Word32))
sshoMasterTimeoutLens =
  lens sshoMasterTimeout (\x y -> x {sshoMasterTimeout = y})

sshoPreferenceLens :: Lens' SearchShardsOptions (Maybe Text)
sshoPreferenceLens =
  lens sshoPreference (\x y -> x {sshoPreference = y})

sshoRoutingLens :: Lens' SearchShardsOptions (Maybe [Text])
sshoRoutingLens =
  lens sshoRouting (\x y -> x {sshoRouting = y})

-- | Render 'SearchShardsOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultSearchShardsOptions' produces an empty list (and therefore
-- no query string).
searchShardsOptionsParams :: SearchShardsOptions -> [(Text, Maybe Text)]
searchShardsOptionsParams opts =
  catMaybes
    [ ("allow_no_indices",) . Just . boolText <$> sshoAllowNoIndices opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> sshoExpandWildcards opts,
      ("ignore_unavailable",) . Just . boolText <$> sshoIgnoreUnavailable opts,
      ("local",) . Just . boolText <$> sshoLocal opts,
      ("master_timeout",) . Just . renderDuration <$> sshoMasterTimeout opts,
      ("preference",) . Just <$> sshoPreference opts,
      ("routing",) . Just . renderRouting <$> sshoRouting opts
    ]
  where
    boolText True = "true"
    boolText False = "false"
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText
    renderRouting = T.intercalate ","
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
