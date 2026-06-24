{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.Common.Types.PointInTime
  ( PointInTime (..),
    pointInTimeIdLens,
    pointInTimeKeepAliveLens,
    PITSummary (..),
    pitSummaryIdLens,
    pitSummaryKeepAliveLens,

    -- * Summaries
    PITSummary (..),
    pitSummaryIdLens,
    pitSummaryKeepAliveLens,

    -- * URI parameters
    PITOptions (..),
    defaultPITOptions,
    pitOptionsParams,
    osPITOptionsParams,

    -- * Request body
    OpenPointInTimeBody (..),
    defaultOpenPointInTimeBody,

    -- * Optics
    pitoRoutingLens,
    pitoPreferenceLens,
    pitoExpandWildcardsLens,
    pitoTargetLens,
    pitoAllowPartialPITCreationLens,
    pitoIgnoreUnavailableLens,
    pitoAllowPartialSearchResultsLens,
    pitoMaxConcurrentShardRequestsLens,
    pitBodyIndexFilterLens,
  )
where

import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.KeepAlive (KeepAlive)
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Query)

data PointInTime = PointInTime
  { pointInTimeId :: Text,
    pointInTimeKeepAlive :: Maybe KeepAlive
  }
  deriving stock (Eq, Show)

instance ToJSON PointInTime where
  toJSON PointInTime {..} =
    object $
      ("id" .= pointInTimeId)
        : catMaybes
          [ ("keep_alive" .=) <$> pointInTimeKeepAlive
          ]

instance FromJSON PointInTime where
  parseJSON (Object o) = PointInTime <$> o .: "id" <*> o .:? "keep_alive"
  parseJSON x = typeMismatch "PointInTime" x

pointInTimeIdLens :: Lens' PointInTime Text
pointInTimeIdLens = lens pointInTimeId (\x y -> x {pointInTimeId = y})

pointInTimeKeepAliveLens :: Lens' PointInTime (Maybe KeepAlive)
pointInTimeKeepAliveLens = lens pointInTimeKeepAlive (\x y -> x {pointInTimeKeepAlive = y})

-- | /Point-in-time summary/ returned by the dynamic 'listAllPITs'
-- dispatcher. Elasticsearch 7\/8 (@GET /_pit@, rendering @keep_alive@ as
-- a @<n><unit>@ string) and OpenSearch 2\/3
-- (@GET /_search/point_in_time/_all@, reporting @keep_alive@ as a
-- millisecond count) surface the id and, when the server emits it, the
-- remaining @keep_alive@; the latter is parsed into a 'KeepAlive', so
-- the keep-alive field is 'Maybe' (the spec only requires @id@ on a
-- 'PointInTimeReference'; @keep_alive@ is optional and may be absent).
--
-- Per-backend guarantees:
--
-- * For the ElasticSearch backends that expose a list operation
--   (7.16+, 8.x) 'pitSummaryKeepAlive' is 'Just' when the server
--   reports the remaining keep-alive and 'Nothing' when it omits the
--   field — callers must defend against 'Nothing'. Elasticsearch 9
--   removed @GET /_pit@ (the server returns @405@ with
--   @Allow: POST,DELETE@), so the dynamic dispatcher throws for ES9
--   rather than returning a 'PITSummary'.
-- * For OpenSearch 2 and 3 it is always 'Just' (the list-all-PITs
--   response reports @keep_alive@ as a millisecond count).
data PITSummary = PITSummary
  { pitSummaryId :: Text,
    pitSummaryKeepAlive :: Maybe KeepAlive
  }
  deriving stock (Eq, Show)

pitSummaryIdLens :: Lens' PITSummary Text
pitSummaryIdLens = lens pitSummaryId (\x y -> x {pitSummaryId = y})

pitSummaryKeepAliveLens :: Lens' PITSummary (Maybe KeepAlive)
pitSummaryKeepAliveLens = lens pitSummaryKeepAlive (\x y -> x {pitSummaryKeepAlive = y})

-- | URI parameters accepted by the open-point-in-time endpoints.
--
-- Each field maps 1:1 to a query-string parameter of
-- @POST /<index>/_pit@ (Elasticsearch 7.10+, see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/point-in-time-api.html>)
-- and\/or
-- @POST /<index>/_search/point_in_time@ (OpenSearch 2+, see
-- <https://docs.opensearch.org/latest/search-plugins/point-in-time/#create-a-pit>).
--
-- The fields fall into three tiers, so each backend only emits the
-- parameters it documents (see 'pitOptionsParams' for Elasticsearch
-- and 'osPITOptionsParams' for OpenSearch):
--
--  * 'pitoRouting', 'pitoPreference', 'pitoExpandWildcards' — accepted
--    by both Elasticsearch and OpenSearch.
--  * 'pitoIgnoreUnavailable', 'pitoAllowPartialSearchResults',
--    'pitoMaxConcurrentShardRequests' — /Elasticsearch only/. Dropped
--    by the OpenSearch request builders. Note that
--    'pitoAllowPartialSearchResults' (ES @allow_partial_search_results@)
--    is distinct from the OpenSearch-only
--    'pitoAllowPartialPITCreation' (@allow_partial_pit_creation@).
--  * 'pitoTarget', 'pitoAllowPartialPITCreation' — /OpenSearch only/.
--    Dropped by the Elasticsearch request builders.
--
-- Field shapes mirror
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Count.CountOptions'
-- where the parameter exists on both endpoints, so callers can reuse
-- the same values across count and PIT.
data PITOptions = PITOptions
  { -- | Custom routing value(s). For multi-route queries pass a
    -- comma-separated string, e.g. @"route1,route2"@, mirroring
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.Count.coRouting'.
    pitoRouting :: Maybe Text,
    -- | Shard routing hint, e.g. @_local@ or @_only_local@. Also
    -- accepts an arbitrary string for custom allocation, mirroring
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.Count.coPreference'.
    pitoPreference :: Maybe Text,
    -- | Which wildcard patterns to expand. The server accepts a
    -- comma-separated list; we model it as a 'NonEmpty' to encode "at
    -- least one", reusing the 'ExpandWildcards' sum type shared with
    -- the search and count endpoints.
    pitoExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | @target@ — /OpenSearch only/. Stashes the PIT into a named
    -- target index so subsequent searches can omit the index from the
    -- path. Silently dropped by the Elasticsearch request builders.
    pitoTarget :: Maybe Text,
    -- | @allow_partial_pit_creation@ — /OpenSearch only/. When set to
    -- @'Just' 'True'@, allows the PIT to be created even if some
    -- shards are unavailable. Silently dropped by the Elasticsearch
    -- request builders.
    pitoAllowPartialPITCreation :: Maybe Bool,
    -- | @ignore_unavailable@ — /Elasticsearch only/. When set to
    -- @'Just' 'True'@, missing or closed indices are ignored instead
    -- of failing the request. Silently dropped by the OpenSearch
    -- request builders. Mirrors
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.Count.coIgnoreUnavailable'.
    pitoIgnoreUnavailable :: Maybe Bool,
    -- | @allow_partial_search_results@ — /Elasticsearch only/. When
    -- set to @'Just' 'False'@, the request fails if partial results
    -- are returned (e.g. because a shard is unavailable); the server
    -- default is @true@. Silently dropped by the OpenSearch request
    -- builders. This is the ES PIT parameter, distinct from the
    -- OpenSearch-only 'pitoAllowPartialPITCreation'.
    pitoAllowPartialSearchResults :: Maybe Bool,
    -- | @max_concurrent_shard_requests@ — /Elasticsearch only/. Bounds
    -- the number of concurrent shard requests the search part of the
    -- PIT open may trigger. Typed as 'Int' to match
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.Search.soMaxConcurrentShardRequests'.
    -- Silently dropped by the OpenSearch request builders.
    pitoMaxConcurrentShardRequests :: Maybe Int
  }
  deriving stock (Eq, Show)

-- | 'PITOptions' with every parameter set to 'Nothing'. Produces no
-- query string, so a call made with this value is byte-identical to a
-- parameterless call (and to the legacy 'openPointInTime' wire shape).
defaultPITOptions :: PITOptions
defaultPITOptions =
  PITOptions
    { pitoRouting = Nothing,
      pitoPreference = Nothing,
      pitoExpandWildcards = Nothing,
      pitoTarget = Nothing,
      pitoAllowPartialPITCreation = Nothing,
      pitoIgnoreUnavailable = Nothing,
      pitoAllowPartialSearchResults = Nothing,
      pitoMaxConcurrentShardRequests = Nothing
    }

pitoRoutingLens :: Lens' PITOptions (Maybe Text)
pitoRoutingLens = lens pitoRouting (\x y -> x {pitoRouting = y})

pitoPreferenceLens :: Lens' PITOptions (Maybe Text)
pitoPreferenceLens = lens pitoPreference (\x y -> x {pitoPreference = y})

pitoExpandWildcardsLens :: Lens' PITOptions (Maybe (NonEmpty ExpandWildcards))
pitoExpandWildcardsLens = lens pitoExpandWildcards (\x y -> x {pitoExpandWildcards = y})

pitoTargetLens :: Lens' PITOptions (Maybe Text)
pitoTargetLens = lens pitoTarget (\x y -> x {pitoTarget = y})

pitoAllowPartialPITCreationLens :: Lens' PITOptions (Maybe Bool)
pitoAllowPartialPITCreationLens =
  lens pitoAllowPartialPITCreation (\x y -> x {pitoAllowPartialPITCreation = y})

pitoIgnoreUnavailableLens :: Lens' PITOptions (Maybe Bool)
pitoIgnoreUnavailableLens =
  lens pitoIgnoreUnavailable (\x y -> x {pitoIgnoreUnavailable = y})

pitoAllowPartialSearchResultsLens :: Lens' PITOptions (Maybe Bool)
pitoAllowPartialSearchResultsLens =
  lens pitoAllowPartialSearchResults (\x y -> x {pitoAllowPartialSearchResults = y})

pitoMaxConcurrentShardRequestsLens :: Lens' PITOptions (Maybe Int)
pitoMaxConcurrentShardRequestsLens =
  lens pitoMaxConcurrentShardRequests (\x y -> x {pitoMaxConcurrentShardRequests = y})

-- | Parameters accepted by /both/ Elasticsearch and OpenSearch
-- (@routing@, @preference@, @expand_wildcards@). This is the common
-- tier shared by 'pitOptionsParams' and 'osPITOptionsParams'; it is
-- not exported because callers should use the backend-specific
-- renderers. 'Nothing' fields are omitted, so 'defaultPITOptions'
-- produces an empty list here. The order of the returned list is
-- stable but /unspecified/ — callers (including tests) should treat it
-- as a set and not pattern-match on the head. The underlying
-- 'withQueries' is order-insensitive.
pitCommonParams :: PITOptions -> [(Text, Maybe Text)]
pitCommonParams opts =
  catMaybes
    [ ("routing",) . Just <$> pitoRouting opts,
      ("preference",) . Just <$> pitoPreference opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> pitoExpandWildcards opts
    ]
  where
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList

-- | Render the parameters accepted by the Elasticsearch PIT endpoint:
-- the common tier (@routing@, @preference@, @expand_wildcards@) plus
-- the ES-only @ignore_unavailable@, @allow_partial_search_results@ and
-- @max_concurrent_shard_requests@. The OpenSearch-only 'pitoTarget'
-- and 'pitoAllowPartialPITCreation' are /deliberately omitted/ so that
-- the Elasticsearch request builders never emit undocumented
-- parameters. 'Nothing' fields are omitted, so 'defaultPITOptions'
-- produces an empty list. The order of the returned list is stable but
-- /unspecified/ — callers (including tests) should treat it as a set
-- and not pattern-match on the head. The underlying 'withQueries' is
-- order-insensitive.
pitOptionsParams :: PITOptions -> [(Text, Maybe Text)]
pitOptionsParams opts =
  pitCommonParams opts
    <> catMaybes
      [ boolParam "ignore_unavailable" <$> pitoIgnoreUnavailable opts,
        boolParam "allow_partial_search_results" <$> pitoAllowPartialSearchResults opts,
        intParam "max_concurrent_shard_requests" <$> pitoMaxConcurrentShardRequests opts
      ]
  where
    boolParam k b = (k, Just (boolQP b))
    boolQP True = "true"
    boolQP False = "false"
    intParam k n = (k, Just (showText n))

-- | Render the parameters accepted by the OpenSearch PIT endpoint: the
-- common tier plus the OpenSearch-only @target@ and
-- @allow_partial_pit_creation@. The Elasticsearch-only fields are
-- /deliberately omitted/ so that the OpenSearch request builders never
-- emit undocumented parameters. 'Nothing' fields are omitted, so
-- 'defaultPITOptions' produces an empty list. The order of the
-- returned list is stable but /unspecified/ — callers (including
-- tests) should treat it as a set and not pattern-match on the head.
-- The underlying 'withQueries' is order-insensitive.
osPITOptionsParams :: PITOptions -> [(Text, Maybe Text)]
osPITOptionsParams opts =
  pitCommonParams opts
    <> catMaybes
      [ ("target",) . Just <$> pitoTarget opts,
        ("allow_partial_pit_creation",) . Just . boolQP <$> pitoAllowPartialPITCreation opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"

-- | Request body of the Elasticsearch @POST /<index>/_pit@ endpoint.
--
-- The body is optional: the only documented body parameter is
-- @index_filter@, a 'Query' used to filter indices out of the PIT when
-- it rewrites to @match_none@ on every shard (see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-open-point-in-time>).
-- 'defaultOpenPointInTimeBody' encodes to the empty object @{}@, which
-- Elasticsearch treats the same as the bodyless 'openPointInTime' call.
--
-- OpenSearch's PIT-create endpoint does not document @index_filter@,
-- so this type is only consumed by the Elasticsearch request builders
-- (see
-- 'Database.Bloodhound.ElasticSearch7.Requests.openPointInTimeWithBody').
data OpenPointInTimeBody = OpenPointInTimeBody
  { -- | @index_filter@ — a 'Query' that filters which indices the PIT
    -- covers. @'Just' q@ is rendered as @{"index_filter":q}@;
    -- 'Nothing' is omitted.
    pitBodyIndexFilter :: Maybe Query
  }
  deriving stock (Eq, Show)

instance ToJSON OpenPointInTimeBody where
  toJSON body =
    object $
      catMaybes
        [ ("index_filter" .=) <$> pitBodyIndexFilter body
        ]

-- | 'OpenPointInTimeBody' with every field set to 'Nothing'. Encodes
-- to the empty object @{}@.
defaultOpenPointInTimeBody :: OpenPointInTimeBody
defaultOpenPointInTimeBody =
  OpenPointInTimeBody
    { pitBodyIndexFilter = Nothing
    }

pitBodyIndexFilterLens :: Lens' OpenPointInTimeBody (Maybe Query)
pitBodyIndexFilterLens =
  lens pitBodyIndexFilter (\x y -> x {pitBodyIndexFilter = y})
