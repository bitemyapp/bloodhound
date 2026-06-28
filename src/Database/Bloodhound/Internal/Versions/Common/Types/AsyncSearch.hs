{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.AsyncSearch
-- Description : Types for the Elasticsearch Async Search API
--
-- Defines the request and response shapes for the ES Async Search API
-- (@POST \/_async_search@, @GET /_async_search/{id}@,
-- @GET /_async_search/status/{id}@, @DELETE /_async_search/{id}@). Async
-- Search ships in Elasticsearch 7.7 and later (ES7\/ES8\/ES9 share the
-- same surface), which is why these types live in the Common layer.
--
-- An async search response is shaped like a regular 'SearchResult' with
-- three extra scheduling fields (@id@, @is_running@, @is_partial@) and a
-- few timing fields (@start_time_in_millis@, @expiration_time_in_millis@,
-- @completion_time_in_millis@, @num_reduce_phases@). While the search is
-- still running, @took@, @_shards@ and @hits@ may be absent, which is why
-- every search-result field on 'AsyncSearchResult' is optional — reusing
-- 'SearchResult' directly would reject the partial bodies ES returns while
-- the search is in flight.
--
-- /Response envelope:/ Elasticsearch (8.x\/9.x and modern 7.x patches)
-- nests the search payload — @took@, @timed_out@, @num_reduce_phases@,
-- @_shards@, @hits@, @aggregations@ — under a required top-level
-- @response@ object, alongside the scheduling fields. OpenSearch's
-- async-search plugin instead returns those fields flat at the top
-- level (the pre-7.10 ES shape). Because this type is shared across all
-- six backends, the 'FromJSON' instance reads the search fields from the
-- nested @response@ object when present and falls back to the top level
-- otherwise, so both backends decode correctly.
module Database.Bloodhound.Internal.Versions.Common.Types.AsyncSearch
  ( AsyncSearchId (..),
    AsyncSearchResult (..),
    AsyncSearchStatus (..),
    AsyncSearchSubmitOptions (..),
    defaultAsyncSearchSubmitOptions,
    asyncSearchSubmitOptionsParams,
    osAsyncSearchSubmitOptionsParams,
    AsyncSearchStatsNodes (..),
    AsyncSearchNodeStats (..),
    AsyncSearchStatsResponse (..),

    -- * Optics
    asyncSearchIdLens,
    asyncSearchResultIdLens,
    asyncSearchResultIsRunningLens,
    asyncSearchResultIsPartialLens,
    asyncSearchResultStartTimeInMillisLens,
    asyncSearchResultExpirationTimeInMillisLens,
    asyncSearchResultCompletionTimeInMillisLens,
    asyncSearchResultTookLens,
    asyncSearchResultTimedOutLens,
    asyncSearchResultNumReducePhasesLens,
    asyncSearchResultShardsLens,
    asyncSearchResultHitsLens,
    asyncSearchResultAggregationsLens,
    asyncSearchStatusIsRunningLens,
    asyncSearchStatusIsPartialLens,
    asyncSearchStatusStartTimeInMillisLens,
    asyncSearchStatusExpirationTimeInMillisLens,
    asyncSearchStatusCompletionStatusLens,
    asyncSearchStatusCompletionTimeInMillisLens,
    assoWaitForCompletionLens,
    assoKeepOnCompletionLens,
    assoKeepAliveLens,
    assoBatchedReduceSizeLens,
    assoCcsMinimizeRoundtripsLens,
  )
where

import Data.Aeson
import Data.Map.Strict qualified as Map
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Aggregation
  ( AggregationResults,
    SearchHits,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.KeepAlive
  ( KeepAlive,
    keepAliveToText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes (ShardResult)

-- | Identifies an async search context in the @\/_async_search\/{id}@ URL
-- path. Wraps 'Text' so it round-trips through JSON as a bare string.
newtype AsyncSearchId = AsyncSearchId {unAsyncSearchId :: Text}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

asyncSearchIdLens :: Lens' AsyncSearchId Text
asyncSearchIdLens = lens unAsyncSearchId (\x y -> x {unAsyncSearchId = y})

-- | An async search response. The @id@ is absent when the search
-- completed synchronously (because @wait_for_completion@ was @true@ and
-- the search finished within the wait window); @took@, @_shards@ and
-- @hits@ are absent while the search is still running. The
-- @aggregations@ field is only populated once the final reduce phase
-- has run. @completion_time_in_millis@ is set by the server once the
-- search has finished (it stays absent while running).
data AsyncSearchResult a = AsyncSearchResult
  { asyncSearchId :: Maybe AsyncSearchId,
    asyncSearchIsRunning :: Bool,
    asyncSearchIsPartial :: Bool,
    asyncSearchStartTimeInMillis :: Maybe Int,
    asyncSearchExpirationTimeInMillis :: Maybe Int,
    asyncSearchCompletionTimeInMillis :: Maybe Int,
    asyncSearchTook :: Maybe Int,
    asyncSearchTimedOut :: Maybe Bool,
    asyncSearchNumReducePhases :: Maybe Int,
    asyncSearchShards :: Maybe ShardResult,
    asyncSearchHits :: Maybe (SearchHits a),
    asyncSearchAggregations :: Maybe AggregationResults
  }
  deriving stock (Eq, Show)

instance (FromJSON a) => FromJSON (AsyncSearchResult a) where
  parseJSON = withObject "AsyncSearchResult" $ \v -> do
    -- Elasticsearch 8.x/9.x (and modern 7.x) nests the search payload
    -- under a top-level "response" object; OpenSearch returns it flat.
    -- Read from the nested object when present (a JSON @null@ collapses to
    -- 'Nothing' via '.:?' and so falls back to the top level, matching
    -- the absent case); otherwise fall back to the top level so both
    -- backends decode. A present-but-non-object @response@ is a contract
    -- violation neither backend emits, so it fails loudly rather than
    -- silently dropping the search payload.
    mResp <- v .:? "response"
    o <- case mResp of
      Nothing -> pure v
      Just (Object inner) -> pure inner
      Just other ->
        fail $
          "AsyncSearchResult: expected 'response' to be an object, got: "
            <> show other
    AsyncSearchResult
      <$> v .:? "id"
      <*> v .:? "is_running" .!= False
      <*> v .:? "is_partial" .!= True
      <*> v .:? "start_time_in_millis"
      <*> v .:? "expiration_time_in_millis"
      <*> v .:? "completion_time_in_millis"
      <*> o .:? "took"
      <*> o .:? "timed_out"
      <*> o .:? "num_reduce_phases"
      <*> o .:? "_shards"
      <*> o .:? "hits"
      <*> o .:? "aggregations"

-- Note: no 'ToJSON' instance, by precedent with 'SearchResult' — response
-- types are decode-only. 'AsyncSearchId' (a path-wrapping newtype) does
-- round-trip.

asyncSearchResultIdLens :: Lens' (AsyncSearchResult a) (Maybe AsyncSearchId)
asyncSearchResultIdLens = lens asyncSearchId (\x y -> x {asyncSearchId = y})

asyncSearchResultIsRunningLens :: Lens' (AsyncSearchResult a) Bool
asyncSearchResultIsRunningLens =
  lens asyncSearchIsRunning (\x y -> x {asyncSearchIsRunning = y})

asyncSearchResultIsPartialLens :: Lens' (AsyncSearchResult a) Bool
asyncSearchResultIsPartialLens =
  lens asyncSearchIsPartial (\x y -> x {asyncSearchIsPartial = y})

asyncSearchResultStartTimeInMillisLens :: Lens' (AsyncSearchResult a) (Maybe Int)
asyncSearchResultStartTimeInMillisLens =
  lens asyncSearchStartTimeInMillis (\x y -> x {asyncSearchStartTimeInMillis = y})

asyncSearchResultExpirationTimeInMillisLens :: Lens' (AsyncSearchResult a) (Maybe Int)
asyncSearchResultExpirationTimeInMillisLens =
  lens asyncSearchExpirationTimeInMillis (\x y -> x {asyncSearchExpirationTimeInMillis = y})

asyncSearchResultCompletionTimeInMillisLens :: Lens' (AsyncSearchResult a) (Maybe Int)
asyncSearchResultCompletionTimeInMillisLens =
  lens asyncSearchCompletionTimeInMillis (\x y -> x {asyncSearchCompletionTimeInMillis = y})

asyncSearchResultTookLens :: Lens' (AsyncSearchResult a) (Maybe Int)
asyncSearchResultTookLens =
  lens asyncSearchTook (\x y -> x {asyncSearchTook = y})

asyncSearchResultTimedOutLens :: Lens' (AsyncSearchResult a) (Maybe Bool)
asyncSearchResultTimedOutLens =
  lens asyncSearchTimedOut (\x y -> x {asyncSearchTimedOut = y})

asyncSearchResultNumReducePhasesLens :: Lens' (AsyncSearchResult a) (Maybe Int)
asyncSearchResultNumReducePhasesLens =
  lens asyncSearchNumReducePhases (\x y -> x {asyncSearchNumReducePhases = y})

asyncSearchResultShardsLens :: Lens' (AsyncSearchResult a) (Maybe ShardResult)
asyncSearchResultShardsLens =
  lens asyncSearchShards (\x y -> x {asyncSearchShards = y})

asyncSearchResultHitsLens :: Lens' (AsyncSearchResult a) (Maybe (SearchHits a))
asyncSearchResultHitsLens =
  lens asyncSearchHits (\x y -> x {asyncSearchHits = y})

asyncSearchResultAggregationsLens :: Lens' (AsyncSearchResult a) (Maybe AggregationResults)
asyncSearchResultAggregationsLens =
  lens asyncSearchAggregations (\x y -> x {asyncSearchAggregations = y})

-- | The response shape returned by @GET /_async_search/status/{id}@. The
-- status endpoint reports only whether the search is running or partial,
-- the timing fields ES uses for retention, the HTTP
-- @completion_status@ code (returned since ES 7.13 once the search has
-- finished) and @completion_time_in_millis@ — it omits the @id@, @took@,
-- @timed_out@, @num_reduce_phases@, @_shards@, @hits@ and
-- @aggregations@ fields that the full 'AsyncSearchResult' carries.
-- Reusing 'AsyncSearchResult' directly would mislead callers into
-- expecting @Nothing@ on fields ES never returns here, so the status
-- endpoint has its own narrower type.
--
-- When 'asyncSearchStatusIsRunning' is @False@,
-- 'asyncSearchStatusCompletionStatus' holds the HTTP status code of the
-- completed search (@200@ on success; @4xx@\/@5xx@ when the search
-- finished with an error). It stays absent (and decodes to @Nothing@)
-- while the search is still running. 'asyncSearchStatusCompletionTimeInMillis'
-- likewise appears only once the search has completed.
data AsyncSearchStatus = AsyncSearchStatus
  { asyncSearchStatusIsRunning :: Bool,
    asyncSearchStatusIsPartial :: Bool,
    asyncSearchStatusStartTimeInMillis :: Maybe Int,
    asyncSearchStatusExpirationTimeInMillis :: Maybe Int,
    asyncSearchStatusCompletionStatus :: Maybe Int,
    asyncSearchStatusCompletionTimeInMillis :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON AsyncSearchStatus where
  parseJSON = withObject "AsyncSearchStatus" $ \v ->
    AsyncSearchStatus
      <$> v .:? "is_running" .!= False
      <*> v .:? "is_partial" .!= True
      <*> v .:? "start_time_in_millis"
      <*> v .:? "expiration_time_in_millis"
      <*> v .:? "completion_status"
      <*> v .:? "completion_time_in_millis"

-- Note: no 'ToJSON' instance, by precedent with 'AsyncSearchResult' —
-- response types are decode-only.

asyncSearchStatusIsRunningLens :: Lens' AsyncSearchStatus Bool
asyncSearchStatusIsRunningLens =
  lens asyncSearchStatusIsRunning (\x y -> x {asyncSearchStatusIsRunning = y})

asyncSearchStatusIsPartialLens :: Lens' AsyncSearchStatus Bool
asyncSearchStatusIsPartialLens =
  lens asyncSearchStatusIsPartial (\x y -> x {asyncSearchStatusIsPartial = y})

asyncSearchStatusStartTimeInMillisLens :: Lens' AsyncSearchStatus (Maybe Int)
asyncSearchStatusStartTimeInMillisLens =
  lens asyncSearchStatusStartTimeInMillis (\x y -> x {asyncSearchStatusStartTimeInMillis = y})

asyncSearchStatusExpirationTimeInMillisLens :: Lens' AsyncSearchStatus (Maybe Int)
asyncSearchStatusExpirationTimeInMillisLens =
  lens asyncSearchStatusExpirationTimeInMillis (\x y -> x {asyncSearchStatusExpirationTimeInMillis = y})

asyncSearchStatusCompletionStatusLens :: Lens' AsyncSearchStatus (Maybe Int)
asyncSearchStatusCompletionStatusLens =
  lens asyncSearchStatusCompletionStatus (\x y -> x {asyncSearchStatusCompletionStatus = y})

asyncSearchStatusCompletionTimeInMillisLens :: Lens' AsyncSearchStatus (Maybe Int)
asyncSearchStatusCompletionTimeInMillisLens =
  lens asyncSearchStatusCompletionTimeInMillis (\x y -> x {asyncSearchStatusCompletionTimeInMillis = y})

-- =========================================================================
-- Submit options (URI parameters for POST /_async_search)
-- =========================================================================

-- | URI parameters accepted by @POST /_async_search@ (Elasticsearch 7.7+)
-- and @POST /_plugins/_asynchronous_search@ (OpenSearch 1.x\/2.x\/3.x). Picked
-- up by 'Database.Bloodhound.Common.Requests.submitAsyncSearchWith' and
-- the per-version @submitOSAsyncSearchWith@ in
-- "Database.Bloodhound.OpenSearch1.Requests",
-- "Database.Bloodhound.OpenSearch2.Requests", and
-- "Database.Bloodhound.OpenSearch3.Requests".
--
-- The Elasticsearch endpoint documents five parameters
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/async-search.html#submit-async-search>):
--
-- [@wait_for_completion@] @'Just' 'True'@ blocks until the search
--   completes (or the wait window elapses) instead of returning
--   immediately with an id. Defaults to @false@ server-side when
--   omitted.
--
-- [@keep_on_completion@] @'Just' 'True'@ persists the result on
--   completion so it can still be polled via
--   @GET /_async_search/{id}@. Defaults to @false@ server-side.
--
-- [@keep_alive@] How long to retain the async search result, as a
--   typed 'KeepAlive' value (e.g. @'keepAliveDays' 5@). Defaults to
--   @5d@ server-side when omitted.
--
-- [@batched_reduce_size@] /Elasticsearch only/. Count of shard
--   results to collect on the coordinating node before performing a
--   partial reduction. Increasing it speeds up large searches at the
--   cost of higher memory pressure. Silently dropped by the
--   OpenSearch request builders.
--
-- [@ccs_minimize_roundtrips@] /Elasticsearch only/. @'Just' 'True'@
--   minimises round-trips for cross-cluster searches. Defaults to
--   @true@ server-side. Silently dropped by the OpenSearch request
--   builders.
--
-- 'defaultAsyncSearchSubmitOptions' sets every field to 'Nothing',
-- yielding a byte-identical request to the parameterless
-- 'Database.Bloodhound.Common.Requests.submitAsyncSearch'.
--
-- Field shapes mirror
-- 'Database.Bloodhound.Internal.Versions.Common.Types.PointInTime.PITOptions'
-- (a peer URI-options record).
data AsyncSearchSubmitOptions = AsyncSearchSubmitOptions
  { -- | @wait_for_completion@ — accepted by both ES and OS.
    assoWaitForCompletion :: Maybe Bool,
    -- | @keep_on_completion@ — accepted by both ES and OS.
    assoKeepOnCompletion :: Maybe Bool,
    -- | @keep_alive@ — accepted by both ES and OS.
    assoKeepAlive :: Maybe KeepAlive,
    -- | @batched_reduce_size@ — /Elasticsearch only/. Silently dropped
    -- by the OpenSearch request builders.
    assoBatchedReduceSize :: Maybe Word32,
    -- | @ccs_minimize_roundtrips@ — /Elasticsearch only/. Silently
    -- dropped by the OpenSearch request builders.
    assoCcsMinimizeRoundtrips :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'AsyncSearchSubmitOptions' with every parameter set to 'Nothing'.
-- Produces no query string, so a call made with this value is
-- byte-identical to the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.submitAsyncSearch' (and to every
-- per-version @submitOSAsyncSearch@ in
-- "Database.Bloodhound.OpenSearch1.Requests",
-- "Database.Bloodhound.OpenSearch2.Requests", and
-- "Database.Bloodhound.OpenSearch3.Requests").
defaultAsyncSearchSubmitOptions :: AsyncSearchSubmitOptions
defaultAsyncSearchSubmitOptions =
  AsyncSearchSubmitOptions
    { assoWaitForCompletion = Nothing,
      assoKeepOnCompletion = Nothing,
      assoKeepAlive = Nothing,
      assoBatchedReduceSize = Nothing,
      assoCcsMinimizeRoundtrips = Nothing
    }

assoWaitForCompletionLens :: Lens' AsyncSearchSubmitOptions (Maybe Bool)
assoWaitForCompletionLens =
  lens assoWaitForCompletion (\x y -> x {assoWaitForCompletion = y})

assoKeepOnCompletionLens :: Lens' AsyncSearchSubmitOptions (Maybe Bool)
assoKeepOnCompletionLens =
  lens assoKeepOnCompletion (\x y -> x {assoKeepOnCompletion = y})

assoKeepAliveLens :: Lens' AsyncSearchSubmitOptions (Maybe KeepAlive)
assoKeepAliveLens =
  lens assoKeepAlive (\x y -> x {assoKeepAlive = y})

assoBatchedReduceSizeLens :: Lens' AsyncSearchSubmitOptions (Maybe Word32)
assoBatchedReduceSizeLens =
  lens assoBatchedReduceSize (\x y -> x {assoBatchedReduceSize = y})

assoCcsMinimizeRoundtripsLens :: Lens' AsyncSearchSubmitOptions (Maybe Bool)
assoCcsMinimizeRoundtripsLens =
  lens assoCcsMinimizeRoundtrips (\x y -> x {assoCcsMinimizeRoundtrips = y})

-- | Internal helper that renders a 'Bool' as the @true@\/@false@ literal
-- the ES\/OS query-string convention requires. Mirrors the local helpers
-- in "Database.Bloodhound.Internal.Versions.Common.Types.PointInTime"
-- and sibling modules.
boolQP :: Bool -> Text
boolQP True = "true"
boolQP False = "false"

-- | Render the parameters shared by Elasticsearch and OpenSearch
-- (@wait_for_completion@, @keep_on_completion@, @keep_alive@). The
-- Elasticsearch-only 'assoBatchedReduceSize' and 'assoCcsMinimizeRoundtrips'
-- are /deliberately omitted/ so that the OpenSearch request builders never
-- emit undocumented parameters — see 'osAsyncSearchSubmitOptionsParams'.
-- 'Nothing' fields are omitted, so 'defaultAsyncSearchSubmitOptions'
-- produces an empty list. The order of the returned list is stable but
-- /unspecified/ — callers (including tests) should treat it as a set and
-- not pattern-match on the head. The underlying 'withQueries' is
-- order-insensitive. Mirrors the structure of
-- 'Database.Bloodhound.Internal.Versions.Common.Types.PointInTime.pitOptionsParams'.
sharedAsyncSearchSubmitOptionsParams :: AsyncSearchSubmitOptions -> [(Text, Maybe Text)]
sharedAsyncSearchSubmitOptionsParams opts =
  catMaybes
    [ ("wait_for_completion",) . Just . boolQP <$> assoWaitForCompletion opts,
      ("keep_on_completion",) . Just . boolQP <$> assoKeepOnCompletion opts,
      ("keep_alive",) . Just . keepAliveToText <$> assoKeepAlive opts
    ]

-- | Render the full set of five 'AsyncSearchSubmitOptions' parameters for
-- the Elasticsearch endpoint (@POST /_async_search@). Extends
-- 'sharedAsyncSearchSubmitOptionsParams' with the ES-only
-- @batched_reduce_size@ and @ccs_minimize_roundtrips@. 'Nothing' fields
-- are omitted, so 'defaultAsyncSearchSubmitOptions' produces an empty
-- list. The order of the returned list is stable but /unspecified/ —
-- callers (including tests) should treat it as a set and not
-- pattern-match on the head. The underlying 'withQueries' is
-- order-insensitive.
asyncSearchSubmitOptionsParams :: AsyncSearchSubmitOptions -> [(Text, Maybe Text)]
asyncSearchSubmitOptionsParams opts =
  sharedAsyncSearchSubmitOptionsParams opts
    <> catMaybes
      [ ("batched_reduce_size",) . Just . showText <$> assoBatchedReduceSize opts,
        ("ccs_minimize_roundtrips",) . Just . boolQP <$> assoCcsMinimizeRoundtrips opts
      ]

-- | Render the OpenSearch-supported subset of 'AsyncSearchSubmitOptions'
-- for the OpenSearch async search plugin endpoint
-- (@POST /_plugins/_asynchronous_search@). OpenSearch documents only
-- @wait_for_completion@, @keep_on_completion@ and @keep_alive@ — the
-- ES-only 'assoBatchedReduceSize' and 'assoCcsMinimizeRoundtrips' are
-- silently dropped so the OpenSearch request builders never emit
-- undocumented parameters. 'Nothing' fields are omitted, so
-- 'defaultAsyncSearchSubmitOptions' produces an empty list. The order of
-- the returned list is stable but /unspecified/ — callers (including
-- tests) should treat it as a set and not pattern-match on the head.
-- The underlying 'withQueries' is order-insensitive.
osAsyncSearchSubmitOptionsParams :: AsyncSearchSubmitOptions -> [(Text, Maybe Text)]
osAsyncSearchSubmitOptionsParams = sharedAsyncSearchSubmitOptionsParams

-- =========================================================================
-- Stats endpoint (GET /_plugins/_asynchronous_search/stats)
-- =========================================================================

-- | The @_nodes@ sub-object on the async-search stats response, summarising
-- how many nodes responded successfully.
data AsyncSearchStatsNodes = AsyncSearchStatsNodes
  { asyncSearchStatsNodesTotal :: Int,
    asyncSearchStatsNodesSuccessful :: Int,
    asyncSearchStatsNodesFailed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON AsyncSearchStatsNodes where
  parseJSON = withObject "AsyncSearchStatsNodes" $ \o ->
    AsyncSearchStatsNodes
      <$> o .:? "total" .!= 0
      <*> o .:? "successful" .!= 0
      <*> o .:? "failed" .!= 0

instance ToJSON AsyncSearchStatsNodes where
  toJSON n =
    object
      [ "total" .= asyncSearchStatsNodesTotal n,
        "successful" .= asyncSearchStatsNodesSuccessful n,
        "failed" .= asyncSearchStatsNodesFailed n
      ]

-- | The @asynchronous_search_stats@ sub-object on each node entry in the
-- async-search stats response. Nine integer counters tracking the
-- lifecycle of async searches on that node.
data AsyncSearchNodeStats = AsyncSearchNodeStats
  { asyncSearchNodeStatsSubmitted :: Maybe Integer,
    asyncSearchNodeStatsInitialized :: Maybe Integer,
    asyncSearchNodeStatsRejected :: Maybe Integer,
    asyncSearchNodeStatsSearchCompleted :: Maybe Integer,
    asyncSearchNodeStatsSearchFailed :: Maybe Integer,
    asyncSearchNodeStatsPersisted :: Maybe Integer,
    asyncSearchNodeStatsPersistFailed :: Maybe Integer,
    asyncSearchNodeStatsRunningCurrent :: Maybe Integer,
    asyncSearchNodeStatsCancelled :: Maybe Integer
  }
  deriving stock (Eq, Show)

instance FromJSON AsyncSearchNodeStats where
  parseJSON = withObject "AsyncSearchNodeStats" $ \o ->
    AsyncSearchNodeStats
      <$> o .:? "submitted"
      <*> o .:? "initialized"
      <*> o .:? "rejected"
      <*> o .:? "search_completed"
      <*> o .:? "search_failed"
      <*> o .:? "persisted"
      <*> o .:? "persist_failed"
      <*> o .:? "running_current"
      <*> o .:? "cancelled"

instance ToJSON AsyncSearchNodeStats where
  toJSON s =
    omitNulls
      [ "submitted" .= asyncSearchNodeStatsSubmitted s,
        "initialized" .= asyncSearchNodeStatsInitialized s,
        "rejected" .= asyncSearchNodeStatsRejected s,
        "search_completed" .= asyncSearchNodeStatsSearchCompleted s,
        "search_failed" .= asyncSearchNodeStatsSearchFailed s,
        "persisted" .= asyncSearchNodeStatsPersisted s,
        "persist_failed" .= asyncSearchNodeStatsPersistFailed s,
        "running_current" .= asyncSearchNodeStatsRunningCurrent s,
        "cancelled" .= asyncSearchNodeStatsCancelled s
      ]

-- | Response body for @GET /_plugins/_asynchronous_search/stats@
-- (@{_nodes, cluster_name, nodes: {<node_id>: {asynchronous_search_stats: {...}}}}@).
-- The @nodes@ map is keyed by node id.
data AsyncSearchStatsResponse = AsyncSearchStatsResponse
  { asyncSearchStatsResponseNodes_ :: Maybe AsyncSearchStatsNodes,
    asyncSearchStatsResponseClusterName :: Maybe Text,
    asyncSearchStatsResponseNodes :: Map.Map Text AsyncSearchNodeStats
  }
  deriving stock (Eq, Show)

instance FromJSON AsyncSearchStatsResponse where
  parseJSON = withObject "AsyncSearchStatsResponse" $ \o ->
    AsyncSearchStatsResponse
      <$> o .:? "_nodes"
      <*> o .:? "cluster_name"
      <*> (o .:? "nodes" .!= mempty >>= traverse parseNodeStats)
    where
      -- Each node value is {"asynchronous_search_stats": {...}} — unwrap
      -- the inner key, then decode as 'AsyncSearchNodeStats'. Unknown
      -- keys alongside @asynchronous_search_stats@ are silently dropped.
      parseNodeStats = withObject "async search node entry" $ \v -> v .: "asynchronous_search_stats"

instance ToJSON AsyncSearchStatsResponse where
  toJSON r =
    omitNulls
      [ "_nodes" .= asyncSearchStatsResponseNodes_ r,
        "cluster_name" .= asyncSearchStatsResponseClusterName r,
        "nodes" .= Map.map (\s -> object ["asynchronous_search_stats" .= s]) (asyncSearchStatsResponseNodes r)
      ]
