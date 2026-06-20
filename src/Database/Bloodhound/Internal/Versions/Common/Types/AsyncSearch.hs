{-# LANGUAGE OverloadedStrings #-}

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
-- @num_reduce_phases@). While the search is still running, @took@,
-- @_shards@ and @hits@ may be absent, which is why every search-result
-- field on 'AsyncSearchResult' is optional — reusing 'SearchResult'
-- directly would reject the partial bodies ES returns while the search
-- is in flight.
module Database.Bloodhound.Internal.Versions.Common.Types.AsyncSearch
  ( AsyncSearchId (..),
    AsyncSearchResult (..),
    AsyncSearchStatus (..),

    -- * Optics
    asyncSearchIdLens,
    asyncSearchResultIdLens,
    asyncSearchResultIsRunningLens,
    asyncSearchResultIsPartialLens,
    asyncSearchResultStartTimeInMillisLens,
    asyncSearchResultExpirationTimeInMillisLens,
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
  )
where

import Data.Aeson
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Aggregation
  ( AggregationResults,
    SearchHits,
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
-- has run.
data AsyncSearchResult a = AsyncSearchResult
  { asyncSearchId :: Maybe AsyncSearchId,
    asyncSearchIsRunning :: Bool,
    asyncSearchIsPartial :: Bool,
    asyncSearchStartTimeInMillis :: Maybe Int,
    asyncSearchExpirationTimeInMillis :: Maybe Int,
    asyncSearchTook :: Maybe Int,
    asyncSearchTimedOut :: Maybe Bool,
    asyncSearchNumReducePhases :: Maybe Int,
    asyncSearchShards :: Maybe ShardResult,
    asyncSearchHits :: Maybe (SearchHits a),
    asyncSearchAggregations :: Maybe AggregationResults
  }
  deriving stock (Eq, Show)

instance (FromJSON a) => FromJSON (AsyncSearchResult a) where
  parseJSON = withObject "AsyncSearchResult" $ \v ->
    AsyncSearchResult
      <$> v .:? "id"
      <*> v .:? "is_running" .!= False
      <*> v .:? "is_partial" .!= True
      <*> v .:? "start_time_in_millis"
      <*> v .:? "expiration_time_in_millis"
      <*> v .:? "took"
      <*> v .:? "timed_out"
      <*> v .:? "num_reduce_phases"
      <*> v .:? "_shards"
      <*> v .:? "hits"
      <*> v .:? "aggregations"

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
-- status endpoint reports only whether the search is running or partial
-- and the timing fields ES uses for retention — it omits the @id@,
-- @took@, @timed_out@, @num_reduce_phases@, @_shards@, @hits@ and
-- @aggregations@ fields that the full 'AsyncSearchResult' carries.
-- Reusing 'AsyncSearchResult' directly would mislead callers into
-- expecting @Nothing@ on fields ES never returns here, so the status
-- endpoint has its own narrower type.
data AsyncSearchStatus = AsyncSearchStatus
  { asyncSearchStatusIsRunning :: Bool,
    asyncSearchStatusIsPartial :: Bool,
    asyncSearchStatusStartTimeInMillis :: Maybe Int,
    asyncSearchStatusExpirationTimeInMillis :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON AsyncSearchStatus where
  parseJSON = withObject "AsyncSearchStatus" $ \v ->
    AsyncSearchStatus
      <$> v .:? "is_running" .!= False
      <*> v .:? "is_partial" .!= True
      <*> v .:? "start_time_in_millis"
      <*> v .:? "expiration_time_in_millis"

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
