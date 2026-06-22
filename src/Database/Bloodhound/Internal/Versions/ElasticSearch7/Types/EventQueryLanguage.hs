{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.EventQueryLanguage
  ( EQLRequest (..),
    EQLResult (..),
    EQLHits (..),
    EQLHit (..),
    EQLSequence (..),
    EQLTotal (..),
    EQLTotalRelation (..),
    EQLResultPosition (..),
    EQLPit (..),
    EQLSearchId (..),
    EQLStatus (..),
    eqlQueryLens,
    eqlQueryIdLens,
    eqlWaitForCompletionTimeoutLens,
    eqlKeepOnCompletionLens,
    eqlKeepAliveLens,
    eqlSizeLens,
    eqlFetchSizeLens,
    eqlFieldsLens,
    eqlFilterLens,
    eqlResultPositionLens,
    eqlTiebreakerFieldLens,
    eqlEventCategoryFieldLens,
    eqlTimestampFieldLens,
    eqlParamsLens,
    eqlIdLens,
    eqlIsRunningLens,
    eqlIsPartialLens,
    eqlDidTimeoutLens,
    eqlTimedOutLens,
    eqlTookLens,
    eqlTotalLens,
    eqlHitsLens,
    eqlPitsLens,
    eqlIdLens,
    eqlHitsTotalLens,
    eqlHitsEventsLens,
    eqlHitsSequencesLens,
    eqlSequenceEventsLens,
    eqlSequenceJoinKeysLens,
    eqlHitIndexLens,
    eqlHitDocIdLens,
    eqlHitScoreLens,
    eqlHitSourceLens,
    eqlHitVersionLens,
    eqlHitSeqNoLens,
    eqlHitPrimaryTermLens,
    eqlHitFieldsLens,
    eqlTotalValueLens,
    eqlTotalRelationLens,
    eqlPitIdLens,
    eqlPitKeepAliveLens,
    eqlSearchIdLens,
    eqlStatusIdLens,
    eqlStatusIsRunningLens,
    eqlStatusIsPartialLens,
    eqlStatusStartTimeInMillisLens,
    eqlStatusCompletionStatusLens,
    eqlStatusExpirationTimeInMillisLens,
    resultPositionToText,
    resultPositionFromText,
  )
where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes (HitFields)
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Filter)

-- | Request body for the EQL @POST /{index}/_eql/search@ API
-- (Elasticsearch >= 7.10).
--
-- Only 'eqlQuery' is required; it holds the EQL source
-- (e.g. @"process where process.name == \"cmd.exe\""@). Optional fields are
-- forwarded verbatim to the server and rendered as JSON @null@-dropped keys.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/eql-search-api.html>.
data EQLRequest = EQLRequest
  { eqlQuery :: Text,
    eqlQueryId :: Maybe Text,
    eqlWaitForCompletionTimeout :: Maybe Text,
    eqlKeepOnCompletion :: Maybe Bool,
    eqlKeepAlive :: Maybe Text,
    eqlSize :: Maybe Int,
    eqlFetchSize :: Maybe Int,
    eqlFields :: Maybe [Value],
    eqlFilter :: Maybe Filter,
    eqlResultPosition :: Maybe EQLResultPosition,
    eqlTiebreakerField :: Maybe Text,
    eqlEventCategoryField :: Maybe Text,
    eqlTimestampField :: Maybe Text,
    eqlParams :: Maybe [Value]
  }
  deriving stock (Eq, Show)

instance ToJSON EQLRequest where
  toJSON EQLRequest {..} =
    omitNulls
      [ "query" .= eqlQuery,
        "query_id" .= eqlQueryId,
        "wait_for_completion_timeout" .= eqlWaitForCompletionTimeout,
        "keep_on_completion" .= eqlKeepOnCompletion,
        "keep_alive" .= eqlKeepAlive,
        "size" .= eqlSize,
        "fetch_size" .= eqlFetchSize,
        "fields" .= eqlFields,
        "filter" .= eqlFilter,
        "result_position" .= eqlResultPosition,
        "tiebreaker_field" .= eqlTiebreakerField,
        "event_category_field" .= eqlEventCategoryField,
        "timestamp_field" .= eqlTimestampField,
        "params" .= eqlParams
      ]

instance FromJSON EQLRequest where
  parseJSON (Object o) =
    EQLRequest
      <$> o .: "query"
      <*> o .:? "query_id"
      <*> o .:? "wait_for_completion_timeout"
      <*> o .:? "keep_on_completion"
      <*> o .:? "keep_alive"
      <*> o .:? "size"
      <*> o .:? "fetch_size"
      <*> o .:? "fields"
      <*> o .:? "filter"
      <*> o .:? "result_position"
      <*> o .:? "tiebreaker_field"
      <*> o .:? "event_category_field"
      <*> o .:? "timestamp_field"
      <*> o .:? "params"
  parseJSON x = typeMismatch "EQLRequest" x

eqlQueryLens :: Lens' EQLRequest Text
eqlQueryLens = lens eqlQuery (\x y -> x {eqlQuery = y})

eqlQueryIdLens :: Lens' EQLRequest (Maybe Text)
eqlQueryIdLens = lens eqlQueryId (\x y -> x {eqlQueryId = y})

eqlWaitForCompletionTimeoutLens :: Lens' EQLRequest (Maybe Text)
eqlWaitForCompletionTimeoutLens =
  lens eqlWaitForCompletionTimeout (\x y -> x {eqlWaitForCompletionTimeout = y})

eqlKeepOnCompletionLens :: Lens' EQLRequest (Maybe Bool)
eqlKeepOnCompletionLens =
  lens eqlKeepOnCompletion (\x y -> x {eqlKeepOnCompletion = y})

eqlKeepAliveLens :: Lens' EQLRequest (Maybe Text)
eqlKeepAliveLens = lens eqlKeepAlive (\x y -> x {eqlKeepAlive = y})

eqlSizeLens :: Lens' EQLRequest (Maybe Int)
eqlSizeLens = lens eqlSize (\x y -> x {eqlSize = y})

eqlFetchSizeLens :: Lens' EQLRequest (Maybe Int)
eqlFetchSizeLens = lens eqlFetchSize (\x y -> x {eqlFetchSize = y})

eqlFieldsLens :: Lens' EQLRequest (Maybe [Value])
eqlFieldsLens = lens eqlFields (\x y -> x {eqlFields = y})

eqlFilterLens :: Lens' EQLRequest (Maybe Filter)
eqlFilterLens = lens eqlFilter (\x y -> x {eqlFilter = y})

eqlResultPositionLens :: Lens' EQLRequest (Maybe EQLResultPosition)
eqlResultPositionLens =
  lens eqlResultPosition (\x y -> x {eqlResultPosition = y})

eqlTiebreakerFieldLens :: Lens' EQLRequest (Maybe Text)
eqlTiebreakerFieldLens =
  lens eqlTiebreakerField (\x y -> x {eqlTiebreakerField = y})

eqlEventCategoryFieldLens :: Lens' EQLRequest (Maybe Text)
eqlEventCategoryFieldLens =
  lens eqlEventCategoryField (\x y -> x {eqlEventCategoryField = y})

eqlTimestampFieldLens :: Lens' EQLRequest (Maybe Text)
eqlTimestampFieldLens =
  lens eqlTimestampField (\x y -> x {eqlTimestampField = y})

eqlParamsLens :: Lens' EQLRequest (Maybe [Value])
eqlParamsLens = lens eqlParams (\x y -> x {eqlParams = y})

-- | Position of the matched events in the result set. @EQLHead@ returns
-- the oldest events first (default), @EQLTail@ returns the newest first.
data EQLResultPosition = EQLHead | EQLTail
  deriving stock (Eq, Show)

resultPositionToText :: EQLResultPosition -> Text
resultPositionToText EQLHead = "head"
resultPositionToText EQLTail = "tail"

resultPositionFromText :: Text -> Maybe EQLResultPosition
resultPositionFromText "head" = Just EQLHead
resultPositionFromText "tail" = Just EQLTail
resultPositionFromText _ = Nothing

instance ToJSON EQLResultPosition where
  toJSON = toJSON . resultPositionToText

instance FromJSON EQLResultPosition where
  parseJSON v = do
    s <- parseJSON v
    maybe (fail $ "unknown result_position: " <> show s) pure (resultPositionFromText s)

-- | Total count returned at the top level and inside 'eqlHits'. Mirrors
-- the ES @{"value": N, "relation": "eq" | "gte"}@ shape, but defined
-- locally (rather than reusing 'HitsTotal') so that it has a
-- 'ToJSON' instance and the relation is modelled as a dedicated sum.
data EQLTotalRelation = EQLTotalEq | EQLTotalGte
  deriving stock (Eq, Show)

instance ToJSON EQLTotalRelation where
  toJSON EQLTotalEq = "eq"
  toJSON EQLTotalGte = "gte"

instance FromJSON EQLTotalRelation where
  parseJSON (String "eq") = pure EQLTotalEq
  parseJSON (String "gte") = pure EQLTotalGte
  parseJSON x = typeMismatch "EQLTotalRelation" x

data EQLTotal = EQLTotal
  { eqlTotalValue :: Int,
    eqlTotalRelation :: EQLTotalRelation
  }
  deriving stock (Eq, Show)

instance ToJSON EQLTotal where
  toJSON EQLTotal {..} =
    object
      [ "value" .= eqlTotalValue,
        "relation" .= eqlTotalRelation
      ]

instance FromJSON EQLTotal where
  parseJSON (Object o) =
    EQLTotal
      <$> o .: "value"
      <*> o .: "relation"
  parseJSON x = typeMismatch "EQLTotal" x

eqlTotalValueLens :: Lens' EQLTotal Int
eqlTotalValueLens = lens eqlTotalValue (\x y -> x {eqlTotalValue = y})

eqlTotalRelationLens :: Lens' EQLTotal EQLTotalRelation
eqlTotalRelationLens =
  lens eqlTotalRelation (\x y -> x {eqlTotalRelation = y})

-- | EQL events do not carry @sort@, @highlight@ or @inner_hits@ (those
-- are regular-search concerns) but they do carry sequence-number
-- metadata (@_seq_no@, @_primary_term@, @_version@). The shape is
-- therefore modelled separately from the regular-search 'Hit'.
data EQLHit a = EQLHit
  { eqlHitIndex :: Maybe Text,
    eqlHitDocId :: Maybe Text,
    eqlHitScore :: Maybe Double,
    eqlHitSource :: Maybe a,
    eqlHitVersion :: Maybe Int,
    eqlHitSeqNo :: Maybe Int,
    eqlHitPrimaryTerm :: Maybe Int,
    eqlHitFields :: Maybe HitFields
  }
  deriving stock (Eq, Show)

instance (FromJSON a) => FromJSON (EQLHit a) where
  parseJSON (Object v) =
    EQLHit
      <$> v .:? "_index"
      <*> v .:? "_id"
      <*> v .:? "_score"
      <*> v .:? "_source"
      <*> v .:? "_version"
      <*> v .:? "_seq_no"
      <*> v .:? "_primary_term"
      <*> v .:? "fields"
  parseJSON _ = empty

eqlHitIndexLens :: Lens' (EQLHit a) (Maybe Text)
eqlHitIndexLens = lens eqlHitIndex (\x y -> x {eqlHitIndex = y})

eqlHitDocIdLens :: Lens' (EQLHit a) (Maybe Text)
eqlHitDocIdLens = lens eqlHitDocId (\x y -> x {eqlHitDocId = y})

eqlHitScoreLens :: Lens' (EQLHit a) (Maybe Double)
eqlHitScoreLens = lens eqlHitScore (\x y -> x {eqlHitScore = y})

eqlHitSourceLens :: Lens' (EQLHit a) (Maybe a)
eqlHitSourceLens = lens eqlHitSource (\x y -> x {eqlHitSource = y})

eqlHitVersionLens :: Lens' (EQLHit a) (Maybe Int)
eqlHitVersionLens = lens eqlHitVersion (\x y -> x {eqlHitVersion = y})

eqlHitSeqNoLens :: Lens' (EQLHit a) (Maybe Int)
eqlHitSeqNoLens = lens eqlHitSeqNo (\x y -> x {eqlHitSeqNo = y})

eqlHitPrimaryTermLens :: Lens' (EQLHit a) (Maybe Int)
eqlHitPrimaryTermLens =
  lens eqlHitPrimaryTerm (\x y -> x {eqlHitPrimaryTerm = y})

eqlHitFieldsLens :: Lens' (EQLHit a) (Maybe HitFields)
eqlHitFieldsLens = lens eqlHitFields (\x y -> x {eqlHitFields = y})

-- | EQL @hits@ container. Unlike 'SearchHits', EQL nests matched events
-- under the @events@ key (rather than @hits.hits@) and makes both
-- @total@ and @max_score@ optional. Sequence queries (@sequence ...@)
-- populate 'eqlHitsSequences' instead of 'eqlHitsEvents'; event queries
-- populate 'eqlHitsEvents' and leave 'eqlHitsSequences' as @Nothing@.
data EQLHits a = EQLHits
  { eqlHitsTotal :: Maybe EQLTotal,
    eqlHitsEvents :: [EQLHit a],
    eqlHitsSequences :: Maybe [EQLSequence a]
  }
  deriving stock (Eq, Show)

instance (FromJSON a) => FromJSON (EQLHits a) where
  parseJSON (Object v) =
    EQLHits
      <$> v .:? "total"
      <*> (v .:? "events" .!= [])
      <*> v .:? "sequences"
  parseJSON _ = empty

eqlHitsTotalLens :: Lens' (EQLHits a) (Maybe EQLTotal)
eqlHitsTotalLens = lens eqlHitsTotal (\x y -> x {eqlHitsTotal = y})

eqlHitsEventsLens :: Lens' (EQLHits a) [EQLHit a]
eqlHitsEventsLens = lens eqlHitsEvents (\x y -> x {eqlHitsEvents = y})

eqlHitsSequencesLens :: Lens' (EQLHits a) (Maybe [EQLSequence a])
eqlHitsSequencesLens = lens eqlHitsSequences (\x y -> x {eqlHitsSequences = y})

-- | One matched sequence returned by an EQL @sequence@ query. The
-- @events@ array is the ordered list of events that matched the
-- sequence clauses (carrying the same shape as 'EQLHit' elsewhere in
-- the result set); @join_keys@ carries the values that joined the
-- events into a sequence (typically the @by@ fields of the query).
-- @join_keys@ is modelled as @[Value]@ because the elements are
-- heterogeneous (one entry per @by@ field, type depends on the field).
data EQLSequence a = EQLSequence
  { eqlSequenceEvents :: [EQLHit a],
    eqlSequenceJoinKeys :: Maybe [Value]
  }
  deriving stock (Eq, Show)

instance (FromJSON a) => FromJSON (EQLSequence a) where
  parseJSON (Object v) =
    EQLSequence
      <$> (v .:? "events" .!= [])
      <*> v .:? "join_keys"
  parseJSON _ = empty

eqlSequenceEventsLens :: Lens' (EQLSequence a) [EQLHit a]
eqlSequenceEventsLens = lens eqlSequenceEvents (\x y -> x {eqlSequenceEvents = y})

eqlSequenceJoinKeysLens :: Lens' (EQLSequence a) (Maybe [Value])
eqlSequenceJoinKeysLens = lens eqlSequenceJoinKeys (\x y -> x {eqlSequenceJoinKeys = y})

-- | Point-in-time handle attached to an async EQL response when
-- @keep_on_completion@ is @true@.
data EQLPit = EQLPit
  { eqlPitId :: Text,
    eqlPitKeepAlive :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON EQLPit where
  parseJSON (Object v) =
    EQLPit
      <$> v .: "id"
      <*> v .:? "keep_alive"
  parseJSON x = typeMismatch "EQLPit" x

instance ToJSON EQLPit where
  toJSON EQLPit {..} =
    omitNulls
      [ "id" .= eqlPitId,
        "keep_alive" .= eqlPitKeepAlive
      ]

eqlPitIdLens :: Lens' EQLPit Text
eqlPitIdLens = lens eqlPitId (\x y -> x {eqlPitId = y})

eqlPitKeepAliveLens :: Lens' EQLPit (Maybe Text)
eqlPitKeepAliveLens =
  lens eqlPitKeepAlive (\x y -> x {eqlPitKeepAlive = y})

-- | Server-assigned identifier for an async EQL search. Returned in the
-- initial 'EQLResult' when 'eqlWaitForCompletionTimeout' elapses before
-- the search finishes; pass it to 'getEQLSearch' (and the status/delete
-- endpoints) to retrieve or manage the deferred results.
--
-- Modelled as a 'Text' newtype (rather than a record) so it round-trips
-- as a bare JSON string on the wire, matching @ScrollId@ and the other
-- search-handle newtypes.
newtype EQLSearchId = EQLSearchId {unEQLSearchId :: Text}
  deriving newtype (Eq, Ord, Show, ToJSON, FromJSON)

-- | Response body for the EQL @POST /{index}/_eql/search@ API and the
-- async follow-up @GET /_eql/search\/{id}@.
eqlSearchIdLens :: Lens' EQLSearchId Text
eqlSearchIdLens = lens unEQLSearchId (\x y -> x {unEQLSearchId = y})

-- | Response body for the EQL @POST /{index}/_eql/search@ API.
--
-- Synchronous responses omit 'eqlIsRunning' and 'eqlPits'; async
-- responses (when @wait_for_completion_timeout@ elapses) carry them,
-- populate 'eqlId' so the deferred results can be fetched with
-- @GET /_eql/search\/{id}@, and leave 'eqlHits' empty until that
-- follow-up call. 'eqlIsPartial' is set by the GET endpoint when a
-- search returned partial results (e.g. after a shard failure or a
-- timeout); callers polling for completion should treat @Just True@ as
-- terminal rather than retrying.
data EQLResult a = EQLResult
  { eqlId :: Maybe EQLSearchId,
    eqlIsRunning :: Maybe Bool,
    eqlIsPartial :: Maybe Bool,
    eqlDidTimeout :: Maybe Bool,
    eqlTimedOut :: Maybe Bool,
    eqlTook :: Maybe Int,
    eqlTotal :: Maybe EQLTotal,
    eqlHits :: Maybe (EQLHits a),
    eqlPits :: Maybe [EQLPit]
  }
  deriving stock (Eq, Show)

instance (FromJSON a) => FromJSON (EQLResult a) where
  parseJSON (Object v) =
    EQLResult
      <$> v .:? "id"
      <*> v .:? "is_running"
      <*> v .:? "is_partial"
      <*> v .:? "did_timeout"
      <*> v .:? "timed_out"
      <*> v .:? "took"
      <*> v .:? "total"
      <*> v .:? "hits"
      <*> v .:? "pits"
  parseJSON x = typeMismatch "EQLResult" x

eqlIdLens :: Lens' (EQLResult a) (Maybe EQLSearchId)
eqlIdLens = lens eqlId (\x y -> x {eqlId = y})

eqlIsRunningLens :: Lens' (EQLResult a) (Maybe Bool)
eqlIsRunningLens = lens eqlIsRunning (\x y -> x {eqlIsRunning = y})

-- | See 'eqlIsPartial'.
eqlIsPartialLens :: Lens' (EQLResult a) (Maybe Bool)
eqlIsPartialLens = lens eqlIsPartial (\x y -> x {eqlIsPartial = y})

eqlDidTimeoutLens :: Lens' (EQLResult a) (Maybe Bool)
eqlDidTimeoutLens = lens eqlDidTimeout (\x y -> x {eqlDidTimeout = y})

eqlTimedOutLens :: Lens' (EQLResult a) (Maybe Bool)
eqlTimedOutLens = lens eqlTimedOut (\x y -> x {eqlTimedOut = y})

eqlTookLens :: Lens' (EQLResult a) (Maybe Int)
eqlTookLens = lens eqlTook (\x y -> x {eqlTook = y})

eqlTotalLens :: Lens' (EQLResult a) (Maybe EQLTotal)
eqlTotalLens = lens eqlTotal (\x y -> x {eqlTotal = y})

eqlHitsLens :: Lens' (EQLResult a) (Maybe (EQLHits a))
eqlHitsLens = lens eqlHits (\x y -> x {eqlHits = y})

eqlPitsLens :: Lens' (EQLResult a) (Maybe [EQLPit])
eqlPitsLens = lens eqlPits (\x y -> x {eqlPits = y})

-- | Response body for the EQL status API
-- @GET /_eql/search/status\/{id}@ (Elasticsearch >= 7.10).
--
-- This lightweight endpoint returns only the status of an async EQL
-- search without fetching the results. When 'eqlStatusIsRunning' is
-- @'Just' 'False'@, 'eqlStatusCompletionStatus' holds the HTTP status
-- code of the completed search (200 on success, 404 if the search
-- found no matching index, etc.). 'eqlStatusStartTimeInMillis' is
-- present for running searches; 'eqlStatusExpirationTimeInMillis' may
-- be present on some server versions.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-eql-get-status>.
data EQLStatus = EQLStatus
  { eqlStatusId :: Maybe EQLSearchId,
    eqlStatusIsRunning :: Maybe Bool,
    eqlStatusIsPartial :: Maybe Bool,
    eqlStatusStartTimeInMillis :: Maybe Int,
    eqlStatusCompletionStatus :: Maybe Int,
    eqlStatusExpirationTimeInMillis :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON EQLStatus where
  parseJSON (Object v) =
    EQLStatus
      <$> v .:? "id"
      <*> v .:? "is_running"
      <*> v .:? "is_partial"
      <*> v .:? "start_time_in_millis"
      <*> v .:? "completion_status"
      <*> v .:? "expiration_time_in_millis"
  parseJSON x = typeMismatch "EQLStatus" x

eqlStatusIdLens :: Lens' EQLStatus (Maybe EQLSearchId)
eqlStatusIdLens = lens eqlStatusId (\x y -> x {eqlStatusId = y})

eqlStatusIsRunningLens :: Lens' EQLStatus (Maybe Bool)
eqlStatusIsRunningLens = lens eqlStatusIsRunning (\x y -> x {eqlStatusIsRunning = y})

eqlStatusIsPartialLens :: Lens' EQLStatus (Maybe Bool)
eqlStatusIsPartialLens = lens eqlStatusIsPartial (\x y -> x {eqlStatusIsPartial = y})

eqlStatusStartTimeInMillisLens :: Lens' EQLStatus (Maybe Int)
eqlStatusStartTimeInMillisLens =
  lens eqlStatusStartTimeInMillis (\x y -> x {eqlStatusStartTimeInMillis = y})

eqlStatusCompletionStatusLens :: Lens' EQLStatus (Maybe Int)
eqlStatusCompletionStatusLens = lens eqlStatusCompletionStatus (\x y -> x {eqlStatusCompletionStatus = y})

eqlStatusExpirationTimeInMillisLens :: Lens' EQLStatus (Maybe Int)
eqlStatusExpirationTimeInMillisLens =
  lens eqlStatusExpirationTimeInMillis (\x y -> x {eqlStatusExpirationTimeInMillis = y})
