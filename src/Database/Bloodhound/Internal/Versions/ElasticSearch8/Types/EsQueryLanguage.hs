{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.EsQueryLanguage
  ( ESQLRequest (..),
    ESQLResult (..),
    ESQLColumn (..),
    AsyncESQLRequest (..),
    mkAsyncESQLRequest,
    AsyncESQLId (..),
    AsyncESQLResult (..),
    ESQLQueryOptions (..),
    defaultESQLQueryOptions,
    esqlOptionsParams,
    GetAsyncESQLOptions (..),
    defaultGetAsyncESQLOptions,
    getAsyncESQLOptionsParams,
    esqlQueryLens,
    esqlLocaleLens,
    esqlTimeZoneLens,
    esqlFilterLens,
    esqlParamsLens,
    esqlColumnarLens,
    esqlProfileLens,
    esqlTablesLens,
    esqlIncludeCcsMetadataLens,
    esqlIncludeExecutionMetadataLens,
    esqlIsPartialLens,
    esqlAllColumnsLens,
    esqlClustersLens,
    esqlProfileValueLens,
    esqlColumnsLens,
    esqlValuesLens,
    esqlTookLens,
    esqlColumnNameLens,
    esqlColumnTypeLens,
    asyncESQLRequestBaseLens,
    asyncESQLRequestWaitForCompletionTimeoutLens,
    asyncESQLRequestKeepAliveLens,
    asyncESQLRequestKeepOnCompletionLens,
    esqloDelimiterLens,
    esqloDropNullColumnsLens,
    esqloAllowPartialResultsLens,
    gaesqloWaitForCompletionTimeoutLens,
    gaesqloKeepAliveLens,
    gaesqloDropNullColumnsLens,
    asyncESQLIdLens,
    asyncESQLResultIdLens,
    asyncESQLResultIsRunningLens,
    asyncESQLResultIsPartialLens,
    asyncESQLResultStartTimeInMillisLens,
    asyncESQLResultExpirationTimeInMillisLens,
    asyncESQLResultCompletionTimeInMillisLens,
    asyncESQLResultTookLens,
    asyncESQLResultDocumentsFoundLens,
    asyncESQLResultValuesLoadedLens,
    asyncESQLResultColumnsLens,
    asyncESQLResultValuesLens,
  )
where

import Data.Aeson.KeyMap (union)
import qualified Data.Aeson.KeyMap as KM
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Filter)

-- | Request body for the ES|QL @POST /_query@ API (Elasticsearch 8.11+).
--
-- Only 'esqlQuery' is required; it holds the ES|QL pipe-language source
-- (e.g. @"FROM logs | LIMIT 10"@). Optional fields are forwarded verbatim
-- to the server and rendered as JSON @null@-dropped keys.
--
-- The fields 'esqlColumnar', 'esqlProfile' and 'esqlIncludeCcsMetadata'
-- are also accepted by the async @POST /_query/async@ endpoint; they live
-- here (on the base request) rather than on 'AsyncESQLRequest' so the
-- async builder can simply forward them via 'asyncESQLRequestBase'.
--
-- @field_multi_value_leniency@ was previously modelled here but is not
-- present in the current ES docs (deprecated\/removed); it has been
-- dropped. Callers that previously set it can simply omit it.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-rest.html>.
data ESQLRequest = ESQLRequest
  { esqlQuery :: Text,
    esqlLocale :: Maybe Text,
    esqlTimeZone :: Maybe Text,
    esqlFilter :: Maybe Filter,
    esqlParams :: Maybe [Value],
    -- | @columnar@ — request columnar rather than row-oriented @values@
    -- in the response. Also honoured by the async endpoint.
    esqlColumnar :: Maybe Bool,
    -- | @profile@ — when @'Just' 'True'@ the response carries a @profile@
    -- object (an opaque aeson 'Value' on the async result type). Also
    -- honoured by the async endpoint.
    esqlProfile :: Maybe Bool,
    -- | @tables@ — LOOKUP join tables (ES 8.18+), an opaque JSON object
    -- mapping table names to row arrays. Encoded verbatim.
    esqlTables :: Maybe Value,
    -- | @include_ccs_metadata@ — include cross-cluster search metadata in
    -- the response when applicable. Also honoured by the async endpoint.
    esqlIncludeCcsMetadata :: Maybe Bool,
    -- | @include_execution_metadata@ — attach execution metadata to the
    -- response.
    esqlIncludeExecutionMetadata :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON ESQLRequest where
  toJSON ESQLRequest {..} =
    omitNulls
      [ "query" .= esqlQuery,
        "locale" .= esqlLocale,
        "time_zone" .= esqlTimeZone,
        "filter" .= esqlFilter,
        "params" .= esqlParams,
        "columnar" .= esqlColumnar,
        "profile" .= esqlProfile,
        "tables" .= esqlTables,
        "include_ccs_metadata" .= esqlIncludeCcsMetadata,
        "include_execution_metadata" .= esqlIncludeExecutionMetadata
      ]

instance FromJSON ESQLRequest where
  parseJSON (Object o) =
    ESQLRequest
      <$> o .: "query"
      <*> o .:? "locale"
      <*> o .:? "time_zone"
      <*> o .:? "filter"
      <*> o .:? "params"
      <*> o .:? "columnar"
      <*> o .:? "profile"
      <*> o .:? "tables"
      <*> o .:? "include_ccs_metadata"
      <*> o .:? "include_execution_metadata"
  parseJSON x = typeMismatch "ESQLRequest" x

esqlQueryLens :: Lens' ESQLRequest Text
esqlQueryLens = lens esqlQuery (\x y -> x {esqlQuery = y})

esqlLocaleLens :: Lens' ESQLRequest (Maybe Text)
esqlLocaleLens = lens esqlLocale (\x y -> x {esqlLocale = y})

esqlTimeZoneLens :: Lens' ESQLRequest (Maybe Text)
esqlTimeZoneLens = lens esqlTimeZone (\x y -> x {esqlTimeZone = y})

esqlFilterLens :: Lens' ESQLRequest (Maybe Filter)
esqlFilterLens = lens esqlFilter (\x y -> x {esqlFilter = y})

esqlParamsLens :: Lens' ESQLRequest (Maybe [Value])
esqlParamsLens = lens esqlParams (\x y -> x {esqlParams = y})

esqlColumnarLens :: Lens' ESQLRequest (Maybe Bool)
esqlColumnarLens = lens esqlColumnar (\x y -> x {esqlColumnar = y})

esqlProfileLens :: Lens' ESQLRequest (Maybe Bool)
esqlProfileLens = lens esqlProfile (\x y -> x {esqlProfile = y})

esqlTablesLens :: Lens' ESQLRequest (Maybe Value)
esqlTablesLens = lens esqlTables (\x y -> x {esqlTables = y})

esqlIncludeCcsMetadataLens :: Lens' ESQLRequest (Maybe Bool)
esqlIncludeCcsMetadataLens =
  lens esqlIncludeCcsMetadata (\x y -> x {esqlIncludeCcsMetadata = y})

esqlIncludeExecutionMetadataLens :: Lens' ESQLRequest (Maybe Bool)
esqlIncludeExecutionMetadataLens =
  lens esqlIncludeExecutionMetadata (\x y -> x {esqlIncludeExecutionMetadata = y})

-- | Column descriptor in an 'ESQLResult'. The server emits a @type@ string
-- such as @"long"@, @"keyword"@, @"text"@, @"double"@, @"date"@, etc.
data ESQLColumn = ESQLColumn
  { esqlColumnName :: Text,
    esqlColumnType :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON ESQLColumn where
  toJSON ESQLColumn {..} =
    object
      [ "name" .= esqlColumnName,
        "type" .= esqlColumnType
      ]

instance FromJSON ESQLColumn where
  parseJSON (Object o) =
    ESQLColumn
      <$> o .: "name"
      <*> o .: "type"
  parseJSON x = typeMismatch "ESQLColumn" x

esqlColumnNameLens :: Lens' ESQLColumn Text
esqlColumnNameLens = lens esqlColumnName (\x y -> x {esqlColumnName = y})

esqlColumnTypeLens :: Lens' ESQLColumn Text
esqlColumnTypeLens = lens esqlColumnType (\x y -> x {esqlColumnType = y})

-- | Response body for the ES|QL @POST /_query@ API.
--
-- Mirrors the Elasticsearch @esql._types.EsqlResult@ spec, whose required
-- keys are @columns@ and @values@; the remaining fields are present on
-- every observed synchronous response but are decoded leniently where the
-- spec allows absence. The phantom @total_rows@ and @is_running@ keys the
-- binding previously carried are gone: ES never emits @total_rows@ on this
-- endpoint, and @is_running@ is meaningful only on the async
-- 'AsyncESQLResult' shape (it is always @false@ on a completed synchronous
-- response, so modelling it just hid a constant).
--
-- * @is_partial@ — @true@ when the query returned a partial result set
--   (e.g. a shard was unavailable and @allow_partial_results@ was set).
--   Strict: the server always emits it on the synchronous endpoint.
-- * @all_columns@ — @true@ when the @columns@ array reflects every column
--   the query produced (no @drop_null_columns@ pruning was applied).
-- * @_clusters@ — cross-cluster search summary; opaque because the binding
--   does not model the per-cluster sub-document.
-- * @profile@ — execution profile; present only when the request set
--   'esqlProfile' to @'Just' 'True'@. Kept as the field name
--   @esqlProfileValue@ (and lens 'esqlProfileValueLens') to avoid clashing
--   with 'esqlProfile' / 'esqlProfileLens' (the request-side flag) in this module.
data ESQLResult = ESQLResult
  { esqlIsPartial :: Bool,
    esqlAllColumns :: Maybe Bool,
    esqlColumns :: [ESQLColumn],
    esqlValues :: [[Value]],
    esqlClusters :: Maybe Value,
    esqlProfileValue :: Maybe Value,
    esqlTook :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON ESQLResult where
  toJSON ESQLResult {..} =
    omitNulls
      [ "is_partial" .= esqlIsPartial,
        "all_columns" .= esqlAllColumns,
        "columns" .= esqlColumns,
        "values" .= esqlValues,
        "_clusters" .= esqlClusters,
        "profile" .= esqlProfileValue,
        "took" .= esqlTook
      ]

instance FromJSON ESQLResult where
  parseJSON (Object o) =
    ESQLResult
      <$> o .: "is_partial"
      <*> o .:? "all_columns"
      <*> o .: "columns"
      <*> o .: "values"
      <*> o .:? "_clusters"
      <*> o .:? "profile"
      <*> o .:? "took"
  parseJSON x = typeMismatch "ESQLResult" x

esqlIsPartialLens :: Lens' ESQLResult Bool
esqlIsPartialLens = lens esqlIsPartial (\x y -> x {esqlIsPartial = y})

esqlAllColumnsLens :: Lens' ESQLResult (Maybe Bool)
esqlAllColumnsLens = lens esqlAllColumns (\x y -> x {esqlAllColumns = y})

esqlColumnsLens :: Lens' ESQLResult [ESQLColumn]
esqlColumnsLens = lens esqlColumns (\x y -> x {esqlColumns = y})

esqlValuesLens :: Lens' ESQLResult [[Value]]
esqlValuesLens = lens esqlValues (\x y -> x {esqlValues = y})

esqlClustersLens :: Lens' ESQLResult (Maybe Value)
esqlClustersLens = lens esqlClusters (\x y -> x {esqlClusters = y})

esqlProfileValueLens :: Lens' ESQLResult (Maybe Value)
esqlProfileValueLens = lens esqlProfileValue (\x y -> x {esqlProfileValue = y})

esqlTookLens :: Lens' ESQLResult (Maybe Int)
esqlTookLens = lens esqlTook (\x y -> x {esqlTook = y})

-- | Request body for the async ES|QL @POST /_query/async@ API
-- (Elasticsearch 8.11+, identical wire format in ES9).
--
-- Wraps a regular 'ESQLRequest' with the async-only body parameters ES
-- accepts on this endpoint. The synchronous @POST /_query@ endpoint
-- rejects these keys, which is why they live here rather than on
-- 'ESQLRequest' itself.
--
-- * @wait_for_completion_timeout@ — duration string (e.g. @"5s"@) the
--   server waits before either returning the completed result or
--   deferring and returning only an 'AsyncESQLId' to poll. 'Nothing'
--   uses the server default (currently @1s@).
-- * @keep_alive@ — duration string (e.g. @"10d"@) controlling how long
--   the stored result remains retrievable after the query completes.
--   'Nothing' uses the server default (currently 5 days).
-- * @keep_on_completion@ — when @'Just' 'True'@ the result is stored
--   even if the query finished synchronously within
--   @wait_for_completion_timeout@.
--
-- The @columnar@, @profile@ and @include_ccs_metadata@ parameters are
-- accepted by /both/ endpoints and therefore live on the base
-- 'ESQLRequest'; set them there and they are forwarded automatically
-- when the async builder encodes the merged body. Note that the encoder
-- forwards /every/ base field verbatim, so fields not documented for the
-- async endpoint (e.g. 'esqlTables', 'esqlIncludeExecutionMetadata') are
-- the caller's responsibility — leave them 'Nothing' for async use.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-async.html>.
data AsyncESQLRequest = AsyncESQLRequest
  { asyncESQLRequestBase :: ESQLRequest,
    asyncESQLRequestWaitForCompletionTimeout :: Maybe Text,
    asyncESQLRequestKeepAlive :: Maybe Text,
    asyncESQLRequestKeepOnCompletion :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | Smart constructor that promotes a plain 'ESQLRequest' to an
-- 'AsyncESQLRequest' with every async-only field defaulted to
-- 'Nothing' (use the record-update syntax or the @*@Lens setters to
-- populate them).
mkAsyncESQLRequest :: ESQLRequest -> AsyncESQLRequest
mkAsyncESQLRequest base =
  AsyncESQLRequest
    { asyncESQLRequestBase = base,
      asyncESQLRequestWaitForCompletionTimeout = Nothing,
      asyncESQLRequestKeepAlive = Nothing,
      asyncESQLRequestKeepOnCompletion = Nothing
    }

instance ToJSON AsyncESQLRequest where
  toJSON areq =
    case toJSON (asyncESQLRequestBase areq) of
      Object baseObj -> Object (baseObj `union` asyncFields)
      other -> other
    where
      asyncFields =
        omitNullsKeyMap
          [ "wait_for_completion_timeout" .= asyncESQLRequestWaitForCompletionTimeout areq,
            "keep_alive" .= asyncESQLRequestKeepAlive areq,
            "keep_on_completion" .= asyncESQLRequestKeepOnCompletion areq
          ]

instance FromJSON AsyncESQLRequest where
  parseJSON (Object o) =
    AsyncESQLRequest
      <$> parseJSON (Object o)
      <*> o .:? "wait_for_completion_timeout"
      <*> o .:? "keep_alive"
      <*> o .:? "keep_on_completion"
  parseJSON x = typeMismatch "AsyncESQLRequest" x

asyncESQLRequestBaseLens :: Lens' AsyncESQLRequest ESQLRequest
asyncESQLRequestBaseLens =
  lens asyncESQLRequestBase (\x y -> x {asyncESQLRequestBase = y})

asyncESQLRequestWaitForCompletionTimeoutLens :: Lens' AsyncESQLRequest (Maybe Text)
asyncESQLRequestWaitForCompletionTimeoutLens =
  lens
    asyncESQLRequestWaitForCompletionTimeout
    (\x y -> x {asyncESQLRequestWaitForCompletionTimeout = y})

asyncESQLRequestKeepAliveLens :: Lens' AsyncESQLRequest (Maybe Text)
asyncESQLRequestKeepAliveLens =
  lens asyncESQLRequestKeepAlive (\x y -> x {asyncESQLRequestKeepAlive = y})

asyncESQLRequestKeepOnCompletionLens :: Lens' AsyncESQLRequest (Maybe Bool)
asyncESQLRequestKeepOnCompletionLens =
  lens asyncESQLRequestKeepOnCompletion (\x y -> x {asyncESQLRequestKeepOnCompletion = y})

-- | Identifies an async ES|QL query in the @\/_query\/async\/{id}@ URL
-- path. Wraps 'Text' so it round-trips through JSON as a bare string.
newtype AsyncESQLId = AsyncESQLId {unAsyncESQLId :: Text}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

asyncESQLIdLens :: Lens' AsyncESQLId Text
asyncESQLIdLens = lens unAsyncESQLId (\x y -> x {unAsyncESQLId = y})

-- | Response shape for the async ES|QL API
-- (@POST \/_query\/async@ and @GET \/_query\/async\/{id}@). The same record
-- covers both the submission and the polling responses because ES uses a
-- single wire shape — only field presence differs.
--
-- While the query is still running @asyncESQLResultIsRunning@ is @True@,
-- @asyncESQLResultColumns@\/@asyncESQLResultValues@ are empty (or absent),
-- and @asyncESQLResultCompletionTimeInMillis@ is absent. The
-- @asyncESQLResultId@ is present only when ES deferred the result (because
-- @wait_for_completion_timeout@ elapsed before completion); a synchronous
-- completion within the timeout omits it.
--
-- Field set verified against an Elasticsearch 9.3 backend: @id@,
-- @is_running@, @is_partial@, @took@, @start_time_in_millis@,
-- @expiration_time_in_millis@, @completion_time_in_millis@,
-- @documents_found@, @values_loaded@, @columns@, @values@ and (when
-- requested) @profile@.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-async.html>.
data AsyncESQLResult = AsyncESQLResult
  { asyncESQLResultId :: Maybe AsyncESQLId,
    asyncESQLResultIsRunning :: Bool,
    asyncESQLResultIsPartial :: Bool,
    asyncESQLResultStartTimeInMillis :: Maybe Int,
    asyncESQLResultExpirationTimeInMillis :: Maybe Int,
    asyncESQLResultCompletionTimeInMillis :: Maybe Int,
    asyncESQLResultTook :: Maybe Int,
    asyncESQLResultDocumentsFound :: Maybe Int,
    asyncESQLResultValuesLoaded :: Maybe Int,
    asyncESQLResultColumns :: Maybe [ESQLColumn],
    asyncESQLResultValues :: Maybe [[Value]],
    asyncESQLResultProfile :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON AsyncESQLResult where
  parseJSON = withObject "AsyncESQLResult" $ \v ->
    AsyncESQLResult
      <$> v .:? "id"
      <*> v .:? "is_running" .!= False
      <*> v .:? "is_partial" .!= True
      <*> v .:? "start_time_in_millis"
      <*> v .:? "expiration_time_in_millis"
      <*> v .:? "completion_time_in_millis"
      <*> v .:? "took"
      <*> v .:? "documents_found"
      <*> v .:? "values_loaded"
      <*> v .:? "columns"
      <*> v .:? "values"
      <*> v .:? "profile"

-- Note: no 'ToJSON' instance, by precedent with 'AsyncSearchResult' —
-- response types are decode-only. 'AsyncESQLId' (a path-wrapping newtype)
-- does round-trip.

asyncESQLResultIdLens :: Lens' AsyncESQLResult (Maybe AsyncESQLId)
asyncESQLResultIdLens =
  lens asyncESQLResultId (\x y -> x {asyncESQLResultId = y})

asyncESQLResultIsRunningLens :: Lens' AsyncESQLResult Bool
asyncESQLResultIsRunningLens =
  lens asyncESQLResultIsRunning (\x y -> x {asyncESQLResultIsRunning = y})

asyncESQLResultIsPartialLens :: Lens' AsyncESQLResult Bool
asyncESQLResultIsPartialLens =
  lens asyncESQLResultIsPartial (\x y -> x {asyncESQLResultIsPartial = y})

asyncESQLResultStartTimeInMillisLens :: Lens' AsyncESQLResult (Maybe Int)
asyncESQLResultStartTimeInMillisLens =
  lens asyncESQLResultStartTimeInMillis (\x y -> x {asyncESQLResultStartTimeInMillis = y})

asyncESQLResultExpirationTimeInMillisLens :: Lens' AsyncESQLResult (Maybe Int)
asyncESQLResultExpirationTimeInMillisLens =
  lens asyncESQLResultExpirationTimeInMillis (\x y -> x {asyncESQLResultExpirationTimeInMillis = y})

asyncESQLResultCompletionTimeInMillisLens :: Lens' AsyncESQLResult (Maybe Int)
asyncESQLResultCompletionTimeInMillisLens =
  lens asyncESQLResultCompletionTimeInMillis (\x y -> x {asyncESQLResultCompletionTimeInMillis = y})

asyncESQLResultTookLens :: Lens' AsyncESQLResult (Maybe Int)
asyncESQLResultTookLens =
  lens asyncESQLResultTook (\x y -> x {asyncESQLResultTook = y})

asyncESQLResultDocumentsFoundLens :: Lens' AsyncESQLResult (Maybe Int)
asyncESQLResultDocumentsFoundLens =
  lens asyncESQLResultDocumentsFound (\x y -> x {asyncESQLResultDocumentsFound = y})

asyncESQLResultValuesLoadedLens :: Lens' AsyncESQLResult (Maybe Int)
asyncESQLResultValuesLoadedLens =
  lens asyncESQLResultValuesLoaded (\x y -> x {asyncESQLResultValuesLoaded = y})

asyncESQLResultColumnsLens :: Lens' AsyncESQLResult (Maybe [ESQLColumn])
asyncESQLResultColumnsLens =
  lens asyncESQLResultColumns (\x y -> x {asyncESQLResultColumns = y})

asyncESQLResultValuesLens :: Lens' AsyncESQLResult (Maybe [[Value]])
asyncESQLResultValuesLens =
  lens asyncESQLResultValues (\x y -> x {asyncESQLResultValues = y})

-- | URI query parameters accepted by the synchronous ES|QL
-- @POST /_query@ endpoint. Each field maps 1:1 to a query-string
-- parameter documented at
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-esql-query>.
--
-- The @format@ parameter is deliberately /not/ modelled here: every
-- non-JSON format (csv, tsv, txt, yaml, arrow, ...) would break the
-- typed 'ESQLResult' decoder. Exposing it requires a raw-response
-- variant and is tracked separately.
--
-- 'Nothing' fields are omitted, so 'defaultESQLQueryOptions' produces
-- an empty query string and a call made with it is byte-identical to
-- the legacy parameterless 'esql' wire shape. The shape mirrors
-- 'Database.Bloodhound.Internal.Versions.Common.Types.PointInTime.PITOptions'.
data ESQLQueryOptions = ESQLQueryOptions
  { -- | @delimiter@ — single character used as a field separator. Only
    -- relevant when @format@ is a delimited text format (csv\/tsv); the
    -- server ignores it otherwise. Kept as 'Text' so the caller can pass
    -- any single character.
    esqloDelimiter :: Maybe Text,
    -- | @drop_null_columns@ — remove columns whose every value is @null@
    -- from the result.
    esqloDropNullColumns :: Maybe Bool,
    -- | @allow_partial_results@ — when @'Just' 'True'@, return partial
    -- results if the query fails on a data node (e.g. due to a shard
    -- being unavailable) rather than failing the whole request.
    esqloAllowPartialResults :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'ESQLQueryOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so a call made with this value is byte-identical to
-- a parameterless call.
defaultESQLQueryOptions :: ESQLQueryOptions
defaultESQLQueryOptions =
  ESQLQueryOptions
    { esqloDelimiter = Nothing,
      esqloDropNullColumns = Nothing,
      esqloAllowPartialResults = Nothing
    }

esqloDelimiterLens :: Lens' ESQLQueryOptions (Maybe Text)
esqloDelimiterLens = lens esqloDelimiter (\x y -> x {esqloDelimiter = y})

esqloDropNullColumnsLens :: Lens' ESQLQueryOptions (Maybe Bool)
esqloDropNullColumnsLens =
  lens esqloDropNullColumns (\x y -> x {esqloDropNullColumns = y})

esqloAllowPartialResultsLens :: Lens' ESQLQueryOptions (Maybe Bool)
esqloAllowPartialResultsLens =
  lens esqloAllowPartialResults (\x y -> x {esqloAllowPartialResults = y})

-- | Render 'ESQLQueryOptions' as a list of @(key, value)@ query
-- parameters suitable for 'withQueries'. 'Nothing' fields are omitted,
-- so 'defaultESQLQueryOptions' produces '[]'. Booleans render as the
-- strings @"true"@\/@"false"@. The order of the returned list is
-- stable but /unspecified/ — callers (including tests) should treat it
-- as a set. The underlying 'withQueries' is order-insensitive.
esqlOptionsParams :: ESQLQueryOptions -> [(Text, Maybe Text)]
esqlOptionsParams opts =
  catMaybes
    [ ("delimiter",) . Just <$> esqloDelimiter opts,
      ("drop_null_columns",) . Just . boolQP <$> esqloDropNullColumns opts,
      ("allow_partial_results",) . Just . boolQP <$> esqloAllowPartialResults opts
    ]
  where
    boolQP True = "true"
    boolQP False = "false"

-- | URI query parameters accepted by the async ES|QL
-- @GET /_query\/async\/{id}@ polling endpoint. Each field maps 1:1 to a
-- query-string parameter documented at
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-esql-async-query>.
--
-- This is a distinct type from 'ESQLQueryOptions' because the GET polling
-- operation exposes a different parameter surface than the POST
-- submission: @wait_for_completion_timeout@ and @keep_alive@ (both
-- duration strings, modelled as 'Text') and @drop_null_columns@. The
-- @delimiter@\/@allow_partial_results@ parameters are not accepted by the
-- GET operation, and @format@ is deliberately omitted for the same
-- reason as in 'ESQLQueryOptions' (a non-JSON format would break the
-- typed 'AsyncESQLResult' decoder — see the note at 'ESQLQueryOptions').
--
-- 'Nothing' fields are omitted, so 'defaultGetAsyncESQLOptions' produces
-- an empty query string and a call made with it is byte-identical to the
-- legacy parameterless 'Database.Bloodhound.ElasticSearch8.Requests.getAsyncESQL'
-- wire shape (passing @'Nothing'@ for the timeout).
data GetAsyncESQLOptions = GetAsyncESQLOptions
  { -- | @wait_for_completion_timeout@ — how long to wait for the query
    -- to complete before returning the current state, as a duration
    -- string such as @"5s"@. 'Nothing' returns immediately.
    gaesqloWaitForCompletionTimeout :: Maybe Text,
    -- | @keep_alive@ — how long to keep the async result available for
    -- subsequent polling, as a duration string such as @"10d"@. Extends
    -- the retention of a still-running or completed result.
    gaesqloKeepAlive :: Maybe Text,
    -- | @drop_null_columns@ — remove columns whose every value is @null@
    -- from the (partial or final) result.
    gaesqloDropNullColumns :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'GetAsyncESQLOptions' with every parameter set to 'Nothing'.
-- Produces no query string, so a call made with this value is
-- byte-identical to a parameterless poll.
defaultGetAsyncESQLOptions :: GetAsyncESQLOptions
defaultGetAsyncESQLOptions =
  GetAsyncESQLOptions
    { gaesqloWaitForCompletionTimeout = Nothing,
      gaesqloKeepAlive = Nothing,
      gaesqloDropNullColumns = Nothing
    }

gaesqloWaitForCompletionTimeoutLens :: Lens' GetAsyncESQLOptions (Maybe Text)
gaesqloWaitForCompletionTimeoutLens =
  lens gaesqloWaitForCompletionTimeout (\x y -> x {gaesqloWaitForCompletionTimeout = y})

gaesqloKeepAliveLens :: Lens' GetAsyncESQLOptions (Maybe Text)
gaesqloKeepAliveLens =
  lens gaesqloKeepAlive (\x y -> x {gaesqloKeepAlive = y})

gaesqloDropNullColumnsLens :: Lens' GetAsyncESQLOptions (Maybe Bool)
gaesqloDropNullColumnsLens =
  lens gaesqloDropNullColumns (\x y -> x {gaesqloDropNullColumns = y})

-- | Render 'GetAsyncESQLOptions' as a list of @(key, value)@ query
-- parameters suitable for 'withQueries'. 'Nothing' fields are omitted,
-- so 'defaultGetAsyncESQLOptions' produces @[]@. Booleans render as the
-- strings @"true"@\/@"false"@. The order is stable but /unspecified/ —
-- callers (including tests) should treat it as a set; 'withQueries' is
-- order-insensitive.
getAsyncESQLOptionsParams :: GetAsyncESQLOptions -> [(Text, Maybe Text)]
getAsyncESQLOptionsParams opts =
  catMaybes
    [ ("wait_for_completion_timeout",) . Just <$> gaesqloWaitForCompletionTimeout opts,
      ("keep_alive",) . Just <$> gaesqloKeepAlive opts,
      ("drop_null_columns",) . Just . boolQP <$> gaesqloDropNullColumns opts
    ]
  where
    boolQP True = "true"
    boolQP False = "false"

-- | Build a 'KM.KeyMap' from a list of @(key, value)@ pairs, dropping
-- entries whose value encodes to JSON @null@. Mirrors the behaviour of
-- 'omitNulls' but returns a 'KM.KeyMap' so it can be 'union'ed with the
-- base 'ESQLRequest' object when encoding an 'AsyncESQLRequest'.
omitNullsKeyMap :: [(Key, Value)] -> KM.KeyMap Value
omitNullsKeyMap = foldr go mempty
  where
    go (_, Null) acc = acc
    go (k, v) acc = KM.insert k v acc
