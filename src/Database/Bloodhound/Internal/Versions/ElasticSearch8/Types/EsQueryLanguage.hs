{-# LANGUAGE LambdaCase #-}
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
    EsqlClusters (..),
    EsqlClusterDetails (..),
    EsqlClusterStatus (..),
    esqlClusterStatusToText,
    esqlClusterStatusFromText,
    EsqlProfile (..),
    EsqlProfileSection (..),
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
    esqlClustersTotalLens,
    esqlClustersSuccessfulLens,
    esqlClustersRunningLens,
    esqlClustersSkippedLens,
    esqlClustersPartialLens,
    esqlClustersFailedLens,
    esqlClustersDetailsLens,
    esqlClustersOtherLens,
    esqlClusterDetailsStatusLens,
    esqlClusterDetailsIndicesLens,
    esqlClusterDetailsShardsLens,
    esqlClusterDetailsFailuresLens,
    esqlClusterDetailsOtherLens,
    esqlProfileShardsLens,
    esqlProfileProfilesLens,
    esqlProfileOtherLens,
    esqlProfileSectionPhaseLens,
    esqlProfileSectionDescriptionLens,
    esqlProfileSectionTimeLens,
    esqlProfileSectionChildrenLens,
    esqlProfileSectionOtherLens,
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
    asyncESQLResultClustersLens,
    asyncESQLResultProfileLens,
  )
where

import qualified Data.Aeson.Key as K
import Data.Aeson.KeyMap (union)
import qualified Data.Aeson.KeyMap as KM
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes (ShardResult)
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
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/esql-rest.html>.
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
-- * @_clusters@ — cross-cluster search summary. Typed as 'EsqlClusters'
--   (six counters plus a per-cluster @details@ map); any future keys ES
--   adds to the top-level object survive a round trip via
--   'esqlClustersOther'.
-- * @profile@ — execution profile; present only when the request set
--   'esqlProfile' to @'Just' 'True'@. Kept as the field name
--   @esqlProfileValue@ (and lens 'esqlProfileValueLens') to avoid clashing
--   with 'esqlProfile' / 'esqlProfileLens' (the request-side flag) in this module.
--   ES marks the inner shape as currently unstable; 'EsqlProfile' exposes the
--   documented Lucene-profile projections (@shards@, @profiles[]@) and
--   captures everything else verbatim in 'esqlProfileOther'.
data ESQLResult = ESQLResult
  { esqlIsPartial :: Bool,
    esqlAllColumns :: Maybe Bool,
    esqlColumns :: [ESQLColumn],
    esqlValues :: [[Value]],
    esqlClusters :: Maybe EsqlClusters,
    esqlProfileValue :: Maybe EsqlProfile,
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

esqlClustersLens :: Lens' ESQLResult (Maybe EsqlClusters)
esqlClustersLens = lens esqlClusters (\x y -> x {esqlClusters = y})

esqlProfileValueLens :: Lens' ESQLResult (Maybe EsqlProfile)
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
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/esql-async.html>.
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
-- requested) @profile@. The @_clusters@ object is also documented on the
-- async @GET /_query/async/{id}@ response when @include_ccs_metadata@ was
-- set on the submission and a cross-cluster search was performed; it is
-- modelled here as 'asyncESQLResultClusters' for parity with the
-- synchronous 'ESQLResult'.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/esql-async.html>.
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
    asyncESQLResultClusters :: Maybe EsqlClusters,
    asyncESQLResultProfile :: Maybe EsqlProfile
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
      <*> v .:? "_clusters"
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

asyncESQLResultClustersLens :: Lens' AsyncESQLResult (Maybe EsqlClusters)
asyncESQLResultClustersLens =
  lens asyncESQLResultClusters (\x y -> x {asyncESQLResultClusters = y})

asyncESQLResultProfileLens :: Lens' AsyncESQLResult (Maybe EsqlProfile)
asyncESQLResultProfileLens =
  lens asyncESQLResultProfile (\x y -> x {asyncESQLResultProfile = y})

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

-- ------------------------------------------------------------------ --
-- Cross-cluster search metadata (@_clusters@)                         --
-- ------------------------------------------------------------------ --

-- | The @_clusters@ object emitted by @POST /_query@ and
-- @GET /_query/async/{id}@ when the request set @include_ccs_metadata@ (or
-- @include_execution_metadata@) to @true@ /and/ a cross-cluster search was
-- actually performed.
--
-- The Elasticsearch 9 OpenAPI spec marks the six counters and the
-- @details@ map as required; real-world responses occasionally omit
-- @details@ (and some counters) when no remote cluster participated, so
-- every counter defaults to @0@ and @details@ defaults to @[]@ on decode.
-- Any future top-level key ES introduces survives the round trip via
-- 'esqlClustersOther', mirroring the strategy used by
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ClusterStats.ClusterStatsIndices'.
--
-- Schema reference:
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/operation/operation-esql-query>.
data EsqlClusters = EsqlClusters
  { esqlClustersTotal :: Int,
    esqlClustersSuccessful :: Int,
    esqlClustersRunning :: Int,
    esqlClustersSkipped :: Int,
    esqlClustersPartial :: Int,
    esqlClustersFailed :: Int,
    esqlClustersDetails :: [(Text, EsqlClusterDetails)],
    esqlClustersOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON EsqlClusters where
  parseJSON = withObject "EsqlClusters" $ \o -> do
    total <- o .:? "total" .!= 0
    successful <- o .:? "successful" .!= 0
    running <- o .:? "running" .!= 0
    skipped <- o .:? "skipped" .!= 0
    partial <- o .:? "partial" .!= 0
    failed <- o .:? "failed" .!= 0
    details <-
      case KM.lookup "details" o of
        Just (Object d) -> traverse decodeClusterEntry (KM.toList d)
        _ -> pure []
    pure $
      EsqlClusters
        { esqlClustersTotal = total,
          esqlClustersSuccessful = successful,
          esqlClustersRunning = running,
          esqlClustersSkipped = skipped,
          esqlClustersPartial = partial,
          esqlClustersFailed = failed,
          esqlClustersDetails = details,
          esqlClustersOther = Object o
        }
    where
      decodeClusterEntry (k, v) = (K.toText k,) <$> parseJSON v

instance ToJSON EsqlClusters where
  toJSON clusters =
    case esqlClustersOther clusters of
      Object o -> Object (mergeIgnoringNulls typedFields o)
      _ -> omitNulls typedFields
    where
      typedFields =
        [ "total" .= esqlClustersTotal clusters,
          "successful" .= esqlClustersSuccessful clusters,
          "running" .= esqlClustersRunning clusters,
          "skipped" .= esqlClustersSkipped clusters,
          "partial" .= esqlClustersPartial clusters,
          "failed" .= esqlClustersFailed clusters,
          "details" .= KM.fromList (map (uncurry encodePair) (esqlClustersDetails clusters))
        ]
      encodePair name d = (K.fromText name, toJSON d)

esqlClustersTotalLens :: Lens' EsqlClusters Int
esqlClustersTotalLens =
  lens esqlClustersTotal (\x y -> x {esqlClustersTotal = y})

esqlClustersSuccessfulLens :: Lens' EsqlClusters Int
esqlClustersSuccessfulLens =
  lens esqlClustersSuccessful (\x y -> x {esqlClustersSuccessful = y})

esqlClustersRunningLens :: Lens' EsqlClusters Int
esqlClustersRunningLens =
  lens esqlClustersRunning (\x y -> x {esqlClustersRunning = y})

esqlClustersSkippedLens :: Lens' EsqlClusters Int
esqlClustersSkippedLens =
  lens esqlClustersSkipped (\x y -> x {esqlClustersSkipped = y})

esqlClustersPartialLens :: Lens' EsqlClusters Int
esqlClustersPartialLens =
  lens esqlClustersPartial (\x y -> x {esqlClustersPartial = y})

esqlClustersFailedLens :: Lens' EsqlClusters Int
esqlClustersFailedLens =
  lens esqlClustersFailed (\x y -> x {esqlClustersFailed = y})

esqlClustersDetailsLens :: Lens' EsqlClusters [(Text, EsqlClusterDetails)]
esqlClustersDetailsLens =
  lens esqlClustersDetails (\x y -> x {esqlClustersDetails = y})

esqlClustersOtherLens :: Lens' EsqlClusters Value
esqlClustersOtherLens =
  lens esqlClustersOther (\x y -> x {esqlClustersOther = y})

-- | The per-cluster entry under @_clusters.details.<cluster_name>@. The
-- ES9 sync @/_query@ response documents @status@, @indices@, @_shards@
-- and @failures@; the async @GET /_query/async/{id}@ response documents
-- only @indices@ and @failures@. Every field is therefore 'Maybe' and the
-- full original object is preserved in 'esqlClusterDetailsOther' so
-- callers can reach any not-yet-typed key (and so future ES additions
-- round-trip without a library release).
data EsqlClusterDetails = EsqlClusterDetails
  { esqlClusterDetailsStatus :: Maybe EsqlClusterStatus,
    esqlClusterDetailsIndices :: Maybe Text,
    esqlClusterDetailsShards :: Maybe ShardResult,
    esqlClusterDetailsFailures :: Maybe [Value],
    esqlClusterDetailsOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON EsqlClusterDetails where
  parseJSON = withObject "EsqlClusterDetails" $ \o ->
    EsqlClusterDetails
      <$> o .:? "status"
      <*> o .:? "indices"
      <*> o .:? "_shards"
      <*> o .:? "failures"
      <*> pure (Object o)

instance ToJSON EsqlClusterDetails where
  toJSON d =
    case esqlClusterDetailsOther d of
      Object o -> Object (mergeIgnoringNulls typedFields o)
      _ -> omitNulls typedFields
    where
      typedFields =
        [ "status" .= esqlClusterDetailsStatus d,
          "indices" .= esqlClusterDetailsIndices d,
          "_shards" .= esqlClusterDetailsShards d,
          "failures" .= esqlClusterDetailsFailures d
        ]

esqlClusterDetailsStatusLens :: Lens' EsqlClusterDetails (Maybe EsqlClusterStatus)
esqlClusterDetailsStatusLens =
  lens esqlClusterDetailsStatus (\x y -> x {esqlClusterDetailsStatus = y})

esqlClusterDetailsIndicesLens :: Lens' EsqlClusterDetails (Maybe Text)
esqlClusterDetailsIndicesLens =
  lens esqlClusterDetailsIndices (\x y -> x {esqlClusterDetailsIndices = y})

esqlClusterDetailsShardsLens :: Lens' EsqlClusterDetails (Maybe ShardResult)
esqlClusterDetailsShardsLens =
  lens esqlClusterDetailsShards (\x y -> x {esqlClusterDetailsShards = y})

esqlClusterDetailsFailuresLens :: Lens' EsqlClusterDetails (Maybe [Value])
esqlClusterDetailsFailuresLens =
  lens esqlClusterDetailsFailures (\x y -> x {esqlClusterDetailsFailures = y})

esqlClusterDetailsOtherLens :: Lens' EsqlClusterDetails Value
esqlClusterDetailsOtherLens =
  lens esqlClusterDetailsOther (\x y -> x {esqlClusterDetailsOther = y})

-- | The @status@ enum of a per-cluster 'EsqlClusterDetails' entry. The
-- ES9 spec enumerates @running@, @successful@, @partial@, @skipped@ and
-- @failed@; any other value round-trips through 'OtherEsqlClusterStatus'
-- so a future ES release adding a state does not require a library
-- release. Matches the forward-compatibility pattern of
-- 'Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.QueryRules.RuleType'.
data EsqlClusterStatus
  = EsqlClusterStatusRunning
  | EsqlClusterStatusSuccessful
  | EsqlClusterStatusPartial
  | EsqlClusterStatusSkipped
  | EsqlClusterStatusFailed
  | OtherEsqlClusterStatus Text
  deriving stock (Eq, Show)

esqlClusterStatusToText :: EsqlClusterStatus -> Text
esqlClusterStatusToText = \case
  EsqlClusterStatusRunning -> "running"
  EsqlClusterStatusSuccessful -> "successful"
  EsqlClusterStatusPartial -> "partial"
  EsqlClusterStatusSkipped -> "skipped"
  EsqlClusterStatusFailed -> "failed"
  OtherEsqlClusterStatus t -> t

esqlClusterStatusFromText :: Text -> EsqlClusterStatus
esqlClusterStatusFromText t
  | t == "running" = EsqlClusterStatusRunning
  | t == "successful" = EsqlClusterStatusSuccessful
  | t == "partial" = EsqlClusterStatusPartial
  | t == "skipped" = EsqlClusterStatusSkipped
  | t == "failed" = EsqlClusterStatusFailed
  | otherwise = OtherEsqlClusterStatus t

instance ToJSON EsqlClusterStatus where
  toJSON = String . esqlClusterStatusToText

instance FromJSON EsqlClusterStatus where
  parseJSON = withText "EsqlClusterStatus" (pure . esqlClusterStatusFromText)

-- ------------------------------------------------------------------ --
-- Profile metadata (@profile@)                                        --
-- ------------------------------------------------------------------ --

-- | The @profile@ object emitted by both ES|QL endpoints when the request
-- set 'esqlProfile' to @'Just' 'True'@.
--
-- The Elasticsearch 9 OpenAPI spec explicitly states that /"the contents
-- of this field are currently unstable"/. Rather than commit to a shape
-- the server refuses to document, 'EsqlProfile' exposes the projections
-- described by the Lucene profile tree (@shards@, @profiles[]@ — see
-- 'EsqlProfileSection') and captures /everything/ else verbatim in
-- 'esqlProfileOther'. Observed ES|QL responses (which key the payload by
-- @parsed@ or @query@) therefore round-trip losslessly through
-- 'esqlProfileOther' while any future stabilisation can be promoted into
-- typed fields without an API break.
data EsqlProfile = EsqlProfile
  { esqlProfileShards :: Maybe [Value],
    esqlProfileProfiles :: Maybe [EsqlProfileSection],
    esqlProfileOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON EsqlProfile where
  parseJSON = withObject "EsqlProfile" $ \o ->
    EsqlProfile
      <$> o .:? "shards"
      <*> o .:? "profiles"
      <*> pure (Object o)

instance ToJSON EsqlProfile where
  toJSON p =
    case esqlProfileOther p of
      Object o -> Object (mergeIgnoringNulls typedFields o)
      _ -> omitNulls typedFields
    where
      typedFields =
        [ "shards" .= esqlProfileShards p,
          "profiles" .= esqlProfileProfiles p
        ]

esqlProfileShardsLens :: Lens' EsqlProfile (Maybe [Value])
esqlProfileShardsLens =
  lens esqlProfileShards (\x y -> x {esqlProfileShards = y})

esqlProfileProfilesLens :: Lens' EsqlProfile (Maybe [EsqlProfileSection])
esqlProfileProfilesLens =
  lens esqlProfileProfiles (\x y -> x {esqlProfileProfiles = y})

esqlProfileOtherLens :: Lens' EsqlProfile Value
esqlProfileOtherLens =
  lens esqlProfileOther (\x y -> x {esqlProfileOther = y})

-- | A single entry of the @profiles[]@ array on an 'EsqlProfile'. The
-- Lucene profile tree documents @phase@, @description@, @time@ and a
-- recursive @children@ array; every field is 'Maybe' (the shape is
-- unstable per the ES9 spec — see 'EsqlProfile') and the verbatim object
-- is preserved in 'esqlProfileSectionOther'.
data EsqlProfileSection = EsqlProfileSection
  { esqlProfileSectionPhase :: Maybe Text,
    esqlProfileSectionDescription :: Maybe Text,
    esqlProfileSectionTime :: Maybe Value,
    esqlProfileSectionChildren :: Maybe [EsqlProfileSection],
    esqlProfileSectionOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON EsqlProfileSection where
  parseJSON = withObject "EsqlProfileSection" $ \o ->
    EsqlProfileSection
      <$> o .:? "phase"
      <*> o .:? "description"
      <*> o .:? "time"
      <*> o .:? "children"
      <*> pure (Object o)

instance ToJSON EsqlProfileSection where
  toJSON s =
    case esqlProfileSectionOther s of
      Object o -> Object (mergeIgnoringNulls typedFields o)
      _ -> omitNulls typedFields
    where
      typedFields =
        [ "phase" .= esqlProfileSectionPhase s,
          "description" .= esqlProfileSectionDescription s,
          "time" .= esqlProfileSectionTime s,
          "children" .= esqlProfileSectionChildren s
        ]

esqlProfileSectionPhaseLens :: Lens' EsqlProfileSection (Maybe Text)
esqlProfileSectionPhaseLens =
  lens esqlProfileSectionPhase (\x y -> x {esqlProfileSectionPhase = y})

esqlProfileSectionDescriptionLens :: Lens' EsqlProfileSection (Maybe Text)
esqlProfileSectionDescriptionLens =
  lens esqlProfileSectionDescription (\x y -> x {esqlProfileSectionDescription = y})

esqlProfileSectionTimeLens :: Lens' EsqlProfileSection (Maybe Value)
esqlProfileSectionTimeLens =
  lens esqlProfileSectionTime (\x y -> x {esqlProfileSectionTime = y})

esqlProfileSectionChildrenLens :: Lens' EsqlProfileSection (Maybe [EsqlProfileSection])
esqlProfileSectionChildrenLens =
  lens esqlProfileSectionChildren (\x y -> x {esqlProfileSectionChildren = y})

esqlProfileSectionOtherLens :: Lens' EsqlProfileSection Value
esqlProfileSectionOtherLens =
  lens esqlProfileSectionOther (\x y -> x {esqlProfileSectionOther = y})

-- ------------------------------------------------------------------ --
-- Internal helpers                                                    --
-- ------------------------------------------------------------------ --

-- | Merge a list of @(key, value)@ pairs into a 'KM.KeyMap', dropping any
-- pair whose value is 'Null' (matching 'omitNulls' semantics). The typed
-- pairs take precedence over stale duplicates already present in the
-- @Other@ blob captured at decode time, ensuring round trips overwrite
-- verbatim entries with the typed projections rather than the other way
-- around. Mirrors the helper used by
-- "Database.Bloodhound.Internal.Versions.Common.Types.ClusterStats".
mergeIgnoringNulls :: [(Key, Value)] -> KM.KeyMap Value -> KM.KeyMap Value
mergeIgnoringNulls kvs o = KM.union (KM.fromList (filter notNull kvs)) o
  where
    notNull (_, Null) = False
    notNull _ = True
