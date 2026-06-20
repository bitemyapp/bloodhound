{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.EsQueryLanguage
  ( ESQLRequest (..),
    ESQLResult (..),
    ESQLColumn (..),
    AsyncESQLRequest (..),
    mkAsyncESQLRequest,
    AsyncESQLId (..),
    AsyncESQLResult (..),
    esqlQueryLens,
    esqlLocaleLens,
    esqlTimeZoneLens,
    esqlFieldMultiValueLeniencyLens,
    esqlFilterLens,
    esqlParamsLens,
    esqlIsRunningLens,
    esqlColumnsLens,
    esqlValuesLens,
    esqlTookLens,
    esqlTotalRowsLens,
    esqlColumnNameLens,
    esqlColumnTypeLens,
    asyncESQLRequestBaseLens,
    asyncESQLRequestWaitForCompletionTimeoutLens,
    asyncESQLRequestKeepAliveLens,
    asyncESQLRequestKeepOnCompletionLens,
    asyncESQLRequestColumnarLens,
    asyncESQLRequestProfileLens,
    asyncESQLRequestIncludeCcsMetadataLens,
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
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-rest.html>.
data ESQLRequest = ESQLRequest
  { esqlQuery :: Text,
    esqlLocale :: Maybe Text,
    esqlTimeZone :: Maybe Text,
    esqlFieldMultiValueLeniency :: Maybe Bool,
    esqlFilter :: Maybe Filter,
    esqlParams :: Maybe [Value]
  }
  deriving stock (Eq, Show)

instance ToJSON ESQLRequest where
  toJSON ESQLRequest {..} =
    omitNulls
      [ "query" .= esqlQuery,
        "locale" .= esqlLocale,
        "time_zone" .= esqlTimeZone,
        "field_multi_value_leniency" .= esqlFieldMultiValueLeniency,
        "filter" .= esqlFilter,
        "params" .= esqlParams
      ]

instance FromJSON ESQLRequest where
  parseJSON (Object o) =
    ESQLRequest
      <$> o .: "query"
      <*> o .:? "locale"
      <*> o .:? "time_zone"
      <*> o .:? "field_multi_value_leniency"
      <*> o .:? "filter"
      <*> o .:? "params"
  parseJSON x = typeMismatch "ESQLRequest" x

esqlQueryLens :: Lens' ESQLRequest Text
esqlQueryLens = lens esqlQuery (\x y -> x {esqlQuery = y})

esqlLocaleLens :: Lens' ESQLRequest (Maybe Text)
esqlLocaleLens = lens esqlLocale (\x y -> x {esqlLocale = y})

esqlTimeZoneLens :: Lens' ESQLRequest (Maybe Text)
esqlTimeZoneLens = lens esqlTimeZone (\x y -> x {esqlTimeZone = y})

esqlFieldMultiValueLeniencyLens :: Lens' ESQLRequest (Maybe Bool)
esqlFieldMultiValueLeniencyLens =
  lens esqlFieldMultiValueLeniency (\x y -> x {esqlFieldMultiValueLeniency = y})

esqlFilterLens :: Lens' ESQLRequest (Maybe Filter)
esqlFilterLens = lens esqlFilter (\x y -> x {esqlFilter = y})

esqlParamsLens :: Lens' ESQLRequest (Maybe [Value])
esqlParamsLens = lens esqlParams (\x y -> x {esqlParams = y})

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
-- The synchronous endpoint omits 'esqlIsRunning' and 'esqlTotalRows' (the
-- query is already complete and counted). The same record shape is reused by
-- the async @/_query/async@ endpoints (tracked in sibling beads), where
-- 'esqlIsRunning' may be @true@ and 'esqlColumns'/'esqlValues' absent until
-- completion.
data ESQLResult = ESQLResult
  { esqlIsRunning :: Maybe Bool,
    esqlColumns :: Maybe [ESQLColumn],
    esqlValues :: Maybe [[Value]],
    esqlTook :: Maybe Int,
    esqlTotalRows :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON ESQLResult where
  toJSON ESQLResult {..} =
    omitNulls
      [ "is_running" .= esqlIsRunning,
        "columns" .= esqlColumns,
        "values" .= esqlValues,
        "took" .= esqlTook,
        "total_rows" .= esqlTotalRows
      ]

instance FromJSON ESQLResult where
  parseJSON (Object o) =
    ESQLResult
      <$> o .:? "is_running"
      <*> o .:? "columns"
      <*> o .:? "values"
      <*> o .:? "took"
      <*> o .:? "total_rows"
  parseJSON x = typeMismatch "ESQLResult" x

esqlIsRunningLens :: Lens' ESQLResult (Maybe Bool)
esqlIsRunningLens = lens esqlIsRunning (\x y -> x {esqlIsRunning = y})

esqlColumnsLens :: Lens' ESQLResult (Maybe [ESQLColumn])
esqlColumnsLens = lens esqlColumns (\x y -> x {esqlColumns = y})

esqlValuesLens :: Lens' ESQLResult (Maybe [[Value]])
esqlValuesLens = lens esqlValues (\x y -> x {esqlValues = y})

esqlTookLens :: Lens' ESQLResult (Maybe Int)
esqlTookLens = lens esqlTook (\x y -> x {esqlTook = y})

esqlTotalRowsLens :: Lens' ESQLResult (Maybe Int)
esqlTotalRowsLens = lens esqlTotalRows (\x y -> x {esqlTotalRows = y})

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
-- * @columnar@ — request columnar rather than row-oriented @values@.
-- * @profile@ — when @'Just' 'True'@ the response carries a @profile@
--   object (returned as an opaque aeson 'Value' via
--   'asyncESQLResultProfile').
-- * @include_ccs_metadata@ — include cross-cluster search metadata in
--   the response when applicable.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-async.html>.
data AsyncESQLRequest = AsyncESQLRequest
  { asyncESQLRequestBase :: ESQLRequest,
    asyncESQLRequestWaitForCompletionTimeout :: Maybe Text,
    asyncESQLRequestKeepAlive :: Maybe Text,
    asyncESQLRequestKeepOnCompletion :: Maybe Bool,
    asyncESQLRequestColumnar :: Maybe Bool,
    asyncESQLRequestProfile :: Maybe Bool,
    asyncESQLRequestIncludeCcsMetadata :: Maybe Bool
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
      asyncESQLRequestKeepOnCompletion = Nothing,
      asyncESQLRequestColumnar = Nothing,
      asyncESQLRequestProfile = Nothing,
      asyncESQLRequestIncludeCcsMetadata = Nothing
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
            "keep_on_completion" .= asyncESQLRequestKeepOnCompletion areq,
            "columnar" .= asyncESQLRequestColumnar areq,
            "profile" .= asyncESQLRequestProfile areq,
            "include_ccs_metadata" .= asyncESQLRequestIncludeCcsMetadata areq
          ]

instance FromJSON AsyncESQLRequest where
  parseJSON (Object o) =
    AsyncESQLRequest
      <$> parseJSON (Object o)
      <*> o .:? "wait_for_completion_timeout"
      <*> o .:? "keep_alive"
      <*> o .:? "keep_on_completion"
      <*> o .:? "columnar"
      <*> o .:? "profile"
      <*> o .:? "include_ccs_metadata"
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

asyncESQLRequestColumnarLens :: Lens' AsyncESQLRequest (Maybe Bool)
asyncESQLRequestColumnarLens =
  lens asyncESQLRequestColumnar (\x y -> x {asyncESQLRequestColumnar = y})

asyncESQLRequestProfileLens :: Lens' AsyncESQLRequest (Maybe Bool)
asyncESQLRequestProfileLens =
  lens asyncESQLRequestProfile (\x y -> x {asyncESQLRequestProfile = y})

asyncESQLRequestIncludeCcsMetadataLens :: Lens' AsyncESQLRequest (Maybe Bool)
asyncESQLRequestIncludeCcsMetadataLens =
  lens
    asyncESQLRequestIncludeCcsMetadata
    (\x y -> x {asyncESQLRequestIncludeCcsMetadata = y})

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

-- | Build a 'KM.KeyMap' from a list of @(key, value)@ pairs, dropping
-- entries whose value encodes to JSON @null@. Mirrors the behaviour of
-- 'omitNulls' but returns a 'KM.KeyMap' so it can be 'union'ed with the
-- base 'ESQLRequest' object when encoding an 'AsyncESQLRequest'.
omitNullsKeyMap :: [(Key, Value)] -> KM.KeyMap Value
omitNullsKeyMap = foldr go mempty
  where
    go (_, Null) acc = acc
    go (k, v) acc = KM.insert k v acc
