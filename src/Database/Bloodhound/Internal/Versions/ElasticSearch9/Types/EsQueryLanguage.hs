{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | ES | QL request types for the Elasticsearch 9.x @POST /_query@ and
-- @POST /_query/async@ endpoints.
--
-- The ES9 request body is a strict superset of the ES8 one: it adds
-- @time_zone@ (generally available since ES 9.4.0) and
-- @include_execution_metadata@ (ES 9.x). Neither field is documented for the
-- ES8 @/_query@ endpoint (see the v8 OpenAPI spec), so they live here on a
-- dedicated ES9 'ESQLRequest' rather than on the shared ES8 type — callers
-- targeting ES8 cannot accidentally emit undocumented body keys, while ES9
-- callers retain typed access to both fields.
--
-- Every type that is identical between ES8 and ES9 (response shapes, query
-- options, the @AsyncESQLId@ path wrapper, the @_clusters@ \/ @profile@
-- fragments and all of their lenses) is re-exported verbatim from
-- "Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.EsQueryLanguage".
--
-- For the authoritative ES9 wire shape see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/operation/operation-esql-query>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.EsQueryLanguage
  ( -- * Request types (ES9)
    ESQLRequest (..),
    AsyncESQLRequest (..),
    mkAsyncESQLRequest,

    -- * Request lenses (ES9)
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
    asyncESQLRequestBaseLens,
    asyncESQLRequestWaitForCompletionTimeoutLens,
    asyncESQLRequestKeepAliveLens,
    asyncESQLRequestKeepOnCompletionLens,

    -- * Shared (re-exported from the ES8 module)
    module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.EsQueryLanguage,
  )
where

import Data.Aeson.KeyMap (union)
import Data.Aeson.KeyMap qualified as KM
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Filter)
import Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.EsQueryLanguage hiding
  ( AsyncESQLRequest (..),
    ESQLRequest (..),
    asyncESQLRequestBaseLens,
    asyncESQLRequestKeepAliveLens,
    asyncESQLRequestKeepOnCompletionLens,
    asyncESQLRequestWaitForCompletionTimeoutLens,
    esqlColumnarLens,
    esqlFilterLens,
    esqlIncludeCcsMetadataLens,
    esqlLocaleLens,
    esqlParamsLens,
    esqlProfileLens,
    esqlQueryLens,
    esqlTablesLens,
    mkAsyncESQLRequest,
  )

-- | Request body for the ES | QL @POST /_query@ API on Elasticsearch 9.x.
--
-- This is the ES8 'Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.EsQueryLanguage.ESQLRequest'
-- wire shape plus the two ES9-only body fields:
--
-- * @time_zone@ ('esqlTimeZone') — sets the default timezone of the query.
--   Marked @Generally available; Added in 9.4.0@ in the v9 OpenAPI spec, so it
--   is ignored\/rejected by ES 8.x clusters; leave it 'Nothing' when targeting
--   ES 8.x.
-- * @include_execution_metadata@ ('esqlIncludeExecutionMetadata') — when
--   @'Just' 'True'@ the response carries an @_clusters@ object with execution
--   metadata even when the query is /not/ a cross-cluster search. ES9-only
--   (absent from the v8 spec; default @false@). It is the non-CCS counterpart
--   of @include_ccs_metadata@, which exists on both versions.
--
-- Every field is 'Maybe' and rendered as a JSON @null@-dropped key via
-- 'omitNulls', so a request built entirely from 'Nothing' optionals produces a
-- body containing only @\"query\"@ — byte-identical to the documented minimal
-- wire shape on both ES8 and ES9.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/operation/operation-esql-query>.
data ESQLRequest = ESQLRequest
  { esqlQuery :: Text,
    esqlLocale :: Maybe Text,
    -- | @time_zone@ — ES 9.4+. Sets the default timezone of the query.
    esqlTimeZone :: Maybe Text,
    esqlFilter :: Maybe Filter,
    esqlParams :: Maybe [Value],
    -- | @columnar@ — request columnar rather than row-oriented @values@
    -- in the response. Also honoured by the async endpoint.
    esqlColumnar :: Maybe Bool,
    -- | @profile@ — when @'Just' 'True'@ the response carries a @profile@
    -- object. Also honoured by the async endpoint.
    esqlProfile :: Maybe Bool,
    -- | @tables@ — LOOKUP join tables (ES 8.18+), an opaque JSON object
    -- mapping table names to row arrays. Encoded verbatim.
    esqlTables :: Maybe Value,
    -- | @include_ccs_metadata@ — include cross-cluster search metadata in
    -- the response when applicable. Also honoured by the async endpoint.
    esqlIncludeCcsMetadata :: Maybe Bool,
    -- | @include_execution_metadata@ — ES9 only. Attaches execution
    -- metadata (an @_clusters@ object) to the response even for
    -- non-cross-cluster queries.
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

-- | Request body for the async ES | QL @POST /_query/async@ API on
-- Elasticsearch 9.x. Wraps an ES9 'ESQLRequest' with the async-only body
-- parameters (@wait_for_completion_timeout@, @keep_alive@,
-- @keep_on_completion@).
--
-- The @columnar@, @profile@, @include_ccs_metadata@, @time_zone@ and
-- @include_execution_metadata@ parameters are accepted by both the sync and
-- async endpoints and therefore live on the base 'ESQLRequest'; set them
-- there and they are forwarded automatically when this record is encoded.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/operation/operation-esql-async-query>.
data AsyncESQLRequest = AsyncESQLRequest
  { asyncESQLRequestBase :: ESQLRequest,
    asyncESQLRequestWaitForCompletionTimeout :: Maybe Text,
    asyncESQLRequestKeepAlive :: Maybe Text,
    asyncESQLRequestKeepOnCompletion :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | Smart constructor that promotes a plain 'ESQLRequest' to an
-- 'AsyncESQLRequest' with every async-only field defaulted to 'Nothing'.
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

-- | Build a 'KM.KeyMap' from a list of @(key, value)@ pairs, dropping entries
-- whose value encodes to JSON @null@. Mirrors 'omitNulls' but returns a
-- 'KM.KeyMap' so it can be 'union'ed with the base 'ESQLRequest' object when
-- encoding an 'AsyncESQLRequest'.
omitNullsKeyMap :: [(Key, Value)] -> KM.KeyMap Value
omitNullsKeyMap = foldr go mempty
  where
    go (_, Null) acc = acc
    go (k, v) acc = KM.insert k v acc
