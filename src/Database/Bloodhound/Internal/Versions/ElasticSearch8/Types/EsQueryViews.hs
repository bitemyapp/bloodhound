{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.EsQueryViews
  ( -- * View identity
    ESQLViewName (..),

    -- * View resource
    ESQLView (..),

    -- * Running-query info
    ESQLQueryInfo (..),

    -- * Running-query list response
    ESQLQueryListResponse (..),
    unESQLQueryListResponse,

    -- * Lenses
    esqlViewNameLens,
    esqlViewQueryLens,
    esqlQueryInfoIdLens,
    esqlQueryInfoNodeLens,
    esqlQueryInfoStartTimeMillisLens,
    esqlQueryInfoRunningTimeNanosLens,
    esqlQueryInfoQueryLens,
    esqlQueryInfoCoordinatingNodeLens,
    esqlQueryInfoDataNodesLens,
    esqlQueryInfoDocumentsFoundLens,
    esqlQueryInfoValuesLoadedLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.String (IsString)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.EsQueryLanguage (AsyncESQLId (..))

-- | The @{name}@ path segment of @\/_query\/view\/{name}@. Plain opaque
-- identifier (no validation rules), mirroring the shape of
-- 'Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.SearchApplications.SearchApplicationName'.
newtype ESQLViewName = ESQLViewName {unESQLViewName :: Text}
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

esqlViewNameLens :: Lens' ESQLViewName Text
esqlViewNameLens =
  lens unESQLViewName (\_ y -> ESQLViewName y)

-- | An ES|QL view resource — the body returned by
-- @GET \/_query\/view\/{name}@ and the resource shape referenced as
-- @esql._types.ESQLView@ in the Elasticsearch OpenAPI specification.
--
-- The server requires both fields on the wire: @name@ echoes the path
-- segment, @query@ holds the stored ES|QL source. The PUT body for
-- @PUT \/_query\/view\/{name}@ carries only the @query@ field (the name
-- comes from the path); callers pass the query 'Text' directly to
-- 'Database.Bloodhound.ElasticSearch8.Requests.putESQLView' rather than
-- going through this type.
--
-- ES|QL views are @Experimental; Added in 9.4.0@ per the OpenAPI spec.
data ESQLView = ESQLView
  { esqlViewName :: Text,
    esqlViewQuery :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON ESQLView where
  toJSON ESQLView {..} =
    object
      [ "name" .= esqlViewName,
        "query" .= esqlViewQuery
      ]

instance FromJSON ESQLView where
  parseJSON = withObject "ESQLView" $ \o -> do
    -- ES 9.4+ wraps the single view in a @views@ array envelope
    -- (@\{"views\":[\{"name\":...,\"query\":...\}]\}@); earlier docs and
    -- the symmetric PUT/POST request bodies use the bare object shape.
    -- Accept both so the parser round-trips either wire form. The
    -- recursion in the envelope branch is bounded by the input nesting
    -- depth (a finite JSON byte stream produces a finite 'Value' tree),
    -- so adversarial nesting terminates rather than looping.
    mViews <- o .:? "views"
    case mViews of
      Just (firstView : _) ->
        parseJSON firstView
      Just [] ->
        fail "ESQLView: empty \"views\" envelope"
      Nothing ->
        ESQLView
          <$> o .: "name"
          <*> o .: "query"

esqlViewQueryLens :: Lens' ESQLView Text
esqlViewQueryLens =
  lens esqlViewQuery (\x y -> x {esqlViewQuery = y})

-- | Body returned by @GET \/_query\/queries\/{id}@ — information about a
-- currently-running ES|QL query.
--
-- The shape observed on an Elasticsearch 9.3 single-node cluster is
-- @\{start_time_millis, running_time_nanos, documents_found,
-- values_loaded, query\}@. The OpenAPI specification additionally lists
-- @id@, @node@, @coordinating_node@ and @data_nodes@ as required, but
-- those fields are not emitted by current GA builds (they appear to be
-- aspirational and may show up on multi-node clusters or later
-- versions). To stay robust across backend shapes, every field except
-- @query@ is decoded as 'Maybe'; callers should consult
-- 'esqlQueryInfoQuery' for the query source and treat the rest as
-- best-effort telemetry.
--
-- * @id@, when present, is the server-side numeric task identifier
--   (distinct from the encoded async-id used on the path).
-- * @documents_found@ \/ @values_loaded@ mirror the
--   'Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.EsQueryLanguage.AsyncESQLResult'
--   counters of the same name.
--
-- ES|QL running-query introspection is @Experimental; Added in 9.1.0@
-- per the OpenAPI spec.
data ESQLQueryInfo = ESQLQueryInfo
  { esqlQueryInfoId :: Maybe Int,
    esqlQueryInfoNode :: Maybe Text,
    esqlQueryInfoStartTimeMillis :: Maybe Int,
    esqlQueryInfoRunningTimeNanos :: Maybe Int,
    esqlQueryInfoQuery :: Text,
    esqlQueryInfoCoordinatingNode :: Maybe Text,
    esqlQueryInfoDataNodes :: Maybe [Text],
    esqlQueryInfoDocumentsFound :: Maybe Int,
    esqlQueryInfoValuesLoaded :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON ESQLQueryInfo where
  parseJSON = withObject "ESQLQueryInfo" $ \o ->
    ESQLQueryInfo
      <$> o .:? "id"
      <*> o .:? "node"
      <*> o .:? "start_time_millis"
      <*> o .:? "running_time_nanos"
      <*> o .: "query"
      <*> o .:? "coordinating_node"
      <*> o .:? "data_nodes"
      <*> o .:? "documents_found"
      <*> o .:? "values_loaded"

-- Note: no 'ToJSON' instance, by precedent with 'AsyncESQLResult' —
-- response types are decode-only.

esqlQueryInfoIdLens :: Lens' ESQLQueryInfo (Maybe Int)
esqlQueryInfoIdLens =
  lens esqlQueryInfoId (\x y -> x {esqlQueryInfoId = y})

esqlQueryInfoNodeLens :: Lens' ESQLQueryInfo (Maybe Text)
esqlQueryInfoNodeLens =
  lens esqlQueryInfoNode (\x y -> x {esqlQueryInfoNode = y})

esqlQueryInfoStartTimeMillisLens :: Lens' ESQLQueryInfo (Maybe Int)
esqlQueryInfoStartTimeMillisLens =
  lens esqlQueryInfoStartTimeMillis (\x y -> x {esqlQueryInfoStartTimeMillis = y})

esqlQueryInfoRunningTimeNanosLens :: Lens' ESQLQueryInfo (Maybe Int)
esqlQueryInfoRunningTimeNanosLens =
  lens esqlQueryInfoRunningTimeNanos (\x y -> x {esqlQueryInfoRunningTimeNanos = y})

esqlQueryInfoQueryLens :: Lens' ESQLQueryInfo Text
esqlQueryInfoQueryLens =
  lens esqlQueryInfoQuery (\x y -> x {esqlQueryInfoQuery = y})

esqlQueryInfoCoordinatingNodeLens :: Lens' ESQLQueryInfo (Maybe Text)
esqlQueryInfoCoordinatingNodeLens =
  lens esqlQueryInfoCoordinatingNode (\x y -> x {esqlQueryInfoCoordinatingNode = y})

esqlQueryInfoDataNodesLens :: Lens' ESQLQueryInfo (Maybe [Text])
esqlQueryInfoDataNodesLens =
  lens esqlQueryInfoDataNodes (\x y -> x {esqlQueryInfoDataNodes = y})

esqlQueryInfoDocumentsFoundLens :: Lens' ESQLQueryInfo (Maybe Int)
esqlQueryInfoDocumentsFoundLens =
  lens esqlQueryInfoDocumentsFound (\x y -> x {esqlQueryInfoDocumentsFound = y})

esqlQueryInfoValuesLoadedLens :: Lens' ESQLQueryInfo (Maybe Int)
esqlQueryInfoValuesLoadedLens =
  lens esqlQueryInfoValuesLoaded (\x y -> x {esqlQueryInfoValuesLoaded = y})

-- | Body returned by @GET \/_query\/queries@ — the list-all sibling of
-- 'getESQLQuery'. The endpoint returns information about every
-- currently-running ES|QL query, as a JSON object keyed by the encoded
-- async-id of each query (the same string 'AsyncESQLId' wraps on the
-- @\/_query\/queries\/{id}@ path), each value carrying the per-query
-- 'ESQLQueryInfo'.
--
-- On the wire ES emits @{"queries": {\"<id>\": {...}, ...}}@; the decoder
-- also tolerates a bare keyed object (no @queries@ wrapper) for
-- robustness. The result is flattened into @[(AsyncESQLId,
-- ESQLQueryInfo)]@ so callers retain the id they need to subsequently
-- 'getESQLQuery', 'stopAsyncESQL' or 'deleteAsyncESQL' a listed query —
-- mirroring how
-- 'Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.Inference.InferenceEndpointsResponse'
-- preserves each entry's identity rather than discarding its key.
--
-- A newtype wrapper (rather than aeson's generic @FromJSON [a]@) gives the
-- keyed-map decoder a dedicated home and avoids instance overlap.
--
-- ES|QL running-query introspection is @Experimental; Added in 9.1.0@
-- per the OpenAPI spec.
newtype ESQLQueryListResponse = ESQLQueryListResponse
  { esqlQueryListResponse :: [(AsyncESQLId, ESQLQueryInfo)]
  }
  deriving stock (Eq, Show)

unESQLQueryListResponse :: ESQLQueryListResponse -> [(AsyncESQLId, ESQLQueryInfo)]
unESQLQueryListResponse = esqlQueryListResponse

instance FromJSON ESQLQueryListResponse where
  parseJSON = withObject "ESQLQueryListResponse" $ \o -> do
    queriesMap <-
      case KM.lookup "queries" o of
        Just (Object inner) -> pure inner
        Just _ ->
          -- "queries" present but not an object (e.g. an array) — the
          -- keyed-id correlation would be lost, so reject explicitly.
          fail "ESQLQueryListResponse: \"queries\" must be an object keyed by async query id"
        Nothing ->
          -- Bare keyed object, no "queries" wrapper.
          pure o
    ESQLQueryListResponse
      <$> traverse parseEntry (KM.toList queriesMap)
    where
      parseEntry (k, v) = (AsyncESQLId (toText k),) <$> parseJSON v
