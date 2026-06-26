{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.BehavioralAnalytics
--
-- Request and response types for the Behavioral Analytics API
-- (@\/_application\/analytics*@, Elasticsearch 8.7+), which backs the
-- \"Search Curator\"\/ behavioral analytics collection feature used by
-- search applications. A /collection/ is a named sink for client-side
-- search events (searches, clicks, page views); each collection is
-- backed by an Elasticsearch index that the events are written to.
--
-- The API is ES8-specific (it does not exist in ES7 nor in OpenSearch).
--
-- Surface covered:
--
-- * @GET /_application/analytics[\/{name}]@ — list every collection or
--   fetch a single one ('getAnalyticsCollections').
-- * @PUT /_application/analytics\/{name}@ — create or replace a
--   collection ('putAnalyticsCollection').
-- * @DELETE /_application/analytics\/{name}@ — delete a collection and
--   its backing index ('deleteAnalyticsCollection').
-- * @POST /_application/analytics\/{collection_name}\/event\/{event_type}@ —
--   ingest a single behavioral event ('postAnalyticsEvent' /
--   'postAnalyticsEventWith').
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v8/group/endpoint-analytics>.
module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.BehavioralAnalytics
  ( -- * Identity
    AnalyticsCollectionName (..),
    unAnalyticsCollectionName,
    analyticsCollectionNameLens,

    -- * Event type
    AnalyticsEventType (..),
    unAnalyticsEventType,
    analyticsEventTypeSearch,
    analyticsEventTypeSearchClick,
    analyticsEventTypePageView,
    analyticsEventTypeLens,

    -- * Collection (GET response)
    AnalyticsCollection (..),
    AnalyticsCollectionsResponse (..),
    unAnalyticsCollectionsResponse,

    -- * PUT response
    AnalyticsCollectionPutResponse (..),
    analyticsCollectionPutResponseAcknowledgedLens,
    analyticsCollectionPutResponseNameLens,

    -- * Event response
    AnalyticsEventResponse (..),
    analyticsEventResponseAcceptedLens,
    analyticsEventResponseEventLens,

    -- * Event URI parameters
    AnalyticsEventOptions (..),
    defaultAnalyticsEventOptions,
    analyticsEventOptionsParams,
    analyticsEventOptionsDebugLens,
  )
where

import Data.Aeson
import Data.Aeson.Key (toText)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Hashable, Lens', lens)

-- | The @<name>@ path segment of
-- @\/_application\/analytics\/<name>@. A plain opaque identifier with
-- no validation rules; it doubles as the collection's name in the GET
-- response map.
newtype AnalyticsCollectionName = AnalyticsCollectionName Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unAnalyticsCollectionName :: AnalyticsCollectionName -> Text
unAnalyticsCollectionName (AnalyticsCollectionName x) = x

analyticsCollectionNameLens :: Lens' AnalyticsCollectionName Text
analyticsCollectionNameLens =
  lens unAnalyticsCollectionName (\_ y -> AnalyticsCollectionName y)

-- | The @<event_type>@ path segment of the event-ingest endpoint. The
-- documented event types are 'analyticsEventTypeSearch',
-- 'analyticsEventTypeSearchClick' and 'analyticsEventTypePageView', but
-- the server accepts any string, so the type wraps 'Text' (with
-- 'IsString') and exposes the known values as smart constructors.
newtype AnalyticsEventType = AnalyticsEventType Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unAnalyticsEventType :: AnalyticsEventType -> Text
unAnalyticsEventType (AnalyticsEventType x) = x

analyticsEventTypeSearch :: AnalyticsEventType
analyticsEventTypeSearch = AnalyticsEventType "search"

analyticsEventTypeSearchClick :: AnalyticsEventType
analyticsEventTypeSearchClick = AnalyticsEventType "search_click"

analyticsEventTypePageView :: AnalyticsEventType
analyticsEventTypePageView = AnalyticsEventType "page_view"

analyticsEventTypeLens :: Lens' AnalyticsEventType Text
analyticsEventTypeLens =
  lens unAnalyticsEventType (\_ y -> AnalyticsEventType y)

-- | A single behavioral analytics collection, as returned by
-- @GET /_application/analytics[\/{name}]@. The response is a JSON
-- object keyed by collection name; 'acName' carries that key and
-- 'acBody' carries the per-collection definition verbatim (an opaque
-- 'Value', because the collection-definition schema is small but
-- version-evolving — typically just @{\"name\": ...}@).
data AnalyticsCollection = AnalyticsCollection
  { acName :: Text,
    acBody :: Value
  }
  deriving stock (Eq, Show)

-- | Wrapper used to decode the name-keyed map returned by
-- @GET /_application/analytics@. The 'FromJSON' instance walks the
-- top-level object and pairs each key with its value; the request
-- builders unwrap it via 'unAnalyticsCollectionsResponse'.
newtype AnalyticsCollectionsResponse = AnalyticsCollectionsResponse
  { unAnalyticsCollectionsResponse :: [AnalyticsCollection]
  }
  deriving stock (Eq, Show)

instance FromJSON AnalyticsCollectionsResponse where
  parseJSON = withObject "AnalyticsCollectionsResponse" $ \o ->
    AnalyticsCollectionsResponse
      <$> traverse
        ( \(k, v) ->
            pure $ AnalyticsCollection (toText k) v
        )
        (KM.toList o)

-- | Response body of @PUT /_application\/analytics\/{name}@
-- (Elasticsearch 8.7+). The server echoes the @name@ and reports
-- @acknowledged@.
data AnalyticsCollectionPutResponse = AnalyticsCollectionPutResponse
  { acprAcknowledged :: Bool,
    acprName :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON AnalyticsCollectionPutResponse where
  toJSON AnalyticsCollectionPutResponse {..} =
    object
      [ "acknowledged" .= acprAcknowledged,
        "name" .= acprName
      ]

instance FromJSON AnalyticsCollectionPutResponse where
  parseJSON = withObject "AnalyticsCollectionPutResponse" $ \o ->
    AnalyticsCollectionPutResponse
      <$> o .:? "acknowledged" .!= False
      <*> o .:? "name" .!= ""

analyticsCollectionPutResponseAcknowledgedLens ::
  Lens' AnalyticsCollectionPutResponse Bool
analyticsCollectionPutResponseAcknowledgedLens =
  lens acprAcknowledged (\x y -> x {acprAcknowledged = y})

analyticsCollectionPutResponseNameLens ::
  Lens' AnalyticsCollectionPutResponse Text
analyticsCollectionPutResponseNameLens =
  lens acprName (\x y -> x {acprName = y})

-- | Response body of
-- @POST /_application/analytics/{collection_name}/event/{event_type}@.
-- @aerAccepted@ is @True@ when the server enqueued the event;
-- @aerEvent@ echoes the stored event payload (an opaque 'Value').
data AnalyticsEventResponse = AnalyticsEventResponse
  { aerAccepted :: Bool,
    aerEvent :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON AnalyticsEventResponse where
  toJSON AnalyticsEventResponse {..} =
    object
      [ "accepted" .= aerAccepted,
        "event" .= aerEvent
      ]

instance FromJSON AnalyticsEventResponse where
  parseJSON = withObject "AnalyticsEventResponse" $ \o ->
    AnalyticsEventResponse
      <$> o .:? "accepted" .!= False
      <*> o .:? "event" .!= Null

analyticsEventResponseAcceptedLens :: Lens' AnalyticsEventResponse Bool
analyticsEventResponseAcceptedLens =
  lens aerAccepted (\x y -> x {aerAccepted = y})

analyticsEventResponseEventLens :: Lens' AnalyticsEventResponse Value
analyticsEventResponseEventLens =
  lens aerEvent (\x y -> x {aerEvent = y})

-- | URI parameters accepted by
-- @POST /_application/analytics/{collection_name}/event/{event_type}@.
-- The only documented parameter is @debug@ (boolean): when @Just True@
-- the server validates the event without persisting it and returns
-- diagnostic detail in 'aerEvent'.
data AnalyticsEventOptions = AnalyticsEventOptions
  { aeoDebug :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultAnalyticsEventOptions :: AnalyticsEventOptions
defaultAnalyticsEventOptions =
  AnalyticsEventOptions {aeoDebug = Nothing}

-- | Render 'AnalyticsEventOptions' as a @(key, value)@ list suitable for
-- 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultAnalyticsEventOptions' produces @[]@.
analyticsEventOptionsParams :: AnalyticsEventOptions -> [(Text, Maybe Text)]
analyticsEventOptionsParams AnalyticsEventOptions {..} =
  catMaybes
    [ ("debug",) . Just . boolText <$> aeoDebug
    ]
  where
    boolText True = "true"
    boolText False = "false"

analyticsEventOptionsDebugLens :: Lens' AnalyticsEventOptions (Maybe Bool)
analyticsEventOptionsDebugLens =
  lens aeoDebug (\x y -> x {aeoDebug = y})
