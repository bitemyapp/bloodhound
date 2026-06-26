{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlFiltersCalendars
-- Description : Types for the Elasticsearch ML filter and calendar APIs
--
-- Defines the request and response shapes for the Elasticsearch X-Pack ML
-- filter and scheduled-event calendar endpoints.
--
-- Filters (@\/_ml\/filters/*@) are named lists of items (typically
-- @"skip_over <value>"@ rules) referenced by anomaly detector
-- configurations:
--
-- * @PUT /_ml/filters/{filter_id}@ — create\/update ('MlFilter').
-- * @GET /_ml/filters[/{filter_id}]@ — 'MlFiltersResponse'.
-- * @DELETE /_ml/filters/{filter_id}@ — returns 'Acknowledged'.
--
-- Calendars (@\/_ml\/calendars/*@) group 'MlScheduledEvent's that suppress
-- or otherwise annotate anomaly results during known downtime windows:
--
-- * @PUT /_ml/calendars/{calendar_id}@ — create\/update ('MlCalendar').
-- * @GET /_ml/calendars[/{calendar_id}]@ — 'MlCalendarsResponse'.
-- * @DELETE /_ml/calendars/{calendar_id}@ — returns 'Acknowledged'.
-- * @POST /_ml/calendars/{calendar_id}/events@ — set events ('MlScheduledEvents').
-- * @GET /_ml/calendars/{calendar_id}/events@ — 'MlScheduledEventsResponse'.
--
-- The scheduled-event shape (@calendar_id@, @event_id@, @description@,
-- @start_time@, @end_time@, @alarm@, ...) is carried as an opaque 'Value'
-- because it is large and only needed for display.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/group/endpoint-ml-anomaly>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlFiltersCalendars
  ( -- * Filter identity
    MlFilterId (..),
    unMlFilterId,

    -- * Filter request body
    MlFilter (..),
    defaultMlFilter,
    mlFilterDescriptionLens,
    mlFilterItemsLens,

    -- * Filter response
    MlFilterDocument (..),
    mlFilterDocumentIdLens,
    mlFilterDocumentDescriptionLens,
    mlFilterDocumentItemsLens,
    mlFilterDocumentExtrasLens,
    MlFiltersResponse (..),
    mlFiltersResponseCountLens,
    mlFiltersResponseFiltersLens,

    -- * Calendar identity
    MlCalendarId (..),
    unMlCalendarId,

    -- * Calendar request body
    MlCalendar (..),
    defaultMlCalendar,
    mlCalendarDescriptionLens,

    -- * Calendar response
    MlCalendarDocument (..),
    mlCalendarDocumentIdLens,
    mlCalendarDocumentDescriptionLens,
    mlCalendarDocumentExtrasLens,
    MlCalendarsResponse (..),
    mlCalendarsResponseCountLens,
    mlCalendarsResponseCalendarsLens,

    -- * Scheduled events
    MlScheduledEvents (..),
    mlScheduledEventsEventsLens,
    MlScheduledEventsResponse (..),
    mlScheduledEventsResponseBodyLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (catMaybes)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- | The @<filter_id>@ path segment of @\/_ml\/filters\/<filter_id>@.
newtype MlFilterId = MlFilterId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unMlFilterId :: MlFilterId -> Text
unMlFilterId (MlFilterId x) = x

-- | The PUT request body for
-- @PUT \/_ml\/filters\/{filter_id}@ (ml-put-filter). Both fields are
-- optional; an empty body creates an empty filter.
data MlFilter = MlFilter
  { mlfDescription :: Maybe Text,
    mlfItems :: Maybe [Text]
  }
  deriving stock (Eq, Show)

-- | An empty filter body — encodes to @{}@.
defaultMlFilter :: MlFilter
defaultMlFilter =
  MlFilter
    { mlfDescription = Nothing,
      mlfItems = Nothing
    }

instance ToJSON MlFilter where
  toJSON MlFilter {..} =
    omitNulls
      [ "description" .= mlfDescription,
        "items" .= mlfItems
      ]

instance FromJSON MlFilter where
  parseJSON = withObject "MlFilter" $ \o ->
    MlFilter
      <$> o .:? "description"
      <*> o .:? "items"

mlFilterDescriptionLens :: Lens' MlFilter (Maybe Text)
mlFilterDescriptionLens =
  lens mlfDescription (\x y -> x {mlfDescription = y})

mlFilterItemsLens :: Lens' MlFilter (Maybe [Text])
mlFilterItemsLens =
  lens mlfItems (\x y -> x {mlfItems = y})

-- | The stored configuration of a single filter, as returned by
-- @GET \/_ml\/filters[\/{filter_id}]@. @id@, @description@ and @items@ are
-- typed; everything else is folded into 'mlfdExtras'.
data MlFilterDocument = MlFilterDocument
  { mlfdId :: Maybe Text,
    mlfdDescription :: Maybe Text,
    mlfdItems :: Maybe [Text],
    mlfdExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownFilterKeys :: [Key]
knownFilterKeys = ["id", "description", "items"]

instance ToJSON MlFilterDocument where
  toJSON MlFilterDocument {..} =
    omitNulls $
      [ "id" .= mlfdId,
        "description" .= mlfdDescription,
        "items" .= mlfdItems
      ]
        ++ maybe [] KeyMap.toList mlfdExtras

instance FromJSON MlFilterDocument where
  parseJSON = withObject "MlFilterDocument" $ \o -> do
    mlfdId <- o .:? "id"
    mlfdDescription <- o .:? "description"
    mlfdItems <- o .:? "items"
    let extras = deleteSeveral knownFilterKeys o
        mlfdExtras = if null extras then Nothing else Just extras
    pure MlFilterDocument {..}

mlFilterDocumentIdLens :: Lens' MlFilterDocument (Maybe Text)
mlFilterDocumentIdLens =
  lens mlfdId (\x y -> x {mlfdId = y})

mlFilterDocumentDescriptionLens :: Lens' MlFilterDocument (Maybe Text)
mlFilterDocumentDescriptionLens =
  lens mlfdDescription (\x y -> x {mlfdDescription = y})

mlFilterDocumentItemsLens :: Lens' MlFilterDocument (Maybe [Text])
mlFilterDocumentItemsLens =
  lens mlfdItems (\x y -> x {mlfdItems = y})

mlFilterDocumentExtrasLens :: Lens' MlFilterDocument (Maybe (KeyMap.KeyMap Value))
mlFilterDocumentExtrasLens =
  lens mlfdExtras (\x y -> x {mlfdExtras = y})

-- | Response body of @GET \/_ml\/filters[\/{filter_id}]@. The @count@
-- defaults to the length of @filters@ when absent.
data MlFiltersResponse = MlFiltersResponse
  { mlfsrCount :: Maybe Int,
    mlfsrFilters :: [MlFilterDocument]
  }
  deriving stock (Eq, Show)

instance ToJSON MlFiltersResponse where
  toJSON MlFiltersResponse {..} =
    omitNulls
      [ "count" .= mlfsrCount,
        "filters" .= mlfsrFilters
      ]

instance FromJSON MlFiltersResponse where
  parseJSON = withObject "MlFiltersResponse" $ \o -> do
    mlfsrFilters <- o .:? "filters" .!= []
    mCount <- o .:? "count"
    let mlfsrCount = mCount <|> Just (length mlfsrFilters)
    pure MlFiltersResponse {..}

mlFiltersResponseCountLens :: Lens' MlFiltersResponse (Maybe Int)
mlFiltersResponseCountLens =
  lens mlfsrCount (\x y -> x {mlfsrCount = y})

mlFiltersResponseFiltersLens :: Lens' MlFiltersResponse [MlFilterDocument]
mlFiltersResponseFiltersLens =
  lens mlfsrFilters (\x y -> x {mlfsrFilters = y})

-- | The @<calendar_id>@ path segment of @\/_ml\/calendars\/<calendar_id>@.
newtype MlCalendarId = MlCalendarId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unMlCalendarId :: MlCalendarId -> Text
unMlCalendarId (MlCalendarId x) = x

-- | The PUT request body for
-- @PUT \/_ml\/calendars\/{calendar_id}@ (ml-put-calendar).
data MlCalendar = MlCalendar
  { mlcalDescription :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | An empty calendar body — encodes to @{}@.
defaultMlCalendar :: MlCalendar
defaultMlCalendar =
  MlCalendar {mlcalDescription = Nothing}

instance ToJSON MlCalendar where
  toJSON MlCalendar {..} =
    omitNulls ["description" .= mlcalDescription]

instance FromJSON MlCalendar where
  parseJSON = withObject "MlCalendar" $ \o ->
    MlCalendar <$> o .:? "description"

mlCalendarDescriptionLens :: Lens' MlCalendar (Maybe Text)
mlCalendarDescriptionLens =
  lens mlcalDescription (\x y -> x {mlcalDescription = y})

-- | The stored configuration of a single calendar, as returned by
-- @GET \/_ml\/calendars[\/{calendar_id}]@. @calendar_id@ and @description@
-- are typed; everything else is folded into 'mlcdExtras'.
data MlCalendarDocument = MlCalendarDocument
  { mlcdId :: Maybe Text,
    mlcdDescription :: Maybe Text,
    mlcdExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownCalendarKeys :: [Key]
knownCalendarKeys = ["calendar_id", "description"]

instance ToJSON MlCalendarDocument where
  toJSON MlCalendarDocument {..} =
    omitNulls $
      [ "calendar_id" .= mlcdId,
        "description" .= mlcdDescription
      ]
        ++ maybe [] KeyMap.toList mlcdExtras

instance FromJSON MlCalendarDocument where
  parseJSON = withObject "MlCalendarDocument" $ \o -> do
    mlcdId <- o .:? "calendar_id"
    mlcdDescription <- o .:? "description"
    let extras = deleteSeveral knownCalendarKeys o
        mlcdExtras = if null extras then Nothing else Just extras
    pure MlCalendarDocument {..}

mlCalendarDocumentIdLens :: Lens' MlCalendarDocument (Maybe Text)
mlCalendarDocumentIdLens =
  lens mlcdId (\x y -> x {mlcdId = y})

mlCalendarDocumentDescriptionLens :: Lens' MlCalendarDocument (Maybe Text)
mlCalendarDocumentDescriptionLens =
  lens mlcdDescription (\x y -> x {mlcdDescription = y})

mlCalendarDocumentExtrasLens :: Lens' MlCalendarDocument (Maybe (KeyMap.KeyMap Value))
mlCalendarDocumentExtrasLens =
  lens mlcdExtras (\x y -> x {mlcdExtras = y})

-- | Response body of @GET \/_ml\/calendars[\/{calendar_id}]@. The @count@
-- defaults to the length of @calendars@ when absent.
data MlCalendarsResponse = MlCalendarsResponse
  { mlcsrCount :: Maybe Int,
    mlcsrCalendars :: [MlCalendarDocument]
  }
  deriving stock (Eq, Show)

instance ToJSON MlCalendarsResponse where
  toJSON MlCalendarsResponse {..} =
    omitNulls
      [ "count" .= mlcsrCount,
        "calendars" .= mlcsrCalendars
      ]

instance FromJSON MlCalendarsResponse where
  parseJSON = withObject "MlCalendarsResponse" $ \o -> do
    mlcsrCalendars <- o .:? "calendars" .!= []
    mCount <- o .:? "count"
    let mlcsrCount = mCount <|> Just (length mlcsrCalendars)
    pure MlCalendarsResponse {..}

mlCalendarsResponseCountLens :: Lens' MlCalendarsResponse (Maybe Int)
mlCalendarsResponseCountLens =
  lens mlcsrCount (\x y -> x {mlcsrCount = y})

mlCalendarsResponseCalendarsLens :: Lens' MlCalendarsResponse [MlCalendarDocument]
mlCalendarsResponseCalendarsLens =
  lens mlcsrCalendars (\x y -> x {mlcsrCalendars = y})

-- | The POST body for
-- @POST \/_ml\/calendars\/{calendar_id}/events@ (ml-post-calendar-events).
-- The @events@ array entries are carried as opaque 'Value's (their shape
-- varies by event kind — alarm, scheduled, …).
data MlScheduledEvents = MlScheduledEvents
  { mlseEvents :: [Value]
  }
  deriving stock (Eq, Show)

instance ToJSON MlScheduledEvents where
  toJSON MlScheduledEvents {..} =
    object ["events" .= mlseEvents]

instance FromJSON MlScheduledEvents where
  parseJSON = withObject "MlScheduledEvents" $ \o ->
    MlScheduledEvents <$> o .:? "events" .!= []

mlScheduledEventsEventsLens :: Lens' MlScheduledEvents [Value]
mlScheduledEventsEventsLens =
  lens mlseEvents (\x y -> x {mlseEvents = y})

-- | Response body of @GET \/_ml\/calendars\/{calendar_id}/events@ —
-- carried verbatim as an opaque 'Value'.
data MlScheduledEventsResponse = MlScheduledEventsResponse
  { mlserBody :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON MlScheduledEventsResponse where
  toJSON MlScheduledEventsResponse {..} = mlserBody

instance FromJSON MlScheduledEventsResponse where
  parseJSON v = pure $ MlScheduledEventsResponse v

mlScheduledEventsResponseBodyLens :: Lens' MlScheduledEventsResponse Value
mlScheduledEventsResponseBodyLens =
  lens mlserBody (\x y -> x {mlserBody = y})
