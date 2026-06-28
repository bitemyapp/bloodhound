{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.Streams
-- Description : Types for the Elasticsearch 9 Streams API
--
-- Defines the request and response shapes for the Elasticsearch 9 Streams
-- API (experimental, added in 9.1), used to manage the built-in named
-- streams (@logs@, @logs.otel@, @logs.ecs@):
--
-- * @GET /_streams/status@ — 'StreamsStatusResponse' (a map from stream
--   name to its 'StreamStatus').
-- * @POST /_streams/{name}/_enable@ — returns 'Acknowledged'.
-- * @POST /_streams/{name}/_disable@ — returns 'Acknowledged'.
--
-- The status response is a JSON object whose /keys/ are the stream names
-- (e.g. @logs@, @logs.otel@) and whose /values/ carry the per-stream
-- @enabled@ flag. Because the names contain dots and may grow over time,
-- the response is modelled as a 'Map' from 'Text' to 'StreamStatus'
-- rather than a fixed record.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/group/endpoint-streams>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.Streams
  ( -- * Identity
    StreamName (..),
    unStreamName,

    -- * Status response
    StreamStatus (..),
    streamStatusEnabledLens,
    StreamsStatusResponse (..),
    streamsStatusResponseLens,
    streamStatusFor,

    -- * Status options
    GetStreamsStatusOptions (..),
    defaultGetStreamsStatusOptions,
    getStreamsStatusOptionsParams,
    getStreamsStatusOptionsMasterTimeoutLens,

    -- * Enable/disable options
    StreamsActionOptions (..),
    defaultStreamsActionOptions,
    streamsActionOptionsParams,
    streamsActionOptionsMasterTimeoutLens,
    streamsActionOptionsTimeoutLens,
  )
where

import Data.Aeson
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes)
import Data.String (IsString)
import Data.Text (Text)
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Units

-- | The @<stream>@ path segment of @\/_streams\/<stream>\/_enable@ (or
-- @_disable@). Elasticsearch 9 ships three built-in streams — @logs@,
-- @logs.otel@ and @logs.ecs@ — but the identifier is a plain opaque
-- string (it contains dots, so it is /not/ an 'IndexName'), hence this
-- dedicated newtype.
newtype StreamName = StreamName Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unStreamName :: StreamName -> Text
unStreamName (StreamName x) = x

-- | Per-stream status entry, the value associated with each stream name
-- in the 'StreamsStatusResponse' map. The wire shape is
-- @{"enabled": <bool>}@.
data StreamStatus = StreamStatus
  { ssEnabled :: Bool
  }
  deriving stock (Eq, Show)

instance ToJSON StreamStatus where
  toJSON StreamStatus {..} =
    object ["enabled" .= ssEnabled]

instance FromJSON StreamStatus where
  parseJSON = withObject "StreamStatus" $ \o ->
    StreamStatus <$> o .: "enabled"

streamStatusEnabledLens :: Lens' StreamStatus Bool
streamStatusEnabledLens = lens ssEnabled (\x y -> x {ssEnabled = y})

-- | Response body of @GET /_streams/status@. The whole JSON object is a
-- map from stream name (e.g. @logs@, @logs.otel@, @logs.ecs@) to its
-- 'StreamStatus'. aeson decodes a JSON object directly into a
-- 'Map' 'Text' 'StreamStatus', so the newtype derives the instances.
newtype StreamsStatusResponse = StreamsStatusResponse
  { ssrStreams :: M.Map Text StreamStatus
  }
  deriving stock (Eq, Show)
  deriving newtype (Semigroup, Monoid, FromJSON, ToJSON)

streamsStatusResponseLens :: Lens' StreamsStatusResponse (M.Map Text StreamStatus)
streamsStatusResponseLens = lens ssrStreams (\x y -> x {ssrStreams = y})

-- | Look up the status of a named stream in a 'StreamsStatusResponse'.
-- Returns 'Nothing' when the stream is absent (e.g. not yet created).
streamStatusFor :: StreamName -> StreamsStatusResponse -> Maybe StreamStatus
streamStatusFor (StreamName name) (StreamsStatusResponse m) =
  M.lookup name m

-- | URI parameters accepted by @GET /_streams/status@: only
-- @master_timeout@ (the period to wait for a connection to the master
-- node). Optional, so 'defaultGetStreamsStatusOptions' renders to no
-- query string.
--
-- This is deliberately a separate type from 'StreamsActionOptions'
-- (which also carries @timeout@): @GET /_streams/status@ does not
-- accept @timeout@, and emitting it would be invalid. This mirrors the
-- selective-param modelling precedent elsewhere in the codebase.
newtype GetStreamsStatusOptions = GetStreamsStatusOptions
  { gssoMasterTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'GetStreamsStatusOptions' with @master_timeout@ set to 'Nothing'.
-- Produces no query string.
defaultGetStreamsStatusOptions :: GetStreamsStatusOptions
defaultGetStreamsStatusOptions =
  GetStreamsStatusOptions {gssoMasterTimeout = Nothing}

-- | Render 'GetStreamsStatusOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' is omitted.
getStreamsStatusOptionsParams :: GetStreamsStatusOptions -> [(Text, Maybe Text)]
getStreamsStatusOptionsParams opts =
  catMaybes
    [ ("master_timeout",) . Just . renderDuration <$> gssoMasterTimeout opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u

getStreamsStatusOptionsMasterTimeoutLens :: Lens' GetStreamsStatusOptions (Maybe (TimeUnits, Word32))
getStreamsStatusOptionsMasterTimeoutLens =
  lens gssoMasterTimeout (\x y -> x {gssoMasterTimeout = y})

-- | Optional URI query parameters for the @\/_streams\/<stream>\/_enable@
-- and @_disable@ endpoints: @master_timeout@ and @timeout@ (both
-- time-value strings, e.g. @30s@). Both are optional and modelled as
-- 'Maybe' 'Text'; 'defaultStreamsActionOptions' renders no query string.
data StreamsActionOptions = StreamsActionOptions
  { saoMasterTimeout :: Maybe Text,
    saoTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'StreamsActionOptions' with both fields set to 'Nothing'. Renders no
-- query parameters.
defaultStreamsActionOptions :: StreamsActionOptions
defaultStreamsActionOptions =
  StreamsActionOptions
    { saoMasterTimeout = Nothing,
      saoTimeout = Nothing
    }

streamsActionOptionsMasterTimeoutLens :: Lens' StreamsActionOptions (Maybe Text)
streamsActionOptionsMasterTimeoutLens =
  lens saoMasterTimeout (\x y -> x {saoMasterTimeout = y})

streamsActionOptionsTimeoutLens :: Lens' StreamsActionOptions (Maybe Text)
streamsActionOptionsTimeoutLens =
  lens saoTimeout (\x y -> x {saoTimeout = y})

-- | Render 'StreamsActionOptions' as a list of @(key, value)@ query
-- parameters suitable for 'withQueries'. 'Nothing' fields are omitted,
-- so 'defaultStreamsActionOptions' produces @[]@.
streamsActionOptionsParams :: StreamsActionOptions -> [(Text, Maybe Text)]
streamsActionOptionsParams StreamsActionOptions {..} =
  catMaybes
    [ ("master_timeout",) . Just <$> saoMasterTimeout,
      ("timeout",) . Just <$> saoTimeout
    ]
