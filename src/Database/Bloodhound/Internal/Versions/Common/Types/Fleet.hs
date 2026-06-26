{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Fleet
-- Description : Types for the Elasticsearch Fleet API
--
-- Defines the request and response shapes for the ES X-Pack Fleet
-- endpoints (under @/{index}/_fleet/*@). These endpoints exist so the
-- Fleet Server can use Elasticsearch as a data store for internal agent
-- and action data. They are explicitly /experimental/ and /for internal
-- use by Fleet only/ — Elastic reserves the right to change or remove
-- them. Bloodhound exposes them because they are ordinary ES REST
-- endpoints; calling them directly is not supported by Elastic.
--
-- * @GET /{index}/_fleet/global_checkpoints@ — 'FleetGlobalCheckpointsResponse'.
-- * @POST /{index}/_fleet/_fleet_search@ — a standard 'SearchResult'
--   (the request body is a regular 'Search', scoped to a single index).
-- * @POST /{index}/_fleet/_fleet_msearch@ — a standard
--   'MultiSearchResponse' (same NDJSON body shape as @_msearch@).
--
-- OpenSearch does not implement the Fleet API, so calls against an
-- OpenSearch cluster will fail at runtime — the types are hosted under
-- @Common@ to match the project's SLM\/Enrich precedent for shared
-- ES7\/ES8\/ES9 wire surfaces.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/fleet-apis.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Fleet
  ( -- * Checkpoints
    GlobalCheckpoint (..),
    unGlobalCheckpoint,

    -- * Get global checkpoints
    FleetGlobalCheckpointsResponse (..),
    fleetGlobalCheckpointsResponseCheckpointsLens,
    fleetGlobalCheckpointsResponseTimedOutLens,
    fleetGlobalCheckpointsResponseExtrasLens,

    -- ** Options
    FleetGlobalCheckpointsOptions (..),
    defaultFleetGlobalCheckpointsOptions,
    fleetGlobalCheckpointsOptionsParams,
    fleetGlobalCheckpointsOptionsWaitForAdvanceLens,
    fleetGlobalCheckpointsOptionsWaitForIndexLens,
    fleetGlobalCheckpointsOptionsCheckpointsLens,
    fleetGlobalCheckpointsOptionsTimeoutLens,

    -- * Fleet search options
    FleetSearchOptions (..),
    defaultFleetSearchOptions,
    fleetSearchOptionsParams,
    fleetSearchOptionsWaitForCheckpointsLens,
    fleetSearchOptionsAllowPartialSearchResultsLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Int (Int64)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens, showText)
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( TimeUnits,
    timeUnitsSuffix,
  )

-- | A sequence-number checkpoint used by the Fleet API. ES carries these
-- as a JSON number (a signed 64-bit @long@); we model them as an 'Int64'
-- newtype so they are distinct at the type level from ordinary counts.
-- The 'Num'\/'Integral' derivations let callers write literal checkpoints
-- directly (@42 :: GlobalCheckpoint@) and feed them to 'fromIntegral'.
newtype GlobalCheckpoint = GlobalCheckpoint {unGlobalCheckpoint :: Int64}
  deriving newtype
    ( Eq,
      Ord,
      Show,
      Num,
      Enum,
      Real,
      Integral,
      ToJSON,
      FromJSON
    )

-- | Response body of @GET /{index}/_fleet/global_checkpoints@. The
-- @global_checkpoints@ array holds the current per-shard global
-- checkpoints for the index and @timed_out@ reports whether a polling
-- request (@wait_for_advance=true@) exhausted its @timeout@ before the
-- checkpoints advanced past the supplied @checkpoints@. Unknown sibling
-- fields are preserved in 'fgcrExtras' so the structure round-trips even
-- as ES adds fields to this experimental endpoint.
data FleetGlobalCheckpointsResponse = FleetGlobalCheckpointsResponse
  { fgcrCheckpoints :: [GlobalCheckpoint],
    fgcrTimedOut :: Bool,
    fgcrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

globalCheckpointsResponseKnownKeys :: [Key]
globalCheckpointsResponseKnownKeys = ["global_checkpoints", "timed_out"]

instance FromJSON FleetGlobalCheckpointsResponse where
  parseJSON = withObject "FleetGlobalCheckpointsResponse" $ \o -> do
    checkpoints <- o .: "global_checkpoints"
    timedOut <- o .: "timed_out"
    let extras =
          KM.fromList $
            filter ((`notElem` globalCheckpointsResponseKnownKeys) . fst) $
              KM.toList o
    pure
      FleetGlobalCheckpointsResponse
        { fgcrCheckpoints = checkpoints,
          fgcrTimedOut = timedOut,
          fgcrExtras = extras
        }

instance ToJSON FleetGlobalCheckpointsResponse where
  toJSON FleetGlobalCheckpointsResponse {..} =
    -- 'object' (not 'omitNulls') so the @fgcrExtras@ catch-all survives a
    -- round-trip even when it carries a @null@ or empty-array value. The
    -- known fields are emitted unconditionally.
    object $
      [ "global_checkpoints" .= fgcrCheckpoints,
        "timed_out" .= fgcrTimedOut
      ]
        <> [toPair kv | kv <- KM.toList fgcrExtras]
    where
      toPair (k, v) = k .= v

-- | URI parameters accepted by @GET /{index}/_fleet/global_checkpoints@.
-- In polling mode (@'fgcoWaitForAdvance' = 'Just' 'True'@) the call
-- blocks until the global checkpoints advance past 'fgcoCheckpoints' or
-- 'fgcoTimeout' elapses; @'fgcoWaitForIndex' = 'Just' 'True'@ additionally
-- waits for the index to exist with all primary shards active. The server
-- defaults are @wait_for_advance=false@, @checkpoints=[]@, @timeout=30s@.
data FleetGlobalCheckpointsOptions = FleetGlobalCheckpointsOptions
  { fgcoWaitForAdvance :: Maybe Bool,
    fgcoWaitForIndex :: Maybe Bool,
    fgcoCheckpoints :: [GlobalCheckpoint],
    fgcoTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | An empty options record — encodes to no query string, reproducing the
-- parameterless immediate-return call.
defaultFleetGlobalCheckpointsOptions :: FleetGlobalCheckpointsOptions
defaultFleetGlobalCheckpointsOptions =
  FleetGlobalCheckpointsOptions
    { fgcoWaitForAdvance = Nothing,
      fgcoWaitForIndex = Nothing,
      fgcoCheckpoints = [],
      fgcoTimeout = Nothing
    }

-- | Render a 'FleetGlobalCheckpointsOptions' as a @(key, value)@ list for
-- 'withQueries'. 'Nothing' fields and an empty @checkpoints@ list are
-- omitted (an empty @checkpoints@ is the server default).
fleetGlobalCheckpointsOptionsParams ::
  FleetGlobalCheckpointsOptions ->
  [(Text, Maybe Text)]
fleetGlobalCheckpointsOptionsParams FleetGlobalCheckpointsOptions {..} =
  catMaybes
    [ boolParam "wait_for_advance" <$> fgcoWaitForAdvance,
      boolParam "wait_for_index" <$> fgcoWaitForIndex,
      ("checkpoints",) . Just . renderCheckpoints <$> nonEmptyCheckpoints,
      ("timeout",) . Just . renderDuration <$> fgcoTimeout
    ]
  where
    renderCheckpoints = T.intercalate "," . map (showText . unGlobalCheckpoint)
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    nonEmptyCheckpoints =
      if null fgcoCheckpoints then Nothing else Just fgcoCheckpoints

-- | URI parameters accepted by the Fleet search and Fleet multi-search
-- endpoints. @wait_for_checkpoints@ gates the search until the supplied
-- sequence-number checkpoints are visible for search (indexed by shard);
-- @allow_partial_search_results@ mirrors the regular search parameter.
-- Both default to the server defaults (empty list and the cluster
-- setting @search.default_allow_partial_results@ respectively) when
-- omitted, which 'defaultFleetSearchOptions' reproduces.
data FleetSearchOptions = FleetSearchOptions
  { fsoWaitForCheckpoints :: [GlobalCheckpoint],
    fsoAllowPartialSearchResults :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | An empty options record — encodes to no query string, reproducing the
-- parameterless fleet search.
defaultFleetSearchOptions :: FleetSearchOptions
defaultFleetSearchOptions =
  FleetSearchOptions
    { fsoWaitForCheckpoints = [],
      fsoAllowPartialSearchResults = Nothing
    }

-- | Render a 'FleetSearchOptions' as a @(key, value)@ list for
-- 'withQueries'. 'Nothing' fields and an empty @wait_for_checkpoints@
-- list are omitted.
fleetSearchOptionsParams :: FleetSearchOptions -> [(Text, Maybe Text)]
fleetSearchOptionsParams FleetSearchOptions {..} =
  catMaybes
    [ ("wait_for_checkpoints",) . Just . renderCheckpoints <$> nonEmptyCheckpoints,
      boolParam "allow_partial_search_results" <$> fsoAllowPartialSearchResults
    ]
  where
    renderCheckpoints = T.intercalate "," . map (showText . unGlobalCheckpoint)
    nonEmptyCheckpoints =
      if null fsoWaitForCheckpoints then Nothing else Just fsoWaitForCheckpoints

-- | Render a 'Bool' as the wire spelling ES expects for boolean query
-- parameters (@\"true\"@ \/ @\"false\"@), paired with its key.
boolParam :: Text -> Bool -> (Text, Maybe Text)
boolParam key b = (key, Just (boolText b))

-- | Render a 'Bool' as the wire spelling ES expects for boolean query
-- parameters (@\"true\"@ \/ @\"false\"@).
boolText :: Bool -> Text
boolText True = "true"
boolText False = "false"

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

fleetGlobalCheckpointsResponseCheckpointsLens ::
  Lens' FleetGlobalCheckpointsResponse [GlobalCheckpoint]
fleetGlobalCheckpointsResponseCheckpointsLens =
  lens fgcrCheckpoints (\x y -> x {fgcrCheckpoints = y})

fleetGlobalCheckpointsResponseTimedOutLens ::
  Lens' FleetGlobalCheckpointsResponse Bool
fleetGlobalCheckpointsResponseTimedOutLens =
  lens fgcrTimedOut (\x y -> x {fgcrTimedOut = y})

fleetGlobalCheckpointsResponseExtrasLens ::
  Lens' FleetGlobalCheckpointsResponse (KeyMap Value)
fleetGlobalCheckpointsResponseExtrasLens =
  lens fgcrExtras (\x y -> x {fgcrExtras = y})

fleetGlobalCheckpointsOptionsWaitForAdvanceLens ::
  Lens' FleetGlobalCheckpointsOptions (Maybe Bool)
fleetGlobalCheckpointsOptionsWaitForAdvanceLens =
  lens fgcoWaitForAdvance (\x y -> x {fgcoWaitForAdvance = y})

fleetGlobalCheckpointsOptionsWaitForIndexLens ::
  Lens' FleetGlobalCheckpointsOptions (Maybe Bool)
fleetGlobalCheckpointsOptionsWaitForIndexLens =
  lens fgcoWaitForIndex (\x y -> x {fgcoWaitForIndex = y})

fleetGlobalCheckpointsOptionsCheckpointsLens ::
  Lens' FleetGlobalCheckpointsOptions [GlobalCheckpoint]
fleetGlobalCheckpointsOptionsCheckpointsLens =
  lens fgcoCheckpoints (\x y -> x {fgcoCheckpoints = y})

fleetGlobalCheckpointsOptionsTimeoutLens ::
  Lens' FleetGlobalCheckpointsOptions (Maybe (TimeUnits, Word32))
fleetGlobalCheckpointsOptionsTimeoutLens =
  lens fgcoTimeout (\x y -> x {fgcoTimeout = y})

fleetSearchOptionsWaitForCheckpointsLens ::
  Lens' FleetSearchOptions [GlobalCheckpoint]
fleetSearchOptionsWaitForCheckpointsLens =
  lens fsoWaitForCheckpoints (\x y -> x {fsoWaitForCheckpoints = y})

fleetSearchOptionsAllowPartialSearchResultsLens ::
  Lens' FleetSearchOptions (Maybe Bool)
fleetSearchOptionsAllowPartialSearchResultsLens =
  lens
    fsoAllowPartialSearchResults
    (\x y -> x {fsoAllowPartialSearchResults = y})
