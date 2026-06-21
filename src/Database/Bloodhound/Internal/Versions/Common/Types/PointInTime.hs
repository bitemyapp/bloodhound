{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.Common.Types.PointInTime
  ( PointInTime (..),
    pointInTimeIdLens,
    pointInTimeKeepAliveLens,
    PITSummary (..),
    pitSummaryIdLens,
    pitSummaryKeepAliveLens,

    -- * Summaries
    PITSummary (..),
    pitSummaryIdLens,
    pitSummaryKeepAliveLens,

    -- * URI parameters
    PITOptions (..),
    defaultPITOptions,
    pitOptionsParams,
    osPITOptionsParams,

    -- * Optics
    pitoRoutingLens,
    pitoPreferenceLens,
    pitoExpandWildcardsLens,
    pitoTargetLens,
    pitoAllowPartialPITCreationLens,
  )
where

import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.KeepAlive (KeepAlive)

data PointInTime = PointInTime
  { pointInTimeId :: Text,
    pointInTimeKeepAlive :: KeepAlive
  }
  deriving stock (Eq, Show)

instance ToJSON PointInTime where
  toJSON PointInTime {..} =
    object
      [ "id" .= pointInTimeId,
        "keep_alive" .= pointInTimeKeepAlive
      ]

instance FromJSON PointInTime where
  parseJSON (Object o) = PointInTime <$> o .: "id" <*> o .: "keep_alive"
  parseJSON x = typeMismatch "PointInTime" x

pointInTimeIdLens :: Lens' PointInTime Text
pointInTimeIdLens = lens pointInTimeId (\x y -> x {pointInTimeId = y})

pointInTimeKeepAliveLens :: Lens' PointInTime KeepAlive
pointInTimeKeepAliveLens = lens pointInTimeKeepAlive (\x y -> x {pointInTimeKeepAlive = y})

-- | /Point-in-time summary/ returned by the dynamic 'listAllPITs'
-- dispatcher. ES's @GET /_pit@ surfaces both the id and the configured
-- @keep_alive@; OpenSearch's @GET /_search/point_in_time@ surfaces only
-- the pit id (plus @_shards@ and @creation_time@, dropped here), so the
-- keep-alive field is 'Maybe'.
--
-- Per-backend guarantees:
--
-- * For all ElasticSearch backends (7.16+, 8.x, 9.x) 'pitSummaryKeepAlive'
--   is always 'Just' — callers can safely pattern-match on the 'Just'
--   constructor without defending against 'Nothing'.
-- * For OpenSearch 2 and 3 it is always 'Nothing'.
data PITSummary = PITSummary
  { pitSummaryId :: Text,
    pitSummaryKeepAlive :: Maybe KeepAlive
  }
  deriving stock (Eq, Show)

pitSummaryIdLens :: Lens' PITSummary Text
pitSummaryIdLens = lens pitSummaryId (\x y -> x {pitSummaryId = y})

pitSummaryKeepAliveLens :: Lens' PITSummary (Maybe KeepAlive)
pitSummaryKeepAliveLens = lens pitSummaryKeepAlive (\x y -> x {pitSummaryKeepAlive = y})

-- | URI parameters accepted by the open-point-in-time endpoints.
--
-- Each field maps 1:1 to a query-string parameter of
-- @POST /<index>/_pit@ (Elasticsearch 7.10+, see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/point-in-time-api.html>)
-- and\/or
-- @POST /<index>/_search/point_in_time@ (OpenSearch 2+, see
-- <https://docs.opensearch.org/latest/search-plugins/point-in-time/#create-a-pit>).
--
-- Two fields are 'OpenSearch'-specific and are silently dropped by the
-- Elasticsearch request builders (see 'pitOptionsParams'):
--
--  * 'pitoTarget' — OpenSearch-only. Stashes the PIT into a target
--    index so subsequent searches can omit the index from the path.
--  * 'pitoAllowPartialPITCreation' — OpenSearch-only. When set to
--    @'Just' 'True'@, allows the PIT to be created even if some shards
--    are unavailable.
--
-- Field shapes mirror
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Count.CountOptions'
-- where the parameter exists on both endpoints, so callers can reuse
-- the same values across count and PIT.
data PITOptions = PITOptions
  { -- | Custom routing value(s). For multi-route queries pass a
    -- comma-separated string, e.g. @"route1,route2"@, mirroring
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.Count.coRouting'.
    pitoRouting :: Maybe Text,
    -- | Shard routing hint, e.g. @_local@ or @_only_local@. Also
    -- accepts an arbitrary string for custom allocation, mirroring
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.Count.coPreference'.
    pitoPreference :: Maybe Text,
    -- | Which wildcard patterns to expand. The server accepts a
    -- comma-separated list; we model it as a 'NonEmpty' to encode "at
    -- least one", reusing the 'ExpandWildcards' sum type shared with
    -- the search and count endpoints.
    pitoExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | @target@ — /OpenSearch only/. Stashes the PIT into a named
    -- target index so subsequent searches can omit the index from the
    -- path. Silently dropped by the Elasticsearch request builders.
    pitoTarget :: Maybe Text,
    -- | @allow_partial_pit_creation@ — /OpenSearch only/. When set to
    -- @'Just' 'True'@, allows the PIT to be created even if some
    -- shards are unavailable. Silently dropped by the Elasticsearch
    -- request builders.
    pitoAllowPartialPITCreation :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'PITOptions' with every parameter set to 'Nothing'. Produces no
-- query string, so a call made with this value is byte-identical to a
-- parameterless call (and to the legacy 'openPointInTime' wire shape).
defaultPITOptions :: PITOptions
defaultPITOptions =
  PITOptions
    { pitoRouting = Nothing,
      pitoPreference = Nothing,
      pitoExpandWildcards = Nothing,
      pitoTarget = Nothing,
      pitoAllowPartialPITCreation = Nothing
    }

pitoRoutingLens :: Lens' PITOptions (Maybe Text)
pitoRoutingLens = lens pitoRouting (\x y -> x {pitoRouting = y})

pitoPreferenceLens :: Lens' PITOptions (Maybe Text)
pitoPreferenceLens = lens pitoPreference (\x y -> x {pitoPreference = y})

pitoExpandWildcardsLens :: Lens' PITOptions (Maybe (NonEmpty ExpandWildcards))
pitoExpandWildcardsLens = lens pitoExpandWildcards (\x y -> x {pitoExpandWildcards = y})

pitoTargetLens :: Lens' PITOptions (Maybe Text)
pitoTargetLens = lens pitoTarget (\x y -> x {pitoTarget = y})

pitoAllowPartialPITCreationLens :: Lens' PITOptions (Maybe Bool)
pitoAllowPartialPITCreationLens =
  lens pitoAllowPartialPITCreation (\x y -> x {pitoAllowPartialPITCreation = y})

-- | Render the parameters accepted by both Elasticsearch and
-- OpenSearch (@routing@, @preference@, @expand_wildcards@). The
-- OpenSearch-only 'pitoTarget' and 'pitoAllowPartialPITCreation' are
-- /deliberately omitted/ so that the Elasticsearch request builders
-- never emit undocumented parameters. 'Nothing' fields are omitted,
-- so 'defaultPITOptions' produces an empty list. The order of the
-- returned list is stable but /unspecified/ — callers (including
-- tests) should treat it as a set and not pattern-match on the head.
-- The underlying 'withQueries' is order-insensitive.
pitOptionsParams :: PITOptions -> [(Text, Maybe Text)]
pitOptionsParams opts =
  catMaybes
    [ ("routing",) . Just <$> pitoRouting opts,
      ("preference",) . Just <$> pitoPreference opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> pitoExpandWildcards opts
    ]
  where
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList

-- | Render the full 'PITOptions' (all five parameters), for use by the
-- OpenSearch request builders only. Extends 'pitOptionsParams' with
-- 'pitoTarget' and 'pitoAllowPartialPITCreation'. 'Nothing' fields are
-- omitted, so 'defaultPITOptions' produces an empty list. The order of
-- the returned list is stable but /unspecified/ — callers (including
-- tests) should treat it as a set and not pattern-match on the head.
-- The underlying 'withQueries' is order-insensitive.
osPITOptionsParams :: PITOptions -> [(Text, Maybe Text)]
osPITOptionsParams opts =
  pitOptionsParams opts
    <> catMaybes
      [ ("target",) . Just <$> pitoTarget opts,
        ("allow_partial_pit_creation",) . Just . boolQP <$> pitoAllowPartialPITCreation opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
