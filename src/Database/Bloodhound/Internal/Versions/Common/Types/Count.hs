{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Count
  ( CountQuery (..),
    CountResponse (..),
    CountShards (..),

    -- * URI parameters
    CountOptions (..),
    defaultCountOptions,
    countOptionsParams,

    -- * Optics
    countResponseCountLens,
    countResponseShardsLens,
    countShardsTotalLens,
    countShardsSuccessfulLens,
    countShardsSkippedLens,
    countShardsFailedLens,
    coAllowNoIndicesLens,
    coExpandWildcardsLens,
    coIgnoreUnavailableLens,
    coMinScoreLens,
    coPreferenceLens,
    coRoutingLens,
  )
where

import Data.Aeson
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports (showText)
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query
import Numeric.Natural
import Optics.Lens

newtype CountQuery = CountQuery {countQuery :: Query}
  deriving stock (Eq, Show)

instance ToJSON CountQuery where
  toJSON (CountQuery q) =
    object ["query" .= q]

data CountResponse = CountResponse
  { crCount :: Natural,
    crShards :: CountShards
  }
  deriving stock (Eq, Show)

instance FromJSON CountResponse where
  parseJSON =
    withObject "CountResponse" $
      \o ->
        CountResponse
          <$> o
            .: "count"
          <*> o
            .: "_shards"

countResponseCountLens :: Lens' CountResponse Natural
countResponseCountLens = lens crCount (\x y -> x {crCount = y})

countResponseShardsLens :: Lens' CountResponse CountShards
countResponseShardsLens = lens crShards (\x y -> x {crShards = y})

-- | Shard-level summary returned in the @_shards@ object of a
-- 'CountResponse'. Mirrors the 'ShardResult' shape used by search and
-- snapshot endpoints (total\/successful\/skipped\/failed), so that
-- callers can rely on the same field set across endpoints. The
-- @skipped@ field was historically omitted by the count endpoint but
-- is documented for @POST \/{index}\/_count@ on ES 7.x+ and
-- OpenSearch; it is parsed leniently (defaulting to @0@ when absent)
-- so older servers that omit it still decode cleanly.
data CountShards = CountShards
  { csTotal :: Int,
    csSuccessful :: Int,
    csSkipped :: Int,
    csFailed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON CountShards where
  parseJSON =
    withObject "CountShards" $
      \o ->
        CountShards
          <$> o
            .:? "total"
            .!= 0
          <*> o
            .:? "successful"
            .!= 0
          <*> o
            .:? "skipped"
            .!= 0
          <*> o
            .:? "failed"
            .!= 0

instance ToJSON CountShards where
  toJSON CountShards {..} =
    object
      [ "total" .= csTotal,
        "successful" .= csSuccessful,
        "skipped" .= csSkipped,
        "failed" .= csFailed
      ]

countShardsTotalLens :: Lens' CountShards Int
countShardsTotalLens = lens csTotal (\x y -> x {csTotal = y})

countShardsSuccessfulLens :: Lens' CountShards Int
countShardsSuccessfulLens = lens csSuccessful (\x y -> x {csSuccessful = y})

countShardsSkippedLens :: Lens' CountShards Int
countShardsSkippedLens = lens csSkipped (\x y -> x {csSkipped = y})

countShardsFailedLens :: Lens' CountShards Int
countShardsFailedLens = lens csFailed (\x y -> x {csFailed = y})

-- | URI parameters accepted by @/<index>/_count@ and @/_count@. Each
-- field maps 1:1 to a query-string parameter of the count endpoint (see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/search-count.html>
-- and <https://docs.opensearch.org/latest/api-reference/search-apis/count/>).
-- Field shapes mirror 'Database.Bloodhound.Internal.Versions.Common.Types.Search.SearchOptions'
-- where the parameter exists on both endpoints, so callers can reuse
-- the same values across count and search.
--
-- The deprecated \/ URI-only query parameters (@q@, @df@, @lenient@,
-- @analyzer@, @analyze_wildcard@, @default_operator@, @ignore_throttled@)
-- are not modelled here: the count body carries the structured 'Query'
-- via 'CountQuery', which subsumes them. @terminate_after@ is also
-- omitted: it is documented as a URI parameter on legacy ES versions
-- but is not part of the modern count API surface; track it as a
-- follow-up if a need arises.
data CountOptions = CountOptions
  { -- | Whether to short-circuit the request if a concrete (non-wildcard)
    -- index / alias is missing. Defaults to @false@ server-side.
    coAllowNoIndices :: Maybe Bool,
    -- | Which wildcard patterns to expand. The server accepts a
    -- comma-separated list; we model it as a 'NonEmpty' to encode "at
    -- least one", reusing the 'ExpandWildcards' sum type shared with
    -- the search endpoint.
    coExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | Skip missing / closed indices silently instead of failing.
    coIgnoreUnavailable :: Maybe Bool,
    -- | Minimum @_score@ a document must have to be counted. Forwarded
    -- as the @min_score@ query-string parameter; the server types it as
    -- a @number@, so we use 'Double' to admit fractional scores.
    coMinScore :: Maybe Double,
    -- | Shard routing hint, e.g. @_local@ or @_only_local@. Also accepts
    -- an arbitrary string for custom allocation, mirroring
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.Search.soPreference'.
    coPreference :: Maybe Text,
    -- | Custom routing value(s). For multi-route queries pass a
    -- comma-separated string, e.g. @"route1,route2"@, mirroring
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.Search.soRouting'.
    coRouting :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'CountOptions' with every parameter set to 'Nothing'. Produces no
-- query string, so a call made with this value is byte-identical to a
-- parameterless call (and to the legacy 'countByIndex' wire shape).
defaultCountOptions :: CountOptions
defaultCountOptions =
  CountOptions
    { coAllowNoIndices = Nothing,
      coExpandWildcards = Nothing,
      coIgnoreUnavailable = Nothing,
      coMinScore = Nothing,
      coPreference = Nothing,
      coRouting = Nothing
    }

coAllowNoIndicesLens :: Lens' CountOptions (Maybe Bool)
coAllowNoIndicesLens = lens coAllowNoIndices (\x y -> x {coAllowNoIndices = y})

coExpandWildcardsLens :: Lens' CountOptions (Maybe (NonEmpty ExpandWildcards))
coExpandWildcardsLens = lens coExpandWildcards (\x y -> x {coExpandWildcards = y})

coIgnoreUnavailableLens :: Lens' CountOptions (Maybe Bool)
coIgnoreUnavailableLens = lens coIgnoreUnavailable (\x y -> x {coIgnoreUnavailable = y})

coMinScoreLens :: Lens' CountOptions (Maybe Double)
coMinScoreLens = lens coMinScore (\x y -> x {coMinScore = y})

coPreferenceLens :: Lens' CountOptions (Maybe Text)
coPreferenceLens = lens coPreference (\x y -> x {coPreference = y})

coRoutingLens :: Lens' CountOptions (Maybe Text)
coRoutingLens = lens coRouting (\x y -> x {coRouting = y})

-- | Render 'CountOptions' as a list of @(key, value)@ pairs suitable for
-- 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCountOptions' produces an empty list. The order of the
-- returned list is stable but /unspecified/ — callers (including
-- tests) should treat it as a set and not pattern-match on the head.
-- The underlying 'withQueries' is order-insensitive.
countOptionsParams :: CountOptions -> [(Text, Maybe Text)]
countOptionsParams opts =
  catMaybes
    [ boolParam "allow_no_indices" <$> coAllowNoIndices opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> coExpandWildcards opts,
      boolParam "ignore_unavailable" <$> coIgnoreUnavailable opts,
      ("min_score",) . Just . showText <$> coMinScore opts,
      ("preference",) . Just <$> coPreference opts,
      ("routing",) . Just <$> coRouting opts
    ]
  where
    boolParam k b = (k, Just (boolQP b))
    boolQP True = "true"
    boolQP False = "false"
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
