{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.RankEval
-- Copyright : (C) 2014, 2018 Chris Allen
-- License : BSD-style (see the file LICENSE)
-- Maintainer : Chris Allen <cma@bitemyapp.com>
-- Stability : provisional
-- Portability : GHC
--
-- Types for the @POST \/{index}\\/_rank_eval@ endpoint, shared
-- verbatim by Elasticsearch (7.x\/8.x\/9.x) and OpenSearch
-- (1.x\/2.x\/3.x). See
--
--   * <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-rank-eval.html ES _rank_eval docs>
--   * <https://docs.opensearch.org/latest/api-reference/rank-eval/ OpenSearch _rank_eval docs>
module Database.Bloodhound.Internal.Versions.Common.Types.RankEval
  ( -- * Request body
    RankEvalRequest (..),
    RankEvalSpec (..),
    RankEvalRating (..),
    RankEvalMetric (..),
    RankEvalMeanReciprocalRankOptions (..),
    RankEvalDiscountedCumulativeGainOptions (..),
    RankEvalExpectedReciprocalRankOptions (..),
    RankEvalPrecisionAtKOptions (..),

    -- * Response body
    RankEvalResponse (..),
    RankEvalSpecResult (..),
    RankEvalUnratedDoc (..),
    RankEvalHit (..),

    -- * URI parameters
    RankEvalOptions (..),
    defaultRankEvalOptions,
    rankEvalOptionsParams,

    -- * Optics
    rankEvalRequestRequestsLens,
    rankEvalRequestMetricLens,
    rankEvalRequestMaxConcurrentSearchesLens,
    rankEvalSpecIdLens,
    rankEvalSpecRequestLens,
    rankEvalSpecRatingsLens,
    rankEvalSpecSummaryFieldsLens,
    rankEvalSpecIgnoreUnlabeledLens,
    rankEvalRatingIndexLens,
    rankEvalRatingDocIdLens,
    rankEvalRatingRatingLens,
    rankEvalMetricMeanReciprocalRankKLens,
    rankEvalMetricMeanReciprocalRankRelevantRatingThresholdLens,
    rankEvalMetricMeanReciprocalRankIgnoreUnlabeledLens,
    rankEvalMetricDiscountedCumulativeGainNormalizeLens,
    rankEvalMetricDiscountedCumulativeGainIgnoreUnlabeledLens,
    rankEvalMetricExpectedReciprocalRankMaximumRelevanceLens,
    rankEvalMetricExpectedReciprocalRankKLens,
    rankEvalMetricExpectedReciprocalRankIgnoreUnlabeledLens,
    rankEvalMetricPrecisionAtKRelevantRatingThresholdLens,
    rankEvalMetricPrecisionAtKIgnoreUnlabeledLens,
    rankEvalResponseMetricScoreLens,
    rankEvalResponseDetailsLens,
    rankEvalResponseFailuresLens,
    rankEvalSpecResultMetricScoreLens,
    rankEvalSpecResultUnratedDocsLens,
    rankEvalSpecResultHitsLens,
    rankEvalSpecResultMetricDetailsLens,
    rankEvalUnratedDocIndexLens,
    rankEvalUnratedDocDocIdLens,
    rankEvalHitHitLens,
    rankEvalHitRatingLens,
    reoAllowNoIndicesLens,
    reoExpandWildcardsLens,
    reoIgnoreUnavailableLens,
    reoSearchTypeLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as X
import Data.Aeson.Types (Parser, typeMismatch)
import qualified Data.Foldable as F
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports (omitNulls)
import Database.Bloodhound.Internal.Versions.Common.Types.Aggregation (Hit)
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( DocId,
    FieldName,
    IndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Search
  ( Search,
    SearchType (..),
  )
import Numeric.Natural
import Optics.Lens

-- | Top-level body of a @_rank_eval@ request. Carries the rated
-- search 'RankEvalSpec's (at least one), the 'RankEvalMetric' used
-- to score each spec, and an optional @max_concurrent_searches@
-- cap. URI-level parameters (@allow_no_indices@,
-- @expand_wildcards@, @ignore_unavailable@, @search_type@) live on
-- 'RankEvalOptions' and are rendered into the query string by
-- 'rankEvalOptionsParams'.
data RankEvalRequest = RankEvalRequest
  { rerRequests :: NonEmpty RankEvalSpec,
    rerMetric :: RankEvalMetric,
    -- | Cap on the number of concurrently executed per-spec searches
    -- the server may run. The server default is defined in terms of
    -- the number of search threads and number of 'RankEvalSpec'
    -- entries; see the ES docs. 'Nothing' means "use the server
    -- default".
    rerMaxConcurrentSearches :: Maybe Natural
  }
  deriving stock (Eq, Show)

instance ToJSON RankEvalRequest where
  toJSON RankEvalRequest {..} =
    omitNulls
      [ "requests" .= toList rerRequests,
        "metric" .= rerMetric,
        "max_concurrent_searches" .= rerMaxConcurrentSearches
      ]

-- | A single rated search evaluation: the 'Search' body to send, the
-- rated documents relevant to it, and optional knobs. The 'resId' is
-- echoed back as a key in 'rersDetails' on the response, so callers
-- can correlate results back to the spec.
--
-- The embedded 'resRequest' is a full 'Search' body — the server
-- accepts the same shape as @\/_search@. For the common case of a
-- bare query, wrap a 'Query' via @'mkSearch' ('Just' query) 'Nothing'@.
data RankEvalSpec = RankEvalSpec
  { resId :: Text,
    resRequest :: Search,
    resRatings :: [RankEvalRating],
    -- | Optional list of stored fields to include in each hit so the
    -- caller can inspect them in 'rerHits'. Renders
    -- @summary_fields@. 'Nothing' is omitted entirely (the server
    -- default is @[]@).
    resSummaryFields :: Maybe [FieldName],
    -- | Drop documents from this spec that have no entry in
    -- 'resRatings' before computing the metric. Renders
    -- @ignore_unlabeled@. Can also be set on the metric itself (see
    -- e.g. 'mrrcIgnoreUnlabeled'); the spec-level value takes
    -- precedence when both are set.
    resIgnoreUnlabeled :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON RankEvalSpec where
  toJSON RankEvalSpec {..} =
    omitNulls
      [ "id" .= resId,
        "request" .= resRequest,
        "ratings" .= resRatings,
        "summary_fields" .= resSummaryFields,
        "ignore_unlabeled" .= resIgnoreUnlabeled
      ]

-- | A single document rating for a 'RankEvalSpec'. The rating is
-- typed as 'Double' to admit fractional ratings (both ES and OS
-- accept any non-negative number); the threshold above which a
-- document counts as "relevant" is governed by the metric (see
-- e.g. 'mrrcRelevantRatingThreshold').
data RankEvalRating = RankEvalRating
  { rrrIndex :: IndexName,
    rrrDocId :: DocId,
    rrrRating :: Double
  }
  deriving stock (Eq, Show)

instance ToJSON RankEvalRating where
  toJSON RankEvalRating {..} =
    object
      [ "_index" .= rrrIndex,
        "_id" .= rrrDocId,
        "rating" .= rrrRating
      ]

-- | The evaluation metric to apply. Each constructor wraps the
-- parameter record for one of the four documented metrics; its
-- 'ToJSON' renders the single-key wrapping object the server
-- expects (e.g. @{"mean_reciprocal_rank": {...}}@).
data RankEvalMetric
  = RankEvalMeanReciprocalRank RankEvalMeanReciprocalRankOptions
  | RankEvalDiscountedCumulativeGain RankEvalDiscountedCumulativeGainOptions
  | RankEvalExpectedReciprocalRank RankEvalExpectedReciprocalRankOptions
  | RankEvalPrecisionAtK RankEvalPrecisionAtKOptions
  deriving stock (Eq, Show)

instance ToJSON RankEvalMetric where
  toJSON (RankEvalMeanReciprocalRank opts) =
    object ["mean_reciprocal_rank" .= opts]
  toJSON (RankEvalDiscountedCumulativeGain opts) =
    object ["dcg" .= opts]
  toJSON (RankEvalExpectedReciprocalRank opts) =
    object ["expected_reciprocal_rank" .= opts]
  toJSON (RankEvalPrecisionAtK opts) =
    object ["precision_at_k" .= opts]

-- | @mean_reciprocal_rank@ metric. See
-- <https://en.wikipedia.org/wiki/Mean_reciprocal_rank>.
data RankEvalMeanReciprocalRankOptions = RankEvalMeanReciprocalRankOptions
  { mrrcK :: Maybe Natural,
    mrrcRelevantRatingThreshold :: Maybe Double,
    mrrcIgnoreUnlabeled :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON RankEvalMeanReciprocalRankOptions where
  toJSON RankEvalMeanReciprocalRankOptions {..} =
    omitNulls
      [ "k" .= mrrcK,
        "relevant_rating_threshold" .= mrrcRelevantRatingThreshold,
        "ignore_unlabeled" .= mrrcIgnoreUnlabeled
      ]

-- | @dcg@ (Discounted Cumulative Gain) metric.
data RankEvalDiscountedCumulativeGainOptions = RankEvalDiscountedCumulativeGainOptions
  { dcgcNormalize :: Maybe Bool,
    dcgcIgnoreUnlabeled :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON RankEvalDiscountedCumulativeGainOptions where
  toJSON RankEvalDiscountedCumulativeGainOptions {..} =
    omitNulls
      [ "normalize" .= dcgcNormalize,
        "ignore_unlabeled" .= dcgcIgnoreUnlabeled
      ]

-- | @expected_reciprocal_rank@ (ERR) metric. The
-- 'errcMaximumRelevance' field is required by the ES\/OS API and is
-- therefore not 'Maybe'-typed.
data RankEvalExpectedReciprocalRankOptions = RankEvalExpectedReciprocalRankOptions
  { errcMaximumRelevance :: Double,
    errcK :: Maybe Natural,
    errcIgnoreUnlabeled :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON RankEvalExpectedReciprocalRankOptions where
  toJSON RankEvalExpectedReciprocalRankOptions {..} =
    omitNulls
      [ "maximum_relevance" .= errcMaximumRelevance,
        "k" .= errcK,
        "ignore_unlabeled" .= errcIgnoreUnlabeled
      ]

-- | @precision_at_k@ metric.
data RankEvalPrecisionAtKOptions = RankEvalPrecisionAtKOptions
  { pakcRelevantRatingThreshold :: Maybe Double,
    pakcIgnoreUnlabeled :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON RankEvalPrecisionAtKOptions where
  toJSON RankEvalPrecisionAtKOptions {..} =
    omitNulls
      [ "relevant_rating_threshold" .= pakcRelevantRatingThreshold,
        "ignore_unlabeled" .= pakcIgnoreUnlabeled
      ]

-- | Top-level response of @_rank_eval@. The overall score is in
-- 'rersMetricScore', and 'rersDetails' maps each spec id back to its
-- per-spec 'RankEvalSpecResult'. 'rersFailures' carries any shard
-- failures the server reports (typically empty on a successful
-- call).
data RankEvalResponse = RankEvalResponse
  { rersMetricScore :: Double,
    rersDetails :: Map Text RankEvalSpecResult,
    rersFailures :: [Value]
  }
  deriving stock (Eq, Show)

instance FromJSON RankEvalResponse where
  parseJSON = withObject "RankEvalResponse" $ \o -> do
    score <- o .: "metric_score"
    details <- o .:? "details" .!= mempty
    mFailures <- o .:? "failures"
    failures <- parseFailures mFailures
    pure $ RankEvalResponse score details failures
    where
      -- Some ES\/OS versions return an empty JSON object (@{}@)
      -- for @failures@ when there are none; others return an empty
      -- array. Accept both and normalise to a list of raw aeson
      -- values; a non-empty response is always an array.
      parseFailures :: Maybe Value -> Parser [Value]
      parseFailures Nothing = pure []
      parseFailures (Just (Object km))
        | X.null km = pure []
        | otherwise =
            typeMismatch "failures (Array or empty Object)" (Object km)
      parseFailures (Just (Array xs)) = pure (F.toList xs)
      parseFailures (Just other) =
        typeMismatch "failures (Array or empty Object)" other

-- | Per-spec result. 'rerMetricDetails' carries the
-- metric-specific breakdown (shape varies per metric; the ES docs
-- describe it as "free-form"), so it is left as an aeson 'Object'
-- for the caller to inspect.
data RankEvalSpecResult = RankEvalSpecResult
  { rerMetricScore :: Double,
    rerUnratedDocs :: [RankEvalUnratedDoc],
    rerHits :: [RankEvalHit],
    rerMetricDetails :: Maybe Object
  }
  deriving stock (Eq, Show)

instance FromJSON RankEvalSpecResult where
  parseJSON = withObject "RankEvalSpecResult" $ \o ->
    RankEvalSpecResult
      <$> o
        .: "metric_score"
      <*> o
        .:? "unrated_docs"
        .!= []
      <*> o
        .:? "hits"
        .!= []
      <*> o
        .:? "metric_details"

-- | A document that the search returned but the spec's 'resRatings'
-- did not label.
data RankEvalUnratedDoc = RankEvalUnratedDoc
  { rudIndex :: IndexName,
    rudDocId :: DocId
  }
  deriving stock (Eq, Show)

instance FromJSON RankEvalUnratedDoc where
  parseJSON = withObject "RankEvalUnratedDoc" $ \o ->
    RankEvalUnratedDoc
      <$> o
        .: "_index"
      <*> o
        .: "_id"

-- | A hit returned by a spec's search, paired with the rating the
-- spec assigned to that document (or 'Nothing' if the document was
-- unrated). The 'rhhHit' is a polymorphic 'Hit' over an aeson
-- 'Value' so callers can decode the @_source@ lazily into whatever
-- shape they indexed.
data RankEvalHit = RankEvalHit
  { rhhHit :: Hit Value,
    rhhRating :: Maybe Double
  }
  deriving stock (Eq, Show)

instance FromJSON RankEvalHit where
  parseJSON = withObject "RankEvalHit" $ \o ->
    RankEvalHit
      <$> o
        .: "hit"
      <*> o
        .:? "rating"

-- | URI parameters accepted by @/<index>/_rank_eval@. Each field
-- maps 1:1 to a query-string parameter of the rank_eval endpoint
-- (see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-rank-eval.html>).
-- The server also accepts @allow_no_indices@,
-- @expand_wildcards@, @ignore_unavailable@ and @search_type@ in the
-- request body; the URI form is the conventional one.
data RankEvalOptions = RankEvalOptions
  { reoAllowNoIndices :: Maybe Bool,
    reoExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    reoIgnoreUnavailable :: Maybe Bool,
    reoSearchType :: Maybe SearchType
  }
  deriving stock (Eq, Show)

-- | 'RankEvalOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so a call made with this value is byte-identical
-- to a parameterless call.
defaultRankEvalOptions :: RankEvalOptions
defaultRankEvalOptions =
  RankEvalOptions
    { reoAllowNoIndices = Nothing,
      reoExpandWildcards = Nothing,
      reoIgnoreUnavailable = Nothing,
      reoSearchType = Nothing
    }

-- | Render 'RankEvalOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultRankEvalOptions' produces an empty list. The order is
-- stable but unspecified; treat it as a set when comparing.
rankEvalOptionsParams :: RankEvalOptions -> [(Text, Maybe Text)]
rankEvalOptionsParams opts =
  catMaybes
    [ boolParam "allow_no_indices" <$> reoAllowNoIndices opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> reoExpandWildcards opts,
      boolParam "ignore_unavailable" <$> reoIgnoreUnavailable opts,
      ("search_type",) . Just . searchTypeText <$> reoSearchType opts
    ]
  where
    boolParam k b = (k, Just (boolQP b))
    boolQP True = "true"
    boolQP False = "false"
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    searchTypeText SearchTypeQueryThenFetch = "query_then_fetch"
    searchTypeText SearchTypeDfsQueryThenFetch = "dfs_query_then_fetch"

-- Lenses

rankEvalRequestRequestsLens :: Lens' RankEvalRequest (NonEmpty RankEvalSpec)
rankEvalRequestRequestsLens = lens rerRequests (\x y -> x {rerRequests = y})

rankEvalRequestMetricLens :: Lens' RankEvalRequest RankEvalMetric
rankEvalRequestMetricLens = lens rerMetric (\x y -> x {rerMetric = y})

rankEvalRequestMaxConcurrentSearchesLens :: Lens' RankEvalRequest (Maybe Natural)
rankEvalRequestMaxConcurrentSearchesLens =
  lens rerMaxConcurrentSearches (\x y -> x {rerMaxConcurrentSearches = y})

rankEvalSpecIdLens :: Lens' RankEvalSpec Text
rankEvalSpecIdLens = lens resId (\x y -> x {resId = y})

rankEvalSpecRequestLens :: Lens' RankEvalSpec Search
rankEvalSpecRequestLens = lens resRequest (\x y -> x {resRequest = y})

rankEvalSpecRatingsLens :: Lens' RankEvalSpec [RankEvalRating]
rankEvalSpecRatingsLens = lens resRatings (\x y -> x {resRatings = y})

rankEvalSpecSummaryFieldsLens :: Lens' RankEvalSpec (Maybe [FieldName])
rankEvalSpecSummaryFieldsLens =
  lens resSummaryFields (\x y -> x {resSummaryFields = y})

rankEvalSpecIgnoreUnlabeledLens :: Lens' RankEvalSpec (Maybe Bool)
rankEvalSpecIgnoreUnlabeledLens =
  lens resIgnoreUnlabeled (\x y -> x {resIgnoreUnlabeled = y})

rankEvalRatingIndexLens :: Lens' RankEvalRating IndexName
rankEvalRatingIndexLens = lens rrrIndex (\x y -> x {rrrIndex = y})

rankEvalRatingDocIdLens :: Lens' RankEvalRating DocId
rankEvalRatingDocIdLens = lens rrrDocId (\x y -> x {rrrDocId = y})

rankEvalRatingRatingLens :: Lens' RankEvalRating Double
rankEvalRatingRatingLens = lens rrrRating (\x y -> x {rrrRating = y})

rankEvalMetricMeanReciprocalRankKLens ::
  Lens' RankEvalMeanReciprocalRankOptions (Maybe Natural)
rankEvalMetricMeanReciprocalRankKLens =
  lens mrrcK (\x y -> x {mrrcK = y})

rankEvalMetricMeanReciprocalRankRelevantRatingThresholdLens ::
  Lens' RankEvalMeanReciprocalRankOptions (Maybe Double)
rankEvalMetricMeanReciprocalRankRelevantRatingThresholdLens =
  lens mrrcRelevantRatingThreshold (\x y -> x {mrrcRelevantRatingThreshold = y})

rankEvalMetricMeanReciprocalRankIgnoreUnlabeledLens ::
  Lens' RankEvalMeanReciprocalRankOptions (Maybe Bool)
rankEvalMetricMeanReciprocalRankIgnoreUnlabeledLens =
  lens mrrcIgnoreUnlabeled (\x y -> x {mrrcIgnoreUnlabeled = y})

rankEvalMetricDiscountedCumulativeGainNormalizeLens ::
  Lens' RankEvalDiscountedCumulativeGainOptions (Maybe Bool)
rankEvalMetricDiscountedCumulativeGainNormalizeLens =
  lens dcgcNormalize (\x y -> x {dcgcNormalize = y})

rankEvalMetricDiscountedCumulativeGainIgnoreUnlabeledLens ::
  Lens' RankEvalDiscountedCumulativeGainOptions (Maybe Bool)
rankEvalMetricDiscountedCumulativeGainIgnoreUnlabeledLens =
  lens dcgcIgnoreUnlabeled (\x y -> x {dcgcIgnoreUnlabeled = y})

rankEvalMetricExpectedReciprocalRankMaximumRelevanceLens ::
  Lens' RankEvalExpectedReciprocalRankOptions Double
rankEvalMetricExpectedReciprocalRankMaximumRelevanceLens =
  lens errcMaximumRelevance (\x y -> x {errcMaximumRelevance = y})

rankEvalMetricExpectedReciprocalRankKLens ::
  Lens' RankEvalExpectedReciprocalRankOptions (Maybe Natural)
rankEvalMetricExpectedReciprocalRankKLens =
  lens errcK (\x y -> x {errcK = y})

rankEvalMetricExpectedReciprocalRankIgnoreUnlabeledLens ::
  Lens' RankEvalExpectedReciprocalRankOptions (Maybe Bool)
rankEvalMetricExpectedReciprocalRankIgnoreUnlabeledLens =
  lens errcIgnoreUnlabeled (\x y -> x {errcIgnoreUnlabeled = y})

rankEvalMetricPrecisionAtKRelevantRatingThresholdLens ::
  Lens' RankEvalPrecisionAtKOptions (Maybe Double)
rankEvalMetricPrecisionAtKRelevantRatingThresholdLens =
  lens pakcRelevantRatingThreshold (\x y -> x {pakcRelevantRatingThreshold = y})

rankEvalMetricPrecisionAtKIgnoreUnlabeledLens ::
  Lens' RankEvalPrecisionAtKOptions (Maybe Bool)
rankEvalMetricPrecisionAtKIgnoreUnlabeledLens =
  lens pakcIgnoreUnlabeled (\x y -> x {pakcIgnoreUnlabeled = y})

rankEvalResponseMetricScoreLens :: Lens' RankEvalResponse Double
rankEvalResponseMetricScoreLens =
  lens rersMetricScore (\x y -> x {rersMetricScore = y})

rankEvalResponseDetailsLens ::
  Lens' RankEvalResponse (Map Text RankEvalSpecResult)
rankEvalResponseDetailsLens =
  lens rersDetails (\x y -> x {rersDetails = y})

rankEvalResponseFailuresLens :: Lens' RankEvalResponse [Value]
rankEvalResponseFailuresLens =
  lens rersFailures (\x y -> x {rersFailures = y})

rankEvalSpecResultMetricScoreLens :: Lens' RankEvalSpecResult Double
rankEvalSpecResultMetricScoreLens =
  lens rerMetricScore (\x y -> x {rerMetricScore = y})

rankEvalSpecResultUnratedDocsLens ::
  Lens' RankEvalSpecResult [RankEvalUnratedDoc]
rankEvalSpecResultUnratedDocsLens =
  lens rerUnratedDocs (\x y -> x {rerUnratedDocs = y})

rankEvalSpecResultHitsLens ::
  Lens' RankEvalSpecResult [RankEvalHit]
rankEvalSpecResultHitsLens =
  lens rerHits (\x y -> x {rerHits = y})

rankEvalSpecResultMetricDetailsLens ::
  Lens' RankEvalSpecResult (Maybe Object)
rankEvalSpecResultMetricDetailsLens =
  lens rerMetricDetails (\x y -> x {rerMetricDetails = y})

rankEvalUnratedDocIndexLens :: Lens' RankEvalUnratedDoc IndexName
rankEvalUnratedDocIndexLens =
  lens rudIndex (\x y -> x {rudIndex = y})

rankEvalUnratedDocDocIdLens :: Lens' RankEvalUnratedDoc DocId
rankEvalUnratedDocDocIdLens =
  lens rudDocId (\x y -> x {rudDocId = y})

rankEvalHitHitLens :: Lens' RankEvalHit (Hit Value)
rankEvalHitHitLens = lens rhhHit (\x y -> x {rhhHit = y})

rankEvalHitRatingLens :: Lens' RankEvalHit (Maybe Double)
rankEvalHitRatingLens = lens rhhRating (\x y -> x {rhhRating = y})

reoAllowNoIndicesLens :: Lens' RankEvalOptions (Maybe Bool)
reoAllowNoIndicesLens =
  lens reoAllowNoIndices (\x y -> x {reoAllowNoIndices = y})

reoExpandWildcardsLens ::
  Lens' RankEvalOptions (Maybe (NonEmpty ExpandWildcards))
reoExpandWildcardsLens =
  lens reoExpandWildcards (\x y -> x {reoExpandWildcards = y})

reoIgnoreUnavailableLens :: Lens' RankEvalOptions (Maybe Bool)
reoIgnoreUnavailableLens =
  lens reoIgnoreUnavailable (\x y -> x {reoIgnoreUnavailable = y})

reoSearchTypeLens :: Lens' RankEvalOptions (Maybe SearchType)
reoSearchTypeLens =
  lens reoSearchType (\x y -> x {reoSearchType = y})
