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
-- Types for the @POST \/{index}\\/_rank_eval@ and @POST /_rank_eval@
-- endpoints, shared verbatim by Elasticsearch (7.x\/8.x\/9.x) and
-- OpenSearch (1.x\/2.x\/3.x). See
--
--   * <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-rank-eval.html ES _rank_eval docs>
--   * <https://docs.opensearch.org/latest/api-reference/search-apis/rank-eval/ OpenSearch _rank_eval docs>
module Database.Bloodhound.Internal.Versions.Common.Types.RankEval
  ( -- * Request body
    RankEvalRequest (..),
    RankEvalRequestItem (..),
    DocumentRating (..),
    UnratedDoc (..),

    -- * Metric specification
    RankEvalMetric (..),
    MeanReciprocalRankConfig (..),
    PrecisionConfig (..),
    RecallConfig (..),
    ExpectedReciprocalRankConfig (..),
    defaultMeanReciprocalRankConfig,
    defaultPrecisionConfig,
    defaultRecallConfig,
    defaultExpectedReciprocalRankConfig,

    -- * Response
    RankEvalResponse (..),
    RankEvalDetail (..),
    RankEvalHit (..),

    -- * URI parameters
    RankEvalOptions (..),
    defaultRankEvalOptions,
    rankEvalOptionsParams,

    -- * Optics
    rerRequestsLens,
    rerMetricLens,
    rerMaxConcurrentSearchesLens,
    reiIdLens,
    reiRequestLens,
    reiRatingsLens,
    reiTemplateIdLens,
    reiParamsLens,
    reiSummaryFieldsLens,
    reiIgnoreUnlabeledLens,
    drIndexLens,
    drIdLens,
    drRatingLens,
    drPassthroughLens,
    rerResponseScoreLens,
    rerResponseShardsLens,
    rerResponseDetailsLens,
    rerResponseFailuresLens,
    redMetricScoreLens,
    redUnratedDocsLens,
    redHitsLens,
    redMetricDetailsLens,
    rehIndexLens,
    rehIdLens,
    rehScoreLens,
    rehRatingLens,
    mrrcKLens,
    pcKLens,
    pcRelevantRatingThresholdLens,
    pcIgnoreUnlabeledLens,
    rcKLens,
    rcRelevantRatingThresholdLens,
    errecKLens,
    errecMaximumRelevanceLens,
    udIndexLens,
    udIdLens,
    reoSearchTypeLens,
    reoAllowNoIndicesLens,
    reoExpandWildcardsLens,
    reoIgnoreUnavailableLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports
  ( Lens',
    Parser,
    lens,
    omitNulls,
    typeMismatch,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( DocId (..),
    FieldName,
    IndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
  ( ShardResult (..),
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Search
  ( Search,
    SearchType (..),
  )

-- | Top-level request body for @_rank_eval@. Carries the list of
-- 'RankEvalRequestItem's to evaluate, an optional 'RankEvalMetric'
-- (defaults server-side to mean reciprocal rank when 'Nothing'), and
-- an optional @max_concurrent_searches@ cap.
--
-- /Backend note/: Elasticsearch defaults 'rerMetric' to mean
-- reciprocal rank with @k=20@ when it is 'Nothing'. OpenSearch
-- instead rejects the request with @Required [metric]@ — always set
-- 'rerMetric' explicitly if the request may run against an
-- OpenSearch backend.
data RankEvalRequest = RankEvalRequest
  { rerRequests :: [RankEvalRequestItem],
    -- | When 'Nothing', the server applies its default
    -- (mean_reciprocal_rank with @k=20@). When @'Just' m@, the chosen
    -- metric is serialised under its server-recognised key.
    rerMetric :: Maybe RankEvalMetric,
    -- | Maximum number of concurrent sub-requests the coordinator
    -- will fan out. The server default is @1@; raising it trades
    -- throughput for resource pressure. Forwarded as
    -- @max_concurrent_searches@.
    rerMaxConcurrentSearches :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON RankEvalRequest where
  toJSON RankEvalRequest {..} =
    omitNulls $
      catMaybes
        [ Just ("requests" .= rerRequests),
          ("metric" .=) <$> rerMetric,
          ("max_concurrent_searches" .=) <$> rerMaxConcurrentSearches
        ]

-- Note: no 'FromJSON RankEvalRequest' instance. The server does not
-- echo the request back, and 'Search' has no 'FromJSON' instance
-- anyway. Test the encoding by inspecting 'encode' output directly.

rerRequestsLens :: Lens' RankEvalRequest [RankEvalRequestItem]
rerRequestsLens = lens rerRequests (\x y -> x {rerRequests = y})

rerMetricLens :: Lens' RankEvalRequest (Maybe RankEvalMetric)
rerMetricLens = lens rerMetric (\x y -> x {rerMetric = y})

rerMaxConcurrentSearchesLens :: Lens' RankEvalRequest (Maybe Int)
rerMaxConcurrentSearchesLens = lens rerMaxConcurrentSearches (\x y -> x {rerMaxConcurrentSearches = y})

-- | A single ranked-search evaluation item. The server runs the
-- 'reiRequest' 'Search' body, compares the top @k@ returned documents
-- against the 'reiRatings' list, and scores the result with the
-- request-level 'RankEvalMetric'.
data RankEvalRequestItem = RankEvalRequestItem
  { -- | Caller-chosen identifier; surfaces as a key in
    -- 'rerResponseDetails' so each item's score can be correlated
    -- back. Must be unique within a single 'RankEvalRequest'.
    reiId :: Text,
    -- | The search body to evaluate. Treated as a regular
    -- @POST \/{index}\\/_search@ body, so callers can build it with
    -- 'mkSearch' (or any of its helpers) and let the server execute
    -- it as-is. The @size@ of the 'Search' controls how many hits
    -- are scored against the ratings.
    reiRequest :: Search,
    -- | Known relevance judgements: documents in the target index
    -- with a numerical @rating@ (the higher the more relevant).
    -- Metrics interpret the scale differently — see
    -- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-rank-eval.html#rank-eval-metric-spec the metric spec docs>.
    reiRatings :: [DocumentRating],
    -- | Optional stored search template id. When set, 'reiRequest'
    -- is ignored and 'reiParams' is fed to the template instead.
    reiTemplateId :: Maybe Text,
    -- | Parameters to render the template referenced by
    -- 'reiTemplateId'. Ignored unless 'reiTemplateId' is set.
    reiParams :: Maybe Object,
    -- | Optional list of stored fields to include in each hit so the
    -- caller can inspect them in 'redHits'. Renders
    -- @summary_fields@. 'Nothing' is omitted entirely (the server
    -- default is @[]@).
    reiSummaryFields :: Maybe [FieldName],
    -- | Drop documents from this item that have no entry in
    -- 'reiRatings' before computing the metric. Renders
    -- @ignore_unlabeled@. Can also be set on the metric itself (see
    -- e.g. 'pcIgnoreUnlabeled'); the item-level value takes
    -- precedence when both are set.
    reiIgnoreUnlabeled :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON RankEvalRequestItem where
  toJSON RankEvalRequestItem {..} =
    omitNulls $
      catMaybes
        [ Just ("id" .= reiId),
          Just ("request" .= reiRequest),
          Just ("ratings" .= reiRatings),
          ("template_id" .=) <$> reiTemplateId,
          ("params" .=) <$> reiParams,
          ("summary_fields" .=) <$> reiSummaryFields,
          ("ignore_unlabeled" .=) <$> reiIgnoreUnlabeled
        ]

-- Note: no 'FromJSON RankEvalRequestItem' — see 'RankEvalRequest'.

reiIdLens :: Lens' RankEvalRequestItem Text
reiIdLens = lens reiId (\x y -> x {reiId = y})

reiRequestLens :: Lens' RankEvalRequestItem Search
reiRequestLens = lens reiRequest (\x y -> x {reiRequest = y})

reiRatingsLens :: Lens' RankEvalRequestItem [DocumentRating]
reiRatingsLens = lens reiRatings (\x y -> x {reiRatings = y})

reiTemplateIdLens :: Lens' RankEvalRequestItem (Maybe Text)
reiTemplateIdLens = lens reiTemplateId (\x y -> x {reiTemplateId = y})

reiParamsLens :: Lens' RankEvalRequestItem (Maybe Object)
reiParamsLens = lens reiParams (\x y -> x {reiParams = y})

reiSummaryFieldsLens :: Lens' RankEvalRequestItem (Maybe [FieldName])
reiSummaryFieldsLens = lens reiSummaryFields (\x y -> x {reiSummaryFields = y})

reiIgnoreUnlabeledLens :: Lens' RankEvalRequestItem (Maybe Bool)
reiIgnoreUnlabeledLens = lens reiIgnoreUnlabeled (\x y -> x {reiIgnoreUnlabeled = y})

-- | A known relevance judgement for a document. Encoded with the
-- @_index@\/@_id@\/@rating@ keys the server expects; an optional
-- @passthrough@ object is forwarded verbatim and surfaces on the
-- matching 'RankEvalHit' so callers can attach domain-specific
-- metadata (category, query intent, ...).
data DocumentRating = DocumentRating
  { drIndex :: IndexName,
    drId :: DocId,
    -- | Numerical relevance rating. Higher = more relevant; the
    -- server does not enforce a scale, but most metrics interpret
    -- @rating >= 1@ as relevant and @rating = 0@ as irrelevant.
    -- Typed as 'Double' to admit fractional ratings (both ES and OS
    -- accept any non-negative number); the threshold above which a
    -- document counts as "relevant" is governed by the metric (see
    -- e.g. 'pcRelevantRatingThreshold').
    drRating :: Double,
    drPassthrough :: Maybe Object
  }
  deriving stock (Eq, Show)

instance ToJSON DocumentRating where
  toJSON DocumentRating {..} =
    omitNulls $
      catMaybes
        [ Just ("_index" .= drIndex),
          Just ("_id" .= drId),
          Just ("rating" .= drRating),
          ("passthrough" .=) <$> drPassthrough
        ]

instance FromJSON DocumentRating where
  parseJSON = withObject "DocumentRating" $ \o ->
    DocumentRating
      <$> o
        .: "_index"
      <*> o
        .: "_id"
      <*> o
        .: "rating"
      <*> o
        .:? "passthrough"

drIndexLens :: Lens' DocumentRating IndexName
drIndexLens = lens drIndex (\x y -> x {drIndex = y})

drIdLens :: Lens' DocumentRating DocId
drIdLens = lens drId (\x y -> x {drId = y})

drRatingLens :: Lens' DocumentRating Double
drRatingLens = lens drRating (\x y -> x {drRating = y})

drPassthroughLens :: Lens' DocumentRating (Maybe Object)
drPassthroughLens = lens drPassthrough (\x y -> x {drPassthrough = y})

-- | A document returned by the search but absent from the ratings
-- list. Surfaces under 'redUnratedDocs' so callers can identify
-- documents they may want to label.
data UnratedDoc = UnratedDoc
  { udIndex :: IndexName,
    udId :: DocId
  }
  deriving stock (Eq, Show)

instance FromJSON UnratedDoc where
  parseJSON = withObject "UnratedDoc" $ \o ->
    UnratedDoc
      <$> o
        .: "_index"
      <*> o
        .: "_id"

udIndexLens :: Lens' UnratedDoc IndexName
udIndexLens = lens udIndex (\x y -> x {udIndex = y})

udIdLens :: Lens' UnratedDoc DocId
udIdLens = lens udId (\x y -> x {udId = y})

-- | The relevance metric used to score the evaluation. Each
-- constructor is encoded under its server-recognised key —
-- e.g. 'RankEvalPrecision' becomes
-- @{"precision": { ... }}@. When the field is omitted entirely
-- ('rerMetric' = 'Nothing') the server defaults to mean reciprocal
-- rank with @k=20@.
--
-- The 'RankEvalDCG' and 'RankEvalNDCG' constructors take no
-- configuration — both metrics are parameterless on the server side.
data RankEvalMetric
  = RankEvalMeanReciprocalRank MeanReciprocalRankConfig
  | RankEvalPrecision PrecisionConfig
  | RankEvalRecall RecallConfig
  | RankEvalDCG
  | RankEvalNDCG
  | RankEvalExpectedReciprocalRank ExpectedReciprocalRankConfig
  deriving stock (Eq, Show)

instance ToJSON RankEvalMetric where
  toJSON m = object [pair]
    where
      pair = case m of
        RankEvalMeanReciprocalRank cfg -> "mean_reciprocal_rank" .= cfg
        RankEvalPrecision cfg -> "precision" .= cfg
        RankEvalRecall cfg -> "recall" .= cfg
        RankEvalDCG -> "dcg" .= object []
        RankEvalNDCG -> "ndcg" .= object []
        RankEvalExpectedReciprocalRank cfg -> "expected_reciprocal_rank" .= cfg

instance FromJSON RankEvalMetric where
  parseJSON = withObject "RankEvalMetric" $ \o -> do
    -- Exactly one metric key is expected per the ES spec. Pick the
    -- first recognised one; unknown keys are ignored so a server-side
    -- extension does not cause a hard failure (it falls through to an
    -- 'empty' which the caller surfaces as a parse error).
    let tryKey :: Key -> Parser (Maybe RankEvalMetric)
        tryKey k
          | k == "mean_reciprocal_rank" = fmap (fmap RankEvalMeanReciprocalRank) (o .:? k)
          | k == "precision" = fmap (fmap RankEvalPrecision) (o .:? k)
          | k == "recall" = fmap (fmap RankEvalRecall) (o .:? k)
          | k == "dcg" = presentAs RankEvalDCG
          | k == "ndcg" = presentAs RankEvalNDCG
          | k == "expected_reciprocal_rank" = fmap (fmap RankEvalExpectedReciprocalRank) (o .:? k)
          | otherwise = pure Nothing
          where
            -- @dcg@ and @ndcg@ carry no configuration; only key
            -- presence matters. Parse as 'Value' to disambiguate the
            -- 'FromJSON a0' constraint.
            presentAs metric = do
              mv <- (o .:? k) :: Parser (Maybe Value)
              pure $ case mv of
                Just _ -> Just metric
                Nothing -> Nothing
    ms <-
      traverse
        tryKey
        [ "mean_reciprocal_rank",
          "precision",
          "recall",
          "dcg",
          "ndcg",
          "expected_reciprocal_rank"
        ]
    case catMaybes ms of
      (x : _) -> pure x
      [] -> fail "RankEvalMetric: no recognised metric key found"

-- | Configuration for 'RankEvalMeanReciprocalRank'. The server
-- default for a missing 'mrrcK' is @20@.
data MeanReciprocalRankConfig = MeanReciprocalRankConfig
  { mrrcK :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON MeanReciprocalRankConfig where
  toJSON MeanReciprocalRankConfig {..} =
    omitNulls $ catMaybes [("k" .=) <$> mrrcK]

instance FromJSON MeanReciprocalRankConfig where
  parseJSON = withObject "MeanReciprocalRankConfig" $ \o ->
    MeanReciprocalRankConfig <$> o .:? "k"

defaultMeanReciprocalRankConfig :: MeanReciprocalRankConfig
defaultMeanReciprocalRankConfig = MeanReciprocalRankConfig {mrrcK = Nothing}

mrrcKLens :: Lens' MeanReciprocalRankConfig (Maybe Int)
mrrcKLens = lens mrrcK (\x y -> x {mrrcK = y})

-- | Configuration for 'RankEvalPrecision'.
data PrecisionConfig = PrecisionConfig
  { -- | Number of top hits to score. Required server-side; we model
    -- it as 'Maybe' to allow 'defaultPrecisionConfig' to omit it,
    -- but callers should set it before sending.
    pcK :: Maybe Int,
    -- | Rating threshold above which a document is considered
    -- relevant. Defaults to @1@ server-side.
    pcRelevantRatingThreshold :: Maybe Int,
    -- | When @True@, documents without a rating are treated as
    -- irrelevant rather than skipped. Defaults to @false@.
    pcIgnoreUnlabeled :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON PrecisionConfig where
  toJSON PrecisionConfig {..} =
    omitNulls $
      catMaybes
        [ ("k" .=) <$> pcK,
          ("relevant_rating_threshold" .=) <$> pcRelevantRatingThreshold,
          ("ignore_unlabeled" .=) <$> pcIgnoreUnlabeled
        ]

instance FromJSON PrecisionConfig where
  parseJSON = withObject "PrecisionConfig" $ \o ->
    PrecisionConfig
      <$> o
        .:? "k"
      <*> o
        .:? "relevant_rating_threshold"
      <*> o
        .:? "ignore_unlabeled"

defaultPrecisionConfig :: PrecisionConfig
defaultPrecisionConfig =
  PrecisionConfig
    { pcK = Nothing,
      pcRelevantRatingThreshold = Nothing,
      pcIgnoreUnlabeled = Nothing
    }

pcKLens :: Lens' PrecisionConfig (Maybe Int)
pcKLens = lens pcK (\x y -> x {pcK = y})

pcRelevantRatingThresholdLens :: Lens' PrecisionConfig (Maybe Int)
pcRelevantRatingThresholdLens =
  lens pcRelevantRatingThreshold (\x y -> x {pcRelevantRatingThreshold = y})

pcIgnoreUnlabeledLens :: Lens' PrecisionConfig (Maybe Bool)
pcIgnoreUnlabeledLens = lens pcIgnoreUnlabeled (\x y -> x {pcIgnoreUnlabeled = y})

-- | Configuration for 'RankEvalRecall'. Like 'PrecisionConfig' but
-- without @ignore_unlabeled@.
data RecallConfig = RecallConfig
  { rcK :: Maybe Int,
    rcRelevantRatingThreshold :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON RecallConfig where
  toJSON RecallConfig {..} =
    omitNulls $
      catMaybes
        [ ("k" .=) <$> rcK,
          ("relevant_rating_threshold" .=) <$> rcRelevantRatingThreshold
        ]

instance FromJSON RecallConfig where
  parseJSON = withObject "RecallConfig" $ \o ->
    RecallConfig
      <$> o
        .:? "k"
      <*> o
        .:? "relevant_rating_threshold"

defaultRecallConfig :: RecallConfig
defaultRecallConfig =
  RecallConfig {rcK = Nothing, rcRelevantRatingThreshold = Nothing}

rcKLens :: Lens' RecallConfig (Maybe Int)
rcKLens = lens rcK (\x y -> x {rcK = y})

rcRelevantRatingThresholdLens :: Lens' RecallConfig (Maybe Int)
rcRelevantRatingThresholdLens =
  lens rcRelevantRatingThreshold (\x y -> x {rcRelevantRatingThreshold = y})

-- | Configuration for 'RankEvalExpectedReciprocalRank'. Both fields
-- are required server-side; modelled as 'Maybe' so the default record
-- can omit them, callers should set them before sending.
data ExpectedReciprocalRankConfig = ExpectedReciprocalRankConfig
  { -- | Number of top hits to score.
    errecK :: Maybe Int,
    -- | Highest possible relevance rating. Used to interpolate
    -- gain for ranks beyond the rated set.
    errecMaximumRelevance :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON ExpectedReciprocalRankConfig where
  toJSON ExpectedReciprocalRankConfig {..} =
    omitNulls $
      catMaybes
        [ ("k" .=) <$> errecK,
          ("maximum_relevance" .=) <$> errecMaximumRelevance
        ]

instance FromJSON ExpectedReciprocalRankConfig where
  parseJSON = withObject "ExpectedReciprocalRankConfig" $ \o ->
    ExpectedReciprocalRankConfig
      <$> o
        .:? "k"
      <*> o
        .:? "maximum_relevance"

defaultExpectedReciprocalRankConfig :: ExpectedReciprocalRankConfig
defaultExpectedReciprocalRankConfig =
  ExpectedReciprocalRankConfig
    { errecK = Nothing,
      errecMaximumRelevance = Nothing
    }

errecKLens :: Lens' ExpectedReciprocalRankConfig (Maybe Int)
errecKLens = lens errecK (\x y -> x {errecK = y})

errecMaximumRelevanceLens :: Lens' ExpectedReciprocalRankConfig (Maybe Int)
errecMaximumRelevanceLens =
  lens errecMaximumRelevance (\x y -> x {errecMaximumRelevance = y})

-- | Top-level response wrapper. The overall score aggregates the
-- per-request metric scores; 'rerResponseDetails' breaks it down per
-- 'reiId' and 'rerResponseFailures' carries per-item errors.
--
-- /Backend note/: Elasticsearch and OpenSearch disagree on two
-- fields. ES returns the overall score as @rank_eval_score@ and a
-- @_shards@ block; OpenSearch returns @metric_score@ and no
-- @_shards@. The 'FromJSON' instance tolerates both: it tries the ES
-- key first and falls back to the OS key, and treats a missing
-- @_shards@ as @ShardResult 0 0 0 0@ so callers that don't care
-- about shard counts can ignore the backend difference. Per-item
-- 'RankEvalHit' is similarly tolerant — ES sends @_index\/_id\/_score@
-- at the top level of each hit, OS nests them under a @hit@ key, and
-- the parser accepts either.
data RankEvalResponse = RankEvalResponse
  { rerResponseScore :: Double,
    rerResponseShards :: ShardResult,
    rerResponseDetails :: Map Text RankEvalDetail,
    -- | Per-item errors keyed by 'reiId'. Empty on a fully successful
    -- request. Each value is opaque (the server shape is
    -- version-specific); decode it downstream if needed.
    rerResponseFailures :: Map Text Value
  }
  deriving stock (Eq, Show)

instance FromJSON RankEvalResponse where
  parseJSON = withObject "RankEvalResponse" $ \o -> do
    -- ES calls the top-level score @rank_eval_score@; OpenSearch
    -- calls it @metric_score@. Try both before failing. OS may
    -- also encode the score as the JSON string @"NaN"@ when the
    -- metric cannot be computed (e.g. when the only rated request
    -- failed); the @parseScore@ fallback below accepts the literal
    -- and surfaces Haskell's @NaN@ so the caller can inspect
    -- 'rerResponseFailures' for the cause. (The ES branch
    -- type-inferences as @Maybe Double@ from @.:?@, so the
    -- @"NaN"@-tolerance only kicks in on the OS fallback — which
    -- is the only backend observed to emit it.)
    let parseScore v =
          case v of
            Number n -> pure (realToFrac n)
            String "NaN" -> pure (0 / 0)
            other -> typeMismatch "score (Number or \"NaN\")" other
    score <-
      (o .:? "rank_eval_score")
        >>= maybe (o .: "metric_score" >>= parseScore) pure
    -- ES returns a @_shards@ block; OpenSearch does not. Default to
    -- an empty 'ShardResult' when absent so callers that don't need
    -- shard counts can ignore the backend difference.
    shards <- o .:? "_shards" .!= emptyShardResult
    RankEvalResponse score shards
      <$> o
        .:? "details"
        .!= M.empty
      <*> o
        .:? "failures"
        .!= M.empty
    where
      emptyShardResult = ShardResult 0 0 0 0

rerResponseScoreLens :: Lens' RankEvalResponse Double
rerResponseScoreLens = lens rerResponseScore (\x y -> x {rerResponseScore = y})

rerResponseShardsLens :: Lens' RankEvalResponse ShardResult
rerResponseShardsLens =
  lens rerResponseShards (\x y -> x {rerResponseShards = y})

rerResponseDetailsLens :: Lens' RankEvalResponse (Map Text RankEvalDetail)
rerResponseDetailsLens =
  lens rerResponseDetails (\x y -> x {rerResponseDetails = y})

rerResponseFailuresLens :: Lens' RankEvalResponse (Map Text Value)
rerResponseFailuresLens =
  lens rerResponseFailures (\x y -> x {rerResponseFailures = y})

-- | Per-item evaluation breakdown, keyed by 'reiId' in
-- 'rerResponseDetails'.
data RankEvalDetail = RankEvalDetail
  { redMetricScore :: Double,
    -- | Documents the search returned that have no rating. Useful
    -- for finding candidates to label.
    redUnratedDocs :: [UnratedDoc],
    -- | The hits the search returned, each annotated with the
    -- rating used for scoring (or 'Nothing' for an unrated doc).
    redHits :: [RankEvalHit],
    -- | Metric-specific breakdown (e.g. for precision:
    -- @relevant_docs_retrieved@ and @docs_retrieved@). Returned
    -- verbatim — the shape is metric-dependent.
    redMetricDetails :: KeyMap Value
  }
  deriving stock (Eq, Show)

instance FromJSON RankEvalDetail where
  parseJSON = withObject "RankEvalDetail" $ \o ->
    RankEvalDetail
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
        .!= mempty

redMetricScoreLens :: Lens' RankEvalDetail Double
redMetricScoreLens = lens redMetricScore (\x y -> x {redMetricScore = y})

redUnratedDocsLens :: Lens' RankEvalDetail [UnratedDoc]
redUnratedDocsLens = lens redUnratedDocs (\x y -> x {redUnratedDocs = y})

redHitsLens :: Lens' RankEvalDetail [RankEvalHit]
redHitsLens = lens redHits (\x y -> x {redHits = y})

redMetricDetailsLens :: Lens' RankEvalDetail (KeyMap Value)
redMetricDetailsLens = lens redMetricDetails (\x y -> x {redMetricDetails = y})

-- | A single hit within a 'RankEvalDetail'. Carries the document
-- coordinates, the score the search assigned it, and the rating
-- applied during evaluation (or 'Nothing' for an unrated doc —
-- matches 'redUnratedDocs').
data RankEvalHit = RankEvalHit
  { rehIndex :: IndexName,
    rehId :: DocId,
    -- | Search-time score. Mirrors 'SearchResult' scoring semantics
    -- — null\/0 does not imply a lack of match.
    rehScore :: Maybe Double,
    -- | Rating applied during evaluation. 'Nothing' when the hit was
    -- not in the 'reiRatings' list (also surfaces in
    -- 'redUnratedDocs').
    rehRating :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON RankEvalHit where
  parseJSON = withObject "RankEvalHit" $ \o -> do
    -- Elasticsearch flattens @_index\/_id\/_score@ to the top level
    -- of each hit object. OpenSearch nests them under a @hit@ key.
    -- Resolve the inner object once, then read fields off it.
    inner <- maybe (pure o) (withObject "RankEvalHit.hit" pure) =<< o .:? "hit"
    -- @rating@ always lives at the outer level on both backends.
    rating <- o .:? "rating"
    RankEvalHit
      <$> inner
        .: "_index"
      <*> inner
        .: "_id"
      <*> inner
        .:? "_score"
      <*> pure rating

rehIndexLens :: Lens' RankEvalHit IndexName
rehIndexLens = lens rehIndex (\x y -> x {rehIndex = y})

rehIdLens :: Lens' RankEvalHit DocId
rehIdLens = lens rehId (\x y -> x {rehId = y})

rehScoreLens :: Lens' RankEvalHit (Maybe Double)
rehScoreLens = lens rehScore (\x y -> x {rehScore = y})

rehRatingLens :: Lens' RankEvalHit (Maybe Int)
rehRatingLens = lens rehRating (\x y -> x {rehRating = y})

-- | URI parameters accepted by @_rank_eval@ and @/{index}\\/_rank_eval@.
-- Each field maps 1:1 to a query-string parameter of the endpoint
-- (see the
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-rank-eval.html ES docs>
-- and the
-- <https://docs.opensearch.org/latest/api-reference/search-apis/rank-eval/ OpenSearch docs>).
data RankEvalOptions = RankEvalOptions
  { -- | Override the server-default 'SearchType'. The parameter is
    -- omitted when set to 'SearchTypeQueryThenFetch' (the server
    -- default), mirroring 'searchOptionsParams'.
    reoSearchType :: SearchType,
    reoAllowNoIndices :: Maybe Bool,
    reoExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    reoIgnoreUnavailable :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'RankEvalOptions' with every parameter set to its
-- server-default. Produces no query string, so a call made with this
-- value is byte-identical to a parameterless call.
defaultRankEvalOptions :: RankEvalOptions
defaultRankEvalOptions =
  RankEvalOptions
    { reoSearchType = SearchTypeQueryThenFetch,
      reoAllowNoIndices = Nothing,
      reoExpandWildcards = Nothing,
      reoIgnoreUnavailable = Nothing
    }

reoSearchTypeLens :: Lens' RankEvalOptions SearchType
reoSearchTypeLens = lens reoSearchType (\x y -> x {reoSearchType = y})

reoAllowNoIndicesLens :: Lens' RankEvalOptions (Maybe Bool)
reoAllowNoIndicesLens = lens reoAllowNoIndices (\x y -> x {reoAllowNoIndices = y})

reoExpandWildcardsLens :: Lens' RankEvalOptions (Maybe (NonEmpty ExpandWildcards))
reoExpandWildcardsLens =
  lens reoExpandWildcards (\x y -> x {reoExpandWildcards = y})

reoIgnoreUnavailableLens :: Lens' RankEvalOptions (Maybe Bool)
reoIgnoreUnavailableLens =
  lens reoIgnoreUnavailable (\x y -> x {reoIgnoreUnavailable = y})

-- | Render 'RankEvalOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultRankEvalOptions' produces an empty list. The @search_type@
-- parameter is only emitted when it differs from
-- 'SearchTypeQueryThenFetch' (the server default). Order of the
-- returned list is stable but /unspecified/ — callers should treat
-- it as a set; the underlying 'withQueries' is order-insensitive.
rankEvalOptionsParams :: RankEvalOptions -> [(Text, Maybe Text)]
rankEvalOptionsParams RankEvalOptions {..} =
  stParam
    <> catMaybes
      [ boolParam "allow_no_indices" <$> reoAllowNoIndices,
        ("expand_wildcards",) . Just . renderExpandWildcards <$> reoExpandWildcards,
        boolParam "ignore_unavailable" <$> reoIgnoreUnavailable
      ]
  where
    stParam
      | reoSearchType == SearchTypeDfsQueryThenFetch =
          [("search_type", Just "dfs_query_then_fetch")]
      | otherwise = []
    boolParam k b = (k, Just (boolQP b))
    boolQP True = "true"
    boolQP False = "false"
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
