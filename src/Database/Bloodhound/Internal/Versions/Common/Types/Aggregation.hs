{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Aggregation where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as X
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Highlight (HitHighlight)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query
import Database.Bloodhound.Internal.Versions.Common.Types.Sort
import Database.Bloodhound.Internal.Versions.Common.Types.Units

-- | Path to reference another aggregation or metric in pipeline aggregations
newtype BucketsPath = BucketsPath Text
  deriving stock (Eq, Show)
  deriving newtype (ToJSON, FromJSON)

bucketsPathText :: BucketsPath -> Text
bucketsPathText (BucketsPath t) = t

-- | Policy for handling gaps in pipeline aggregation data
data GapPolicy = GapPolicySkip | GapPolicyInsertZeros | GapPolicyKeepValues
  deriving stock (Eq, Show)

gapPolicyToText :: GapPolicy -> Text
gapPolicyToText GapPolicySkip = "skip"
gapPolicyToText GapPolicyInsertZeros = "insert_zeros"
gapPolicyToText GapPolicyKeepValues = "keep_values"

gapPolicyFromText :: Text -> Maybe GapPolicy
gapPolicyFromText "skip" = Just GapPolicySkip
gapPolicyFromText "insert_zeros" = Just GapPolicyInsertZeros
gapPolicyFromText "keep_values" = Just GapPolicyKeepValues
gapPolicyFromText _ = Nothing

instance ToJSON GapPolicy where
  toJSON = toJSON . gapPolicyToText

instance FromJSON GapPolicy where
  parseJSON = withText "GapPolicy" $ \t -> case gapPolicyFromText t of
    Just gp -> pure gp
    Nothing -> fail $ "Invalid GapPolicy: " <> show t

bucketsPathLens :: Lens' BucketsPath Text
bucketsPathLens = lens bucketsPathText (\_ y -> BucketsPath y)

gapPolicyLens :: Lens' GapPolicy GapPolicy
gapPolicyLens = lens id (\_ y -> y)

type Aggregations = M.Map Key Aggregation

-- | Avg bucket aggregation
data AvgBucketAggregation = AvgBucketAggregation
  { avgBucketBucketsPath :: BucketsPath,
    avgBucketGapPolicy :: Maybe GapPolicy,
    avgBucketFormat :: Maybe Text
  }
  deriving stock (Eq, Show)

avgBucketBucketsPathLens :: Lens' AvgBucketAggregation BucketsPath
avgBucketBucketsPathLens = lens avgBucketBucketsPath (\x y -> x {avgBucketBucketsPath = y})

avgBucketGapPolicyLens :: Lens' AvgBucketAggregation (Maybe GapPolicy)
avgBucketGapPolicyLens = lens avgBucketGapPolicy (\x y -> x {avgBucketGapPolicy = y})

avgBucketFormatLens :: Lens' AvgBucketAggregation (Maybe Text)
avgBucketFormatLens = lens avgBucketFormat (\x y -> x {avgBucketFormat = y})

-- | Sum bucket aggregation
data SumBucketAggregation = SumBucketAggregation
  { sumBucketBucketsPath :: BucketsPath,
    sumBucketGapPolicy :: Maybe GapPolicy,
    sumBucketFormat :: Maybe Text
  }
  deriving stock (Eq, Show)

sumBucketBucketsPathLens :: Lens' SumBucketAggregation BucketsPath
sumBucketBucketsPathLens = lens sumBucketBucketsPath (\x y -> x {sumBucketBucketsPath = y})

sumBucketGapPolicyLens :: Lens' SumBucketAggregation (Maybe GapPolicy)
sumBucketGapPolicyLens = lens sumBucketGapPolicy (\x y -> x {sumBucketGapPolicy = y})

sumBucketFormatLens :: Lens' SumBucketAggregation (Maybe Text)
sumBucketFormatLens = lens sumBucketFormat (\x y -> x {sumBucketFormat = y})

-- | Min bucket aggregation
data MinBucketAggregation = MinBucketAggregation
  { minBucketBucketsPath :: BucketsPath,
    minBucketGapPolicy :: Maybe GapPolicy,
    minBucketFormat :: Maybe Text
  }
  deriving stock (Eq, Show)

minBucketBucketsPathLens :: Lens' MinBucketAggregation BucketsPath
minBucketBucketsPathLens = lens minBucketBucketsPath (\x y -> x {minBucketBucketsPath = y})

minBucketGapPolicyLens :: Lens' MinBucketAggregation (Maybe GapPolicy)
minBucketGapPolicyLens = lens minBucketGapPolicy (\x y -> x {minBucketGapPolicy = y})

minBucketFormatLens :: Lens' MinBucketAggregation (Maybe Text)
minBucketFormatLens = lens minBucketFormat (\x y -> x {minBucketFormat = y})

-- | Max bucket aggregation
data MaxBucketAggregation = MaxBucketAggregation
  { maxBucketBucketsPath :: BucketsPath,
    maxBucketGapPolicy :: Maybe GapPolicy,
    maxBucketFormat :: Maybe Text
  }
  deriving stock (Eq, Show)

maxBucketBucketsPathLens :: Lens' MaxBucketAggregation BucketsPath
maxBucketBucketsPathLens = lens maxBucketBucketsPath (\x y -> x {maxBucketBucketsPath = y})

maxBucketGapPolicyLens :: Lens' MaxBucketAggregation (Maybe GapPolicy)
maxBucketGapPolicyLens = lens maxBucketGapPolicy (\x y -> x {maxBucketGapPolicy = y})

maxBucketFormatLens :: Lens' MaxBucketAggregation (Maybe Text)
maxBucketFormatLens = lens maxBucketFormat (\x y -> x {maxBucketFormat = y})

-- | Stats bucket aggregation
data StatsBucketAggregation = StatsBucketAggregation
  { statsBucketBucketsPath :: BucketsPath,
    statsBucketGapPolicy :: Maybe GapPolicy,
    statsBucketFormat :: Maybe Text
  }
  deriving stock (Eq, Show)

statsBucketBucketsPathLens :: Lens' StatsBucketAggregation BucketsPath
statsBucketBucketsPathLens = lens statsBucketBucketsPath (\x y -> x {statsBucketBucketsPath = y})

statsBucketGapPolicyLens :: Lens' StatsBucketAggregation (Maybe GapPolicy)
statsBucketGapPolicyLens = lens statsBucketGapPolicy (\x y -> x {statsBucketGapPolicy = y})

statsBucketFormatLens :: Lens' StatsBucketAggregation (Maybe Text)
statsBucketFormatLens = lens statsBucketFormat (\x y -> x {statsBucketFormat = y})

-- | Derivative aggregation
data DerivativeAggregation = DerivativeAggregation
  { derivativeBucketsPath :: BucketsPath,
    derivativeGapPolicy :: Maybe GapPolicy,
    derivativeFormat :: Maybe Text,
    derivativeUnit :: Maybe Text
  }
  deriving stock (Eq, Show)

derivativeBucketsPathLens :: Lens' DerivativeAggregation BucketsPath
derivativeBucketsPathLens = lens derivativeBucketsPath (\x y -> x {derivativeBucketsPath = y})

derivativeGapPolicyLens :: Lens' DerivativeAggregation (Maybe GapPolicy)
derivativeGapPolicyLens = lens derivativeGapPolicy (\x y -> x {derivativeGapPolicy = y})

derivativeFormatLens :: Lens' DerivativeAggregation (Maybe Text)
derivativeFormatLens = lens derivativeFormat (\x y -> x {derivativeFormat = y})

derivativeUnitLens :: Lens' DerivativeAggregation (Maybe Text)
derivativeUnitLens = lens derivativeUnit (\x y -> x {derivativeUnit = y})

-- | Cumulative sum aggregation
data CumulativeSumAggregation = CumulativeSumAggregation
  { cumulativeSumBucketsPath :: BucketsPath,
    cumulativeSumFormat :: Maybe Text
  }
  deriving stock (Eq, Show)

cumulativeSumBucketsPathLens :: Lens' CumulativeSumAggregation BucketsPath
cumulativeSumBucketsPathLens = lens cumulativeSumBucketsPath (\x y -> x {cumulativeSumBucketsPath = y})

cumulativeSumFormatLens :: Lens' CumulativeSumAggregation (Maybe Text)
cumulativeSumFormatLens = lens cumulativeSumFormat (\x y -> x {cumulativeSumFormat = y})

instance ToJSON AvgBucketAggregation where
  toJSON (AvgBucketAggregation bp gap fmt) =
    omitNulls
      [ "buckets_path" .= bucketsPathText bp,
        "gap_policy" .= gap,
        "format" .= fmt
      ]

instance ToJSON SumBucketAggregation where
  toJSON (SumBucketAggregation bp gap fmt) =
    omitNulls
      [ "buckets_path" .= bucketsPathText bp,
        "gap_policy" .= gap,
        "format" .= fmt
      ]

instance ToJSON MinBucketAggregation where
  toJSON (MinBucketAggregation bp gap fmt) =
    omitNulls
      [ "buckets_path" .= bucketsPathText bp,
        "gap_policy" .= gap,
        "format" .= fmt
      ]

instance ToJSON MaxBucketAggregation where
  toJSON (MaxBucketAggregation bp gap fmt) =
    omitNulls
      [ "buckets_path" .= bucketsPathText bp,
        "gap_policy" .= gap,
        "format" .= fmt
      ]

instance ToJSON StatsBucketAggregation where
  toJSON (StatsBucketAggregation bp gap fmt) =
    omitNulls
      [ "buckets_path" .= bucketsPathText bp,
        "gap_policy" .= gap,
        "format" .= fmt
      ]

instance ToJSON DerivativeAggregation where
  toJSON (DerivativeAggregation bp gap fmt unit) =
    omitNulls
      [ "buckets_path" .= bucketsPathText bp,
        "gap_policy" .= gap,
        "format" .= fmt,
        "unit" .= unit
      ]

instance ToJSON CumulativeSumAggregation where
  toJSON (CumulativeSumAggregation bp fmt) =
    omitNulls
      [ "buckets_path" .= bucketsPathText bp,
        "format" .= fmt
      ]

emptyAggregations :: Aggregations
emptyAggregations = M.empty

mkAggregations :: Key -> Aggregation -> Aggregations
mkAggregations name aggregation = M.insert name aggregation emptyAggregations

data Aggregation
  = TermsAgg TermsAggregation
  | CardinalityAgg CardinalityAggregation
  | DateHistogramAgg DateHistogramAggregation
  | ValueCountAgg ValueCountAggregation
  | FilterAgg FilterAggregation
  | DateRangeAgg DateRangeAggregation
  | MissingAgg MissingAggregation
  | TopHitsAgg TopHitsAggregation
  | StatsAgg StatisticsAggregation
  | SumAgg SumAggregation
  | AvgAgg AvgAggregation
  | MedianAbsoluteDeviationAgg MedianAbsoluteDeviationAggregation
  | CompositeAgg CompositeAggregation
  | MinAgg MinAggregation
  | MaxAgg MaxAggregation
  | HistogramAgg HistogramAggregation
  | RangeAgg RangeAggregation
  | NestedAgg NestedAggregation
  | PercentileAgg PercentileAggregation
  | AvgBucketAgg AvgBucketAggregation
  | SumBucketAgg SumBucketAggregation
  | MinBucketAgg MinBucketAggregation
  | MaxBucketAgg MaxBucketAggregation
  | StatsBucketAgg StatsBucketAggregation
  | DerivativeAgg DerivativeAggregation
  | CumulativeSumAgg CumulativeSumAggregation
  deriving stock (Eq, Show)

aggregationTermsAggPrism :: Prism' Aggregation TermsAggregation
aggregationTermsAggPrism = prism TermsAgg extract
  where
    extract s =
      case s of
        TermsAgg x -> Right x
        _ -> Left s

aggregationCardinalityAggPrism :: Prism' Aggregation CardinalityAggregation
aggregationCardinalityAggPrism = prism CardinalityAgg extract
  where
    extract s =
      case s of
        CardinalityAgg x -> Right x
        _ -> Left s

aggregationDateHistogramAggPrism :: Prism' Aggregation DateHistogramAggregation
aggregationDateHistogramAggPrism = prism DateHistogramAgg extract
  where
    extract s =
      case s of
        DateHistogramAgg x -> Right x
        _ -> Left s

aggregationValueCountAggPrism :: Prism' Aggregation ValueCountAggregation
aggregationValueCountAggPrism = prism ValueCountAgg extract
  where
    extract s =
      case s of
        ValueCountAgg x -> Right x
        _ -> Left s

aggregationFilterAggPrism :: Prism' Aggregation FilterAggregation
aggregationFilterAggPrism = prism FilterAgg extract
  where
    extract s =
      case s of
        FilterAgg x -> Right x
        _ -> Left s

aggregationDateRangeAggPrism :: Prism' Aggregation DateRangeAggregation
aggregationDateRangeAggPrism = prism DateRangeAgg extract
  where
    extract s =
      case s of
        DateRangeAgg x -> Right x
        _ -> Left s

aggregationMissingAggPrism :: Prism' Aggregation MissingAggregation
aggregationMissingAggPrism = prism MissingAgg extract
  where
    extract s =
      case s of
        MissingAgg x -> Right x
        _ -> Left s

aggregationTopHitsAggPrism :: Prism' Aggregation TopHitsAggregation
aggregationTopHitsAggPrism = prism TopHitsAgg extract
  where
    extract s =
      case s of
        TopHitsAgg x -> Right x
        _ -> Left s

aggregationStatsAggPrism :: Prism' Aggregation StatisticsAggregation
aggregationStatsAggPrism = prism StatsAgg extract
  where
    extract s =
      case s of
        StatsAgg x -> Right x
        _ -> Left s

aggregationSumAggPrism :: Prism' Aggregation SumAggregation
aggregationSumAggPrism = prism SumAgg extract
  where
    extract s =
      case s of
        SumAgg x -> Right x
        _ -> Left s

aggregationAvgAggPrism :: Prism' Aggregation AvgAggregation
aggregationAvgAggPrism = prism AvgAgg extract
  where
    extract s =
      case s of
        AvgAgg x -> Right x
        _ -> Left s

aggregationMedianAbsoluteDeviationAggPrism :: Prism' Aggregation MedianAbsoluteDeviationAggregation
aggregationMedianAbsoluteDeviationAggPrism = prism MedianAbsoluteDeviationAgg extract
  where
    extract s =
      case s of
        MedianAbsoluteDeviationAgg x -> Right x
        _ -> Left s

aggregationCompositeAggPrism :: Prism' Aggregation CompositeAggregation
aggregationCompositeAggPrism = prism CompositeAgg extract
  where
    extract s =
      case s of
        CompositeAgg x -> Right x
        _ -> Left s

aggregationMinAggPrism :: Prism' Aggregation MinAggregation
aggregationMinAggPrism = prism MinAgg extract
  where
    extract s =
      case s of
        MinAgg x -> Right x
        _ -> Left s

aggregationMaxAggPrism :: Prism' Aggregation MaxAggregation
aggregationMaxAggPrism = prism MaxAgg extract
  where
    extract s =
      case s of
        MaxAgg x -> Right x
        _ -> Left s

aggregationHistogramAggPrism :: Prism' Aggregation HistogramAggregation
aggregationHistogramAggPrism = prism HistogramAgg extract
  where
    extract s =
      case s of
        HistogramAgg x -> Right x
        _ -> Left s

aggregationRangeAggPrism :: Prism' Aggregation RangeAggregation
aggregationRangeAggPrism = prism RangeAgg extract
  where
    extract s =
      case s of
        RangeAgg x -> Right x
        _ -> Left s

aggregationNestedAggPrism :: Prism' Aggregation NestedAggregation
aggregationNestedAggPrism = prism NestedAgg extract
  where
    extract s =
      case s of
        NestedAgg x -> Right x
        _ -> Left s

aggregationPercentileAggPrism :: Prism' Aggregation PercentileAggregation
aggregationPercentileAggPrism = prism PercentileAgg extract
  where
    extract s =
      case s of
        PercentileAgg x -> Right x
        _ -> Left s

instance ToJSON Aggregation where
  toJSON (TermsAgg (TermsAggregation term include exclude order minDocCount size shardSize collectMode executionHint termAggs)) =
    omitNulls
      [ "terms"
          .= omitNulls
            [ mkTarget term,
              "include" .= include,
              "exclude" .= exclude,
              "order" .= order,
              "min_doc_count" .= minDocCount,
              "size" .= size,
              "shard_size" .= shardSize,
              "collect_mode" .= collectMode,
              "execution_hint" .= executionHint
            ],
        "aggs" .= termAggs
      ]
    where
      mkTarget x = case x of
        TermsAggregationTargetField fn -> "field" .= fn
        TermsAggregationTargetScript scr -> "script" .= scr
  toJSON (CardinalityAgg (CardinalityAggregation field precisionThreshold missing)) =
    object
      [ "cardinality"
          .= omitNulls
            [ "field" .= field,
              "precision_threshold" .= precisionThreshold,
              "missing" .= missing
            ]
      ]
  toJSON
    ( DateHistogramAgg
        ( DateHistogramAggregation
            field
            interval
            format
            preZone
            postZone
            preOffset
            postOffset
            dateHistoAggs
            calendarInterval
            fixedInterval
            timeZone
            offset
            keyed
            missing
            minDocCount
            extendedBounds
          )
      ) =
      omitNulls
        [ "date_histogram"
            .= omitNulls
              [ "field" .= field,
                "interval" .= interval,
                "format" .= format,
                "pre_zone" .= preZone,
                "post_zone" .= postZone,
                "pre_offset" .= preOffset,
                "post_offset" .= postOffset,
                "calendar_interval" .= calendarInterval,
                "fixed_interval" .= fixedInterval,
                "time_zone" .= timeZone,
                "offset" .= offset,
                "keyed" .= keyed,
                "missing" .= missing,
                "min_doc_count" .= minDocCount,
                "extended_bounds" .= extendedBounds
              ],
          "aggs" .= dateHistoAggs
        ]
  toJSON (ValueCountAgg a) = object ["value_count" .= v]
    where
      v = case a of
        (FieldValueCount (FieldName n)) ->
          object ["field" .= n]
        (ScriptValueCount s) ->
          object ["script" .= s]
  toJSON (FilterAgg (FilterAggregation filt ags)) =
    omitNulls
      [ "filter" .= filt,
        "aggs" .= ags
      ]
  toJSON (DateRangeAgg a) =
    object
      [ "date_range" .= a
      ]
  toJSON (MissingAgg (MissingAggregation {..})) =
    object ["missing" .= object ["field" .= maField]]
  toJSON (TopHitsAgg (TopHitsAggregation mfrom msize msort)) =
    omitNulls
      [ "top_hits"
          .= omitNulls
            [ "size" .= msize,
              "from" .= mfrom,
              "sort" .= msort
            ]
      ]
  toJSON (StatsAgg (StatisticsAggregation typ field)) =
    object [stType .= omitNulls ["field" .= field]]
    where
      stType
        | typ == Basic = "stats"
        | otherwise = "extended_stats"
  toJSON (SumAgg (SumAggregation (FieldName n))) =
    omitNulls ["sum" .= omitNulls ["field" .= n]]
  toJSON (AvgAgg (AvgAggregation (FieldName n) m)) =
    omitNulls ["avg" .= omitNulls ["field" .= n], "missing" .= m]
  toJSON (MedianAbsoluteDeviationAgg (MedianAbsoluteDeviationAggregation (FieldName n) m)) =
    omitNulls ["median_absolute_deviation" .= omitNulls ["field" .= n], "missing" .= m]
  toJSON (CompositeAgg agg) =
    object ["composite" .= agg]
  toJSON (MinAgg (MinAggregation field missing)) =
    omitNulls
      [ "min"
          .= omitNulls
            [ "field" .= field,
              "missing" .= missing
            ]
      ]
  toJSON (MaxAgg (MaxAggregation field missing)) =
    omitNulls
      [ "max"
          .= omitNulls
            [ "field" .= field,
              "missing" .= missing
            ]
      ]
  toJSON (HistogramAgg (HistogramAggregation field interval missing minDocCount extendedBounds hardBounds offset keyed aggs)) =
    omitNulls
      [ "histogram"
          .= omitNulls
            [ "field" .= field,
              "interval" .= interval,
              "missing" .= missing,
              "min_doc_count" .= minDocCount,
              "extended_bounds" .= extendedBounds,
              "hard_bounds" .= hardBounds,
              "offset" .= offset,
              "keyed" .= keyed
            ],
        "aggs" .= aggs
      ]
  toJSON (RangeAgg a) =
    object
      [ "range" .= a
      ]
  toJSON (NestedAgg (NestedAggregation path aggs)) =
    omitNulls
      [ "nested"
          .= omitNulls
            [ "path" .= path
            ],
        "aggs" .= aggs
      ]
  toJSON (PercentileAgg (PercentileAggregation field percents tdigest hdr missing keyed aggs)) =
    omitNulls
      [ "percentiles"
          .= omitNulls
            [ "field" .= field,
              "percents" .= percents,
              "tdigest" .= tdigest,
              "hdr" .= hdr,
              "missing" .= missing,
              "keyed" .= keyed
            ],
        "aggs" .= aggs
      ]
  toJSON (AvgBucketAgg a) = object ["avg_bucket" .= a]
  toJSON (SumBucketAgg a) = object ["sum_bucket" .= a]
  toJSON (MinBucketAgg a) = object ["min_bucket" .= a]
  toJSON (MaxBucketAgg a) = object ["max_bucket" .= a]
  toJSON (StatsBucketAgg a) = object ["stats_bucket" .= a]
  toJSON (DerivativeAgg a) = object ["derivative" .= a]
  toJSON (CumulativeSumAgg a) = object ["cumulative_sum" .= a]

data TopHitsAggregation = TopHitsAggregation
  { taFrom :: Maybe From,
    taSize :: Maybe Size,
    taSort :: Maybe Sort
  }
  deriving stock (Eq, Show)

topHitsAggregationFromLens :: Lens' TopHitsAggregation (Maybe From)
topHitsAggregationFromLens = lens taFrom (\x y -> x {taFrom = y})

topHitsAggregationSizeLens :: Lens' TopHitsAggregation (Maybe Size)
topHitsAggregationSizeLens = lens taSize (\x y -> x {taSize = y})

topHitsAggregationSortLens :: Lens' TopHitsAggregation (Maybe Sort)
topHitsAggregationSortLens = lens taSort (\x y -> x {taSort = y})

newtype MissingAggregation = MissingAggregation
  { maField :: Text
  }
  deriving stock (Eq, Show)

missingAggregationFieldLens :: Lens' MissingAggregation Text
missingAggregationFieldLens = lens maField (\x y -> x {maField = y})

data TermsAggregation = TermsAggregation
  { term :: TermsAggregationTarget,
    termInclude :: Maybe TermInclusion,
    termExclude :: Maybe TermInclusion,
    termOrder :: Maybe TermOrder,
    termMinDocCount :: Maybe Int,
    termSize :: Maybe Int,
    termShardSize :: Maybe Int,
    termCollectMode :: Maybe CollectionMode,
    termExecutionHint :: Maybe ExecutionHint,
    termAggs :: Maybe Aggregations
  }
  deriving stock (Eq, Show)

termAggregationTermLens :: Lens' TermsAggregation TermsAggregationTarget
termAggregationTermLens = lens term (\x y -> x {term = y})

termAggregationIncludeLens :: Lens' TermsAggregation (Maybe TermInclusion)
termAggregationIncludeLens = lens termInclude (\x y -> x {termInclude = y})

termAggregationExcludeLens :: Lens' TermsAggregation (Maybe TermInclusion)
termAggregationExcludeLens = lens termExclude (\x y -> x {termExclude = y})

termAggregationOrderLens :: Lens' TermsAggregation (Maybe TermOrder)
termAggregationOrderLens = lens termOrder (\x y -> x {termOrder = y})

termAggregationMinDocCountLens :: Lens' TermsAggregation (Maybe Int)
termAggregationMinDocCountLens = lens termMinDocCount (\x y -> x {termMinDocCount = y})

termAggregationSizeLens :: Lens' TermsAggregation (Maybe Int)
termAggregationSizeLens = lens termSize (\x y -> x {termSize = y})

termAggregationShardSizeLens :: Lens' TermsAggregation (Maybe Int)
termAggregationShardSizeLens = lens termShardSize (\x y -> x {termShardSize = y})

termAggregationCollectModeLens :: Lens' TermsAggregation (Maybe CollectionMode)
termAggregationCollectModeLens = lens termCollectMode (\x y -> x {termCollectMode = y})

termAggregationExecutionHintLens :: Lens' TermsAggregation (Maybe ExecutionHint)
termAggregationExecutionHintLens = lens termExecutionHint (\x y -> x {termExecutionHint = y})

termAggregationAggsLens :: Lens' TermsAggregation (Maybe Aggregations)
termAggregationAggsLens = lens termAggs (\x y -> x {termAggs = y})

data TermsAggregationTarget
  = TermsAggregationTargetField FieldName
  | TermsAggregationTargetScript Text
  deriving stock (Eq, Show)

termsAggregationTargetTermsAggregationTargetFieldPrism :: Prism' TermsAggregationTarget FieldName
termsAggregationTargetTermsAggregationTargetFieldPrism = prism TermsAggregationTargetField extract
  where
    extract s =
      case s of
        TermsAggregationTargetField x -> Right x
        _ -> Left s

termsAggregationTargetTermsAggregationTargetScriptPrism :: Prism' TermsAggregationTarget Text
termsAggregationTargetTermsAggregationTargetScriptPrism = prism TermsAggregationTargetScript extract
  where
    extract s =
      case s of
        TermsAggregationTargetScript x -> Right x
        _ -> Left s

data CardinalityAggregation = CardinalityAggregation
  { cardinalityField :: FieldName,
    cardinalityPrecisionThreshold :: Maybe PrecisionThreshold,
    cardinalityMissing :: Maybe OnMissingValue
  }
  deriving stock (Eq, Show)

cardinalityAggregationFieldLens :: Lens' CardinalityAggregation FieldName
cardinalityAggregationFieldLens = lens cardinalityField (\x y -> x {cardinalityField = y})

cardinalityAggregationPrecisionThresholdLens :: Lens' CardinalityAggregation (Maybe PrecisionThreshold)
cardinalityAggregationPrecisionThresholdLens = lens cardinalityPrecisionThreshold (\x y -> x {cardinalityPrecisionThreshold = y})

cardinalityAggregationMissingLens :: Lens' CardinalityAggregation (Maybe OnMissingValue)
cardinalityAggregationMissingLens = lens cardinalityMissing (\x y -> x {cardinalityMissing = y})

data DateHistogramAggregation = DateHistogramAggregation
  { dateField :: FieldName,
    dateInterval :: Maybe Interval,
    dateFormat :: Maybe Text,
    -- pre and post deprecated in 1.5
    datePreZone :: Maybe Text,
    datePostZone :: Maybe Text,
    datePreOffset :: Maybe Text,
    datePostOffset :: Maybe Text,
    dateAggs :: Maybe Aggregations,
    dateCalendarInterval :: Maybe Interval,
    dateFixedInterval :: Maybe FixedInterval,
    dateTimeZone :: Maybe TimeZoneOffset,
    dateOffset :: Maybe TimeOffset,
    dateKeyed :: Maybe Keyed,
    dateMissing :: Maybe OnMissingValue,
    dateMinDocCount :: Maybe Int,
    dateExtendedBounds :: Maybe ExtendedBounds
  }
  deriving stock (Eq, Show)

dateHistogramAggregationFieldLens :: Lens' DateHistogramAggregation FieldName
dateHistogramAggregationFieldLens = lens dateField (\x y -> x {dateField = y})

dateHistogramAggregationIntervalLens :: Lens' DateHistogramAggregation (Maybe Interval)
dateHistogramAggregationIntervalLens = lens dateInterval (\x y -> x {dateInterval = y})

dateHistogramAggregationFormatLens :: Lens' DateHistogramAggregation (Maybe Text)
dateHistogramAggregationFormatLens = lens dateFormat (\x y -> x {dateFormat = y})

dateHistogramAggregationPreZoneLens :: Lens' DateHistogramAggregation (Maybe Text)
dateHistogramAggregationPreZoneLens = lens datePreZone (\x y -> x {datePreZone = y})

dateHistogramAggregationPostZoneLens :: Lens' DateHistogramAggregation (Maybe Text)
dateHistogramAggregationPostZoneLens = lens datePostZone (\x y -> x {datePostZone = y})

dateHistogramAggregationPreOffsetLens :: Lens' DateHistogramAggregation (Maybe Text)
dateHistogramAggregationPreOffsetLens = lens datePreOffset (\x y -> x {datePreOffset = y})

dateHistogramAggregationPostOffsetLens :: Lens' DateHistogramAggregation (Maybe Text)
dateHistogramAggregationPostOffsetLens = lens datePostOffset (\x y -> x {datePostOffset = y})

dateHistogramAggregationAggsLens :: Lens' DateHistogramAggregation (Maybe Aggregations)
dateHistogramAggregationAggsLens = lens dateAggs (\x y -> x {dateAggs = y})

dateHistogramAggregationCalendarIntervalLens :: Lens' DateHistogramAggregation (Maybe Interval)
dateHistogramAggregationCalendarIntervalLens = lens dateCalendarInterval (\x y -> x {dateCalendarInterval = y})

dateHistogramAggregationFixedIntervalLens :: Lens' DateHistogramAggregation (Maybe FixedInterval)
dateHistogramAggregationFixedIntervalLens = lens dateFixedInterval (\x y -> x {dateFixedInterval = y})

dateHistogramAggregationTimeZoneLens :: Lens' DateHistogramAggregation (Maybe TimeZoneOffset)
dateHistogramAggregationTimeZoneLens = lens dateTimeZone (\x y -> x {dateTimeZone = y})

dateHistogramAggregationOffsetLens :: Lens' DateHistogramAggregation (Maybe TimeOffset)
dateHistogramAggregationOffsetLens = lens dateOffset (\x y -> x {dateOffset = y})

dateHistogramAggregationKeyedLens :: Lens' DateHistogramAggregation (Maybe Keyed)
dateHistogramAggregationKeyedLens = lens dateKeyed (\x y -> x {dateKeyed = y})

dateHistogramAggregationMissingLens :: Lens' DateHistogramAggregation (Maybe OnMissingValue)
dateHistogramAggregationMissingLens = lens dateMissing (\x y -> x {dateMissing = y})

dateHistogramAggregationMinDocCountLens :: Lens' DateHistogramAggregation (Maybe Int)
dateHistogramAggregationMinDocCountLens = lens dateMinDocCount (\x y -> x {dateMinDocCount = y})

dateHistogramAggregationExtendedBoundsLens :: Lens' DateHistogramAggregation (Maybe ExtendedBounds)
dateHistogramAggregationExtendedBoundsLens = lens dateExtendedBounds (\x y -> x {dateExtendedBounds = y})

data DateRangeAggregation = DateRangeAggregation
  { draField :: FieldName,
    draFormat :: Maybe Text,
    draRanges :: NonEmpty DateRangeAggRange
  }
  deriving stock (Eq, Show)

instance ToJSON DateRangeAggregation where
  toJSON DateRangeAggregation {..} =
    omitNulls
      [ "field" .= draField,
        "format" .= draFormat,
        "ranges" .= toList draRanges
      ]

dateRangeAggregationFieldLens :: Lens' DateRangeAggregation FieldName
dateRangeAggregationFieldLens = lens draField (\x y -> x {draField = y})

dateRangeAggregationFormatLens :: Lens' DateRangeAggregation (Maybe Text)
dateRangeAggregationFormatLens = lens draFormat (\x y -> x {draFormat = y})

dateRangeAggregationRangesLens :: Lens' DateRangeAggregation (NonEmpty DateRangeAggRange)
dateRangeAggregationRangesLens = lens draRanges (\x y -> x {draRanges = y})

data DateRangeAggRange
  = DateRangeFrom DateMathExpr
  | DateRangeTo DateMathExpr
  | DateRangeFromAndTo DateMathExpr DateMathExpr
  deriving stock (Eq, Show)

dateRangeAggRangeDateRangeFromPrism :: Prism' DateRangeAggRange DateMathExpr
dateRangeAggRangeDateRangeFromPrism = prism DateRangeFrom extract
  where
    extract s =
      case s of
        DateRangeFrom x -> Right x
        _ -> Left s

dateRangeAggRangeDateRangeToPrism :: Prism' DateRangeAggRange DateMathExpr
dateRangeAggRangeDateRangeToPrism = prism DateRangeTo extract
  where
    extract s =
      case s of
        DateRangeTo x -> Right x
        _ -> Left s

dateRangeAggRangeDateRangeFromAndToPrism :: Prism' DateRangeAggRange (DateMathExpr, DateMathExpr)
dateRangeAggRangeDateRangeFromAndToPrism = prism (uncurry DateRangeFromAndTo) extract
  where
    extract s =
      case s of
        DateRangeFromAndTo x y -> Right (x, y)
        _ -> Left s

instance ToJSON DateRangeAggRange where
  toJSON (DateRangeFrom e) = object ["from" .= e]
  toJSON (DateRangeTo e) = object ["to" .= e]
  toJSON (DateRangeFromAndTo f t) = object ["from" .= f, "to" .= t]

-- | See <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-aggregations-metrics-valuecount-aggregation.html> for more information.
data ValueCountAggregation
  = FieldValueCount FieldName
  | ScriptValueCount Script
  deriving stock (Eq, Show)

-- | Single-bucket filter aggregations. See <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-aggregations-bucket-filter-aggregation.html#search-aggregations-bucket-filter-aggregation> for more information.
data FilterAggregation = FilterAggregation
  { faFilter :: Filter,
    faAggs :: Maybe Aggregations
  }
  deriving stock (Eq, Show)

filterAggregationFilterLens :: Lens' FilterAggregation Filter
filterAggregationFilterLens = lens faFilter (\x y -> x {faFilter = y})

filterAggregationAggsLens :: Lens' FilterAggregation (Maybe Aggregations)
filterAggregationAggsLens = lens faAggs (\x y -> x {faAggs = y})

data StatisticsAggregation = StatisticsAggregation
  { statsType :: StatsType,
    statsField :: FieldName
  }
  deriving stock (Eq, Show)

statisticsAggregationTypeLens :: Lens' StatisticsAggregation StatsType
statisticsAggregationTypeLens = lens statsType (\x y -> x {statsType = y})

statisticsAggregationFieldLens :: Lens' StatisticsAggregation FieldName
statisticsAggregationFieldLens = lens statsField (\x y -> x {statsField = y})

data StatsType
  = Basic
  | Extended
  deriving stock (Eq, Show)

newtype SumAggregation = SumAggregation {sumAggregationField :: FieldName}
  deriving stock (Eq, Show)

data AvgAggregation = AvgAggregation
  { avgAggregationField :: FieldName,
    avgAggregationMissing :: Maybe Missing
  }
  deriving stock (Eq, Show)

avgAggregationFieldLens :: Lens' AvgAggregation FieldName
avgAggregationFieldLens = lens avgAggregationField (\x y -> x {avgAggregationField = y})

avgAggregationMissingLens :: Lens' AvgAggregation (Maybe Missing)
avgAggregationMissingLens = lens avgAggregationMissing (\x y -> x {avgAggregationMissing = y})

data MedianAbsoluteDeviationAggregation = MedianAbsoluteDeviationAggregation
  { medianAbsoluteDeviationAggregationField :: FieldName,
    medianAbsoluteDeviationAggregationMissing :: Maybe Missing
  }
  deriving stock (Eq, Show)

medianAbsoluteDeviationAggregationFieldLens :: Lens' MedianAbsoluteDeviationAggregation FieldName
medianAbsoluteDeviationAggregationFieldLens = lens medianAbsoluteDeviationAggregationField (\x y -> x {medianAbsoluteDeviationAggregationField = y})

medianAbsoluteDeviationAggregationMissingLens :: Lens' MedianAbsoluteDeviationAggregation (Maybe Missing)
medianAbsoluteDeviationAggregationMissingLens = lens medianAbsoluteDeviationAggregationMissing (\x y -> x {medianAbsoluteDeviationAggregationMissing = y})

mkTermsAggregation :: FieldName -> TermsAggregation
mkTermsAggregation t =
  TermsAggregation
    (TermsAggregationTargetField t)
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing

mkTermsScriptAggregation :: Text -> TermsAggregation
mkTermsScriptAggregation t = TermsAggregation (TermsAggregationTargetScript t) Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

mkDateHistogram :: FieldName -> DateHistogramAggregation
mkDateHistogram t = DateHistogramAggregation t Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

mkCardinalityAggregation :: FieldName -> CardinalityAggregation
mkCardinalityAggregation t = CardinalityAggregation t Nothing Nothing

mkStatsAggregation :: FieldName -> StatisticsAggregation
mkStatsAggregation = StatisticsAggregation Basic

mkExtendedStatsAggregation :: FieldName -> StatisticsAggregation
mkExtendedStatsAggregation = StatisticsAggregation Extended

mkSumAggregation :: FieldName -> SumAggregation
mkSumAggregation (FieldName n) = SumAggregation (FieldName n)

mkAvgAggregation :: FieldName -> AvgAggregation
mkAvgAggregation (FieldName n) = AvgAggregation (FieldName n) Nothing

mkAvgBucketAggregation :: BucketsPath -> AvgBucketAggregation
mkAvgBucketAggregation bp = AvgBucketAggregation bp Nothing Nothing

mkSumBucketAggregation :: BucketsPath -> SumBucketAggregation
mkSumBucketAggregation bp = SumBucketAggregation bp Nothing Nothing

mkMinBucketAggregation :: BucketsPath -> MinBucketAggregation
mkMinBucketAggregation bp = MinBucketAggregation bp Nothing Nothing

mkMaxBucketAggregation :: BucketsPath -> MaxBucketAggregation
mkMaxBucketAggregation bp = MaxBucketAggregation bp Nothing Nothing

mkStatsBucketAggregation :: BucketsPath -> StatsBucketAggregation
mkStatsBucketAggregation bp = StatsBucketAggregation bp Nothing Nothing

mkDerivativeAggregation :: BucketsPath -> DerivativeAggregation
mkDerivativeAggregation bp = DerivativeAggregation bp Nothing Nothing Nothing

mkCumulativeSumAggregation :: BucketsPath -> CumulativeSumAggregation
mkCumulativeSumAggregation bp = CumulativeSumAggregation bp Nothing

data CompositeAggregationSourceAggregation
  = CompositeTermsAgg TermsAggregation
  | CompositeDateHistogramAgg DateHistogramAggregation
  deriving stock (Eq, Show)

compositeAggregationSourceAggregationCompositeTermsAggPrism :: Prism' CompositeAggregationSourceAggregation TermsAggregation
compositeAggregationSourceAggregationCompositeTermsAggPrism = prism CompositeTermsAgg extract
  where
    extract s =
      case s of
        CompositeTermsAgg x -> Right x
        _ -> Left s

compositeAggregationSourceAggregationCompositeDateHistogramAggPrism :: Prism' CompositeAggregationSourceAggregation DateHistogramAggregation
compositeAggregationSourceAggregationCompositeDateHistogramAggPrism = prism CompositeDateHistogramAgg extract
  where
    extract s =
      case s of
        CompositeDateHistogramAgg x -> Right x
        _ -> Left s

instance ToJSON CompositeAggregationSourceAggregation where
  toJSON x =
    toJSON $
      case x of
        CompositeTermsAgg agg -> TermsAgg agg
        CompositeDateHistogramAgg agg -> DateHistogramAgg agg

data CompositeAggregationSource = CompositeAggregationSource
  { compositeAggregationSourceKey :: Key,
    compositeAggregationSourceAggregation :: CompositeAggregationSourceAggregation
  }
  deriving stock (Eq, Show)

compositeAggregationSourceKeyLens :: Lens' CompositeAggregationSource Key
compositeAggregationSourceKeyLens = lens compositeAggregationSourceKey (\x y -> x {compositeAggregationSourceKey = y})

compositeAggregationSourceAggregationLens :: Lens' CompositeAggregationSource CompositeAggregationSourceAggregation
compositeAggregationSourceAggregationLens = lens compositeAggregationSourceAggregation (\x y -> x {compositeAggregationSourceAggregation = y})

instance ToJSON CompositeAggregationSource where
  toJSON (CompositeAggregationSource k agg) =
    object [k .= agg]

data CompositeAggregation = CompositeAggregation
  { compositeAggregationSize :: Maybe Int,
    compositeAggregationSources :: [CompositeAggregationSource],
    compositeAggregationAfter :: Maybe Value
  }
  deriving stock (Eq, Show)

compositeAggregationSizeLens :: Lens' CompositeAggregation (Maybe Int)
compositeAggregationSizeLens = lens compositeAggregationSize (\x y -> x {compositeAggregationSize = y})

compositeAggregationSourcesLens :: Lens' CompositeAggregation [CompositeAggregationSource]
compositeAggregationSourcesLens = lens compositeAggregationSources (\x y -> x {compositeAggregationSources = y})

compositeAggregationAfterLens :: Lens' CompositeAggregation (Maybe Value)
compositeAggregationAfterLens = lens compositeAggregationAfter (\x y -> x {compositeAggregationAfter = y})

instance ToJSON CompositeAggregation where
  toJSON (CompositeAggregation size sources after) =
    omitNulls
      [ "size" .= size,
        "sources" .= sources,
        "after" .= after
      ]

mkCompositeAggregation :: [CompositeAggregationSource] -> CompositeAggregation
mkCompositeAggregation sources = CompositeAggregation Nothing sources Nothing

-- | Create a MinAggregation with default values
mkMinAggregation :: FieldName -> MinAggregation
mkMinAggregation field = MinAggregation field Nothing

-- | Create a MaxAggregation with default values
mkMaxAggregation :: FieldName -> MaxAggregation
mkMaxAggregation field = MaxAggregation field Nothing

-- | Create a HistogramAggregation with required field and interval
mkHistogramAggregation :: FieldName -> Double -> HistogramAggregation
mkHistogramAggregation field interval = HistogramAggregation field interval Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | Create a RangeAggregation with required field and ranges
mkRangeAggregation :: FieldName -> NonEmpty RangeAggregationRange -> RangeAggregation
mkRangeAggregation field ranges = RangeAggregation field Nothing Nothing ranges Nothing

-- | Create a NestedAggregation with required path
mkNestedAggregation :: FieldName -> NestedAggregation
mkNestedAggregation path = NestedAggregation path Nothing

-- | Create a PercentileAggregation with default values
mkPercentileAggregation :: FieldName -> PercentileAggregation
mkPercentileAggregation field = PercentileAggregation field Nothing Nothing Nothing Nothing Nothing Nothing

-- | Create a RangeAggregationRange from a single value (RangeFrom)
mkRangeAggregationRangeFrom :: Double -> RangeAggregationRange
mkRangeAggregationRangeFrom = RangeFrom

-- | Create a RangeAggregationRange from a single value (RangeTo)
mkRangeAggregationRangeTo :: Double -> RangeAggregationRange
mkRangeAggregationRangeTo = RangeTo

-- | Create a RangeAggregationRange with both from and to values
mkRangeAggregationRangeFromTo :: Double -> Double -> RangeAggregationRange
mkRangeAggregationRangeFromTo = RangeFromTo

-- | Create a HistogramExtendedBounds with min value
mkHistogramExtendedBoundsMin :: Double -> HistogramExtendedBounds
mkHistogramExtendedBoundsMin = HistogramExtendedBoundsMin

-- | Create a HistogramExtendedBounds with max value
mkHistogramExtendedBoundsMax :: Double -> HistogramExtendedBounds
mkHistogramExtendedBoundsMax = HistogramExtendedBoundsMax

-- | Create a HistogramHardBounds with min value
mkHistogramHardBoundsMin :: Double -> HistogramHardBounds
mkHistogramHardBoundsMin = HistogramHardBoundsMin

-- | Create a HistogramHardBounds with max value
mkHistogramHardBoundsMax :: Double -> HistogramHardBounds
mkHistogramHardBoundsMax = HistogramHardBoundsMax

-- | Single-value metrics aggregation that returns the minimum value. See <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-aggregations-metrics-min-aggregation.html>
data MinAggregation = MinAggregation
  { minAggregationField :: FieldName,
    minAggregationMissing :: Maybe Missing
  }
  deriving stock (Eq, Show)

minAggregationFieldLens :: Lens' MinAggregation FieldName
minAggregationFieldLens = lens minAggregationField (\x y -> x {minAggregationField = y})

minAggregationMissingLens :: Lens' MinAggregation (Maybe Missing)
minAggregationMissingLens = lens minAggregationMissing (\x y -> x {minAggregationMissing = y})

-- | Single-value metrics aggregation that returns the maximum value. See <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-aggregations-metrics-max-aggregation.html>
data MaxAggregation = MaxAggregation
  { maxAggregationField :: FieldName,
    maxAggregationMissing :: Maybe Missing
  }
  deriving stock (Eq, Show)

maxAggregationFieldLens :: Lens' MaxAggregation FieldName
maxAggregationFieldLens = lens maxAggregationField (\x y -> x {maxAggregationField = y})

maxAggregationMissingLens :: Lens' MaxAggregation (Maybe Missing)
maxAggregationMissingLens = lens maxAggregationMissing (\x y -> x {maxAggregationMissing = y})

-- | Multi-bucket values source based aggregation for numeric values. See <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-aggregations-bucket-histogram-aggregation.html>
data HistogramAggregation = HistogramAggregation
  { histogramField :: FieldName,
    histogramInterval :: Double,
    histogramMissing :: Maybe Missing,
    histogramMinDocCount :: Maybe Int,
    histogramExtendedBounds :: Maybe HistogramExtendedBounds,
    histogramHardBounds :: Maybe HistogramHardBounds,
    histogramOffset :: Maybe Double,
    histogramKeyed :: Maybe Keyed,
    histogramAggs :: Maybe Aggregations
  }
  deriving stock (Eq, Show)

histogramFieldLens :: Lens' HistogramAggregation FieldName
histogramFieldLens = lens histogramField (\x y -> x {histogramField = y})

histogramIntervalLens :: Lens' HistogramAggregation Double
histogramIntervalLens = lens histogramInterval (\x y -> x {histogramInterval = y})

histogramMissingLens :: Lens' HistogramAggregation (Maybe Missing)
histogramMissingLens = lens histogramMissing (\x y -> x {histogramMissing = y})

histogramMinDocCountLens :: Lens' HistogramAggregation (Maybe Int)
histogramMinDocCountLens = lens histogramMinDocCount (\x y -> x {histogramMinDocCount = y})

histogramExtendedBoundsLens :: Lens' HistogramAggregation (Maybe HistogramExtendedBounds)
histogramExtendedBoundsLens = lens histogramExtendedBounds (\x y -> x {histogramExtendedBounds = y})

histogramHardBoundsLens :: Lens' HistogramAggregation (Maybe HistogramHardBounds)
histogramHardBoundsLens = lens histogramHardBounds (\x y -> x {histogramHardBounds = y})

histogramOffsetLens :: Lens' HistogramAggregation (Maybe Double)
histogramOffsetLens = lens histogramOffset (\x y -> x {histogramOffset = y})

histogramKeyedLens :: Lens' HistogramAggregation (Maybe Keyed)
histogramKeyedLens = lens histogramKeyed (\x y -> x {histogramKeyed = y})

histogramAggsLens :: Lens' HistogramAggregation (Maybe Aggregations)
histogramAggsLens = lens histogramAggs (\x y -> x {histogramAggs = y})

data HistogramExtendedBounds = HistogramExtendedBoundsMin Double | HistogramExtendedBoundsMax Double
  deriving stock (Eq, Show)

data HistogramHardBounds = HistogramHardBoundsMin Double | HistogramHardBoundsMax Double
  deriving stock (Eq, Show)

-- | Multi-bucket value source based aggregation for numeric ranges. See <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-aggregations-bucket-range-aggregation.html>
data RangeAggregationRange = RangeFrom Double | RangeTo Double | RangeFromTo Double Double | RangeFromAndTo Double Double
  deriving stock (Eq, Show)

data RangeAggregation = RangeAggregation
  { rangeAggregationField :: FieldName,
    rangeAggregationFormat :: Maybe Text,
    rangeAggregationKeyed :: Maybe Keyed,
    rangeAggregationRanges :: NonEmpty RangeAggregationRange,
    rangeAggregationAggs :: Maybe Aggregations
  }
  deriving stock (Eq, Show)

rangeAggregationFieldLens :: Lens' RangeAggregation FieldName
rangeAggregationFieldLens = lens rangeAggregationField (\x y -> x {rangeAggregationField = y})

rangeAggregationFormatLens :: Lens' RangeAggregation (Maybe Text)
rangeAggregationFormatLens = lens rangeAggregationFormat (\x y -> x {rangeAggregationFormat = y})

rangeAggregationKeyedLens :: Lens' RangeAggregation (Maybe Keyed)
rangeAggregationKeyedLens = lens rangeAggregationKeyed (\x y -> x {rangeAggregationKeyed = y})

rangeAggregationRangesLens :: Lens' RangeAggregation (NonEmpty RangeAggregationRange)
rangeAggregationRangesLens = lens rangeAggregationRanges (\x y -> x {rangeAggregationRanges = y})

rangeAggregationAggsLens :: Lens' RangeAggregation (Maybe Aggregations)
rangeAggregationAggsLens = lens rangeAggregationAggs (\x y -> x {rangeAggregationAggs = y})

-- | Bucket aggregation for nested documents. See <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-aggregations-bucket-nested-aggregation.html>
data NestedAggregation = NestedAggregation
  { nestedPath :: FieldName,
    nestedAggs :: Maybe Aggregations
  }
  deriving stock (Eq, Show)

nestedPathLens :: Lens' NestedAggregation FieldName
nestedPathLens = lens nestedPath (\x y -> x {nestedPath = y})

nestedAggsLens :: Lens' NestedAggregation (Maybe Aggregations)
nestedAggsLens = lens nestedAggs (\x y -> x {nestedAggs = y})

-- | Multi-value metrics aggregation for percentiles. See <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-aggregations-metrics-percentile-aggregation.html>
data Tdigested = Tdigested
  { tdigestCompression :: Maybe Int,
    tdigestExecutionHint :: Maybe Text
  }
  deriving stock (Eq, Show)

tdigestCompressionLens :: Lens' Tdigested (Maybe Int)
tdigestCompressionLens = lens tdigestCompression (\x y -> x {tdigestCompression = y})

tdigestExecutionHintLens :: Lens' Tdigested (Maybe Text)
tdigestExecutionHintLens = lens tdigestExecutionHint (\x y -> x {tdigestExecutionHint = y})

data Hdr = Hdr
  { hdrNumberOfSignificantValueDigits :: Maybe Int
  }
  deriving stock (Eq, Show)

hdrNumberOfSignificantValueDigitsLens :: Lens' Hdr (Maybe Int)
hdrNumberOfSignificantValueDigitsLens = lens hdrNumberOfSignificantValueDigits (\x y -> x {hdrNumberOfSignificantValueDigits = y})

data PercentileAggregation = PercentileAggregation
  { percentileAggregationField :: FieldName,
    percentileAggregationPercents :: Maybe (NonEmpty Double),
    percentileAggregationTdigest :: Maybe Tdigested,
    percentileAggregationHdr :: Maybe Hdr,
    percentileAggregationMissing :: Maybe Missing,
    percentileAggregationKeyed :: Maybe Keyed,
    percentileAggregationAggs :: Maybe Aggregations
  }
  deriving stock (Eq, Show)

percentileAggregationFieldLens :: Lens' PercentileAggregation FieldName
percentileAggregationFieldLens = lens percentileAggregationField (\x y -> x {percentileAggregationField = y})

percentileAggregationPercentsLens :: Lens' PercentileAggregation (Maybe (NonEmpty Double))
percentileAggregationPercentsLens = lens percentileAggregationPercents (\x y -> x {percentileAggregationPercents = y})

percentileAggregationTdigestLens :: Lens' PercentileAggregation (Maybe Tdigested)
percentileAggregationTdigestLens = lens percentileAggregationTdigest (\x y -> x {percentileAggregationTdigest = y})

percentileAggregationHdrLens :: Lens' PercentileAggregation (Maybe Hdr)
percentileAggregationHdrLens = lens percentileAggregationHdr (\x y -> x {percentileAggregationHdr = y})

percentileAggregationMissingLens :: Lens' PercentileAggregation (Maybe Missing)
percentileAggregationMissingLens = lens percentileAggregationMissing (\x y -> x {percentileAggregationMissing = y})

percentileAggregationKeyedLens :: Lens' PercentileAggregation (Maybe Keyed)
percentileAggregationKeyedLens = lens percentileAggregationKeyed (\x y -> x {percentileAggregationKeyed = y})

percentileAggregationAggsLens :: Lens' PercentileAggregation (Maybe Aggregations)
percentileAggregationAggsLens = lens percentileAggregationAggs (\x y -> x {percentileAggregationAggs = y})

type AggregationResults = M.Map Key Value

class BucketAggregation a where
  key :: a -> BucketValue
  docCount :: a -> Int
  aggs :: a -> Maybe AggregationResults

data Bucket a = Bucket
  { buckets :: [a]
  }
  deriving (Read, Show)

instance (FromJSON a) => FromJSON (Bucket a) where
  parseJSON (Object v) =
    Bucket
      <$> v .: "buckets"
  parseJSON _ = mempty

bucketsLens :: Lens' (Bucket a) [a]
bucketsLens = lens buckets (\x y -> x {buckets = y})

data BucketValue
  = TextValue Text
  | ScientificValue Scientific
  | BoolValue Bool
  deriving (Read, Show)

instance FromJSON BucketValue where
  parseJSON (String t) = return $ TextValue t
  parseJSON (Number s) = return $ ScientificValue s
  parseJSON (Bool b) = return $ BoolValue b
  parseJSON _ = mempty

data TermInclusion
  = TermInclusion Text
  | TermPattern Text Text
  deriving stock (Eq, Show)

instance ToJSON TermInclusion where
  toJSON (TermInclusion x) = toJSON x
  toJSON (TermPattern pattern flags) =
    omitNulls
      [ "pattern" .= pattern,
        "flags" .= flags
      ]

data TermOrder = TermOrder
  { termSortField :: Text,
    termSortOrder :: SortOrder
  }
  deriving stock (Eq, Show)

instance ToJSON TermOrder where
  toJSON (TermOrder termSortField termSortOrder) =
    object [fromText termSortField .= termSortOrder]

termOrderSortFieldLens :: Lens' TermOrder Text
termOrderSortFieldLens = lens termSortField (\x y -> x {termSortField = y})

termOrderSortOrderLens :: Lens' TermOrder SortOrder
termOrderSortOrderLens = lens termSortOrder (\x y -> x {termSortOrder = y})

data CollectionMode
  = BreadthFirst
  | DepthFirst
  deriving stock (Eq, Show)

instance ToJSON CollectionMode where
  toJSON BreadthFirst = "breadth_first"
  toJSON DepthFirst = "depth_first"

data ExecutionHint
  = GlobalOrdinals
  | Map
  deriving stock (Eq, Show)

instance ToJSON ExecutionHint where
  toJSON GlobalOrdinals = "global_ordinals"
  toJSON Map = "map"

-- | See <https://www.elastic.co/guide/en/elasticsearch/reference/current/common-options.html#date-math> for more information.
data DateMathExpr
  = DateMathExpr DateMathAnchor [DateMathModifier]
  deriving stock (Eq, Show)

instance ToJSON DateMathExpr where
  toJSON (DateMathExpr a mods) = String (fmtA a <> mconcat (fmtMod <$> mods))
    where
      fmtA DMNow = "now"
      fmtA (DMDate date) = (T.pack $ showGregorian date) <> "||"
      fmtMod (AddTime n u) = "+" <> showText n <> fmtU u
      fmtMod (SubtractTime n u) = "-" <> showText n <> fmtU u
      fmtMod (RoundDownTo u) = "/" <> fmtU u
      fmtU DMYear = "y"
      fmtU DMMonth = "M"
      fmtU DMWeek = "w"
      fmtU DMDay = "d"
      fmtU DMHour = "h"
      fmtU DMMinute = "m"
      fmtU DMSecond = "s"

-- | Starting point for a date range. This along with the 'DateMathModifiers' gets you the date ES will start from.
data DateMathAnchor
  = DMNow
  | DMDate Day
  deriving stock (Eq, Show)

data DateMathModifier
  = AddTime Int DateMathUnit
  | SubtractTime Int DateMathUnit
  | RoundDownTo DateMathUnit
  deriving stock (Eq, Show)

data DateMathUnit
  = DMYear
  | DMMonth
  | DMWeek
  | DMDay
  | DMHour
  | DMMinute
  | DMSecond
  deriving stock (Eq, Show)

data TermsResult = TermsResult
  { termKey :: BucketValue,
    termsDocCount :: Int,
    termsAggs :: Maybe AggregationResults
  }
  deriving (Read, Show)

instance FromJSON TermsResult where
  parseJSON (Object v) =
    TermsResult
      <$> v .: "key"
      <*> v .: "doc_count"
      <*> pure (getNamedSubAgg v ["key", "doc_count"])
  parseJSON _ = mempty

instance BucketAggregation TermsResult where
  key = termKey
  docCount = termsDocCount
  aggs = termsAggs

termsResultKeyLens :: Lens' TermsResult BucketValue
termsResultKeyLens = lens termKey (\x y -> x {termKey = y})

termsResultDocCountLens :: Lens' TermsResult Int
termsResultDocCountLens = lens termsDocCount (\x y -> x {termsDocCount = y})

termsResultAggsLens :: Lens' TermsResult (Maybe AggregationResults)
termsResultAggsLens = lens termsAggs (\x y -> x {termsAggs = y})

data DateHistogramResult = DateHistogramResult
  { dateKey :: Int,
    dateKeyStr :: Maybe Text,
    dateDocCount :: Int,
    dateHistogramAggs :: Maybe AggregationResults
  }
  deriving (Show)

instance FromJSON DateHistogramResult where
  parseJSON (Object v) =
    DateHistogramResult
      <$> v .: "key"
      <*> v .:? "key_as_string"
      <*> v .: "doc_count"
      <*> ( pure $
              getNamedSubAgg
                v
                [ "key",
                  "doc_count",
                  "key_as_string"
                ]
          )
  parseJSON _ = mempty

instance BucketAggregation DateHistogramResult where
  key = TextValue . showText . dateKey
  docCount = dateDocCount
  aggs = dateHistogramAggs

dateHistogramResultKeyLens :: Lens' DateHistogramResult Int
dateHistogramResultKeyLens = lens dateKey (\x y -> x {dateKey = y})

dateHistogramResultKeyStrLens :: Lens' DateHistogramResult (Maybe Text)
dateHistogramResultKeyStrLens = lens dateKeyStr (\x y -> x {dateKeyStr = y})

dateHistogramResultDocCountLens :: Lens' DateHistogramResult Int
dateHistogramResultDocCountLens = lens dateDocCount (\x y -> x {dateDocCount = y})

dateHistogramResultAggsLens :: Lens' DateHistogramResult (Maybe AggregationResults)
dateHistogramResultAggsLens = lens dateHistogramAggs (\x y -> x {dateHistogramAggs = y})

data DateRangeResult = DateRangeResult
  { dateRangeKey :: Text,
    dateRangeFrom :: Maybe UTCTime,
    dateRangeFromAsString :: Maybe Text,
    dateRangeTo :: Maybe UTCTime,
    dateRangeToAsString :: Maybe Text,
    dateRangeDocCount :: Int,
    dateRangeAggs :: Maybe AggregationResults
  }
  deriving stock (Eq, Show)

instance FromJSON DateRangeResult where
  parseJSON = withObject "DateRangeResult" parse
    where
      parse v =
        DateRangeResult
          <$> v .: "key"
          <*> (fmap posixMS <$> v .:? "from")
          <*> v .:? "from_as_string"
          <*> (fmap posixMS <$> v .:? "to")
          <*> v .:? "to_as_string"
          <*> v .: "doc_count"
          <*> ( pure $
                  getNamedSubAgg
                    v
                    [ "key",
                      "from",
                      "from_as_string",
                      "to",
                      "to_as_string",
                      "doc_count"
                    ]
              )

instance BucketAggregation DateRangeResult where
  key = TextValue . dateRangeKey
  docCount = dateRangeDocCount
  aggs = dateRangeAggs

dateRangeResultKeyLens :: Lens' DateRangeResult Text
dateRangeResultKeyLens = lens dateRangeKey (\x y -> x {dateRangeKey = y})

dateRangeResultFromLens :: Lens' DateRangeResult (Maybe UTCTime)
dateRangeResultFromLens = lens dateRangeFrom (\x y -> x {dateRangeFrom = y})

dateRangeResultFromAsStringLens :: Lens' DateRangeResult (Maybe Text)
dateRangeResultFromAsStringLens = lens dateRangeFromAsString (\x y -> x {dateRangeFromAsString = y})

dateRangeResultToLens :: Lens' DateRangeResult (Maybe UTCTime)
dateRangeResultToLens = lens dateRangeTo (\x y -> x {dateRangeTo = y})

dateRangeResultToAsStringLens :: Lens' DateRangeResult (Maybe Text)
dateRangeResultToAsStringLens = lens dateRangeToAsString (\x y -> x {dateRangeToAsString = y})

dateRangeResultDocCountLens :: Lens' DateRangeResult Int
dateRangeResultDocCountLens = lens dateRangeDocCount (\x y -> x {dateRangeDocCount = y})

dateRangeResultAggsLens :: Lens' DateRangeResult (Maybe AggregationResults)
dateRangeResultAggsLens = lens dateRangeAggs (\x y -> x {dateRangeAggs = y})

toTerms :: Key -> AggregationResults -> Maybe (Bucket TermsResult)
toTerms = toAggResult

toDateHistogram :: Key -> AggregationResults -> Maybe (Bucket DateHistogramResult)
toDateHistogram = toAggResult

toMissing :: Key -> AggregationResults -> Maybe MissingResult
toMissing = toAggResult

toTopHits :: (FromJSON a) => Key -> AggregationResults -> Maybe (TopHitResult a)
toTopHits = toAggResult

toAggResult :: (FromJSON a) => Key -> AggregationResults -> Maybe a
toAggResult t a = M.lookup t a >>= deserialize
  where
    deserialize = parseMaybe parseJSON

-- Try to get an AggregationResults when we don't know the
-- field name. We filter out the known keys to try to minimize the noise.
getNamedSubAgg :: Object -> [Key] -> Maybe AggregationResults
getNamedSubAgg o knownKeys = maggRes
  where
    unknownKeys = X.filterWithKey (\k _ -> k `notElem` knownKeys) o
    maggRes
      | X.null unknownKeys = Nothing
      | otherwise = Just . M.fromList $ X.toList unknownKeys

data MissingResult = MissingResult
  { missingDocCount :: Int
  }
  deriving (Show)

instance FromJSON MissingResult where
  parseJSON = withObject "MissingResult" parse
    where
      parse v = MissingResult <$> v .: "doc_count"

data TopHitResult a = TopHitResult
  { tarHits :: (SearchHits a)
  }
  deriving stock (Eq, Show)

instance (FromJSON a) => FromJSON (TopHitResult a) where
  parseJSON (Object v) =
    TopHitResult
      <$> v .: "hits"
  parseJSON _ = fail "Failure in FromJSON (TopHitResult a)"

data HitsTotalRelation = HTR_EQ | HTR_GTE deriving stock (Eq, Show)

instance FromJSON HitsTotalRelation where
  parseJSON (String "eq") = pure HTR_EQ
  parseJSON (String "gte") = pure HTR_GTE
  parseJSON _ = empty

data HitsTotal = HitsTotal
  { value :: Int,
    relation :: HitsTotalRelation
  }
  deriving stock (Eq, Show)

instance FromJSON HitsTotal where
  parseJSON (Object v) =
    HitsTotal
      <$> v .: "value"
      <*> v .: "relation"
  -- When the client sends @?rest_total_hits_as_int=true@ on
  -- @POST /_search/scroll@ (see 'advanceScrollWith' in
  -- "Database.Bloodhound.Common.Client"), both Elasticsearch and
  -- OpenSearch render @hits.total@ as a bare integer rather than the
  -- @{value, relation}@ object. The relation is implicitly @eq@ in that
  -- form, so we accept any integer-valued 'Number' and tag it
  -- accordingly. Non-integer numbers (e.g. @5.5@) are rejected, matching
  -- the object-form parser's behaviour on @{"value": 5.5}@.
  parseJSON n@(Number _) =
    case fromJSON n of
      Success i -> pure (HitsTotal i HTR_EQ)
      Error e -> fail e
  parseJSON _ = empty

instance Semigroup HitsTotal where
  (HitsTotal ta HTR_EQ) <> (HitsTotal tb HTR_EQ) = HitsTotal (ta + tb) HTR_EQ
  (HitsTotal ta HTR_GTE) <> (HitsTotal tb _) = HitsTotal (ta + tb) HTR_GTE
  (HitsTotal ta _) <> (HitsTotal tb HTR_GTE) = HitsTotal (ta + tb) HTR_GTE

hitsTotalValueLens :: Lens' HitsTotal Int
hitsTotalValueLens = lens value (\x y -> x {value = y})

hitsTotalRelationLens :: Lens' HitsTotal HitsTotalRelation
hitsTotalRelationLens = lens relation (\x y -> x {relation = y})

data SearchHits a = SearchHits
  { hitsTotal :: HitsTotal,
    maxScore :: Score,
    hits :: [Hit a]
  }
  deriving stock (Eq, Show)

instance (FromJSON a) => FromJSON (SearchHits a) where
  parseJSON (Object v) =
    SearchHits
      <$> v .: "total"
      <*> v .: "max_score"
      <*> v .: "hits"
  parseJSON _ = empty

instance Semigroup (SearchHits a) where
  (SearchHits ta ma ha) <> (SearchHits tb mb hb) =
    SearchHits (ta <> tb) (max ma mb) (ha <> hb)

instance Monoid (SearchHits a) where
  mempty = SearchHits (HitsTotal 0 HTR_EQ) Nothing mempty
  mappend = (<>)

searchHitsHitsTotalLens :: Lens' (SearchHits a) HitsTotal
searchHitsHitsTotalLens = lens hitsTotal (\x y -> x {hitsTotal = y})

searchHitsMaxScoreLens :: Lens' (SearchHits a) Score
searchHitsMaxScoreLens = lens maxScore (\x y -> x {maxScore = y})

searchHitsHitsLens :: Lens' (SearchHits a) [Hit a]
searchHitsHitsLens = lens hits (\x y -> x {hits = y})

instance ToJSON HistogramExtendedBounds where
  toJSON (HistogramExtendedBoundsMin d) = object ["min" .= d]
  toJSON (HistogramExtendedBoundsMax d) = object ["max" .= d]

instance ToJSON HistogramHardBounds where
  toJSON (HistogramHardBoundsMin d) = object ["min" .= d]
  toJSON (HistogramHardBoundsMax d) = object ["max" .= d]

instance ToJSON RangeAggregationRange where
  toJSON (RangeFrom d) = object ["from" .= d]
  toJSON (RangeTo d) = object ["to" .= d]
  toJSON (RangeFromTo d1 d2) = object ["from" .= d1, "to" .= d2]
  toJSON (RangeFromAndTo d1 d2) = object ["from" .= d1, "to" .= d2]

instance ToJSON RangeAggregation where
  toJSON RangeAggregation {..} =
    omitNulls
      [ "field" .= rangeAggregationField,
        "format" .= rangeAggregationFormat,
        "keyed" .= rangeAggregationKeyed,
        "ranges" .= toList rangeAggregationRanges,
        "aggs" .= rangeAggregationAggs
      ]

instance ToJSON Tdigested where
  toJSON Tdigested {..} =
    omitNulls
      [ "compression" .= tdigestCompression,
        "execution_hint" .= tdigestExecutionHint
      ]

instance ToJSON Hdr where
  toJSON Hdr {..} =
    omitNulls
      [ "number_of_significant_value_digits" .= hdrNumberOfSignificantValueDigits
      ]

type SearchAfterKey = [Aeson.Value]

data Hit a = Hit
  { hitIndex :: IndexName,
    hitDocId :: DocId,
    hitScore :: Score,
    hitSource :: Maybe a,
    hitSort :: Maybe SearchAfterKey,
    hitFields :: Maybe HitFields,
    hitHighlight :: Maybe HitHighlight,
    hitInnerHits :: Maybe (X.KeyMap (TopHitResult Value))
  }
  deriving stock (Eq, Show)

instance (FromJSON a) => FromJSON (Hit a) where
  parseJSON (Object v) =
    Hit
      <$> v .: "_index"
      <*> v .: "_id"
      <*> v .: "_score"
      <*> v .:? "_source"
      <*> v .:? "sort"
      <*> v .:? "fields"
      <*> v .:? "highlight"
      <*> v .:? "inner_hits"
  parseJSON _ = empty

hitIndexLens :: Lens' (Hit a) IndexName
hitIndexLens = lens hitIndex (\x y -> x {hitIndex = y})

hitDocIdLens :: Lens' (Hit a) DocId
hitDocIdLens = lens hitDocId (\x y -> x {hitDocId = y})

hitScoreLens :: Lens' (Hit a) Score
hitScoreLens = lens hitScore (\x y -> x {hitScore = y})

hitSourceLens :: Lens' (Hit a) (Maybe a)
hitSourceLens = lens hitSource (\x y -> x {hitSource = y})

hitSortLens :: Lens' (Hit a) (Maybe SearchAfterKey)
hitSortLens = lens hitSort (\x y -> x {hitSort = y})

hitFieldsLens :: Lens' (Hit a) (Maybe HitFields)
hitFieldsLens = lens hitFields (\x y -> x {hitFields = y})

hitHighlightLens :: Lens' (Hit a) (Maybe HitHighlight)
hitHighlightLens = lens hitHighlight (\x y -> x {hitHighlight = y})

hitInnerHitsLens :: Lens' (Hit a) (Maybe (X.KeyMap (TopHitResult Value)))
hitInnerHitsLens = lens hitInnerHits (\x y -> x {hitInnerHits = y})
