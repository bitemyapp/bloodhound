{-# LANGUAGE OverloadedStrings #-}

module Test.AggregationSpec (spec) where

import Control.Error (fmapL, note)
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Database.Bloodhound
import Database.Bloodhound.Types (BucketsPath)
import TestsUtils.Common
import TestsUtils.Import

spec :: Spec
spec =
  describe "Aggregation API" $ do
    it "returns term aggregation results" $
      withTestEnv $ do
        _ <- insertData
        let terms = TermsAgg $ mkTermsAggregation $ FieldName "user"
        let search = mkAggregateSearch Nothing $ mkAggregations "users" terms
        searchExpectAggs search
        searchValidBucketAgg search "users" toTerms

    it "return sub-aggregation results" $
      withTestEnv $ do
        _ <- insertData
        let subaggs = mkAggregations "age_agg" . TermsAgg $ mkTermsAggregation $ FieldName "age"
            agg = TermsAgg $ (mkTermsAggregation $ FieldName "user") {termAggs = Just subaggs}
            search = mkAggregateSearch Nothing $ mkAggregations "users" agg
        result <- performBHRequest $ searchByIndex @Tweet testIndex search
        let usersAggResults = aggregations result >>= toTerms "users"
            subAggResults = usersAggResults >>= (listToMaybe . buckets) >>= termsAggs >>= toTerms "age_agg"
            subAddResultsExists = isJust subAggResults
        liftIO $ subAddResultsExists `shouldBe` True

    it "returns cardinality aggregation results" $
      withTestEnv $ do
        _ <- insertData
        let cardinality = CardinalityAgg $ mkCardinalityAggregation $ FieldName "user"
        let search = mkAggregateSearch Nothing $ mkAggregations "users" cardinality
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        let docCountPair k n = (k, object ["value" .= Number n])
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [docCountPair "users" 1]))

    it "returns stats aggregation results" $
      withTestEnv $ do
        _ <- insertData
        let stats = StatsAgg $ mkStatsAggregation $ FieldName "age"
        let search = mkAggregateSearch Nothing $ mkAggregations "users" stats
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        let statsAggRes k n =
              ( k,
                object
                  [ "max" .= Number n,
                    "avg" .= Number n,
                    "count" .= Number 1,
                    "min" .= Number n,
                    "sum" .= Number n
                  ]
              )
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [statsAggRes "users" 10000]))

    it "can give collection hint parameters to term aggregations" $
      withTestEnv $ do
        _ <- insertData
        let terms = TermsAgg $ (mkTermsAggregation $ FieldName "user") {termCollectMode = Just BreadthFirst}
        let search = mkAggregateSearch Nothing $ mkAggregations "users" terms
        searchExpectAggs search
        searchValidBucketAgg search "users" toTerms

    it "can give execution hint parameters to term aggregations" $
      withTestEnv $ do
        _ <- insertData
        searchTermsAggHint [GlobalOrdinals, Map]
    -- One of the above.

    it "can execute value_count aggregations" $
      withTestEnv $ do
        _ <- insertData
        _ <- insertOther
        let ags =
              mkAggregations "user_count" (ValueCountAgg (FieldValueCount (FieldName "user")))
                <> mkAggregations "bogus_count" (ValueCountAgg (FieldValueCount (FieldName "bogus")))
        let search = mkAggregateSearch Nothing ags
        let docCountPair k n = (k, object ["value" .= Number n])
        res <- searchTweets search
        liftIO $
          fmap aggregations res
            `shouldBe` Right
              ( Just
                  ( M.fromList
                      [ docCountPair "user_count" 2,
                        docCountPair "bogus_count" 0
                      ]
                  )
              )

    it "can execute date_range aggregations" $
      withTestEnv $ do
        let now = fromGregorian 2015 3 14
        let ltAMonthAgo = UTCTime (fromGregorian 2015 3 1) 0
        let ltAWeekAgo = UTCTime (fromGregorian 2015 3 10) 0
        let oldDoc = exampleTweet {postDate = ltAMonthAgo}
        let newDoc = exampleTweet {postDate = ltAWeekAgo}
        _ <- performBHRequest $ indexDocument testIndex defaultIndexDocumentSettings oldDoc (DocId "1")
        _ <- performBHRequest $ indexDocument testIndex defaultIndexDocumentSettings newDoc (DocId "2")
        _ <- performBHRequest $ refreshIndex testIndex
        let thisMonth = DateRangeFrom (DateMathExpr (DMDate now) [SubtractTime 1 DMMonth])
        let thisWeek = DateRangeFrom (DateMathExpr (DMDate now) [SubtractTime 1 DMWeek])
        let agg = DateRangeAggregation (FieldName "postDate") Nothing (thisMonth :| [thisWeek])
        let ags = mkAggregations "date_ranges" (DateRangeAgg agg)
        let search = mkAggregateSearch Nothing ags
        res <- searchTweets search
        liftIO $ hitsTotal . searchHits <$> res `shouldBe` Right (HitsTotal 2 HTR_EQ)
        let bucks = do
              magrs <- fmapL show (aggregations <$> res)
              agrs <- note "no aggregations returned" magrs
              rawBucks <- note "no date_ranges aggregation" $ M.lookup "date_ranges" agrs
              parseEither parseJSON rawBucks
        let fromMonthT = UTCTime (fromGregorian 2015 2 14) 0
        let fromWeekT = UTCTime (fromGregorian 2015 3 7) 0
        liftIO $
          buckets
            <$> bucks
              `shouldBe` Right
                [ DateRangeResult
                    "2015-02-14T00:00:00.000Z-*"
                    (Just fromMonthT)
                    (Just "2015-02-14T00:00:00.000Z")
                    Nothing
                    Nothing
                    2
                    Nothing,
                  DateRangeResult
                    "2015-03-07T00:00:00.000Z-*"
                    (Just fromWeekT)
                    (Just "2015-03-07T00:00:00.000Z")
                    Nothing
                    Nothing
                    1
                    Nothing
                ]

    it "returns date histogram aggregation results" $
      withTestEnv $ do
        _ <- insertData
        let histogram = DateHistogramAgg (mkDateHistogram (FieldName "postDate")) {dateInterval = Just Minute}
        let search = mkAggregateSearch Nothing (mkAggregations "byDate" histogram)
        searchExpectAggs search
        searchValidBucketAgg search "byDate" toDateHistogram

    it "can execute missing aggregations" $
      withTestEnv $ do
        _ <- insertData
        _ <- insertExtra
        let ags = mkAggregations "missing_agg" (MissingAgg (MissingAggregation "extra"))
        let search = mkAggregateSearch Nothing ags
        let docCountPair k n = (k, object ["doc_count" .= Number n])
        res <- searchTweets search
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [docCountPair "missing_agg" 1]))

    it "can execute min aggregation" $
      withTestEnv $ do
        _ <- insertData
        let minAgg = MinAgg (mkMinAggregation (FieldName "age"))
        let search = mkAggregateSearch Nothing (mkAggregations "min_age" minAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("min_age", object ["value" .= Number 0])]))

    it "can execute max aggregation" $
      withTestEnv $ do
        _ <- insertData
        let maxAgg = MaxAgg (mkMaxAggregation (FieldName "age"))
        let search = mkAggregateSearch Nothing (mkAggregations "max_age" maxAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("max_age", object ["value" .= Number 10000])]))

    it "can execute histogram aggregation" $
      withTestEnv $ do
        _ <- insertData
        let histogram = HistogramAgg (mkHistogramAggregation (FieldName "age") 1000)
        let search = mkAggregateSearch Nothing (mkAggregations "age_histogram" histogram)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("age_histogram", object ["doc_count" .= Number 2])]))

    it "can execute range aggregation" $
      withTestEnv $ do
        _ <- insertData
        let rangeAgg = RangeAgg (mkRangeAggregation (FieldName "age") (RangeFrom 0 :| [RangeFromTo 0 1000, RangeFrom 10000]))
        let search = mkAggregateSearch Nothing (mkAggregations "age_ranges" rangeAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("age_ranges", object ["doc_count" .= Number 2])]))

    it "can execute nested aggregation" $
      withTestEnv $ do
        _ <- insertData
        let nestedAgg = NestedAgg (mkNestedAggregation (FieldName "comments"))
        let search = mkAggregateSearch Nothing (mkAggregations "comments_nested" nestedAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("comments_nested", object ["doc_count" .= Number 2])]))

    it "can execute percentile aggregation" $
      withTestEnv $ do
        _ <- insertData
        let percentileAgg = PercentileAgg (mkPercentileAggregation (FieldName "age"))
        let search = mkAggregateSearch Nothing (mkAggregations "age_percentiles" percentileAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("age_percentiles", object ["values" .= object []])]))

    it "can execute avg bucket aggregation" $
      withTestEnv $ do
        _ <- insertData
        let sumAgg = SumAgg (mkSumAggregation (FieldName "age"))
        let avgBucketAgg = AvgBucketAgg (mkAvgBucketAggregation (BucketsPath "ages>sum_age"))
        let search = mkAggregateSearch Nothing (mkAggregations "ages" sumAgg <> mkAggregations "avg_ages" avgBucketAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("avg_ages", object ["value" .= Number 0])]))

    it "can execute sum bucket aggregation" $
      withTestEnv $ do
        _ <- insertData
        let avgAgg = AvgAgg (mkAvgAggregation (FieldName "age"))
        let sumBucketAgg = SumBucketAgg (mkSumBucketAggregation (BucketsPath "ages>avg_age"))
        let search = mkAggregateSearch Nothing (mkAggregations "ages" avgAgg <> mkAggregations "sum_ages" sumBucketAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("sum_ages", object ["value" .= Number 0])]))

    it "can execute min bucket aggregation" $
      withTestEnv $ do
        _ <- insertData
        let maxAgg = MaxAgg (mkMaxAggregation (FieldName "age"))
        let minBucketAgg = MinBucketAgg (mkMinBucketAggregation (BucketsPath "ages>max_age"))
        let search = mkAggregateSearch Nothing (mkAggregations "ages" maxAgg <> mkAggregations "min_ages" minBucketAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("min_ages", object ["value" .= Number 0])]))

    it "can execute max bucket aggregation" $
      withTestEnv $ do
        _ <- insertData
        let minAgg = MinAgg (mkMinAggregation (FieldName "age"))
        let maxBucketAgg = MaxBucketAgg (mkMaxBucketAggregation (BucketsPath "ages>min_age"))
        let search = mkAggregateSearch Nothing (mkAggregations "ages" minAgg <> mkAggregations "max_ages" maxBucketAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("max_ages", object ["value" .= Number 0])]))

    it "can execute stats bucket aggregation" $
      withTestEnv $ do
        _ <- insertData
        let sumAgg = SumAgg (mkSumAggregation (FieldName "age"))
        let statsBucketAgg = StatsBucketAgg (mkStatsBucketAggregation (BucketsPath "ages>sum_age"))
        let search = mkAggregateSearch Nothing (mkAggregations "ages" sumAgg <> mkAggregations "stats_ages" statsBucketAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("stats_ages", object ["count" .= Number 0])]))

    it "can execute derivative aggregation" $
      withTestEnv $ do
        _ <- insertData
        let sumAgg = SumAgg (mkSumAggregation (FieldName "age"))
        let derivativeAgg = DerivativeAgg (mkDerivativeAggregation (BucketsPath "ages>sum_age"))
        let search = mkAggregateSearch Nothing (mkAggregations "ages" sumAgg <> mkAggregations "derivatives" derivativeAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("derivatives", object ["value" .= Number 0])]))

    it "can execute cumulative sum aggregation" $
      withTestEnv $ do
        _ <- insertData
        let sumAgg = SumAgg (mkSumAggregation (FieldName "age"))
        let cumulativeSumAgg = CumulativeSumAgg (mkCumulativeSumAggregation (BucketsPath "ages>sum_age"))
        let search = mkAggregateSearch Nothing (mkAggregations "ages" sumAgg <> mkAggregations "cumulative" cumulativeSumAgg)
        let search' = search {Database.Bloodhound.from = From 0, size = Size 0}
        searchExpectAggs search'
        res <- searchTweets search'
        liftIO $
          fmap aggregations res `shouldBe` Right (Just (M.fromList [("cumulative", object ["value" .= Number 0])]))

