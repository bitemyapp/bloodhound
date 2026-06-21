{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Tests for the @POST \/{index}\\/_rank_eval@ endpoint.
--
-- The first sections are unit tests of the JSON instances and URI
-- rendering for 'RankEvalRequest', 'RankEvalMetric' and
-- 'RankEvalOptions' (no live backend required). The final section
-- is live integration coverage under 'withTestEnv' and only
-- meaningful when an Elasticsearch\/OpenSearch backend is reachable
-- on @ES_TEST_SERVER@ (default @http://localhost:9200@).
module Test.RankEvalSpec (spec) where

import Data.Aeson
import qualified Data.Aeson.KeyMap as X
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.List (sort)
import qualified Data.Map.Strict as M
import Database.Bloodhound.Common.Client
import qualified Database.Bloodhound.Common.Requests as Common
import TestsUtils.Common
import TestsUtils.Import

-- | Stable ordering for equality of URI param output: treat the
-- list as a 'Set'. Same idea as 'Test.CountSpec'.
normalize :: [(Text, Maybe Text)] -> [(Text, Maybe Text)]
normalize = sort

-- | Structural JSON equality: aeson renders 'Object' keys in
-- 'KeyMap' iteration order, which is alphabetical but should not be
-- relied upon. Parse both sides and compare the resulting aeson
-- 'Value's so key ordering differences don't cause noise.
jsonEquals :: LBS.ByteString -> LBS.ByteString -> Bool
jsonEquals a b = decode a == (decode :: LBS.ByteString -> Maybe Value) b

infix 4 `jsonEquals`

-- | Fixture mimicking the canonical example from the ES docs at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-rank-eval.html>.
sampleRankEvalResponse :: LBS.ByteString
sampleRankEvalResponse =
  "{\
  \  \"metric_score\": 0.5,\
  \  \"details\": {\
  \    \"soccer_query\": {\
  \      \"metric_score\": 0.5,\
  \      \"unrated_docs\": [\
  \        {\"_index\": \"movies\", \"_id\": \"tt3014266\"}\
  \      ],\
  \      \"hits\": [\
  \        {\
  \          \"hit\": {\
  \            \"_index\": \"movies\",\
  \            \"_id\": \"tt1979320\",\
  \            \"_score\": 1.0,\
  \            \"_source\": {\"title\": \"Soccer Movie\"}\
  \          },\
  \          \"rating\": 1\
  \        }\
  \      ],\
  \      \"metric_details\": {\
  \        \"mean_reciprocal_rank\": {\
  \          \"unrated_docs\": 1\
  \        }\
  \      }\
  \    }\
  \  },\
  \  \"failures\": []\
  \}"

spec :: Spec
spec = do
  describe "RankEvalOptions URI param rendering" $ do
    it "defaultRankEvalOptions emits no params" $
      rankEvalOptionsParams defaultRankEvalOptions `shouldBe` []

    it "renders Bool fields as true/false strings" $ do
      let opts =
            defaultRankEvalOptions
              { reoAllowNoIndices = Just True,
                reoIgnoreUnavailable = Just False
              }
      normalize (rankEvalOptionsParams opts)
        `shouldBe` [ ("allow_no_indices", Just "true"),
                     ("ignore_unavailable", Just "false")
                   ]

    it "renders expand_wildcards as a comma-separated list of values" $ do
      let opts =
            defaultRankEvalOptions
              { reoExpandWildcards = Just (ExpandWildcardsOpen :| [ExpandWildcardsClosed])
              }
      rankEvalOptionsParams opts
        `shouldBe` [("expand_wildcards", Just "open,closed")]

    it "renders search_type via the existing SearchType renderer" $ do
      let opts =
            defaultRankEvalOptions
              { reoSearchType = Just SearchTypeDfsQueryThenFetch
              }
      rankEvalOptionsParams opts
        `shouldBe` [("search_type", Just "dfs_query_then_fetch")]

    it "emits the full param set when every field is populated" $ do
      let opts =
            defaultRankEvalOptions
              { reoAllowNoIndices = Just True,
                reoExpandWildcards = Just (ExpandWildcardsOpen :| []),
                reoIgnoreUnavailable = Just True,
                reoSearchType = Just SearchTypeQueryThenFetch
              }
      let rendered = rankEvalOptionsParams opts
      length rendered `shouldBe` 4
      sort (map fst rendered)
        `shouldBe` [ "allow_no_indices",
                     "expand_wildcards",
                     "ignore_unavailable",
                     "search_type"
                   ]

  describe "RankEvalMetric ToJSON" $ do
    it "renders mean_reciprocal_rank with the wrapping object key" $ do
      let metric =
            RankEvalMeanReciprocalRank
              RankEvalMeanReciprocalRankOptions
                { mrrcK = Just 20,
                  mrrcRelevantRatingThreshold = Just 1,
                  mrrcIgnoreUnlabeled = Just False
                }
      encode metric
        `jsonEquals` "{\"mean_reciprocal_rank\":{\"k\":20,\"relevant_rating_threshold\":1,\"ignore_unlabeled\":false}}"

    it "renders dcg with the wrapping object key" $ do
      let metric =
            RankEvalDiscountedCumulativeGain
              RankEvalDiscountedCumulativeGainOptions
                { dcgcNormalize = Just True,
                  dcgcIgnoreUnlabeled = Nothing
                }
      encode metric
        `jsonEquals` "{\"dcg\":{\"normalize\":true}}"

    it "renders expected_reciprocal_rank with the wrapping object key" $ do
      let metric =
            RankEvalExpectedReciprocalRank
              RankEvalExpectedReciprocalRankOptions
                { errcMaximumRelevance = 3,
                  errcK = Just 10,
                  errcIgnoreUnlabeled = Nothing
                }
      encode metric
        `jsonEquals` "{\"expected_reciprocal_rank\":{\"maximum_relevance\":3,\"k\":10}}"

    it "renders precision_at_k with the wrapping object key" $ do
      let metric =
            RankEvalPrecisionAtK
              RankEvalPrecisionAtKOptions
                { pakcRelevantRatingThreshold = Just 1,
                  pakcIgnoreUnlabeled = Nothing
                }
      encode metric
        `jsonEquals` "{\"precision_at_k\":{\"relevant_rating_threshold\":1}}"

    it "omits all-Nothing option records down to an empty inner object" $ do
      let metric =
            RankEvalPrecisionAtK
              RankEvalPrecisionAtKOptions
                { pakcRelevantRatingThreshold = Nothing,
                  pakcIgnoreUnlabeled = Nothing
                }
      encode metric `jsonEquals` "{\"precision_at_k\":{}}"

  describe "RankEvalRequest ToJSON" $ do
    it "renders a minimal request with no optional fields" $ do
      let search = mkSearch (Just (MatchAllQuery Nothing)) Nothing
          spec' =
            RankEvalSpec
              { resId = "all",
                resRequest = search,
                resRatings = [],
                resSummaryFields = Nothing,
                resIgnoreUnlabeled = Nothing
              }
          req =
            RankEvalRequest
              { rerRequests = spec' :| [],
                rerMetric =
                  RankEvalMeanReciprocalRank
                    RankEvalMeanReciprocalRankOptions
                      { mrrcK = Nothing,
                        mrrcRelevantRatingThreshold = Nothing,
                        mrrcIgnoreUnlabeled = Nothing
                      },
                rerMaxConcurrentSearches = Nothing
              }
      -- We check structural pieces rather than the full JSON since
      -- the embedded Search renders many optional keys itself.
      let Just (Object o) = decode (encode req)
      X.lookup "requests" o `shouldSatisfy` isJust
      X.lookup "metric" o `shouldSatisfy` isJust
      -- max_concurrent_searches should be elided when Nothing.
      X.lookup "max_concurrent_searches" o `shouldBe` Nothing

    it "renders max_concurrent_searches when set" $ do
      let search = mkSearch (Just (MatchAllQuery Nothing)) Nothing
          spec' =
            RankEvalSpec
              { resId = "x",
                resRequest = search,
                resRatings = [],
                resSummaryFields = Nothing,
                resIgnoreUnlabeled = Nothing
              }
          req =
            RankEvalRequest
              { rerRequests = spec' :| [],
                rerMetric =
                  RankEvalPrecisionAtK
                    RankEvalPrecisionAtKOptions
                      { pakcRelevantRatingThreshold = Nothing,
                        pakcIgnoreUnlabeled = Nothing
                      },
                rerMaxConcurrentSearches = Just 4
              }
      let Just (Object o) = decode (encode req)
      X.lookup "max_concurrent_searches" o `shouldSatisfy` isJust

    it "renders a RankEvalRating as {_index, _id, rating}" $ do
      let ix = [qqIndexName|movies|]
      encode (RankEvalRating ix (DocId "tt0") 1)
        `jsonEquals` "{\"_index\":\"movies\",\"_id\":\"tt0\",\"rating\":1}"

  describe "RankEvalResponse FromJSON" $ do
    it "decodes the canonical ES example, preserving metric_score and the spec id key" $ do
      let Just (decoded :: RankEvalResponse) = decode sampleRankEvalResponse
      rersMetricScore decoded `shouldBe` 0.5
      M.lookup "soccer_query" (rersDetails decoded) `shouldSatisfy` isJust

    it "decodes the per-spec result inside details, including hits and unrated_docs" $ do
      let Just (decoded :: RankEvalResponse) = decode sampleRankEvalResponse
      case M.lookup "soccer_query" (rersDetails decoded) of
        Nothing -> expectationFailure "expected a soccer_query entry in details"
        Just result -> do
          rerMetricScore result `shouldBe` 0.5
          length (rerUnratedDocs result) `shouldBe` 1
          length (rerHits result) `shouldBe` 1
          case rerHits result of
            [hit] -> do
              let DocId docIdValue = hitDocId (rhhHit hit)
              docIdValue `shouldBe` "tt1979320"
              rhhRating hit `shouldBe` Just 1
            other ->
              expectationFailure $ "expected a single hit, got " <> show other

    it "decodes an empty details object as an empty map" $ do
      let Just (decoded :: RankEvalResponse) =
            decode
              "{\"metric_score\": 0.0, \"details\": {}, \"failures\": []}"
      rersDetails decoded `shouldBe` mempty

    it "decodes a missing failures array as the empty list" $ do
      let Just (decoded :: RankEvalResponse) =
            decode
              "{\"metric_score\": 0.0, \"details\": {}}"
      rersFailures decoded `shouldBe` []

  describe "evaluateRank request envelope" $ do
    let metric =
          RankEvalMeanReciprocalRank
            RankEvalMeanReciprocalRankOptions
              { mrrcK = Nothing,
                mrrcRelevantRatingThreshold = Nothing,
                mrrcIgnoreUnlabeled = Nothing
              }
        search = mkSearch (Just (MatchAllQuery Nothing)) Nothing
        req' =
          RankEvalRequest
            { rerRequests =
                RankEvalSpec
                  { resId = "q",
                    resRequest = search,
                    resRatings = [],
                    resSummaryFields = Nothing,
                    resIgnoreUnlabeled = Nothing
                  }
                  :| [],
              rerMetric = metric,
              rerMaxConcurrentSearches = Nothing
            }

    it "evaluateRank targets /{index}/_rank_eval with no query parameters" $ do
      let req = Common.evaluateRank testIndex req'
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` [ unIndexName testIndex,
                     "_rank_eval"
                   ]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "evaluateRank uses POST and carries an encoded body" $ do
      let req = Common.evaluateRank testIndex req'
      bhRequestBody req `shouldSatisfy` isJust
      bhRequestMethod req `shouldBe` "POST"

    it "evaluateRankWith (Just [i1, i2]) joins the indices with a comma" $ do
      let other = [qqIndexName|bloodhound-rankeval-other|]
          req =
            Common.evaluateRankWith
              (Just [testIndex, other])
              defaultRankEvalOptions
              req'
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` [ unIndexName testIndex <> "," <> unIndexName other,
                     "_rank_eval"
                   ]

    it "evaluateRankWith Nothing targets /_all/_rank_eval" $ do
      let req = Common.evaluateRankWith Nothing defaultRankEvalOptions req'
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_all", "_rank_eval"]

    it "evaluateRankWith forwards options as query parameters" $ do
      let req =
            Common.evaluateRankWith
              (Just [testIndex])
              defaultRankEvalOptions
                { reoIgnoreUnavailable = Just True,
                  reoSearchType = Just SearchTypeQueryThenFetch
                }
              req'
      normalize (getRawEndpointQueries (bhRequestEndpoint req))
        `shouldBe` [ ("ignore_unavailable", Just "true"),
                     ("search_type", Just "query_then_fetch")
                   ]

  -- ----------------------------------------------------------------
  -- Live integration: only meaningful when a backend is reachable.
  describe "evaluateRank (integration)" $ do
    it "returns a finite metric_score and surfaces the spec id in details" $
      withTestEnv $ do
        _ <- insertData
        let search = mkSearch (Just (MatchAllQuery Nothing)) Nothing
            spec' =
              RankEvalSpec
                { resId = "match_all",
                  resRequest = search,
                  resRatings =
                    [ RankEvalRating testIndex (DocId "1") 1
                    ],
                  resSummaryFields = Nothing,
                  resIgnoreUnlabeled = Nothing
                }
            req =
              RankEvalRequest
                { rerRequests = spec' :| [],
                  rerMetric =
                    RankEvalMeanReciprocalRank
                      RankEvalMeanReciprocalRankOptions
                        { mrrcK = Just 10,
                          mrrcRelevantRatingThreshold = Just 1,
                          mrrcIgnoreUnlabeled = Nothing
                        },
                  rerMaxConcurrentSearches = Nothing
                }
        result <- tryPerformBHRequest $ Common.evaluateRank testIndex req
        case result of
          Left e ->
            liftIO $
              expectationFailure $
                "expected a successful rank_eval, got EsError: " <> show e
          Right resp ->
            liftIO $ do
              rersMetricScore resp `shouldSatisfy` (\x -> not (isNaN x || isInfinite x))
              M.lookup "match_all" (rersDetails resp) `shouldSatisfy` isJust

    it "evaluateRankWith surfaces an EsError for a missing index without ignore_unavailable" $ do
      let missing = [qqIndexName|bloodhound-missing-index-rankeval-spec|]
          search = mkSearch (Just (MatchAllQuery Nothing)) Nothing
          spec' =
            RankEvalSpec
              { resId = "x",
                resRequest = search,
                resRatings = [],
                resSummaryFields = Nothing,
                resIgnoreUnlabeled = Nothing
              }
          req =
            RankEvalRequest
              { rerRequests = spec' :| [],
                rerMetric =
                  RankEvalPrecisionAtK
                    RankEvalPrecisionAtKOptions
                      { pakcRelevantRatingThreshold = Nothing,
                        pakcIgnoreUnlabeled = Nothing
                      },
                rerMaxConcurrentSearches = Nothing
              }
      outcome <-
        withTestEnv $
          tryEsError
            ( performBHRequest $
                Common.evaluateRankWith
                  (Just [missing])
                  defaultRankEvalOptions
                  req
            )
      case outcome of
        Left _ -> pure ()
        Right _ -> expectationFailure "expected EsError for missing index, got success"
