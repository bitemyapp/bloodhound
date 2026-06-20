{-# LANGUAGE OverloadedStrings #-}

module Test.KnnStatsSpec (spec) where

import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as Map
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import Database.Bloodhound.OpenSearch3.Types
import TestsUtils.Import
import Prelude

-- | A representative response body for @GET /_plugins/_knn/stats@. The
-- stat-name set is plugin-version dependent, so we exercise a small subset
-- drawn from the OS 3.x k-NN plugin source (RestKnnStatsAction +
-- KnnStatsResponse). Per-node bodies are arbitrary nested JSON; we
-- deliberately round-trip them as 'Value' rather than modelling individual
-- stats.
sampleFullResponse :: LBS.ByteString
sampleFullResponse =
  "{\
  \  \"nodes\": {\
  \    \"AaaBbbCccDddEeeFffGgHh\": {\
  \      \"hit_count\": 42,\
  \      \"miss_count\": 7,\
  \      \"knn_query_cache_size\": 1024,\
  \      \"knn_query_cache_eviction_count\": 0\
  \    }\
  \  }\
  \}"

-- | A response carrying two nodes. Verifies the per-node map is decoded as
-- 'Map.Map Text Value' without losing entries.
sampleMultiNodeResponse :: LBS.ByteString
sampleMultiNodeResponse =
  "{\
  \  \"nodes\": {\
  \    \"nodeOneIdTwentyTwoC00\": {\
  \      \"hit_count\": 3,\
  \      \"miss_count\": 1\
  \    },\
  \    \"nodeTwoIdTwentyTwoC00X\": {\
  \      \"hit_count\": 4,\
  \      \"miss_count\": 2\
  \    }\
  \  }\
  \}"

spec :: Spec
spec = describe "k-NN Stats API" $ do
  describe "KnnNodeId / KnnStatName JSON" $ do
    it "KnnNodeId round-trips as a bare JSON string" $ do
      encode (KnnNodeId "node-id-22-chars-000") `shouldBe` "\"node-id-22-chars-000\""
      decode "\"abc\"" `shouldBe` Just (KnnNodeId "abc")

    it "KnnStatName round-trips as a bare JSON string" $ do
      encode (KnnStatName "hit_count") `shouldBe` "\"hit_count\""
      decode "\"miss_count\"" `shouldBe` Just (KnnStatName "miss_count")

  describe "KnnStats JSON" $ do
    it "decodes a fully-populated single-node response" $ do
      let Just decoded = decode sampleFullResponse :: Maybe KnnStats
      knnStatsNodes decoded `shouldSatisfy` isJust

    it "decodes the per-node map with the right number of entries" $ do
      let Just decoded = decode sampleFullResponse :: Maybe KnnStats
          Just nodesMap = knnStatsNodes decoded
      Map.size nodesMap `shouldBe` 1
      Map.member "AaaBbbCccDddEeeFffGgHh" nodesMap `shouldBe` True

    it "decodes a multi-node response without losing entries" $ do
      let Just decoded = decode sampleMultiNodeResponse :: Maybe KnnStats
          Just nodesMap = knnStatsNodes decoded
      Map.size nodesMap `shouldBe` 2
      Map.member "nodeOneIdTwentyTwoC00" nodesMap `shouldBe` True
      Map.member "nodeTwoIdTwentyTwoC00X" nodesMap `shouldBe` True

    it "decodes an empty object as all-Nothing sections" $ do
      let Just decoded = decode "{}" :: Maybe KnnStats
      knnStatsNodes decoded `shouldBe` Nothing

    it "decodes an empty nodes map" $ do
      let Just decoded = decode "{\"nodes\":{}}" :: Maybe KnnStats
          nodesMap = knnStatsNodes decoded
      nodesMap `shouldBe` Just Map.empty

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe KnnStats
      decoded `shouldBe` Nothing

    it "rejects a response where nodes is a non-object (array)" $ do
      let decoded = decode "{\"nodes\":[1,2,3]}" :: Maybe KnnStats
      decoded `shouldBe` Nothing

    it "rejects a response where nodes is a non-object (string)" $ do
      let decoded = decode "{\"nodes\":\"not-a-map\"}" :: Maybe KnnStats
      decoded `shouldBe` Nothing

    it "rejects malformed JSON" $ do
      let decoded = decode "{ not json" :: Maybe KnnStats
      decoded `shouldBe` Nothing

    it "round-trips a full body through ToJSON/FromJSON" $ do
      let Just decoded = decode sampleFullResponse :: Maybe KnnStats
      (decode . encode) decoded `shouldBe` Just decoded

    it "round-trips a multi-node body through ToJSON/FromJSON" $ do
      let Just decoded = decode sampleMultiNodeResponse :: Maybe KnnStats
      (decode . encode) decoded `shouldBe` Just decoded

    it "ToJSON omits the nodes key when it is Nothing (no null leakage)" $ do
      let Just decoded = decode "{}" :: Maybe KnnStats
          encoded = LBS.toStrict (encode decoded)
      encoded `shouldSatisfy` not . BS.isInfixOf "\"nodes\""

    it "ToJSON emits the nodes key when it is present" $ do
      let Just decoded = decode sampleFullResponse :: Maybe KnnStats
          encoded = LBS.toStrict (encode decoded)
      encoded `shouldSatisfy` BS.isInfixOf "\"nodes\""

  describe "getKnnStats endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "GETs /_plugins/_knn/stats when given Nothing/Nothing" $ do
      let req = OS3Requests.getKnnStats Nothing Nothing
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "stats"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_plugins/_knn/stats/{stat} when only the stat name is set" $ do
      let req =
            OS3Requests.getKnnStats
              Nothing
              (Just (KnnStatName "hit_count"))
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "stats", "hit_count"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_plugins/_knn/{nodeId}/stats when only the node id is set" $ do
      let req =
            OS3Requests.getKnnStats
              (Just (KnnNodeId "node-id-22-chars-000"))
              Nothing
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "node-id-22-chars-000", "stats"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_plugins/_knn/{nodeId}/stats/{stat} when both are set" $ do
      let req =
            OS3Requests.getKnnStats
              (Just (KnnNodeId "node-id-22-chars-000"))
              (Just (KnnStatName "miss_count"))
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` [ "_plugins",
                     "_knn",
                     "node-id-22-chars-000",
                     "stats",
                     "miss_count"
                   ]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the GET method" $ do
      let req = OS3Requests.getKnnStats Nothing Nothing
      bhRequestMethod req `shouldBe` "GET"

    it "does not attach a body (GET semantics)" $ do
      let req = OS3Requests.getKnnStats Nothing Nothing
      bhRequestBody req `shouldBe` Nothing
