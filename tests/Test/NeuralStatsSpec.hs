{-# LANGUAGE OverloadedStrings #-}

module Test.NeuralStatsSpec (spec) where

import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as Map
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import Database.Bloodhound.OpenSearch3.Types
import TestsUtils.Import
import Prelude

-- | A representative three-section response body for
-- @GET /_plugins/_neural/stats@. The stat-name set is plugin-version
-- dependent, so we exercise a small subset drawn from the OS 3.x plugin
-- source (RestNeuralStatsAction + NeuralStatsResponse). Section bodies are
-- arbitrary nested JSON; we deliberately round-trip them as 'Value' rather
-- than modelling individual stats.
sampleFullResponse :: LBS.ByteString
sampleFullResponse =
  "{\
  \  \"info\": {\
  \    \"cluster_version\": \"3.3.0\",\
  \    \"processors\": {\
  \      \"ingest\": { \"text_embedding_processors_in_pipelines\": 1 }\
  \    }\
  \  },\
  \  \"all_nodes\": {\
  \    \"processors\": {\
  \      \"ingest\": { \"text_embedding_executions\": { \"count\": 7 } }\
  \    }\
  \  },\
  \  \"nodes\": {\
  \    \"AaaBbbCccDddEeeFffGgHh\": {\
  \      \"processors\": {\
  \        \"ingest\": { \"text_embedding_executions\": { \"count\": 7 } }\
  \      }\
  \    }\
  \  }\
  \}"

-- | A response carrying only the @info@ section. The other two sections are
-- independently toggled by the request's @include_all_nodes@ and
-- @include_individual_nodes@ flags; the decoder must accept their absence.
sampleInfoOnlyResponse :: LBS.ByteString
sampleInfoOnlyResponse =
  "{\
  \  \"info\": {\
  \    \"cluster_version\": \"3.3.0\"\
  \  }\
  \}"

-- | A response carrying only the @nodes@ section with two nodes. Verifies the
-- per-node map is decoded as 'Map.Map Text Value' without losing entries.
sampleNodesOnlyResponse :: LBS.ByteString
sampleNodesOnlyResponse =
  "{\
  \  \"nodes\": {\
  \    \"nodeOneIdTwentyTwoC00\": {\
  \      \"processors\": { \"ingest\": { \"text_embedding_executions\": { \"count\": 3 } } }\
  \    },\
  \    \"nodeTwoIdTwentyTwoC00X\": {\
  \      \"processors\": { \"ingest\": { \"text_embedding_executions\": { \"count\": 4 } } }\
  \    }\
  \  }\
  \}"

spec :: Spec
spec = describe "Neural Stats API" $ do
  describe "NeuralNodeId / NeuralStatName JSON" $ do
    it "NeuralNodeId round-trips as a bare JSON string" $ do
      encode (NeuralNodeId "node-id-22-chars-000") `shouldBe` "\"node-id-22-chars-000\""
      decode "\"abc\"" `shouldBe` Just (NeuralNodeId "abc")

    it "NeuralStatName round-trips as a bare JSON string" $ do
      encode (NeuralStatName "text_embedding_executions")
        `shouldBe` "\"text_embedding_executions\""
      decode "\"hybrid_query_requests\""
        `shouldBe` Just (NeuralStatName "hybrid_query_requests")

  describe "NeuralStats JSON" $ do
    it "decodes a fully-populated three-section response" $ do
      let Just decoded = decode sampleFullResponse :: Maybe NeuralStats
      neuralStatsInfo decoded `shouldSatisfy` isJust
      neuralStatsAllNodes decoded `shouldSatisfy` isJust
      neuralStatsNodes decoded `shouldSatisfy` isJust

    it "decodes the per-node map with the right number of entries" $ do
      let Just decoded = decode sampleFullResponse :: Maybe NeuralStats
          Just nodesMap = neuralStatsNodes decoded
      Map.size nodesMap `shouldBe` 1
      Map.member "AaaBbbCccDddEeeFffGgHh" nodesMap `shouldBe` True

    it "decodes an info-only response (missing sections become Nothing)" $ do
      let Just decoded = decode sampleInfoOnlyResponse :: Maybe NeuralStats
      neuralStatsInfo decoded `shouldSatisfy` isJust
      neuralStatsAllNodes decoded `shouldBe` Nothing
      neuralStatsNodes decoded `shouldBe` Nothing

    it "decodes a nodes-only response with multiple node IDs" $ do
      let Just decoded = decode sampleNodesOnlyResponse :: Maybe NeuralStats
          Just nodesMap = neuralStatsNodes decoded
      Map.size nodesMap `shouldBe` 2
      Map.member "nodeOneIdTwentyTwoC00" nodesMap `shouldBe` True
      Map.member "nodeTwoIdTwentyTwoC00X" nodesMap `shouldBe` True

    it "decodes an empty object as all-Nothing sections" $ do
      let Just decoded = decode "{}" :: Maybe NeuralStats
      neuralStatsInfo decoded `shouldBe` Nothing
      neuralStatsAllNodes decoded `shouldBe` Nothing
      neuralStatsNodes decoded `shouldBe` Nothing

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe NeuralStats
      decoded `shouldBe` Nothing

    it "rejects malformed JSON" $ do
      let decoded = decode "{ not json" :: Maybe NeuralStats
      decoded `shouldBe` Nothing

    it "round-trips a full body through ToJSON/FromJSON" $ do
      let Just decoded = decode sampleFullResponse :: Maybe NeuralStats
      (decode . encode) decoded `shouldBe` Just decoded

    it "round-trips a nodes-only body through ToJSON/FromJSON" $ do
      let Just decoded = decode sampleNodesOnlyResponse :: Maybe NeuralStats
      (decode . encode) decoded `shouldBe` Just decoded

    it "ToJSON omits Nothing sections (no null keys)" $ do
      let Just decoded = decode sampleInfoOnlyResponse :: Maybe NeuralStats
          encoded = LBS.toStrict (encode decoded)
      encoded `shouldSatisfy` not . BS.isInfixOf "\"all_nodes\""
      encoded `shouldSatisfy` not . BS.isInfixOf "\"nodes\""
      encoded `shouldSatisfy` BS.isInfixOf "\"info\""

    it "ToJSON omits info/all_nodes when only nodes is present" $ do
      let Just decoded = decode sampleNodesOnlyResponse :: Maybe NeuralStats
          encoded = LBS.toStrict (encode decoded)
      encoded `shouldSatisfy` not . BS.isInfixOf "\"info\""
      encoded `shouldSatisfy` not . BS.isInfixOf "\"all_nodes\""
      encoded `shouldSatisfy` BS.isInfixOf "\"nodes\""

  describe "getNeuralStats endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "GETs /_plugins/_neural/stats when given Nothing/Nothing" $ do
      let req = OS3Requests.getNeuralStats Nothing Nothing
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "stats"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_plugins/_neural/stats/{stat} when only the stat name is set" $ do
      let req =
            OS3Requests.getNeuralStats
              Nothing
              (Just (NeuralStatName "text_embedding_executions"))
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "stats", "text_embedding_executions"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_plugins/_neural/{nodeId}/stats when only the node id is set" $ do
      let req =
            OS3Requests.getNeuralStats
              (Just (NeuralNodeId "node-id-22-chars-000"))
              Nothing
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "node-id-22-chars-000", "stats"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_plugins/_neural/{nodeId}/stats/{stat} when both are set" $ do
      let req =
            OS3Requests.getNeuralStats
              (Just (NeuralNodeId "node-id-22-chars-000"))
              (Just (NeuralStatName "hybrid_query_requests"))
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` [ "_plugins",
                     "_neural",
                     "node-id-22-chars-000",
                     "stats",
                     "hybrid_query_requests"
                   ]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the GET method" $ do
      let req = OS3Requests.getNeuralStats Nothing Nothing
      bhRequestMethod req `shouldBe` "GET"

    it "does not attach a body (GET semantics)" $ do
      let req = OS3Requests.getNeuralStats Nothing Nothing
      bhRequestBody req `shouldBe` Nothing
