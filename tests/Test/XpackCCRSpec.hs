{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns -Wno-x-partial #-}

module Test.XpackCCRSpec (spec) where

import Data.Aeson
import Data.ByteString.Lazy.Char8 qualified as LBS
import Database.Bloodhound.Common.Requests qualified as Requests
import TestsUtils.Import
import Prelude

-- | Sample @PUT /_ccr/auto_follow/{name}@ body, drawn from the ES 7.17
-- CCR docs.
sampleAutoFollowPutBody :: LBS.ByteString
sampleAutoFollowPutBody =
  "{\
  \  \"remote_cluster\": \"leader_cluster\",\
  \  \"leader_index_patterns\": [\"logs-*\"],\
  \  \"follow_index_pattern\": \"{{leader_index}}-follower\",\
  \  \"leader_index_exclusion_patterns\": [],\
  \  \"settings\": {\
  \    \"index.number_of_replicas\": 0\
  \  }\
  \}"

-- | Sample @GET /_ccr/auto_follow@ response: an object whose @patterns@
-- array carries one entry.
sampleAutoFollowListResponse :: LBS.ByteString
sampleAutoFollowListResponse =
  "{\
  \  \"patterns\": [\
  \    {\
  \      \"name\": \"logs-auto-follow\",\
  \      \"pattern\": {\
  \        \"remote_cluster\": \"leader_cluster\",\
  \        \"leader_index_patterns\": [\"logs-*\"],\
  \        \"follow_index_pattern\": \"{{leader_index}}-follower\"\
  \      }\
  \    }\
  \  ]\
  \}"

-- | Sample @POST /{index}/_ccr/follow@ body.
sampleFollowRequestBody :: LBS.ByteString
sampleFollowRequestBody =
  "{\
  \  \"remote_cluster\": \"leader_cluster\",\
  \  \"leader_index\": \"logs-2026-06-26\",\
  \  \"max_read_request_operation_count\": 5120\
  \}"

-- | Sample @GET /_ccr/stats@ response, mirroring the real ES 7.17 example
-- (auto-follow counters + nested @follow_stats.indices[].shards[]@).
sampleCCRStatsResponse :: LBS.ByteString
sampleCCRStatsResponse =
  "{\
  \  \"auto_follow_stats\": {\
  \    \"number_of_failed_follow_indices\": 0,\
  \    \"number_of_failed_remote_cluster_state_requests\": 0,\
  \    \"number_of_successful_follow_indices\": 1,\
  \    \"recent_auto_follow_errors\": [],\
  \    \"auto_followed_clusters\": []\
  \  },\
  \  \"follow_stats\": {\
  \    \"indices\": [\
  \      {\
  \        \"index\": \"follower_index\",\
  \        \"shards\": [\
  \          {\
  \            \"remote_cluster\": \"remote_cluster\",\
  \            \"leader_index\": \"leader_index\",\
  \            \"follower_index\": \"follower_index\",\
  \            \"shard_id\": 0,\
  \            \"leader_global_checkpoint\": 1024,\
  \            \"follower_global_checkpoint\": 768,\
  \            \"operations_read\": 896,\
  \            \"operations_written\": 832,\
  \            \"time_since_last_read_millis\": 8\
  \          }\
  \        ]\
  \      }\
  \    ]\
  \  }\
  \}"

-- | Sample @GET /{index}/_ccr/stats@ (follower stats) response.
sampleFollowStatsResponse :: LBS.ByteString
sampleFollowStatsResponse =
  "{\
  \  \"indices\": [\
  \    {\
  \      \"index\": \"follower_index\",\
  \      \"shards\": [\
  \        {\
  \          \"remote_cluster\": \"remote_cluster\",\
  \          \"leader_index\": \"leader_index\",\
  \          \"follower_index\": \"follower_index\",\
  \          \"shard_id\": 0,\
  \          \"leader_global_checkpoint\": 1024,\
  \          \"follower_global_checkpoint\": 768,\
  \          \"operations_read\": 896\
  \        }\
  \      ]\
  \    }\
  \  ]\
  \}"

spec :: Spec
spec = describe "Cross-Cluster Replication (CCR) API" $ do
  -- ----------------------------------------------------------------
  -- JSON round-trip tests (no ES required).
  -- ----------------------------------------------------------------
  describe "AutoFollowPatternName JSON" $ do
    it "round-trips as a bare JSON string" $ do
      let Just decoded = decode "\"my-pattern\"" :: Maybe AutoFollowPatternName
      unAutoFollowPatternName decoded `shouldBe` "my-pattern"
      encode (AutoFollowPatternName "my-pattern") `shouldBe` "\"my-pattern\""

    it "rejects a non-string value" $
      (decode "42" :: Maybe AutoFollowPatternName) `shouldBe` Nothing

  describe "AutoFollowPattern JSON (PUT body)" $ do
    it "encodes the carried Value verbatim (no wrapping)" $ do
      let Just body = decode sampleAutoFollowPutBody :: Maybe Value
          encoded = encode (AutoFollowPattern body)
      encoded `shouldBe` encode body

    it "decodes a JSON object" $
      (decode sampleAutoFollowPutBody :: Maybe AutoFollowPattern)
        `shouldNotBe` Nothing

    it "rejects a non-object value" $
      (decode "42" :: Maybe AutoFollowPattern) `shouldBe` Nothing

  describe "AutoFollowPatterns JSON (GET response)" $ do
    it "unwraps the patterns array on decode" $ do
      let Just (ps :: AutoFollowPatterns) = decode sampleAutoFollowListResponse
      length (unAutoFollowPatterns ps) `shouldBe` 1
      let info = head (unAutoFollowPatterns ps)
      unAutoFollowPatternName (autoFollowPatternInfoName info)
        `shouldBe` "logs-auto-follow"

    it "round-trips through encode/decode" $ do
      let Just (original :: AutoFollowPatterns) = decode sampleAutoFollowListResponse
          reDecoded = decode (encode original) :: Maybe AutoFollowPatterns
      Just original `shouldBe` reDecoded

    it "decodes an empty patterns list" $ do
      let Just (ps :: AutoFollowPatterns) = decode "{\"patterns\":[]}"
      unAutoFollowPatterns ps `shouldBe` []

  describe "FollowRequest JSON (POST body)" $ do
    it "encodes the carried Value verbatim" $ do
      let Just body = decode sampleFollowRequestBody :: Maybe Value
          encoded = encode (FollowRequest body)
      encoded `shouldBe` encode body

    it "rejects a non-object value" $
      (decode "\"oops\"" :: Maybe FollowRequest) `shouldBe` Nothing

  describe "ForgetFollowerRequest JSON" $ do
    it "round-trips an object verbatim" $ do
      let v = object ["follower_cluster" .= String "fc", "follower_index" .= String "fi"]
          encoded = encode (ForgetFollowerRequest v)
      -- Compare decoded Values, not raw bytes: aeson does not guarantee
      -- object key order, so a byte-for-byte assertion would be fragile.
      decode encoded `shouldBe` Just v
      (decode encoded :: Maybe ForgetFollowerRequest) `shouldNotBe` Nothing

  describe "CCRStats JSON (GET /_ccr/stats)" $ do
    it "parses the full response" $ do
      let Just (stats :: CCRStats) = decode sampleCCRStatsResponse
      ccrStatsAutoFollowStats stats `shouldNotBe` Nothing
      ccrStatsFollowStats stats `shouldNotBe` Nothing
      let Just afs = ccrStatsAutoFollowStats stats
      ccrAutoFollowStatsNumberOfSuccessfulFollowIndices afs
        `shouldBe` Just 1
      ccrAutoFollowStatsRecentAutoFollowErrors afs `shouldNotBe` Nothing

    it "round-trips through encode/decode" $ do
      let Just (original :: CCRStats) = decode sampleCCRStatsResponse
          reDecoded = decode (encode original) :: Maybe CCRStats
      Just original `shouldBe` reDecoded

    it "tolerates a missing auto_follow_stats field" $ do
      let Just (stats :: CCRStats) = decode "{}"
      ccrStatsAutoFollowStats stats `shouldBe` Nothing

  describe "CCRFollowStats JSON (GET /{index}/_ccr/stats)" $ do
    it "unwraps the indices array and parses nested shards" $ do
      let Just (fs :: CCRFollowStats) = decode sampleFollowStatsResponse
      length (unCCRFollowStats fs) `shouldBe` 1
      let entry = head (unCCRFollowStats fs)
      ccrFollowIndexStatsIndex entry `shouldBe` Just "follower_index"
      length (ccrFollowIndexStatsShards entry) `shouldBe` 1
      let shard = head (ccrFollowIndexStatsShards entry)
      ccrFollowShardStatsShardId shard `shouldBe` Just 0
      ccrFollowShardStatsRemoteCluster shard `shouldBe` Just "remote_cluster"
      ccrFollowShardStatsOperationsRead shard `shouldBe` Just 896
      ccrFollowShardStatsLeaderGlobalCheckpoint shard `shouldBe` Just 1024

    it "round-trips through encode/decode" $ do
      let Just (original :: CCRFollowStats) = decode sampleFollowStatsResponse
          reDecoded = decode (encode original) :: Maybe CCRFollowStats
      Just original `shouldBe` reDecoded

  describe "CCRFollowIndexStats tolerates partial input" $ do
    it "decodes with only the index field present (shards default to [])" $ do
      let Just (entry :: CCRFollowIndexStats) =
            decode "{\"index\":\"only-index\"}"
      ccrFollowIndexStatsIndex entry `shouldBe` Just "only-index"
      ccrFollowIndexStatsShards entry `shouldBe` []

    it "decodes a shard-level entry ignoring unknown telemetry fields" $ do
      let Just (shard :: CCRFollowShardStats) =
            decode "{\"shard_id\":3,\"read_exceptions\":[],\"write_buffer_size_in_bytes\":2048}"
      ccrFollowShardStatsShardId shard `shouldBe` Just 3
      ccrFollowShardStatsOperationsRead shard `shouldBe` Nothing

  -- ----------------------------------------------------------------
  -- Endpoint shape tests (BHRequest, no ES required).
  -- ----------------------------------------------------------------
  describe "Endpoint shapes" $ do
    let patternName = AutoFollowPatternName "logs-auto-follow"
        indexName = [qqIndexName|logs-2026-06-26-follower|]
        patternBody =
          AutoFollowPattern $
            object ["remote_cluster" .= String "leader_cluster"]
        followBody =
          FollowRequest $
            object ["remote_cluster" .= String "leader_cluster"]
        forgetBody =
          ForgetFollowerRequest $
            object ["follower_cluster" .= String "fc"]

    it "putCCRAutoFollowPattern PUTs /_ccr/auto_follow/{name} with a body" $ do
      let req = Requests.putCCRAutoFollowPattern patternName patternBody
      bhRequestMethod req `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_ccr", "auto_follow", "logs-auto-follow"]
      bhRequestBody req `shouldNotBe` Nothing

    it "deleteCCRAutoFollowPattern DELETEs /_ccr/auto_follow/{name} with no body" $ do
      let req = Requests.deleteCCRAutoFollowPattern patternName
      bhRequestMethod req `shouldBe` "DELETE"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_ccr", "auto_follow", "logs-auto-follow"]
      bhRequestBody req `shouldBe` Nothing

    it "getCCRAutoFollowPatterns GETs /_ccr/auto_follow with no body" $ do
      let req = Requests.getCCRAutoFollowPatterns
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_ccr", "auto_follow"]
      bhRequestBody req `shouldBe` Nothing

    it "createCCRFollowerIndex POSTs /{index}/_ccr/follow with a body" $ do
      let req = Requests.createCCRFollowerIndex indexName followBody
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["logs-2026-06-26-follower", "_ccr", "follow"]
      bhRequestBody req `shouldNotBe` Nothing

    it "unfollowCCRIndex POSTs /{index}/_ccr/unfollow with an empty body" $ do
      let req = Requests.unfollowCCRIndex indexName
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["logs-2026-06-26-follower", "_ccr", "unfollow"]
      bhRequestBody req `shouldBe` Just ""

    it "forgetCCRFollower POSTs /{index}/_ccr/forget_follower with a body" $ do
      let req = Requests.forgetCCRFollower indexName forgetBody
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["logs-2026-06-26-follower", "_ccr", "forget_follower"]
      bhRequestBody req `shouldNotBe` Nothing

    it "getCCRStats GETs /_ccr/stats with no body" $ do
      let req = Requests.getCCRStats
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_ccr", "stats"]
      bhRequestBody req `shouldBe` Nothing

    it "getCCRFollowerStats GETs /{index}/_ccr/stats with no body" $ do
      let req = Requests.getCCRFollowerStats indexName
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["logs-2026-06-26-follower", "_ccr", "stats"]
      bhRequestBody req `shouldBe` Nothing
