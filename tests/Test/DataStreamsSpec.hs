{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.DataStreamsSpec (spec) where

import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Int (Int64)
import Data.List (sort)
import qualified Database.Bloodhound.ElasticSearch7.Requests as ES7
import TestsUtils.Import
import Prelude

-- | Fixture mimicking the @GET /_data_stream@ response (two streams).
-- Adapted from the shape documented at
-- https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-apis.html#get-data-streams.
sampleListResponse :: LBS.ByteString
sampleListResponse =
  "{\
  \  \"data_streams\": [\
  \    {\
  \      \"name\": \"logs-foobar\",\
  \      \"timestamp_field\": { \"name\": \"@timestamp\" },\
  \      \"indices\": [\
  \        { \"index_name\": \".ds-logs-foobar-2024.01.01-000001\", \"index_uuid\": \"uuid-a\" }\
  \      ],\
  \      \"generation\": 1,\
  \      \"status\": \"GREEN\",\
  \      \"template\": \"logs-foobar-template\",\
  \      \"hidden\": false\
  \    },\
  \    {\
  \      \"name\": \"metrics-hidden\",\
  \      \"timestamp_field\": { \"name\": \"ts\" },\
  \      \"indices\": [],\
  \      \"generation\": 5,\
  \      \"status\": \"YELLOW\",\
  \      \"template\": \"metrics-template\",\
  \      \"ilm_policy\": \"logs-policy\",\
  \      \"hidden\": true\
  \    }\
  \  ]\
  \}"

-- | Fixture mimicking the @GET /_data_stream@ response when a stream is
-- missing the optional @ilm_policy@ field (the common case for streams
-- not backed by ILM).
sampleNoIlmPolicyResponse :: LBS.ByteString
sampleNoIlmPolicyResponse =
  "{\
  \  \"data_streams\": [\
  \    {\
  \      \"name\": \"plain-stream\",\
  \      \"timestamp_field\": { \"name\": \"@timestamp\" },\
  \      \"indices\": [],\
  \      \"generation\": 1,\
  \      \"status\": \"GREEN\",\
  \      \"template\": \"plain-template\",\
  \      \"hidden\": false\
  \    }\
  \  ]\
  \}"

streamName :: DataStream -> Text
streamName = (\(DataStreamName n) -> n) . dataStreamName

-- | Fixture mimicking the @GET /_data_stream/_stats@ response with a
-- single data stream. Adapted from the shape documented at
-- https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-apis.html#get-data-stream-stats.
sampleStatsResponse :: LBS.ByteString
sampleStatsResponse =
  "{\
  \  \"_shards\": { \"total\": 2, \"successful\": 2, \"skipped\": 0, \"failed\": 0 },\
  \  \"data_stream_count\": 1,\
  \  \"backing_indices\": 2,\
  \  \"total_store_size_bytes\": 786432,\
  \  \"total_store_size\": \"786kb\",\
  \  \"data_streams\": [\
  \    {\
  \      \"data_stream\": \"logs-foobar\",\
  \      \"backing_indices\": 2,\
  \      \"store_size_bytes\": 786432,\
  \      \"store_size\": \"786kb\",\
  \      \"maximum_timestamp\": 1716854400000\
  \    }\
  \  ]\
  \}"

spec :: Spec
spec = describe "Data Streams API" $ do
  describe "DataStream JSON" $ do
    it "decodes a single stream with all fields populated" $ do
      let decoded = decode "{ \"name\": \"ds\", \"timestamp_field\": { \"name\": \"@timestamp\" }, \"indices\": [], \"generation\": 1, \"status\": \"GREEN\", \"template\": \"tpl\", \"hidden\": false }" :: Maybe DataStream
      streamName <$> decoded `shouldBe` Just "ds"
      dataStreamGeneration <$> decoded `shouldBe` Just 1
      dataStreamStatus <$> decoded `shouldBe` Just Green
      dataStreamHidden <$> decoded `shouldBe` Just False
      dataStreamIlmPolicy <$> decoded `shouldBe` Just Nothing

    it "decodes ilm_policy when present" $ do
      let decoded = decode "{ \"name\": \"ds\", \"timestamp_field\": { \"name\": \"@timestamp\" }, \"indices\": [], \"generation\": 1, \"status\": \"GREEN\", \"template\": \"tpl\", \"ilm_policy\": \"my-policy\", \"hidden\": true }" :: Maybe DataStream
      dataStreamIlmPolicy <$> decoded `shouldBe` Just (Just "my-policy")
      dataStreamHidden <$> decoded `shouldBe` Just True

    it "round-trips through ToJSON/FromJSON" $ do
      let Just decoded = decode "{ \"name\": \"ds\", \"timestamp_field\": { \"name\": \"@timestamp\" }, \"indices\": [], \"generation\": 1, \"status\": \"GREEN\", \"template\": \"tpl\", \"hidden\": false }" :: Maybe DataStream
      (decode . encode) decoded `shouldBe` Just decoded

    it "rejects a body missing the required 'name' field" $ do
      let decoded = decode "{ \"generation\": 1 }" :: Maybe DataStream
      decoded `shouldBe` Nothing

    it "decodes DataStreamStatus variants" $ do
      decode "\"GREEN\"" `shouldBe` Just Green
      decode "\"YELLOW\"" `shouldBe` Just Yellow
      decode "\"RED\"" `shouldBe` Just Red
      (decode "\"purple\"" :: Maybe DataStreamStatus) `shouldBe` Nothing

  describe "GetDataStreamsResponse JSON" $ do
    it "decodes the list-all response with two streams" $ do
      let Just decoded = decode sampleListResponse :: Maybe GetDataStreamsResponse
      length (dataStreams decoded) `shouldBe` 2
      sort (map streamName (dataStreams decoded))
        `shouldBe` ["logs-foobar", "metrics-hidden"]

    it "preserves ilm_policy on the stream that has one" $ do
      let Just decoded = decode sampleListResponse :: Maybe GetDataStreamsResponse
          hiddenStream = head [s | s <- dataStreams decoded, streamName s == "metrics-hidden"]
      dataStreamIlmPolicy hiddenStream `shouldBe` Just "logs-policy"
      dataStreamHidden hiddenStream `shouldBe` True

    it "decodes the response missing ilm_policy as Nothing" $ do
      let Just decoded = decode sampleNoIlmPolicyResponse :: Maybe GetDataStreamsResponse
          [plainStream] = dataStreams decoded
      dataStreamIlmPolicy plainStream `shouldBe` Nothing

    it "decodes an empty data_streams array as the empty list" $ do
      let decoded = decode "{ \"data_streams\": [] }" :: Maybe GetDataStreamsResponse
      (dataStreams <$> decoded) `shouldBe` Just []

    it "rejects a top-level array (the response must be a keyed object)" $ do
      let decoded = decode "[]" :: Maybe GetDataStreamsResponse
      decoded `shouldBe` Nothing

    it "rejects malformed JSON" $ do
      let decoded = decode "{ this is not json" :: Maybe GetDataStreamsResponse
      decoded `shouldBe` Nothing

  describe "getDataStreams endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "GETs /_data_stream when given Nothing" $ do
      let req = ES7.getDataStreams Nothing
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream when given Just [] (empty list collapses to all)" $ do
      let req = ES7.getDataStreams (Just [])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/{name} when given a single-element list" $ do
      let req = ES7.getDataStreams (Just [DataStreamName "logs-foobar"])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs-foobar"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/{a,b,c} when given a multi-element list (comma-joined)" $ do
      let req = ES7.getDataStreams (Just [DataStreamName "a", DataStreamName "b", DataStreamName "c"])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "a,b,c"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "does not attach a body (GET semantics)" $ do
      let req = ES7.getDataStreams Nothing
      bhRequestBody req `shouldBe` Nothing

  describe "createDataStream endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "PUTs /_data_stream/{name} for the given data stream" $ do
      let req = ES7.createDataStream (DataStreamName "logs-foobar")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs-foobar"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the PUT method" $ do
      let req = ES7.createDataStream (DataStreamName "logs-foobar")
      bhRequestMethod req `shouldBe` "PUT"

    it "sends an empty body (ES derives the config from the index template)" $ do
      let req = ES7.createDataStream (DataStreamName "logs-foobar")
      bhRequestBody req `shouldBe` Just ""

  describe "deleteDataStream endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "DELETEs /_data_stream/{name} for the given data stream" $ do
      let req = ES7.deleteDataStream (DataStreamName "logs-foobar")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs-foobar"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the DELETE method" $ do
      let req = ES7.deleteDataStream (DataStreamName "logs-foobar")
      bhRequestMethod req `shouldBe` "DELETE"

    it "does not attach a body (DELETE semantics)" $ do
      let req = ES7.deleteDataStream (DataStreamName "logs-foobar")
      bhRequestBody req `shouldBe` Nothing

  describe "migrateToDataStream endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "POSTs /_data_stream/_migrate/{alias} for the given alias" $ do
      let req = ES7.migrateToDataStream (IndexAliasName [qqIndexName|logs-alias|])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "_migrate", "logs-alias"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the POST method" $ do
      let req = ES7.migrateToDataStream (IndexAliasName [qqIndexName|logs-alias|])
      bhRequestMethod req `shouldBe` "POST"

    it "sends an empty body (ES derives the config from the alias and its write index)" $ do
      let req = ES7.migrateToDataStream (IndexAliasName [qqIndexName|logs-alias|])
      bhRequestBody req `shouldBe` Just ""

  describe "promoteDataStream endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "POSTs /_data_stream/_promote/{name} for the given data stream" $ do
      let req = ES7.promoteDataStream (DataStreamName "logs-foobar")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "_promote", "logs-foobar"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the POST method" $ do
      let req = ES7.promoteDataStream (DataStreamName "logs-foobar")
      bhRequestMethod req `shouldBe` "POST"

    it "sends an empty body (ES promotes the stream in place)" $ do
      let req = ES7.promoteDataStream (DataStreamName "logs-foobar")
      bhRequestBody req `shouldBe` Just ""

  describe "DataStreamStat JSON" $ do
    it "decodes a stat with all fields populated" $ do
      let decoded = decode "{ \"data_stream\": \"logs-foobar\", \"backing_indices\": 2, \"store_size_bytes\": 786432, \"store_size\": \"786kb\", \"maximum_timestamp\": 1716854400000 }" :: Maybe DataStreamStat
      (dataStreamStatName <$> decoded) `shouldBe` Just (DataStreamName "logs-foobar")
      (dataStreamStatBackingIndices <$> decoded) `shouldBe` Just 2
      (dataStreamStatStoreSizeBytes <$> decoded) `shouldBe` Just (786432 :: Int64)
      (dataStreamStatStoreSize <$> decoded) `shouldBe` Just "786kb"
      (dataStreamStatMaximumTimestamp <$> decoded) `shouldBe` Just 1716854400000

    it "round-trips through ToJSON/FromJSON" $ do
      let Just decoded = decode "{ \"data_stream\": \"ds\", \"backing_indices\": 1, \"store_size_bytes\": 1024, \"store_size\": \"1kb\", \"maximum_timestamp\": 1700000000 }" :: Maybe DataStreamStat
      (decode . encode) decoded `shouldBe` Just decoded

    it "rejects a body missing the required 'data_stream' field" $ do
      let decoded = decode "{ \"backing_indices\": 1 }" :: Maybe DataStreamStat
      decoded `shouldBe` Nothing

    it "rejects a per-stream stat using 'name' instead of 'data_stream'" $ do
      let decoded = decode "{ \"name\": \"logs-foobar\", \"backing_indices\": 2, \"store_size_bytes\": 786432, \"store_size\": \"786kb\", \"maximum_timestamp\": 1716854400000 }" :: Maybe DataStreamStat
      decoded `shouldBe` Nothing

  describe "DataStreamStats JSON" $ do
    it "decodes the full response with one data stream" $ do
      let Just decoded = decode sampleStatsResponse :: Maybe DataStreamStats
      dataStreamStatsCount decoded `shouldBe` 1
      dataStreamStatsBackingIndices decoded `shouldBe` 2
      dataStreamStatsTotalStoreSizeBytes decoded `shouldBe` (786432 :: Int64)
      dataStreamStatsTotalStoreSize decoded `shouldBe` "786kb"
      length (dataStreamStatsDataStreams decoded) `shouldBe` 1

    it "decodes the _shards summary into a ShardResult" $ do
      let Just decoded = decode sampleStatsResponse :: Maybe DataStreamStats
      dataStreamStatsShards decoded `shouldBe` ShardResult 2 2 0 0

    it "preserves per-stream fields through decode" $ do
      let Just decoded = decode sampleStatsResponse :: Maybe DataStreamStats
          [stat] = dataStreamStatsDataStreams decoded
      dataStreamStatName stat `shouldBe` DataStreamName "logs-foobar"
      dataStreamStatStoreSize stat `shouldBe` "786kb"
      dataStreamStatMaximumTimestamp stat `shouldBe` 1716854400000

    it "decodes multiple data streams in the data_streams array" $ do
      let payload =
            "{ \"_shards\": { \"total\": 4, \"successful\": 4, \"skipped\": 0, \"failed\": 0 }"
              <> ", \"data_stream_count\": 2, \"backing_indices\": 4, \"total_store_size_bytes\": 1000, \"total_store_size\": \"1kb\""
              <> ", \"data_streams\": ["
              <> "  { \"data_stream\": \"a\", \"backing_indices\": 2, \"store_size_bytes\": 500, \"store_size\": \"500b\", \"maximum_timestamp\": 1 },"
              <> "  { \"data_stream\": \"b\", \"backing_indices\": 2, \"store_size_bytes\": 500, \"store_size\": \"500b\", \"maximum_timestamp\": 2 }"
              <> "] }"
          Just decoded = decode payload :: Maybe DataStreamStats
      length (dataStreamStatsDataStreams decoded) `shouldBe` 2
      sort (map (\s -> (\(DataStreamName n) -> n) (dataStreamStatName s)) (dataStreamStatsDataStreams decoded))
        `shouldBe` ["a", "b"]

    it "round-trips through ToJSON/FromJSON" $ do
      let Just decoded = decode sampleStatsResponse :: Maybe DataStreamStats
      (decode . encode) decoded `shouldBe` Just decoded

    it "decodes an empty data_streams array as the empty list" $ do
      let decoded = decode "{ \"_shards\": { \"total\": 0, \"successful\": 0, \"skipped\": 0, \"failed\": 0 }, \"data_stream_count\": 0, \"backing_indices\": 0, \"total_store_size_bytes\": 0, \"total_store_size\": \"0b\", \"data_streams\": [] }" :: Maybe DataStreamStats
      (dataStreamStatsDataStreams <$> decoded) `shouldBe` Just []

    it "rejects a response missing the _shards field" $ do
      let decoded = decode "{ \"data_stream_count\": 0, \"backing_indices\": 0, \"total_store_size_bytes\": 0, \"total_store_size\": \"0b\", \"data_streams\": [] }" :: Maybe DataStreamStats
      decoded `shouldBe` Nothing

    it "rejects a top-level array (the response must be a keyed object)" $ do
      let decoded = decode "[]" :: Maybe DataStreamStats
      decoded `shouldBe` Nothing

    it "rejects malformed JSON" $ do
      let decoded = decode "{ this is not json" :: Maybe DataStreamStats
      decoded `shouldBe` Nothing

  describe "getDataStreamStats endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "GETs /_data_stream/_stats when given Nothing" $ do
      let req = ES7.getDataStreamStats Nothing
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "_stats"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/_stats when given Just [] (empty list collapses to all)" $ do
      let req = ES7.getDataStreamStats (Just [])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "_stats"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/{name}/_stats when given a single-element list" $ do
      let req = ES7.getDataStreamStats (Just [DataStreamName "logs-foobar"])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs-foobar", "_stats"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/{a,b,c}/_stats when given a multi-element list (comma-joined)" $ do
      let req = ES7.getDataStreamStats (Just [DataStreamName "a", DataStreamName "b", DataStreamName "c"])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "a,b,c", "_stats"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "does not attach a body (GET semantics)" $ do
      let req = ES7.getDataStreamStats Nothing
      bhRequestBody req `shouldBe` Nothing
