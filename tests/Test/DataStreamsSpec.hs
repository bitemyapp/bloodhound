{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.DataStreamsSpec (spec) where

import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Int (Int64)
import Data.List (isInfixOf, sort)
import qualified Database.Bloodhound.ElasticSearch7.Requests as ES7
import qualified Database.Bloodhound.ElasticSearch8.Requests as ES8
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

    it "decodes a stream carrying a lowercase / degenerate status through the full record" $ do
      let decoded = decode "{ \"name\": \"ds\", \"timestamp_field\": { \"name\": \"@timestamp\" }, \"indices\": [], \"generation\": 1, \"status\": \"unknown\", \"template\": \"tpl\", \"hidden\": false }" :: Maybe DataStream
      dataStreamStatus <$> decoded `shouldBe` Just Unknown

    it "decodes DataStreamStatus variants (uppercase)" $ do
      decode "\"GREEN\"" `shouldBe` Just Green
      decode "\"YELLOW\"" `shouldBe` Just Yellow
      decode "\"RED\"" `shouldBe` Just Red

    it "decodes DataStreamStatus variants (lowercase)" $ do
      decode "\"green\"" `shouldBe` Just Green
      decode "\"yellow\"" `shouldBe` Just Yellow
      decode "\"red\"" `shouldBe` Just Red

    it "decodes unknown/unavailable health states" $ do
      decode "\"unknown\"" `shouldBe` Just Unknown
      decode "\"unavailable\"" `shouldBe` Just Unavailable

    it "round-trips Unknown and Unavailable" $ do
      (decode . encode) Unknown `shouldBe` Just Unknown
      (decode . encode) Unavailable `shouldBe` Just Unavailable

    it "still rejects truly invalid status values" $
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
      (dataStreamStatStoreSize <$> decoded) `shouldBe` Just (Just "786kb")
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

    it "decodes a stat missing the human-only 'store_size' as Nothing (human=false)" $ do
      let decoded = decode "{ \"data_stream\": \"ds\", \"backing_indices\": 1, \"store_size_bytes\": 1024, \"maximum_timestamp\": 1700000000 }" :: Maybe DataStreamStat
      dataStreamStatStoreSize <$> decoded `shouldBe` Just Nothing
      (dataStreamStatStoreSizeBytes <$> decoded) `shouldBe` Just (1024 :: Int64)

    it "decodes a stat whose 'store_size' is explicitly null as Nothing" $ do
      let decoded = decode "{ \"data_stream\": \"ds\", \"backing_indices\": 1, \"store_size_bytes\": 1024, \"store_size\": null, \"maximum_timestamp\": 1700000000 }" :: Maybe DataStreamStat
      dataStreamStatStoreSize <$> decoded `shouldBe` Just Nothing

    it "round-trips a stat without store_size (encodes the field as null)" $ do
      let Just decoded = decode "{ \"data_stream\": \"ds\", \"backing_indices\": 1, \"store_size_bytes\": 1024, \"maximum_timestamp\": 1700000000 }" :: Maybe DataStreamStat
      (decode . encode) decoded `shouldBe` Just decoded
      LBS.unpack (encode decoded) `shouldSatisfy` isInfixOf "\"store_size\":null"

  describe "DataStreamStats JSON" $ do
    it "decodes the full response with one data stream" $ do
      let Just decoded = decode sampleStatsResponse :: Maybe DataStreamStats
      dataStreamStatsCount decoded `shouldBe` 1
      dataStreamStatsBackingIndices decoded `shouldBe` 2
      dataStreamStatsTotalStoreSizeBytes decoded `shouldBe` (786432 :: Int64)
      dataStreamStatsTotalStoreSize decoded `shouldBe` Just "786kb"
      length (dataStreamStatsDataStreams decoded) `shouldBe` 1

    it "decodes the _shards summary into a ShardResult" $ do
      let Just decoded = decode sampleStatsResponse :: Maybe DataStreamStats
      dataStreamStatsShards decoded `shouldBe` ShardResult 2 2 0 0

    it "preserves per-stream fields through decode" $ do
      let Just decoded = decode sampleStatsResponse :: Maybe DataStreamStats
          [stat] = dataStreamStatsDataStreams decoded
      dataStreamStatName stat `shouldBe` DataStreamName "logs-foobar"
      dataStreamStatStoreSize stat `shouldBe` Just "786kb"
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

    it "decodes a response missing the human-only 'total_store_size' as Nothing (human=false)" $ do
      let payload =
            "{ \"_shards\": { \"total\": 1, \"successful\": 1, \"skipped\": 0, \"failed\": 0 }"
              <> ", \"data_stream_count\": 0, \"backing_indices\": 0, \"total_store_size_bytes\": 0, \"data_streams\": [] }"
          Just decoded = decode payload :: Maybe DataStreamStats
      dataStreamStatsTotalStoreSize decoded `shouldBe` Nothing
      dataStreamStatsTotalStoreSizeBytes decoded `shouldBe` (0 :: Int64)

    it "round-trips a response without total_store_size (encodes the field as null)" $ do
      let payload =
            "{ \"_shards\": { \"total\": 1, \"successful\": 1, \"skipped\": 0, \"failed\": 0 }"
              <> ", \"data_stream_count\": 0, \"backing_indices\": 0, \"total_store_size_bytes\": 0, \"data_streams\": [] }"
          Just decoded = decode payload :: Maybe DataStreamStats
      (decode . encode) decoded `shouldBe` Just decoded
      LBS.unpack (encode decoded) `shouldSatisfy` isInfixOf "\"total_store_size\":null"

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

  -- ============================================================
  -- Data Stream Lifecycle (ES 8.x+, back-filled to ES 7.17.x)
  -- ============================================================

  describe "DataStreamLifecycleDownsampling JSON" $ do
    it "decodes a fully-populated downsampling entry" $ do
      let decoded = decode "{ \"after\": \"10d\", \"fixed_interval\": \"1h\" }" :: Maybe DataStreamLifecycleDownsampling
      dataStreamLifecycleDownsamplingAfter <$> decoded `shouldBe` Just (Just "10d")
      dataStreamLifecycleDownsamplingFixedInterval <$> decoded `shouldBe` Just (Just "1h")

    it "decodes an empty object as both fields Nothing" $ do
      let decoded = decode "{}" :: Maybe DataStreamLifecycleDownsampling
      decoded `shouldBe` Just (DataStreamLifecycleDownsampling Nothing Nothing)

    it "round-trips through ToJSON/FromJSON" $ do
      let Just decoded = decode "{ \"after\": \"10d\", \"fixed_interval\": \"1h\" }" :: Maybe DataStreamLifecycleDownsampling
      (decode . encode) decoded `shouldBe` Just decoded

    it "omits Nothing fields on encode (clean wire form)" $ do
      let value = DataStreamLifecycleDownsampling (Just "10d") Nothing
      encode value `shouldBe` "{\"after\":\"10d\"}"

  describe "DataStreamLifecycleDownsamplingMethod JSON" $ do
    it "decodes aggregate" $ decode "\"aggregate\"" `shouldBe` Just DslDownsamplingAggregate
    it "decodes last_value" $ decode "\"last_value\"" `shouldBe` Just DslDownsamplingLastValue
    it "rejects an unknown method" $ (decode "\"average\"" :: Maybe DataStreamLifecycleDownsamplingMethod) `shouldBe` Nothing
    it "round-trips both variants" $ do
      (decode . encode) DslDownsamplingAggregate `shouldBe` Just DslDownsamplingAggregate
      (decode . encode) DslDownsamplingLastValue `shouldBe` Just DslDownsamplingLastValue

  describe "DataStreamLifecycle JSON" $ do
    it "decodes a fully-populated lifecycle" $ do
      let payload =
            "{ \"data_retention\": \"30d\""
              <> ", \"enabled\": true"
              <> ", \"downsampling\": [{ \"after\": \"10d\", \"fixed_interval\": \"1h\" }]"
              <> ", \"downsampling_method\": \"aggregate\" }"
          Just decoded = decode payload :: Maybe DataStreamLifecycle
      dataStreamLifecycleDataRetention decoded `shouldBe` Just "30d"
      dataStreamLifecycleEnabled decoded `shouldBe` Just True
      dataStreamLifecycleDownsampling decoded `shouldBe` Just [DataStreamLifecycleDownsampling (Just "10d") (Just "1h")]
      dataStreamLifecycleDownsamplingMethod decoded `shouldBe` Just DslDownsamplingAggregate

    it "decodes an empty object as the all-Nothing lifecycle" $ do
      let decoded = decode "{}" :: Maybe DataStreamLifecycle
      decoded `shouldBe` Just (DataStreamLifecycle Nothing Nothing Nothing Nothing Nothing Nothing)

    it "decodes data_retention-only as the rest Nothing" $ do
      let decoded = decode "{ \"data_retention\": \"7d\" }" :: Maybe DataStreamLifecycle
      dataStreamLifecycleDataRetention <$> decoded `shouldBe` Just (Just "7d")
      dataStreamLifecycleEnabled <$> decoded `shouldBe` Just Nothing

    it "round-trips a fully-populated lifecycle" $ do
      let Just decoded = decode "{ \"data_retention\": \"30d\", \"enabled\": true, \"downsampling\": [{ \"after\": \"10d\", \"fixed_interval\": \"1h\" }], \"downsampling_method\": \"aggregate\" }" :: Maybe DataStreamLifecycle
      (decode . encode) decoded `shouldBe` Just decoded

    it "omits Nothing fields on encode (clean PUT body)" $ do
      let value = DataStreamLifecycle (Just "7d") Nothing Nothing Nothing Nothing Nothing
      encode value `shouldBe` "{\"data_retention\":\"7d\"}"

    it "encodes the all-Nothing lifecycle as an empty object" $ do
      encode (DataStreamLifecycle Nothing Nothing Nothing Nothing Nothing Nothing) `shouldBe` "{}"

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe DataStreamLifecycle
      decoded `shouldBe` Nothing

  describe "DataStreamLifecycleInfo JSON" $ do
    it "decodes a managed stream with a populated lifecycle" $ do
      let payload =
            "{ \"name\": \"logs-app\""
              <> ", \"lifecycle\": { \"data_retention\": \"7d\", \"enabled\": true } }"
          Just decoded = decode payload :: Maybe DataStreamLifecycleInfo
      dataStreamLifecycleInfoName decoded `shouldBe` DataStreamName "logs-app"
      dataStreamLifecycleInfoLifecycle decoded `shouldSatisfy` isJust

    it "decodes an unmanaged stream with lifecycle:null as Nothing" $ do
      let Just decoded = decode "{ \"name\": \"logs-app\", \"lifecycle\": null }" :: Maybe DataStreamLifecycleInfo
      dataStreamLifecycleInfoName decoded `shouldBe` DataStreamName "logs-app"
      dataStreamLifecycleInfoLifecycle decoded `shouldBe` Nothing

    it "decodes an unmanaged stream with lifecycle absent as Nothing" $ do
      let Just decoded = decode "{ \"name\": \"logs-app\" }" :: Maybe DataStreamLifecycleInfo
      dataStreamLifecycleInfoLifecycle decoded `shouldBe` Nothing

    it "round-trips a managed stream" $ do
      let Just decoded = decode "{ \"name\": \"ds\", \"lifecycle\": { \"data_retention\": \"7d\" } }" :: Maybe DataStreamLifecycleInfo
      (decode . encode) decoded `shouldBe` Just decoded

    it "rejects an info missing the data_stream field" $ do
      let decoded = decode "{ \"lifecycle\": { \"data_retention\": \"7d\" } }" :: Maybe DataStreamLifecycleInfo
      decoded `shouldBe` Nothing

  describe "GetDataStreamLifecyclesResponse JSON" $ do
    it "decodes a response with two managed streams" $ do
      let payload =
            "{ \"data_streams\": ["
              <> "  { \"name\": \"a\", \"lifecycle\": { \"data_retention\": \"1d\" } },"
              <> "  { \"name\": \"b\", \"lifecycle\": { \"data_retention\": \"2d\" } } ] }"
          Just decoded = decode payload :: Maybe GetDataStreamLifecyclesResponse
      length (dataStreamLifecycles decoded) `shouldBe` 2

    it "decodes a stream with lifecycle:null alongside a managed one" $ do
      let payload =
            "{ \"data_streams\": ["
              <> "  { \"name\": \"managed\", \"lifecycle\": { \"data_retention\": \"1d\" } },"
              <> "  { \"name\": \"unmanaged\", \"lifecycle\": null } ] }"
          Just decoded = decode payload :: Maybe GetDataStreamLifecyclesResponse
      length (dataStreamLifecycles decoded) `shouldBe` 2
      let unmanaged = head [i | i <- dataStreamLifecycles decoded, (\(DataStreamName n) -> n) (dataStreamLifecycleInfoName i) == "unmanaged"]
      dataStreamLifecycleInfoLifecycle unmanaged `shouldBe` Nothing

    it "decodes an empty data_streams array" $ do
      let decoded = decode "{ \"data_streams\": [] }" :: Maybe GetDataStreamLifecyclesResponse
      (dataStreamLifecycles <$> decoded) `shouldBe` Just []

    it "round-trips through ToJSON/FromJSON" $ do
      let Just decoded = decode "{ \"data_streams\": [{ \"name\": \"a\", \"lifecycle\": { \"data_retention\": \"1d\" } }] }" :: Maybe GetDataStreamLifecyclesResponse
      (decode . encode) decoded `shouldBe` Just decoded

    it "rejects a response missing the data_streams field" $ do
      let decoded = decode "{}" :: Maybe GetDataStreamLifecyclesResponse
      decoded `shouldBe` Nothing

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe GetDataStreamLifecyclesResponse
      decoded `shouldBe` Nothing

  describe "putDataStreamLifecycle endpoint shape" $ do
    it "PUTs /_data_stream/{name}/_lifecycle for the given stream" $ do
      let req = ES8.putDataStreamLifecycle (DataStreamName "logs-foobar") (DataStreamLifecycle (Just "7d") Nothing Nothing Nothing Nothing Nothing)
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs-foobar", "_lifecycle"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the PUT method" $ do
      let req = ES8.putDataStreamLifecycle (DataStreamName "logs-foobar") (DataStreamLifecycle Nothing Nothing Nothing Nothing Nothing Nothing)
      bhRequestMethod req `shouldBe` "PUT"

    it "sends the encoded DataStreamLifecycle as the body" $ do
      let req = ES8.putDataStreamLifecycle (DataStreamName "logs-foobar") (DataStreamLifecycle (Just "7d") Nothing Nothing Nothing Nothing Nothing)
      bhRequestBody req `shouldBe` Just "{\"data_retention\":\"7d\"}"

    it "sends an empty object body when the lifecycle is all-Nothing" $ do
      let req = ES8.putDataStreamLifecycle (DataStreamName "logs-foobar") (DataStreamLifecycle Nothing Nothing Nothing Nothing Nothing Nothing)
      bhRequestBody req `shouldBe` Just "{}"

  describe "getDataStreamLifecycle endpoint shape" $ do
    it "GETs /_data_stream/_lifecycle when given Nothing" $ do
      let req = ES8.getDataStreamLifecycle Nothing
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "_lifecycle"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/_lifecycle when given Just [] (empty list collapses to all)" $ do
      let req = ES8.getDataStreamLifecycle (Just [])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "_lifecycle"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/{name}/_lifecycle when given a single-element list" $ do
      let req = ES8.getDataStreamLifecycle (Just [DataStreamName "logs-foobar"])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs-foobar", "_lifecycle"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/{a,b,c}/_lifecycle when given a multi-element list (comma-joined)" $ do
      let req = ES8.getDataStreamLifecycle (Just [DataStreamName "a", DataStreamName "b", DataStreamName "c"])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "a,b,c", "_lifecycle"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "does not attach a body (GET semantics)" $ do
      let req = ES8.getDataStreamLifecycle Nothing
      bhRequestBody req `shouldBe` Nothing

  describe "deleteDataStreamLifecycle endpoint shape" $ do
    it "DELETEs /_data_stream/{name}/_lifecycle for the given stream" $ do
      let req = ES8.deleteDataStreamLifecycle (DataStreamName "logs-foobar")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs-foobar", "_lifecycle"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the DELETE method" $ do
      let req = ES8.deleteDataStreamLifecycle (DataStreamName "logs-foobar")
      bhRequestMethod req `shouldBe` "DELETE"

    it "does not attach a body (DELETE semantics)" $ do
      let req = ES8.deleteDataStreamLifecycle (DataStreamName "logs-foobar")
      bhRequestBody req `shouldBe` Nothing

  describe "DataStreamLifecycle read-only fields (effective_retention, retention_determined_by)" $ do
    it "decodes effective_retention on a GET response" $ do
      let payload = "{ \"data_retention\": \"7d\", \"effective_retention\": \"7d\", \"retention_determined_by\": \"data_stream_configuration\" }"
          Just decoded = decode payload :: Maybe DataStreamLifecycle
      dataStreamLifecycleEffectiveRetention decoded `shouldBe` Just "7d"
      dataStreamLifecycleRetentionDeterminedBy decoded `shouldBe` Just "data_stream_configuration"

    it "decodes retention_determined_by=max_global_retention when global retention caps the stream" $ do
      let Just decoded = decode "{ \"data_retention\": \"365d\", \"effective_retention\": \"30d\", \"retention_determined_by\": \"max_global_retention\" }" :: Maybe DataStreamLifecycle
      dataStreamLifecycleRetentionDeterminedBy decoded `shouldBe` Just "max_global_retention"

    it "round-trips a lifecycle with read-only fields populated" $ do
      let Just decoded = decode "{ \"data_retention\": \"7d\", \"effective_retention\": \"7d\", \"retention_determined_by\": \"data_stream_configuration\" }" :: Maybe DataStreamLifecycle
      (decode . encode) decoded `shouldBe` Just decoded

    it "omits read-only fields on PUT when they are Nothing (clean wire form)" $ do
      let value = DataStreamLifecycle (Just "7d") Nothing Nothing Nothing Nothing Nothing
      encode value `shouldBe` "{\"data_retention\":\"7d\"}"

  describe "DataStreamGlobalRetention JSON" $ do
    it "decodes a fully-populated global_retention object" $ do
      let Just decoded = decode "{ \"max_retention\": \"365d\", \"default_retention\": \"30d\" }" :: Maybe DataStreamGlobalRetention
      dataStreamGlobalRetentionMaxRetention decoded `shouldBe` Just "365d"
      dataStreamGlobalRetentionDefaultRetention decoded `shouldBe` Just "30d"

    it "decodes an empty object as both fields Nothing" $ do
      let decoded = decode "{}" :: Maybe DataStreamGlobalRetention
      decoded `shouldBe` Just (DataStreamGlobalRetention Nothing Nothing)

    it "round-trips through ToJSON/FromJSON" $ do
      let Just decoded = decode "{ \"max_retention\": \"365d\", \"default_retention\": \"30d\" }" :: Maybe DataStreamGlobalRetention
      (decode . encode) decoded `shouldBe` Just decoded

  describe "S6: omitNulls collapse of empty downsampling list" $ do
    -- Pins the documented behavior: Just [] and Nothing are indistinguishable
    -- on the wire (both omit the field), because omitNulls drops empty arrays.
    it "encodes Just [] downsampling the same as Nothing downsampling" $ do
      let withEmptyList = DataStreamLifecycle Nothing Nothing (Just []) Nothing Nothing Nothing
          withNothing = DataStreamLifecycle Nothing Nothing Nothing Nothing Nothing Nothing
      encode withEmptyList `shouldBe` encode withNothing
      encode withEmptyList `shouldBe` "{}"

  describe "GetDataStreamLifecyclesResponse with global_retention" $ do
    it "decodes a response carrying global_retention" $ do
      let payload =
            "{ \"data_streams\": [{ \"name\": \"a\", \"lifecycle\": { \"data_retention\": \"1d\" } }]"
              <> ", \"global_retention\": { \"max_retention\": \"365d\", \"default_retention\": \"30d\" } }"
          Just decoded = decode payload :: Maybe GetDataStreamLifecyclesResponse
      length (dataStreamLifecycles decoded) `shouldBe` 1
      dataStreamLifecyclesGlobalRetention decoded `shouldSatisfy` isJust
      let Just gr = dataStreamLifecyclesGlobalRetention decoded
      dataStreamGlobalRetentionMaxRetention gr `shouldBe` Just "365d"
      dataStreamGlobalRetentionDefaultRetention gr `shouldBe` Just "30d"

    it "decodes a response without global_retention as Nothing" $ do
      let Just decoded = decode "{ \"data_streams\": [] }" :: Maybe GetDataStreamLifecyclesResponse
      dataStreamLifecyclesGlobalRetention decoded `shouldBe` Nothing

    it "round-trips a response with global_retention" $ do
      let payload =
            "{ \"data_streams\": [{ \"name\": \"a\", \"lifecycle\": { \"data_retention\": \"1d\" } }]"
              <> ", \"global_retention\": { \"max_retention\": \"365d\", \"default_retention\": \"30d\" } }"
          Just decoded = decode payload :: Maybe GetDataStreamLifecyclesResponse
      (decode . encode) decoded `shouldBe` Just decoded

  describe "GET /_data_stream/{name}/_lifecycle verbatim ES docs example" $ do
    -- Anchor: payload lifted verbatim from the ES 8.x REST docs page
    -- operation-indices-get-data-lifecycle response example.
    it "decodes the two-stream example from the official docs" $ do
      let docsExample =
            "{ \"data_streams\": ["
              <> "  { \"name\": \"my-data-stream-1\", \"lifecycle\": { \"enabled\": true, \"data_retention\": \"7d\" } },"
              <> "  { \"name\": \"my-data-stream-2\", \"lifecycle\": { \"enabled\": true, \"data_retention\": \"7d\" } } ] }"
          Just decoded = decode docsExample :: Maybe GetDataStreamLifecyclesResponse
      length (dataStreamLifecycles decoded) `shouldBe` 2
      let names = [(\(DataStreamName n) -> n) (dataStreamLifecycleInfoName i) | i <- dataStreamLifecycles decoded]
      names `shouldBe` ["my-data-stream-1", "my-data-stream-2"]
      let firstStream = head (dataStreamLifecycles decoded)
          Just firstLifecycle = dataStreamLifecycleInfoLifecycle firstStream
      dataStreamLifecycleEnabled firstLifecycle `shouldBe` Just True
      dataStreamLifecycleDataRetention firstLifecycle `shouldBe` Just "7d"

  -- ============================================================
  -- Modify data stream (POST /_data_stream/_modify, ES 7.16+)
  -- ============================================================

  describe "ModifyDataStreamAction JSON" $ do
    it "decodes an add_backing_index action" $ do
      let decoded = decode "{ \"add_backing_index\": { \"data_stream\": \"logs\", \"index\": \".ds-logs-000001\" } }" :: Maybe ModifyDataStreamAction
      case decoded of
        Just (AddBackingIndex (DataStreamName "logs") _) -> pure ()
        other -> expectationFailure ("expected AddBackingIndex, got " <> show other)

    it "decodes a remove_backing_index action" $ do
      let decoded = decode "{ \"remove_backing_index\": { \"data_stream\": \"logs\", \"index\": \".ds-logs-000001\" } }" :: Maybe ModifyDataStreamAction
      case decoded of
        Just (RemoveBackingIndex (DataStreamName "logs") _) -> pure ()
        other -> expectationFailure ("expected RemoveBackingIndex, got " <> show other)

    it "round-trips add_backing_index through ToJSON/FromJSON" $ do
      let value = AddBackingIndex (DataStreamName "s") [qqIndexName|i|]
      (decode . encode) value `shouldBe` Just value

    it "round-trips remove_backing_index through ToJSON/FromJSON" $ do
      let value = RemoveBackingIndex (DataStreamName "s") [qqIndexName|i|]
      (decode . encode) value `shouldBe` Just value

    it "encodes add_backing_index as a single-key object with nested target" $ do
      let value = AddBackingIndex (DataStreamName "s") [qqIndexName|i|]
      encode value `shouldBe` "{\"add_backing_index\":{\"data_stream\":\"s\",\"index\":\"i\"}}"

    it "encodes remove_backing_index as a single-key object with nested target" $ do
      let value = RemoveBackingIndex (DataStreamName "s") [qqIndexName|i|]
      encode value `shouldBe` "{\"remove_backing_index\":{\"data_stream\":\"s\",\"index\":\"i\"}}"

    it "decodes the verbatim ES docs add_backing_index target (dot-prefixed index name)" $ do
      -- From the official curl example at
      -- https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-indices-modify-data-stream
      let decoded = decode "{ \"add_backing_index\": { \"data_stream\": \"my-data-stream\", \"index\": \".ds-my-data-stream-2023.07.26-000001-downsample\" } }" :: Maybe ModifyDataStreamAction
      case decoded of
        Just (AddBackingIndex (DataStreamName "my-data-stream") ix)
          | unIndexName ix == ".ds-my-data-stream-2023.07.26-000001-downsample" -> pure ()
        other -> expectationFailure ("verbatim add_backing_index did not decode, got " <> show other)

    it "rejects an action with no discriminator key" $ do
      let decoded = decode "{ \"data_stream\": \"s\", \"index\": \"i\" }" :: Maybe ModifyDataStreamAction
      decoded `shouldBe` Nothing

    it "rejects a non-object action" $ do
      let decoded = decode "[]" :: Maybe ModifyDataStreamAction
      decoded `shouldBe` Nothing

    it "rejects an action whose target is missing 'index'" $ do
      let decoded = decode "{ \"add_backing_index\": { \"data_stream\": \"s\" } }" :: Maybe ModifyDataStreamAction
      decoded `shouldBe` Nothing

    it "rejects an action carrying both discriminator keys (server-side they are mutually exclusive)" $ do
      let both =
            decode
              "{ \"add_backing_index\": { \"data_stream\": \"a\", \"index\": \"x\" }, \"remove_backing_index\": { \"data_stream\": \"r\", \"index\": \"y\" } }" ::
              Maybe ModifyDataStreamAction
      both `shouldBe` Nothing

  describe "ModifyDataStreamRequest JSON" $ do
    it "decodes a request with multiple actions" $ do
      let payload =
            "{ \"actions\": ["
              <> "  { \"remove_backing_index\": { \"data_stream\": \"my-data-stream\", \"index\": \".ds-my-data-stream-2023.07.26-000001\" } },"
              <> "  { \"add_backing_index\": { \"data_stream\": \"my-data-stream\", \"index\": \".ds-my-data-stream-2023.07.26-000001-downsample\" } } ] }"
          decoded = decode payload :: Maybe ModifyDataStreamRequest
      length . modifyDataStreamActions <$> decoded `shouldBe` Just 2

    it "decodes an empty actions array as the empty list" $ do
      let decoded = decode "{ \"actions\": [] }" :: Maybe ModifyDataStreamRequest
      (modifyDataStreamActions <$> decoded) `shouldBe` Just []

    it "round-trips through ToJSON/FromJSON" $ do
      let value = ModifyDataStreamRequest [AddBackingIndex (DataStreamName "s") [qqIndexName|i|]]
      (decode . encode) value `shouldBe` Just value

    it "encodes the two-action example verbatim from the ES docs curl" $ do
      -- The IndexName constructor is not exported, so build the request via
      -- 'decode' of the verbatim docs payload (which goes through
      -- mkIndexNameSystem and accepts the dot-prefixed backing-index names),
      -- then assert that re-encoding reproduces the exact byte-for-byte body.
      let payload =
            "{ \"actions\": ["
              <> "  { \"remove_backing_index\": { \"data_stream\": \"my-data-stream\", \"index\": \".ds-my-data-stream-2023.07.26-000001\" } },"
              <> "  { \"add_backing_index\": { \"data_stream\": \"my-data-stream\", \"index\": \".ds-my-data-stream-2023.07.26-000001-downsample\" } } ] }"
          Just value = decode payload :: Maybe ModifyDataStreamRequest
      encode value
        `shouldBe` "{\"actions\":[{\"remove_backing_index\":{\"data_stream\":\"my-data-stream\",\"index\":\".ds-my-data-stream-2023.07.26-000001\"}},{\"add_backing_index\":{\"data_stream\":\"my-data-stream\",\"index\":\".ds-my-data-stream-2023.07.26-000001-downsample\"}}]}"

    it "rejects a request missing the actions field" $ do
      let decoded = decode "{}" :: Maybe ModifyDataStreamRequest
      decoded `shouldBe` Nothing

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe ModifyDataStreamRequest
      decoded `shouldBe` Nothing

  describe "modifyDataStream endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "POSTs /_data_stream/_modify with no stream name in the path" $ do
      let req = ES7.modifyDataStream (ModifyDataStreamRequest [AddBackingIndex (DataStreamName "logs") [qqIndexName|logs-000001|]])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "_modify"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the POST method" $ do
      let req = ES7.modifyDataStream (ModifyDataStreamRequest [RemoveBackingIndex (DataStreamName "logs") [qqIndexName|logs-000001|]])
      bhRequestMethod req `shouldBe` "POST"

    it "sends the encoded ModifyDataStreamRequest as the body" $ do
      let req = ES7.modifyDataStream (ModifyDataStreamRequest [AddBackingIndex (DataStreamName "logs") [qqIndexName|logs-000001|]])
      bhRequestBody req `shouldBe` Just "{\"actions\":[{\"add_backing_index\":{\"data_stream\":\"logs\",\"index\":\"logs-000001\"}}]}"

    it "sends a multi-action body when given multiple actions" $ do
      let req =
            ES7.modifyDataStream
              ( ModifyDataStreamRequest
                  [ RemoveBackingIndex (DataStreamName "a") [qqIndexName|ds-a-000001|],
                    AddBackingIndex (DataStreamName "b") [qqIndexName|ds-b-000001|]
                  ]
              )
      bhRequestBody req
        `shouldBe` Just
          "{\"actions\":[{\"remove_backing_index\":{\"data_stream\":\"a\",\"index\":\"ds-a-000001\"}},{\"add_backing_index\":{\"data_stream\":\"b\",\"index\":\"ds-b-000001\"}}]}"

  -- ============================================================
  -- dataStreamExists (HEAD /_data_stream/{name})
  -- ============================================================

  describe "dataStreamExists endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "HEADs /_data_stream/{name} for the given data stream" $ do
      let req = ES7.dataStreamExists (DataStreamName "logs-foobar")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs-foobar"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the HEAD method" $ do
      let req = ES7.dataStreamExists (DataStreamName "logs-foobar")
      bhRequestMethod req `shouldBe` "HEAD"

    it "does not attach a body (HEAD semantics)" $ do
      let req = ES7.dataStreamExists (DataStreamName "logs-foobar")
      bhRequestBody req `shouldBe` Nothing

  -- ============================================================
  -- PutDataStreamsLifecycleRequest (bulk PUT /_data_stream/_lifecycle)
  -- ============================================================

  describe "PutDataStreamsLifecycleRequest JSON" $ do
    it "decodes a request with two lifecycle entries" $ do
      let payload =
            "{ \"data_streams\": ["
              <> "  { \"name\": \"a\", \"lifecycle\": { \"data_retention\": \"1d\" } },"
              <> "  { \"name\": \"b\", \"lifecycle\": { \"data_retention\": \"2d\" } } ] }"
          Just decoded = decode payload :: Maybe PutDataStreamsLifecycleRequest
      length (putDataStreamsLifecycleRequestStreams decoded) `shouldBe` 2

    it "decodes an empty data_streams array" $ do
      let decoded = decode "{ \"data_streams\": [] }" :: Maybe PutDataStreamsLifecycleRequest
      (putDataStreamsLifecycleRequestStreams <$> decoded) `shouldBe` Just []

    it "round-trips through ToJSON/FromJSON" $ do
      let payload =
            "{ \"data_streams\": ["
              <> "  { \"name\": \"a\", \"lifecycle\": { \"data_retention\": \"1d\" } } ] }"
          Just decoded = decode payload :: Maybe PutDataStreamsLifecycleRequest
      (decode . encode) decoded `shouldBe` Just decoded

    it "round-trips an entry whose lifecycle is Nothing (disables management)" $ do
      let value =
            PutDataStreamsLifecycleRequest
              [DataStreamLifecycleInfo (DataStreamName "unmanaged") Nothing]
      (decode . encode) value `shouldBe` Just value

    it "encodes as a {\"data_streams\":[...]} object" $ do
      let value =
            PutDataStreamsLifecycleRequest
              [ DataStreamLifecycleInfo
                  (DataStreamName "ds")
                  (Just (DataStreamLifecycle (Just "7d") Nothing Nothing Nothing Nothing Nothing))
              ]
      encode value
        `shouldBe` "{\"data_streams\":[{\"lifecycle\":{\"data_retention\":\"7d\"},\"name\":\"ds\"}]}"

    it "encodes an empty request as {\"data_streams\":[]}" $ do
      encode (PutDataStreamsLifecycleRequest []) `shouldBe` "{\"data_streams\":[]}"

    it "rejects a request missing the data_streams field" $ do
      let decoded = decode "{}" :: Maybe PutDataStreamsLifecycleRequest
      decoded `shouldBe` Nothing

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe PutDataStreamsLifecycleRequest
      decoded `shouldBe` Nothing

  describe "putDataStreamsLifecycle endpoint shape" $ do
    it "PUTs /_data_stream/_lifecycle for the bulk lifecycle update" $ do
      let req =
            ES8.putDataStreamsLifecycle
              ( PutDataStreamsLifecycleRequest
                  [ DataStreamLifecycleInfo
                      (DataStreamName "logs-foobar")
                      (Just (DataStreamLifecycle (Just "7d") Nothing Nothing Nothing Nothing Nothing))
                  ]
              )
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "_lifecycle"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the PUT method" $ do
      let req = ES8.putDataStreamsLifecycle (PutDataStreamsLifecycleRequest [])
      bhRequestMethod req `shouldBe` "PUT"

    it "sends the encoded PutDataStreamsLifecycleRequest as the body" $ do
      let req =
            ES8.putDataStreamsLifecycle
              ( PutDataStreamsLifecycleRequest
                  [ DataStreamLifecycleInfo
                      (DataStreamName "ds")
                      (Just (DataStreamLifecycle (Just "7d") Nothing Nothing Nothing Nothing Nothing))
                  ]
              )
      bhRequestBody req `shouldBe` Just "{\"data_streams\":[{\"lifecycle\":{\"data_retention\":\"7d\"},\"name\":\"ds\"}]}"

    it "sends an empty data_streams array body when given no entries" $ do
      let req = ES8.putDataStreamsLifecycle (PutDataStreamsLifecycleRequest [])
      bhRequestBody req `shouldBe` Just "{\"data_streams\":[]}"

  -- ============================================================
  -- Data Stream Options (GET/PUT/DELETE /_data_stream/{name}/_options, ES 8.19+)
  -- ============================================================

  describe "DataStreamFailureStoreLifecycle JSON" $ do
    it "decodes a fully-populated lifecycle" $ do
      let decoded = decode "{ \"data_retention\": \"7d\", \"enabled\": true }" :: Maybe DataStreamFailureStoreLifecycle
      decoded `shouldBe` Just (DataStreamFailureStoreLifecycle (Just "7d") (Just True))

    it "decodes an empty object as all-Nothing" $ do
      let decoded = decode "{}" :: Maybe DataStreamFailureStoreLifecycle
      decoded `shouldBe` Just (DataStreamFailureStoreLifecycle Nothing Nothing)

    it "round-trips through ToJSON/FromJSON" $ do
      let value = DataStreamFailureStoreLifecycle (Just "30d") (Just False)
      (decode . encode) value `shouldBe` Just value

    it "encodes {} for the all-Nothing value (omitNulls)" $ do
      encode (DataStreamFailureStoreLifecycle Nothing Nothing) `shouldBe` "{}"

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe DataStreamFailureStoreLifecycle
      decoded `shouldBe` Nothing

  describe "DataStreamFailureStore JSON" $ do
    it "decodes the verbatim ES docs example (enabled + lifecycle)" $ do
      let decoded = decode "{ \"enabled\": true, \"lifecycle\": { \"data_retention\": \"string\", \"enabled\": true } }" :: Maybe DataStreamFailureStore
      decoded
        `shouldBe` Just
          ( DataStreamFailureStore
              (Just True)
              (Just (DataStreamFailureStoreLifecycle (Just "string") (Just True)))
          )

    it "decodes a store with only `enabled` set" $ do
      let decoded = decode "{ \"enabled\": false }" :: Maybe DataStreamFailureStore
      decoded `shouldBe` Just (DataStreamFailureStore (Just False) Nothing)

    it "decodes an empty object as all-Nothing" $ do
      let decoded = decode "{}" :: Maybe DataStreamFailureStore
      decoded `shouldBe` Just (DataStreamFailureStore Nothing Nothing)

    it "round-trips through ToJSON/FromJSON" $ do
      let value =
            DataStreamFailureStore
              (Just True)
              (Just (DataStreamFailureStoreLifecycle (Just "7d") Nothing))
      (decode . encode) value `shouldBe` Just value

    it "encodes the verbatim ES docs curl --data body" $ do
      let value =
            DataStreamFailureStore
              (Just True)
              (Just (DataStreamFailureStoreLifecycle (Just "string") (Just True)))
      encode value `shouldBe` "{\"enabled\":true,\"lifecycle\":{\"data_retention\":\"string\",\"enabled\":true}}"

    it "encodes {} for the all-Nothing value (omitNulls)" $ do
      encode (DataStreamFailureStore Nothing Nothing) `shouldBe` "{}"

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe DataStreamFailureStore
      decoded `shouldBe` Nothing

  describe "UpdateDataStreamOptionsRequest JSON" $ do
    it "decodes a request with failure_store populated" $ do
      let decoded = decode "{ \"failure_store\": { \"enabled\": true } }" :: Maybe UpdateDataStreamOptionsRequest
      decoded
        `shouldBe` Just
          (UpdateDataStreamOptionsRequest (Just (DataStreamFailureStore (Just True) Nothing)))

    it "decodes a request with no failure_store key as Nothing" $ do
      let decoded = decode "{}" :: Maybe UpdateDataStreamOptionsRequest
      decoded `shouldBe` Just (UpdateDataStreamOptionsRequest Nothing)

    it "decodes a request with explicit null failure_store as Nothing" $ do
      let decoded = decode "{ \"failure_store\": null }" :: Maybe UpdateDataStreamOptionsRequest
      decoded `shouldBe` Just (UpdateDataStreamOptionsRequest Nothing)

    it "round-trips through ToJSON/FromJSON" $ do
      let value =
            UpdateDataStreamOptionsRequest
              (Just (DataStreamFailureStore (Just False) Nothing))
      (decode . encode) value `shouldBe` Just value

    it "round-trips a Nothing failure_store through ToJSON/FromJSON" $ do
      let value = UpdateDataStreamOptionsRequest Nothing
      (decode . encode) value `shouldBe` Just value

    it "encodes the verbatim ES docs curl body (failure_store wrapping the docs example)" $ do
      let value =
            UpdateDataStreamOptionsRequest
              ( Just
                  ( DataStreamFailureStore
                      (Just True)
                      (Just (DataStreamFailureStoreLifecycle (Just "string") (Just True)))
                  )
              )
      encode value `shouldBe` "{\"failure_store\":{\"enabled\":true,\"lifecycle\":{\"data_retention\":\"string\",\"enabled\":true}}}"

    it "encodes a Nothing failure_store as {} (omitNulls)" $ do
      encode (UpdateDataStreamOptionsRequest Nothing) `shouldBe` "{}"

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe UpdateDataStreamOptionsRequest
      decoded `shouldBe` Nothing

  describe "DataStreamOptions JSON" $ do
    it "decodes an options object with failure_store" $ do
      let decoded = decode "{ \"failure_store\": { \"enabled\": false } }" :: Maybe DataStreamOptions
      decoded `shouldBe` Just (DataStreamOptions (Just (DataStreamFailureStore (Just False) Nothing)))

    it "decodes an empty object as all-Nothing" $ do
      let decoded = decode "{}" :: Maybe DataStreamOptions
      decoded `shouldBe` Just (DataStreamOptions Nothing)

    it "round-trips through ToJSON/FromJSON" $ do
      let value = DataStreamOptions (Just (DataStreamFailureStore (Just True) Nothing))
      (decode . encode) value `shouldBe` Just value

    it "decodes an options object with unknown future keys (forward-compat)" $ do
      -- The `options` object is open-ended on the server side; unknown keys
      -- must decode without breaking the client.
      let decoded = decode "{ \"failure_store\": { \"enabled\": true }, \"future_field\": 42 }" :: Maybe DataStreamOptions
      decoded `shouldBe` Just (DataStreamOptions (Just (DataStreamFailureStore (Just True) Nothing)))

  describe "DataStreamOptionsEntry JSON" $ do
    it "decodes an entry with options" $ do
      let decoded = decode "{ \"name\": \"logs\", \"options\": { \"failure_store\": { \"enabled\": true } } }" :: Maybe DataStreamOptionsEntry
      decoded
        `shouldBe` Just
          ( DataStreamOptionsEntry
              (DataStreamName "logs")
              (Just (DataStreamOptions (Just (DataStreamFailureStore (Just True) Nothing))))
          )

    it "decodes an entry whose options key is absent (unmanaged stream)" $ do
      let decoded = decode "{ \"name\": \"plain\" }" :: Maybe DataStreamOptionsEntry
      decoded `shouldBe` Just (DataStreamOptionsEntry (DataStreamName "plain") Nothing)

    it "decodes an entry whose options key is explicitly null as Nothing" $ do
      let decoded = decode "{ \"name\": \"plain\", \"options\": null }" :: Maybe DataStreamOptionsEntry
      decoded `shouldBe` Just (DataStreamOptionsEntry (DataStreamName "plain") Nothing)

    it "round-trips an entry with options through ToJSON/FromJSON" $ do
      let value =
            DataStreamOptionsEntry
              (DataStreamName "ds")
              (Just (DataStreamOptions (Just (DataStreamFailureStore (Just True) Nothing))))
      (decode . encode) value `shouldBe` Just value

    it "round-trips an entry with no options through ToJSON/FromJSON" $ do
      let value = DataStreamOptionsEntry (DataStreamName "ds") Nothing
      (decode . encode) value `shouldBe` Just value

    it "rejects an entry missing the name field" $ do
      let decoded = decode "{ \"options\": {} }" :: Maybe DataStreamOptionsEntry
      decoded `shouldBe` Nothing

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe DataStreamOptionsEntry
      decoded `shouldBe` Nothing

  describe "GetDataStreamOptionsResponse JSON" $ do
    it "decodes a response with multiple entries" $ do
      let payload =
            "{ \"data_streams\": ["
              <> "  { \"name\": \"a\", \"options\": { \"failure_store\": { \"enabled\": true } } },"
              <> "  { \"name\": \"b\" } ] }"
          decoded = decode payload :: Maybe GetDataStreamOptionsResponse
      length . getDataStreamOptionsResponseDataStreams <$> decoded `shouldBe` Just 2

    it "decodes an empty data_streams array" $ do
      let decoded = decode "{ \"data_streams\": [] }" :: Maybe GetDataStreamOptionsResponse
      (getDataStreamOptionsResponseDataStreams <$> decoded) `shouldBe` Just []

    it "round-trips through ToJSON/FromJSON" $ do
      let value =
            GetDataStreamOptionsResponse
              [ DataStreamOptionsEntry
                  (DataStreamName "ds")
                  (Just (DataStreamOptions (Just (DataStreamFailureStore (Just True) Nothing))))
              ]
      (decode . encode) value `shouldBe` Just value

    it "rejects a response missing the data_streams field" $ do
      let decoded = decode "{}" :: Maybe GetDataStreamOptionsResponse
      decoded `shouldBe` Nothing

    it "rejects a top-level array" $ do
      let decoded = decode "[]" :: Maybe GetDataStreamOptionsResponse
      decoded `shouldBe` Nothing

  describe "getDataStreamOptions endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "GETs /_data_stream/_options when given Nothing" $ do
      let req = ES8.getDataStreamOptions Nothing
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/_options when given Just []" $ do
      let req = ES8.getDataStreamOptions (Just [])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/{a,b,c}/_options for multiple names" $ do
      let req = ES8.getDataStreamOptions (Just [DataStreamName "a", DataStreamName "b", DataStreamName "c"])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "a,b,c", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_data_stream/{name}/_options for a single name" $ do
      let req = ES8.getDataStreamOptions (Just [DataStreamName "logs"])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the GET method" $ do
      let req = ES8.getDataStreamOptions (Just [DataStreamName "logs"])
      bhRequestMethod req `shouldBe` "GET"

    it "does not attach a body (GET semantics)" $ do
      let req = ES8.getDataStreamOptions Nothing
      bhRequestBody req `shouldBe` Nothing

  describe "updateDataStreamOptions endpoint shape" $ do
    it "PUTs /_data_stream/{name}/_options for a single name" $ do
      let req = ES8.updateDataStreamOptions (Just [DataStreamName "logs"]) (UpdateDataStreamOptionsRequest Nothing)
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "PUTs /_data_stream/{a,b}/_options for multiple names" $ do
      let req = ES8.updateDataStreamOptions (Just [DataStreamName "a", DataStreamName "b"]) (UpdateDataStreamOptionsRequest Nothing)
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "a,b", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "PUTs /_data_stream/*/_options when given Nothing (server resolves wildcard)" $ do
      let req = ES8.updateDataStreamOptions Nothing (UpdateDataStreamOptionsRequest Nothing)
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "*", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "PUTs /_data_stream/*/_options when given Just [] (server resolves wildcard)" $ do
      let req = ES8.updateDataStreamOptions (Just []) (UpdateDataStreamOptionsRequest Nothing)
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "*", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the PUT method" $ do
      let req = ES8.updateDataStreamOptions (Just [DataStreamName "logs"]) (UpdateDataStreamOptionsRequest Nothing)
      bhRequestMethod req `shouldBe` "PUT"

    it "sends the encoded UpdateDataStreamOptionsRequest as the body" $ do
      let req =
            ES8.updateDataStreamOptions
              (Just [DataStreamName "logs"])
              ( UpdateDataStreamOptionsRequest
                  (Just (DataStreamFailureStore (Just True) Nothing))
              )
      bhRequestBody req `shouldBe` Just "{\"failure_store\":{\"enabled\":true}}"

    it "sends {} as the body when failure_store is Nothing (omitNulls)" $ do
      let req = ES8.updateDataStreamOptions (Just [DataStreamName "logs"]) (UpdateDataStreamOptionsRequest Nothing)
      bhRequestBody req `shouldBe` Just "{}"

  describe "deleteDataStreamOptions endpoint shape" $ do
    it "DELETEs /_data_stream/{name}/_options for a single name" $ do
      let req = ES8.deleteDataStreamOptions (Just [DataStreamName "logs"])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "logs", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "DELETEs /_data_stream/{a,b}/_options for multiple names" $ do
      let req = ES8.deleteDataStreamOptions (Just [DataStreamName "a", DataStreamName "b"])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "a,b", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "DELETEs /_data_stream/*/_options when given Nothing (server resolves wildcard)" $ do
      let req = ES8.deleteDataStreamOptions Nothing
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "*", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "DELETEs /_data_stream/*/_options when given Just [] (server resolves wildcard)" $ do
      let req = ES8.deleteDataStreamOptions (Just [])
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_data_stream", "*", "_options"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the DELETE method" $ do
      let req = ES8.deleteDataStreamOptions (Just [DataStreamName "logs"])
      bhRequestMethod req `shouldBe` "DELETE"

    it "does not attach a body (DELETE semantics)" $ do
      let req = ES8.deleteDataStreamOptions (Just [DataStreamName "logs"])
      bhRequestBody req `shouldBe` Nothing
