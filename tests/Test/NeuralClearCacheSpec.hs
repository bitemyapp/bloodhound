{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.NeuralClearCacheSpec (spec) where

import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Database.Bloodhound.OpenSearch1.Requests as OS1Requests
import qualified Database.Bloodhound.OpenSearch2.Requests as OS2Requests
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import TestsUtils.Import
import Prelude

-- | Pure endpoint-shape tests for the Neural Search plugin Clear Cache API
-- (@POST /_plugins/_neural/clear_cache\/{index}@) across OpenSearch 1, 2,
-- and 3. These mirror 'Test.NeuralWarmupSpec's shape tests but assert the
-- @\/_plugins\/_neural\/clear_cache@ path, the POST method, the
-- empty-object body, and cross-backend parity. JSON decoding of the
-- shared 'Acknowledged' response is re-verified here on the clear-cache
-- response shape (@{"acknowledged": true}@) so a regression in the
-- pre-existing instance is caught in this spec too.
spec :: Spec
spec = describe "Neural Clear Cache API" $ do
  describe "clearNeuralCache endpoint shape (OpenSearch 3)" $ do
    it "POSTs to /_plugins/_neural/clear_cache/{index} when given an IndexName" $ do
      let req = OS3Requests.clearNeuralCache [qqIndexName|my-index|]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS3Requests.clearNeuralCache [qqIndexName|my-index|]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS3Requests.clearNeuralCache [qqIndexName|other-index|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "other-index"]

    it "keeps the index name as a single opaque path segment" $ do
      let req = OS3Requests.clearNeuralCache [qqIndexName|my-index_42|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "my-index_42"]

  describe "clearNeuralCache endpoint shape (OpenSearch 2)" $ do
    it "POSTs to /_plugins/_neural/clear_cache/{index} when given an IndexName" $ do
      let req = OS2Requests.clearNeuralCache [qqIndexName|my-index|]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS2Requests.clearNeuralCache [qqIndexName|my-index|]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS2Requests.clearNeuralCache [qqIndexName|other-index|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "other-index"]

  describe "clearNeuralCache endpoint shape (OpenSearch 1)" $ do
    it "POSTs to /_plugins/_neural/clear_cache/{index} when given an IndexName" $ do
      let req = OS1Requests.clearNeuralCache [qqIndexName|my-index|]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS1Requests.clearNeuralCache [qqIndexName|my-index|]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS1Requests.clearNeuralCache [qqIndexName|other-index|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "other-index"]

  describe "clearNeuralCache cross-backend parity" $ do
    -- All three backends must emit the same path, POST method, empty-object
    -- body, and empty query string for the same 'IndexName'.
    let idx = [qqIndexName|shared-index|]

    it "OS1, OS2, OS3 produce the same path segments" $ do
      let path1 = getRawEndpoint (bhRequestEndpoint (OS1Requests.clearNeuralCache idx))
          path2 = getRawEndpoint (bhRequestEndpoint (OS2Requests.clearNeuralCache idx))
          path3 = getRawEndpoint (bhRequestEndpoint (OS3Requests.clearNeuralCache idx))
      path1 `shouldBe` path2
      path2 `shouldBe` path3

    it "OS1, OS2, OS3 all use POST" $ do
      let m1 = bhRequestMethod (OS1Requests.clearNeuralCache idx)
          m2 = bhRequestMethod (OS2Requests.clearNeuralCache idx)
          m3 = bhRequestMethod (OS3Requests.clearNeuralCache idx)
      m1 `shouldBe` "POST"
      m2 `shouldBe` "POST"
      m3 `shouldBe` "POST"

    it "OS1, OS2, OS3 all carry no query string" $ do
      let q1 = getRawEndpointQueries (bhRequestEndpoint (OS1Requests.clearNeuralCache idx))
          q2 = getRawEndpointQueries (bhRequestEndpoint (OS2Requests.clearNeuralCache idx))
          q3 = getRawEndpointQueries (bhRequestEndpoint (OS3Requests.clearNeuralCache idx))
      q1 `shouldBe` []
      q2 `shouldBe` []
      q3 `shouldBe` []

    it "OS1, OS2, OS3 attach identical body bytes" $ do
      let b1 = bhRequestBody (OS1Requests.clearNeuralCache idx)
          b2 = bhRequestBody (OS2Requests.clearNeuralCache idx)
          b3 = bhRequestBody (OS3Requests.clearNeuralCache idx)
      b1 `shouldBe` b2
      b2 `shouldBe` b3

  describe "clearNeuralCache is distinct from warmupNeuralIndex" $ do
    -- Guards against an accidental copy-paste regression where
    -- clearNeuralCache silently re-uses the warmup endpoint. The two APIs
    -- share an identical wire shape (POST + empty body + Acknowledged
    -- response), differing only in the @warmup@ vs @clear_cache@ path
    -- segment, so the path is the single distinguishing feature.
    let idx = [qqIndexName|shared-index|]

    it "OS1 clear_cache path differs from warmup path" $ do
      let clearPath = getRawEndpoint (bhRequestEndpoint (OS1Requests.clearNeuralCache idx))
          warmupPath = getRawEndpoint (bhRequestEndpoint (OS1Requests.warmupNeuralIndex idx))
      clearPath `shouldNotBe` warmupPath

    it "OS2 clear_cache path differs from warmup path" $ do
      let clearPath = getRawEndpoint (bhRequestEndpoint (OS2Requests.clearNeuralCache idx))
          warmupPath = getRawEndpoint (bhRequestEndpoint (OS2Requests.warmupNeuralIndex idx))
      clearPath `shouldNotBe` warmupPath

    it "OS3 clear_cache path differs from warmup path" $ do
      let clearPath = getRawEndpoint (bhRequestEndpoint (OS3Requests.clearNeuralCache idx))
          warmupPath = getRawEndpoint (bhRequestEndpoint (OS3Requests.warmupNeuralIndex idx))
      clearPath `shouldNotBe` warmupPath

  describe "Acknowledged response decoding" $ do
    it "decodes {\"acknowledged\": true} as Acknowledged True" $ do
      let Just decoded = decode "{\"acknowledged\": true}" :: Maybe Acknowledged
      isAcknowledged decoded `shouldBe` True

    it "decodes {\"acknowledged\": false} as Acknowledged False" $ do
      let Just decoded = decode "{\"acknowledged\": false}" :: Maybe Acknowledged
      isAcknowledged decoded `shouldBe` False

    it "round-trips a known clear-cache response through the decoder" $ do
      let original = LBS.pack "{\"acknowledged\":true}"
          Just decoded = decode original :: Maybe Acknowledged
      isAcknowledged decoded `shouldBe` True
