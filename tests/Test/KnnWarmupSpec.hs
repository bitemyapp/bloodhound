{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.KnnWarmupSpec (spec) where

import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Database.Bloodhound.OpenSearch1.Requests as OS1Requests
import qualified Database.Bloodhound.OpenSearch2.Requests as OS2Requests
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import TestsUtils.Import
import Prelude

-- | Pure endpoint-shape tests for the k-NN plugin Warmup API
-- (@POST /_plugins/_knn/warmup\/{index}@) across OpenSearch 1, 2, and 3.
-- These mirror 'Test.NeuralWarmupSpec's shape tests but assert the
-- @\/_plugins\/_knn\/warmup@ path, the POST method, the empty-object
-- body, and cross-backend parity. JSON decoding of the shared
-- 'Acknowledged' response is re-verified here on the warmup response
-- shape (@{"acknowledged": true}@) so a regression in the pre-existing
-- instance is caught in this spec too.
spec :: Spec
spec = describe "k-NN Warmup API" $ do
  describe "warmupKnnIndex endpoint shape (OpenSearch 3)" $ do
    it "POSTs to /_plugins/_knn/warmup/{index} when given an IndexName" $ do
      let req = OS3Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS3Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS3Requests.warmupKnnIndex [qqIndexName|other-index|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "other-index"]

    it "keeps the index name as a single opaque path segment" $ do
      let req = OS3Requests.warmupKnnIndex [qqIndexName|my-index_42|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "my-index_42"]

  describe "warmupKnnIndex endpoint shape (OpenSearch 2)" $ do
    it "POSTs to /_plugins/_knn/warmup/{index} when given an IndexName" $ do
      let req = OS2Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS2Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS2Requests.warmupKnnIndex [qqIndexName|other-index|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "other-index"]

  describe "warmupKnnIndex endpoint shape (OpenSearch 1)" $ do
    it "POSTs to /_plugins/_knn/warmup/{index} when given an IndexName" $ do
      let req = OS1Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS1Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS1Requests.warmupKnnIndex [qqIndexName|other-index|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "other-index"]

  describe "warmupKnnIndex cross-backend parity" $ do
    -- All three backends must emit the same path, POST method, empty-object
    -- body, and empty query string for the same 'IndexName'.
    let idx = [qqIndexName|shared-index|]

    it "OS1, OS2, OS3 produce the same path segments" $ do
      let path1 = getRawEndpoint (bhRequestEndpoint (OS1Requests.warmupKnnIndex idx))
          path2 = getRawEndpoint (bhRequestEndpoint (OS2Requests.warmupKnnIndex idx))
          path3 = getRawEndpoint (bhRequestEndpoint (OS3Requests.warmupKnnIndex idx))
      path1 `shouldBe` path2
      path2 `shouldBe` path3

    it "OS1, OS2, OS3 all use POST" $ do
      let m1 = bhRequestMethod (OS1Requests.warmupKnnIndex idx)
          m2 = bhRequestMethod (OS2Requests.warmupKnnIndex idx)
          m3 = bhRequestMethod (OS3Requests.warmupKnnIndex idx)
      m1 `shouldBe` "POST"
      m2 `shouldBe` "POST"
      m3 `shouldBe` "POST"

    it "OS1, OS2, OS3 all carry no query string" $ do
      let q1 = getRawEndpointQueries (bhRequestEndpoint (OS1Requests.warmupKnnIndex idx))
          q2 = getRawEndpointQueries (bhRequestEndpoint (OS2Requests.warmupKnnIndex idx))
          q3 = getRawEndpointQueries (bhRequestEndpoint (OS3Requests.warmupKnnIndex idx))
      q1 `shouldBe` []
      q2 `shouldBe` []
      q3 `shouldBe` []

    it "OS1, OS2, OS3 attach identical body bytes" $ do
      let b1 = bhRequestBody (OS1Requests.warmupKnnIndex idx)
          b2 = bhRequestBody (OS2Requests.warmupKnnIndex idx)
          b3 = bhRequestBody (OS3Requests.warmupKnnIndex idx)
      b1 `shouldBe` b2
      b2 `shouldBe` b3

  describe "Acknowledged response decoding" $ do
    it "decodes {\"acknowledged\": true} as Acknowledged True" $ do
      let Just decoded = decode "{\"acknowledged\": true}" :: Maybe Acknowledged
      isAcknowledged decoded `shouldBe` True

    it "decodes {\"acknowledged\": false} as Acknowledged False" $ do
      let Just decoded = decode "{\"acknowledged\": false}" :: Maybe Acknowledged
      isAcknowledged decoded `shouldBe` False

    it "round-trips a known warmup response through the decoder" $ do
      let original = LBS.pack "{\"acknowledged\":true}"
          Just decoded = decode original :: Maybe Acknowledged
      isAcknowledged decoded `shouldBe` True
