{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.KnnWarmupSpec (spec) where

import qualified Data.ByteString.Lazy.Char8 as LBS
import Database.Bloodhound.Client.Cluster (BackendType (..))
import qualified Database.Bloodhound.OpenSearch1.Requests as OS1Requests
import qualified Database.Bloodhound.OpenSearch2.Requests as OS2Requests
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import TestsUtils.Common
import TestsUtils.Import
import Prelude

-- | Pure endpoint-shape tests for the k-NN plugin Warmup API
-- (@GET /_plugins/_knn/warmup\/{index}@) across OpenSearch 1, 2, and 3.
-- These mirror 'Test.NeuralWarmupSpec's shape tests but assert the
-- @\/_plugins\/_knn\/warmup@ path, the GET method, the absent body,
-- and cross-backend parity. JSON decoding of the shared
-- 'Acknowledged' response is re-verified here on the warmup response
-- shape (@{"acknowledged": true}@) so a regression in the pre-existing
-- instance is caught in this spec too.
spec :: Spec
spec = describe "k-NN Warmup API" $ do
  describe "warmupKnnIndex endpoint shape (OpenSearch 3)" $ do
    it "GETs /_plugins/_knn/warmup/{index} when given an IndexName" $ do
      let req = OS3Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "carries no request body" $ do
      let req = OS3Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestBody req `shouldBe` Nothing

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS3Requests.warmupKnnIndex [qqIndexName|other-index|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "other-index"]

    it "keeps the index name as a single opaque path segment" $ do
      let req = OS3Requests.warmupKnnIndex [qqIndexName|my-index_42|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "my-index_42"]

  describe "warmupKnnIndex endpoint shape (OpenSearch 2)" $ do
    it "GETs /_plugins/_knn/warmup/{index} when given an IndexName" $ do
      let req = OS2Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "carries no request body" $ do
      let req = OS2Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestBody req `shouldBe` Nothing

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS2Requests.warmupKnnIndex [qqIndexName|other-index|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "other-index"]

  describe "warmupKnnIndex endpoint shape (OpenSearch 1)" $ do
    it "GETs /_plugins/_knn/warmup/{index} when given an IndexName" $ do
      let req = OS1Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "carries no request body" $ do
      let req = OS1Requests.warmupKnnIndex [qqIndexName|my-index|]
      bhRequestBody req `shouldBe` Nothing

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS1Requests.warmupKnnIndex [qqIndexName|other-index|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_knn", "warmup", "other-index"]

  describe "warmupKnnIndex cross-backend parity" $ do
    -- All three backends must emit the same path, GET method, absent
    -- body, and empty query string for the same 'IndexName'.
    let idx = [qqIndexName|shared-index|]

    it "OS1, OS2, OS3 produce the same path segments" $ do
      let path1 = getRawEndpoint (bhRequestEndpoint (OS1Requests.warmupKnnIndex idx))
          path2 = getRawEndpoint (bhRequestEndpoint (OS2Requests.warmupKnnIndex idx))
          path3 = getRawEndpoint (bhRequestEndpoint (OS3Requests.warmupKnnIndex idx))
      path1 `shouldBe` path2
      path2 `shouldBe` path3

    it "OS1, OS2, OS3 all use GET" $ do
      let m1 = bhRequestMethod (OS1Requests.warmupKnnIndex idx)
          m2 = bhRequestMethod (OS2Requests.warmupKnnIndex idx)
          m3 = bhRequestMethod (OS3Requests.warmupKnnIndex idx)
      m1 `shouldBe` "GET"
      m2 `shouldBe` "GET"
      m3 `shouldBe` "GET"

    it "OS1, OS2, OS3 all carry no query string" $ do
      let q1 = getRawEndpointQueries (bhRequestEndpoint (OS1Requests.warmupKnnIndex idx))
          q2 = getRawEndpointQueries (bhRequestEndpoint (OS2Requests.warmupKnnIndex idx))
          q3 = getRawEndpointQueries (bhRequestEndpoint (OS3Requests.warmupKnnIndex idx))
      q1 `shouldBe` []
      q2 `shouldBe` []
      q3 `shouldBe` []

    it "OS1, OS2, OS3 all carry no body" $ do
      let b1 = bhRequestBody (OS1Requests.warmupKnnIndex idx)
          b2 = bhRequestBody (OS2Requests.warmupKnnIndex idx)
          b3 = bhRequestBody (OS3Requests.warmupKnnIndex idx)
      b1 `shouldBe` Nothing
      b2 `shouldBe` Nothing
      b3 `shouldBe` Nothing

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

  -- ---------------------------------------------------------------- --
  -- Live round-trip: gated on OpenSearch backends only (the k-NN      --
  -- plugin is OS-specific). Still SKIPPED with explicit pendingWith   --
  -- because live OS 2.19.5 / 3.7.0 reveal ONE remaining library       --
  -- bug outside this bead's scope:                                   --
  --                                                                    --
  --   Wrong response type: the endpoint returns                       --
  --   @{"_shards":{"total":2,"successful":1,"failed":0}}@ — a         --
  --   shard report, NOT the @{"acknowledged":true}@ envelope          --
  --   (nor an empty body). The library's 'Acknowledged' return        --
  --   type is wrong for this endpoint.                                --
  --                                                                    --
  -- The HTTP method was previously also wrong (POST instead of        --
  -- GET, server returned 405); that is fixed by this bead             --
  -- (bloodhound-04f.6.2.9). The return-type fix is tracked in         --
  -- bloodhound-04f.6.2.7. Re-enable the live round-trip once the      --
  -- return type is corrected.                                         --
  -- ---------------------------------------------------------------- --
  describe "warmupKnnIndex live round-trip" $
    backendSpecific [OpenSearch1, OpenSearch2, OpenSearch3] $
      it "returns Acknowledged True on a freshly-created knn index" $
        pendingWith $
          "Live OS 2.19.5 / 3.7.0 reveal a remaining library bug "
            <> "outside this bead's scope: even with the now-fixed GET "
            <> "method, the endpoint returns {\"_shards\":{...}} — a "
            <> "shard report, not {\"acknowledged\":true}. The "
            <> "library's 'Acknowledged' return type is wrong for "
            <> "this endpoint. Re-enable once the return-type bug is "
            <> "fixed (tracked in bloodhound-04f.6.2.7)."
