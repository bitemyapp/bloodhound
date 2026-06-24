{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.NeuralWarmupSpec (spec) where

import Database.Bloodhound.Client.Cluster (BackendType (..))
import qualified Database.Bloodhound.OpenSearch1.Requests as OS1Requests
import qualified Database.Bloodhound.OpenSearch2.Requests as OS2Requests
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import TestsUtils.Common
import TestsUtils.Import
import Prelude

-- | Pure endpoint-shape tests for the Neural Search plugin warmup API
-- (@POST /_plugins/_neural/warmup\/{index}@) across OpenSearch 1, 2, and 3.
-- These mirror 'Test.OSAsyncSearchSpec's shape tests but assert the
-- @\/_plugins\/_neural\/warmup@ path, the POST method, the empty-object
-- body, and cross-backend parity. JSON decoding of the shared
-- 'ShardsResult' response is re-verified here on the warmup response
-- shape (@{\"_shards\":{...}}@). The wire shape for the neural warmup
-- API is inferred from the sibling k-NN warmup API (live-verified
-- against OS 2.19.5 \/ 3.7.0 in bead bloodhound-vvj); live confirmation
-- against a neural-sparse index is still pending (see beads
-- bloodhound-04f.6.2.7 and bloodhound-fxn).
spec :: Spec
spec = describe "Neural Warmup API" $ do
  describe "warmupNeuralIndex endpoint shape (OpenSearch 3)" $ do
    it "POSTs to /_plugins/_neural/warmup/{index} when given an IndexName" $ do
      let req = OS3Requests.warmupNeuralIndex [[qqIndexName|my-index|]]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS3Requests.warmupNeuralIndex [[qqIndexName|my-index|]]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS3Requests.warmupNeuralIndex [[qqIndexName|other-index|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "other-index"]

    it "keeps the index name as a single opaque path segment" $ do
      let req = OS3Requests.warmupNeuralIndex [[qqIndexName|my-index_42|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "my-index_42"]

  describe "warmupNeuralIndex endpoint shape (OpenSearch 2)" $ do
    it "POSTs to /_plugins/_neural/warmup/{index} when given an IndexName" $ do
      let req = OS2Requests.warmupNeuralIndex [[qqIndexName|my-index|]]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS2Requests.warmupNeuralIndex [[qqIndexName|my-index|]]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS2Requests.warmupNeuralIndex [[qqIndexName|other-index|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "other-index"]

  describe "warmupNeuralIndex endpoint shape (OpenSearch 1)" $ do
    it "POSTs to /_plugins/_neural/warmup/{index} when given an IndexName" $ do
      let req = OS1Requests.warmupNeuralIndex [[qqIndexName|my-index|]]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS1Requests.warmupNeuralIndex [[qqIndexName|my-index|]]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS1Requests.warmupNeuralIndex [[qqIndexName|other-index|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "other-index"]

  -- ---------------------------------------------------------------- --
  -- Multi-index (comma-separated) path rendering: bloodhound-6jy.    --
  -- The Neural Warmup API documents comma-separated lists and index  --
  -- patterns in the {index} path segment; the [IndexName] argument    --
  -- is rendered as a single comma-joined segment, matching the       --
  -- OpenSearch multi-target syntax.                                  --
  -- ---------------------------------------------------------------- --
  describe "warmupNeuralIndex multi-index path rendering (OpenSearch 3)" $ do
    it "renders [i1,i2,i3] as a single comma-joined path segment" $ do
      let req =
            OS3Requests.warmupNeuralIndex
              [[qqIndexName|index1|], [qqIndexName|index2|], [qqIndexName|index3|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "index1,index2,index3"]

    it "preserves index name order in the comma-joined segment" $ do
      let req =
            OS3Requests.warmupNeuralIndex
              [[qqIndexName|zebra|], [qqIndexName|alpha|], [qqIndexName|mike|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "zebra,alpha,mike"]

    it "renders an empty segment for an empty index list (server will error)" $ do
      let req = OS3Requests.warmupNeuralIndex []
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", ""]

  describe "warmupNeuralIndex multi-index path rendering (OpenSearch 2)" $ do
    it "renders [i1,i2] as a single comma-joined path segment" $ do
      let req =
            OS2Requests.warmupNeuralIndex [[qqIndexName|index1|], [qqIndexName|index2|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "index1,index2"]

  describe "warmupNeuralIndex multi-index path rendering (OpenSearch 1)" $ do
    it "renders [i1,i2] as a single comma-joined path segment" $ do
      let req =
            OS1Requests.warmupNeuralIndex [[qqIndexName|index1|], [qqIndexName|index2|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "warmup", "index1,index2"]

  describe "warmupNeuralIndex cross-backend parity" $ do
    -- All three backends must emit the same path, POST method, empty-object
    -- body, and empty query string for the same 'IndexName'.
    let idx = [qqIndexName|shared-index|]

    it "OS1, OS2, OS3 produce the same path segments" $ do
      let path1 = getRawEndpoint (bhRequestEndpoint (OS1Requests.warmupNeuralIndex [idx]))
          path2 = getRawEndpoint (bhRequestEndpoint (OS2Requests.warmupNeuralIndex [idx]))
          path3 = getRawEndpoint (bhRequestEndpoint (OS3Requests.warmupNeuralIndex [idx]))
      path1 `shouldBe` path2
      path2 `shouldBe` path3

    it "OS1, OS2, OS3 all use POST" $ do
      let m1 = bhRequestMethod (OS1Requests.warmupNeuralIndex [idx])
          m2 = bhRequestMethod (OS2Requests.warmupNeuralIndex [idx])
          m3 = bhRequestMethod (OS3Requests.warmupNeuralIndex [idx])
      m1 `shouldBe` "POST"
      m2 `shouldBe` "POST"
      m3 `shouldBe` "POST"

    it "OS1, OS2, OS3 all carry no query string" $ do
      let q1 = getRawEndpointQueries (bhRequestEndpoint (OS1Requests.warmupNeuralIndex [idx]))
          q2 = getRawEndpointQueries (bhRequestEndpoint (OS2Requests.warmupNeuralIndex [idx]))
          q3 = getRawEndpointQueries (bhRequestEndpoint (OS3Requests.warmupNeuralIndex [idx]))
      q1 `shouldBe` []
      q2 `shouldBe` []
      q3 `shouldBe` []

    it "OS1, OS2, OS3 attach identical body bytes" $ do
      let b1 = bhRequestBody (OS1Requests.warmupNeuralIndex [idx])
          b2 = bhRequestBody (OS2Requests.warmupNeuralIndex [idx])
          b3 = bhRequestBody (OS3Requests.warmupNeuralIndex [idx])
      b1 `shouldBe` b2
      b2 `shouldBe` b3

  describe "ShardsResult response decoding" $ do
    -- Pure unit tests (no OS round-trip): lock the 'FromJSON ShardsResult'
    -- decoder against the wire shape inferred for
    -- @POST /_plugins/_neural/warmup\/{index}@. The sibling k-NN warmup
    -- API returns the @_shards@ envelope against live OS 2.19.5 \/ 3.7.0,
    -- so by analogy 'warmupNeuralIndex' is typed as 'ShardsResult'. Live
    -- confirmation against a neural-sparse index is still pending (see
    -- bead bloodhound-04f.6.2.7); these tests pin the assumed shape so
    -- any future change has to update them.
    it "decodes {\"_shards\":{\"total\":2,\"successful\":1,\"skipped\":0,\"failed\":0}} into ShardsResult" $ do
      let payload = "{\"_shards\":{\"total\":2,\"successful\":1,\"skipped\":0,\"failed\":0}}"
          Just decoded = decode payload :: Maybe ShardsResult
      decoded `shouldBe` ShardsResult (ShardResult 2 1 0 0)

    it "rejects a payload missing the _shards envelope" $ do
      let payload = "{\"acknowledged\":true}"
          decoded = decode payload :: Maybe ShardsResult
      decoded `shouldBe` Nothing

  -- ---------------------------------------------------------------- --
  -- Live round-trip: gated on OpenSearch backends only (the Neural    --
  -- Search plugin is OS-specific). Still SKIPPED with explicit        --
  -- pendingWith because the wire shape cannot be captured against     --
  -- the existing 'osKnnTestIndex' fixture:                            --
  --                                                                    --
  -- The endpoint exists, but live OS rejects POST against a knn-      --
  -- vector index with @Request rejected. Indices [...] don't          --
  -- support neural_sparse_warmup_action operation@ (HTTP 400). The    --
  -- warmup API targets the neural-sparse caches, which require an     --
  -- index with the right field type / search pipeline —              --
  -- 'osKnnTestIndex' is the wrong shape. The library's test           --
  -- fixtures don't model a neural-sparse index, so the live           --
  -- round-trip can't be exercised without new fixtures.               --
  --                                                                    --
  -- The return type has nevertheless been switched from               --
  -- 'Acknowledged' to 'ShardsResult' by analogy with the sibling      --
  -- k-NN warmup API (live-verified to return @{\"_shards\":{...}}@).  --
  -- Live confirmation of the wire shape is pending new               --
  -- fixtures (tracked in bead bloodhound-04f.6.2.7).                  --
  -- ---------------------------------------------------------------- --
  describe "warmupNeuralIndex live round-trip" $
    backendSpecific [OpenSearch1, OpenSearch2, OpenSearch3] $
      it "returns ShardsResult against a freshly-created neural-sparse index" $
        pendingWith $
          "Live OS 2.19.5 / 3.7.0 reject POST /_plugins/_neural/"
            <> "warmup/{index} with HTTP 400 'Request rejected. "
            <> "Indices [...] don't support neural_sparse_warmup_"
            <> "action operation.' The endpoint requires a neural-"
            <> "sparse index, not the knn_vector index the test "
            <> "fixtures create. The return type is now ShardsResult "
            <> "(inferred from the sibling k-NN warmup API); live "
            <> "confirmation of the wire shape is pending new neural-"
            <> "sparse fixtures (tracked in bloodhound-fxn and "
            <> "bloodhound-04f.6.2.7)."
