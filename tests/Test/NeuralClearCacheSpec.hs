{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.NeuralClearCacheSpec (spec) where

import Database.Bloodhound.Client.Cluster (BackendType (..))
import qualified Database.Bloodhound.OpenSearch1.Requests as OS1Requests
import qualified Database.Bloodhound.OpenSearch2.Requests as OS2Requests
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import TestsUtils.Common
import TestsUtils.Import
import Prelude

-- | Pure endpoint-shape tests for the Neural Search plugin Clear Cache API
-- (@POST /_plugins/_neural/clear_cache\/{index}@) across OpenSearch 1, 2,
-- and 3. These mirror 'Test.NeuralWarmupSpec's shape tests but assert the
-- @\/_plugins\/_neural\/clear_cache@ path, the POST method, the
-- empty-object body, and cross-backend parity. JSON decoding of the
-- shared 'ShardsResult' response is re-verified here on the clear-cache
-- response shape (@{\"_shards\":{...}}@). The wire shape for the neural
-- clear-cache API is inferred from the sibling k-NN clear-cache API
-- (live-verified against OS 2.19.5 \/ 3.7.0 in bead bloodhound-vvj);
-- live confirmation against a neural-sparse index is still pending
-- (see beads bloodhound-04f.6.2.7 and bloodhound-uf5).
spec :: Spec
spec = describe "Neural Clear Cache API" $ do
  describe "clearNeuralCache endpoint shape (OpenSearch 3)" $ do
    it "POSTs to /_plugins/_neural/clear_cache/{index} when given an IndexName" $ do
      let req = OS3Requests.clearNeuralCache [[qqIndexName|my-index|]]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS3Requests.clearNeuralCache [[qqIndexName|my-index|]]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS3Requests.clearNeuralCache [[qqIndexName|other-index|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "other-index"]

    it "keeps the index name as a single opaque path segment" $ do
      let req = OS3Requests.clearNeuralCache [[qqIndexName|my-index_42|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "my-index_42"]

  describe "clearNeuralCache endpoint shape (OpenSearch 2)" $ do
    it "POSTs to /_plugins/_neural/clear_cache/{index} when given an IndexName" $ do
      let req = OS2Requests.clearNeuralCache [[qqIndexName|my-index|]]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS2Requests.clearNeuralCache [[qqIndexName|my-index|]]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS2Requests.clearNeuralCache [[qqIndexName|other-index|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "other-index"]

  describe "clearNeuralCache endpoint shape (OpenSearch 1)" $ do
    it "POSTs to /_plugins/_neural/clear_cache/{index} when given an IndexName" $ do
      let req = OS1Requests.clearNeuralCache [[qqIndexName|my-index|]]
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "my-index"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches an empty JSON object as the body" $ do
      let req = OS1Requests.clearNeuralCache [[qqIndexName|my-index|]]
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "uses a distinct index in the path when given a different IndexName" $ do
      let req = OS1Requests.clearNeuralCache [[qqIndexName|other-index|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "other-index"]

  -- ---------------------------------------------------------------- --
  -- Multi-index (comma-separated) path rendering: bloodhound-6jy.    --
  -- The Neural Clear Cache API documents comma-separated lists and   --
  -- index patterns in the {index} path segment; the [IndexName]       --
  -- argument is rendered as a single comma-joined segment, matching   --
  -- the OpenSearch multi-target syntax.                              --
  -- ---------------------------------------------------------------- --
  describe "clearNeuralCache multi-index path rendering (OpenSearch 3)" $ do
    it "renders [i1,i2,i3] as a single comma-joined path segment" $ do
      let req =
            OS3Requests.clearNeuralCache
              [[qqIndexName|index1|], [qqIndexName|index2|], [qqIndexName|index3|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "index1,index2,index3"]

    it "preserves index name order in the comma-joined segment" $ do
      let req =
            OS3Requests.clearNeuralCache
              [[qqIndexName|zebra|], [qqIndexName|alpha|], [qqIndexName|mike|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "zebra,alpha,mike"]

    it "renders an empty segment for an empty index list (server will error)" $ do
      let req = OS3Requests.clearNeuralCache []
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", ""]

  describe "clearNeuralCache multi-index path rendering (OpenSearch 2)" $ do
    it "renders [i1,i2] as a single comma-joined path segment" $ do
      let req =
            OS2Requests.clearNeuralCache [[qqIndexName|index1|], [qqIndexName|index2|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "index1,index2"]

  describe "clearNeuralCache multi-index path rendering (OpenSearch 1)" $ do
    it "renders [i1,i2] as a single comma-joined path segment" $ do
      let req =
            OS1Requests.clearNeuralCache [[qqIndexName|index1|], [qqIndexName|index2|]]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "index1,index2"]

  describe "clearNeuralCache cross-backend parity" $ do
    -- All three backends must emit the same path, POST method, empty-object
    -- body, and empty query string for the same 'IndexName'.
    let idx = [qqIndexName|shared-index|]

    it "OS1, OS2, OS3 produce the same path segments" $ do
      let path1 = getRawEndpoint (bhRequestEndpoint (OS1Requests.clearNeuralCache [idx]))
          path2 = getRawEndpoint (bhRequestEndpoint (OS2Requests.clearNeuralCache [idx]))
          path3 = getRawEndpoint (bhRequestEndpoint (OS3Requests.clearNeuralCache [idx]))
      path1 `shouldBe` path2
      path2 `shouldBe` path3

    it "OS1, OS2, OS3 all use POST" $ do
      let m1 = bhRequestMethod (OS1Requests.clearNeuralCache [idx])
          m2 = bhRequestMethod (OS2Requests.clearNeuralCache [idx])
          m3 = bhRequestMethod (OS3Requests.clearNeuralCache [idx])
      m1 `shouldBe` "POST"
      m2 `shouldBe` "POST"
      m3 `shouldBe` "POST"

    it "OS1, OS2, OS3 all carry no query string" $ do
      let q1 = getRawEndpointQueries (bhRequestEndpoint (OS1Requests.clearNeuralCache [idx]))
          q2 = getRawEndpointQueries (bhRequestEndpoint (OS2Requests.clearNeuralCache [idx]))
          q3 = getRawEndpointQueries (bhRequestEndpoint (OS3Requests.clearNeuralCache [idx]))
      q1 `shouldBe` []
      q2 `shouldBe` []
      q3 `shouldBe` []

    it "OS1, OS2, OS3 attach identical body bytes" $ do
      let b1 = bhRequestBody (OS1Requests.clearNeuralCache [idx])
          b2 = bhRequestBody (OS2Requests.clearNeuralCache [idx])
          b3 = bhRequestBody (OS3Requests.clearNeuralCache [idx])
      b1 `shouldBe` b2
      b2 `shouldBe` b3

  describe "clearNeuralCache is distinct from warmupNeuralIndex" $ do
    -- Guards against an accidental copy-paste regression where
    -- clearNeuralCache silently re-uses the warmup endpoint. The two APIs
    -- share an identical wire shape (POST + empty body + ShardsResult
    -- response), differing only in the @warmup@ vs @clear_cache@ path
    -- segment, so the path is the single distinguishing feature.
    let idx = [qqIndexName|shared-index|]

    it "OS1 clear_cache path differs from warmup path" $ do
      let clearPath = getRawEndpoint (bhRequestEndpoint (OS1Requests.clearNeuralCache [idx]))
          warmupPath = getRawEndpoint (bhRequestEndpoint (OS1Requests.warmupNeuralIndex [idx]))
      clearPath `shouldNotBe` warmupPath

    it "OS2 clear_cache path differs from warmup path" $ do
      let clearPath = getRawEndpoint (bhRequestEndpoint (OS2Requests.clearNeuralCache [idx]))
          warmupPath = getRawEndpoint (bhRequestEndpoint (OS2Requests.warmupNeuralIndex [idx]))
      clearPath `shouldNotBe` warmupPath

    it "OS3 clear_cache path differs from warmup path" $ do
      let clearPath = getRawEndpoint (bhRequestEndpoint (OS3Requests.clearNeuralCache [idx]))
          warmupPath = getRawEndpoint (bhRequestEndpoint (OS3Requests.warmupNeuralIndex [idx]))
      clearPath `shouldNotBe` warmupPath

  describe "ShardsResult response decoding" $ do
    -- Pure unit tests (no OS round-trip): lock the 'FromJSON ShardsResult'
    -- decoder against the wire shape inferred for
    -- @POST /_plugins/_neural/clear_cache\/{index}@. The sibling k-NN
    -- clear-cache API returns the @_shards@ envelope against live OS
    -- 2.19.5 \/ 3.7.0, so by analogy 'clearNeuralCache' is typed as
    -- 'ShardsResult'. Live confirmation against a neural-sparse index is
    -- still pending (see bead bloodhound-04f.6.2.7); these tests pin the
    -- assumed shape so any future change has to update them.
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
  -- support neural_sparse_clear_cache_action operation@ (HTTP 400).   --
  -- The clear-cache API targets the neural-/sparse-search caches,     --
  -- which require an index with the right field type / search         --
  -- pipeline — 'osKnnTestIndex' is the wrong shape. The library's     --
  -- test fixtures don't model a neural-sparse index, so the live      --
  -- round-trip can't be exercised without new fixtures.               --
  --                                                                    --
  -- The return type has nevertheless been switched from               --
  -- 'Acknowledged' to 'ShardsResult' by analogy with the sibling      --
  -- k-NN clear-cache API (live-verified to return @{\"_shards\":{...}}@). --
  -- Live confirmation of the neural wire shape is pending new         --
  -- fixtures (tracked in bead bloodhound-04f.6.2.7).                  --
  -- ---------------------------------------------------------------- --
  describe "clearNeuralCache live round-trip" $
    backendSpecific [OpenSearch1, OpenSearch2, OpenSearch3] $
      it "returns ShardsResult against a freshly-created neural-sparse index" $
        pendingWith $
          "Live OS 2.19.5 / 3.7.0 reject POST /_plugins/_neural/"
            <> "clear_cache/{index} with HTTP 400 'Request rejected. "
            <> "Indices [...] don't support neural_sparse_clear_cache_"
            <> "action operation.' The endpoint requires a neural-"
            <> "sparse index, not the knn_vector index the test "
            <> "fixtures create. The return type is now ShardsResult "
            <> "(inferred from the sibling k-NN clear-cache API); "
            <> "live confirmation of the wire shape is pending new "
            <> "neural-sparse fixtures (tracked in bloodhound-uf5 and "
            <> "bloodhound-04f.6.2.7)."
