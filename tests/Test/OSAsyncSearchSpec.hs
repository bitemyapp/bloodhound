{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.OSAsyncSearchSpec (spec) where

import Data.List (sort)
import qualified Database.Bloodhound.OpenSearch1.Requests as OS1Requests
import qualified Database.Bloodhound.OpenSearch2.Requests as OS2Requests
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import TestsUtils.Import
import Prelude

-- | Pure endpoint-shape tests for the OpenSearch async search plugin
-- (@\/_plugins\/_asynchronous_search@). These mirror the Elasticsearch
-- 'Test.AsyncSearchSpec' shape tests but assert the @\/_plugins\/@ path
-- prefix and the OS-specific function names.
--
-- Only the OpenSearch 3 'Requests' module is exercised here: the three
-- functions produce identical 'BHRequest' values at runtime across
-- 'OpenSearch1.Requests', 'OpenSearch2.Requests' and 'OpenSearch3.Requests'
-- (the async search plugin ships in all three versions with the same surface;
-- only the source spelling differs — OS1 wraps path lists in 'mkEndpoint'
-- explicitly because it lacks @OverloadedLists@). The REST path is the
-- fully-spelled @\/_plugins\/_asynchronous_search@ on every OpenSearch
-- version. JSON decoding of the shared 'AsyncSearchResult' is already pinned
-- by 'Test.AsyncSearchSpec'.
spec :: Spec
spec = describe "OpenSearch Async Search API" $ do
  describe "submitOSAsyncSearch endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "POSTs to /_plugins/_asynchronous_search with no query string" $ do
      let search = mkSearch (Just (MatchAllQuery Nothing)) Nothing
          req = OS3Requests.submitOSAsyncSearch @Value search
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_plugins", "_asynchronous_search"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches the encoded Search as the JSON body" $ do
      let search = mkSearch (Just (MatchAllQuery Nothing)) Nothing
          req = OS3Requests.submitOSAsyncSearch @Value search
      bhRequestBody req `shouldBe` Just (encode search)

    it "tracks the input Search: a different query yields a different body" $ do
      let reqA = OS3Requests.submitOSAsyncSearch @Value (mkSearch (Just (MatchAllQuery Nothing)) Nothing)
          reqB = OS3Requests.submitOSAsyncSearch @Value (mkSearch (Just (TermQuery (Term "user" "bob") Nothing)) Nothing)
      bhRequestBody reqA `shouldNotBe` bhRequestBody reqB

  describe "submitOSAsyncSearchWith URI parameters" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    -- OpenSearch documents only @wait_for_completion@,
    -- @keep_on_completion@ and @keep_alive@ for the
    -- @POST /_plugins/_asynchronous_search@ endpoint; the ES-only
    -- 'assoBatchedReduceSize' and 'assoCcsMinimizeRoundtrips' fields
    -- are silently dropped by 'osAsyncSearchSubmitOptionsParams'.
    let search = mkSearch (Just (MatchAllQuery Nothing)) Nothing

    it "defaultAsyncSearchSubmitOptions emits no params" $ do
      let req = OS3Requests.submitOSAsyncSearchWith @Value defaultAsyncSearchSubmitOptions search
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "defaultAsyncSearchSubmitOptions is byte-identical to submitOSAsyncSearch" $ do
      let reqPlain = OS3Requests.submitOSAsyncSearch @Value search
          reqDef = OS3Requests.submitOSAsyncSearchWith @Value defaultAsyncSearchSubmitOptions search
      bhRequestMethod reqPlain `shouldBe` bhRequestMethod reqDef
      getRawEndpoint (bhRequestEndpoint reqPlain) `shouldBe` getRawEndpoint (bhRequestEndpoint reqDef)
      getRawEndpointQueries (bhRequestEndpoint reqPlain) `shouldBe` getRawEndpointQueries (bhRequestEndpoint reqDef)
      bhRequestBody reqPlain `shouldBe` bhRequestBody reqDef

    it "forwards wait_for_completion=true" $ do
      let opts = defaultAsyncSearchSubmitOptions {assoWaitForCompletion = Just True}
          req = OS3Requests.submitOSAsyncSearchWith @Value opts search
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("wait_for_completion", Just "true")]

    it "forwards keep_on_completion=true" $ do
      let opts = defaultAsyncSearchSubmitOptions {assoKeepOnCompletion = Just True}
          req = OS3Requests.submitOSAsyncSearchWith @Value opts search
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("keep_on_completion", Just "true")]

    it "forwards keep_alive as the KeepAlive wire format" $ do
      let opts = defaultAsyncSearchSubmitOptions {assoKeepAlive = Just (keepAliveDays 5)}
          req = OS3Requests.submitOSAsyncSearchWith @Value opts search
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("keep_alive", Just "5d")]

    it "forwards every OS-supported parameter at once (set semantics — order-insensitive)" $ do
      let opts =
            defaultAsyncSearchSubmitOptions
              { assoWaitForCompletion = Just False,
                assoKeepOnCompletion = Just True,
                assoKeepAlive = Just (keepAliveHours 2)
              }
          req = OS3Requests.submitOSAsyncSearchWith @Value opts search
      sort (getRawEndpointQueries (bhRequestEndpoint req))
        `shouldBe` sort
          [ ("wait_for_completion", Just "false"),
            ("keep_on_completion", Just "true"),
            ("keep_alive", Just "2h")
          ]

    it "silently drops the ES-only batched_reduce_size on the OS path" $ do
      let opts = defaultAsyncSearchSubmitOptions {assoBatchedReduceSize = Just 5}
          req = OS3Requests.submitOSAsyncSearchWith @Value opts search
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "silently drops the ES-only ccs_minimize_roundtrips on the OS path" $ do
      let opts = defaultAsyncSearchSubmitOptions {assoCcsMinimizeRoundtrips = Just True}
          req = OS3Requests.submitOSAsyncSearchWith @Value opts search
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "silently drops both ES-only fields when set together on the OS path" $ do
      let opts =
            defaultAsyncSearchSubmitOptions
              { assoBatchedReduceSize = Just 5,
                assoCcsMinimizeRoundtrips = Just True
              }
          req = OS3Requests.submitOSAsyncSearchWith @Value opts search
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "produces the same path across OS1, OS2 and OS3 (path equivalence)" $ do
      -- OS1 uses 'mkEndpoint' explicitly; OS2/OS3 use 'OverloadedLists'.
      -- Guard against refactors that silently diverge the three modules.
      let opts = defaultAsyncSearchSubmitOptions {assoWaitForCompletion = Just True}
          path1 = getRawEndpoint (bhRequestEndpoint (OS1Requests.submitOSAsyncSearchWith @Value opts search))
          path2 = getRawEndpoint (bhRequestEndpoint (OS2Requests.submitOSAsyncSearchWith @Value opts search))
          path3 = getRawEndpoint (bhRequestEndpoint (OS3Requests.submitOSAsyncSearchWith @Value opts search))
          qs1 = getRawEndpointQueries (bhRequestEndpoint (OS1Requests.submitOSAsyncSearchWith @Value opts search))
          qs2 = getRawEndpointQueries (bhRequestEndpoint (OS2Requests.submitOSAsyncSearchWith @Value opts search))
          qs3 = getRawEndpointQueries (bhRequestEndpoint (OS3Requests.submitOSAsyncSearchWith @Value opts search))
      path1 `shouldBe` ["_plugins", "_asynchronous_search"]
      path1 `shouldBe` path2
      path2 `shouldBe` path3
      qs1 `shouldBe` qs2
      qs2 `shouldBe` qs3

  describe "getOSAsyncSearch endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "GETs /_plugins/_asynchronous_search/{id} when given an AsyncSearchId" $ do
      let req = OS3Requests.getOSAsyncSearch @Value (AsyncSearchId "FmRleEct")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_plugins", "_asynchronous_search", "FmRleEct"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses GET and attaches no body" $ do
      let req = OS3Requests.getOSAsyncSearch @Value (AsyncSearchId "FmRleEct")
      bhRequestMethod req `shouldBe` "GET"
      bhRequestBody req `shouldBe` Nothing

    it "uses a distinct id in the path when given a different AsyncSearchId" $ do
      let req = OS3Requests.getOSAsyncSearch @Value (AsyncSearchId "other-id")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_plugins", "_asynchronous_search", "other-id"]

    it "keeps the id as a single opaque path segment" $ do
      let req = OS3Requests.getOSAsyncSearch @Value (AsyncSearchId "Fm_==_RxD_123")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_plugins", "_asynchronous_search", "Fm_==_RxD_123"]

  describe "deleteOSAsyncSearch endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "DELETEs /_plugins/_asynchronous_search/{id} when given an AsyncSearchId" $ do
      let req = OS3Requests.deleteOSAsyncSearch (AsyncSearchId "FmRleEct")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_plugins", "_asynchronous_search", "FmRleEct"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses DELETE and does not attach a body (DELETE semantics)" $ do
      let req = OS3Requests.deleteOSAsyncSearch (AsyncSearchId "FmRleEct")
      bhRequestMethod req `shouldBe` "DELETE"
      bhRequestBody req `shouldBe` Nothing

    it "uses a distinct id in the path when given a different AsyncSearchId" $ do
      let req = OS3Requests.deleteOSAsyncSearch (AsyncSearchId "other-id")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_plugins", "_asynchronous_search", "other-id"]

    it "keeps the id as a single opaque path segment" $ do
      let req = OS3Requests.deleteOSAsyncSearch (AsyncSearchId "Fm_==_RxD_123")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_plugins", "_asynchronous_search", "Fm_==_RxD_123"]
