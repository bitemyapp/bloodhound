{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.NeuralSearchSpec (spec) where

import Data.Aeson (Value)
import qualified Database.Bloodhound.Common.Requests as Common
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import Database.Bloodhound.OpenSearch3.Types
import TestsUtils.Import
import Prelude

-- | Pure endpoint-shape tests for the Neural Search plugin search wrapper
-- (@POST /_plugins/_neural/search[?index=...]@). The wrapper accepts an
-- optional list of index names which, when non-empty, is appended as a
-- single comma-joined @?index=...@ query string parameter. These tests
-- pin down both branches of that conditional so that a regression in the
-- path or query composition is caught here rather than at runtime.
spec :: Spec
spec = describe "Neural Search API (OS3 wrapper)" $ do
  describe "neuralSearch endpoint shape" $ do
    it "POSTs to /_plugins/_neural/search with no query when indices is empty" $ do
      let req = OS3Requests.neuralSearch @Value [] (Common.mkSearch Nothing Nothing)
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "search"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches the serialized Search body" $ do
      let search = Common.mkSearch Nothing Nothing
      let req = OS3Requests.neuralSearch @Value [] search
      bhRequestBody req `shouldBe` Just (encode search)

    it "appends ?index=<name> when a single index is supplied" $ do
      let req = OS3Requests.neuralSearch @Value [[qqIndexName|my-index|]] (Common.mkSearch Nothing Nothing)
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "search"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("index", Just "my-index")]

    it "comma-joins multiple index names under ?index=" $ do
      let req =
            OS3Requests.neuralSearch
              @Value
              [[qqIndexName|idx-a|], [qqIndexName|idx-b|], [qqIndexName|idx-c|]]
              (Common.mkSearch Nothing Nothing)
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "search"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("index", Just "idx-a,idx-b,idx-c")]

    it "uses the POST method regardless of the index list" $ do
      let req = OS3Requests.neuralSearch @Value [[qqIndexName|foo|]] (Common.mkSearch Nothing Nothing)
      bhRequestMethod req `shouldBe` "POST"
