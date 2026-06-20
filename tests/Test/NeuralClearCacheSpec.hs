{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.NeuralClearCacheSpec (spec) where

import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import Database.Bloodhound.OpenSearch3.Types
import TestsUtils.Import
import Prelude

-- | Representative 'Acknowledged' response body emitted by the Neural
-- Search plugin's clear-cache endpoint. The body is the standard ES/OS
-- ack envelope, identical in shape to the one returned by index refresh,
-- alias update, and async-search delete endpoints.
sampleAckBody :: LBS.ByteString
sampleAckBody = "{\"acknowledged\":true}"

spec :: Spec
spec = describe "Neural clear_cache API" $ do
  describe "Acknowledged JSON" $ do
    it "decodes {\"acknowledged\":true} to Acknowledged True" $ do
      decode sampleAckBody `shouldBe` Just (Acknowledged True)

    it "decodes {\"acknowledged\":false} to Acknowledged False" $ do
      decode "{\"acknowledged\":false}" `shouldBe` Just (Acknowledged False)

    it "rejects a missing acknowledged key" $ do
      decode "{}" `shouldBe` (Nothing :: Maybe Acknowledged)

    it "rejects a non-boolean acknowledged value" $ do
      decode "{\"acknowledged\":\"yes\"}" `shouldBe` (Nothing :: Maybe Acknowledged)

    it "rejects a top-level array" $ do
      decode "[]" `shouldBe` (Nothing :: Maybe Acknowledged)

    it "rejects a bare scalar" $ do
      decode "true" `shouldBe` (Nothing :: Maybe Acknowledged)

    it "rejects malformed JSON" $ do
      decode "{ not json" `shouldBe` (Nothing :: Maybe Acknowledged)

  describe "clearNeuralCache endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "POSTs to /_plugins/_neural/clear_cache/{index}" $ do
      let req = OS3Requests.clearNeuralCache [qqIndexName|my-index|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "my-index"]

    it "substitutes the index name verbatim" $ do
      let req = OS3Requests.clearNeuralCache [qqIndexName|product_vectors_v2|]
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_neural", "clear_cache", "product_vectors_v2"]

    it "uses the POST method" $ do
      let req = OS3Requests.clearNeuralCache [qqIndexName|my-index|]
      bhRequestMethod req `shouldBe` "POST"

    it "sends an empty body (POST with emptyBody)" $ do
      let req = OS3Requests.clearNeuralCache [qqIndexName|my-index|]
      bhRequestBody req `shouldBe` Just ""

    it "does not attach any query string" $ do
      let req = OS3Requests.clearNeuralCache [qqIndexName|my-index|]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
