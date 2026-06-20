{-# LANGUAGE OverloadedStrings #-}

module Test.SLMSpec (spec) where

import Data.Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Database.Bloodhound.Common.Requests as Common
import TestsUtils.Import
import Prelude

samplePutBodyBytes :: LBS.ByteString
samplePutBodyBytes =
  "{\
  \  \"schedule\": \"0 30 1 * * ?\",\
  \  \"name\": \"<nightly-snapshots-{now/d}>\",\
  \  \"repository\": \"my-repo\",\
  \  \"config\": {\
  \    \"ignore_unavailable\": false,\
  \    \"include_global_state\": false,\
  \    \"indices\": [\"data-*\", \"important\"],\
  \    \"partial\": false\
  \  },\
  \  \"retention\": {\
  \    \"expire_after\": \"30d\",\
  \    \"min_count\": 5,\
  \    \"max_count\": 50\
  \  }\
  \}"

spec :: Spec
spec = describe "Snapshot Lifecycle Management (SLM) API" $ do
  describe "SLMPolicyId JSON" $ do
    it "round-trips as a bare JSON string" $ do
      let Just decoded = decode "\"my-policy\"" :: Maybe SLMPolicyId
      unSLMPolicyId decoded `shouldBe` "my-policy"
      encode (SLMPolicyId "my-policy") `shouldBe` "\"my-policy\""

    it "rejects a non-string value" $ do
      let decoded = decode "42" :: Maybe SLMPolicyId
      decoded `shouldBe` Nothing

  describe "SLMPolicy JSON (PUT body)" $ do
    it "encodes the carried Value verbatim (no 'policy' wrapping)" $ do
      let body = object ["schedule" .= String "0 0 1 * * ?"]
          encoded = encode (SLMPolicy body)
      encoded `shouldBe` "{\"schedule\":\"0 0 1 * * ?\"}"

    it "decodes an object body verbatim" $ do
      let Just decoded = decode samplePutBodyBytes :: Maybe SLMPolicy
          Just expected = decode samplePutBodyBytes :: Maybe Value
      unSLMPolicy decoded `shouldBe` expected

    it "round-trips through ToJSON/FromJSON" $ do
      let Just decoded = decode samplePutBodyBytes :: Maybe SLMPolicy
      (decode . encode) decoded `shouldBe` Just decoded

    it "rejects a non-object body (array)" $ do
      let decoded = decode "[1,2,3]" :: Maybe SLMPolicy
      decoded `shouldBe` Nothing

    it "rejects a non-object body (bare number)" $ do
      let decoded = decode "5" :: Maybe SLMPolicy
      decoded `shouldBe` Nothing

    it "rejects invalid JSON" $ do
      let decoded = decode "{ this is not json" :: Maybe SLMPolicy
      decoded `shouldBe` Nothing

  describe "putSLMPolicy endpoint shape" $ do
    let body = SLMPolicy (object ["schedule" .= String "0 0 1 * * ?"])
        req = Common.putSLMPolicy (SLMPolicyId "my-policy") body

    it "PUTs /_slm/policy/{id}" $ do
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_slm", "policy", "my-policy"]

    it "uses the PUT method" $ do
      bhRequestMethod req `shouldBe` "PUT"

    it "attaches the encoded policy as the request body" $ do
      bhRequestBody req `shouldBe` Just (encode body)

    it "carries no query string" $ do
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses a distinct id in the path when given a different SLMPolicyId" $ do
      let req' = Common.putSLMPolicy (SLMPolicyId "other") body
      getRawEndpoint (bhRequestEndpoint req') `shouldBe` ["_slm", "policy", "other"]
