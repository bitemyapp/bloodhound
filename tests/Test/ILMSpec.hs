{-# LANGUAGE OverloadedStrings #-}

module Test.ILMSpec (spec) where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.List (sort)
import qualified Database.Bloodhound.Common.Requests as Common
import TestsUtils.Import
import Prelude

-- | Fixture mimicking the @GET /_ilm/policy@ response (two policies, keyed
-- by id). Adapted from the shape documented at
-- https://www.elastic.co/guide/en/elasticsearch/reference/current/ilm-get-lifecycle.html.
sampleListResponse :: LBS.ByteString
sampleListResponse =
  "{\
  \  \"my_policy\": {\
  \    \"version\": 1,\
  \    \"modified_date\": 1580000000000,\
  \    \"modified_date_string\": \"2020-01-26T06:53:20.000Z\",\
  \    \"policy\": {\
  \      \"phases\": {\
  \        \"warm\": {\
  \          \"min_age\": \"10d\",\
  \          \"actions\": { \"forcemerge\": { \"max_num_segments\": 1 } }\
  \        }\
  \      }\
  \    },\
  \    \"in_use_by\": {\
  \      \"indices\": [\"logs-2020-01-26-000001\"],\
  \      \"data_streams\": []\
  \    }\
  \  },\
  \  \"other_policy\": {\
  \    \"version\": 3,\
  \    \"modified_date\": 1590000000000,\
  \    \"modified_date_string\": \"2020-05-21T00:00:00.000Z\",\
  \    \"policy\": { \"phases\": {} }\
  \  }\
  \}"

-- | Fixture mimicking the @GET /_ilm/policy/{id}@ response. ES still wraps the
-- single policy in a one-entry object keyed by id.
sampleSingleResponse :: LBS.ByteString
sampleSingleResponse =
  "{\
  \  \"my_policy\": {\
  \    \"version\": 1,\
  \    \"modified_date\": -1,\
  \    \"modified_date_string\": \"2020-01-26T06:53:20.000Z\",\
  \    \"policy\": {\
  \      \"phases\": {\
  \        \"hot\": {\
  \          \"min_age\": \"0ms\",\
  \          \"actions\": { \"rollover\": { \"max_size\": \"50gb\" } }\
  \        }\
  \      }\
  \    }\
  \  }\
  \}"

policyIdKey :: ILMPolicyInfo -> Text
policyIdKey = unILMPolicyId . ilmPolicyInfoId

spec :: Spec
spec = describe "Index Lifecycle Management (ILM) API" $ do
  describe "ILMInUseBy JSON" $ do
    it "decodes both indices and data_streams" $ do
      let decoded =
            decode "{ \"indices\": [\"a\", \"b\"], \"data_streams\": [\"ds1\"] }" ::
              Maybe ILMInUseBy
      (map unIndexName . ilmInUseByIndices <$> decoded) `shouldBe` Just ["a", "b"]
      (ilmInUseByDataStreams <$> decoded) `shouldBe` Just ["ds1"]

    it "defaults missing arrays to []" $ do
      let decoded = decode "{}" :: Maybe ILMInUseBy
      (ilmInUseByIndices <$> decoded) `shouldBe` Just []
      (ilmInUseByDataStreams <$> decoded) `shouldBe` Just []

    it "round-trips through ToJSON/FromJSON" $ do
      let Just decoded =
            decode "{ \"indices\": [\"x\"], \"data_streams\": [\"y\"] }" ::
              Maybe ILMInUseBy
      (decode . encode) decoded `shouldBe` Just decoded

  describe "ILMPolicyInfo JSON (inner body)" $ do
    -- The standalone decoder fills ilmPolicyInfoId with a placeholder ""
    -- because the id is the JSON object key in the outer response, not a
    -- field in the inner value. The outer ILMPolicies decoder overrides it.
    it "decodes a single policy body (id stays as the placeholder)" $ do
      let Just (Object o) = decode sampleSingleResponse
          Just body = KM.lookup "my_policy" o
          decoded = parseMaybe parseJSON body :: Maybe ILMPolicyInfo
      ilmPolicyInfoId <$> decoded `shouldBe` Just (ILMPolicyId "")
      ilmPolicyInfoVersion <$> decoded `shouldBe` Just (Just 1)
      ilmPolicyInfoModifiedDate <$> decoded `shouldBe` Just (Just (-1))
      ilmPolicyInfoModifiedDateString <$> decoded `shouldBe` Just (Just "2020-01-26T06:53:20.000Z")
      -- policy body is opaque Value; just check it has the expected phases key
      ilmPolicyInfoPolicy <$> decoded `shouldSatisfy` maybe False hasPhasesKey
      ilmPolicyInfoInUseBy <$> decoded `shouldBe` Just Nothing

    it "rejects a policy body missing the required 'policy' field" $ do
      let decoded = decode "{ \"version\": 1 }" :: Maybe ILMPolicyInfo
      decoded `shouldBe` Nothing

  describe "ILMPolicies JSON (keyed response)" $ do
    it "decodes the list-all response, stamping each id from the JSON key" $ do
      let Just policies = decode sampleListResponse :: Maybe ILMPolicies
          ps = unILMPolicies policies
      length ps `shouldBe` 2
      sort (map policyIdKey ps) `shouldBe` ["my_policy", "other_policy"]

    it "preserves the in_use_by field on the policy that has one" $ do
      let Just policies = decode sampleListResponse :: Maybe ILMPolicies
          myPolicy = head [p | p <- unILMPolicies policies, policyIdKey p == "my_policy"]
      (map unIndexName . ilmInUseByIndices <$> ilmPolicyInfoInUseBy myPolicy)
        `shouldBe` Just ["logs-2020-01-26-000001"]

    it "decodes the single-policy response as a one-entry list" $ do
      let Just policies = decode sampleSingleResponse :: Maybe ILMPolicies
          ps = unILMPolicies policies
      length ps `shouldBe` 1
      policyIdKey (head ps) `shouldBe` "my_policy"

    it "decodes an empty response {} as the empty list" $ do
      let decoded = decode "{}" :: Maybe ILMPolicies
      unILMPolicies <$> decoded `shouldBe` Just []

    it "round-trips the full keyed response through ToJSON/FromJSON, preserving ids" $ do
      let Just (policies :: ILMPolicies) = decode sampleListResponse
          reEncoded = encode policies
      case (decode reEncoded :: Maybe ILMPolicies) of
        Just reDecoded ->
          sort (map policyIdKey (unILMPolicies reDecoded))
            `shouldBe` sort (map policyIdKey (unILMPolicies policies))
        Nothing -> expectationFailure "round-trip decode returned Nothing"

    it "rejects a top-level array (the response must be a keyed object)" $ do
      let decoded = decode "[]" :: Maybe ILMPolicies
      decoded `shouldBe` Nothing

    it "rejects malformed JSON" $ do
      let decoded = decode "{ this is not json" :: Maybe ILMPolicies
      decoded `shouldBe` Nothing

  describe "getILMPolicy endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "GETs /_ilm/policy when given Nothing" $ do
      let req = Common.getILMPolicy Nothing
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_ilm", "policy"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "GETs /_ilm/policy/{id} when given Just pid" $ do
      let req = Common.getILMPolicy (Just (ILMPolicyId "my_policy"))
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_ilm", "policy", "my_policy"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "does not attach a body (GET semantics)" $ do
      let req = Common.getILMPolicy Nothing
      bhRequestBody req `shouldBe` Nothing

  describe "ILMPolicy JSON (PUT body)" $ do
    -- The request body wraps the user-supplied policy under "policy".
    it "encodes the policy body under the 'policy' key" $ do
      let body = object ["phases" .= object []]
          encoded = encode (ILMPolicy body)
      encoded `shouldBe` "{\"policy\":{\"phases\":{}}}"

    it "round-trips through ToJSON/FromJSON" $ do
      let body = object ["phases" .= object ["hot" .= object ["min_age" .= String "0ms"]]]
          Just decoded = decode (encode (ILMPolicy body)) :: Maybe ILMPolicy
      unILMPolicy decoded `shouldBe` body

    it "decodes a wrapped body, extracting the policy field" $ do
      let Just decoded =
            decode "{ \"policy\": { \"phases\": {} } }" ::
              Maybe ILMPolicy
      unILMPolicy decoded `shouldBe` object ["phases" .= object []]

    it "rejects a body missing the 'policy' field" $ do
      let decoded = decode "{ \"version\": 1 }" :: Maybe ILMPolicy
      decoded `shouldBe` Nothing

    it "rejects a non-object body" $ do
      let decoded = decode "[1,2,3]" :: Maybe ILMPolicy
      decoded `shouldBe` Nothing

  describe "putILMPolicy endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "PUTs /_ilm/policy/{id}" $ do
      let req = Common.putILMPolicy (ILMPolicyId "my_policy") (ILMPolicy (object []))
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_ilm", "policy", "my_policy"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "attaches the encoded policy as the request body" $ do
      let policy = ILMPolicy (object ["phases" .= object []])
          req = Common.putILMPolicy (ILMPolicyId "my_policy") policy
      bhRequestBody req `shouldBe` Just (encode policy)

    it "uses a distinct id in the path when given a different PolicyId" $ do
      let req = Common.putILMPolicy (ILMPolicyId "other") (ILMPolicy (object []))
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_ilm", "policy", "other"]

-- | True iff the given Value is an object containing a @phases@ key. Used to
-- assert the opaque policy body without modelling the full ILM schema.
hasPhasesKey :: Value -> Bool
hasPhasesKey (Object o) = "phases" `KM.member` o
hasPhasesKey _ = False
