{-# LANGUAGE OverloadedStrings #-}

module Test.ISMSpec (spec) where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), decode, eitherDecode, encode, object, (.=))
import Data.Aeson.Types (parseEither, parseJSON)
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Either (isLeft)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.Bloodhound.Client.Cluster (BH)
import qualified Database.Bloodhound.OpenSearch1.Client as OS1.Client
import qualified Database.Bloodhound.OpenSearch1.Types as OS1.Types
import qualified Database.Bloodhound.OpenSearch2.Client as OS2.Client
import qualified Database.Bloodhound.OpenSearch2.Types as OS2.Types
import qualified Database.Bloodhound.OpenSearch3.Client as OS3.Client
import qualified Database.Bloodhound.OpenSearch3.Types as OS3.Types
import TestsUtils.Common
import TestsUtils.Import
import Prelude

-- Minimal valid ISM policy body (the inner policy definition).
samplePolicyInner :: Value
samplePolicyInner =
  object
    [ "description" .= String "test policy",
      "default_state" .= String "ingest",
      "states"
        .= [ object
               [ "name" .= String "ingest",
                 "actions" .= ([] :: [Value]),
                 "transitions" .= ([] :: [Value])
               ]
           ]
    ]

-- The PUT /_plugins/_ism/policies/{id} request body wraps the policy in a
-- "policy" key. The 'ISMPolicy' newtype carries the full request body.
samplePolicyRequest :: Value
samplePolicyRequest = object ["policy" .= samplePolicyInner]

os1SamplePolicy :: OS1.Types.ISMPolicy
os1SamplePolicy = OS1.Types.ISMPolicy samplePolicyRequest

os1ExpectedResponsePolicy :: OS1.Types.ISMPolicy
os1ExpectedResponsePolicy = OS1.Types.ISMPolicy samplePolicyInner

os2SamplePolicy :: OS2.Types.ISMPolicy
os2SamplePolicy = OS2.Types.ISMPolicy samplePolicyRequest

os2ExpectedResponsePolicy :: OS2.Types.ISMPolicy
os2ExpectedResponsePolicy = OS2.Types.ISMPolicy samplePolicyInner

os3SamplePolicy :: OS3.Types.ISMPolicy
os3SamplePolicy = OS3.Types.ISMPolicy samplePolicyRequest

os3ExpectedResponsePolicy :: OS3.Types.ISMPolicy
os3ExpectedResponsePolicy = OS3.Types.ISMPolicy samplePolicyInner

-- Realistic OpenSearch PUT policy response body. The outer "policy" wraps
-- metadata (schema_version, last_updated_time, ...) plus the inner "policy"
-- which is the actual user-supplied policy body.
samplePutResponseBody :: LBS.ByteString
samplePutResponseBody =
  LBS.pack $
    unlines
      [ "{",
        "  \"_id\": \"test_policy\",",
        "  \"_version\": 2,",
        "  \"_primary_term\": 1,",
        "  \"_seq_no\": 5,",
        "  \"policy\": {",
        "    \"last_updated_time\": 1548311893804,",
        "    \"schema_version\": 1,",
        "    \"policy\": {",
        "      \"description\": \"test policy\",",
        "      \"default_state\": \"ingest\",",
        "      \"states\": [",
        "        {\"name\": \"ingest\", \"actions\": [], \"transitions\": []}",
        "      ]",
        "    }",
        "  }",
        "}"
      ]

spec :: Spec
spec = do
  describe "ISM PutISMPolicyResponse JSON decoding" $ do
    it "decodes OpenSearch1 response envelope with nested policy" $ do
      let decoded = decode samplePutResponseBody :: Maybe OS1.Types.PutISMPolicyResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS1.Types.putISMPolicyResponseId r `shouldBe` "test_policy"
      OS1.Types.putISMPolicyResponsePrimaryTerm r `shouldBe` 1
      OS1.Types.putISMPolicyResponseSeqNo r `shouldBe` 5
      OS1.Types.putISMPolicyResponsePolicy r `shouldBe` os1ExpectedResponsePolicy

    it "decodes OpenSearch2 response envelope with nested policy" $ do
      let decoded = decode samplePutResponseBody :: Maybe OS2.Types.PutISMPolicyResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS2.Types.putISMPolicyResponseId r `shouldBe` "test_policy"
      OS2.Types.putISMPolicyResponsePolicy r `shouldBe` os2ExpectedResponsePolicy

    it "decodes OpenSearch3 response envelope with nested policy" $ do
      let decoded = decode samplePutResponseBody :: Maybe OS3.Types.PutISMPolicyResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS3.Types.putISMPolicyResponseId r `shouldBe` "test_policy"
      OS3.Types.putISMPolicyResponsePolicy r `shouldBe` os3ExpectedResponsePolicy

    it "rejects a response where the outer policy is not an object" $ do
      let malformed =
            LBS.pack $
              unlines
                [ "{",
                  "  \"_id\": \"test_policy\",",
                  "  \"_version\": 1,",
                  "  \"_primary_term\": 1,",
                  "  \"_seq_no\": 0,",
                  "  \"policy\": \"not-an-object\"",
                  "}"
                ]
      let result = parseEither parseJSON =<< eitherDecode malformed :: Either String OS1.Types.PutISMPolicyResponse
      result `shouldSatisfy` isLeft

    it "rejects a response missing the inner policy key" $ do
      let missingInner =
            LBS.pack $
              unlines
                [ "{",
                  "  \"_id\": \"test_policy\",",
                  "  \"_version\": 1,",
                  "  \"_primary_term\": 1,",
                  "  \"_seq_no\": 0,",
                  "  \"policy\": {\"schema_version\": 1, \"last_updated_time\": 1548311893804}",
                  "}"
                ]
      let result = parseEither parseJSON =<< eitherDecode missingInner :: Either String OS1.Types.PutISMPolicyResponse
      result `shouldSatisfy` isLeft

    it "round-trips OpenSearch1 decode -> encode -> decode" $ do
      let Just (r1 :: OS1.Types.PutISMPolicyResponse) = decode samplePutResponseBody
      let reencoded = encode r1
      let decodedAgain = decode reencoded :: Maybe OS1.Types.PutISMPolicyResponse
      decodedAgain `shouldBe` Just r1

  describe "ISM PutISMPolicy API" $ do
    -- OpenSearch's PUT /_plugins/_ism/policies/{id} returns 409 if the policy
    -- already exists unless ?if_seq_no=&if_primary_term= are provided, so each
    -- invocation uses a unique policy id to keep the test idempotent.
    os1It <- runIO os1OnlyIT
    os1It "creates and updates an ISM policy (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyName = Text.pack $ "bloodhound_test_policy_os1_" <> suffix
        resp <- OS1.Client.putISMPolicy policyName os1SamplePolicy
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> OS1.Types.putISMPolicyResponseId r `shouldBe` policyName

    os2It <- runIO os2OnlyIT
    os2It "creates and updates an ISM policy (OpenSearch 2)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyName = Text.pack $ "bloodhound_test_policy_os2_" <> suffix
        resp <- OS2.Client.putISMPolicy policyName os2SamplePolicy
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> OS2.Types.putISMPolicyResponseId r `shouldBe` policyName

    os3It <- runIO os3OnlyIT
    os3It "creates and updates an ISM policy (OpenSearch 3)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyName = Text.pack $ "bloodhound_test_policy_os3_" <> suffix
        resp <- OS3.Client.putISMPolicy policyName os3SamplePolicy
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> OS3.Types.putISMPolicyResponseId r `shouldBe` policyName
