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
  describe "ISM PolicyId JSON" $ do
    it "encodes PolicyId as a bare JSON string" $ do
      encode (OS1.Types.PolicyId "my_policy") `shouldBe` "\"my_policy\""

    it "decodes a bare JSON string into PolicyId" $ do
      let decoded = decode "\"my_policy\"" :: Maybe OS1.Types.PolicyId
      decoded `shouldBe` Just (OS1.Types.PolicyId "my_policy")

    it "round-trips PolicyId through encode -> decode" $ do
      let original = OS1.Types.PolicyId "round_trip_id"
      let reencoded = encode original
      let decoded = decode reencoded :: Maybe OS1.Types.PolicyId
      decoded `shouldBe` Just original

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
        let policyId = OS1.Types.PolicyId $ Text.pack $ "bloodhound_test_policy_os1_" <> suffix
        resp <- OS1.Client.putISMPolicy policyId os1SamplePolicy
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> OS1.Types.putISMPolicyResponseId r `shouldBe` OS1.Types.unPolicyId policyId

    os2It <- runIO os2OnlyIT
    os2It "creates and updates an ISM policy (OpenSearch 2)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS2.Types.PolicyId $ Text.pack $ "bloodhound_test_policy_os2_" <> suffix
        resp <- OS2.Client.putISMPolicy policyId os2SamplePolicy
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> OS2.Types.putISMPolicyResponseId r `shouldBe` OS2.Types.unPolicyId policyId

    os3It <- runIO os3OnlyIT
    os3It "creates and updates an ISM policy (OpenSearch 3)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS3.Types.PolicyId $ Text.pack $ "bloodhound_test_policy_os3_" <> suffix
        resp <- OS3.Client.putISMPolicy policyId os3SamplePolicy
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> OS3.Types.putISMPolicyResponseId r `shouldBe` OS3.Types.unPolicyId policyId

  describe "ISM DeleteISMPolicy API" $ do
    -- PUT a fresh policy, then DELETE it. OpenSearch stores policies as
    -- documents in @.opendistro-ism-config@, so DELETE returns the standard
    -- document-delete envelope (IndexedDocument) with @result = "deleted"@,
    -- not an Acknowledged ack. Each invocation uses a unique policy id to
    -- keep the test idempotent (PUT 409s on duplicate ids without
    -- ?if_seq_no=&if_primary_term=, and DELETE 404s on unknown ids).
    os1It <- runIO os1OnlyIT
    os1It "creates then deletes an ISM policy (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS1.Types.PolicyId $ Text.pack $ "bloodhound_test_policy_os1_del_" <> suffix
        putResp <- OS1.Client.putISMPolicy policyId os1SamplePolicy
        liftIO $
          case putResp of
            Left e -> expectationFailure ("PUT failed: " <> show e)
            Right _ -> pure ()
        delResp <- OS1.Client.deleteISMPolicy policyId
        liftIO $
          case delResp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> do
              idxDocResult r `shouldBe` "deleted"
              idxDocId r `shouldBe` OS1.Types.unPolicyId policyId

    os2It <- runIO os2OnlyIT
    os2It "creates then deletes an ISM policy (OpenSearch 2)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS2.Types.PolicyId $ Text.pack $ "bloodhound_test_policy_os2_del_" <> suffix
        putResp <- OS2.Client.putISMPolicy policyId os2SamplePolicy
        liftIO $
          case putResp of
            Left e -> expectationFailure ("PUT failed: " <> show e)
            Right _ -> pure ()
        delResp <- OS2.Client.deleteISMPolicy policyId
        liftIO $
          case delResp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> do
              idxDocResult r `shouldBe` "deleted"
              idxDocId r `shouldBe` OS2.Types.unPolicyId policyId

    os3It <- runIO os3OnlyIT
    os3It "creates then deletes an ISM policy (OpenSearch 3)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS3.Types.PolicyId $ Text.pack $ "bloodhound_test_policy_os3_del_" <> suffix
        putResp <- OS3.Client.putISMPolicy policyId os3SamplePolicy
        liftIO $
          case putResp of
            Left e -> expectationFailure ("PUT failed: " <> show e)
            Right _ -> pure ()
        delResp <- OS3.Client.deleteISMPolicy policyId
        liftIO $
          case delResp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> do
              idxDocResult r `shouldBe` "deleted"
              idxDocId r `shouldBe` OS3.Types.unPolicyId policyId

    -- Deleting a non-existent policy yields 404 -> Left EsError whose message
    -- mentions the missing policy. We pin the message rather than just `isLeft`
    -- so a future regression that surfaces an unrelated Left (network blip,
    -- JSON parse bug) does not silently pass.
    os1It <- runIO os1OnlyIT
    os1It "returns Left when deleting a non-existent ISM policy (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS1.Types.PolicyId $ Text.pack $ "bloodhound_test_policy_os1_missing_" <> suffix
        resp <- OS1.Client.deleteISMPolicy policyId
        liftIO $
          case resp of
            Left e ->
              errorMessage e `shouldSatisfy` Text.isInfixOf "not found"
            Right _ -> expectationFailure "Expected Left, got Right"
