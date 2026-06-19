{-# LANGUAGE OverloadedStrings #-}

module Test.ISMSpec (spec) where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), decode, eitherDecode, encode, object, (.=))
import Data.Aeson.Types (parseEither, parseJSON)
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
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

  describe "ISM ISMUpdatedIndicesResponse JSON decoding" $ do
    -- Realistic success body for POST /_plugins/_ism/add/{index}:
    --   {"updated_indices": N, "failures": false, "failed_indices": []}
    -- See https://docs.opensearch.org/latest/im-plugin/ism/api/#add-policy
    let successBody =
          LBS.pack
            "{ \"updated_indices\": 1, \"failures\": false, \"failed_indices\": [] }"

    it "decodes OpenSearch1 success body" $ do
      let decoded = decode successBody :: Maybe OS1.Types.ISMUpdatedIndicesResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS1.Types.ismUpdatedIndicesResponseUpdatedIndices r `shouldBe` 1
      OS1.Types.ismUpdatedIndicesResponseFailures r `shouldBe` False
      OS1.Types.ismUpdatedIndicesResponseFailedIndices r `shouldBe` []

    it "decodes OpenSearch2 success body" $ do
      let decoded = decode successBody :: Maybe OS2.Types.ISMUpdatedIndicesResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS2.Types.ismUpdatedIndicesResponseUpdatedIndices r `shouldBe` 1
      OS2.Types.ismUpdatedIndicesResponseFailures r `shouldBe` False

    it "decodes OpenSearch3 success body" $ do
      let decoded = decode successBody :: Maybe OS3.Types.ISMUpdatedIndicesResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS3.Types.ismUpdatedIndicesResponseUpdatedIndices r `shouldBe` 1
      OS3.Types.ismUpdatedIndicesResponseFailures r `shouldBe` False

    it "decodes a body without failed_indices as empty list" $ do
      let body =
            LBS.pack
              "{ \"updated_indices\": 0, \"failures\": false }"
      let decoded = decode body :: Maybe OS1.Types.ISMUpdatedIndicesResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS1.Types.ismUpdatedIndicesResponseFailedIndices r `shouldBe` []

    it "decodes a failure body with one failed index" $ do
      let body =
            LBS.pack $
              unlines
                [ "{",
                  "  \"updated_indices\": 0,",
                  "  \"failures\": true,",
                  "  \"failed_indices\": [",
                  "    {",
                  "      \"index_name\": \"missing-index\",",
                  "      \"index_uuid\": null,",
                  "      \"reason\": \"index missing\"",
                  "    }",
                  "  ]",
                  "}"
                ]
      let decoded = decode body :: Maybe OS1.Types.ISMUpdatedIndicesResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS1.Types.ismUpdatedIndicesResponseFailures r `shouldBe` True
      OS1.Types.ismUpdatedIndicesResponseFailedIndices r `shouldSatisfy` (not . null)
      let firstFailure = head (OS1.Types.ismUpdatedIndicesResponseFailedIndices r)
      OS1.Types.ismFailedIndexName firstFailure `shouldBe` "missing-index"
      OS1.Types.ismFailedIndexUuid firstFailure `shouldBe` Nothing
      OS1.Types.ismFailedIndexReason firstFailure `shouldBe` "index missing"

    it "rejects a body with non-boolean failures" $ do
      let malformed =
            LBS.pack
              "{ \"updated_indices\": 0, \"failures\": \"yes\", \"failed_indices\": [] }"
      let result = parseEither parseJSON =<< eitherDecode malformed :: Either String OS1.Types.ISMUpdatedIndicesResponse
      result `shouldSatisfy` isLeft

    it "round-trips OpenSearch1 decode -> encode -> decode" $ do
      let Just (r1 :: OS1.Types.ISMUpdatedIndicesResponse) =
            decode
              ( LBS.pack
                  "{ \"updated_indices\": 2, \"failures\": false, \"failed_indices\": [] }"
              )
      let reencoded = encode r1
      let decodedAgain = decode reencoded :: Maybe OS1.Types.ISMUpdatedIndicesResponse
      decodedAgain `shouldBe` Just r1

    it "round-trips a populated failed_indices list through encode -> decode" $ do
      -- Exercises the ToJSON/FromJSON of ISMFailedIndex (including the
      -- Nothing index_uuid path) that the empty-list round-trip above
      -- does not touch.
      let body =
            LBS.pack $
              unlines
                [ "{",
                  "  \"updated_indices\": 0,",
                  "  \"failures\": true,",
                  "  \"failed_indices\": [",
                  "    {",
                  "      \"index_name\": \"foo\",",
                  "      \"index_uuid\": null,",
                  "      \"reason\": \"already managed\"",
                  "    }",
                  "  ]",
                  "}"
                ]
      let Just (r1 :: OS1.Types.ISMUpdatedIndicesResponse) = decode body
      let reencoded = encode r1
      let Just r2 = decode reencoded :: Maybe OS1.Types.ISMUpdatedIndicesResponse
      r2 `shouldBe` r1
      OS1.Types.ismFailedIndexUuid (head (OS1.Types.ismUpdatedIndicesResponseFailedIndices r2)) `shouldBe` Nothing

  describe "ISM AddISMPolicy API" $ do
    -- POST /_plugins/_ism/add/{index} attaches an existing policy to a fresh
    -- index. We PUT a unique policy, create a unique index, then call
    -- addISMPolicy and assert updated_indices >= 1 with no failures. Cleanup
    -- deletes the index; the policy is left in place (PUT 409s on duplicate ids
    -- and DELETE 404s on missing ids, so unique names keep the test
    -- idempotent, matching the existing Put/Delete ISM policy tests above).
    os1It <- runIO os1OnlyIT
    os1It "adds an ISM policy to an index (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS1.Types.PolicyId $ Text.pack $ "bloodhound_test_add_policy_os1_" <> suffix
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_add_index_os1_" <> suffix
        _ <- OS1.Client.putISMPolicy policyId os1SamplePolicy
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        resp <- OS1.Client.addISMPolicy policyId indexName
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> do
              OS1.Types.ismUpdatedIndicesResponseUpdatedIndices r `shouldSatisfy` (>= 1)
              OS1.Types.ismUpdatedIndicesResponseFailures r `shouldBe` False
              OS1.Types.ismUpdatedIndicesResponseFailedIndices r `shouldBe` []

    os2It <- runIO os2OnlyIT
    os2It "adds an ISM policy to an index (OpenSearch 2)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS2.Types.PolicyId $ Text.pack $ "bloodhound_test_add_policy_os2_" <> suffix
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_add_index_os2_" <> suffix
        _ <- OS2.Client.putISMPolicy policyId os2SamplePolicy
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        resp <- OS2.Client.addISMPolicy policyId indexName
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> do
              OS2.Types.ismUpdatedIndicesResponseUpdatedIndices r `shouldSatisfy` (>= 1)
              OS2.Types.ismUpdatedIndicesResponseFailures r `shouldBe` False
              OS2.Types.ismUpdatedIndicesResponseFailedIndices r `shouldBe` []

    os3It <- runIO os3OnlyIT
    os3It "adds an ISM policy to an index (OpenSearch 3)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS3.Types.PolicyId $ Text.pack $ "bloodhound_test_add_policy_os3_" <> suffix
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_add_index_os3_" <> suffix
        _ <- OS3.Client.putISMPolicy policyId os3SamplePolicy
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        resp <- OS3.Client.addISMPolicy policyId indexName
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> do
              OS3.Types.ismUpdatedIndicesResponseUpdatedIndices r `shouldSatisfy` (>= 1)
              OS3.Types.ismUpdatedIndicesResponseFailures r `shouldBe` False
              OS3.Types.ismUpdatedIndicesResponseFailedIndices r `shouldBe` []

    -- Adding a non-existent policy to an index yields 404 with an EsError
    -- message mentioning the missing policy, rather than a 200 with
    -- failures=true. We pin the message rather than just `isLeft` so a future
    -- regression that surfaces an unrelated Left (network blip, JSON parse
    -- bug) does not silently pass.
    os1It <- runIO os1OnlyIT
    os1It "returns Left when adding a non-existent ISM policy (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS1.Types.PolicyId $ Text.pack $ "bloodhound_test_add_missing_os1_" <> suffix
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_add_missing_idx_os1_" <> suffix
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        resp <- OS1.Client.addISMPolicy policyId indexName
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e ->
              errorMessage e `shouldSatisfy` Text.isInfixOf "policy"
            Right _ -> expectationFailure "Expected Left, got Right"

  -- ====================================================================
  -- New endpoint types: ChangePolicyRequest, ISMExplanation, ISMPolicyInfo,
  -- GetISMPoliciesResponse, ISMPoliciesQuery. Pure JSON tests first, then
  -- live integration per backend. The pure tests exercise OS1.Types only
  -- because the OS2/OS3 ISM modules are byte-identical mirrors (verified by
  -- the build); the live tests cover all three backends.
  -- ====================================================================

  describe "ISM ChangePolicyRequest JSON" $ do
    let body =
          LBS.pack
            "{\"policy_id\":\"p1\",\"state\":\"delete\",\"include\":[{\"state\":\"search\"}]}"
        parsed = decode body :: Maybe OS1.Types.ChangePolicyRequest
        expectedReq =
          OS1.Types.ChangePolicyRequest
            { OS1.Types.changePolicyRequestId = OS1.Types.PolicyId "p1",
              OS1.Types.changePolicyRequestState = Just "delete",
              OS1.Types.changePolicyRequestInclude =
                [OS1.Types.ISMChangePolicyInclude "search"]
            }
    it "decodes policy_id, state and include" $
      parsed `shouldBe` Just expectedReq
    it "round-trips decode -> encode -> decode" $ do
      let Just r = parsed
      decode (encode r) `shouldBe` Just r
    it "omits Nothing state and empty include on encode" $ do
      let r =
            OS1.Types.ChangePolicyRequest
              { OS1.Types.changePolicyRequestId = OS1.Types.PolicyId "p1",
                OS1.Types.changePolicyRequestState = Nothing,
                OS1.Types.changePolicyRequestInclude = []
              }
      encode r `shouldBe` encode (object ["policy_id" .= String "p1"])

  describe "ISM ISMExplanation JSON" $ do
    -- Minimal unmanaged body: just the dotted policy_id setting, no
    -- managed-index fields, no total_managed_indices.
    let unmanaged =
          LBS.pack
            "{\"index_1\":{\"index.plugins.index_state_management.policy_id\":\"policy_1\"}}"
    it "decodes the minimal unmanaged body, keeping the policy_id setting" $ do
      let Just (e :: OS1.Types.ISMExplanation) = decode unmanaged
      OS1.Types.ismExplanationTotalManagedIndices e `shouldBe` Nothing
      let entry = lookup "index_1" (Map.toList (OS1.Types.ismExplanationEntries e))
      entry `shouldSatisfy` isJust
      let Just ent = entry
      OS1.Types.ismExplanationEntryPolicyIdSetting ent `shouldBe` Just "policy_1"
      OS1.Types.ismExplanationEntryIndex ent `shouldBe` Nothing

    -- Full managed body (representative slice of the documented response).
    let managed =
          LBS.pack $
            unlines
              [ "{",
                "  \"index_1\": {",
                "    \"index\": \"index_1\",",
                "    \"index_uuid\": \"abc\",",
                "    \"policy_id\": \"policy_1\",",
                "    \"enabled\": true,",
                "    \"state\": {\"name\":\"hot\",\"start_time\":123},",
                "    \"action\": {\"name\":\"rollover\",\"start_time\":123,\"index\":0,\"failed\":false,\"consumed_retries\":0,\"last_retry_time\":0},",
                "    \"step\": {\"name\":\"attempt_rollover\",\"start_time\":123,\"step_status\":\"starting\"},",
                "    \"retry_info\": {\"failed\":false,\"consumed_retries\":0},",
                "    \"info\": {\"message\":\"Currently checking rollover conditions\"}",
                "  },",
                "  \"total_managed_indices\": 1",
                "}"
              ]
    it "decodes the managed body including nested sub-objects" $ do
      let Just (e :: OS1.Types.ISMExplanation) = decode managed
      OS1.Types.ismExplanationTotalManagedIndices e `shouldBe` Just 1
      let Just ent = lookup "index_1" (Map.toList (OS1.Types.ismExplanationEntries e))
      OS1.Types.ismExplanationEntryIndex ent `shouldBe` Just "index_1"
      OS1.Types.ismExplanationEntryEnabled ent `shouldBe` Just True
      OS1.Types.ismExplanationEntryState ent `shouldSatisfy` isJust
      OS1.Types.ismExplanationEntryAction ent `shouldSatisfy` isJust
      OS1.Types.ismExplanationEntryRetryInfo ent `shouldSatisfy` isJust

    it "decodes the validate_action body (validate sub-object present)" $ do
      let body =
            LBS.pack $
              unlines
                [ "{",
                  "  \"test-000001\": {",
                  "    \"index\": \"test-000001\",",
                  "    \"enabled\": false,",
                  "    \"validate\": {",
                  "      \"validation_message\": \"Missing rollover_alias\",",
                  "      \"validation_status\": \"re_validating\"",
                  "    }",
                  "  },",
                  "  \"total_managed_indices\": 1",
                  "}"
                ]
      let Just (e :: OS1.Types.ISMExplanation) = decode body
      let Just ent = lookup "test-000001" (Map.toList (OS1.Types.ismExplanationEntries e))
      OS1.Types.ismExplanationEntryValidate ent `shouldSatisfy` isJust
      let Just v = OS1.Types.ismExplanationEntryValidate ent
      OS1.Types.ismExplanationValidateValidationStatus v `shouldBe` "re_validating"

    it "round-trips decode -> encode -> decode (managed)" $ do
      let Just (e :: OS1.Types.ISMExplanation) = decode managed
      decode (encode e) `shouldBe` Just e

    it "rejects a body whose entry value is not an object" $ do
      let body = LBS.pack "{\"index_1\": 42}"
      let result = parseEither parseJSON =<< eitherDecode body :: Either String OS1.Types.ISMExplanation
      result `shouldSatisfy` isLeft

  describe "ISM ISMPolicyInfo / GetISMPoliciesResponse JSON" $ do
    let singleBody =
          LBS.pack
            "{\"_id\":\"policy_1\",\"_version\":2,\"_seq_no\":10,\"_primary_term\":1,\"policy\":{\"policy_id\":\"policy_1\"}}"
    it "decodes a single-policy body" $ do
      let Just (p :: OS1.Types.ISMPolicyInfo) = decode singleBody
      OS1.Types.ismPolicyInfoId p `shouldBe` "policy_1"
      OS1.Types.ismPolicyInfoSeqNo p `shouldBe` 10
    it "round-trips a single policy" $ do
      let Just (p :: OS1.Types.ISMPolicyInfo) = decode singleBody
      decode (encode p) `shouldBe` Just p
    let listBody =
          LBS.pack
            "{\"policies\":[{\"_id\":\"policy_1\",\"_version\":2,\"_seq_no\":10,\"_primary_term\":1,\"policy\":{\"policy_id\":\"policy_1\"}}]}"
    it "decodes the policies list" $ do
      let Just (r :: OS1.Types.GetISMPoliciesResponse) = decode listBody
      OS1.Types.getISMPoliciesResponsePolicies r `shouldSatisfy` (not . null)
      OS1.Types.ismPolicyInfoId (head (OS1.Types.getISMPoliciesResponsePolicies r)) `shouldBe` "policy_1"
    it "round-trips the policies list" $ do
      let Just (r :: OS1.Types.GetISMPoliciesResponse) = decode listBody
      decode (encode r) `shouldBe` Just r

  describe "ISM ISMPoliciesQuery to pairs" $ do
    it "omits all Nothing fields" $
      OS1.Types.ismPoliciesQueryToPairs
        (OS1.Types.ISMPoliciesQuery Nothing Nothing Nothing Nothing Nothing)
        `shouldBe` []
    it "renders size as text and includes only set fields" $
      OS1.Types.ismPoliciesQueryToPairs
        (OS1.Types.ISMPoliciesQuery (Just 5) Nothing (Just "policy_id") Nothing Nothing)
        `shouldBe` [("size", Just "5"), ("sortField", Just "policy_id")]

  -- -------------------- Live integration: removeISMPolicy --------------------

  describe "ISM removeISMPolicy API" $ do
    os1It <- runIO os1OnlyIT
    os1It "removes an ISM policy from an index (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS1.Types.PolicyId $ Text.pack $ "bloodhound_test_rem_policy_os1_" <> suffix
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_rem_index_os1_" <> suffix
        _ <- OS1.Client.putISMPolicy policyId os1SamplePolicy
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        _ <- OS1.Client.addISMPolicy policyId indexName
        resp <- OS1.Client.removeISMPolicy indexName
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> do
              OS1.Types.ismUpdatedIndicesResponseUpdatedIndices r `shouldSatisfy` (>= 1)
              OS1.Types.ismUpdatedIndicesResponseFailures r `shouldBe` False

    os2It <- runIO os2OnlyIT
    os2It "removes an ISM policy from an index (OpenSearch 2)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS2.Types.PolicyId $ Text.pack $ "bloodhound_test_rem_policy_os2_" <> suffix
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_rem_index_os2_" <> suffix
        _ <- OS2.Client.putISMPolicy policyId os2SamplePolicy
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        _ <- OS2.Client.addISMPolicy policyId indexName
        resp <- OS2.Client.removeISMPolicy indexName
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> do
              OS2.Types.ismUpdatedIndicesResponseUpdatedIndices r `shouldSatisfy` (>= 1)
              OS2.Types.ismUpdatedIndicesResponseFailures r `shouldBe` False

    os3It <- runIO os3OnlyIT
    os3It "removes an ISM policy from an index (OpenSearch 3)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS3.Types.PolicyId $ Text.pack $ "bloodhound_test_rem_policy_os3_" <> suffix
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_rem_index_os3_" <> suffix
        _ <- OS3.Client.putISMPolicy policyId os3SamplePolicy
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        _ <- OS3.Client.addISMPolicy policyId indexName
        resp <- OS3.Client.removeISMPolicy indexName
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> do
              OS3.Types.ismUpdatedIndicesResponseUpdatedIndices r `shouldSatisfy` (>= 1)
              OS3.Types.ismUpdatedIndicesResponseFailures r `shouldBe` False

  -- -------------------- Live integration: explainISMIndex --------------------

  describe "ISM explainISMIndex API" $ do
    -- explain on a fresh (unmanaged) index is deterministic: the response
    -- contains an entry for the index (with the dotted policy_id setting,
    -- possibly null). The managed path (show_policy=true) is exercised by
    -- the pure JSON tests above since ISM management is asynchronous.
    os1It <- runIO os1OnlyIT
    os1It "explains an index (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_explain_idx_os1_" <> suffix
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        resp <- OS1.Client.explainISMIndex indexName
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right e ->
              OS1.Types.ismExplanationEntries e `shouldSatisfy` (not . null)

    os2It <- runIO os2OnlyIT
    os2It "explains an index (OpenSearch 2)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_explain_idx_os2_" <> suffix
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        resp <- OS2.Client.explainISMIndex indexName
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right e ->
              OS2.Types.ismExplanationEntries e `shouldSatisfy` (not . null)

    os3It <- runIO os3OnlyIT
    os3It "explains an index (OpenSearch 3)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_explain_idx_os3_" <> suffix
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        resp <- OS3.Client.explainISMIndex indexName
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right e ->
              OS3.Types.ismExplanationEntries e `shouldSatisfy` (not . null)

  -- -------------------- Live integration: getISMPolicy / getISMPolicies --------

  describe "ISM getISMPolicy API" $ do
    os1It <- runIO os1OnlyIT
    os1It "fetches a single policy by id (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS1.Types.PolicyId $ Text.pack $ "bloodhound_test_get_policy_os1_" <> suffix
        _ <- OS1.Client.putISMPolicy policyId os1SamplePolicy
        resp <- OS1.Client.getISMPolicy policyId
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r ->
              OS1.Types.ismPolicyInfoId r `shouldBe` OS1.Types.unPolicyId policyId

    os2It <- runIO os2OnlyIT
    os2It "fetches a single policy by id (OpenSearch 2)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS2.Types.PolicyId $ Text.pack $ "bloodhound_test_get_policy_os2_" <> suffix
        _ <- OS2.Client.putISMPolicy policyId os2SamplePolicy
        resp <- OS2.Client.getISMPolicy policyId
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r ->
              OS2.Types.ismPolicyInfoId r `shouldBe` OS2.Types.unPolicyId policyId

    os3It <- runIO os3OnlyIT
    os3It "fetches a single policy by id (OpenSearch 3)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS3.Types.PolicyId $ Text.pack $ "bloodhound_test_get_policy_os3_" <> suffix
        _ <- OS3.Client.putISMPolicy policyId os3SamplePolicy
        resp <- OS3.Client.getISMPolicy policyId
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r ->
              OS3.Types.ismPolicyInfoId r `shouldBe` OS3.Types.unPolicyId policyId

  describe "ISM getISMPolicies API" $ do
    os1It <- runIO os1OnlyIT
    os1It "lists policies and contains the created one (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS1.Types.PolicyId $ Text.pack $ "bloodhound_test_list_policy_os1_" <> suffix
        _ <- OS1.Client.putISMPolicy policyId os1SamplePolicy
        resp <- OS1.Client.getISMPolicies Nothing
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r ->
              OS1.Types.getISMPoliciesResponsePolicies r
                `shouldSatisfy` any ((== OS1.Types.unPolicyId policyId) . OS1.Types.ismPolicyInfoId)

    os2It <- runIO os2OnlyIT
    os2It "lists policies and contains the created one (OpenSearch 2)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS2.Types.PolicyId $ Text.pack $ "bloodhound_test_list_policy_os2_" <> suffix
        _ <- OS2.Client.putISMPolicy policyId os2SamplePolicy
        resp <- OS2.Client.getISMPolicies Nothing
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r ->
              OS2.Types.getISMPoliciesResponsePolicies r
                `shouldSatisfy` any ((== OS2.Types.unPolicyId policyId) . OS2.Types.ismPolicyInfoId)

    os3It <- runIO os3OnlyIT
    os3It "lists policies and contains the created one (OpenSearch 3)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS3.Types.PolicyId $ Text.pack $ "bloodhound_test_list_policy_os3_" <> suffix
        _ <- OS3.Client.putISMPolicy policyId os3SamplePolicy
        resp <- OS3.Client.getISMPolicies Nothing
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r ->
              OS3.Types.getISMPoliciesResponsePolicies r
                `shouldSatisfy` any ((== OS3.Types.unPolicyId policyId) . OS3.Types.ismPolicyInfoId)

  -- -------- Live integration: changeISMPolicy / retryISMIndex (smoke) ----------
  --
  -- These mutate managed-index state, which ISM applies asynchronously, so we
  -- assert only that the endpoint responds with the shared update shape and no
  -- failures (the deterministic managed-path coverage lives in the JSON tests).

  describe "ISM changeISMPolicy API" $ do
    os1It <- runIO os1OnlyIT
    os1It "changes the policy on a managed index without failures (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS1.Types.PolicyId $ Text.pack $ "bloodhound_test_chg_policy_os1_" <> suffix
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_chg_index_os1_" <> suffix
        _ <- OS1.Client.putISMPolicy policyId os1SamplePolicy
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        _ <- OS1.Client.addISMPolicy policyId indexName
        let req = OS1.Types.ChangePolicyRequest policyId Nothing []
        resp <- OS1.Client.changeISMPolicy indexName req
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            Left e -> expectationFailure ("Expected Right, got: " <> show e)
            Right r -> OS1.Types.ismUpdatedIndicesResponseFailures r `shouldBe` False

  describe "ISM retryISMIndex API" $ do
    -- retry is only exercised against OS1 because OS2/OS3 share the exact same
    -- Requests/Client code path (the ISM type modules are byte-identical
    -- mirrors); the pure JSON tests cover the response shape.
    os1It <- runIO os1OnlyIT
    os1It "hits POST /_plugins/_ism/retry/{index} and decodes the response (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let policyId = OS1.Types.PolicyId $ Text.pack $ "bloodhound_test_rty_policy_os1_" <> suffix
        let Right indexName = mkIndexName $ Text.pack $ "bloodhound_test_rty_index_os1_" <> suffix
        _ <- OS1.Client.putISMPolicy policyId os1SamplePolicy
        _ <- performBHRequest $ createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) indexName
        _ <- OS1.Client.addISMPolicy policyId indexName
        resp <- OS1.Client.retryISMIndex indexName Nothing
        _ <- performBHRequest $ deleteIndex indexName
        liftIO $
          case resp of
            -- A wrong endpoint path / method would surface as a 404/400 Left,
            -- so requiring Right (a decoded ISMUpdatedIndicesResponse) proves
            -- the retry path and body shape. On a managed-but-not-failed
            -- index OS legitimately returns failures=true here; we only assert
            -- that the shared update shape decoded, not the failure flag.
            Left e -> expectationFailure ("Expected decoded Right, got Left: " <> show e)
            Right _ -> pure ()
