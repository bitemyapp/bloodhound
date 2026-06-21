{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.ClusterAllocationExplainSpec where

import Data.Aeson (decode, encode)
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString.Lazy.Char8 as L
import qualified Data.Text as T
import qualified Database.Bloodhound.Common.Client as Client
import TestsUtils.Common
import TestsUtils.Import

-- | A captured sample of the ES response for an allocation-explain
-- call that targeted a specific shard. Real responses from
-- @GET\/POST /_cluster/allocation/explain@ vary in which fields appear
-- (the server omits @current_node@ for unassigned shards and
-- @unassigned_info@ for assigned ones), so this sample exercises the
-- lenient @.?:@ decoder on every typed field.
sampleExplanation :: L.ByteString
sampleExplanation =
  "{\
  \  \"index\": \"bloodhound-tests-allocation-explain\",\
  \  \"shard\": 0,\
  \  \"primary\": true,\
  \  \"current_state\": \"STARTED\",\
  \  \"current_node\": {\
  \    \"id\": \"node-1\",\
  \    \"name\": \"node-1\",\
  \    \"transport_address\": \"127.0.0.1:9300\",\
  \    \"attributes\": {}\
  \  },\
  \  \"relocating_node\": null,\
  \  \"shard_state\": \"STARTED\",\
  \  \"unassigned_info\": null,\
  \  \"allocate_droning\": false,\
  \  \"cluster_info\": {\
  \    \"nodes\": {},\
  \    \"shard_sizes\": {}\
  \  },\
  \  \"nodes\": {},\
  \  \"decisions\": [\
  \    {\
  \      \"decider\": \"same_shard\",\
  \      \"decision\": \"YES\",\
  \      \"explanation\": \"the shard is not allocated to the same node\"\
  \    }\
  \  ]\
  \}"

spec :: Spec
spec = do
  -- ------------------------------------------------------------------ --
  -- Pure JSON decoding / encoding (no ES required)                      --
  -- ------------------------------------------------------------------ --
  describe "AllocationExplanation FromJSON" $ do
    it "decodes the captured sample into typed top-level fields" $ do
      let decoded = decode sampleExplanation :: Maybe AllocationExplanation
      decoded `shouldSatisfy` isJust
      let Just ex = decoded
      aeIndex ex `shouldBe` Just [qqIndexName|bloodhound-tests-allocation-explain|]
      aeShard ex `shouldBe` Just (ShardId 0)
      aePrimary ex `shouldBe` Just True
      aeCurrentState ex `shouldBe` "STARTED"
      aeAllocateDroning ex `shouldBe` Just False

    it "preserves nested blobs (current_node, decisions) as Value" $ do
      let Just ex = decode sampleExplanation :: Maybe AllocationExplanation
      aeCurrentNode ex `shouldSatisfy` isJust
      aeDecisions ex `shouldSatisfy` isJust

    it "tolerates a body-less response missing index/shard/primary" $ do
      let minimal = "{\"current_state\":\"STARTED\"}" :: L.ByteString
      let decoded = decode minimal :: Maybe AllocationExplanation
      decoded `shouldSatisfy` isJust
      let Just ex = decoded
      aeIndex ex `shouldBe` Nothing
      aeShard ex `shouldBe` Nothing
      aePrimary ex `shouldBe` Nothing
      aeCurrentState ex `shouldBe` "STARTED"

    it "rejects a payload missing current_state" $ do
      let bad = "{\"index\":\"foo\"}" :: L.ByteString
      let decoded = decode bad :: Maybe AllocationExplanation
      decoded `shouldBe` Nothing

    it "FromJSON/parseEither yields a value with the right current_state" $ do
      case decode sampleExplanation :: Maybe Value of
        Nothing -> expectationFailure "decode produced Nothing"
        Just v ->
          case parseEither parseJSON v :: Either String AllocationExplanation of
            Left e -> expectationFailure e
            Right ex -> aeCurrentState ex `shouldBe` "STARTED"

  describe "AllocationExplanation typed views" $ do
    -- The maintainer's record keeps current_node / unassigned_info /
    -- decisions as opaque Value blobs. The typed-view helpers lift
    -- them into dedicated records (AllocationCurrentNode,
    -- AllocationUnassignedInfo, AllocationDecision) so callers can
    -- access fields without manually decoding aeson.

    it "aeCurrentNodeTyped decodes id/name (modern ES shape)" $ do
      let Just ex = decode sampleExplanation :: Maybe AllocationExplanation
      case aeCurrentNodeTyped ex of
        Just cn -> do
          acnId cn `shouldBe` Just "node-1"
          acnName cn `shouldBe` Just "node-1"
          acnTransportAddress cn `shouldBe` Just "127.0.0.1:9300"
        Nothing -> expectationFailure "expected typed current_node"

    it "aeCurrentNodeTyped falls back to node_id/node_name (legacy ES shape)" $ do
      let payload =
            "{\"current_state\":\"STARTED\",\
            \ \"current_node\":{\"node_id\":\"legacy-id\",\"node_name\":\"legacy-name\"}}"
          Just ex = decode payload :: Maybe AllocationExplanation
      case aeCurrentNodeTyped ex of
        Just cn -> do
          acnId cn `shouldBe` Just "legacy-id"
          acnName cn `shouldBe` Just "legacy-name"
        Nothing -> expectationFailure "expected typed current_node"

    it "aeCurrentNodeTyped returns Nothing when current_node is absent" $ do
      let payload = "{\"current_state\":\"UNASSIGNED\"}"
          Just ex = decode payload :: Maybe AllocationExplanation
      aeCurrentNodeTyped ex `shouldBe` Nothing

    it "aeDecisionsTyped decodes the decider/decision/explanation trio" $ do
      let Just ex = decode sampleExplanation :: Maybe AllocationExplanation
      case aeDecisionsTyped ex of
        Just (d : _) -> do
          adDecider d `shouldBe` Just "same_shard"
          adDecision d `shouldBe` Just "YES"
          adExplanation d `shouldBe` Just "the shard is not allocated to the same node"
        other -> expectationFailure ("expected non-empty decisions, got " <> show other)

    it "aeUnassignedInfoTyped returns Nothing on the assigned-shard sample" $ do
      let Just ex = decode sampleExplanation :: Maybe AllocationExplanation
      aeUnassignedInfoTyped ex `shouldBe` Nothing

    it "aeUnassignedInfoTyped decodes reason / last_allocation_status when present" $ do
      let payload =
            "{\"current_state\":\"UNASSIGNED\",\
            \ \"unassigned_info\":{\
            \   \"reason\":\"NODE_LEFT\",\
            \   \"at\":\"2024-01-01T00:00:00.000Z\",\
            \   \"last_allocation_status\":\"no\"}}"
          Just ex = decode payload :: Maybe AllocationExplanation
      case aeUnassignedInfoTyped ex of
        Just ui -> do
          auiReason ui `shouldBe` Just "NODE_LEFT"
          auiAt ui `shouldBe` Just "2024-01-01T00:00:00.000Z"
          auiLastAllocationStatus ui `shouldBe` Just "no"
        Nothing -> expectationFailure "expected typed unassigned_info"

    it "typed records round-trip through ToJSON/FromJSON without dropping fields" $
      let Just ex = decode sampleExplanation :: Maybe AllocationExplanation
       in case aeCurrentNodeTyped ex of
            Just cn ->
              case decode (encode cn) :: Maybe AllocationCurrentNode of
                Just again -> again `shouldBe` cn
                Nothing -> expectationFailure "typed current_node did not round-trip"
            Nothing -> expectationFailure "expected typed current_node"

  describe "AllocationExplainRequest ToJSON" $ do
    it "mkAllocationExplainRequest renders index/shard/primary" $ do
      let req =
            mkAllocationExplainRequest
              [qqIndexName|my-index|]
              (ShardId 0)
              True
      -- Structural comparison: avoids coupling to aeson's KeyMap ordering.
      decode (encode req) `shouldBe` (Just $ object ["index" .= ("my-index" :: Text), "primary" .= True, "shard" .= (0 :: Int)])

    it "defaultAllocationExplainRequest renders the empty body {}" $ do
      encode defaultAllocationExplainRequest `shouldBe` "{}"

    it "a request with current_node renders it alongside the others" $ do
      let req =
            ( mkAllocationExplainRequest
                [qqIndexName|my-index|]
                (ShardId 2)
                False
            )
              { aerCurrentNode = Just "node-42"
              }
      decode (encode req)
        `shouldBe` ( Just $
                       object
                         [ "current_node" .= ("node-42" :: Text),
                           "index" .= ("my-index" :: Text),
                           "primary" .= False,
                           "shard" .= (2 :: Int)
                         ]
                   )

  -- ------------------------------------------------------------------ --
  -- Live cluster (requires ES_TEST_SERVER)                             --
  -- ------------------------------------------------------------------ --
  describe "cluster allocation explain API" $ do
    -- The body-less form asks the server to explain a randomly-chosen
    -- unassigned shard. When the cluster has no unassigned shards ES
    -- returns HTTP 400 with the documented "No shard was specified"
    -- message; both outcomes are valid end-to-end behaviour, so the
    -- test asserts that one of them happens.
    it "explainAllocation Nothing either explains an unassigned shard or 400s" $
      withTestEnv $ do
        result <- tryEsError (Client.explainAllocation Nothing)
        case result of
          Left e ->
            liftIO $ errorStatus e `shouldBe` Just 400
          Right explanation ->
            liftIO $
              aeCurrentState explanation
                `shouldSatisfy` (not . T.null)

    it "explainAllocation (Just ...) targets a specific shard" $
      withTestEnv $ do
        let idx = [qqIndexName|bloodhound-tests-allocation-explain|]
        _ <- tryPerformBHRequest $ deleteIndex idx
        _ <-
          performBHRequest $
            createIndex
              (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits)
              idx
        explanation <-
          Client.explainAllocation
            (Just (mkAllocationExplainRequest idx (ShardId 0) True))
        liftIO $ aeIndex explanation `shouldBe` Just idx
        liftIO $ aeShard explanation `shouldBe` Just (ShardId 0)
        liftIO $ aePrimary explanation `shouldBe` Just True
        liftIO $
          aeCurrentState explanation
            `shouldSatisfy` (not . T.null)
        _ <- tryPerformBHRequest $ deleteIndex idx
        pure ()
