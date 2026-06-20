{-# LANGUAGE OverloadedStrings #-}

module Test.InferenceSpec (spec) where

import Data.Aeson
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Database.Bloodhound.Client.Cluster (BackendType (..))
import qualified Database.Bloodhound.ElasticSearch8.Client as ClientES8
import qualified Database.Bloodhound.ElasticSearch8.Requests as RequestsES8
import qualified Database.Bloodhound.ElasticSearch8.Types as Types
import qualified Database.Bloodhound.ElasticSearch9.Client as ClientES9
import qualified Database.Bloodhound.ElasticSearch9.Requests as RequestsES9
import TestsUtils.Common
import TestsUtils.Import

hasKey :: Key -> LBS.ByteString -> Bool
hasKey k bs = case decode bs of
  Just (Object obj) -> k `KM.member` obj
  _ -> False

spec :: Spec
spec = describe "Inference API (PUT/POST/DELETE /_inference/{task_type}/{inference_id})" $ do
  describe "TaskType JSON" $ do
    it "serializes known task types to snake_case" $ do
      Types.taskTypeToText Types.TextEmbeddingTaskType `shouldBe` "text_embedding"
      Types.taskTypeToText Types.SparseEmbeddingTaskType `shouldBe` "sparse_embedding"
      Types.taskTypeToText Types.ChatCompletionTaskType `shouldBe` "chat_completion"
      Types.taskTypeToText Types.RerankTaskType `shouldBe` "rerank"

    it "round-trips every known task type" $ do
      mapM_
        ( \tt -> decode (encode tt) `shouldBe` Just tt
        )
        [ minBound
          .. maxBound :: Types.TaskType
        ]

  describe "InferenceConfig JSON" $ do
    let minimalOpenAI =
          Types.InferenceConfig
            { Types.inferenceProvider =
                Types.OpenAIProvider
                  (Types.OpenAIServiceSettings "sk-xxx" "text-embedding-3-small" Nothing Nothing Nothing Nothing Nothing)
                  Nothing,
              Types.inferenceChunkingSettings = Nothing
            }

    it "emits service and service_settings for a minimal OpenAI config" $ do
      let json = encode minimalOpenAI
      json `shouldSatisfy` hasKey "service"
      json `shouldSatisfy` hasKey "service_settings"

    it "omits Nothing optional top-level fields" $ do
      let json = encode minimalOpenAI
      json `shouldNotSatisfy` hasKey "task_settings"
      json `shouldNotSatisfy` hasKey "chunking_settings"

    it "writes the OpenAI service name" $ do
      let Just (Object o) = decode (encode minimalOpenAI)
      KM.lookup "service" o `shouldBe` Just (String "openai")

    it "round-trips a minimal OpenAI config" $ do
      decode (encode minimalOpenAI) `shouldBe` Just minimalOpenAI

    it "round-trips a fully-populated Cohere config" $ do
      let cfg =
            Types.InferenceConfig
              { Types.inferenceProvider =
                  Types.CohereProvider
                    ( Types.CohereServiceSettings
                        { Types.cssApiKey = "cohere-key",
                          Types.cssModelId = "embed-english-light-v3.0",
                          Types.cssEmbeddingType = Just Types.CohereEmbeddingByte,
                          Types.cssSimilarity = Just Types.SimilarityCosine,
                          Types.cssRateLimit = Just (Types.RateLimit 100)
                        }
                    )
                    ( Just
                        Types.CohereTaskSettings
                          { Types.ctsInputType = Just Types.CohereInputIngest,
                            Types.ctsReturnDocuments = Just True,
                            Types.ctsTopN = Just 10,
                            Types.ctsTruncate = Just Types.CohereTruncateEnd
                          }
                    ),
                Types.inferenceChunkingSettings = Nothing
              }
      decode (encode cfg) `shouldBe` Just cfg

    it "round-trips an ELSER config" $ do
      let cfg =
            Types.InferenceConfig
              { Types.inferenceProvider =
                  Types.ElserProvider
                    Types.ElserServiceSettings
                      { Types.esserNumAllocations = 1,
                        Types.esserNumThreads = 1,
                        Types.esserAdaptiveAllocations = Nothing
                      },
                Types.inferenceChunkingSettings = Nothing
              }
      let Just (Object o) = decode (encode cfg)
      KM.lookup "service" o `shouldBe` Just (String "elser")
      decode (encode cfg) `shouldBe` Just cfg

    it "round-trips the generic escape hatch" $ do
      let rawSettings = object ["model_id" .= ("foo" :: Text), "api_key" .= ("bar" :: Text)]
          cfg =
            Types.InferenceConfig
              { Types.inferenceProvider =
                  Types.GenericProvider "mistral" rawSettings Nothing,
                Types.inferenceChunkingSettings = Nothing
              }
      decode (encode cfg) `shouldBe` Just cfg

  describe "InferencePutResponse JSON" $ do
    it "decodes a complete response" $ do
      let raw =
            LBS.pack
              "{\"inference_id\":\"my-openai\",\"task_type\":\"text_embedding\",\"service\":\"openai\",\"service_settings\":{\"api_key\":\"sk-x\",\"model_id\":\"text-embedding-3-small\"}}"
      let Just resp = decode raw
      Types.iprInferenceId resp `shouldBe` "my-openai"
      Types.iprTaskType resp `shouldBe` Types.TextEmbeddingTaskType
      Types.iprService resp `shouldBe` "openai"
      Types.iprServiceSettings resp `shouldSatisfy` isJust

    it "round-trips" $ do
      let resp =
            Types.InferencePutResponse
              { Types.iprInferenceId = "x",
                Types.iprTaskType = Types.SparseEmbeddingTaskType,
                Types.iprService = "elser",
                Types.iprServiceSettings = Nothing,
                Types.iprTaskSettings = Nothing,
                Types.iprChunkingSettings = Nothing
              }
      decode (encode resp) `shouldBe` Just resp

  describe "InferenceInput JSON" $ do
    it "always emits input as an array, omits optional fields" $ do
      let input = Types.InferenceInput ["hello"] Nothing Nothing Nothing
      let json = encode input
      json `shouldSatisfy` hasKey "input"
      json `shouldNotSatisfy` hasKey "query"
      json `shouldNotSatisfy` hasKey "input_type"
      json `shouldNotSatisfy` hasKey "task_settings"
      case decode json :: Maybe Types.InferenceInput of
        Just decoded -> Types.iiInput decoded `shouldBe` ["hello"]
        Nothing -> expectationFailure "failed to decode InferenceInput"

    it "includes query and task_settings when set" $ do
      let input =
            Types.InferenceInput
              { Types.iiInput = ["a", "b"],
                Types.iiQuery = Just "star wars",
                Types.iiInputType = Nothing,
                Types.iiTaskSettings = Just (object ["max_tokens" .= (128 :: Int)])
              }
      let json = encode input
      json `shouldSatisfy` hasKey "query"
      json `shouldSatisfy` hasKey "task_settings"

  describe "InferenceResult JSON" $ do
    it "decodes a text_embedding response" $ do
      let raw = LBS.pack "{\"text_embedding\":[{\"embedding\":[0.1,-0.2,0.3]}]}"
      let Just (Types.DenseEmbeddingResult fmt xs) = decode raw
      fmt `shouldBe` Types.FloatEmbedding
      length xs `shouldBe` 1
      case xs of
        (item : _) -> Types.deiEmbedding item `shouldBe` [0.1, -0.2, 0.3]
        [] -> expectationFailure "expected one embedding"

    it "decodes an embeddings (plural) response as Float format" $ do
      let raw = LBS.pack "{\"embeddings\":[{\"embedding\":[0.5]}]}"
      let Just (Types.DenseEmbeddingResult fmt _) = decode raw
      fmt `shouldBe` Types.FloatEmbedding

    it "decodes an embeddings_bytes response as Bytes format" $ do
      let raw = LBS.pack "{\"embeddings_bytes\":[{\"embedding\":[1,2,3]}]}"
      let Just (Types.DenseEmbeddingResult fmt _) = decode raw
      fmt `shouldBe` Types.BytesEmbedding

    it "decodes a text_embedding_bytes response as Bytes format" $ do
      let raw = LBS.pack "{\"text_embedding_bytes\":[{\"embedding\":[1,2]}]}"
      let Just (Types.DenseEmbeddingResult fmt _) = decode raw
      fmt `shouldBe` Types.BytesEmbedding

    it "decodes an embeddings_bits response as Bits format" $ do
      let raw = LBS.pack "{\"embeddings_bits\":[{\"embedding\":[0,1]}]}"
      let Just (Types.DenseEmbeddingResult fmt _) = decode raw
      fmt `shouldBe` Types.BitsEmbedding

    it "decodes a text_embedding_bits response as Bits format" $ do
      let raw = LBS.pack "{\"text_embedding_bits\":[{\"embedding\":[0]}]}"
      let Just (Types.DenseEmbeddingResult fmt _) = decode raw
      fmt `shouldBe` Types.BitsEmbedding

    it "decodes a sparse_embedding response" $ do
      let raw = LBS.pack "{\"sparse_embedding\":[{\"is_truncated\":false,\"embedding\":{\"tok1\":0.34,\"tok2\":1.2}}]}"
      let Just (Types.SparseEmbeddingResult [item]) = decode raw
      Types.seiIsTruncated item `shouldBe` False
      Types.seiEmbedding item `shouldBe` Map.fromList [("tok1" :: Text, 0.34), ("tok2", 1.2)]

    it "decodes a completion response" $ do
      let raw = LBS.pack "{\"completion\":[{\"result\":\"hello world\"}]}"
      let Just (Types.CompletionResult [item]) = decode raw
      Types.ciResult item `shouldBe` "hello world"

    it "decodes a rerank response" $ do
      let raw =
            LBS.pack
              "{\"rerank\":[{\"index\":5,\"relevance_score\":0.97,\"text\":\"star\"},{\"index\":0,\"relevance_score\":0.81}]}"
      let Just (Types.RerankResult items) = decode raw
      length items `shouldBe` 2
      case items of
        (first : _) -> do
          Types.riIndex first `shouldBe` 5
          Types.riRelevanceScore first `shouldBe` 0.97
          Types.riText first `shouldBe` Just "star"
        [] -> expectationFailure "expected rerank items"

    it "rejects a multi-key object" $ do
      let raw = LBS.pack "{\"completion\":[],\"rerank\":[]}"
      (decode raw :: Maybe Types.InferenceResult) `shouldBe` Nothing

    it "rejects an empty object" $ do
      let raw = LBS.pack "{}"
      (decode raw :: Maybe Types.InferenceResult) `shouldBe` Nothing

    it "rejects an unknown result key" $ do
      let raw = LBS.pack "{\"whatever\":[]}"
      (decode raw :: Maybe Types.InferenceResult) `shouldBe` Nothing

    it "round-trips a text_embedding result" $ do
      let res =
            Types.DenseEmbeddingResult
              Types.FloatEmbedding
              [Types.DenseEmbeddingItem [0.1, 0.2]]
      decode (encode res) `shouldBe` Just res

  describe "endpoint shape" $ do
    it "PUTs to /_inference/<task_type>/<inference_id> with a body" $ do
      let cfg =
            Types.InferenceConfig
              { Types.inferenceProvider =
                  Types.ElserProvider
                    Types.ElserServiceSettings
                      { Types.esserNumAllocations = 1,
                        Types.esserNumThreads = 1,
                        Types.esserAdaptiveAllocations = Nothing
                      },
                Types.inferenceChunkingSettings = Nothing
              }
      let req = RequestsES8.putInferenceEndpoint Types.SparseEmbeddingTaskType "my-elser" cfg
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_inference", "sparse_embedding", "my-elser"]
      bhRequestBody req `shouldSatisfy` isJust

    it "POSTs to /_inference/<task_type>/<inference_id> with a body" $ do
      let input = Types.InferenceInput ["hello"] Nothing Nothing Nothing
      let req = RequestsES8.runInference Types.TextEmbeddingTaskType "my-openai" input
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_inference", "text_embedding", "my-openai"]
      bhRequestBody req `shouldSatisfy` isJust

    it "DELETEs /_inference/<task_type>/<inference_id> with no body (ES8)" $ do
      let req = RequestsES8.deleteInferenceEndpoint Types.TextEmbeddingTaskType "my-openai"
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_inference", "text_embedding", "my-openai"]
      bhRequestBody req `shouldSatisfy` isNothing

    it "DELETEs encode the snake_case task_type segment (ES8)" $ do
      let req = RequestsES8.deleteInferenceEndpoint Types.SparseEmbeddingTaskType "my-elser"
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_inference", "sparse_embedding", "my-elser"]
      bhRequestBody req `shouldSatisfy` isNothing

    it "ES9 request builders hit the same paths as ES8" $ do
      let cfg =
            Types.InferenceConfig
              { Types.inferenceProvider =
                  Types.ElserProvider
                    Types.ElserServiceSettings
                      { Types.esserNumAllocations = 1,
                        Types.esserNumThreads = 1,
                        Types.esserAdaptiveAllocations = Nothing
                      },
                Types.inferenceChunkingSettings = Nothing
              }
      let input = Types.InferenceInput ["q"] (Just "query") Nothing Nothing
      let putReq = RequestsES9.putInferenceEndpoint Types.RerankTaskType "r" cfg
      let postReq = RequestsES9.runInference Types.RerankTaskType "r" input
      getRawEndpoint (bhRequestEndpoint putReq) `shouldBe` ["_inference", "rerank", "r"]
      getRawEndpoint (bhRequestEndpoint postReq) `shouldBe` ["_inference", "rerank", "r"]

    it "ES9 DELETE reuses the ES8 path (no body)" $ do
      let req = RequestsES9.deleteInferenceEndpoint Types.RerankTaskType "r"
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_inference", "rerank", "r"]
      bhRequestBody req `shouldSatisfy` isNothing

  describe "live integration (requires ES8+ backend)" $
    backendSpecific [ElasticSearch8, ElasticSearch9] $ do
      it "rejects an unknown inference service with a 4xx error" $
        withTestEnv $ do
          let bogusSettings = object ["model_id" .= ("nope" :: Text)]
              cfg =
                Types.InferenceConfig
                  { Types.inferenceProvider =
                      Types.GenericProvider "definitely_not_a_real_service" bogusSettings Nothing,
                    Types.inferenceChunkingSettings = Nothing
                  }
          result <- do
            backend <- liftIO detectBackendType
            if backend == Just ElasticSearch9
              then ClientES9.putInferenceEndpoint Types.TextEmbeddingTaskType "bloodhound-test-bogus" cfg
              else ClientES8.putInferenceEndpoint Types.TextEmbeddingTaskType "bloodhound-test-bogus" cfg
          case result of
            Left e -> do
              case errorStatus e of
                Just s -> liftIO $ (s >= 400 && s < 500) `shouldBe` True
                Nothing ->
                  liftIO $
                    expectationFailure $
                      "expected a 4xx status, got none. Message: " <> show (errorMessage e)
            Right _ ->
              liftIO $
                expectationFailure
                  "expected the bogus inference config to be rejected, but it succeeded"

      it "rejects DELETE of a non-existent inference endpoint with a 4xx error" $
        withTestEnv $ do
          -- ES9 reuses the ES8 request builder verbatim, so a single call
          -- covers both backends; 'tryPerformBHRequest' surfaces the 4xx as
          -- 'Left EsError'.
          result <-
            tryPerformBHRequest $
              RequestsES8.deleteInferenceEndpoint Types.TextEmbeddingTaskType "bloodhound-test-definitely-missing"
          case result of
            Left e ->
              case errorStatus e of
                Just s -> liftIO $ (s >= 400 && s < 500) `shouldBe` True
                Nothing ->
                  liftIO $
                    expectationFailure $
                      "expected a 4xx status, got none. Message: " <> show (errorMessage e)
            Right _ ->
              liftIO $
                expectationFailure
                  "expected DELETE of a missing inference endpoint to fail, but it succeeded"
