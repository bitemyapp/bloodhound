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

-- | Decode a @GET /_inference@ response body into a list of
-- 'Types.InferenceInfo'. The wire format is a JSON object keyed by
-- @<task_type>\/<inference_id>@; 'Types.InferenceEndpointsResponse'
-- flattens it on decode.
decodeInferenceList :: LBS.ByteString -> Maybe [Types.InferenceInfo]
decodeInferenceList =
  fmap Types.unInferenceEndpointsResponse . decode

spec :: Spec
spec = describe "Inference API (GET/PUT/POST/DELETE /_inference/{task_type}/{inference_id})" $ do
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
                  Types.GenericProvider "some_future_provider" rawSettings Nothing,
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

  describe "GET /_inference endpoint shape" $ do
    it "lists every endpoint when no filter is given (ES8)" $ do
      let req = RequestsES8.getInferenceEndpoints Nothing Nothing
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_inference"]
      bhRequestBody req `shouldSatisfy` isNothing

    it "narrows to a task type when only TaskType is given (ES8)" $ do
      let req = RequestsES8.getInferenceEndpoints (Just Types.TextEmbeddingTaskType) Nothing
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_inference", "text_embedding"]
      bhRequestBody req `shouldSatisfy` isNothing

    it "targets a specific endpoint when both are given (ES8)" $ do
      let req =
            RequestsES8.getInferenceEndpoints
              (Just Types.SparseEmbeddingTaskType)
              (Just "my-elser")
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_inference", "sparse_embedding", "my-elser"]
      bhRequestBody req `shouldSatisfy` isNothing

    it "encodes the snake_case task_type segment (ES8)" $ do
      let req = RequestsES8.getInferenceEndpoints (Just Types.ChatCompletionTaskType) Nothing
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_inference", "chat_completion"]

    it "falls back to list-all when only InferenceId is given (ES8)" $ do
      -- (Nothing, Just iid) is not a valid ES URL; the builder drops the
      -- bare id and lists every endpoint instead of synthesising an
      -- unsupported path.
      let req = RequestsES8.getInferenceEndpoints Nothing (Just "orphan-id")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_inference"]

    it "ES9 request builder hits the same paths as ES8" $ do
      getRawEndpoint
        (bhRequestEndpoint $ RequestsES9.getInferenceEndpoints Nothing Nothing)
        `shouldBe` ["_inference"]
      getRawEndpoint
        ( bhRequestEndpoint $
            RequestsES9.getInferenceEndpoints (Just Types.RerankTaskType) Nothing
        )
        `shouldBe` ["_inference", "rerank"]
      getRawEndpoint
        ( bhRequestEndpoint $
            RequestsES9.getInferenceEndpoints
              (Just Types.RerankTaskType)
              (Just "r")
        )
        `shouldBe` ["_inference", "rerank", "r"]

  describe "InferenceInfo JSON" $ do
    it "decodes a single-endpoint response, splitting the key" $ do
      let raw =
            LBS.pack
              "{\"text_embedding/my-openai\":{\"service\":\"openai\",\"service_settings\":{\"model_id\":\"text-embedding-3-small\",\"api_key\":null}}}"
      case decodeInferenceList raw of
        Just [info] -> do
          Types.infTaskType info `shouldBe` Types.TextEmbeddingTaskType
          Types.infInferenceId info `shouldBe` "my-openai"
          Types.infService info `shouldBe` "openai"
          Types.infServiceSettings info `shouldSatisfy` isJust
          Types.infTaskSettings info `shouldSatisfy` isNothing
          Types.infChunkingSettings info `shouldSatisfy` isNothing
        other ->
          expectationFailure $ "expected one InferenceInfo, got: " <> show other

    it "decodes a multi-endpoint response into a list" $ do
      let raw =
            LBS.pack
              "{\"text_embedding/a\":{\"service\":\"openai\"},\"rerank/b\":{\"service\":\"cohere\",\"task_settings\":{\"top_n\":5}}}"
      case decodeInferenceList raw of
        Just infos -> length infos `shouldBe` 2
        Nothing -> expectationFailure "failed to decode multi-endpoint response"

    it "decodes when task_settings and chunking_settings are present" $ do
      let raw =
            LBS.pack
              "{\"completion/c\":{\"service\":\"openai\",\"task_settings\":{\"user\":\"x\"},\"chunking_settings\":{\"strategy\":\"sentence\"}}}"
      case decodeInferenceList raw of
        Just [info] -> do
          Types.infTaskType info `shouldBe` Types.CompletionTaskType
          Types.infInferenceId info `shouldBe` "c"
          Types.infTaskSettings info `shouldSatisfy` isJust
          Types.infChunkingSettings info `shouldSatisfy` isJust
        other ->
          expectationFailure $ "expected one InferenceInfo, got: " <> show other

    it "tolerates a null api_key in service_settings" $ do
      let raw =
            LBS.pack
              "{\"text_embedding/d\":{\"service\":\"openai\",\"service_settings\":{\"api_key\":null}}}"
      case decodeInferenceList raw of
        Just [info] ->
          Types.infServiceSettings info
            `shouldBe` Just (object ["api_key" .= Null])
        other ->
          expectationFailure $ "expected exactly one InferenceInfo, got: " <> show other

    it "rejects a key without a '/' separator" $ do
      let raw = LBS.pack "{\"no-separator\":{\"service\":\"openai\"}}"
      decodeInferenceList raw `shouldBe` Nothing

    it "rejects an unknown task_type in the key" $ do
      let raw = LBS.pack "{\"bogus_type/x\":{\"service\":\"openai\"}}"
      decodeInferenceList raw `shouldBe` Nothing

    it "decodes an empty response as the empty list" $ do
      let raw = LBS.pack "{}"
      decodeInferenceList raw `shouldBe` Just []

  describe "Mistral provider JSON" $ do
    let minimalCfg =
          Types.InferenceConfig
            { Types.inferenceProvider =
                Types.MistralProvider
                  Types.MistralServiceSettings
                    { Types.mssApiKey = "ms-key",
                      Types.mssModel = "mistral-embed",
                      Types.mssMaxInputTokens = Nothing,
                      Types.mssRateLimit = Nothing
                    },
              Types.inferenceChunkingSettings = Nothing
            }
        fullCfg =
          Types.InferenceConfig
            { Types.inferenceProvider =
                Types.MistralProvider
                  Types.MistralServiceSettings
                    { Types.mssApiKey = "ms-key",
                      Types.mssModel = "mistral-embed",
                      Types.mssMaxInputTokens = Just 8192,
                      Types.mssRateLimit = Just (Types.RateLimit 60)
                    },
              Types.inferenceChunkingSettings = Nothing
            }

    it "writes the mistral service name" $ do
      let Just (Object o) = decode (encode minimalCfg)
      KM.lookup "service" o `shouldBe` Just (String "mistral")

    it "omits Nothing optional fields in minimal config" $ do
      encode minimalCfg `shouldNotSatisfy` hasKey "task_settings"

    it "round-trips a minimal Mistral config" $
      decode (encode minimalCfg) `shouldBe` Just minimalCfg

    it "round-trips a fully-populated Mistral config" $
      decode (encode fullCfg) `shouldBe` Just fullCfg

    it "decodes a Mistral config from raw JSON" $ do
      let raw =
            LBS.pack
              "{\"service\":\"mistral\",\"service_settings\":{\"api_key\":\"k\",\"model\":\"mistral-embed\",\"max_input_tokens\":512}}"
      case decode raw :: Maybe Types.InferenceConfig of
        Just (Types.InferenceConfig (Types.MistralProvider ss) _) -> do
          Types.mssModel ss `shouldBe` "mistral-embed"
          Types.mssMaxInputTokens ss `shouldBe` Just 512
        other ->
          expectationFailure $ "expected MistralProvider, got: " <> show other

  describe "Anthropic provider JSON" $ do
    let cfg =
          Types.InferenceConfig
            { Types.inferenceProvider =
                Types.AnthropicProvider
                  Types.AnthropicServiceSettings
                    { Types.assApiKey = "anthropic-key",
                      Types.assModelId = "claude-3-opus",
                      Types.assRateLimit = Nothing
                    }
                  ( Just
                      Types.AnthropicTaskSettings
                        { Types.atsMaxTokens = Just 4096,
                          Types.atsTemperature = Just 0.7,
                          Types.atsTopK = Nothing,
                          Types.atsTopP = Nothing
                        }
                  ),
              Types.inferenceChunkingSettings = Nothing
            }

    it "writes the anthropic service name" $ do
      let Just (Object o) = decode (encode cfg)
      KM.lookup "service" o `shouldBe` Just (String "anthropic")

    it "round-trips a fully-populated Anthropic config" $
      decode (encode cfg) `shouldBe` Just cfg

    it "decodes an Anthropic config from raw JSON" $ do
      let raw =
            LBS.pack
              "{\"service\":\"anthropic\",\"service_settings\":{\"api_key\":\"k\",\"model_id\":\"claude-3\"},\"task_settings\":{\"max_tokens\":1024,\"temperature\":0.5}}"
      case decode raw :: Maybe Types.InferenceConfig of
        Just (Types.InferenceConfig (Types.AnthropicProvider ss (Just ts)) _) -> do
          Types.assModelId ss `shouldBe` "claude-3"
          Types.atsMaxTokens ts `shouldBe` Just 1024
        other ->
          expectationFailure $ "expected AnthropicProvider, got: " <> show other

  describe "DeepSeek provider JSON" $ do
    let cfg =
          Types.InferenceConfig
            { Types.inferenceProvider =
                Types.DeepSeekProvider
                  Types.DeepSeekServiceSettings
                    { Types.dssApiKey = "ds-key",
                      Types.dssModelId = "deepseek-chat",
                      Types.dssUrl = Just "https://api.deepseek.com"
                    },
              Types.inferenceChunkingSettings = Nothing
            }

    it "writes the deepseek service name" $ do
      let Just (Object o) = decode (encode cfg)
      KM.lookup "service" o `shouldBe` Just (String "deepseek")

    it "round-trips a DeepSeek config" $
      decode (encode cfg) `shouldBe` Just cfg

    it "decodes a DeepSeek config from raw JSON" $ do
      let raw =
            LBS.pack
              "{\"service\":\"deepseek\",\"service_settings\":{\"api_key\":\"k\",\"model_id\":\"deepseek-chat\"}}"
      case decode raw :: Maybe Types.InferenceConfig of
        Just (Types.InferenceConfig (Types.DeepSeekProvider ss) _) ->
          Types.dssModelId ss `shouldBe` "deepseek-chat"
        other ->
          expectationFailure $ "expected DeepSeekProvider, got: " <> show other

  describe "Azure OpenAI provider JSON" $ do
    let minimalCfg =
          Types.InferenceConfig
            { Types.inferenceProvider =
                Types.AzureOpenAIProvider
                  Types.AzureOpenAIServiceSettings
                    { Types.aossApiVersion = "2024-02-15",
                      Types.aossDeploymentId = "text-embedding-3",
                      Types.aossResourceName = "my-resource",
                      Types.aossApiKey = Nothing,
                      Types.aossClientId = Nothing,
                      Types.aossClientSecret = Nothing,
                      Types.aossEntraId = Nothing,
                      Types.aossRateLimit = Nothing,
                      Types.aossScopes = Nothing,
                      Types.aossTenantId = Nothing
                    }
                  Nothing,
              Types.inferenceChunkingSettings = Nothing
            }

    it "writes the azureopenai service name" $ do
      let Just (Object o) = decode (encode minimalCfg)
      KM.lookup "service" o `shouldBe` Just (String "azureopenai")

    it "round-trips a minimal Azure OpenAI config" $
      decode (encode minimalCfg) `shouldBe` Just minimalCfg

    it "decodes an Azure OpenAI config from raw JSON" $ do
      let raw =
            LBS.pack
              "{\"service\":\"azureopenai\",\"service_settings\":{\"api_version\":\"2024-02-15\",\"deployment_id\":\"dep\",\"resource_name\":\"res\"}}"
      case decode raw :: Maybe Types.InferenceConfig of
        Just (Types.InferenceConfig (Types.AzureOpenAIProvider ss _) _) -> do
          Types.aossDeploymentId ss `shouldBe` "dep"
          Types.aossApiKey ss `shouldBe` Nothing
        other ->
          expectationFailure $ "expected AzureOpenAIProvider, got: " <> show other

  describe "Google Vertex AI provider JSON" $ do
    let cfg =
          Types.InferenceConfig
            { Types.inferenceProvider =
                Types.GoogleVertexAIProvider
                  Types.GoogleVertexAIServiceSettings
                    { Types.gvassServiceAccountJson = "{}",
                      Types.gvassDimensions = Just 768,
                      Types.gvassLocation = Just "us-central1",
                      Types.gvassMaxBatchSize = Nothing,
                      Types.gvassModelId = Just "textembedding-gecko",
                      Types.gvassProvider = Nothing,
                      Types.gvassRateLimit = Nothing,
                      Types.gvassStreamingUrl = Nothing,
                      Types.gvassUrl = Nothing
                    }
                  Nothing,
              Types.inferenceChunkingSettings = Nothing
            }

    it "writes the googlevertexai service name" $ do
      let Just (Object o) = decode (encode cfg)
      KM.lookup "service" o `shouldBe` Just (String "googlevertexai")

    it "round-trips a Google Vertex AI config" $
      decode (encode cfg) `shouldBe` Just cfg

    it "decodes a Google Vertex AI config from raw JSON" $ do
      let raw =
            LBS.pack
              "{\"service\":\"googlevertexai\",\"service_settings\":{\"service_account_json\":\"{}\",\"model_id\":\"textembedding-gecko\"}}"
      case decode raw :: Maybe Types.InferenceConfig of
        Just (Types.InferenceConfig (Types.GoogleVertexAIProvider ss _) _) ->
          Types.gvassModelId ss `shouldBe` Just "textembedding-gecko"
        other ->
          expectationFailure $ "expected GoogleVertexAIProvider, got: " <> show other

  describe "Amazon Bedrock provider JSON" $ do
    let cfg =
          Types.InferenceConfig
            { Types.inferenceProvider =
                Types.AmazonBedrockProvider
                  Types.AmazonBedrockServiceSettings
                    { Types.abssAccessKey = "AKIA...",
                      Types.abssModel = "amazon.titan-embed-text-v1",
                      Types.abssRegion = "us-east-1",
                      Types.abssSecretKey = "secret",
                      Types.abssProvider = Nothing,
                      Types.abssRateLimit = Nothing
                    }
                  ( Just
                      Types.AmazonBedrockTaskSettings
                        { Types.abtsMaxNewTokens = Just 512,
                          Types.abtsTemperature = Just 0.5,
                          Types.abtsTopK = Nothing,
                          Types.abtsTopP = Nothing
                        }
                  ),
              Types.inferenceChunkingSettings = Nothing
            }

    it "writes the amazonbedrock service name" $ do
      let Just (Object o) = decode (encode cfg)
      KM.lookup "service" o `shouldBe` Just (String "amazonbedrock")

    it "round-trips an Amazon Bedrock config" $
      decode (encode cfg) `shouldBe` Just cfg

    it "decodes an Amazon Bedrock config from raw JSON" $ do
      let raw =
            LBS.pack
              "{\"service\":\"amazonbedrock\",\"service_settings\":{\"access_key\":\"AK\",\"model\":\"titan\",\"region\":\"us-east-1\",\"secret_key\":\"SK\"}}"
      case decode raw :: Maybe Types.InferenceConfig of
        Just (Types.InferenceConfig (Types.AmazonBedrockProvider ss _) _) ->
          Types.abssModel ss `shouldBe` "titan"
        other ->
          expectationFailure $ "expected AmazonBedrockProvider, got: " <> show other

  describe "Generic provider backward compat" $ do
    it "unknown service still falls through to GenericProvider" $ do
      let raw =
            LBS.pack
              "{\"service\":\"some-future-provider\",\"service_settings\":{\"api_key\":\"k\"},\"task_settings\":{\"foo\":1}}"
      case decode raw :: Maybe Types.InferenceConfig of
        Just (Types.InferenceConfig (Types.GenericProvider svc _ _) _) ->
          svc `shouldBe` "some-future-provider"
        other ->
          expectationFailure $ "expected GenericProvider, got: " <> show other

  describe "update endpoint shape" $ do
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

    it "PUTs to /_inference/<id>/_update with a body (ES8)" $ do
      let req = RequestsES8.updateInferenceEndpoint "my-elser" cfg
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_inference", "my-elser", "_update"]
      bhRequestBody req `shouldSatisfy` isJust

    it "PUTs to /_inference/<task_type>/<id>/_update with a body (ES8)" $ do
      let req = RequestsES8.updateInferenceEndpointWithTaskType Types.SparseEmbeddingTaskType "my-elser" cfg
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_inference", "sparse_embedding", "my-elser", "_update"]
      bhRequestBody req `shouldSatisfy` isJust

    it "uses the PUT method" $ do
      let req = RequestsES8.updateInferenceEndpoint "x" cfg
      bhRequestMethod req `shouldBe` "PUT"

    it "ES9 update reuses the ES8 path" $ do
      let req = RequestsES9.updateInferenceEndpoint "r" cfg
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_inference", "r", "_update"]

    it "ES9 updateWithTaskType reuses the ES8 path" $ do
      let req = RequestsES9.updateInferenceEndpointWithTaskType Types.RerankTaskType "r" cfg
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_inference", "rerank", "r", "_update"]

    it "update body round-trips through InferenceConfig" $ do
      let req = RequestsES8.updateInferenceEndpoint "my-elser" cfg
      case bhRequestBody req of
        Just bodyLBS -> do
          let decoded = decode bodyLBS :: Maybe Types.InferenceConfig
          decoded `shouldBe` Just cfg
        Nothing ->
          expectationFailure "update request should have a body"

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
