{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.Inference
  ( -- * Identity
    TaskType (..),
    taskTypeToText,
    taskTypeFromText,
    InferenceId (..),
    unInferenceId,

    -- * Providers
    InferenceProvider (..),
    OpenAIServiceSettings (..),
    OpenAITaskSettings (..),
    CohereServiceSettings (..),
    CohereTaskSettings (..),
    ElserServiceSettings (..),
    AdaptiveAllocations (..),
    RateLimit (..),
    Similarity (..),
    CohereEmbeddingType (..),
    CohereInputType (..),
    CohereTruncate (..),
    ChunkingSettings (..),

    -- ** Additional typed providers
    NvidiaInputType (..),
    JinaAiElementType (..),
    JinaAiInputType (..),
    AmazonSageMakerApi (..),
    AmazonSageMakerElementType (..),
    GoogleModelGardenProvider (..),
    ThinkingConfig (..),
    Ai21ServiceSettings (..),
    MistralServiceSettings (..),
    AnthropicServiceSettings (..),
    AnthropicTaskSettings (..),
    DeepSeekServiceSettings (..),
    NvidiaServiceSettings (..),
    NvidiaTaskSettings (..),
    ContextualAiServiceSettings (..),
    ContextualAiTaskSettings (..),
    FireworksAiServiceSettings (..),
    FireworksAiTaskSettings (..),
    GoogleAiStudioServiceSettings (..),
    GoogleVertexAiServiceSettings (..),
    GoogleVertexAiTaskSettings (..),
    GroqServiceSettings (..),
    HuggingFaceServiceSettings (..),
    HuggingFaceTaskSettings (..),
    JinaAiServiceSettings (..),
    JinaAiTaskSettings (..),
    LlamaServiceSettings (..),
    OpenShiftAiServiceSettings (..),
    OpenShiftAiTaskSettings (..),
    VoyageAiServiceSettings (..),
    VoyageAiTaskSettings (..),
    ElasticsearchServiceSettings (..),
    ElasticsearchTaskSettings (..),
    AlibabaCloudServiceSettings (..),
    AlibabaCloudTaskSettings (..),
    AmazonBedrockServiceSettings (..),
    AmazonBedrockTaskSettings (..),
    AmazonSageMakerServiceSettings (..),
    AmazonSageMakerTaskSettings (..),
    AzureAiStudioServiceSettings (..),
    AzureAiStudioTaskSettings (..),
    AzureOpenAiServiceSettings (..),
    AzureOpenAiTaskSettings (..),
    CustomServiceSettings (..),
    CustomTaskSettings (..),
    WatsonxServiceSettings (..),

    -- * Config (PUT body)
    InferenceConfig (..),

    -- * PUT response
    InferencePutResponse (..),

    -- * Run inference (POST body + response)
    InferenceInput (..),
    InferenceResult (..),
    EmbeddingFormat (..),
    DenseEmbeddingItem (..),
    SparseEmbeddingItem (..),
    CompletionItem (..),
    RerankItem (..),

    -- * Streaming chat completion (POST body)
    ChatMessage (..),
    ChatCompletionRequest (..),
    chatMessageRoleLens,
    chatMessageContentLens,
    chatMessageToolCallIdLens,
    chatMessageToolCallsLens,
    chatMessageReasoningLens,
    chatMessageReasoningDetailsLens,
    chatCompletionRequestMessagesLens,
    chatCompletionRequestModelLens,
    chatCompletionRequestMaxCompletionTokensLens,
    chatCompletionRequestReasoningLens,
    chatCompletionRequestStopLens,
    chatCompletionRequestTemperatureLens,
    chatCompletionRequestToolChoiceLens,
    chatCompletionRequestToolsLens,
    chatCompletionRequestTopPLens,

    -- * Get inference (GET response)
    InferenceInfo (..),
    InferenceEndpointsResponse (..),

    -- * Lenses
    inferenceIdLens,
    openAIServiceSettingsApiKeyLens,
    openAIServiceSettingsModelIdLens,
    openAIServiceSettingsOrganizationIdLens,
    openAIServiceSettingsUrlLens,
    openAIServiceSettingsDimensionsLens,
    openAIServiceSettingsSimilarityLens,
    openAIServiceSettingsRateLimitLens,
    openAITaskSettingsUserLens,
    openAITaskSettingsHeadersLens,
    cohereServiceSettingsApiKeyLens,
    cohereServiceSettingsModelIdLens,
    cohereServiceSettingsEmbeddingTypeLens,
    cohereServiceSettingsSimilarityLens,
    cohereServiceSettingsRateLimitLens,
    cohereTaskSettingsInputTypeLens,
    cohereTaskSettingsReturnDocumentsLens,
    cohereTaskSettingsTopNLens,
    cohereTaskSettingsTruncateLens,
    elserServiceSettingsNumAllocationsLens,
    elserServiceSettingsNumThreadsLens,
    elserServiceSettingsAdaptiveAllocationsLens,
    adaptiveAllocationsEnabledLens,
    adaptiveAllocationsMinNumberOfAllocationsLens,
    adaptiveAllocationsMaxNumberOfAllocationsLens,
    rateLimitRequestsPerMinuteLens,
    chunkingSettingsMaxChunkSizeLens,
    chunkingSettingsOverlapLens,
    chunkingSettingsSentenceOverlapLens,
    chunkingSettingsSeparatorGroupLens,
    chunkingSettingsSeparatorsLens,
    chunkingSettingsStrategyLens,
    inferenceConfigProviderLens,
    inferenceConfigChunkingSettingsLens,
    inferencePutResponseInferenceIdLens,
    inferencePutResponseTaskTypeLens,
    inferencePutResponseServiceLens,
    inferencePutResponseServiceSettingsLens,
    inferencePutResponseTaskSettingsLens,
    inferencePutResponseChunkingSettingsLens,
    inferenceInputInputLens,
    inferenceInputQueryLens,
    inferenceInputInputTypeLens,
    inferenceInputTaskSettingsLens,
    denseEmbeddingItemEmbeddingLens,
    sparseEmbeddingItemIsTruncatedLens,
    sparseEmbeddingItemEmbeddingLens,
    completionItemResultLens,
    rerankItemIndexLens,
    rerankItemRelevanceScoreLens,
    rerankItemTextLens,
    inferenceInfoTaskTypeLens,
    inferenceInfoInferenceIdLens,
    inferenceInfoServiceLens,
    inferenceInfoServiceSettingsLens,
    inferenceInfoTaskSettingsLens,
    inferenceInfoChunkingSettingsLens,

    -- * Delete inference options (DELETE /_inference/{task_type}/{inference_id})
    DeleteInferenceOptions (..),
    defaultDeleteInferenceOptions,
    deleteInferenceOptionsParams,
    dioDryRunLens,
    dioForceLens,

    -- * PUT inference options (PUT /_inference/{task_type}/{inference_id})
    PutInferenceOptions (..),
    defaultPutInferenceOptions,
    putInferenceOptionsParams,
    pioTimeoutLens,

    -- * Run inference options (POST /_inference/{task_type}/{inference_id})
    RunInferenceOptions (..),
    defaultRunInferenceOptions,
    runInferenceOptionsParams,
    rnioTimeoutLens,

    -- * Stream completion options

    -- (POST /_inference/completion/{inference_id}/_stream)
    StreamCompletionInferenceOptions (..),
    defaultStreamCompletionInferenceOptions,
    streamCompletionInferenceOptionsParams,
    scioTimeoutLens,

    -- * Stream chat completion options

    -- (POST /_inference/chat_completion/{inference_id}/_stream)
    StreamChatCompletionInferenceOptions (..),
    defaultStreamChatCompletionInferenceOptions,
    streamChatCompletionInferenceOptionsParams,
    sccioTimeoutLens,

    -- * Secret-bearing field wrappers
    SecretText (..),
    SecretValue (..),
  )
where

import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.Map.Strict qualified as M
import Data.String (IsString)
import Data.Text qualified as T
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Utils.Secret (SecretText (..), SecretValue (..))
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( TimeUnits,
    timeUnitsSuffix,
  )

-- | The @task_type@ segment of @\/_inference\/{task_type}\/{inference_id}@.
--
-- The Elasticsearch inference API recognises six task types. Use
-- 'OtherTaskType' for forward compatibility with task types introduced after
-- this binding was written.
data TaskType
  = SparseEmbeddingTaskType
  | TextEmbeddingTaskType
  | RerankTaskType
  | CompletionTaskType
  | ChatCompletionTaskType
  | EmbeddingTaskType
  deriving stock (Eq, Show, Ord, Bounded, Enum)

-- | Render a 'TaskType' as the snake_case wire segment used in URLs and JSON.
taskTypeToText :: TaskType -> Text
taskTypeToText = \case
  SparseEmbeddingTaskType -> "sparse_embedding"
  TextEmbeddingTaskType -> "text_embedding"
  RerankTaskType -> "rerank"
  CompletionTaskType -> "completion"
  ChatCompletionTaskType -> "chat_completion"
  EmbeddingTaskType -> "embedding"

-- | Parse a 'TaskType' from its wire representation.
taskTypeFromText :: Text -> Maybe TaskType
taskTypeFromText t = case t of
  "sparse_embedding" -> Just SparseEmbeddingTaskType
  "text_embedding" -> Just TextEmbeddingTaskType
  "rerank" -> Just RerankTaskType
  "completion" -> Just CompletionTaskType
  "chat_completion" -> Just ChatCompletionTaskType
  "embedding" -> Just EmbeddingTaskType
  _ -> Nothing

instance ToJSON TaskType where
  toJSON = String . taskTypeToText

instance FromJSON TaskType where
  parseJSON = withText "TaskType" $ \t ->
    case taskTypeFromText t of
      Just tt -> pure tt
      Nothing -> fail $ "Unknown TaskType: " <> T.unpack t

-- | The @{inference_id}@ path segment. Unlike 'IndexName', this is a plain
-- opaque identifier with no validation rules.
newtype InferenceId = InferenceId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unInferenceId :: InferenceId -> Text
unInferenceId (InferenceId x) = x

inferenceIdLens :: Lens' InferenceId Text
inferenceIdLens = lens unInferenceId (\_ y -> InferenceId y)

-- | Shared vector-space metric used by OpenAI, Cohere, Nvidia, and other
-- inference providers. The Elasticsearch OpenAPI specification defines
-- per-provider similarity enums (e.g. @OpenAISimilarityType@,
-- @CohereSimilarityType@) that all accept exactly @cosine@, @dot_product@,
-- and @l2_norm@. @max_inner_product@ is /not/ valid for any inference
-- provider and is intentionally omitted.
data Similarity
  = SimilarityCosine
  | SimilarityDotProduct
  | SimilarityL2Norm
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON Similarity where
  toJSON = \case
    SimilarityCosine -> "cosine"
    SimilarityDotProduct -> "dot_product"
    SimilarityL2Norm -> "l2_norm"

instance FromJSON Similarity where
  parseJSON = withText "Similarity" $ \case
    "cosine" -> pure SimilarityCosine
    "dot_product" -> pure SimilarityDotProduct
    "l2_norm" -> pure SimilarityL2Norm
    other -> fail $ "Unknown Similarity: " <> T.unpack other

-- | @embedding_type@ accepted by the Cohere service.
data CohereEmbeddingType
  = CohereEmbeddingBinary
  | CohereEmbeddingBit
  | CohereEmbeddingByte
  | CohereEmbeddingFloat
  | CohereEmbeddingInt8
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON CohereEmbeddingType where
  toJSON = \case
    CohereEmbeddingBinary -> "binary"
    CohereEmbeddingBit -> "bit"
    CohereEmbeddingByte -> "byte"
    CohereEmbeddingFloat -> "float"
    CohereEmbeddingInt8 -> "int8"

instance FromJSON CohereEmbeddingType where
  parseJSON = withText "CohereEmbeddingType" $ \case
    "binary" -> pure CohereEmbeddingBinary
    "bit" -> pure CohereEmbeddingBit
    "byte" -> pure CohereEmbeddingByte
    "float" -> pure CohereEmbeddingFloat
    "int8" -> pure CohereEmbeddingInt8
    other -> fail $ "Unknown CohereEmbeddingType: " <> T.unpack other

-- | @input_type@ accepted by the Cohere service.
data CohereInputType
  = CohereInputClassification
  | CohereInputClustering
  | CohereInputIngest
  | CohereInputSearch
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON CohereInputType where
  toJSON = \case
    CohereInputClassification -> "classification"
    CohereInputClustering -> "clustering"
    CohereInputIngest -> "ingest"
    CohereInputSearch -> "search"

instance FromJSON CohereInputType where
  parseJSON = withText "CohereInputType" $ \case
    "classification" -> pure CohereInputClassification
    "clustering" -> pure CohereInputClustering
    "ingest" -> pure CohereInputIngest
    "search" -> pure CohereInputSearch
    other -> fail $ "Unknown CohereInputType: " <> T.unpack other

-- | @truncate@ accepted by the Cohere service. The wire values are
-- upper-case per the Elasticsearch OpenAPI specification.
data CohereTruncate
  = CohereTruncateEnd
  | CohereTruncateNone
  | CohereTruncateStart
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON CohereTruncate where
  toJSON = \case
    CohereTruncateEnd -> "END"
    CohereTruncateNone -> "NONE"
    CohereTruncateStart -> "START"

instance FromJSON CohereTruncate where
  parseJSON = withText "CohereTruncate" $ \case
    "END" -> pure CohereTruncateEnd
    "NONE" -> pure CohereTruncateNone
    "START" -> pure CohereTruncateStart
    other -> fail $ "Unknown CohereTruncate: " <> T.unpack other

-- | @rate_limit@ sub-object shared by OpenAI and Cohere.
newtype RateLimit = RateLimit
  { rlRequestsPerMinute :: Int
  }
  deriving stock (Eq, Show)

instance ToJSON RateLimit where
  toJSON RateLimit {..} =
    object ["requests_per_minute" .= rlRequestsPerMinute]

instance FromJSON RateLimit where
  parseJSON = withObject "RateLimit" $ \o ->
    RateLimit <$> o .: "requests_per_minute"

rateLimitRequestsPerMinuteLens :: Lens' RateLimit Int
rateLimitRequestsPerMinuteLens = lens rlRequestsPerMinute (\x y -> x {rlRequestsPerMinute = y})

-- | @adaptive_allocations@ sub-object for the ELSER service.
data AdaptiveAllocations = AdaptiveAllocations
  { aaEnabled :: Maybe Bool,
    aaMinNumberOfAllocations :: Maybe Int,
    aaMaxNumberOfAllocations :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON AdaptiveAllocations where
  toJSON AdaptiveAllocations {..} =
    omitNulls
      [ "enabled" .= aaEnabled,
        "min_number_of_allocations" .= aaMinNumberOfAllocations,
        "max_number_of_allocations" .= aaMaxNumberOfAllocations
      ]

instance FromJSON AdaptiveAllocations where
  parseJSON = withObject "AdaptiveAllocations" $ \o ->
    AdaptiveAllocations
      <$> o .:? "enabled"
      <*> o .:? "min_number_of_allocations"
      <*> o .:? "max_number_of_allocations"

adaptiveAllocationsEnabledLens :: Lens' AdaptiveAllocations (Maybe Bool)
adaptiveAllocationsEnabledLens = lens aaEnabled (\x y -> x {aaEnabled = y})

adaptiveAllocationsMinNumberOfAllocationsLens :: Lens' AdaptiveAllocations (Maybe Int)
adaptiveAllocationsMinNumberOfAllocationsLens =
  lens aaMinNumberOfAllocations (\x y -> x {aaMinNumberOfAllocations = y})

adaptiveAllocationsMaxNumberOfAllocationsLens :: Lens' AdaptiveAllocations (Maybe Int)
adaptiveAllocationsMaxNumberOfAllocationsLens =
  lens aaMaxNumberOfAllocations (\x y -> x {aaMaxNumberOfAllocations = y})

-- | @service_settings@ for an OpenAI inference endpoint. The
-- @api_key@ is wrapped in 'SecretText' so 'show' never leaks it.
data OpenAIServiceSettings = OpenAIServiceSettings
  { oassApiKey :: Maybe SecretText,
    oassModelId :: Text,
    oassOrganizationId :: Maybe Text,
    oassUrl :: Maybe Text,
    oassDimensions :: Maybe Int,
    oassSimilarity :: Maybe Similarity,
    oassRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON OpenAIServiceSettings where
  toJSON OpenAIServiceSettings {..} =
    omitNulls
      [ "api_key" .= oassApiKey,
        "model_id" .= oassModelId,
        "organization_id" .= oassOrganizationId,
        "url" .= oassUrl,
        "dimensions" .= oassDimensions,
        "similarity" .= oassSimilarity,
        "rate_limit" .= oassRateLimit
      ]

instance FromJSON OpenAIServiceSettings where
  parseJSON = withObject "OpenAIServiceSettings" $ \o ->
    OpenAIServiceSettings
      <$> o .:? "api_key"
      <*> o .: "model_id"
      <*> o .:? "organization_id"
      <*> o .:? "url"
      <*> o .:? "dimensions"
      <*> o .:? "similarity"
      <*> o .:? "rate_limit"

openAIServiceSettingsApiKeyLens :: Lens' OpenAIServiceSettings (Maybe SecretText)
openAIServiceSettingsApiKeyLens = lens oassApiKey (\x y -> x {oassApiKey = y})

openAIServiceSettingsModelIdLens :: Lens' OpenAIServiceSettings Text
openAIServiceSettingsModelIdLens = lens oassModelId (\x y -> x {oassModelId = y})

openAIServiceSettingsOrganizationIdLens :: Lens' OpenAIServiceSettings (Maybe Text)
openAIServiceSettingsOrganizationIdLens =
  lens oassOrganizationId (\x y -> x {oassOrganizationId = y})

openAIServiceSettingsUrlLens :: Lens' OpenAIServiceSettings (Maybe Text)
openAIServiceSettingsUrlLens = lens oassUrl (\x y -> x {oassUrl = y})

openAIServiceSettingsDimensionsLens :: Lens' OpenAIServiceSettings (Maybe Int)
openAIServiceSettingsDimensionsLens =
  lens oassDimensions (\x y -> x {oassDimensions = y})

openAIServiceSettingsSimilarityLens :: Lens' OpenAIServiceSettings (Maybe Similarity)
openAIServiceSettingsSimilarityLens =
  lens oassSimilarity (\x y -> x {oassSimilarity = y})

openAIServiceSettingsRateLimitLens :: Lens' OpenAIServiceSettings (Maybe RateLimit)
openAIServiceSettingsRateLimitLens =
  lens oassRateLimit (\x y -> x {oassRateLimit = y})

-- | @task_settings@ for an OpenAI inference endpoint.
data OpenAITaskSettings = OpenAITaskSettings
  { oatsUser :: Maybe Text,
    oatsHeaders :: Maybe (M.Map Text Text)
  }
  deriving stock (Eq, Show)

instance ToJSON OpenAITaskSettings where
  toJSON OpenAITaskSettings {..} =
    omitNulls
      [ "user" .= oatsUser,
        "headers" .= oatsHeaders
      ]

instance FromJSON OpenAITaskSettings where
  parseJSON = withObject "OpenAITaskSettings" $ \o ->
    OpenAITaskSettings
      <$> o .:? "user"
      <*> o .:? "headers"

openAITaskSettingsUserLens :: Lens' OpenAITaskSettings (Maybe Text)
openAITaskSettingsUserLens = lens oatsUser (\x y -> x {oatsUser = y})

openAITaskSettingsHeadersLens :: Lens' OpenAITaskSettings (Maybe (M.Map Text Text))
openAITaskSettingsHeadersLens = lens oatsHeaders (\x y -> x {oatsHeaders = y})

-- | @service_settings@ for a Cohere inference endpoint. The @api_key@
-- is wrapped in 'SecretText' so 'show' never leaks it.
data CohereServiceSettings = CohereServiceSettings
  { cssApiKey :: Maybe SecretText,
    cssModelId :: Text,
    cssEmbeddingType :: Maybe CohereEmbeddingType,
    cssSimilarity :: Maybe Similarity,
    cssRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON CohereServiceSettings where
  toJSON CohereServiceSettings {..} =
    omitNulls
      [ "api_key" .= cssApiKey,
        "model_id" .= cssModelId,
        "embedding_type" .= cssEmbeddingType,
        "similarity" .= cssSimilarity,
        "rate_limit" .= cssRateLimit
      ]

instance FromJSON CohereServiceSettings where
  parseJSON = withObject "CohereServiceSettings" $ \o ->
    CohereServiceSettings
      <$> o .:? "api_key"
      <*> o .: "model_id"
      <*> o .:? "embedding_type"
      <*> o .:? "similarity"
      <*> o .:? "rate_limit"

cohereServiceSettingsApiKeyLens :: Lens' CohereServiceSettings (Maybe SecretText)
cohereServiceSettingsApiKeyLens = lens cssApiKey (\x y -> x {cssApiKey = y})

cohereServiceSettingsModelIdLens :: Lens' CohereServiceSettings Text
cohereServiceSettingsModelIdLens = lens cssModelId (\x y -> x {cssModelId = y})

cohereServiceSettingsEmbeddingTypeLens :: Lens' CohereServiceSettings (Maybe CohereEmbeddingType)
cohereServiceSettingsEmbeddingTypeLens =
  lens cssEmbeddingType (\x y -> x {cssEmbeddingType = y})

cohereServiceSettingsSimilarityLens :: Lens' CohereServiceSettings (Maybe Similarity)
cohereServiceSettingsSimilarityLens =
  lens cssSimilarity (\x y -> x {cssSimilarity = y})

cohereServiceSettingsRateLimitLens :: Lens' CohereServiceSettings (Maybe RateLimit)
cohereServiceSettingsRateLimitLens =
  lens cssRateLimit (\x y -> x {cssRateLimit = y})

-- | @task_settings@ for a Cohere inference endpoint. Not every field applies
-- to every task type: @input_type@ \/ @truncate@ are embedding-task settings
-- while @top_n@ \/ @return_documents@ are rerank-task settings. Elasticsearch
-- validates the combination server-side per task type, so an over-populated
-- record will be rejected by the server rather than by this binding.
data CohereTaskSettings = CohereTaskSettings
  { ctsInputType :: Maybe CohereInputType,
    ctsReturnDocuments :: Maybe Bool,
    ctsTopN :: Maybe Int,
    ctsTruncate :: Maybe CohereTruncate
  }
  deriving stock (Eq, Show)

instance ToJSON CohereTaskSettings where
  toJSON CohereTaskSettings {..} =
    omitNulls
      [ "input_type" .= ctsInputType,
        "return_documents" .= ctsReturnDocuments,
        "top_n" .= ctsTopN,
        "truncate" .= ctsTruncate
      ]

instance FromJSON CohereTaskSettings where
  parseJSON = withObject "CohereTaskSettings" $ \o ->
    CohereTaskSettings
      <$> o .:? "input_type"
      <*> o .:? "return_documents"
      <*> o .:? "top_n"
      <*> o .:? "truncate"

cohereTaskSettingsInputTypeLens :: Lens' CohereTaskSettings (Maybe CohereInputType)
cohereTaskSettingsInputTypeLens =
  lens ctsInputType (\x y -> x {ctsInputType = y})

cohereTaskSettingsReturnDocumentsLens :: Lens' CohereTaskSettings (Maybe Bool)
cohereTaskSettingsReturnDocumentsLens =
  lens ctsReturnDocuments (\x y -> x {ctsReturnDocuments = y})

cohereTaskSettingsTopNLens :: Lens' CohereTaskSettings (Maybe Int)
cohereTaskSettingsTopNLens = lens ctsTopN (\x y -> x {ctsTopN = y})

cohereTaskSettingsTruncateLens :: Lens' CohereTaskSettings (Maybe CohereTruncate)
cohereTaskSettingsTruncateLens =
  lens ctsTruncate (\x y -> x {ctsTruncate = y})

-- | @service_settings@ for an ELSER inference endpoint. Per the Elasticsearch
-- OpenAPI specification, both @num_allocations@ and @num_threads@ are
-- required when @adaptive_allocations@ is not used.
data ElserServiceSettings = ElserServiceSettings
  { esserNumAllocations :: Int,
    esserNumThreads :: Int,
    esserAdaptiveAllocations :: Maybe AdaptiveAllocations
  }
  deriving stock (Eq, Show)

instance ToJSON ElserServiceSettings where
  toJSON ElserServiceSettings {..} =
    omitNulls
      [ "num_allocations" .= esserNumAllocations,
        "num_threads" .= esserNumThreads,
        "adaptive_allocations" .= esserAdaptiveAllocations
      ]

instance FromJSON ElserServiceSettings where
  parseJSON = withObject "ElserServiceSettings" $ \o ->
    ElserServiceSettings
      <$> o .: "num_allocations"
      <*> o .: "num_threads"
      <*> o .:? "adaptive_allocations"

elserServiceSettingsNumAllocationsLens :: Lens' ElserServiceSettings Int
elserServiceSettingsNumAllocationsLens =
  lens esserNumAllocations (\x y -> x {esserNumAllocations = y})

elserServiceSettingsNumThreadsLens :: Lens' ElserServiceSettings Int
elserServiceSettingsNumThreadsLens =
  lens esserNumThreads (\x y -> x {esserNumThreads = y})

elserServiceSettingsAdaptiveAllocationsLens :: Lens' ElserServiceSettings (Maybe AdaptiveAllocations)
elserServiceSettingsAdaptiveAllocationsLens =
  lens esserAdaptiveAllocations (\x y -> x {esserAdaptiveAllocations = y})

-- $additional-providers
--
-- The records below model the @service_settings@ (and, where the provider
-- defines them, @task_settings@) for the inference providers documented at
-- <https://www.elastic.co/docs/api/doc/elasticsearch/group/endpoint-inference>.
-- Every provider hits the same @PUT \/_inference\/{task_type}\/{inference_id}@
-- path; only the shape of @service_settings@ differs. The shared 'RateLimit',
-- 'AdaptiveAllocations' and 'Similarity' types are reused where the
-- per-provider OpenAPI schemas delegate to them (they do, via @allOf@ $refs).

-- | @input_type@ accepted by the Nvidia service.
data NvidiaInputType
  = NvidiaInputIngest
  | NvidiaInputSearch
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON NvidiaInputType where
  toJSON = \case
    NvidiaInputIngest -> "ingest"
    NvidiaInputSearch -> "search"

instance FromJSON NvidiaInputType where
  parseJSON = withText "NvidiaInputType" $ \case
    "ingest" -> pure NvidiaInputIngest
    "search" -> pure NvidiaInputSearch
    other -> fail $ "Unknown NvidiaInputType: " <> T.unpack other

-- | @embedding_type@ accepted by the JinaAI service.
data JinaAiElementType
  = JinaAiElementBinary
  | JinaAiElementBit
  | JinaAiElementFloat
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON JinaAiElementType where
  toJSON = \case
    JinaAiElementBinary -> "binary"
    JinaAiElementBit -> "bit"
    JinaAiElementFloat -> "float"

instance FromJSON JinaAiElementType where
  parseJSON = withText "JinaAiElementType" $ \case
    "binary" -> pure JinaAiElementBinary
    "bit" -> pure JinaAiElementBit
    "float" -> pure JinaAiElementFloat
    other -> fail $ "Unknown JinaAiElementType: " <> T.unpack other

-- | @input_type@ accepted by the JinaAI service (same wire values as
-- 'CohereInputType', exposed under its own type for clarity).
data JinaAiInputType
  = JinaAiInputClassification
  | JinaAiInputClustering
  | JinaAiInputIngest
  | JinaAiInputSearch
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON JinaAiInputType where
  toJSON = \case
    JinaAiInputClassification -> "classification"
    JinaAiInputClustering -> "clustering"
    JinaAiInputIngest -> "ingest"
    JinaAiInputSearch -> "search"

instance FromJSON JinaAiInputType where
  parseJSON = withText "JinaAiInputType" $ \case
    "classification" -> pure JinaAiInputClassification
    "clustering" -> pure JinaAiInputClustering
    "ingest" -> pure JinaAiInputIngest
    "search" -> pure JinaAiInputSearch
    other -> fail $ "Unknown JinaAiInputType: " <> T.unpack other

-- | @api@ format for the Amazon SageMaker service.
data AmazonSageMakerApi
  = AmazonSageMakerApiOpenAI
  | AmazonSageMakerApiElastic
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON AmazonSageMakerApi where
  toJSON = \case
    AmazonSageMakerApiOpenAI -> "openai"
    AmazonSageMakerApiElastic -> "elastic"

instance FromJSON AmazonSageMakerApi where
  parseJSON = withText "AmazonSageMakerApi" $ \case
    "openai" -> pure AmazonSageMakerApiOpenAI
    "elastic" -> pure AmazonSageMakerApiElastic
    other -> fail $ "Unknown AmazonSageMakerApi: " <> T.unpack other

-- | @element_type@ for the Amazon SageMaker service.
data AmazonSageMakerElementType
  = AmazonSageMakerElementByte
  | AmazonSageMakerElementFloat
  | AmazonSageMakerElementBit
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON AmazonSageMakerElementType where
  toJSON = \case
    AmazonSageMakerElementByte -> "byte"
    AmazonSageMakerElementFloat -> "float"
    AmazonSageMakerElementBit -> "bit"

instance FromJSON AmazonSageMakerElementType where
  parseJSON = withText "AmazonSageMakerElementType" $ \case
    "byte" -> pure AmazonSageMakerElementByte
    "float" -> pure AmazonSageMakerElementFloat
    "bit" -> pure AmazonSageMakerElementBit
    other -> fail $ "Unknown AmazonSageMakerElementType: " <> T.unpack other

-- | @provider@ for the Google Vertex AI (Model Garden) service.
data GoogleModelGardenProvider
  = GoogleModelGardenGoogle
  | GoogleModelGardenAnthropic
  | GoogleModelGardenMeta
  | GoogleModelGardenHuggingFace
  | GoogleModelGardenMistral
  | GoogleModelGardenAi21
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON GoogleModelGardenProvider where
  toJSON = \case
    GoogleModelGardenGoogle -> "google"
    GoogleModelGardenAnthropic -> "anthropic"
    GoogleModelGardenMeta -> "meta"
    GoogleModelGardenHuggingFace -> "hugging_face"
    GoogleModelGardenMistral -> "mistral"
    GoogleModelGardenAi21 -> "ai21"

instance FromJSON GoogleModelGardenProvider where
  parseJSON = withText "GoogleModelGardenProvider" $ \case
    "google" -> pure GoogleModelGardenGoogle
    "anthropic" -> pure GoogleModelGardenAnthropic
    "meta" -> pure GoogleModelGardenMeta
    "hugging_face" -> pure GoogleModelGardenHuggingFace
    "mistral" -> pure GoogleModelGardenMistral
    "ai21" -> pure GoogleModelGardenAi21
    other -> fail $ "Unknown GoogleModelGardenProvider: " <> T.unpack other

-- | @thinking_config@ for the Google Vertex AI service. Carries the
-- @thinking_budget@ numeric field.
newtype ThinkingConfig = ThinkingConfig
  { tcThinkingBudget :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON ThinkingConfig where
  toJSON ThinkingConfig {..} =
    omitNulls ["thinking_budget" .= tcThinkingBudget]

instance FromJSON ThinkingConfig where
  parseJSON = withObject "ThinkingConfig" $ \o ->
    ThinkingConfig <$> o .:? "thinking_budget"

-- | @service_settings@ for an AI21 inference endpoint. The @api_key@
-- is wrapped in 'SecretText' so 'show' never leaks it.
data Ai21ServiceSettings = Ai21ServiceSettings
  { ai21ssModelId :: Text,
    ai21ssApiKey :: Maybe SecretText,
    ai21ssRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON Ai21ServiceSettings where
  toJSON Ai21ServiceSettings {..} =
    omitNulls
      [ "model_id" .= ai21ssModelId,
        "api_key" .= ai21ssApiKey,
        "rate_limit" .= ai21ssRateLimit
      ]

instance FromJSON Ai21ServiceSettings where
  parseJSON = withObject "Ai21ServiceSettings" $ \o ->
    Ai21ServiceSettings
      <$> o .: "model_id"
      <*> o .:? "api_key"
      <*> o .:? "rate_limit"

-- | @service_settings@ for a Mistral inference endpoint. Note Mistral uses
-- @model@ (not @model_id@) as the model identifier field. The @api_key@
-- is wrapped in 'SecretText' so 'show' never leaks it.
data MistralServiceSettings = MistralServiceSettings
  { mistralssApiKey :: Maybe SecretText,
    mistralssModel :: Text,
    mistralssMaxInputTokens :: Maybe Int,
    mistralssRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON MistralServiceSettings where
  toJSON MistralServiceSettings {..} =
    omitNulls
      [ "api_key" .= mistralssApiKey,
        "model" .= mistralssModel,
        "max_input_tokens" .= mistralssMaxInputTokens,
        "rate_limit" .= mistralssRateLimit
      ]

instance FromJSON MistralServiceSettings where
  parseJSON = withObject "MistralServiceSettings" $ \o ->
    MistralServiceSettings
      <$> o .:? "api_key"
      <*> o .: "model"
      <*> o .:? "max_input_tokens"
      <*> o .:? "rate_limit"

-- | @service_settings@ for an Anthropic inference endpoint. The
-- @api_key@ is wrapped in 'SecretText' so 'show' never leaks it.
data AnthropicServiceSettings = AnthropicServiceSettings
  { anthropicssApiKey :: Maybe SecretText,
    anthropicssModelId :: Text,
    anthropicssRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON AnthropicServiceSettings where
  toJSON AnthropicServiceSettings {..} =
    omitNulls
      [ "api_key" .= anthropicssApiKey,
        "model_id" .= anthropicssModelId,
        "rate_limit" .= anthropicssRateLimit
      ]

instance FromJSON AnthropicServiceSettings where
  parseJSON = withObject "AnthropicServiceSettings" $ \o ->
    AnthropicServiceSettings
      <$> o .:? "api_key"
      <*> o .: "model_id"
      <*> o .:? "rate_limit"

-- | @task_settings@ for an Anthropic inference endpoint.
data AnthropicTaskSettings = AnthropicTaskSettings
  { anthropicMaxTokens :: Int,
    anthropicTemperature :: Maybe Double,
    anthropicTopK :: Maybe Int,
    anthropicTopP :: Maybe Double
  }
  deriving stock (Eq, Show)

instance ToJSON AnthropicTaskSettings where
  toJSON AnthropicTaskSettings {..} =
    omitNulls
      [ "max_tokens" .= anthropicMaxTokens,
        "temperature" .= anthropicTemperature,
        "top_k" .= anthropicTopK,
        "top_p" .= anthropicTopP
      ]

instance FromJSON AnthropicTaskSettings where
  parseJSON = withObject "AnthropicTaskSettings" $ \o ->
    AnthropicTaskSettings
      <$> o .: "max_tokens"
      <*> o .:? "temperature"
      <*> o .:? "top_k"
      <*> o .:? "top_p"

-- | @service_settings@ for a DeepSeek inference endpoint. The @api_key@
-- is wrapped in 'SecretText' so 'show' never leaks it.
data DeepSeekServiceSettings = DeepSeekServiceSettings
  { deepseekssApiKey :: Maybe SecretText,
    deepseekssModelId :: Text,
    deepseekssUrl :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON DeepSeekServiceSettings where
  toJSON DeepSeekServiceSettings {..} =
    omitNulls
      [ "api_key" .= deepseekssApiKey,
        "model_id" .= deepseekssModelId,
        "url" .= deepseekssUrl
      ]

instance FromJSON DeepSeekServiceSettings where
  parseJSON = withObject "DeepSeekServiceSettings" $ \o ->
    DeepSeekServiceSettings
      <$> o .:? "api_key"
      <*> o .: "model_id"
      <*> o .:? "url"

-- | @service_settings@ for an Nvidia inference endpoint. The @api_key@
-- is wrapped in 'SecretText' so 'show' never leaks it.
data NvidiaServiceSettings = NvidiaServiceSettings
  { nvidiassApiKey :: Maybe SecretText,
    nvidiassModelId :: Text,
    nvidiassMaxInputTokens :: Maybe Int,
    nvidiassRateLimit :: Maybe RateLimit,
    nvidiassSimilarity :: Maybe Similarity,
    nvidiassUrl :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON NvidiaServiceSettings where
  toJSON NvidiaServiceSettings {..} =
    omitNulls
      [ "api_key" .= nvidiassApiKey,
        "model_id" .= nvidiassModelId,
        "max_input_tokens" .= nvidiassMaxInputTokens,
        "rate_limit" .= nvidiassRateLimit,
        "similarity" .= nvidiassSimilarity,
        "url" .= nvidiassUrl
      ]

instance FromJSON NvidiaServiceSettings where
  parseJSON = withObject "NvidiaServiceSettings" $ \o ->
    NvidiaServiceSettings
      <$> o .:? "api_key"
      <*> o .: "model_id"
      <*> o .:? "max_input_tokens"
      <*> o .:? "rate_limit"
      <*> o .:? "similarity"
      <*> o .:? "url"

-- | @task_settings@ for an Nvidia inference endpoint. Note @truncate@
-- reuses the Cohere @truncate@ wire enum.
data NvidiaTaskSettings = NvidiaTaskSettings
  { nvidiaTsInputType :: Maybe NvidiaInputType,
    nvidiaTsTruncate :: Maybe CohereTruncate
  }
  deriving stock (Eq, Show)

instance ToJSON NvidiaTaskSettings where
  toJSON NvidiaTaskSettings {..} =
    omitNulls
      [ "input_type" .= nvidiaTsInputType,
        "truncate" .= nvidiaTsTruncate
      ]

instance FromJSON NvidiaTaskSettings where
  parseJSON = withObject "NvidiaTaskSettings" $ \o ->
    NvidiaTaskSettings
      <$> o .:? "input_type"
      <*> o .:? "truncate"

-- | @service_settings@ for a Contextual AI inference endpoint. The
-- @api_key@ is wrapped in 'SecretText' so 'show' never leaks it.
data ContextualAiServiceSettings = ContextualAiServiceSettings
  { contextualaissApiKey :: Maybe SecretText,
    contextualaissModelId :: Text,
    contextualaissRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON ContextualAiServiceSettings where
  toJSON ContextualAiServiceSettings {..} =
    omitNulls
      [ "api_key" .= contextualaissApiKey,
        "model_id" .= contextualaissModelId,
        "rate_limit" .= contextualaissRateLimit
      ]

instance FromJSON ContextualAiServiceSettings where
  parseJSON = withObject "ContextualAiServiceSettings" $ \o ->
    ContextualAiServiceSettings
      <$> o .:? "api_key"
      <*> o .: "model_id"
      <*> o .:? "rate_limit"

-- | @task_settings@ for a Contextual AI inference endpoint.
data ContextualAiTaskSettings = ContextualAiTaskSettings
  { contextualaiTsInstruction :: Maybe Text,
    contextualaiTsTopK :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON ContextualAiTaskSettings where
  toJSON ContextualAiTaskSettings {..} =
    omitNulls
      [ "instruction" .= contextualaiTsInstruction,
        "top_k" .= contextualaiTsTopK
      ]

instance FromJSON ContextualAiTaskSettings where
  parseJSON = withObject "ContextualAiTaskSettings" $ \o ->
    ContextualAiTaskSettings
      <$> o .:? "instruction"
      <*> o .:? "top_k"

-- | @service_settings@ for a Fireworks AI inference endpoint. The
-- @api_key@ is wrapped in 'SecretText' so 'show' never leaks it.
data FireworksAiServiceSettings = FireworksAiServiceSettings
  { fireworksaissApiKey :: Maybe SecretText,
    fireworksaissModelId :: Text,
    fireworksaissDimensions :: Maybe Int,
    fireworksaissRateLimit :: Maybe RateLimit,
    fireworksaissSimilarity :: Maybe Similarity,
    fireworksaissUrl :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON FireworksAiServiceSettings where
  toJSON FireworksAiServiceSettings {..} =
    omitNulls
      [ "api_key" .= fireworksaissApiKey,
        "model_id" .= fireworksaissModelId,
        "dimensions" .= fireworksaissDimensions,
        "rate_limit" .= fireworksaissRateLimit,
        "similarity" .= fireworksaissSimilarity,
        "url" .= fireworksaissUrl
      ]

instance FromJSON FireworksAiServiceSettings where
  parseJSON = withObject "FireworksAiServiceSettings" $ \o ->
    FireworksAiServiceSettings
      <$> o .:? "api_key"
      <*> o .: "model_id"
      <*> o .:? "dimensions"
      <*> o .:? "rate_limit"
      <*> o .:? "similarity"
      <*> o .:? "url"

-- | @task_settings@ for a Fireworks AI inference endpoint (OpenAI-style
-- @user@ \/ @headers@).
data FireworksAiTaskSettings = FireworksAiTaskSettings
  { fireworksAiTsUser :: Maybe Text,
    fireworksAiTsHeaders :: Maybe (M.Map Text Text)
  }
  deriving stock (Eq, Show)

instance ToJSON FireworksAiTaskSettings where
  toJSON FireworksAiTaskSettings {..} =
    omitNulls
      [ "user" .= fireworksAiTsUser,
        "headers" .= fireworksAiTsHeaders
      ]

instance FromJSON FireworksAiTaskSettings where
  parseJSON = withObject "FireworksAiTaskSettings" $ \o ->
    FireworksAiTaskSettings
      <$> o .:? "user"
      <*> o .:? "headers"

-- | @service_settings@ for a Google AI Studio inference endpoint. The
-- @api_key@ is wrapped in 'SecretText' so 'show' never leaks it.
data GoogleAiStudioServiceSettings = GoogleAiStudioServiceSettings
  { googleaistudiossApiKey :: Maybe SecretText,
    googleaistudiossModelId :: Text,
    googleaistudiossRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON GoogleAiStudioServiceSettings where
  toJSON GoogleAiStudioServiceSettings {..} =
    omitNulls
      [ "api_key" .= googleaistudiossApiKey,
        "model_id" .= googleaistudiossModelId,
        "rate_limit" .= googleaistudiossRateLimit
      ]

instance FromJSON GoogleAiStudioServiceSettings where
  parseJSON = withObject "GoogleAiStudioServiceSettings" $ \o ->
    GoogleAiStudioServiceSettings
      <$> o .:? "api_key"
      <*> o .: "model_id"
      <*> o .:? "rate_limit"

-- | @service_settings@ for a Google Vertex AI (Model Garden) inference
-- endpoint. @service_account_json@ is required (and is a credential —
-- wrapped in 'SecretText' so 'show' never leaks it); @provider@
-- selects the underlying Model Garden backend.
data GoogleVertexAiServiceSettings = GoogleVertexAiServiceSettings
  { googlevertexaissServiceAccountJson :: SecretText,
    googlevertexaissProvider :: Maybe GoogleModelGardenProvider,
    googlevertexaissUrl :: Maybe Text,
    googlevertexaissStreamingUrl :: Maybe Text,
    googlevertexaissLocation :: Maybe Text,
    googlevertexaissModelId :: Maybe Text,
    googlevertexaissProjectId :: Maybe Text,
    googlevertexaissRateLimit :: Maybe RateLimit,
    googlevertexaissDimensions :: Maybe Int,
    googlevertexaissMaxBatchSize :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON GoogleVertexAiServiceSettings where
  toJSON GoogleVertexAiServiceSettings {..} =
    omitNulls
      [ "service_account_json" .= googlevertexaissServiceAccountJson,
        "provider" .= googlevertexaissProvider,
        "url" .= googlevertexaissUrl,
        "streaming_url" .= googlevertexaissStreamingUrl,
        "location" .= googlevertexaissLocation,
        "model_id" .= googlevertexaissModelId,
        "project_id" .= googlevertexaissProjectId,
        "rate_limit" .= googlevertexaissRateLimit,
        "dimensions" .= googlevertexaissDimensions,
        "max_batch_size" .= googlevertexaissMaxBatchSize
      ]

instance FromJSON GoogleVertexAiServiceSettings where
  parseJSON = withObject "GoogleVertexAiServiceSettings" $ \o ->
    GoogleVertexAiServiceSettings
      <$> o .: "service_account_json"
      <*> o .:? "provider"
      <*> o .:? "url"
      <*> o .:? "streaming_url"
      <*> o .:? "location"
      <*> o .:? "model_id"
      <*> o .:? "project_id"
      <*> o .:? "rate_limit"
      <*> o .:? "dimensions"
      <*> o .:? "max_batch_size"

-- | @task_settings@ for a Google Vertex AI inference endpoint.
data GoogleVertexAiTaskSettings = GoogleVertexAiTaskSettings
  { googlevertexaiTsAutoTruncate :: Maybe Bool,
    googlevertexaiTsMaxTokens :: Maybe Int,
    googlevertexaiTsThinkingConfig :: Maybe ThinkingConfig,
    googlevertexaiTsTopN :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON GoogleVertexAiTaskSettings where
  toJSON GoogleVertexAiTaskSettings {..} =
    omitNulls
      [ "auto_truncate" .= googlevertexaiTsAutoTruncate,
        "max_tokens" .= googlevertexaiTsMaxTokens,
        "thinking_config" .= googlevertexaiTsThinkingConfig,
        "top_n" .= googlevertexaiTsTopN
      ]

instance FromJSON GoogleVertexAiTaskSettings where
  parseJSON = withObject "GoogleVertexAiTaskSettings" $ \o ->
    GoogleVertexAiTaskSettings
      <$> o .:? "auto_truncate"
      <*> o .:? "max_tokens"
      <*> o .:? "thinking_config"
      <*> o .:? "top_n"

-- | @service_settings@ for a Groq inference endpoint. The @api_key@
-- is wrapped in 'SecretText' so 'show' never leaks it.
data GroqServiceSettings = GroqServiceSettings
  { groqssModelId :: Text,
    groqssApiKey :: Maybe SecretText,
    groqssRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON GroqServiceSettings where
  toJSON GroqServiceSettings {..} =
    omitNulls
      [ "model_id" .= groqssModelId,
        "api_key" .= groqssApiKey,
        "rate_limit" .= groqssRateLimit
      ]

instance FromJSON GroqServiceSettings where
  parseJSON = withObject "GroqServiceSettings" $ \o ->
    GroqServiceSettings
      <$> o .: "model_id"
      <*> o .:? "api_key"
      <*> o .:? "rate_limit"

-- | @service_settings@ for a Hugging Face inference endpoint. The
-- @api_key@ is wrapped in 'SecretText' so 'show' never leaks it.
data HuggingFaceServiceSettings = HuggingFaceServiceSettings
  { huggingfacessApiKey :: Maybe SecretText,
    huggingfacessUrl :: Text,
    huggingfacessModelId :: Maybe Text,
    huggingfacessRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON HuggingFaceServiceSettings where
  toJSON HuggingFaceServiceSettings {..} =
    omitNulls
      [ "api_key" .= huggingfacessApiKey,
        "url" .= huggingfacessUrl,
        "model_id" .= huggingfacessModelId,
        "rate_limit" .= huggingfacessRateLimit
      ]

instance FromJSON HuggingFaceServiceSettings where
  parseJSON = withObject "HuggingFaceServiceSettings" $ \o ->
    HuggingFaceServiceSettings
      <$> o .:? "api_key"
      <*> o .: "url"
      <*> o .:? "model_id"
      <*> o .:? "rate_limit"

-- | @task_settings@ for a Hugging Face inference endpoint.
data HuggingFaceTaskSettings = HuggingFaceTaskSettings
  { huggingFaceTsReturnDocuments :: Maybe Bool,
    huggingFaceTsTopN :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON HuggingFaceTaskSettings where
  toJSON HuggingFaceTaskSettings {..} =
    omitNulls
      [ "return_documents" .= huggingFaceTsReturnDocuments,
        "top_n" .= huggingFaceTsTopN
      ]

instance FromJSON HuggingFaceTaskSettings where
  parseJSON = withObject "HuggingFaceTaskSettings" $ \o ->
    HuggingFaceTaskSettings
      <$> o .:? "return_documents"
      <*> o .:? "top_n"

-- | @service_settings@ for a JinaAI inference endpoint. The @api_key@
-- is wrapped in 'SecretText' so 'show' never leaks it.
data JinaAiServiceSettings = JinaAiServiceSettings
  { jinaaissApiKey :: Maybe SecretText,
    jinaaissModelId :: Text,
    jinaaissDimensions :: Maybe Int,
    jinaaissEmbeddingType :: Maybe JinaAiElementType,
    jinaaissMultimodalModel :: Maybe Bool,
    jinaaissRateLimit :: Maybe RateLimit,
    jinaaissSimilarity :: Maybe Similarity
  }
  deriving stock (Eq, Show)

instance ToJSON JinaAiServiceSettings where
  toJSON JinaAiServiceSettings {..} =
    omitNulls
      [ "api_key" .= jinaaissApiKey,
        "model_id" .= jinaaissModelId,
        "dimensions" .= jinaaissDimensions,
        "embedding_type" .= jinaaissEmbeddingType,
        "multimodal_model" .= jinaaissMultimodalModel,
        "rate_limit" .= jinaaissRateLimit,
        "similarity" .= jinaaissSimilarity
      ]

instance FromJSON JinaAiServiceSettings where
  parseJSON = withObject "JinaAiServiceSettings" $ \o ->
    JinaAiServiceSettings
      <$> o .:? "api_key"
      <*> o .: "model_id"
      <*> o .:? "dimensions"
      <*> o .:? "embedding_type"
      <*> o .:? "multimodal_model"
      <*> o .:? "rate_limit"
      <*> o .:? "similarity"

-- | @task_settings@ for a JinaAI inference endpoint.
data JinaAiTaskSettings = JinaAiTaskSettings
  { jinaAiTsInputType :: Maybe JinaAiInputType,
    jinaAiTsLateChunking :: Maybe Bool,
    jinaAiTsReturnDocuments :: Maybe Bool,
    jinaAiTsTopN :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON JinaAiTaskSettings where
  toJSON JinaAiTaskSettings {..} =
    omitNulls
      [ "input_type" .= jinaAiTsInputType,
        "late_chunking" .= jinaAiTsLateChunking,
        "return_documents" .= jinaAiTsReturnDocuments,
        "top_n" .= jinaAiTsTopN
      ]

instance FromJSON JinaAiTaskSettings where
  parseJSON = withObject "JinaAiTaskSettings" $ \o ->
    JinaAiTaskSettings
      <$> o .:? "input_type"
      <*> o .:? "late_chunking"
      <*> o .:? "return_documents"
      <*> o .:? "top_n"

-- | @service_settings@ for a Llama inference endpoint.
data LlamaServiceSettings = LlamaServiceSettings
  { llamassUrl :: Text,
    llamassModelId :: Text,
    llamassMaxInputTokens :: Maybe Int,
    llamassRateLimit :: Maybe RateLimit,
    llamassSimilarity :: Maybe Similarity
  }
  deriving stock (Eq, Show)

instance ToJSON LlamaServiceSettings where
  toJSON LlamaServiceSettings {..} =
    omitNulls
      [ "url" .= llamassUrl,
        "model_id" .= llamassModelId,
        "max_input_tokens" .= llamassMaxInputTokens,
        "rate_limit" .= llamassRateLimit,
        "similarity" .= llamassSimilarity
      ]

instance FromJSON LlamaServiceSettings where
  parseJSON = withObject "LlamaServiceSettings" $ \o ->
    LlamaServiceSettings
      <$> o .: "url"
      <*> o .: "model_id"
      <*> o .:? "max_input_tokens"
      <*> o .:? "rate_limit"
      <*> o .:? "similarity"

-- | @service_settings@ for an OpenShift AI inference endpoint. The
-- @api_key@ is wrapped in 'SecretText' so 'show' never leaks it.
data OpenShiftAiServiceSettings = OpenShiftAiServiceSettings
  { openshiftaissApiKey :: Maybe SecretText,
    openshiftaissUrl :: Text,
    openshiftaissMaxInputTokens :: Maybe Int,
    openshiftaissModelId :: Maybe Text,
    openshiftaissRateLimit :: Maybe RateLimit,
    openshiftaissSimilarity :: Maybe Similarity
  }
  deriving stock (Eq, Show)

instance ToJSON OpenShiftAiServiceSettings where
  toJSON OpenShiftAiServiceSettings {..} =
    omitNulls
      [ "api_key" .= openshiftaissApiKey,
        "url" .= openshiftaissUrl,
        "max_input_tokens" .= openshiftaissMaxInputTokens,
        "model_id" .= openshiftaissModelId,
        "rate_limit" .= openshiftaissRateLimit,
        "similarity" .= openshiftaissSimilarity
      ]

instance FromJSON OpenShiftAiServiceSettings where
  parseJSON = withObject "OpenShiftAiServiceSettings" $ \o ->
    OpenShiftAiServiceSettings
      <$> o .:? "api_key"
      <*> o .: "url"
      <*> o .:? "max_input_tokens"
      <*> o .:? "model_id"
      <*> o .:? "rate_limit"
      <*> o .:? "similarity"

-- | @task_settings@ for an OpenShift AI inference endpoint.
data OpenShiftAiTaskSettings = OpenShiftAiTaskSettings
  { openshiftAiTsReturnDocuments :: Maybe Bool,
    openshiftAiTsTopN :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON OpenShiftAiTaskSettings where
  toJSON OpenShiftAiTaskSettings {..} =
    omitNulls
      [ "return_documents" .= openshiftAiTsReturnDocuments,
        "top_n" .= openshiftAiTsTopN
      ]

instance FromJSON OpenShiftAiTaskSettings where
  parseJSON = withObject "OpenShiftAiTaskSettings" $ \o ->
    OpenShiftAiTaskSettings
      <$> o .:? "return_documents"
      <*> o .:? "top_n"

-- | @service_settings@ for a VoyageAI inference endpoint.
data VoyageAiServiceSettings = VoyageAiServiceSettings
  { voyageaissModelId :: Text,
    voyageaissDimensions :: Maybe Int,
    voyageaissEmbeddingType :: Maybe JinaAiElementType,
    voyageaissRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON VoyageAiServiceSettings where
  toJSON VoyageAiServiceSettings {..} =
    omitNulls
      [ "model_id" .= voyageaissModelId,
        "dimensions" .= voyageaissDimensions,
        "embedding_type" .= voyageaissEmbeddingType,
        "rate_limit" .= voyageaissRateLimit
      ]

instance FromJSON VoyageAiServiceSettings where
  parseJSON = withObject "VoyageAiServiceSettings" $ \o ->
    VoyageAiServiceSettings
      <$> o .: "model_id"
      <*> o .:? "dimensions"
      <*> o .:? "embedding_type"
      <*> o .:? "rate_limit"

-- | @task_settings@ for a VoyageAI inference endpoint.
data VoyageAiTaskSettings = VoyageAiTaskSettings
  { voyageAiTsInputType :: Maybe Text,
    voyageAiTsReturnDocuments :: Maybe Bool,
    voyageAiTsTopK :: Maybe Int,
    voyageAiTsTruncation :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON VoyageAiTaskSettings where
  toJSON VoyageAiTaskSettings {..} =
    omitNulls
      [ "input_type" .= voyageAiTsInputType,
        "return_documents" .= voyageAiTsReturnDocuments,
        "top_k" .= voyageAiTsTopK,
        "truncation" .= voyageAiTsTruncation
      ]

instance FromJSON VoyageAiTaskSettings where
  parseJSON = withObject "VoyageAiTaskSettings" $ \o ->
    VoyageAiTaskSettings
      <$> o .:? "input_type"
      <*> o .:? "return_documents"
      <*> o .:? "top_k"
      <*> o .:? "truncation"

-- | @service_settings@ for an Elasticsearch-native inference endpoint.
data ElasticsearchServiceSettings = ElasticsearchServiceSettings
  { elasticsearchssModelId :: Text,
    elasticsearchssNumThreads :: Int,
    elasticsearchssAdaptiveAllocations :: Maybe AdaptiveAllocations,
    elasticsearchssDeploymentId :: Maybe Text,
    elasticsearchssNumAllocations :: Maybe Int,
    elasticsearchssLongDocumentStrategy :: Maybe Text,
    elasticsearchssMaxChunksPerDoc :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON ElasticsearchServiceSettings where
  toJSON ElasticsearchServiceSettings {..} =
    omitNulls
      [ "model_id" .= elasticsearchssModelId,
        "num_threads" .= elasticsearchssNumThreads,
        "adaptive_allocations" .= elasticsearchssAdaptiveAllocations,
        "deployment_id" .= elasticsearchssDeploymentId,
        "num_allocations" .= elasticsearchssNumAllocations,
        "long_document_strategy" .= elasticsearchssLongDocumentStrategy,
        "max_chunks_per_doc" .= elasticsearchssMaxChunksPerDoc
      ]

instance FromJSON ElasticsearchServiceSettings where
  parseJSON = withObject "ElasticsearchServiceSettings" $ \o ->
    ElasticsearchServiceSettings
      <$> o .: "model_id"
      <*> o .: "num_threads"
      <*> o .:? "adaptive_allocations"
      <*> o .:? "deployment_id"
      <*> o .:? "num_allocations"
      <*> o .:? "long_document_strategy"
      <*> o .:? "max_chunks_per_doc"

-- | @task_settings@ for an Elasticsearch-native inference endpoint.
data ElasticsearchTaskSettings = ElasticsearchTaskSettings
  { elasticsearchTsReturnDocuments :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON ElasticsearchTaskSettings where
  toJSON ElasticsearchTaskSettings {..} =
    omitNulls ["return_documents" .= elasticsearchTsReturnDocuments]

instance FromJSON ElasticsearchTaskSettings where
  parseJSON = withObject "ElasticsearchTaskSettings" $ \o ->
    ElasticsearchTaskSettings <$> o .:? "return_documents"

-- | @service_settings@ for an AlibabaCloud AI Search inference endpoint.
-- The @api_key@ is wrapped in 'SecretText' so 'show' never leaks it.
data AlibabaCloudServiceSettings = AlibabaCloudServiceSettings
  { alibabacloudssApiKey :: Maybe SecretText,
    alibabacloudssHost :: Text,
    alibabacloudssServiceId :: Text,
    alibabacloudssWorkspace :: Text,
    alibabacloudssRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON AlibabaCloudServiceSettings where
  toJSON AlibabaCloudServiceSettings {..} =
    omitNulls
      [ "api_key" .= alibabacloudssApiKey,
        "host" .= alibabacloudssHost,
        "service_id" .= alibabacloudssServiceId,
        "workspace" .= alibabacloudssWorkspace,
        "rate_limit" .= alibabacloudssRateLimit
      ]

instance FromJSON AlibabaCloudServiceSettings where
  parseJSON = withObject "AlibabaCloudServiceSettings" $ \o ->
    AlibabaCloudServiceSettings
      <$> o .:? "api_key"
      <*> o .: "host"
      <*> o .: "service_id"
      <*> o .: "workspace"
      <*> o .:? "rate_limit"

-- | @task_settings@ for an AlibabaCloud AI Search inference endpoint.
data AlibabaCloudTaskSettings = AlibabaCloudTaskSettings
  { alibabaCloudTsInputType :: Maybe Text,
    alibabaCloudTsReturnToken :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON AlibabaCloudTaskSettings where
  toJSON AlibabaCloudTaskSettings {..} =
    omitNulls
      [ "input_type" .= alibabaCloudTsInputType,
        "return_token" .= alibabaCloudTsReturnToken
      ]

instance FromJSON AlibabaCloudTaskSettings where
  parseJSON = withObject "AlibabaCloudTaskSettings" $ \o ->
    AlibabaCloudTaskSettings
      <$> o .:? "input_type"
      <*> o .:? "return_token"

-- | @service_settings@ for an Amazon Bedrock inference endpoint. The
-- AWS @access_key@ and @secret_key@ are wrapped in 'SecretText' so
-- 'show' never leaks them.
data AmazonBedrockServiceSettings = AmazonBedrockServiceSettings
  { amazonbedrockssAccessKey :: SecretText,
    amazonbedrockssModel :: Text,
    amazonbedrockssRegion :: Text,
    amazonbedrockssSecretKey :: SecretText,
    amazonbedrockssProvider :: Maybe Text,
    amazonbedrockssRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON AmazonBedrockServiceSettings where
  toJSON AmazonBedrockServiceSettings {..} =
    omitNulls
      [ "access_key" .= amazonbedrockssAccessKey,
        "model" .= amazonbedrockssModel,
        "region" .= amazonbedrockssRegion,
        "secret_key" .= amazonbedrockssSecretKey,
        "provider" .= amazonbedrockssProvider,
        "rate_limit" .= amazonbedrockssRateLimit
      ]

instance FromJSON AmazonBedrockServiceSettings where
  parseJSON = withObject "AmazonBedrockServiceSettings" $ \o ->
    AmazonBedrockServiceSettings
      <$> o .: "access_key"
      <*> o .: "model"
      <*> o .: "region"
      <*> o .: "secret_key"
      <*> o .:? "provider"
      <*> o .:? "rate_limit"

-- | @task_settings@ for an Amazon Bedrock inference endpoint.
data AmazonBedrockTaskSettings = AmazonBedrockTaskSettings
  { amazonBedrockTsMaxNewTokens :: Maybe Int,
    amazonBedrockTsTemperature :: Maybe Double,
    amazonBedrockTsTopK :: Maybe Int,
    amazonBedrockTsTopP :: Maybe Double
  }
  deriving stock (Eq, Show)

instance ToJSON AmazonBedrockTaskSettings where
  toJSON AmazonBedrockTaskSettings {..} =
    omitNulls
      [ "max_new_tokens" .= amazonBedrockTsMaxNewTokens,
        "temperature" .= amazonBedrockTsTemperature,
        "top_k" .= amazonBedrockTsTopK,
        "top_p" .= amazonBedrockTsTopP
      ]

instance FromJSON AmazonBedrockTaskSettings where
  parseJSON = withObject "AmazonBedrockTaskSettings" $ \o ->
    AmazonBedrockTaskSettings
      <$> o .:? "max_new_tokens"
      <*> o .:? "temperature"
      <*> o .:? "top_k"
      <*> o .:? "top_p"

-- | @service_settings@ for an Amazon SageMaker inference endpoint.
-- The AWS @access_key@ and @secret_key@ are wrapped in 'SecretText'
-- so 'show' never leaks them.
data AmazonSageMakerServiceSettings = AmazonSageMakerServiceSettings
  { amazonsagemakerssAccessKey :: SecretText,
    amazonsagemakerssEndpointName :: Text,
    amazonsagemakerssApi :: AmazonSageMakerApi,
    amazonsagemakerssRegion :: Text,
    amazonsagemakerssSecretKey :: SecretText,
    amazonsagemakerssSimilarity :: Maybe Similarity,
    amazonsagemakerssElementType :: Maybe AmazonSageMakerElementType,
    amazonsagemakerssTargetModel :: Maybe Text,
    amazonsagemakerssTargetContainerHostname :: Maybe Text,
    amazonsagemakerssInferenceComponentName :: Maybe Text,
    amazonsagemakerssBatchSize :: Maybe Int,
    amazonsagemakerssDimensions :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON AmazonSageMakerServiceSettings where
  toJSON AmazonSageMakerServiceSettings {..} =
    omitNulls
      [ "access_key" .= amazonsagemakerssAccessKey,
        "endpoint_name" .= amazonsagemakerssEndpointName,
        "api" .= amazonsagemakerssApi,
        "region" .= amazonsagemakerssRegion,
        "secret_key" .= amazonsagemakerssSecretKey,
        "similarity" .= amazonsagemakerssSimilarity,
        "element_type" .= amazonsagemakerssElementType,
        "target_model" .= amazonsagemakerssTargetModel,
        "target_container_hostname" .= amazonsagemakerssTargetContainerHostname,
        "inference_component_name" .= amazonsagemakerssInferenceComponentName,
        "batch_size" .= amazonsagemakerssBatchSize,
        "dimensions" .= amazonsagemakerssDimensions
      ]

instance FromJSON AmazonSageMakerServiceSettings where
  parseJSON = withObject "AmazonSageMakerServiceSettings" $ \o ->
    AmazonSageMakerServiceSettings
      <$> o .: "access_key"
      <*> o .: "endpoint_name"
      <*> o .: "api"
      <*> o .: "region"
      <*> o .: "secret_key"
      <*> o .:? "similarity"
      <*> o .:? "element_type"
      <*> o .:? "target_model"
      <*> o .:? "target_container_hostname"
      <*> o .:? "inference_component_name"
      <*> o .:? "batch_size"
      <*> o .:? "dimensions"

-- | @task_settings@ for an Amazon SageMaker inference endpoint.
data AmazonSageMakerTaskSettings = AmazonSageMakerTaskSettings
  { amazonSageMakerTsCustomAttributes :: Maybe Text,
    amazonSageMakerTsEnableExplanations :: Maybe Text,
    amazonSageMakerTsInferenceId :: Maybe Text,
    amazonSageMakerTsSessionId :: Maybe Text,
    amazonSageMakerTsTargetVariant :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON AmazonSageMakerTaskSettings where
  toJSON AmazonSageMakerTaskSettings {..} =
    omitNulls
      [ "custom_attributes" .= amazonSageMakerTsCustomAttributes,
        "enable_explanations" .= amazonSageMakerTsEnableExplanations,
        "inference_id" .= amazonSageMakerTsInferenceId,
        "session_id" .= amazonSageMakerTsSessionId,
        "target_variant" .= amazonSageMakerTsTargetVariant
      ]

instance FromJSON AmazonSageMakerTaskSettings where
  parseJSON = withObject "AmazonSageMakerTaskSettings" $ \o ->
    AmazonSageMakerTaskSettings
      <$> o .:? "custom_attributes"
      <*> o .:? "enable_explanations"
      <*> o .:? "inference_id"
      <*> o .:? "session_id"
      <*> o .:? "target_variant"

-- | @service_settings@ for an Azure AI studio inference endpoint. The
-- @api_key@ is wrapped in 'SecretText' so 'show' never leaks it.
data AzureAiStudioServiceSettings = AzureAiStudioServiceSettings
  { azureaistudiossApiKey :: Maybe SecretText,
    azureaistudiossEndpointType :: Text,
    azureaistudiossTarget :: Text,
    azureaistudiossProvider :: Text,
    azureaistudiossRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON AzureAiStudioServiceSettings where
  toJSON AzureAiStudioServiceSettings {..} =
    omitNulls
      [ "api_key" .= azureaistudiossApiKey,
        "endpoint_type" .= azureaistudiossEndpointType,
        "target" .= azureaistudiossTarget,
        "provider" .= azureaistudiossProvider,
        "rate_limit" .= azureaistudiossRateLimit
      ]

instance FromJSON AzureAiStudioServiceSettings where
  parseJSON = withObject "AzureAiStudioServiceSettings" $ \o ->
    AzureAiStudioServiceSettings
      <$> o .:? "api_key"
      <*> o .: "endpoint_type"
      <*> o .: "target"
      <*> o .: "provider"
      <*> o .:? "rate_limit"

-- | @task_settings@ for an Azure AI studio inference endpoint.
data AzureAiStudioTaskSettings = AzureAiStudioTaskSettings
  { azureAiStudioTsDoSample :: Maybe Double,
    azureAiStudioTsMaxNewTokens :: Maybe Int,
    azureAiStudioTsReturnDocuments :: Maybe Bool,
    azureAiStudioTsTemperature :: Maybe Double,
    azureAiStudioTsTopN :: Maybe Int,
    azureAiStudioTsTopP :: Maybe Double,
    azureAiStudioTsUser :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON AzureAiStudioTaskSettings where
  toJSON AzureAiStudioTaskSettings {..} =
    omitNulls
      [ "do_sample" .= azureAiStudioTsDoSample,
        "max_new_tokens" .= azureAiStudioTsMaxNewTokens,
        "return_documents" .= azureAiStudioTsReturnDocuments,
        "temperature" .= azureAiStudioTsTemperature,
        "top_n" .= azureAiStudioTsTopN,
        "top_p" .= azureAiStudioTsTopP,
        "user" .= azureAiStudioTsUser
      ]

instance FromJSON AzureAiStudioTaskSettings where
  parseJSON = withObject "AzureAiStudioTaskSettings" $ \o ->
    AzureAiStudioTaskSettings
      <$> o .:? "do_sample"
      <*> o .:? "max_new_tokens"
      <*> o .:? "return_documents"
      <*> o .:? "temperature"
      <*> o .:? "top_n"
      <*> o .:? "top_p"
      <*> o .:? "user"

-- | @service_settings@ for an Azure OpenAI inference endpoint. The
-- @api_key@ and @client_secret@ are wrapped in 'SecretText' so 'show'
-- never leaks them.
data AzureOpenAiServiceSettings = AzureOpenAiServiceSettings
  { azureopenaissApiVersion :: Text,
    azureopenaissDeploymentId :: Text,
    azureopenaissResourceName :: Text,
    azureopenaissApiKey :: Maybe SecretText,
    azureopenaissClientId :: Maybe Text,
    azureopenaissClientSecret :: Maybe SecretText,
    azureopenaissEntraId :: Maybe Text,
    azureopenaissRateLimit :: Maybe RateLimit,
    azureopenaissScopes :: Maybe [Text],
    azureopenaissTenantId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON AzureOpenAiServiceSettings where
  toJSON AzureOpenAiServiceSettings {..} =
    omitNulls
      [ "api_version" .= azureopenaissApiVersion,
        "deployment_id" .= azureopenaissDeploymentId,
        "resource_name" .= azureopenaissResourceName,
        "api_key" .= azureopenaissApiKey,
        "client_id" .= azureopenaissClientId,
        "client_secret" .= azureopenaissClientSecret,
        "entra_id" .= azureopenaissEntraId,
        "rate_limit" .= azureopenaissRateLimit,
        "scopes" .= azureopenaissScopes,
        "tenant_id" .= azureopenaissTenantId
      ]

instance FromJSON AzureOpenAiServiceSettings where
  parseJSON = withObject "AzureOpenAiServiceSettings" $ \o ->
    AzureOpenAiServiceSettings
      <$> o .: "api_version"
      <*> o .: "deployment_id"
      <*> o .: "resource_name"
      <*> o .:? "api_key"
      <*> o .:? "client_id"
      <*> o .:? "client_secret"
      <*> o .:? "entra_id"
      <*> o .:? "rate_limit"
      <*> o .:? "scopes"
      <*> o .:? "tenant_id"

-- | @task_settings@ for an Azure OpenAI inference endpoint (OpenAI-style
-- @user@ \/ @headers@).
data AzureOpenAiTaskSettings = AzureOpenAiTaskSettings
  { azureOpenAiTsUser :: Maybe Text,
    azureOpenAiTsHeaders :: Maybe (M.Map Text Text)
  }
  deriving stock (Eq, Show)

instance ToJSON AzureOpenAiTaskSettings where
  toJSON AzureOpenAiTaskSettings {..} =
    omitNulls
      [ "user" .= azureOpenAiTsUser,
        "headers" .= azureOpenAiTsHeaders
      ]

instance FromJSON AzureOpenAiTaskSettings where
  parseJSON = withObject "AzureOpenAiTaskSettings" $ \o ->
    AzureOpenAiTaskSettings
      <$> o .:? "user"
      <*> o .:? "headers"

-- | @service_settings@ for a custom (user-defined) inference endpoint. The
-- @request@, @response@ and @secret_parameters@ sub-objects are deeply
-- nested adapter configurations (@CustomRequestParams@ /
-- @CustomResponseParams@ / a secret map in the OpenAPI spec); they are
-- modelled here as opaque JSON 'Value's so callers can supply any valid
-- adapter shape without a dedicated record per sub-field. The
-- @secret_parameters@ blob is wrapped in 'SecretValue' so 'show' never
-- leaks it (it carries arbitrary provider credentials).
data CustomServiceSettings = CustomServiceSettings
  { customssRequest :: Value,
    customssResponse :: Value,
    customssSecretParameters :: SecretValue,
    customssBatchSize :: Maybe Int,
    customssHeaders :: Maybe Value,
    customssInputType :: Maybe Value,
    customssQueryParameters :: Maybe Value,
    customssUrl :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON CustomServiceSettings where
  toJSON CustomServiceSettings {..} =
    omitNulls
      [ "request" .= customssRequest,
        "response" .= customssResponse,
        "secret_parameters" .= customssSecretParameters,
        "batch_size" .= customssBatchSize,
        "headers" .= customssHeaders,
        "input_type" .= customssInputType,
        "query_parameters" .= customssQueryParameters,
        "url" .= customssUrl
      ]

instance FromJSON CustomServiceSettings where
  parseJSON = withObject "CustomServiceSettings" $ \o ->
    CustomServiceSettings
      <$> o .: "request"
      <*> o .: "response"
      <*> o .: "secret_parameters"
      <*> o .:? "batch_size"
      <*> o .:? "headers"
      <*> o .:? "input_type"
      <*> o .:? "query_parameters"
      <*> o .:? "url"

-- | @task_settings@ for a custom inference endpoint.
newtype CustomTaskSettings = CustomTaskSettings
  { customTsParameters :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON CustomTaskSettings where
  toJSON CustomTaskSettings {..} =
    omitNulls ["parameters" .= customTsParameters]

instance FromJSON CustomTaskSettings where
  parseJSON = withObject "CustomTaskSettings" $ \o ->
    CustomTaskSettings <$> o .:? "parameters"

-- | @service_settings@ for a Watsonx inference endpoint. The @api_key@
-- is wrapped in 'SecretText' so 'show' never leaks it.
data WatsonxServiceSettings = WatsonxServiceSettings
  { watsonxssApiKey :: Maybe SecretText,
    watsonxssApiVersion :: Text,
    watsonxssModelId :: Text,
    watsonxssProjectId :: Text,
    watsonxssUrl :: Text,
    watsonxssRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON WatsonxServiceSettings where
  toJSON WatsonxServiceSettings {..} =
    omitNulls
      [ "api_key" .= watsonxssApiKey,
        "api_version" .= watsonxssApiVersion,
        "model_id" .= watsonxssModelId,
        "project_id" .= watsonxssProjectId,
        "url" .= watsonxssUrl,
        "rate_limit" .= watsonxssRateLimit
      ]

instance FromJSON WatsonxServiceSettings where
  parseJSON = withObject "WatsonxServiceSettings" $ \o ->
    WatsonxServiceSettings
      <$> o .:? "api_key"
      <*> o .: "api_version"
      <*> o .: "model_id"
      <*> o .: "project_id"
      <*> o .: "url"
      <*> o .:? "rate_limit"

-- | @chunking_settings@ shared by every inference endpoint.
data ChunkingSettings = ChunkingSettings
  { csMaxChunkSize :: Maybe Int,
    csOverlap :: Maybe Int,
    csSentenceOverlap :: Maybe Int,
    csSeparatorGroup :: Maybe Text,
    csSeparators :: Maybe [Text],
    csStrategy :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON ChunkingSettings where
  toJSON ChunkingSettings {..} =
    omitNulls
      [ "max_chunk_size" .= csMaxChunkSize,
        "overlap" .= csOverlap,
        "sentence_overlap" .= csSentenceOverlap,
        "separator_group" .= csSeparatorGroup,
        "separators" .= csSeparators,
        "strategy" .= csStrategy
      ]

instance FromJSON ChunkingSettings where
  parseJSON = withObject "ChunkingSettings" $ \o ->
    ChunkingSettings
      <$> o .:? "max_chunk_size"
      <*> o .:? "overlap"
      <*> o .:? "sentence_overlap"
      <*> o .:? "separator_group"
      <*> o .:? "separators"
      <*> o .:? "strategy"

chunkingSettingsMaxChunkSizeLens :: Lens' ChunkingSettings (Maybe Int)
chunkingSettingsMaxChunkSizeLens =
  lens csMaxChunkSize (\x y -> x {csMaxChunkSize = y})

chunkingSettingsOverlapLens :: Lens' ChunkingSettings (Maybe Int)
chunkingSettingsOverlapLens = lens csOverlap (\x y -> x {csOverlap = y})

chunkingSettingsSentenceOverlapLens :: Lens' ChunkingSettings (Maybe Int)
chunkingSettingsSentenceOverlapLens =
  lens csSentenceOverlap (\x y -> x {csSentenceOverlap = y})

chunkingSettingsSeparatorGroupLens :: Lens' ChunkingSettings (Maybe Text)
chunkingSettingsSeparatorGroupLens =
  lens csSeparatorGroup (\x y -> x {csSeparatorGroup = y})

chunkingSettingsSeparatorsLens :: Lens' ChunkingSettings (Maybe [Text])
chunkingSettingsSeparatorsLens =
  lens csSeparators (\x y -> x {csSeparators = y})

chunkingSettingsStrategyLens :: Lens' ChunkingSettings (Maybe Text)
chunkingSettingsStrategyLens = lens csStrategy (\x y -> x {csStrategy = y})

-- | Provider-specific configuration. Each constructor wraps the typed
-- @service_settings@ (and, where the provider defines one, @task_settings@)
-- for one of the inference services documented at
-- <https://www.elastic.co/docs/api/doc/elasticsearch/group/endpoint-inference>.
--
-- The 'GenericProvider' constructor is an escape hatch for services not
-- individually typed (or for forward compatibility with providers
-- introduced after this binding was written): supply the raw @service@
-- name and the @service_settings@ \/ @task_settings@ payloads as opaque
-- JSON.
data InferenceProvider
  = OpenAIProvider OpenAIServiceSettings (Maybe OpenAITaskSettings)
  | CohereProvider CohereServiceSettings (Maybe CohereTaskSettings)
  | ElserProvider ElserServiceSettings
  | Ai21Provider Ai21ServiceSettings
  | MistralProvider MistralServiceSettings
  | AnthropicProvider AnthropicServiceSettings (Maybe AnthropicTaskSettings)
  | DeepSeekProvider DeepSeekServiceSettings
  | NvidiaProvider NvidiaServiceSettings (Maybe NvidiaTaskSettings)
  | ContextualAiProvider ContextualAiServiceSettings (Maybe ContextualAiTaskSettings)
  | FireworksAiProvider FireworksAiServiceSettings (Maybe FireworksAiTaskSettings)
  | GoogleAiStudioProvider GoogleAiStudioServiceSettings
  | GoogleVertexAiProvider GoogleVertexAiServiceSettings (Maybe GoogleVertexAiTaskSettings)
  | GroqProvider GroqServiceSettings
  | HuggingFaceProvider HuggingFaceServiceSettings (Maybe HuggingFaceTaskSettings)
  | JinaAiProvider JinaAiServiceSettings (Maybe JinaAiTaskSettings)
  | LlamaProvider LlamaServiceSettings
  | OpenShiftAiProvider OpenShiftAiServiceSettings (Maybe OpenShiftAiTaskSettings)
  | VoyageAiProvider VoyageAiServiceSettings (Maybe VoyageAiTaskSettings)
  | ElasticsearchProvider ElasticsearchServiceSettings (Maybe ElasticsearchTaskSettings)
  | AlibabaCloudProvider AlibabaCloudServiceSettings (Maybe AlibabaCloudTaskSettings)
  | AmazonBedrockProvider AmazonBedrockServiceSettings (Maybe AmazonBedrockTaskSettings)
  | AmazonSageMakerProvider AmazonSageMakerServiceSettings (Maybe AmazonSageMakerTaskSettings)
  | AzureAiStudioProvider AzureAiStudioServiceSettings (Maybe AzureAiStudioTaskSettings)
  | AzureOpenAiProvider AzureOpenAiServiceSettings (Maybe AzureOpenAiTaskSettings)
  | CustomProvider CustomServiceSettings (Maybe CustomTaskSettings)
  | WatsonxProvider WatsonxServiceSettings
  | GenericProvider Text Value (Maybe Value)
  deriving stock (Eq, Show)

-- | The wire value of the @service@ field for a provider.
providerService :: InferenceProvider -> Text
providerService = \case
  OpenAIProvider _ _ -> "openai"
  CohereProvider _ _ -> "cohere"
  ElserProvider _ -> "elser"
  Ai21Provider _ -> "ai21"
  MistralProvider _ -> "mistral"
  AnthropicProvider _ _ -> "anthropic"
  DeepSeekProvider _ -> "deepseek"
  NvidiaProvider _ _ -> "nvidia"
  ContextualAiProvider _ _ -> "contextualai"
  FireworksAiProvider _ _ -> "fireworksai"
  GoogleAiStudioProvider _ -> "googleaistudio"
  GoogleVertexAiProvider _ _ -> "googlevertexai"
  GroqProvider _ -> "groq"
  HuggingFaceProvider _ _ -> "hugging_face"
  JinaAiProvider _ _ -> "jinaai"
  LlamaProvider _ -> "llama"
  OpenShiftAiProvider _ _ -> "openshift_ai"
  VoyageAiProvider _ _ -> "voyageai"
  ElasticsearchProvider _ _ -> "elasticsearch"
  AlibabaCloudProvider _ _ -> "alibabacloud-ai-search"
  AmazonBedrockProvider _ _ -> "amazonbedrock"
  AmazonSageMakerProvider _ _ -> "amazon_sagemaker"
  AzureAiStudioProvider _ _ -> "azureaistudio"
  AzureOpenAiProvider _ _ -> "azureopenai"
  CustomProvider _ _ -> "custom"
  WatsonxProvider _ -> "watsonxai"
  GenericProvider svc _ _ -> svc

providerServiceSettings :: InferenceProvider -> Value
providerServiceSettings = \case
  OpenAIProvider ss _ -> toJSON ss
  CohereProvider ss _ -> toJSON ss
  ElserProvider ss -> toJSON ss
  Ai21Provider ss -> toJSON ss
  MistralProvider ss -> toJSON ss
  AnthropicProvider ss _ -> toJSON ss
  DeepSeekProvider ss -> toJSON ss
  NvidiaProvider ss _ -> toJSON ss
  ContextualAiProvider ss _ -> toJSON ss
  FireworksAiProvider ss _ -> toJSON ss
  GoogleAiStudioProvider ss -> toJSON ss
  GoogleVertexAiProvider ss _ -> toJSON ss
  GroqProvider ss -> toJSON ss
  HuggingFaceProvider ss _ -> toJSON ss
  JinaAiProvider ss _ -> toJSON ss
  LlamaProvider ss -> toJSON ss
  OpenShiftAiProvider ss _ -> toJSON ss
  VoyageAiProvider ss _ -> toJSON ss
  ElasticsearchProvider ss _ -> toJSON ss
  AlibabaCloudProvider ss _ -> toJSON ss
  AmazonBedrockProvider ss _ -> toJSON ss
  AmazonSageMakerProvider ss _ -> toJSON ss
  AzureAiStudioProvider ss _ -> toJSON ss
  AzureOpenAiProvider ss _ -> toJSON ss
  CustomProvider ss _ -> toJSON ss
  WatsonxProvider ss -> toJSON ss
  GenericProvider _ ss _ -> ss

providerTaskSettings :: InferenceProvider -> Maybe Value
providerTaskSettings = \case
  OpenAIProvider _ ts -> toJSON <$> ts
  CohereProvider _ ts -> toJSON <$> ts
  ElserProvider _ -> Nothing
  Ai21Provider _ -> Nothing
  MistralProvider _ -> Nothing
  AnthropicProvider _ ts -> toJSON <$> ts
  DeepSeekProvider _ -> Nothing
  NvidiaProvider _ ts -> toJSON <$> ts
  ContextualAiProvider _ ts -> toJSON <$> ts
  FireworksAiProvider _ ts -> toJSON <$> ts
  GoogleAiStudioProvider _ -> Nothing
  GoogleVertexAiProvider _ ts -> toJSON <$> ts
  GroqProvider _ -> Nothing
  HuggingFaceProvider _ ts -> toJSON <$> ts
  JinaAiProvider _ ts -> toJSON <$> ts
  LlamaProvider _ -> Nothing
  OpenShiftAiProvider _ ts -> toJSON <$> ts
  VoyageAiProvider _ ts -> toJSON <$> ts
  ElasticsearchProvider _ ts -> toJSON <$> ts
  AlibabaCloudProvider _ ts -> toJSON <$> ts
  AmazonBedrockProvider _ ts -> toJSON <$> ts
  AmazonSageMakerProvider _ ts -> toJSON <$> ts
  AzureAiStudioProvider _ ts -> toJSON <$> ts
  AzureOpenAiProvider _ ts -> toJSON <$> ts
  CustomProvider _ ts -> toJSON <$> ts
  WatsonxProvider _ -> Nothing
  GenericProvider _ _ ts -> ts

-- | Request body for @PUT \/_inference\/{task_type}\/{inference_id}@
-- (Elasticsearch 8.12+). The 'InferenceProvider' selects the @service@,
-- @service_settings@ and @task_settings@ payloads.
data InferenceConfig = InferenceConfig
  { inferenceProvider :: InferenceProvider,
    inferenceChunkingSettings :: Maybe ChunkingSettings
  }
  deriving stock (Eq, Show)

instance ToJSON InferenceConfig where
  toJSON InferenceConfig {..} =
    omitNulls
      [ "service" .= providerService inferenceProvider,
        "service_settings" .= providerServiceSettings inferenceProvider,
        "task_settings" .= providerTaskSettings inferenceProvider,
        "chunking_settings" .= inferenceChunkingSettings
      ]

instance FromJSON InferenceConfig where
  parseJSON = withObject "InferenceConfig" $ \o -> do
    svc <- o .: "service"
    ssVal <- o .: "service_settings"
    tsVal <- o .:? "task_settings"
    chunking <- o .:? "chunking_settings"
    provider <- case svc of
      "openai" ->
        OpenAIProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "cohere" ->
        CohereProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "elser" -> ElserProvider <$> parseJSON ssVal
      "ai21" -> Ai21Provider <$> parseJSON ssVal
      "mistral" -> MistralProvider <$> parseJSON ssVal
      "anthropic" ->
        AnthropicProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "deepseek" -> DeepSeekProvider <$> parseJSON ssVal
      "nvidia" ->
        NvidiaProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "contextualai" ->
        ContextualAiProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "fireworksai" ->
        FireworksAiProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "googleaistudio" -> GoogleAiStudioProvider <$> parseJSON ssVal
      "googlevertexai" ->
        GoogleVertexAiProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "groq" -> GroqProvider <$> parseJSON ssVal
      "hugging_face" ->
        HuggingFaceProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "jinaai" ->
        JinaAiProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "llama" -> LlamaProvider <$> parseJSON ssVal
      "openshift_ai" ->
        OpenShiftAiProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "voyageai" ->
        VoyageAiProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "elasticsearch" ->
        ElasticsearchProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "alibabacloud-ai-search" ->
        AlibabaCloudProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "amazonbedrock" ->
        AmazonBedrockProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "amazon_sagemaker" ->
        AmazonSageMakerProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "azureaistudio" ->
        AzureAiStudioProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "azureopenai" ->
        AzureOpenAiProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "custom" ->
        CustomProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "watsonxai" -> WatsonxProvider <$> parseJSON ssVal
      other -> pure (GenericProvider other ssVal tsVal)
    pure $
      InferenceConfig
        { inferenceProvider = provider,
          inferenceChunkingSettings = chunking
        }

inferenceConfigProviderLens :: Lens' InferenceConfig InferenceProvider
inferenceConfigProviderLens =
  lens inferenceProvider (\x y -> x {inferenceProvider = y})

inferenceConfigChunkingSettingsLens :: Lens' InferenceConfig (Maybe ChunkingSettings)
inferenceConfigChunkingSettingsLens =
  lens inferenceChunkingSettings (\x y -> x {inferenceChunkingSettings = y})

-- | Response body for @PUT \/_inference\/{task_type}\/{inference_id}@. The
-- server echoes the request and adds @inference_id@ and @task_type@.
-- @service_settings@, @task_settings@ and @chunking_settings@ are decoded as
-- opaque values because their shape depends on the provider.
data InferencePutResponse = InferencePutResponse
  { iprInferenceId :: Text,
    iprTaskType :: TaskType,
    iprService :: Text,
    iprServiceSettings :: Maybe Value,
    iprTaskSettings :: Maybe Value,
    iprChunkingSettings :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON InferencePutResponse where
  toJSON InferencePutResponse {..} =
    omitNulls
      [ "inference_id" .= iprInferenceId,
        "task_type" .= iprTaskType,
        "service" .= iprService,
        "service_settings" .= iprServiceSettings,
        "task_settings" .= iprTaskSettings,
        "chunking_settings" .= iprChunkingSettings
      ]

instance FromJSON InferencePutResponse where
  parseJSON = withObject "InferencePutResponse" $ \o ->
    InferencePutResponse
      <$> o .: "inference_id"
      <*> o .: "task_type"
      <*> o .: "service"
      <*> o .:? "service_settings"
      <*> o .:? "task_settings"
      <*> o .:? "chunking_settings"

inferencePutResponseInferenceIdLens :: Lens' InferencePutResponse Text
inferencePutResponseInferenceIdLens =
  lens iprInferenceId (\x y -> x {iprInferenceId = y})

inferencePutResponseTaskTypeLens :: Lens' InferencePutResponse TaskType
inferencePutResponseTaskTypeLens =
  lens iprTaskType (\x y -> x {iprTaskType = y})

inferencePutResponseServiceLens :: Lens' InferencePutResponse Text
inferencePutResponseServiceLens =
  lens iprService (\x y -> x {iprService = y})

inferencePutResponseServiceSettingsLens :: Lens' InferencePutResponse (Maybe Value)
inferencePutResponseServiceSettingsLens =
  lens iprServiceSettings (\x y -> x {iprServiceSettings = y})

inferencePutResponseTaskSettingsLens :: Lens' InferencePutResponse (Maybe Value)
inferencePutResponseTaskSettingsLens =
  lens iprTaskSettings (\x y -> x {iprTaskSettings = y})

inferencePutResponseChunkingSettingsLens :: Lens' InferencePutResponse (Maybe Value)
inferencePutResponseChunkingSettingsLens =
  lens iprChunkingSettings (\x y -> x {iprChunkingSettings = y})

-- | Request body for @POST \/_inference\/{task_type}\/{inference_id}@
-- (run inference). @input@ is always rendered as a JSON array; for a single
-- input string the server accepts a one-element array for every task type.
data InferenceInput = InferenceInput
  { iiInput :: [Text],
    iiQuery :: Maybe Text,
    iiInputType :: Maybe Text,
    iiTaskSettings :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON InferenceInput where
  toJSON InferenceInput {..} =
    object $
      ("input" .= iiInput)
        : catMaybes
          [ ("query" .=) <$> iiQuery,
            ("input_type" .=) <$> iiInputType,
            ("task_settings" .=) <$> iiTaskSettings
          ]

instance FromJSON InferenceInput where
  parseJSON = withObject "InferenceInput" $ \o ->
    InferenceInput
      <$> o .: "input"
      <*> o .:? "query"
      <*> o .:? "input_type"
      <*> o .:? "task_settings"

inferenceInputInputLens :: Lens' InferenceInput [Text]
inferenceInputInputLens = lens iiInput (\x y -> x {iiInput = y})

inferenceInputQueryLens :: Lens' InferenceInput (Maybe Text)
inferenceInputQueryLens = lens iiQuery (\x y -> x {iiQuery = y})

inferenceInputInputTypeLens :: Lens' InferenceInput (Maybe Text)
inferenceInputInputTypeLens = lens iiInputType (\x y -> x {iiInputType = y})

inferenceInputTaskSettingsLens :: Lens' InferenceInput (Maybe Value)
inferenceInputTaskSettingsLens =
  lens iiTaskSettings (\x y -> x {iiTaskSettings = y})

-- | A single chat message in a 'ChatCompletionRequest'. @content@ is
-- deliberately opaque ('Value') because Elasticsearch accepts either a
-- plain string or an array of typed content objects
-- (e.g. @{"type":"text","text":"..."}@) depending on the model and task.
-- It is optional because assistant messages that carry @tool_calls@ may
-- omit it.
--
-- The remaining optional fields (@tool_call_id@, @tool_calls@,
-- @reasoning@, @reasoning_details@) mirror the @Message@ OpenAPI schema.
data ChatMessage = ChatMessage
  { cmRole :: Text,
    cmContent :: Maybe Value,
    cmToolCallId :: Maybe Text,
    cmToolCalls :: Maybe Value,
    cmReasoning :: Maybe Value,
    cmReasoningDetails :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON ChatMessage where
  toJSON ChatMessage {..} =
    omitNulls
      [ "role" .= cmRole,
        "content" .= cmContent,
        "tool_call_id" .= cmToolCallId,
        "tool_calls" .= cmToolCalls,
        "reasoning" .= cmReasoning,
        "reasoning_details" .= cmReasoningDetails
      ]

instance FromJSON ChatMessage where
  parseJSON = withObject "ChatMessage" $ \o ->
    ChatMessage
      <$> o .: "role"
      <*> o .:? "content"
      <*> o .:? "tool_call_id"
      <*> o .:? "tool_calls"
      <*> o .:? "reasoning"
      <*> o .:? "reasoning_details"

chatMessageRoleLens :: Lens' ChatMessage Text
chatMessageRoleLens = lens cmRole (\x y -> x {cmRole = y})

chatMessageContentLens :: Lens' ChatMessage (Maybe Value)
chatMessageContentLens = lens cmContent (\x y -> x {cmContent = y})

chatMessageToolCallIdLens :: Lens' ChatMessage (Maybe Text)
chatMessageToolCallIdLens = lens cmToolCallId (\x y -> x {cmToolCallId = y})

chatMessageToolCallsLens :: Lens' ChatMessage (Maybe Value)
chatMessageToolCallsLens = lens cmToolCalls (\x y -> x {cmToolCalls = y})

chatMessageReasoningLens :: Lens' ChatMessage (Maybe Value)
chatMessageReasoningLens = lens cmReasoning (\x y -> x {cmReasoning = y})

chatMessageReasoningDetailsLens :: Lens' ChatMessage (Maybe Value)
chatMessageReasoningDetailsLens =
  lens cmReasoningDetails (\x y -> x {cmReasoningDetails = y})

-- | Request body for the streaming chat-completion endpoint
-- @POST \/_inference\/chat_completion\/{inference_id}\/_stream@. Mirrors
-- the @RequestChatCompletion@ OpenAPI schema: a non-empty list of
-- 'ChatMessage's and the top-level parameters the server accepts.
--
-- The spec defines @messages@ as required and every other field as
-- optional. Fields with complex or provider-dependent shapes (@reasoning@,
-- @stop@, @tool_choice@, @tools@) are typed as opaque 'Value's so callers
-- can supply any valid JSON without a dedicated record per sub-shape.
data ChatCompletionRequest = ChatCompletionRequest
  { ccrMessages :: [ChatMessage],
    ccrModel :: Maybe Text,
    ccrMaxCompletionTokens :: Maybe Int,
    ccrReasoning :: Maybe Value,
    ccrStop :: Maybe Value,
    ccrTemperature :: Maybe Double,
    ccrToolChoice :: Maybe Value,
    ccrTools :: Maybe Value,
    ccrTopP :: Maybe Double
  }
  deriving stock (Eq, Show)

instance ToJSON ChatCompletionRequest where
  toJSON ChatCompletionRequest {..} =
    omitNulls
      [ "messages" .= ccrMessages,
        "model" .= ccrModel,
        "max_completion_tokens" .= ccrMaxCompletionTokens,
        "reasoning" .= ccrReasoning,
        "stop" .= ccrStop,
        "temperature" .= ccrTemperature,
        "tool_choice" .= ccrToolChoice,
        "tools" .= ccrTools,
        "top_p" .= ccrTopP
      ]

instance FromJSON ChatCompletionRequest where
  parseJSON = withObject "ChatCompletionRequest" $ \o ->
    ChatCompletionRequest
      <$> o .: "messages"
      <*> o .:? "model"
      <*> o .:? "max_completion_tokens"
      <*> o .:? "reasoning"
      <*> o .:? "stop"
      <*> o .:? "temperature"
      <*> o .:? "tool_choice"
      <*> o .:? "tools"
      <*> o .:? "top_p"

chatCompletionRequestMessagesLens :: Lens' ChatCompletionRequest [ChatMessage]
chatCompletionRequestMessagesLens =
  lens ccrMessages (\x y -> x {ccrMessages = y})

chatCompletionRequestModelLens :: Lens' ChatCompletionRequest (Maybe Text)
chatCompletionRequestModelLens =
  lens ccrModel (\x y -> x {ccrModel = y})

chatCompletionRequestMaxCompletionTokensLens :: Lens' ChatCompletionRequest (Maybe Int)
chatCompletionRequestMaxCompletionTokensLens =
  lens ccrMaxCompletionTokens (\x y -> x {ccrMaxCompletionTokens = y})

chatCompletionRequestReasoningLens :: Lens' ChatCompletionRequest (Maybe Value)
chatCompletionRequestReasoningLens =
  lens ccrReasoning (\x y -> x {ccrReasoning = y})

chatCompletionRequestStopLens :: Lens' ChatCompletionRequest (Maybe Value)
chatCompletionRequestStopLens =
  lens ccrStop (\x y -> x {ccrStop = y})

chatCompletionRequestTemperatureLens :: Lens' ChatCompletionRequest (Maybe Double)
chatCompletionRequestTemperatureLens =
  lens ccrTemperature (\x y -> x {ccrTemperature = y})

chatCompletionRequestToolChoiceLens :: Lens' ChatCompletionRequest (Maybe Value)
chatCompletionRequestToolChoiceLens =
  lens ccrToolChoice (\x y -> x {ccrToolChoice = y})

chatCompletionRequestToolsLens :: Lens' ChatCompletionRequest (Maybe Value)
chatCompletionRequestToolsLens =
  lens ccrTools (\x y -> x {ccrTools = y})

chatCompletionRequestTopPLens :: Lens' ChatCompletionRequest (Maybe Double)
chatCompletionRequestTopPLens =
  lens ccrTopP (\x y -> x {ccrTopP = y})

-- | Which wire key a dense embedding result arrived under. The Elasticsearch
-- inference response uses different top-level keys for the same logical
-- payload depending on the requested numeric representation
-- (@text_embedding@, @embeddings@, @*_bytes@, @*_bits@).
data EmbeddingFormat
  = FloatEmbedding
  | BytesEmbedding
  | BitsEmbedding
  deriving stock (Eq, Show, Ord, Bounded, Enum)

-- | A single dense (float-family) embedding vector.
newtype DenseEmbeddingItem = DenseEmbeddingItem
  { deiEmbedding :: [Double]
  }
  deriving stock (Eq, Show)

instance ToJSON DenseEmbeddingItem where
  toJSON DenseEmbeddingItem {..} =
    object ["embedding" .= deiEmbedding]

instance FromJSON DenseEmbeddingItem where
  parseJSON = withObject "DenseEmbeddingItem" $ \o ->
    DenseEmbeddingItem <$> o .: "embedding"

denseEmbeddingItemEmbeddingLens :: Lens' DenseEmbeddingItem [Double]
denseEmbeddingItemEmbeddingLens =
  lens deiEmbedding (\x y -> x {deiEmbedding = y})

-- | A single sparse embedding vector (ELSER-style token weights).
data SparseEmbeddingItem = SparseEmbeddingItem
  { seiIsTruncated :: Bool,
    seiEmbedding :: M.Map Text Double
  }
  deriving stock (Eq, Show)

instance ToJSON SparseEmbeddingItem where
  toJSON SparseEmbeddingItem {..} =
    object
      [ "is_truncated" .= seiIsTruncated,
        "embedding" .= seiEmbedding
      ]

instance FromJSON SparseEmbeddingItem where
  parseJSON = withObject "SparseEmbeddingItem" $ \o ->
    SparseEmbeddingItem
      <$> o .: "is_truncated"
      <*> o .: "embedding"

sparseEmbeddingItemIsTruncatedLens :: Lens' SparseEmbeddingItem Bool
sparseEmbeddingItemIsTruncatedLens =
  lens seiIsTruncated (\x y -> x {seiIsTruncated = y})

sparseEmbeddingItemEmbeddingLens :: Lens' SparseEmbeddingItem (M.Map Text Double)
sparseEmbeddingItemEmbeddingLens =
  lens seiEmbedding (\x y -> x {seiEmbedding = y})

-- | A single chat/completion result.
newtype CompletionItem = CompletionItem
  { ciResult :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON CompletionItem where
  toJSON CompletionItem {..} =
    object ["result" .= ciResult]

instance FromJSON CompletionItem where
  parseJSON = withObject "CompletionItem" $ \o ->
    CompletionItem <$> o .: "result"

completionItemResultLens :: Lens' CompletionItem Text
completionItemResultLens = lens ciResult (\x y -> x {ciResult = y})

-- | A single rerank result. @text@ is present when @return_documents@ was set
-- on the request.
data RerankItem = RerankItem
  { riIndex :: Int,
    riRelevanceScore :: Double,
    riText :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON RerankItem where
  toJSON RerankItem {..} =
    omitNulls
      [ "index" .= riIndex,
        "relevance_score" .= riRelevanceScore,
        "text" .= riText
      ]

instance FromJSON RerankItem where
  parseJSON = withObject "RerankItem" $ \o ->
    RerankItem
      <$> o .: "index"
      <*> o .: "relevance_score"
      <*> o .:? "text"

rerankItemIndexLens :: Lens' RerankItem Int
rerankItemIndexLens = lens riIndex (\x y -> x {riIndex = y})

rerankItemRelevanceScoreLens :: Lens' RerankItem Double
rerankItemRelevanceScoreLens =
  lens riRelevanceScore (\x y -> x {riRelevanceScore = y})

rerankItemTextLens :: Lens' RerankItem (Maybe Text)
rerankItemTextLens = lens riText (\x y -> x {riText = y})

-- | Response body for @POST \/_inference\/{task_type}\/{inference_id}@. The
-- Elasticsearch inference response is a single-key object whose key selects
-- the result variant (the OpenAPI schema enforces @maxProperties: 1@).
--
-- 'FromJSON' accepts both the singular (@text_embedding@) and plural
-- (@embeddings@) keys, as well as the @*_bytes@ \/ @*_bits@ numeric variants,
-- collapsing them onto 'FloatEmbedding' \/ 'BytesEmbedding' \/ 'BitsEmbedding'.
-- 'ToJSON' (used for round-tripping) emits a canonical representative key per
-- format, so encode-after-decode may normalise the key name while preserving
-- the 'EmbeddingFormat'.
data InferenceResult
  = DenseEmbeddingResult EmbeddingFormat [DenseEmbeddingItem]
  | SparseEmbeddingResult [SparseEmbeddingItem]
  | CompletionResult [CompletionItem]
  | RerankResult [RerankItem]
  deriving stock (Eq, Show)

denseResultKey :: EmbeddingFormat -> Key
denseResultKey = \case
  FloatEmbedding -> "text_embedding"
  BytesEmbedding -> "embeddings_bytes"
  BitsEmbedding -> "embeddings_bits"

instance ToJSON InferenceResult where
  toJSON = \case
    DenseEmbeddingResult fmt xs -> object [denseResultKey fmt .= xs]
    SparseEmbeddingResult xs -> object ["sparse_embedding" .= xs]
    CompletionResult xs -> object ["completion" .= xs]
    RerankResult xs -> object ["rerank" .= xs]

instance FromJSON InferenceResult where
  parseJSON = withObject "InferenceResult" $ \o -> case KM.toList o of
    [(k, v)] -> dispatch k v
    [] -> fail "InferenceResult: empty object (expected exactly one key)"
    _ -> fail "InferenceResult: expected exactly one key"
    where
      dispatch k v = case toText k of
        "text_embedding" ->
          DenseEmbeddingResult FloatEmbedding <$> parseJSON v
        "embeddings" ->
          DenseEmbeddingResult FloatEmbedding <$> parseJSON v
        "text_embedding_bytes" ->
          DenseEmbeddingResult BytesEmbedding <$> parseJSON v
        "embeddings_bytes" ->
          DenseEmbeddingResult BytesEmbedding <$> parseJSON v
        "text_embedding_bits" ->
          DenseEmbeddingResult BitsEmbedding <$> parseJSON v
        "embeddings_bits" ->
          DenseEmbeddingResult BitsEmbedding <$> parseJSON v
        "sparse_embedding" -> SparseEmbeddingResult <$> parseJSON v
        "completion" -> CompletionResult <$> parseJSON v
        "rerank" -> RerankResult <$> parseJSON v
        other ->
          fail $ "InferenceResult: unknown result key " <> T.unpack other

-- | One entry in the response of @GET \/_inference@
-- (and its @\/{task_type}@ \/ @\/{task_type}\/{inference_id}@ filter
-- variants). The Elasticsearch inference GET API returns a JSON object
-- keyed by @<task_type>\/<inference_id>@; this type is the decoded form
-- of one such entry, with the key split back into its 'TaskType' and
-- 'InferenceId' components.
--
-- @service_settings@, @task_settings@ and @chunking_settings@ are
-- decoded as opaque JSON values because their shape depends on the
-- backing provider (and @service_settings.api_key@ is returned as
-- @null@ by the server to avoid leaking the secret).
data InferenceInfo = InferenceInfo
  { infTaskType :: TaskType,
    infInferenceId :: InferenceId,
    infService :: Text,
    infServiceSettings :: Maybe Value,
    infTaskSettings :: Maybe Value,
    infChunkingSettings :: Maybe Value
  }
  deriving stock (Eq, Show)

inferenceInfoTaskTypeLens :: Lens' InferenceInfo TaskType
inferenceInfoTaskTypeLens =
  lens infTaskType (\x y -> x {infTaskType = y})

inferenceInfoInferenceIdLens :: Lens' InferenceInfo InferenceId
inferenceInfoInferenceIdLens =
  lens infInferenceId (\x y -> x {infInferenceId = y})

inferenceInfoServiceLens :: Lens' InferenceInfo Text
inferenceInfoServiceLens =
  lens infService (\x y -> x {infService = y})

inferenceInfoServiceSettingsLens :: Lens' InferenceInfo (Maybe Value)
inferenceInfoServiceSettingsLens =
  lens infServiceSettings (\x y -> x {infServiceSettings = y})

inferenceInfoTaskSettingsLens :: Lens' InferenceInfo (Maybe Value)
inferenceInfoTaskSettingsLens =
  lens infTaskSettings (\x y -> x {infTaskSettings = y})

inferenceInfoChunkingSettingsLens :: Lens' InferenceInfo (Maybe Value)
inferenceInfoChunkingSettingsLens =
  lens infChunkingSettings (\x y -> x {infChunkingSettings = y})

-- | Direct 'ToJSON' for the bare-object form of 'InferenceInfo', as returned
-- by @PUT \/_inference\/{task_type}\/{inference_id}\/_update@ (and other
-- endpoints that return a single 'InferenceEndpointInfo' without a
-- @<task_type>\/<inference_id>@ key wrapper).
instance ToJSON InferenceInfo where
  toJSON InferenceInfo {..} =
    omitNulls
      [ "task_type" .= infTaskType,
        "inference_id" .= infInferenceId,
        "service" .= infService,
        "service_settings" .= infServiceSettings,
        "task_settings" .= infTaskSettings,
        "chunking_settings" .= infChunkingSettings
      ]

-- | Direct 'FromJSON' for the bare-object form of 'InferenceInfo'
-- (@{task_type, inference_id, service, ...}@). This complements the
-- keyed-map decoding done by 'parseInferenceInfoEntry' /
-- 'InferenceEndpointsResponse'.
instance FromJSON InferenceInfo where
  parseJSON = withObject "InferenceInfo" $ \o ->
    InferenceInfo
      <$> o .: "task_type"
      <*> o .: "inference_id"
      <*> o .: "service"
      <*> o .:? "service_settings"
      <*> o .:? "task_settings"
      <*> o .:? "chunking_settings"

-- | Internal decoder for a single @<task_type>\/<inference_id>@ entry.
-- Splits the key on the first @\/@, parses the head with
-- 'taskTypeFromText' and treats the tail as the 'InferenceId'.
--
-- The inner object is decoded for the 'InferenceEndpoint' body fields
-- (@service@, @service_settings@, @task_settings@, @chunking_settings@)
-- only — the list-envelope shape does NOT carry @task_type@ or
-- @inference_id@ in the body (they come from the key), so this intentionally
-- does /not/ reuse the direct 'FromJSON InferenceInfo' instance (whose
-- bare-object form requires those two fields).
parseInferenceInfoEntry :: Key -> Value -> Parser InferenceInfo
parseInferenceInfoEntry k v = do
  case T.breakOn "/" (toText k) of
    (_, "") ->
      fail $
        "InferenceInfo: key without '/' separator: " <> T.unpack (toText k)
    (taskTypeText, restWithSep) -> case taskTypeFromText taskTypeText of
      Nothing ->
        fail $
          "InferenceInfo: unknown task_type in key: " <> T.unpack taskTypeText
      Just tt -> withObject "InferenceInfo" decodeInner v
        where
          decodeInner o =
            InferenceInfo tt (InferenceId (T.drop 1 restWithSep))
              <$> o .: "service"
              <*> o .:? "service_settings"
              <*> o .:? "task_settings"
              <*> o .:? "chunking_settings"

-- | Wrapper around @[InferenceInfo]@ used as the response type of
-- 'getInferenceEndpoints'. The Elasticsearch @GET \/_inference@ API returns
-- a JSON object keyed by @<task_type>\/<inference_id>@; this wrapper
-- flattens that map into a list. A newtype (rather than a bare
-- @FromJSON [InferenceInfo]@ instance) avoids overlapping with aeson's
-- generic @FromJSON [a]@, mirroring the 'GetDataStreamsResponse'
-- pattern.
--
-- The per-id variant @GET \/_inference\/{task_type}\/{inference_id}@ returns
-- a different envelope — @{"endpoints": [InferenceEndpointInfo, ...]}@ —
-- which this decoder also accepts (dispatching on the presence of an
-- @endpoints@ key), so a single 'getInferenceEndpoints' call works for the
-- list-all, list-by-task-type and per-id path variants.
newtype InferenceEndpointsResponse = InferenceEndpointsResponse
  { unInferenceEndpointsResponse :: [InferenceInfo]
  }
  deriving stock (Eq, Show)

instance FromJSON InferenceEndpointsResponse where
  parseJSON = withObject "InferenceEndpointsResponse" $ \o ->
    case KM.lookup "endpoints" o of
      Just endpointsValue ->
        -- Per-id / updated-endpoint envelope: {"endpoints": [InferenceEndpointInfo]}
        InferenceEndpointsResponse <$> parseJSON endpointsValue
      Nothing ->
        -- List envelope: object keyed by "<task_type>/<inference_id>"
        InferenceEndpointsResponse
          <$> traverse (uncurry parseInferenceInfoEntry) (KM.toList o)

-- | URI parameters accepted by @DELETE /_inference/{task_type}/{inference_id}@.
-- Both flags are optional on the server (omitted ≡ @false@); they are plain
-- 'Bool's rather than @Maybe Bool@ so the wire format is always explicit.
-- 'defaultDeleteInferenceOptions' sends @dry_run=false&force=false@, which is
-- semantically identical to the bare @DELETE@ that 'deleteInferenceEndpoint'
-- emits (that function stays hand-written with no query string for backward
-- wire compatibility; use 'deleteInferenceEndpointWith' to send the flags).
data DeleteInferenceOptions = DeleteInferenceOptions
  { dioDryRun :: Bool,
    dioForce :: Bool
  }
  deriving stock (Eq, Show)

-- | Both flags @False@ — a plain @DELETE@ that will fail if the endpoint is
-- in use (referenced by other configurations). Flip 'dioForce' to @True@ to
-- delete it anyway; flip 'dioDryRun' to @True@ to preview the deletion
-- without performing it.
defaultDeleteInferenceOptions :: DeleteInferenceOptions
defaultDeleteInferenceOptions =
  DeleteInferenceOptions
    { dioDryRun = False,
      dioForce = False
    }

dioDryRunLens :: Lens' DeleteInferenceOptions Bool
dioDryRunLens =
  lens dioDryRun (\x y -> x {dioDryRun = y})

dioForceLens :: Lens' DeleteInferenceOptions Bool
dioForceLens =
  lens dioForce (\x y -> x {dioForce = y})

-- | Render 'DeleteInferenceOptions' as URI parameters. Both flags are always
-- emitted (as @true@ or @false@), in the fixed order @dry_run@ then @force@.
deleteInferenceOptionsParams :: DeleteInferenceOptions -> [(Text, Maybe Text)]
deleteInferenceOptionsParams opts =
  [ ("dry_run", Just (boolQP (dioDryRun opts))),
    ("force", Just (boolQP (dioForce opts)))
  ]
  where
    boolQP True = "true"
    boolQP False = "false"

-- /Inference timeout options/ (ES 8.12+, also in ES 9.x). The four
-- mutating inference operations — PUT (create\/update), POST (run), and the
-- two @_stream@ POSTs (completion \/ chat completion) — each accept a single
-- optional @timeout@ URI parameter. It is modelled as a
-- @'Maybe' ('TimeUnits', 'Word32')@ pair rendered via 'timeUnitsSuffix'
-- (e.g. @('TimeUnitSeconds', 30)@ → @"30s"@), matching the convention used by
-- "Database.Bloodhound.Internal.Versions.Common.Types.Reroute" and the
-- cluster\/index option records.
--
-- Each operation gets its own record (mirroring the operation-scoped
-- 'DeleteInferenceOptions') so the public API can grow operation-specific
-- parameters later without a breaking rename. The four records are identical
-- in shape today; they differ only in name. 'default*Options' renders no
-- query string, so the @*With@ builder paired with it is byte-for-byte
-- identical to the parameterless variant.

-- | URI parameters accepted by @PUT /_inference/{task_type}/{inference_id}@.
-- Currently carries only the @timeout@ query parameter documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/inference-apis.html>:
-- an upper bound on the time the server spends on the create/update.
-- 'defaultPutInferenceOptions' renders no query string, so
-- 'putInferenceEndpointWith' with it is byte-for-byte identical to
-- 'putInferenceEndpoint'.
data PutInferenceOptions = PutInferenceOptions
  { pioTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'PutInferenceOptions' with @timeout@ set to 'Nothing'. Renders no
-- query string.
defaultPutInferenceOptions :: PutInferenceOptions
defaultPutInferenceOptions =
  PutInferenceOptions {pioTimeout = Nothing}

pioTimeoutLens :: Lens' PutInferenceOptions (Maybe (TimeUnits, Word32))
pioTimeoutLens =
  lens pioTimeout (\x y -> x {pioTimeout = y})

-- | Render 'PutInferenceOptions' as URI parameters. 'Nothing' fields are
-- omitted, so 'defaultPutInferenceOptions' produces @[]@.
putInferenceOptionsParams :: PutInferenceOptions -> [(Text, Maybe Text)]
putInferenceOptionsParams opts =
  catMaybes
    [ ("timeout",) . Just . renderInferenceTimeout <$> pioTimeout opts
    ]

-- | URI parameters accepted by @POST /_inference/{task_type}/{inference_id}@.
-- Currently carries only the @timeout@ query parameter documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/inference-apis.html>:
-- an upper bound on the time the server spends on the inference call (useful,
-- as inference can be slow). 'defaultRunInferenceOptions' renders no query
-- string, so 'runInferenceWith' with it is byte-for-byte identical to
-- 'runInference'.
data RunInferenceOptions = RunInferenceOptions
  { rnioTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'RunInferenceOptions' with @timeout@ set to 'Nothing'. Renders no
-- query string.
defaultRunInferenceOptions :: RunInferenceOptions
defaultRunInferenceOptions =
  RunInferenceOptions {rnioTimeout = Nothing}

rnioTimeoutLens :: Lens' RunInferenceOptions (Maybe (TimeUnits, Word32))
rnioTimeoutLens =
  lens rnioTimeout (\x y -> x {rnioTimeout = y})

-- | Render 'RunInferenceOptions' as URI parameters. 'Nothing' fields are
-- omitted, so 'defaultRunInferenceOptions' produces @[]@.
runInferenceOptionsParams :: RunInferenceOptions -> [(Text, Maybe Text)]
runInferenceOptionsParams opts =
  catMaybes
    [ ("timeout",) . Just . renderInferenceTimeout <$> rnioTimeout opts
    ]

-- | URI parameters accepted by
-- @POST /_inference/completion/{inference_id}/_stream@
-- (see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-inference-stream-completion>).
-- Currently carries only the @timeout@ query parameter: an upper bound on the
-- time the server spends establishing the stream. 'defaultStreamCompletionInferenceOptions'
-- renders no query string, so 'streamCompletionInferenceWith' with it is
-- byte-for-byte identical to 'streamCompletionInference'.
data StreamCompletionInferenceOptions = StreamCompletionInferenceOptions
  { scioTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'StreamCompletionInferenceOptions' with @timeout@ set to 'Nothing'.
-- Renders no query string.
defaultStreamCompletionInferenceOptions :: StreamCompletionInferenceOptions
defaultStreamCompletionInferenceOptions =
  StreamCompletionInferenceOptions {scioTimeout = Nothing}

scioTimeoutLens :: Lens' StreamCompletionInferenceOptions (Maybe (TimeUnits, Word32))
scioTimeoutLens =
  lens scioTimeout (\x y -> x {scioTimeout = y})

-- | Render 'StreamCompletionInferenceOptions' as URI parameters. 'Nothing'
-- fields are omitted, so 'defaultStreamCompletionInferenceOptions' produces @[]@.
streamCompletionInferenceOptionsParams :: StreamCompletionInferenceOptions -> [(Text, Maybe Text)]
streamCompletionInferenceOptionsParams opts =
  catMaybes
    [ ("timeout",) . Just . renderInferenceTimeout <$> scioTimeout opts
    ]

-- | URI parameters accepted by
-- @POST /_inference/chat_completion/{inference_id}/_stream@
-- (see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-inference-chat-completion-unified>).
-- Currently carries only the @timeout@ query parameter: an upper bound on the
-- time the server spends establishing the stream.
-- 'defaultStreamChatCompletionInferenceOptions' renders no query string, so
-- 'streamChatCompletionInferenceWith' with it is byte-for-byte identical to
-- 'streamChatCompletionInference'.
data StreamChatCompletionInferenceOptions = StreamChatCompletionInferenceOptions
  { sccioTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'StreamChatCompletionInferenceOptions' with @timeout@ set to 'Nothing'.
-- Renders no query string.
defaultStreamChatCompletionInferenceOptions :: StreamChatCompletionInferenceOptions
defaultStreamChatCompletionInferenceOptions =
  StreamChatCompletionInferenceOptions {sccioTimeout = Nothing}

sccioTimeoutLens :: Lens' StreamChatCompletionInferenceOptions (Maybe (TimeUnits, Word32))
sccioTimeoutLens =
  lens sccioTimeout (\x y -> x {sccioTimeout = y})

-- | Render 'StreamChatCompletionInferenceOptions' as URI parameters.
-- 'Nothing' fields are omitted, so
-- 'defaultStreamChatCompletionInferenceOptions' produces @[]@.
streamChatCompletionInferenceOptionsParams :: StreamChatCompletionInferenceOptions -> [(Text, Maybe Text)]
streamChatCompletionInferenceOptionsParams opts =
  catMaybes
    [ ("timeout",) . Just . renderInferenceTimeout <$> sccioTimeout opts
    ]

-- | Shared renderer for an @(units, amount)@ timeout pair, e.g.
-- @('TimeUnitSeconds', 30)@ → @"30s"@. Mirrors the local @renderDuration@
-- helpers in the cluster\/index option modules.
renderInferenceTimeout :: (TimeUnits, Word32) -> Text
renderInferenceTimeout (u, n) = showText n <> timeUnitsSuffix u
