{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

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
    MistralServiceSettings (..),
    AnthropicServiceSettings (..),
    AnthropicTaskSettings (..),
    DeepSeekServiceSettings (..),
    AzureOpenAIServiceSettings (..),
    AzureOpenAITaskSettings (..),
    GoogleVertexAIServiceSettings (..),
    GoogleVertexAITaskSettings (..),
    AmazonBedrockServiceSettings (..),
    AmazonBedrockTaskSettings (..),
    AdaptiveAllocations (..),
    RateLimit (..),
    Similarity (..),
    CohereEmbeddingType (..),
    CohereInputType (..),
    CohereTruncate (..),
    ChunkingSettings (..),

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
    mistralServiceSettingsApiKeyLens,
    mistralServiceSettingsModelLens,
    mistralServiceSettingsMaxInputTokensLens,
    mistralServiceSettingsRateLimitLens,
    anthropicServiceSettingsApiKeyLens,
    anthropicServiceSettingsModelIdLens,
    anthropicServiceSettingsRateLimitLens,
    anthropicTaskSettingsMaxTokensLens,
    anthropicTaskSettingsTemperatureLens,
    anthropicTaskSettingsTopKLens,
    anthropicTaskSettingsTopPLens,
    deepSeekServiceSettingsApiKeyLens,
    deepSeekServiceSettingsModelIdLens,
    deepSeekServiceSettingsUrlLens,
    azureOpenAIServiceSettingsApiVersionLens,
    azureOpenAIServiceSettingsDeploymentIdLens,
    azureOpenAIServiceSettingsResourceNameLens,
    azureOpenAIServiceSettingsApiKeyLens,
    azureOpenAIServiceSettingsClientIdLens,
    azureOpenAIServiceSettingsClientSecretLens,
    azureOpenAIServiceSettingsEntraIdLens,
    azureOpenAIServiceSettingsRateLimitLens,
    azureOpenAIServiceSettingsScopesLens,
    azureOpenAIServiceSettingsTenantIdLens,
    azureOpenAITaskSettingsHeadersLens,
    azureOpenAITaskSettingsUserLens,
    googleVertexAIServiceSettingsServiceAccountJsonLens,
    googleVertexAIServiceSettingsDimensionsLens,
    googleVertexAIServiceSettingsLocationLens,
    googleVertexAIServiceSettingsMaxBatchSizeLens,
    googleVertexAIServiceSettingsModelIdLens,
    googleVertexAIServiceSettingsProviderLens,
    googleVertexAIServiceSettingsRateLimitLens,
    googleVertexAIServiceSettingsStreamingUrlLens,
    googleVertexAIServiceSettingsUrlLens,
    googleVertexAITaskSettingsAutoTruncateLens,
    googleVertexAITaskSettingsMaxTokensLens,
    googleVertexAITaskSettingsThinkingConfigLens,
    googleVertexAITaskSettingsTopNLens,
    amazonBedrockServiceSettingsAccessKeyLens,
    amazonBedrockServiceSettingsModelLens,
    amazonBedrockServiceSettingsRegionLens,
    amazonBedrockServiceSettingsSecretKeyLens,
    amazonBedrockServiceSettingsProviderLens,
    amazonBedrockServiceSettingsRateLimitLens,
    amazonBedrockTaskSettingsMaxNewTokensLens,
    amazonBedrockTaskSettingsTemperatureLens,
    amazonBedrockTaskSettingsTopKLens,
    amazonBedrockTaskSettingsTopPLens,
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
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Data.String (IsString)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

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

-- | Shared vector-space metric used by OpenAI and Cohere.
data Similarity
  = SimilarityCosine
  | SimilarityDotProduct
  | SimilarityL2Norm
  | SimilarityMaxInnerProduct
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON Similarity where
  toJSON = \case
    SimilarityCosine -> "cosine"
    SimilarityDotProduct -> "dot_product"
    SimilarityL2Norm -> "l2_norm"
    SimilarityMaxInnerProduct -> "max_inner_product"

instance FromJSON Similarity where
  parseJSON = withText "Similarity" $ \case
    "cosine" -> pure SimilarityCosine
    "dot_product" -> pure SimilarityDotProduct
    "l2_norm" -> pure SimilarityL2Norm
    "max_inner_product" -> pure SimilarityMaxInnerProduct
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

-- | @service_settings@ for an OpenAI inference endpoint.
data OpenAIServiceSettings = OpenAIServiceSettings
  { oassApiKey :: Text,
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
      <$> o .: "api_key"
      <*> o .: "model_id"
      <*> o .:? "organization_id"
      <*> o .:? "url"
      <*> o .:? "dimensions"
      <*> o .:? "similarity"
      <*> o .:? "rate_limit"

openAIServiceSettingsApiKeyLens :: Lens' OpenAIServiceSettings Text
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

-- | @service_settings@ for a Cohere inference endpoint.
data CohereServiceSettings = CohereServiceSettings
  { cssApiKey :: Text,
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
      <$> o .: "api_key"
      <*> o .: "model_id"
      <*> o .:? "embedding_type"
      <*> o .:? "similarity"
      <*> o .:? "rate_limit"

cohereServiceSettingsApiKeyLens :: Lens' CohereServiceSettings Text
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

-- | @service_settings@ for a Mistral inference endpoint. Note that Mistral
-- uses the wire key @model@ (not @model_id@ like most other providers).
data MistralServiceSettings = MistralServiceSettings
  { mssApiKey :: Text,
    mssModel :: Text,
    mssMaxInputTokens :: Maybe Int,
    mssRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON MistralServiceSettings where
  toJSON MistralServiceSettings {..} =
    omitNulls
      [ "api_key" .= mssApiKey,
        "model" .= mssModel,
        "max_input_tokens" .= mssMaxInputTokens,
        "rate_limit" .= mssRateLimit
      ]

instance FromJSON MistralServiceSettings where
  parseJSON = withObject "MistralServiceSettings" $ \o ->
    MistralServiceSettings
      <$> o .: "api_key"
      <*> o .: "model"
      <*> o .:? "max_input_tokens"
      <*> o .:? "rate_limit"

mistralServiceSettingsApiKeyLens :: Lens' MistralServiceSettings Text
mistralServiceSettingsApiKeyLens = lens mssApiKey (\x y -> x {mssApiKey = y})

mistralServiceSettingsModelLens :: Lens' MistralServiceSettings Text
mistralServiceSettingsModelLens = lens mssModel (\x y -> x {mssModel = y})

mistralServiceSettingsMaxInputTokensLens :: Lens' MistralServiceSettings (Maybe Int)
mistralServiceSettingsMaxInputTokensLens =
  lens mssMaxInputTokens (\x y -> x {mssMaxInputTokens = y})

mistralServiceSettingsRateLimitLens :: Lens' MistralServiceSettings (Maybe RateLimit)
mistralServiceSettingsRateLimitLens =
  lens mssRateLimit (\x y -> x {mssRateLimit = y})

-- | @service_settings@ for an Anthropic inference endpoint.
data AnthropicServiceSettings = AnthropicServiceSettings
  { assApiKey :: Text,
    assModelId :: Text,
    assRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON AnthropicServiceSettings where
  toJSON AnthropicServiceSettings {..} =
    omitNulls
      [ "api_key" .= assApiKey,
        "model_id" .= assModelId,
        "rate_limit" .= assRateLimit
      ]

instance FromJSON AnthropicServiceSettings where
  parseJSON = withObject "AnthropicServiceSettings" $ \o ->
    AnthropicServiceSettings
      <$> o .: "api_key"
      <*> o .: "model_id"
      <*> o .:? "rate_limit"

anthropicServiceSettingsApiKeyLens :: Lens' AnthropicServiceSettings Text
anthropicServiceSettingsApiKeyLens = lens assApiKey (\x y -> x {assApiKey = y})

anthropicServiceSettingsModelIdLens :: Lens' AnthropicServiceSettings Text
anthropicServiceSettingsModelIdLens = lens assModelId (\x y -> x {assModelId = y})

anthropicServiceSettingsRateLimitLens :: Lens' AnthropicServiceSettings (Maybe RateLimit)
anthropicServiceSettingsRateLimitLens =
  lens assRateLimit (\x y -> x {assRateLimit = y})

-- | @task_settings@ for an Anthropic inference endpoint.
data AnthropicTaskSettings = AnthropicTaskSettings
  { atsMaxTokens :: Maybe Int,
    atsTemperature :: Maybe Double,
    atsTopK :: Maybe Int,
    atsTopP :: Maybe Double
  }
  deriving stock (Eq, Show)

instance ToJSON AnthropicTaskSettings where
  toJSON AnthropicTaskSettings {..} =
    omitNulls
      [ "max_tokens" .= atsMaxTokens,
        "temperature" .= atsTemperature,
        "top_k" .= atsTopK,
        "top_p" .= atsTopP
      ]

instance FromJSON AnthropicTaskSettings where
  parseJSON = withObject "AnthropicTaskSettings" $ \o ->
    AnthropicTaskSettings
      <$> o .:? "max_tokens"
      <*> o .:? "temperature"
      <*> o .:? "top_k"
      <*> o .:? "top_p"

anthropicTaskSettingsMaxTokensLens :: Lens' AnthropicTaskSettings (Maybe Int)
anthropicTaskSettingsMaxTokensLens =
  lens atsMaxTokens (\x y -> x {atsMaxTokens = y})

anthropicTaskSettingsTemperatureLens :: Lens' AnthropicTaskSettings (Maybe Double)
anthropicTaskSettingsTemperatureLens =
  lens atsTemperature (\x y -> x {atsTemperature = y})

anthropicTaskSettingsTopKLens :: Lens' AnthropicTaskSettings (Maybe Int)
anthropicTaskSettingsTopKLens = lens atsTopK (\x y -> x {atsTopK = y})

anthropicTaskSettingsTopPLens :: Lens' AnthropicTaskSettings (Maybe Double)
anthropicTaskSettingsTopPLens = lens atsTopP (\x y -> x {atsTopP = y})

-- | @service_settings@ for a DeepSeek inference endpoint.
data DeepSeekServiceSettings = DeepSeekServiceSettings
  { dssApiKey :: Text,
    dssModelId :: Text,
    dssUrl :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON DeepSeekServiceSettings where
  toJSON DeepSeekServiceSettings {..} =
    omitNulls
      [ "api_key" .= dssApiKey,
        "model_id" .= dssModelId,
        "url" .= dssUrl
      ]

instance FromJSON DeepSeekServiceSettings where
  parseJSON = withObject "DeepSeekServiceSettings" $ \o ->
    DeepSeekServiceSettings
      <$> o .: "api_key"
      <*> o .: "model_id"
      <*> o .:? "url"

deepSeekServiceSettingsApiKeyLens :: Lens' DeepSeekServiceSettings Text
deepSeekServiceSettingsApiKeyLens = lens dssApiKey (\x y -> x {dssApiKey = y})

deepSeekServiceSettingsModelIdLens :: Lens' DeepSeekServiceSettings Text
deepSeekServiceSettingsModelIdLens = lens dssModelId (\x y -> x {dssModelId = y})

deepSeekServiceSettingsUrlLens :: Lens' DeepSeekServiceSettings (Maybe Text)
deepSeekServiceSettingsUrlLens = lens dssUrl (\x y -> x {dssUrl = y})

-- | @service_settings@ for an Azure OpenAI inference endpoint.
data AzureOpenAIServiceSettings = AzureOpenAIServiceSettings
  { aossApiVersion :: Text,
    aossDeploymentId :: Text,
    aossResourceName :: Text,
    aossApiKey :: Maybe Text,
    aossClientId :: Maybe Text,
    aossClientSecret :: Maybe Text,
    aossEntraId :: Maybe Text,
    aossRateLimit :: Maybe RateLimit,
    aossScopes :: Maybe [Text],
    aossTenantId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON AzureOpenAIServiceSettings where
  toJSON AzureOpenAIServiceSettings {..} =
    omitNulls
      [ "api_version" .= aossApiVersion,
        "deployment_id" .= aossDeploymentId,
        "resource_name" .= aossResourceName,
        "api_key" .= aossApiKey,
        "client_id" .= aossClientId,
        "client_secret" .= aossClientSecret,
        "entra_id" .= aossEntraId,
        "rate_limit" .= aossRateLimit,
        "scopes" .= aossScopes,
        "tenant_id" .= aossTenantId
      ]

instance FromJSON AzureOpenAIServiceSettings where
  parseJSON = withObject "AzureOpenAIServiceSettings" $ \o ->
    AzureOpenAIServiceSettings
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

azureOpenAIServiceSettingsApiVersionLens :: Lens' AzureOpenAIServiceSettings Text
azureOpenAIServiceSettingsApiVersionLens =
  lens aossApiVersion (\x y -> x {aossApiVersion = y})

azureOpenAIServiceSettingsDeploymentIdLens :: Lens' AzureOpenAIServiceSettings Text
azureOpenAIServiceSettingsDeploymentIdLens =
  lens aossDeploymentId (\x y -> x {aossDeploymentId = y})

azureOpenAIServiceSettingsResourceNameLens :: Lens' AzureOpenAIServiceSettings Text
azureOpenAIServiceSettingsResourceNameLens =
  lens aossResourceName (\x y -> x {aossResourceName = y})

azureOpenAIServiceSettingsApiKeyLens :: Lens' AzureOpenAIServiceSettings (Maybe Text)
azureOpenAIServiceSettingsApiKeyLens =
  lens aossApiKey (\x y -> x {aossApiKey = y})

azureOpenAIServiceSettingsClientIdLens :: Lens' AzureOpenAIServiceSettings (Maybe Text)
azureOpenAIServiceSettingsClientIdLens =
  lens aossClientId (\x y -> x {aossClientId = y})

azureOpenAIServiceSettingsClientSecretLens :: Lens' AzureOpenAIServiceSettings (Maybe Text)
azureOpenAIServiceSettingsClientSecretLens =
  lens aossClientSecret (\x y -> x {aossClientSecret = y})

azureOpenAIServiceSettingsEntraIdLens :: Lens' AzureOpenAIServiceSettings (Maybe Text)
azureOpenAIServiceSettingsEntraIdLens =
  lens aossEntraId (\x y -> x {aossEntraId = y})

azureOpenAIServiceSettingsRateLimitLens :: Lens' AzureOpenAIServiceSettings (Maybe RateLimit)
azureOpenAIServiceSettingsRateLimitLens =
  lens aossRateLimit (\x y -> x {aossRateLimit = y})

azureOpenAIServiceSettingsScopesLens :: Lens' AzureOpenAIServiceSettings (Maybe [Text])
azureOpenAIServiceSettingsScopesLens =
  lens aossScopes (\x y -> x {aossScopes = y})

azureOpenAIServiceSettingsTenantIdLens :: Lens' AzureOpenAIServiceSettings (Maybe Text)
azureOpenAIServiceSettingsTenantIdLens =
  lens aossTenantId (\x y -> x {aossTenantId = y})

-- | @task_settings@ for an Azure OpenAI inference endpoint.
data AzureOpenAITaskSettings = AzureOpenAITaskSettings
  { aoatsHeaders :: Maybe (M.Map Text Text),
    aoatsUser :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON AzureOpenAITaskSettings where
  toJSON AzureOpenAITaskSettings {..} =
    omitNulls
      [ "headers" .= aoatsHeaders,
        "user" .= aoatsUser
      ]

instance FromJSON AzureOpenAITaskSettings where
  parseJSON = withObject "AzureOpenAITaskSettings" $ \o ->
    AzureOpenAITaskSettings
      <$> o .:? "headers"
      <*> o .:? "user"

azureOpenAITaskSettingsHeadersLens :: Lens' AzureOpenAITaskSettings (Maybe (M.Map Text Text))
azureOpenAITaskSettingsHeadersLens =
  lens aoatsHeaders (\x y -> x {aoatsHeaders = y})

azureOpenAITaskSettingsUserLens :: Lens' AzureOpenAITaskSettings (Maybe Text)
azureOpenAITaskSettingsUserLens =
  lens aoatsUser (\x y -> x {aoatsUser = y})

-- | @service_settings@ for a Google Vertex AI inference endpoint.
data GoogleVertexAIServiceSettings = GoogleVertexAIServiceSettings
  { gvassServiceAccountJson :: Text,
    gvassDimensions :: Maybe Int,
    gvassLocation :: Maybe Text,
    gvassMaxBatchSize :: Maybe Int,
    gvassModelId :: Maybe Text,
    gvassProvider :: Maybe Text,
    gvassRateLimit :: Maybe RateLimit,
    gvassStreamingUrl :: Maybe Text,
    gvassUrl :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON GoogleVertexAIServiceSettings where
  toJSON GoogleVertexAIServiceSettings {..} =
    omitNulls
      [ "service_account_json" .= gvassServiceAccountJson,
        "dimensions" .= gvassDimensions,
        "location" .= gvassLocation,
        "max_batch_size" .= gvassMaxBatchSize,
        "model_id" .= gvassModelId,
        "provider" .= gvassProvider,
        "rate_limit" .= gvassRateLimit,
        "streaming_url" .= gvassStreamingUrl,
        "url" .= gvassUrl
      ]

instance FromJSON GoogleVertexAIServiceSettings where
  parseJSON = withObject "GoogleVertexAIServiceSettings" $ \o ->
    GoogleVertexAIServiceSettings
      <$> o .: "service_account_json"
      <*> o .:? "dimensions"
      <*> o .:? "location"
      <*> o .:? "max_batch_size"
      <*> o .:? "model_id"
      <*> o .:? "provider"
      <*> o .:? "rate_limit"
      <*> o .:? "streaming_url"
      <*> o .:? "url"

googleVertexAIServiceSettingsServiceAccountJsonLens :: Lens' GoogleVertexAIServiceSettings Text
googleVertexAIServiceSettingsServiceAccountJsonLens =
  lens gvassServiceAccountJson (\x y -> x {gvassServiceAccountJson = y})

googleVertexAIServiceSettingsDimensionsLens :: Lens' GoogleVertexAIServiceSettings (Maybe Int)
googleVertexAIServiceSettingsDimensionsLens =
  lens gvassDimensions (\x y -> x {gvassDimensions = y})

googleVertexAIServiceSettingsLocationLens :: Lens' GoogleVertexAIServiceSettings (Maybe Text)
googleVertexAIServiceSettingsLocationLens =
  lens gvassLocation (\x y -> x {gvassLocation = y})

googleVertexAIServiceSettingsMaxBatchSizeLens :: Lens' GoogleVertexAIServiceSettings (Maybe Int)
googleVertexAIServiceSettingsMaxBatchSizeLens =
  lens gvassMaxBatchSize (\x y -> x {gvassMaxBatchSize = y})

googleVertexAIServiceSettingsModelIdLens :: Lens' GoogleVertexAIServiceSettings (Maybe Text)
googleVertexAIServiceSettingsModelIdLens =
  lens gvassModelId (\x y -> x {gvassModelId = y})

googleVertexAIServiceSettingsProviderLens :: Lens' GoogleVertexAIServiceSettings (Maybe Text)
googleVertexAIServiceSettingsProviderLens =
  lens gvassProvider (\x y -> x {gvassProvider = y})

googleVertexAIServiceSettingsRateLimitLens :: Lens' GoogleVertexAIServiceSettings (Maybe RateLimit)
googleVertexAIServiceSettingsRateLimitLens =
  lens gvassRateLimit (\x y -> x {gvassRateLimit = y})

googleVertexAIServiceSettingsStreamingUrlLens :: Lens' GoogleVertexAIServiceSettings (Maybe Text)
googleVertexAIServiceSettingsStreamingUrlLens =
  lens gvassStreamingUrl (\x y -> x {gvassStreamingUrl = y})

googleVertexAIServiceSettingsUrlLens :: Lens' GoogleVertexAIServiceSettings (Maybe Text)
googleVertexAIServiceSettingsUrlLens =
  lens gvassUrl (\x y -> x {gvassUrl = y})

-- | @task_settings@ for a Google Vertex AI inference endpoint.
data GoogleVertexAITaskSettings = GoogleVertexAITaskSettings
  { gvatsAutoTruncate :: Maybe Bool,
    gvatsMaxTokens :: Maybe Int,
    gvatsThinkingConfig :: Maybe Value,
    gvatsTopN :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON GoogleVertexAITaskSettings where
  toJSON GoogleVertexAITaskSettings {..} =
    omitNulls
      [ "auto_truncate" .= gvatsAutoTruncate,
        "max_tokens" .= gvatsMaxTokens,
        "thinking_config" .= gvatsThinkingConfig,
        "top_n" .= gvatsTopN
      ]

instance FromJSON GoogleVertexAITaskSettings where
  parseJSON = withObject "GoogleVertexAITaskSettings" $ \o ->
    GoogleVertexAITaskSettings
      <$> o .:? "auto_truncate"
      <*> o .:? "max_tokens"
      <*> o .:? "thinking_config"
      <*> o .:? "top_n"

googleVertexAITaskSettingsAutoTruncateLens :: Lens' GoogleVertexAITaskSettings (Maybe Bool)
googleVertexAITaskSettingsAutoTruncateLens =
  lens gvatsAutoTruncate (\x y -> x {gvatsAutoTruncate = y})

googleVertexAITaskSettingsMaxTokensLens :: Lens' GoogleVertexAITaskSettings (Maybe Int)
googleVertexAITaskSettingsMaxTokensLens =
  lens gvatsMaxTokens (\x y -> x {gvatsMaxTokens = y})

googleVertexAITaskSettingsThinkingConfigLens :: Lens' GoogleVertexAITaskSettings (Maybe Value)
googleVertexAITaskSettingsThinkingConfigLens =
  lens gvatsThinkingConfig (\x y -> x {gvatsThinkingConfig = y})

googleVertexAITaskSettingsTopNLens :: Lens' GoogleVertexAITaskSettings (Maybe Int)
googleVertexAITaskSettingsTopNLens =
  lens gvatsTopN (\x y -> x {gvatsTopN = y})

-- | @service_settings@ for an Amazon Bedrock inference endpoint.
data AmazonBedrockServiceSettings = AmazonBedrockServiceSettings
  { abssAccessKey :: Text,
    abssModel :: Text,
    abssRegion :: Text,
    abssSecretKey :: Text,
    abssProvider :: Maybe Text,
    abssRateLimit :: Maybe RateLimit
  }
  deriving stock (Eq, Show)

instance ToJSON AmazonBedrockServiceSettings where
  toJSON AmazonBedrockServiceSettings {..} =
    omitNulls
      [ "access_key" .= abssAccessKey,
        "model" .= abssModel,
        "region" .= abssRegion,
        "secret_key" .= abssSecretKey,
        "provider" .= abssProvider,
        "rate_limit" .= abssRateLimit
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

amazonBedrockServiceSettingsAccessKeyLens :: Lens' AmazonBedrockServiceSettings Text
amazonBedrockServiceSettingsAccessKeyLens =
  lens abssAccessKey (\x y -> x {abssAccessKey = y})

amazonBedrockServiceSettingsModelLens :: Lens' AmazonBedrockServiceSettings Text
amazonBedrockServiceSettingsModelLens =
  lens abssModel (\x y -> x {abssModel = y})

amazonBedrockServiceSettingsRegionLens :: Lens' AmazonBedrockServiceSettings Text
amazonBedrockServiceSettingsRegionLens =
  lens abssRegion (\x y -> x {abssRegion = y})

amazonBedrockServiceSettingsSecretKeyLens :: Lens' AmazonBedrockServiceSettings Text
amazonBedrockServiceSettingsSecretKeyLens =
  lens abssSecretKey (\x y -> x {abssSecretKey = y})

amazonBedrockServiceSettingsProviderLens :: Lens' AmazonBedrockServiceSettings (Maybe Text)
amazonBedrockServiceSettingsProviderLens =
  lens abssProvider (\x y -> x {abssProvider = y})

amazonBedrockServiceSettingsRateLimitLens :: Lens' AmazonBedrockServiceSettings (Maybe RateLimit)
amazonBedrockServiceSettingsRateLimitLens =
  lens abssRateLimit (\x y -> x {abssRateLimit = y})

-- | @task_settings@ for an Amazon Bedrock inference endpoint.
data AmazonBedrockTaskSettings = AmazonBedrockTaskSettings
  { abtsMaxNewTokens :: Maybe Int,
    abtsTemperature :: Maybe Double,
    abtsTopK :: Maybe Int,
    abtsTopP :: Maybe Double
  }
  deriving stock (Eq, Show)

instance ToJSON AmazonBedrockTaskSettings where
  toJSON AmazonBedrockTaskSettings {..} =
    omitNulls
      [ "max_new_tokens" .= abtsMaxNewTokens,
        "temperature" .= abtsTemperature,
        "top_k" .= abtsTopK,
        "top_p" .= abtsTopP
      ]

instance FromJSON AmazonBedrockTaskSettings where
  parseJSON = withObject "AmazonBedrockTaskSettings" $ \o ->
    AmazonBedrockTaskSettings
      <$> o .:? "max_new_tokens"
      <*> o .:? "temperature"
      <*> o .:? "top_k"
      <*> o .:? "top_p"

amazonBedrockTaskSettingsMaxNewTokensLens :: Lens' AmazonBedrockTaskSettings (Maybe Int)
amazonBedrockTaskSettingsMaxNewTokensLens =
  lens abtsMaxNewTokens (\x y -> x {abtsMaxNewTokens = y})

amazonBedrockTaskSettingsTemperatureLens :: Lens' AmazonBedrockTaskSettings (Maybe Double)
amazonBedrockTaskSettingsTemperatureLens =
  lens abtsTemperature (\x y -> x {abtsTemperature = y})

amazonBedrockTaskSettingsTopKLens :: Lens' AmazonBedrockTaskSettings (Maybe Int)
amazonBedrockTaskSettingsTopKLens = lens abtsTopK (\x y -> x {abtsTopK = y})

amazonBedrockTaskSettingsTopPLens :: Lens' AmazonBedrockTaskSettings (Maybe Double)
amazonBedrockTaskSettingsTopPLens = lens abtsTopP (\x y -> x {abtsTopP = y})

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

-- | Provider-specific configuration. The 'GenericProvider' constructor is an
-- escape hatch for providers not yet individually typed in this binding
-- (AI21, AlibabaCloud, Hugging Face, JinaAI, Groq, Nvidia, VoyageAI, Watsonx,
-- ...): supply the raw @service@ name and the @service_settings@ \/
-- @task_settings@ payloads as opaque JSON.
data InferenceProvider
  = OpenAIProvider OpenAIServiceSettings (Maybe OpenAITaskSettings)
  | CohereProvider CohereServiceSettings (Maybe CohereTaskSettings)
  | ElserProvider ElserServiceSettings
  | MistralProvider MistralServiceSettings
  | AnthropicProvider AnthropicServiceSettings (Maybe AnthropicTaskSettings)
  | DeepSeekProvider DeepSeekServiceSettings
  | AzureOpenAIProvider AzureOpenAIServiceSettings (Maybe AzureOpenAITaskSettings)
  | GoogleVertexAIProvider GoogleVertexAIServiceSettings (Maybe GoogleVertexAITaskSettings)
  | AmazonBedrockProvider AmazonBedrockServiceSettings (Maybe AmazonBedrockTaskSettings)
  | GenericProvider Text Value (Maybe Value)
  deriving stock (Eq, Show)

providerService :: InferenceProvider -> Text
providerService = \case
  OpenAIProvider _ _ -> "openai"
  CohereProvider _ _ -> "cohere"
  ElserProvider _ -> "elser"
  MistralProvider _ -> "mistral"
  AnthropicProvider _ _ -> "anthropic"
  DeepSeekProvider _ -> "deepseek"
  AzureOpenAIProvider _ _ -> "azureopenai"
  GoogleVertexAIProvider _ _ -> "googlevertexai"
  AmazonBedrockProvider _ _ -> "amazonbedrock"
  GenericProvider svc _ _ -> svc

providerServiceSettings :: InferenceProvider -> Value
providerServiceSettings = \case
  OpenAIProvider ss _ -> toJSON ss
  CohereProvider ss _ -> toJSON ss
  ElserProvider ss -> toJSON ss
  MistralProvider ss -> toJSON ss
  AnthropicProvider ss _ -> toJSON ss
  DeepSeekProvider ss -> toJSON ss
  AzureOpenAIProvider ss _ -> toJSON ss
  GoogleVertexAIProvider ss _ -> toJSON ss
  AmazonBedrockProvider ss _ -> toJSON ss
  GenericProvider _ ss _ -> ss

providerTaskSettings :: InferenceProvider -> Maybe Value
providerTaskSettings = \case
  OpenAIProvider _ ts -> toJSON <$> ts
  CohereProvider _ ts -> toJSON <$> ts
  ElserProvider _ -> Nothing
  MistralProvider _ -> Nothing
  AnthropicProvider _ ts -> toJSON <$> ts
  DeepSeekProvider _ -> Nothing
  AzureOpenAIProvider _ ts -> toJSON <$> ts
  GoogleVertexAIProvider _ ts -> toJSON <$> ts
  AmazonBedrockProvider _ ts -> toJSON <$> ts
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
      "mistral" -> MistralProvider <$> parseJSON ssVal
      "anthropic" ->
        AnthropicProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "deepseek" -> DeepSeekProvider <$> parseJSON ssVal
      "azureopenai" ->
        AzureOpenAIProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "googlevertexai" ->
        GoogleVertexAIProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
      "amazonbedrock" ->
        AmazonBedrockProvider <$> parseJSON ssVal <*> traverse parseJSON tsVal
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

-- | Internal decoder for a single @<task_type>\/<inference_id>@ entry.
-- Splits the key on the first @\/@, parses the head with
-- 'taskTypeFromText' and treats the tail as the 'InferenceId'. The
-- inner object is decoded inline (rather than via a helper record) to
-- avoid reusing the @ii*@ field-name prefix already taken by
-- 'InferenceInput'.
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
-- 'getInferenceEndpoints'. The Elasticsearch @GET \/_inference@ API
-- returns a JSON object keyed by @<task_type>\/<inference_id>@; this
-- wrapper flattens that map into a list. A newtype (rather than a bare
-- @FromJSON [InferenceInfo]@ instance) avoids overlapping with aeson's
-- generic @FromJSON [a]@, mirroring the 'GetDataStreamsResponse'
-- pattern.
newtype InferenceEndpointsResponse = InferenceEndpointsResponse
  { unInferenceEndpointsResponse :: [InferenceInfo]
  }
  deriving stock (Eq, Show)

instance FromJSON InferenceEndpointsResponse where
  parseJSON = withObject "InferenceEndpointsResponse" $ \o ->
    InferenceEndpointsResponse
      <$> traverse (uncurry parseInferenceInfoEntry) (KM.toList o)
