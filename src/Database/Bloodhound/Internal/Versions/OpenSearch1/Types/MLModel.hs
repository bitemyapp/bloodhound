{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch1.Types.MLModel
  ( ModelId (..),
    AlgorithmName (..),
    ModelFormat (..),
    ModelState (..),
    ModelConfig (..),
    ModelInfo (..),
    ModelSearchResponse (..),
    ModelShards (..),
    ModelTotal (..),
    ModelTotalRelation (..),
    ModelHit (..),
  )
where

import Data.Int (Int64)
import Data.Text qualified as T
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The ML Commons model APIs that OpenSearch 1.3 actually ships (see
-- <https://docs.opensearch.org/1.3/ml-commons-plugin/api/model-apis/>)
-- are the read/invoke surface: get (read metadata), search/list
-- (discover models), and predict (invoke a deployed model). The
-- register/deploy/undeploy/update lifecycle endpoints were added in
-- OpenSearch 2.3+ and are intentionally not modelled here -- they are
-- carried by the OpenSearch2 and OpenSearch3 modules.
--
-- The predict request body and response are model-specific (the same
-- endpoint serves classical algorithms like kmeans and remote connectors
-- whose @parameters@ and @inference_results@ have no fixed schema), so
-- 'predict' is typed at the boundary as an opaque 'Value' and callers
-- decode the payload with their own model-specific parser.

-- | A model ID for the @\/_plugins\/_ml\/models\/{model_id}@ path segment
-- and the @model_id@ field returned by get/search. The value is
-- assigned by the server. Wrapped 'Text' so it round-trips as a bare JSON
-- string but is distinct from 'PolicyId' \/ 'IndexName' at the type level.
newtype ModelId = ModelId {unModelId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | An algorithm name for the
-- @\/_plugins\/_ml\/_predict\/{algorithm_name}\/{model_id}@ path segment
-- of the predict endpoint. Values are plugin-defined @FunctionName@
-- constants (e.g. @kmeans@, @text_embedding@, @remote@); the set changes
-- across releases so this is a thin 'Text' newtype.
newtype AlgorithmName = AlgorithmName {unAlgorithmName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | The serialization format of a model's content. Used by the
-- @model_format@ field of 'ModelInfo'. OpenSearch currently documents
-- two values; unknown values parse-fail so a future plugin release
-- adding a third surfaces as a deliberate error rather than a silent
-- drop.
data ModelFormat
  = ModelFormatTorchScript
  | ModelFormatOnnx
  deriving stock (Eq, Show)

instance ToJSON ModelFormat where
  toJSON = \case
    ModelFormatTorchScript -> "TORCH_SCRIPT"
    ModelFormatOnnx -> "ONNX"

instance FromJSON ModelFormat where
  parseJSON = withText "ModelFormat" $ \case
    "TORCH_SCRIPT" -> pure ModelFormatTorchScript
    "ONNX" -> pure ModelFormatOnnx
    other -> fail ("Unknown ModelFormat: " <> T.unpack other)

-- | The lifecycle state of a model, as reported by the @model_state@ field
-- of 'ModelInfo'. The full set is documented at
-- <https://docs.opensearch.org/1.3/ml-commons-plugin/api/model-apis/get-model/>.
data ModelState
  = ModelStateRegistering
  | ModelStateRegistered
  | ModelStateDeploying
  | ModelStateDeployed
  | ModelStatePartiallyDeployed
  | ModelStateUndeployed
  | ModelStateDeployFailed
  deriving stock (Eq, Show)

instance ToJSON ModelState where
  toJSON = \case
    ModelStateRegistering -> "REGISTERING"
    ModelStateRegistered -> "REGISTERED"
    ModelStateDeploying -> "DEPLOYING"
    ModelStateDeployed -> "DEPLOYED"
    ModelStatePartiallyDeployed -> "PARTIALLY_DEPLOYED"
    ModelStateUndeployed -> "UNDEPLOYED"
    ModelStateDeployFailed -> "DEPLOY_FAILED"

instance FromJSON ModelState where
  parseJSON = withText "ModelState" $ \case
    "REGISTERING" -> pure ModelStateRegistering
    "REGISTERED" -> pure ModelStateRegistered
    "DEPLOYING" -> pure ModelStateDeploying
    "DEPLOYED" -> pure ModelStateDeployed
    "PARTIALLY_DEPLOYED" -> pure ModelStatePartiallyDeployed
    "UNDEPLOYED" -> pure ModelStateUndeployed
    "DEPLOY_FAILED" -> pure ModelStateDeployFailed
    other -> fail ("Unknown ModelState: " <> T.unpack other)

-- | The @model_config@ object embedded in 'RegisterModelRequest' and
-- returned inside 'ModelInfo'. @model_type@, @embedding_dimension@, and
-- @framework_type@ are required when present; @all_config@ is a minified
-- JSON string of the upstream model config (e.g. HuggingFace
-- @config.json@); @additional_config@ is an opaque JSON object (notably
-- @space_type@ for k-NN distance metric).
data ModelConfig = ModelConfig
  { modelConfigModelType :: Text,
    modelConfigEmbeddingDimension :: Int,
    modelConfigFrameworkType :: Text,
    modelConfigAllConfig :: Maybe Text,
    modelConfigAdditionalConfig :: Maybe Value,
    modelConfigPoolingMode :: Maybe Text,
    modelConfigNormalizeResult :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON ModelConfig where
  parseJSON = withObject "ModelConfig" $ \v -> do
    modelConfigModelType <- v .: "model_type"
    modelConfigEmbeddingDimension <- v .: "embedding_dimension"
    modelConfigFrameworkType <- v .: "framework_type"
    modelConfigAllConfig <- v .:? "all_config"
    modelConfigAdditionalConfig <- v .:? "additional_config"
    modelConfigPoolingMode <- v .:? "pooling_mode"
    modelConfigNormalizeResult <- v .:? "normalize_result"
    pure ModelConfig {..}

instance ToJSON ModelConfig where
  toJSON ModelConfig {..} =
    omitNulls
      [ "model_type" .= modelConfigModelType,
        "embedding_dimension" .= modelConfigEmbeddingDimension,
        "framework_type" .= modelConfigFrameworkType,
        "all_config" .= modelConfigAllConfig,
        "additional_config" .= modelConfigAdditionalConfig,
        "pooling_mode" .= modelConfigPoolingMode,
        "normalize_result" .= modelConfigNormalizeResult
      ]

-- | Response of @GET /_plugins/_ml/models/{model_id}@. The body is a bare
-- object (no envelope); the server returns every metadata field it has.
-- Most fields beyond @name@, @algorithm@, @version@ are conditionally
-- present depending on the model source (pretrained, custom, or remote
-- connector) and lifecycle state, so they are modelled as 'Maybe'.
--
-- Note: embedding-specific fields (@model_config@, @model_format@,
-- @model_content_*@) are typically absent for remote-connector models
-- (algorithm @remote@); callers serving remote models should not rely on
-- 'modelInfoModelConfig' being present.
data ModelInfo = ModelInfo
  { modelInfoModelId :: Maybe Text,
    modelInfoName :: Text,
    modelInfoAlgorithm :: Text,
    modelInfoVersion :: Text,
    modelInfoModelFormat :: Maybe ModelFormat,
    modelInfoModelState :: Maybe ModelState,
    modelInfoModelContentSizeInBytes :: Maybe Int64,
    modelInfoModelContentHashValue :: Maybe Text,
    modelInfoModelConfig :: Maybe ModelConfig,
    modelInfoIsEnabled :: Maybe Bool,
    modelInfoGroupId :: Maybe Text,
    modelInfoCreatedTime :: Maybe Int64,
    modelInfoLastUploadedTime :: Maybe Int64,
    modelInfoLastLoadedTime :: Maybe Int64,
    modelInfoTotalChunks :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON ModelInfo where
  parseJSON = withObject "ModelInfo" $ \v -> do
    modelInfoModelId <- v .:? "model_id"
    modelInfoName <- v .: "name"
    modelInfoAlgorithm <- v .: "algorithm"
    mModelVersion <- v .:? "model_version"
    modelInfoVersion <- case mModelVersion of
      Just ver -> pure ver
      Nothing -> v .: "version"
    modelInfoModelFormat <- v .:? "model_format"
    modelInfoModelState <- v .:? "model_state"
    modelInfoModelContentSizeInBytes <- v .:? "model_content_size_in_bytes"
    modelInfoModelContentHashValue <- v .:? "model_content_hash_value"
    modelInfoModelConfig <- v .:? "model_config"
    modelInfoIsEnabled <- v .:? "is_enabled"
    modelInfoGroupId <- v .:? "model_group_id"
    modelInfoCreatedTime <- v .:? "created_time"
    modelInfoLastUploadedTime <- v .:? "last_uploaded_time"
    modelInfoLastLoadedTime <- v .:? "last_loaded_time"
    modelInfoTotalChunks <- v .:? "total_chunks"
    pure ModelInfo {..}

instance ToJSON ModelInfo where
  toJSON ModelInfo {..} =
    omitNulls
      [ "model_id" .= modelInfoModelId,
        "name" .= modelInfoName,
        "algorithm" .= modelInfoAlgorithm,
        "version" .= modelInfoVersion,
        "model_format" .= modelInfoModelFormat,
        "model_state" .= modelInfoModelState,
        "model_content_size_in_bytes" .= modelInfoModelContentSizeInBytes,
        "model_content_hash_value" .= modelInfoModelContentHashValue,
        "model_config" .= modelInfoModelConfig,
        "is_enabled" .= modelInfoIsEnabled,
        "model_group_id" .= modelInfoGroupId,
        "created_time" .= modelInfoCreatedTime,
        "last_uploaded_time" .= modelInfoLastUploadedTime,
        "last_loaded_time" .= modelInfoLastLoadedTime,
        "total_chunks" .= modelInfoTotalChunks
      ]

-- | The @hits.total.relation@ discriminator on a model search
-- response. Mirrors the Security Analytics 'SARulesTotalRelation'
-- precedent: known values are decoded to specific constructors, and
-- any unknown value round-trips via 'ModelTotalRelationOther' so a
-- future plugin release does not break decoding.
data ModelTotalRelation
  = ModelTotalRelationEq
  | ModelTotalRelationGe
  | ModelTotalRelationOther Text
  deriving stock (Eq, Show)

modelTotalRelationText :: ModelTotalRelation -> Text
modelTotalRelationText = \case
  ModelTotalRelationEq -> "eq"
  ModelTotalRelationGe -> "ge"
  ModelTotalRelationOther t -> t

instance ToJSON ModelTotalRelation where
  toJSON = toJSON . modelTotalRelationText

instance FromJSON ModelTotalRelation where
  parseJSON = withText "ModelTotalRelation" $ \t ->
    pure $
      case t of
        "eq" -> ModelTotalRelationEq
        "ge" -> ModelTotalRelationGe
        other -> ModelTotalRelationOther other

-- | The @hits.total@ sub-object on a model search response
-- (@{value, relation}@).
data ModelTotal = ModelTotal
  { modelTotalValue :: Int64,
    modelTotalRelation :: ModelTotalRelation
  }
  deriving stock (Eq, Show)

instance FromJSON ModelTotal where
  parseJSON = withObject "ModelTotal" $ \o ->
    ModelTotal
      <$> o .: "value"
      <*> o .: "relation"

instance ToJSON ModelTotal where
  toJSON ModelTotal {..} =
    object
      [ "value" .= modelTotalValue,
        "relation" .= modelTotalRelation
      ]

-- | The @_shards@ sub-object on a model search response. Defined
-- locally under an @Model@ prefix (mirroring the 'SARulesShards'
-- precedent) rather than re-using the cluster-level 'ShardsResult'
-- envelope, which wraps the outer @{\"_shards\": {...}}@ shape — one
-- level too high for inline use here.
data ModelShards = ModelShards
  { modelShardsTotal :: Int,
    modelShardsSuccessful :: Int,
    modelShardsSkipped :: Int,
    modelShardsFailed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON ModelShards where
  parseJSON = withObject "ModelShards" $ \o ->
    ModelShards
      <$> o .:? "total" .!= 0
      <*> o .:? "successful" .!= 0
      <*> o .:? "skipped" .!= 0
      <*> o .:? "failed" .!= 0

instance ToJSON ModelShards where
  toJSON ModelShards {..} =
    object
      [ "total" .= modelShardsTotal,
        "successful" .= modelShardsSuccessful,
        "skipped" .= modelShardsSkipped,
        "failed" .= modelShardsFailed
      ]

-- | A single hit in @hits.hits[]@ on a model search response.
data ModelHit = ModelHit
  { modelHitIndex :: Maybe Text,
    modelHitId :: Text,
    modelHitVersion :: Maybe Int64,
    modelHitSeqNo :: Maybe Int64,
    modelHitPrimaryTerm :: Maybe Int64,
    modelHitScore :: Maybe Double,
    modelHitSource :: ModelInfo
  }
  deriving stock (Eq, Show)

instance FromJSON ModelHit where
  parseJSON = withObject "ModelHit" $ \o ->
    ModelHit
      <$> o .:? "_index"
      <*> o .: "_id"
      <*> o .:? "_version"
      <*> o .:? "_seq_no"
      <*> o .:? "_primary_term"
      <*> o .:? "_score"
      <*> o .: "_source"

instance ToJSON ModelHit where
  toJSON ModelHit {..} =
    omitNulls
      [ "_index" .= modelHitIndex,
        "_id" .= modelHitId,
        "_version" .= modelHitVersion,
        "_seq_no" .= modelHitSeqNo,
        "_primary_term" .= modelHitPrimaryTerm,
        "_score" .= modelHitScore,
        "_source" .= modelHitSource
      ]

-- | Response envelope for @POST /_plugins/_ml/models/_search@ and
-- @POST /_plugins/_ml/models/_list@. Decoded verbatim from the
-- standard OpenSearch search-response shape; the paging metadata
-- (@took@, @timed_out@, @_shards@, @hits.total@, @hits.max_score@)
-- is preserved alongside the model list so callers can drive
-- pagination and observe shard health.
data ModelSearchResponse = ModelSearchResponse
  { modelSearchResponseTook :: Int64,
    modelSearchResponseTimedOut :: Bool,
    modelSearchResponseShards :: ModelShards,
    modelSearchResponseTotal :: ModelTotal,
    modelSearchResponseMaxScore :: Maybe Double,
    modelSearchResponseHits :: [ModelHit]
  }
  deriving stock (Eq, Show)

instance FromJSON ModelSearchResponse where
  parseJSON = withObject "ModelSearchResponse" $ \o -> do
    hits <- o .: "hits"
    ModelSearchResponse
      <$> o .: "took"
      <*> o .: "timed_out"
      <*> o .: "_shards"
      <*> hits .: "total"
      <*> hits .:? "max_score"
      <*> hits .:? "hits" .!= []

instance ToJSON ModelSearchResponse where
  toJSON ModelSearchResponse {..} =
    object
      [ "took" .= modelSearchResponseTook,
        "timed_out" .= modelSearchResponseTimedOut,
        "_shards" .= modelSearchResponseShards,
        "hits"
          .= object
            [ "total" .= modelSearchResponseTotal,
              "max_score" .= modelSearchResponseMaxScore,
              "hits" .= modelSearchResponseHits
            ]
      ]
