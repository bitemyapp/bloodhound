{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.MLModel
  ( ModelId (..),
    AlgorithmName (..),
    ModelFormat (..),
    ModelState (..),
    ModelConfig (..),
    ModelInfo (..),
    RegisterModelRequest (..),
    MLTaskAck (..),
    DeployModelRequest (..),
  )
where

import Data.Int (Int64)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The ML Commons model APIs (see
-- <https://docs.opensearch.org/latest/ml-commons-plugin/api/model-apis/>)
-- cover the lifecycle of a model: register (asynchronously store the model
-- metadata and content), deploy (load chunks into memory on ML worker
-- nodes), predict (invoke a deployed model), and get (read metadata).
--
-- Registration and deployment are asynchronous: the POST returns a task
-- acknowledgement carrying a @task_id@ that the caller polls via the
-- separate Get ML Task API (@GET /_plugins/_ml/tasks/{task_id}@). The
-- acknowledgement shape is shared by both endpoints, modelled here as
-- 'MLTaskAck'.
--
-- The predict request body and response are model-specific (the same
-- endpoint serves classical algorithms like kmeans and remote connectors
-- whose @parameters@ and @inference_results@ have no fixed schema), so
-- 'predict' is typed at the boundary as an opaque 'Value' and callers
-- decode the payload with their own model-specific parser.

-- | A model ID for the @\/_plugins\/_ml\/models\/{model_id}@ path segment
-- and the @model_id@ field returned by register\/deploy. The value is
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
-- @model_format@ field of 'RegisterModelRequest' and 'ModelInfo'.
-- OpenSearch currently documents two values; unknown values parse-fail so
-- a future plugin release adding a third surfaces as a deliberate error
-- rather than a silent drop.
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
-- <https://docs.opensearch.org/latest/ml-commons-plugin/api/model-apis/get-model/>.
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
    modelInfoVersion <- v .: "version"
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

-- | Request body for @POST /_plugins/_ml/models/_register@. The register
-- API documents four model-source variants (pretrained, custom local,
-- sparse, remote-connector); rather than a closed 4-way sum type that
-- would push variant selection onto the caller, this is one general
-- record whose optional fields cover every variant. The server validates
-- the combination and returns HTTP 400 for nonsensical request shapes
-- (e.g. supplying both @url@ and @connector_id@). The inline
-- @connector@ spec is opaque JSON because its sub-shape is large and
-- covered by the dedicated Connector API pages.
data RegisterModelRequest = RegisterModelRequest
  { registerModelName :: Text,
    registerModelVersion :: Maybe Text,
    registerModelDescription :: Maybe Text,
    registerModelFormat :: Maybe ModelFormat,
    registerModelFunctionName :: Maybe Text,
    registerModelContentHashValue :: Maybe Text,
    registerModelConfig :: Maybe ModelConfig,
    registerModelUrl :: Maybe Text,
    registerModelGroupId :: Maybe Text,
    registerModelConnectorId :: Maybe Text,
    registerModelConnector :: Maybe Value,
    registerModelIsEnabled :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON RegisterModelRequest where
  parseJSON = withObject "RegisterModelRequest" $ \v -> do
    registerModelName <- v .: "name"
    registerModelVersion <- v .:? "version"
    registerModelDescription <- v .:? "description"
    registerModelFormat <- v .:? "model_format"
    registerModelFunctionName <- v .:? "function_name"
    registerModelContentHashValue <- v .:? "model_content_hash_value"
    registerModelConfig <- v .:? "model_config"
    registerModelUrl <- v .:? "url"
    registerModelGroupId <- v .:? "model_group_id"
    registerModelConnectorId <- v .:? "connector_id"
    registerModelConnector <- v .:? "connector"
    registerModelIsEnabled <- v .:? "is_enabled"
    pure RegisterModelRequest {..}

instance ToJSON RegisterModelRequest where
  toJSON RegisterModelRequest {..} =
    omitNulls
      [ "name" .= registerModelName,
        "version" .= registerModelVersion,
        "description" .= registerModelDescription,
        "model_format" .= registerModelFormat,
        "function_name" .= registerModelFunctionName,
        "model_content_hash_value" .= registerModelContentHashValue,
        "model_config" .= registerModelConfig,
        "url" .= registerModelUrl,
        "model_group_id" .= registerModelGroupId,
        "connector_id" .= registerModelConnectorId,
        "connector" .= registerModelConnector,
        "is_enabled" .= registerModelIsEnabled
      ]

-- | Shared acknowledgement returned by @POST /_plugins/_ml/models/_register@
-- and @POST /_plugins/_ml/models/{model_id}/_deploy@. Both endpoints are
-- asynchronous: @task_id@ identifies the polling handle (passed to the
-- separate Get ML Task API), @status@ is the task status at submit time
-- (typically @CREATED@). Register additionally echoes the new @model_id@;
-- deploy instead echoes a @task_type@ (typically @DEPLOY_MODEL@). Each
-- field is 'Maybe' so the same parser covers both endpoint-specific
-- shapes without a sum type.
data MLTaskAck = MLTaskAck
  { mlTaskAckTaskId :: Maybe Text,
    mlTaskAckStatus :: Maybe Text,
    mlTaskAckModelId :: Maybe Text,
    mlTaskAckTaskType :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON MLTaskAck where
  parseJSON = withObject "MLTaskAck" $ \v -> do
    mlTaskAckTaskId <- v .:? "task_id"
    mlTaskAckStatus <- v .:? "status"
    mlTaskAckModelId <- v .:? "model_id"
    mlTaskAckTaskType <- v .:? "task_type"
    pure MLTaskAck {..}

instance ToJSON MLTaskAck where
  toJSON MLTaskAck {..} =
    omitNulls
      [ "task_id" .= mlTaskAckTaskId,
        "status" .= mlTaskAckStatus,
        "model_id" .= mlTaskAckModelId,
        "task_type" .= mlTaskAckTaskType
      ]

-- | Optional request body for
-- @POST /_plugins/_ml/models/{model_id}/_deploy@. When 'Nothing' or when
-- 'deployModelRequestNodeIds' is @[]@ or 'Nothing', OpenSearch deploys to
-- every eligible ML worker node; supplying a non-empty list restricts
-- deployment to those node IDs.
newtype DeployModelRequest = DeployModelRequest
  { deployModelRequestNodeIds :: Maybe [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON DeployModelRequest where
  parseJSON = withObject "DeployModelRequest" $ \v -> do
    deployModelRequestNodeIds <- v .:? "node_ids"
    pure DeployModelRequest {..}

instance ToJSON DeployModelRequest where
  toJSON (DeployModelRequest mNodeIds) =
    omitNulls ["node_ids" .= mNodeIds]
