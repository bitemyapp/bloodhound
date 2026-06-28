{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.MLModel
  ( ModelId (..),
    AlgorithmName (..),
    ModelFormat (..),
    ModelState (..),
    ModelConfig (..),
    ModelInfo (..),
    RegisterModelRequest (..),
    MLTaskAck (..),
    DeployModelRequest (..),
    UndeployModelResponse (..),
    ModelNodeUndeployStats (..),
    UpdateModelRequest (..),
    ModelRateLimiter (..),
    ModelRateLimit (..),
    ModelRateLimiterUnit (..),
    ModelSearchResponse (..),
    ModelShards (..),
    ModelTotal (..),
    ModelTotalRelation (..),
    ModelHit (..),
  )
where

import Data.Aeson.Key (fromText, toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Int (Int64)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The ML Commons model APIs (see
-- <https://docs.opensearch.org/3.7/ml-commons-plugin/api/model-apis/>)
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
-- <https://docs.opensearch.org/3.7/ml-commons-plugin/api/model-apis/get-model/>.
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
    registerModelIsEnabled :: Maybe Bool,
    registerModelProvisionedBy :: Maybe Text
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
    registerModelProvisionedBy <- v .:? "provisioned_by"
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
        "is_enabled" .= registerModelIsEnabled,
        "provisioned_by" .= registerModelProvisionedBy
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

-- | Response of @POST /_plugins/_ml/models/{model_id}/_undeploy@. Unlike
-- the other model lifecycle endpoints, undeploy is /synchronous/ and
-- returns a node-keyed stats map rather than a task ack: each ML
-- worker node that hosted chunks of the model reports the resulting
-- per-model state (typically @UNDEPLOYED@). The shape is therefore
-- @{"<node_id>": {"stats": {"<model_id>": "UNDEPLOYED"}}}@.
-- See <https://docs.opensearch.org/3.7/ml-commons-plugin/api/model-apis/undeploy-model/>.
newtype UndeployModelResponse = UndeployModelResponse
  { undeployModelResponseNodes :: M.Map Text ModelNodeUndeployStats
  }
  deriving stock (Eq, Show)

instance FromJSON UndeployModelResponse where
  parseJSON = withObject "UndeployModelResponse" $ \o ->
    UndeployModelResponse . M.fromList
      <$> traverse parseNodeEntry (KM.toList o)
    where
      parseNodeEntry (k, v) = (\parsed -> (toText k, parsed)) <$> parseJSON v

instance ToJSON UndeployModelResponse where
  toJSON (UndeployModelResponse m) =
    object [(fromText k .= toJSON v) | (k, v) <- M.toList m]

-- | The per-node value of 'UndeployModelResponse':
-- @{"stats": {"<model_id>": "UNDEPLOYED"}}@.
newtype ModelNodeUndeployStats = ModelNodeUndeployStats
  { modelNodeUndeployStatsStats :: M.Map Text Text
  }
  deriving stock (Eq, Show)

instance FromJSON ModelNodeUndeployStats where
  parseJSON = withObject "ModelNodeUndeployStats" $ \v -> do
    stats <- v .: "stats"
    inner <- traverse parseModelEntry (KM.toList stats)
    pure (ModelNodeUndeployStats (M.fromList inner))
    where
      parseModelEntry (k, v) = (\parsed -> (toText k, parsed)) <$> parseJSON v

instance ToJSON ModelNodeUndeployStats where
  toJSON (ModelNodeUndeployStats m) =
    object [("stats" .= object [(fromText k .= toJSON v) | (k, v) <- M.toList m])]

-- | Request body for @PUT /_plugins/_ml/models/{model_id}@. Every
-- field is 'Maybe' because the update endpoint accepts a partial
-- body: only the supplied keys are written. The documented updatable
-- fields are @name@, @description@, @is_enabled@, @model_group_id@,
-- @model_config@, @connector@, @connector_id@, @rate_limiter@,
-- @guardrails@, and @interface@. The last four are opaque JSON
-- objects whose sub-shape is plugin-defined and forward-compat, so
-- they are typed as 'Value'.
-- See <https://docs.opensearch.org/3.7/ml-commons-plugin/api/model-apis/update-model/>.
data UpdateModelRequest = UpdateModelRequest
  { updateModelName :: Maybe Text,
    updateModelDescription :: Maybe Text,
    updateModelIsEnabled :: Maybe Bool,
    updateModelGroupId :: Maybe Text,
    updateModelConfig :: Maybe ModelConfig,
    updateModelConnectorId :: Maybe Text,
    updateModelConnector :: Maybe Value,
    updateModelRateLimiter :: Maybe ModelRateLimiter,
    updateModelGuardrails :: Maybe Value,
    updateModelInterface :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON UpdateModelRequest where
  parseJSON = withObject "UpdateModelRequest" $ \v -> do
    updateModelName <- v .:? "name"
    updateModelDescription <- v .:? "description"
    updateModelIsEnabled <- v .:? "is_enabled"
    updateModelGroupId <- v .:? "model_group_id"
    updateModelConfig <- v .:? "model_config"
    updateModelConnectorId <- v .:? "connector_id"
    updateModelConnector <- v .:? "connector"
    updateModelRateLimiter <- v .:? "rate_limiter"
    updateModelGuardrails <- v .:? "guardrails"
    updateModelInterface <- v .:? "interface"
    pure UpdateModelRequest {..}

instance ToJSON UpdateModelRequest where
  toJSON UpdateModelRequest {..} =
    omitNulls
      [ "name" .= updateModelName,
        "description" .= updateModelDescription,
        "is_enabled" .= updateModelIsEnabled,
        "model_group_id" .= updateModelGroupId,
        "model_config" .= updateModelConfig,
        "connector_id" .= updateModelConnectorId,
        "connector" .= updateModelConnector,
        "rate_limiter" .= updateModelRateLimiter,
        "guardrails" .= updateModelGuardrails,
        "interface" .= updateModelInterface
      ]

-- | The @unit@ enum on the @rate_limiter@ sub-object. The ML Commons
-- plugin documents seven uppercase values matching Java
-- @TimeUnit@-style names.
data ModelRateLimiterUnit
  = ModelRateLimiterUnitDays
  | ModelRateLimiterUnitHours
  | ModelRateLimiterUnitMicroseconds
  | ModelRateLimiterUnitMilliseconds
  | ModelRateLimiterUnitMinutes
  | ModelRateLimiterUnitNanoseconds
  | ModelRateLimiterUnitSeconds
  deriving stock (Eq, Show)

instance FromJSON ModelRateLimiterUnit where
  parseJSON = withText "ModelRateLimiterUnit" $ \case
    "DAYS" -> pure ModelRateLimiterUnitDays
    "HOURS" -> pure ModelRateLimiterUnitHours
    "MICROSECONDS" -> pure ModelRateLimiterUnitMicroseconds
    "MILLISECONDS" -> pure ModelRateLimiterUnitMilliseconds
    "MINUTES" -> pure ModelRateLimiterUnitMinutes
    "NANOSECONDS" -> pure ModelRateLimiterUnitNanoseconds
    "SECONDS" -> pure ModelRateLimiterUnitSeconds
    other -> fail ("unknown rate_limiter unit: " <> T.unpack other)

instance ToJSON ModelRateLimiterUnit where
  toJSON = \case
    ModelRateLimiterUnitDays -> "DAYS"
    ModelRateLimiterUnitHours -> "HOURS"
    ModelRateLimiterUnitMicroseconds -> "MICROSECONDS"
    ModelRateLimiterUnitMilliseconds -> "MILLISECONDS"
    ModelRateLimiterUnitMinutes -> "MINUTES"
    ModelRateLimiterUnitNanoseconds -> "NANOSECONDS"
    ModelRateLimiterUnitSeconds -> "SECONDS"

-- | The @limit@ field on the @rate_limiter@ sub-object. The spec types
-- this as a @StringifiedDouble@: the server may emit it as a JSON number
-- or as a JSON string containing the decimal representation. Decoding
-- accepts both shapes; encoding always emits a JSON number.
newtype ModelRateLimit = ModelRateLimit {unModelRateLimit :: Double}
  deriving stock (Eq, Ord, Show)

instance FromJSON ModelRateLimit where
  parseJSON (Number n) = pure (ModelRateLimit (realToFrac n))
  parseJSON (String s) = case readMay (T.unpack s) of
    Just d -> pure (ModelRateLimit d)
    Nothing -> fail ("invalid rate_limiter limit: " <> T.unpack s)
  parseJSON v = typeMismatch "ModelRateLimit" v

instance ToJSON ModelRateLimit where
  toJSON (ModelRateLimit d) = toJSON d

-- | The @rate_limiter@ sub-object on 'UpdateModelRequest'. Documented
-- with two fields: @limit@ (number) and @unit@ (string). Both are
-- 'Maybe' so partial updates of one field round-trip cleanly.
data ModelRateLimiter = ModelRateLimiter
  { modelRateLimiterLimit :: Maybe ModelRateLimit,
    modelRateLimiterUnit :: Maybe ModelRateLimiterUnit
  }
  deriving stock (Eq, Show)

instance FromJSON ModelRateLimiter where
  parseJSON = withObject "ModelRateLimiter" $ \v -> do
    modelRateLimiterLimit <- v .:? "limit"
    modelRateLimiterUnit <- v .:? "unit"
    pure ModelRateLimiter {..}

instance ToJSON ModelRateLimiter where
  toJSON ModelRateLimiter {..} =
    omitNulls
      [ "limit" .= modelRateLimiterLimit,
        "unit" .= modelRateLimiterUnit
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
