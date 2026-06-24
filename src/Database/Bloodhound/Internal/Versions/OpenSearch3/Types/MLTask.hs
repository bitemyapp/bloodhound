{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.MLTask
  ( MLTaskId (..),
    MLTaskType (..),
    MLTaskState (..),
    MLTaskInfo (..),
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), withObject, withText, (.:?), (.=))
import Data.Int (Int64)
import Data.Text (Text)
import Data.Vector (toList)
import Database.Bloodhound.Internal.Utils.Imports (omitNulls)

-- $schema
--
-- The @GET /_plugins/_ml/tasks/{task_id}@ endpoint
-- (<https://docs.opensearch.org/latest/ml-commons-plugin/api/model-apis/get-task/>)
-- returns the current state of a single ML Commons task. Tasks are created by
-- the asynchronous model APIs (@POST /_plugins/_ml/models/_register@,
-- @POST /_plugins/_ml/models/{id}/_deploy@, training, ...) and survive until
-- they are cleaned up by the plugin. A caller polls 'getMLTask' with the
-- @task_id@ returned by the submit endpoint until 'mlTaskInfoState' reaches
-- 'MLTaskStateCompleted' or 'MLTaskStateFailed'.
--
-- The response shape is small and stable, so it is modelled as a typed
-- record. Every field is 'Maybe' because the plugin emits different subsets
-- depending on the task's lifecycle state (a @CREATED@ task has no
-- @last_update_time@; a @FAILED@ task carries an @error@ string; etc.) and
-- because the @task_type@ \/ @state@ enums gain values across plugin
-- releases. The enum decoders fall through to an @Other@ constructor for
-- unknown values rather than failing, so a newer plugin emitting a task type
-- the client does not know about round-trips losslessly instead of throwing
-- — the same forward-compatibility rationale documented for the dynamic
-- bodies of 'Database.Bloodhound.OpenSearch3.Types.NeuralStats'.
--
-- /Note/: the @worker_node@ field changed shape between OpenSearch versions.
-- OS 1.x emits a single string; OS 2.x+ emits an array of strings. The
-- 'FromJSON' instance tolerates both shapes (coercing a single string to a
-- one-element list) so the same client works against every backend version
-- without forcing a parse failure on either.

-- | A task identifier for the ML Commons plugin's
-- @\/_plugins\/_ml\/tasks\/{task_id}@ path segment. The value is the opaque
-- string returned in the @task_id@ field of @POST /_plugins/_ml/models/_register@
-- and friends; we wrap 'Text' so the value round-trips through JSON as a bare
-- string but is distinct from 'KnnNodeId' \/ 'NeuralNodeId' \/ the ES-core
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Task.TaskInfo' id at the
-- type level.
newtype MLTaskId = MLTaskId {unMLTaskId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | The @task_type@ enum reported by 'getMLTask'. The plugin emits this as an
-- upper-snake-case string (@REGISTER_MODEL@, @DEPLOY_MODEL@, ...). The set
-- grows across releases (remote / streaming / async variants landed in OS 2.x
-- and 3.x); unknown values decode to 'MLTaskTypeOther' so the client does not
-- break when polling a task whose type the library has not been taught about.
data MLTaskType
  = MLTaskTypeRegisterModel
  | MLTaskTypeDeployModel
  | MLTaskTypeTraining
  | MLTaskTypeRegisterRemoteModel
  | MLTaskTypeDeployRemoteModel
  | MLTaskTypeOther Text
  deriving stock (Eq, Show)

instance ToJSON MLTaskType where
  toJSON = toJSON . renderMLTaskType

instance FromJSON MLTaskType where
  parseJSON = withText "MLTaskType" $ \case
    "REGISTER_MODEL" -> pure MLTaskTypeRegisterModel
    "DEPLOY_MODEL" -> pure MLTaskTypeDeployModel
    "TRAINING" -> pure MLTaskTypeTraining
    "REGISTER_REMOTE_MODEL" -> pure MLTaskTypeRegisterRemoteModel
    "DEPLOY_REMOTE_MODEL" -> pure MLTaskTypeDeployRemoteModel
    other -> pure (MLTaskTypeOther other)

renderMLTaskType :: MLTaskType -> Text
renderMLTaskType = \case
  MLTaskTypeRegisterModel -> "REGISTER_MODEL"
  MLTaskTypeDeployModel -> "DEPLOY_MODEL"
  MLTaskTypeTraining -> "TRAINING"
  MLTaskTypeRegisterRemoteModel -> "REGISTER_REMOTE_MODEL"
  MLTaskTypeDeployRemoteModel -> "DEPLOY_REMOTE_MODEL"
  MLTaskTypeOther t -> t

-- | The @state@ enum reported by 'getMLTask'. The lifecycle is
-- @CREATED -> RUNNING -> COMPLETED@ on success or @FAILED@ on error; the
-- plugin additionally emits @NOT_FOUND@ when the supplied task id has been
-- cleaned up. Unknown values decode to 'MLTaskStateOther' for forward
-- compatibility.
data MLTaskState
  = MLTaskStateCreated
  | MLTaskStateRunning
  | MLTaskStateCompleted
  | MLTaskStateFailed
  | MLTaskStateNotFound
  | MLTaskStateOther Text
  deriving stock (Eq, Show)

instance ToJSON MLTaskState where
  toJSON = toJSON . renderMLTaskState

instance FromJSON MLTaskState where
  parseJSON = withText "MLTaskState" $ \case
    "CREATED" -> pure MLTaskStateCreated
    "RUNNING" -> pure MLTaskStateRunning
    "COMPLETED" -> pure MLTaskStateCompleted
    "FAILED" -> pure MLTaskStateFailed
    "NOT_FOUND" -> pure MLTaskStateNotFound
    other -> pure (MLTaskStateOther other)

renderMLTaskState :: MLTaskState -> Text
renderMLTaskState = \case
  MLTaskStateCreated -> "CREATED"
  MLTaskStateRunning -> "RUNNING"
  MLTaskStateCompleted -> "COMPLETED"
  MLTaskStateFailed -> "FAILED"
  MLTaskStateNotFound -> "NOT_FOUND"
  MLTaskStateOther t -> t

-- | Response of @GET /_plugins/_ml/tasks/{task_id}@. Every field is 'Maybe'
-- because the plugin emits different subsets depending on the task's
-- lifecycle state and the OpenSearch version (see the module-level docs).
data MLTaskInfo = MLTaskInfo
  { mlTaskInfoTaskId :: Maybe Text,
    mlTaskInfoModelId :: Maybe Text,
    mlTaskInfoTaskType :: Maybe MLTaskType,
    mlTaskInfoFunctionName :: Maybe Text,
    mlTaskInfoState :: Maybe MLTaskState,
    mlTaskInfoWorkerNode :: Maybe [Text],
    mlTaskInfoCreateTime :: Maybe Int64,
    mlTaskInfoLastUpdateTime :: Maybe Int64,
    mlTaskInfoIsAsync :: Maybe Bool,
    mlTaskInfoError :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON MLTaskInfo where
  parseJSON = withObject "MLTaskInfo" $ \o -> do
    mlTaskInfoTaskId <- o .:? "task_id"
    mlTaskInfoModelId <- o .:? "model_id"
    mlTaskInfoTaskType <- o .:? "task_type"
    mlTaskInfoFunctionName <- o .:? "function_name"
    mlTaskInfoState <- o .:? "state"
    mWorkerNode <- o .:? "worker_node"
    let mlTaskInfoWorkerNode = case mWorkerNode of
          Nothing -> Nothing
          Just (String s) -> Just [s]
          Just (Array xs) -> Just [t | String t <- toList xs]
          Just _ -> Nothing
    mlTaskInfoCreateTime <- o .:? "create_time"
    mlTaskInfoLastUpdateTime <- o .:? "last_update_time"
    mlTaskInfoIsAsync <- o .:? "is_async"
    mlTaskInfoError <- o .:? "error"
    return MLTaskInfo {..}

instance ToJSON MLTaskInfo where
  toJSON MLTaskInfo {..} =
    omitNulls
      [ "task_id" .= mlTaskInfoTaskId,
        "model_id" .= mlTaskInfoModelId,
        "task_type" .= mlTaskInfoTaskType,
        "function_name" .= mlTaskInfoFunctionName,
        "state" .= mlTaskInfoState,
        "worker_node" .= mlTaskInfoWorkerNode,
        "create_time" .= mlTaskInfoCreateTime,
        "last_update_time" .= mlTaskInfoLastUpdateTime,
        "is_async" .= mlTaskInfoIsAsync,
        "error" .= mlTaskInfoError
      ]
