{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.MLProfile
  ( MLProfileRequest (..),
    MLProfilePredictRequestStats (..),
    MLProfileModel (..),
    MLProfileNode (..),
    MLProfileResponse (..),
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.:?), (.=))
import Data.Aeson.Key (fromText, toText)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (omitNulls)
import Database.Bloodhound.Internal.Versions.OpenSearch2.Types.MLModel
  ( ModelState (..),
  )

-- $schema
--
-- The ML Commons profile API (see
-- <https://docs.opensearch.org/2.18/ml-commons-plugin/api/profile/>) is a
-- single GET endpoint with five path forms that reports runtime
-- information about deployed models and ML tasks, keyed by ML worker
-- node:
--
-- * @GET /_plugins/_ml/profile@
-- * @GET /_plugins/_ml/profile/models@
-- * @GET /_plugins/_ml/profile/models/{model_id}@
-- * @GET /_plugins/_ml/profile/tasks@
-- * @GET /_plugins/_ml/profile/tasks/{task_id}@
--
-- The @model_id@ \/ @task_id@ path segments accept comma-separated values
-- to fetch multiple profiles at once. The bare @_profile@ form
-- additionally accepts an optional request body (modelled here as
-- 'MLProfileRequest') to filter by node and to toggle task \/ model
-- inclusion.
--
-- The response is a node-keyed envelope (@{\"nodes\": {...}}@); each node
-- in turn carries a model-keyed map of per-model runtime state
-- ('MLProfileModel'), including latency percentile stats
-- ('MLProfilePredictRequestStats'). By default the plugin monitors the
-- last 100 predict requests (configurable via the
-- @plugins.ml_commons.monitoring_request_count@ cluster setting).

-- | Optional request body for the bare @GET /_plugins/_ml/profile@ form.
-- All fields are optional: @node_ids@ restricts to specific nodes,
-- @model_ids@ \/ @task_ids@ restrict to specific models \/ tasks, and
-- the two @return_all_*@ flags toggle whether task \/ model profiles are
-- included (default true for both).
data MLProfileRequest = MLProfileRequest
  { mlProfileRequestNodeIds :: Maybe [Text],
    mlProfileRequestModelIds :: Maybe [Text],
    mlProfileRequestTaskIds :: Maybe [Text],
    mlProfileRequestReturnAllTasks :: Maybe Bool,
    mlProfileRequestReturnAllModels :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON MLProfileRequest where
  parseJSON = withObject "MLProfileRequest" $ \v -> do
    mlProfileRequestNodeIds <- v .:? "node_ids"
    mlProfileRequestModelIds <- v .:? "model_ids"
    mlProfileRequestTaskIds <- v .:? "task_ids"
    mlProfileRequestReturnAllTasks <- v .:? "return_all_tasks"
    mlProfileRequestReturnAllModels <- v .:? "return_all_models"
    pure MLProfileRequest {..}

instance ToJSON MLProfileRequest where
  toJSON MLProfileRequest {..} =
    omitNulls
      [ "node_ids" .= mlProfileRequestNodeIds,
        "model_ids" .= mlProfileRequestModelIds,
        "task_ids" .= mlProfileRequestTaskIds,
        "return_all_tasks" .= mlProfileRequestReturnAllTasks,
        "return_all_models" .= mlProfileRequestReturnAllModels
      ]

-- | The @predict_request_stats@ sub-object on a model profile: latency
-- in milliseconds. @count@ is an integer; the percentile and aggregate
-- fields are floats. Every field is 'Maybe' because a model that has not
-- yet served a predict emits only @count = 0@ (or omits stats entirely).
data MLProfilePredictRequestStats = MLProfilePredictRequestStats
  { mlProfileStatsCount :: Maybe Integer,
    mlProfileStatsMax :: Maybe Double,
    mlProfileStatsMin :: Maybe Double,
    mlProfileStatsAverage :: Maybe Double,
    mlProfileStatsP50 :: Maybe Double,
    mlProfileStatsP90 :: Maybe Double,
    mlProfileStatsP99 :: Maybe Double
  }
  deriving stock (Eq, Show)

instance FromJSON MLProfilePredictRequestStats where
  parseJSON = withObject "MLProfilePredictRequestStats" $ \v -> do
    mlProfileStatsCount <- v .:? "count"
    mlProfileStatsMax <- v .:? "max"
    mlProfileStatsMin <- v .:? "min"
    mlProfileStatsAverage <- v .:? "average"
    mlProfileStatsP50 <- v .:? "p50"
    mlProfileStatsP90 <- v .:? "p90"
    mlProfileStatsP99 <- v .:? "p99"
    pure MLProfilePredictRequestStats {..}

instance ToJSON MLProfilePredictRequestStats where
  toJSON MLProfilePredictRequestStats {..} =
    omitNulls
      [ "count" .= mlProfileStatsCount,
        "max" .= mlProfileStatsMax,
        "min" .= mlProfileStatsMin,
        "average" .= mlProfileStatsAverage,
        "p50" .= mlProfileStatsP50,
        "p90" .= mlProfileStatsP90,
        "p99" .= mlProfileStatsP99
      ]

-- | Per-model runtime state under a node. @worker_nodes@ is the plugin's
-- routing table for the model (which nodes host chunks). @predictor@ is
-- an opaque JVM class handle string.
data MLProfileModel = MLProfileModel
  { mlProfileModelModelState :: Maybe ModelState,
    mlProfileModelPredictor :: Maybe Text,
    mlProfileModelWorkerNodes :: Maybe [Text],
    mlProfileModelPredictRequestStats :: Maybe MLProfilePredictRequestStats
  }
  deriving stock (Eq, Show)

instance FromJSON MLProfileModel where
  parseJSON = withObject "MLProfileModel" $ \v -> do
    mlProfileModelModelState <- v .:? "model_state"
    mlProfileModelPredictor <- v .:? "predictor"
    mlProfileModelWorkerNodes <- v .:? "worker_nodes"
    mlProfileModelPredictRequestStats <- v .:? "predict_request_stats"
    pure MLProfileModel {..}

instance ToJSON MLProfileModel where
  toJSON MLProfileModel {..} =
    omitNulls
      [ "model_state" .= mlProfileModelModelState,
        "predictor" .= mlProfileModelPredictor,
        "worker_nodes" .= mlProfileModelWorkerNodes,
        "predict_request_stats" .= mlProfileModelPredictRequestStats
      ]

-- | Per-node entry in the profile response. The @models@ map is keyed by
-- model id; @tasks@ is optional (present when @return_all_tasks@ is
-- true). @tasks@ is kept as an opaque 'Value' because its sub-shape is
-- plugin-version-dependent and the typed surface above only models the
-- model-profile form.
data MLProfileNode = MLProfileNode
  { mlProfileNodeModels :: M.Map Text MLProfileModel,
    mlProfileNodeTasks :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON MLProfileNode where
  parseJSON = withObject "MLProfileNode" $ \v -> do
    mModels <- v .:? "models"
    let mlProfileNodeModels = case mModels of
          Nothing -> M.empty
          Just o -> M.fromList [(toText k, r) | (k, r) <- KM.toList o]
    mlProfileNodeTasks <- v .:? "tasks"
    pure MLProfileNode {..}

instance ToJSON MLProfileNode where
  toJSON MLProfileNode {..} =
    omitNulls
      [ "models" .= object [fromText k .= toJSON m | (k, m) <- M.toList mlProfileNodeModels],
        "tasks" .= mlProfileNodeTasks
      ]

-- | Response of every @GET /_plugins/_ml/profile*@ form:
-- @{\"nodes\": {<node_id>: {...}}}@.
newtype MLProfileResponse = MLProfileResponse
  { mlProfileResponseNodes :: M.Map Text MLProfileNode
  }
  deriving stock (Eq, Show)

instance FromJSON MLProfileResponse where
  parseJSON = withObject "MLProfileResponse" $ \v -> do
    mNodes <- v .:? "nodes"
    let mlProfileResponseNodes = case mNodes of
          Nothing -> M.empty
          Just o -> M.fromList [(toText k, r) | (k, r) <- KM.toList o]
    pure MLProfileResponse {..}

instance ToJSON MLProfileResponse where
  toJSON (MLProfileResponse m) =
    object
      [ "nodes" .= object [fromText k .= toJSON n | (k, n) <- M.toList m]
      ]
