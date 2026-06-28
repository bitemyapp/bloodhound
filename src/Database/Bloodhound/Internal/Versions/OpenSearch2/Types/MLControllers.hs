{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.MLControllers
  ( ControllerConfig (..),
    ControllerCreateResponse (..),
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:?), (.=))
import Data.Aeson.Key (fromText, toText)
import Data.Aeson.KeyMap qualified as KM
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (omitNulls)
import Database.Bloodhound.Internal.Versions.OpenSearch2.Types.MLModel
  ( ModelRateLimiter (..),
  )

-- $schema
--
-- The ML Commons controller APIs (see
-- <https://docs.opensearch.org/2.18/ml-commons-plugin/api/controller-apis/>,
-- introduced in OS 2.12) enforce per-user rate limits on a deployed
-- model. A controller is keyed by the model's @model_id@ (there is no
-- separate controller id), and its body is a single @user_rate_limiter@
-- map from username to a @{limit, unit}@ entry. The per-entry shape is
-- identical to the model-level @rate_limiter@ in
-- "Database.Bloodhound.Internal.Versions.OpenSearch2.Types.MLModel", so
-- 'ModelRateLimiter' is reused here.
--
-- /Wire quirk:/ @limit@ is sent as a JSON number but echoed back as a
-- JSON string; the 'ModelRateLimiter' parser already tolerates both
-- shapes (its @limit@ is a stringified-double 'ModelRateLimit').
--
-- /Semantics:/ the effective per-user rate limit is the more restrictive
-- of the model-level limit (set via the Update Model API) and the
-- user-level limit set here.

-- | Request body for @POST@ \/ @PUT
-- /_plugins/_ml/controllers/{model_id}@ and response body of @GET
-- /_plugins/_ml/controllers/{model_id}@. The create response wraps the
-- echoed @model_id@ and a @status@ in 'ControllerCreateResponse' instead.
--
-- POST overwrites the entire @user_rate_limiter@ map; PUT updates
-- individual user entries, preserving others.
data ControllerConfig = ControllerConfig
  { -- | Optional on the request path segment; the plugin keys the stored
    -- document by @model_id@ and echoes it back on GET. Omitted when
    -- building a create\/update body (the id travels in the URL).
    controllerConfigModelId :: Maybe Text,
    controllerConfigUserRateLimiter :: M.Map Text ModelRateLimiter
  }
  deriving stock (Eq, Show)

instance FromJSON ControllerConfig where
  parseJSON = withObject "ControllerConfig" $ \v -> do
    controllerConfigModelId <- v .:? "model_id"
    mRateLimiter <- v .:? "user_rate_limiter"
    let controllerConfigUserRateLimiter = case mRateLimiter of
          Nothing -> M.empty
          Just o -> M.fromList [(toText k, r) | (k, r) <- KM.toList o]
    pure ControllerConfig {..}

instance ToJSON ControllerConfig where
  toJSON ControllerConfig {..} =
    omitNulls
      [ "model_id" .= controllerConfigModelId,
        "user_rate_limiter"
          .= object [fromText k .= toJSON v | (k, v) <- M.toList controllerConfigUserRateLimiter]
      ]

-- | Response of @POST /_plugins/_ml/controllers/{model_id}@ (create):
-- @{model_id, status}@, where @status@ is typically @CREATED@.
data ControllerCreateResponse = ControllerCreateResponse
  { controllerCreateResponseModelId :: Maybe Text,
    controllerCreateResponseStatus :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ControllerCreateResponse where
  parseJSON = withObject "ControllerCreateResponse" $ \v -> do
    controllerCreateResponseModelId <- v .:? "model_id"
    controllerCreateResponseStatus <- v .:? "status"
    pure ControllerCreateResponse {..}

instance ToJSON ControllerCreateResponse where
  toJSON ControllerCreateResponse {..} =
    omitNulls
      [ "model_id" .= controllerCreateResponseModelId,
        "status" .= controllerCreateResponseStatus
      ]
