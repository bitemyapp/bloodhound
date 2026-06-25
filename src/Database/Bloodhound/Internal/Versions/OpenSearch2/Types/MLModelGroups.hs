{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.MLModelGroups
  ( ModelGroupId (..),
    ModelGroupAccessMode (..),
    RegisterModelGroupRequest (..),
    RegisterModelGroupResponse (..),
    UpdateModelGroupRequest (..),
    ModelGroupInfo (..),
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), withObject, withText, (.:), (.:?), (.=))
import Data.Int (Int64)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (omitNulls)

-- $schema
--
-- The ML Commons model group APIs (see
-- <https://docs.opensearch.org/2.18/ml-commons-plugin/api/model-group-apis/>,
-- introduced in OS 2.12) group related model versions behind a shared
-- access policy. A model group is the unit of @access_mode@ (@public@,
-- @private@, @restricted@) and @backend_roles@ for model access control.
--
-- /Naming asymmetry:/ the request bodies use the key @access_mode@, while
-- the get\/search responses use the shorter key @access@ for the same
-- value. This is reflected in the field decoders below.

-- | A model-group identifier for the
-- @\/_plugins\/_ml\/model_groups\/{model_group_id}@ path segment, assigned
-- by the server on register.
newtype ModelGroupId = ModelGroupId {unModelGroupId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | The @access_mode@ (request) \/ @access@ (response) enum. The plugin
-- emits these as lower-case strings. Unknown values decode to
-- 'ModelGroupAccessModeOther' so a future plugin release adding a mode
-- the client does not know about round-trips losslessly instead of
-- throwing.
data ModelGroupAccessMode
  = ModelGroupAccessModePublic
  | ModelGroupAccessModePrivate
  | ModelGroupAccessModeRestricted
  | ModelGroupAccessModeOther Text
  deriving stock (Eq, Show)

modelGroupAccessModeText :: ModelGroupAccessMode -> Text
modelGroupAccessModeText = \case
  ModelGroupAccessModePublic -> "public"
  ModelGroupAccessModePrivate -> "private"
  ModelGroupAccessModeRestricted -> "restricted"
  ModelGroupAccessModeOther t -> t

instance ToJSON ModelGroupAccessMode where
  toJSON = toJSON . modelGroupAccessModeText

instance FromJSON ModelGroupAccessMode where
  parseJSON = withText "ModelGroupAccessMode" $ \t ->
    pure $
      case t of
        "public" -> ModelGroupAccessModePublic
        "private" -> ModelGroupAccessModePrivate
        "restricted" -> ModelGroupAccessModeRestricted
        other -> ModelGroupAccessModeOther other

-- | Request body for @POST /_plugins/_ml/model_groups/_register@. Only
-- @name@ is required; @access_mode@, @backend_roles@, and
-- @add_all_backend_roles@ govern model access control and are only
-- honoured when the cluster has model access control enabled. Exactly
-- one of @backend_roles@ \/ @add_all_backend_roles@ is valid when
-- @access_mode = "restricted"@.
data RegisterModelGroupRequest = RegisterModelGroupRequest
  { registerModelGroupName :: Text,
    registerModelGroupDescription :: Maybe Text,
    registerModelGroupAccessMode :: Maybe ModelGroupAccessMode,
    registerModelGroupBackendRoles :: Maybe [Text],
    registerModelGroupAddAllBackendRoles :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON RegisterModelGroupRequest where
  parseJSON = withObject "RegisterModelGroupRequest" $ \v -> do
    registerModelGroupName <- v .: "name"
    registerModelGroupDescription <- v .:? "description"
    registerModelGroupAccessMode <- v .:? "access_mode"
    registerModelGroupBackendRoles <- v .:? "backend_roles"
    registerModelGroupAddAllBackendRoles <- v .:? "add_all_backend_roles"
    pure RegisterModelGroupRequest {..}

instance ToJSON RegisterModelGroupRequest where
  toJSON RegisterModelGroupRequest {..} =
    omitNulls
      [ "name" .= registerModelGroupName,
        "description" .= registerModelGroupDescription,
        "access_mode" .= registerModelGroupAccessMode,
        "backend_roles" .= registerModelGroupBackendRoles,
        "add_all_backend_roles" .= registerModelGroupAddAllBackendRoles
      ]

-- | Response of @POST /_plugins/_ml/model_groups/_register@:
-- @{model_group_id, status}@.
data RegisterModelGroupResponse = RegisterModelGroupResponse
  { registerModelGroupResponseId :: Maybe Text,
    registerModelGroupResponseStatus :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON RegisterModelGroupResponse where
  parseJSON = withObject "RegisterModelGroupResponse" $ \v -> do
    registerModelGroupResponseId <- v .:? "model_group_id"
    registerModelGroupResponseStatus <- v .:? "status"
    pure RegisterModelGroupResponse {..}

instance ToJSON RegisterModelGroupResponse where
  toJSON RegisterModelGroupResponse {..} =
    omitNulls
      [ "model_group_id" .= registerModelGroupResponseId,
        "status" .= registerModelGroupResponseStatus
      ]

-- | Request body for @PUT /_plugins/_ml/model_groups/{model_group_id}@.
-- Every field is 'Maybe' because the update endpoint accepts a partial
-- body: only the supplied keys are written.
data UpdateModelGroupRequest = UpdateModelGroupRequest
  { updateModelGroupName :: Maybe Text,
    updateModelGroupDescription :: Maybe Text,
    updateModelGroupAccessMode :: Maybe ModelGroupAccessMode,
    updateModelGroupBackendRoles :: Maybe [Text],
    updateModelGroupAddAllBackendRoles :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON UpdateModelGroupRequest where
  parseJSON = withObject "UpdateModelGroupRequest" $ \v -> do
    updateModelGroupName <- v .:? "name"
    updateModelGroupDescription <- v .:? "description"
    updateModelGroupAccessMode <- v .:? "access_mode"
    updateModelGroupBackendRoles <- v .:? "backend_roles"
    updateModelGroupAddAllBackendRoles <- v .:? "add_all_backend_roles"
    pure UpdateModelGroupRequest {..}

instance ToJSON UpdateModelGroupRequest where
  toJSON UpdateModelGroupRequest {..} =
    omitNulls
      [ "name" .= updateModelGroupName,
        "description" .= updateModelGroupDescription,
        "access_mode" .= updateModelGroupAccessMode,
        "backend_roles" .= updateModelGroupBackendRoles,
        "add_all_backend_roles" .= updateModelGroupAddAllBackendRoles
      ]

-- | Response of @GET /_plugins/_ml/model_groups/{model_group_id}@ and the
-- per-hit @_source@ of @/_plugins/_ml/model_groups/_search@. Note the
-- response key is @access@ (not @access_mode@).
data ModelGroupInfo = ModelGroupInfo
  { modelGroupName :: Maybe Text,
    modelGroupLatestVersion :: Maybe Int64,
    modelGroupDescription :: Maybe Text,
    modelGroupAccess :: Maybe ModelGroupAccessMode,
    modelGroupBackendRoles :: Maybe [Text],
    modelGroupCreatedTime :: Maybe Int64,
    modelGroupLastUpdatedTime :: Maybe Int64
  }
  deriving stock (Eq, Show)

instance FromJSON ModelGroupInfo where
  parseJSON = withObject "ModelGroupInfo" $ \v -> do
    modelGroupName <- v .:? "name"
    modelGroupLatestVersion <- v .:? "latest_version"
    modelGroupDescription <- v .:? "description"
    modelGroupAccess <- v .:? "access"
    modelGroupBackendRoles <- v .:? "backend_roles"
    modelGroupCreatedTime <- v .:? "created_time"
    modelGroupLastUpdatedTime <- v .:? "last_updated_time"
    pure ModelGroupInfo {..}

instance ToJSON ModelGroupInfo where
  toJSON ModelGroupInfo {..} =
    omitNulls
      [ "name" .= modelGroupName,
        "latest_version" .= modelGroupLatestVersion,
        "description" .= modelGroupDescription,
        "access" .= modelGroupAccess,
        "backend_roles" .= modelGroupBackendRoles,
        "created_time" .= modelGroupCreatedTime,
        "last_updated_time" .= modelGroupLastUpdatedTime
      ]
