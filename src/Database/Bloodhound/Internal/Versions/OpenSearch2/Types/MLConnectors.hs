{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.MLConnectors
  ( ConnectorId (..),
    ConnectorProtocol (..),
    MLConnectorAction (..),
    CreateConnectorRequest (..),
    CreateConnectorResponse (..),
    UpdateConnectorRequest (..),
    ConnectorInfo (..),
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, withObject, withText, (.:), (.:?), (.=))
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (omitNulls)

-- $schema
--
-- The ML Commons connector APIs (see
-- <https://docs.opensearch.org/2.18/ml-commons-plugin/api/connector-apis/>,
-- introduced in OS 2.12) manage remote-model connectors — the bridge
-- between ML Commons and an external model service (OpenAI, Bedrock,
-- SageMaker, ...). A connector bundles default @parameters@, encrypted
-- @credential@ variables, and one or more @actions@ (HTTP request
-- templates, typically a @predict@ action).
--
-- /Wire quirks honoured below:/
--
-- * @credential@ is write-only: accepted on create\/update but never
--   returned by get\/search, so it is absent from 'ConnectorInfo'.
-- * @version@ is sent as a JSON number but echoed back as a JSON string
--   on get\/search; the request uses 'Int' and the response uses 'Text'.
-- * Deletes are idempotent: a missing connector returns HTTP 200 with
--   @result = "not_found"@ rather than a 404.

-- | A connector identifier for the
-- @\/_plugins\/_ml\/connectors\/{connector_id}@ path segment, assigned
-- by the server on create.
newtype ConnectorId = ConnectorId {unConnectorId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | The @protocol@ enum on a connector. The plugin currently documents
-- two values; unknown values decode to 'ConnectorProtocolOther' for
-- forward compatibility.
data ConnectorProtocol
  = ConnectorProtocolHttp
  | ConnectorProtocolAwsSigv4
  | ConnectorProtocolOther Text
  deriving stock (Eq, Show)

connectorProtocolText :: ConnectorProtocol -> Text
connectorProtocolText = \case
  ConnectorProtocolHttp -> "http"
  ConnectorProtocolAwsSigv4 -> "aws_sigv4"
  ConnectorProtocolOther t -> t

instance ToJSON ConnectorProtocol where
  toJSON = toJSON . connectorProtocolText

instance FromJSON ConnectorProtocol where
  parseJSON = withText "ConnectorProtocol" $ \t ->
    pure $
      case t of
        "http" -> ConnectorProtocolHttp
        "aws_sigv4" -> ConnectorProtocolAwsSigv4
        other -> ConnectorProtocolOther other

-- | One entry in a connector's @actions@ array: an HTTP request template
-- (typically the @predict@ action). @url@, @headers@, and
-- @request_body@ carry @${parameters.*}@ / @${credential.*}@ template
-- references resolved by the plugin at invoke time, so they are kept as
-- opaque 'Text' \/ 'Value'. The optional @pre_process_function@ and
-- @post_process_function@ are Painless script strings run before\/after
-- the HTTP call.
data MLConnectorAction = MLConnectorAction
  { mlConnectorActionType :: Text,
    mlConnectorActionMethod :: Maybe Text,
    mlConnectorActionUrl :: Maybe Text,
    mlConnectorActionHeaders :: Maybe Value,
    mlConnectorActionRequestBody :: Maybe Text,
    mlConnectorActionPreProcessFunction :: Maybe Text,
    mlConnectorActionPostProcessFunction :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON MLConnectorAction where
  parseJSON = withObject "MLConnectorAction" $ \v -> do
    mlConnectorActionType <- v .: "action_type"
    mlConnectorActionMethod <- v .:? "method"
    mlConnectorActionUrl <- v .:? "url"
    mlConnectorActionHeaders <- v .:? "headers"
    mlConnectorActionRequestBody <- v .:? "request_body"
    mlConnectorActionPreProcessFunction <- v .:? "pre_process_function"
    mlConnectorActionPostProcessFunction <- v .:? "post_process_function"
    pure MLConnectorAction {..}

instance ToJSON MLConnectorAction where
  toJSON MLConnectorAction {..} =
    omitNulls
      [ "action_type" .= mlConnectorActionType,
        "method" .= mlConnectorActionMethod,
        "url" .= mlConnectorActionUrl,
        "headers" .= mlConnectorActionHeaders,
        "request_body" .= mlConnectorActionRequestBody,
        "pre_process_function" .= mlConnectorActionPreProcessFunction,
        "post_process_function" .= mlConnectorActionPostProcessFunction
      ]

-- | Request body for @POST /_plugins/_ml/connectors/_create@. @name@,
-- @description@, @version@, and @protocol@ are required by the plugin;
-- @parameters@ and @credential@ are opaque JSON objects (their sub-shape
-- is connector-blueprint-specific and large), and @actions@ is the list
-- of HTTP request templates. The optional access-control fields are only
-- honoured when model access control is enabled cluster-wide.
data CreateConnectorRequest = CreateConnectorRequest
  { createConnectorName :: Text,
    createConnectorDescription :: Maybe Text,
    createConnectorVersion :: Maybe Int,
    createConnectorProtocol :: Maybe ConnectorProtocol,
    createConnectorParameters :: Maybe Value,
    createConnectorCredential :: Maybe Value,
    createConnectorActions :: Maybe [MLConnectorAction],
    createConnectorBackendRoles :: Maybe [Text],
    createConnectorAccessMode :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON CreateConnectorRequest where
  parseJSON = withObject "CreateConnectorRequest" $ \v -> do
    createConnectorName <- v .: "name"
    createConnectorDescription <- v .:? "description"
    createConnectorVersion <- v .:? "version"
    createConnectorProtocol <- v .:? "protocol"
    createConnectorParameters <- v .:? "parameters"
    createConnectorCredential <- v .:? "credential"
    createConnectorActions <- v .:? "actions"
    createConnectorBackendRoles <- v .:? "backend_roles"
    createConnectorAccessMode <- v .:? "access_mode"
    pure CreateConnectorRequest {..}

instance ToJSON CreateConnectorRequest where
  toJSON CreateConnectorRequest {..} =
    omitNulls
      [ "name" .= createConnectorName,
        "description" .= createConnectorDescription,
        "version" .= createConnectorVersion,
        "protocol" .= createConnectorProtocol,
        "parameters" .= createConnectorParameters,
        "credential" .= createConnectorCredential,
        "actions" .= createConnectorActions,
        "backend_roles" .= createConnectorBackendRoles,
        "access_mode" .= createConnectorAccessMode
      ]

-- | Response of @POST /_plugins/_ml/connectors/_create@:
-- @{connector_id}@.
newtype CreateConnectorResponse = CreateConnectorResponse
  { createConnectorResponseId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON CreateConnectorResponse where
  parseJSON = withObject "CreateConnectorResponse" $ \v -> do
    createConnectorResponseId <- v .:? "connector_id"
    pure CreateConnectorResponse {..}

instance ToJSON CreateConnectorResponse where
  toJSON (CreateConnectorResponse mId) =
    omitNulls ["connector_id" .= mId]

-- | Request body for @PUT /_plugins/_ml/connectors/{connector_id}@. All
-- fields are 'Maybe' (partial update); omitted fields are preserved.
-- All models using the connector must be undeployed before updating.
data UpdateConnectorRequest = UpdateConnectorRequest
  { updateConnectorName :: Maybe Text,
    updateConnectorDescription :: Maybe Text,
    updateConnectorVersion :: Maybe Int,
    updateConnectorProtocol :: Maybe ConnectorProtocol,
    updateConnectorParameters :: Maybe Value,
    updateConnectorCredential :: Maybe Value,
    updateConnectorActions :: Maybe [MLConnectorAction],
    updateConnectorBackendRoles :: Maybe [Text],
    updateConnectorAccessMode :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON UpdateConnectorRequest where
  parseJSON = withObject "UpdateConnectorRequest" $ \v -> do
    updateConnectorName <- v .:? "name"
    updateConnectorDescription <- v .:? "description"
    updateConnectorVersion <- v .:? "version"
    updateConnectorProtocol <- v .:? "protocol"
    updateConnectorParameters <- v .:? "parameters"
    updateConnectorCredential <- v .:? "credential"
    updateConnectorActions <- v .:? "actions"
    updateConnectorBackendRoles <- v .:? "backend_roles"
    updateConnectorAccessMode <- v .:? "access_mode"
    pure UpdateConnectorRequest {..}

instance ToJSON UpdateConnectorRequest where
  toJSON UpdateConnectorRequest {..} =
    omitNulls
      [ "name" .= updateConnectorName,
        "description" .= updateConnectorDescription,
        "version" .= updateConnectorVersion,
        "protocol" .= updateConnectorProtocol,
        "parameters" .= updateConnectorParameters,
        "credential" .= updateConnectorCredential,
        "actions" .= updateConnectorActions,
        "backend_roles" .= updateConnectorBackendRoles,
        "access_mode" .= updateConnectorAccessMode
      ]

-- | Response of @GET /_plugins/_ml/connectors/{connector_id}@ and the
-- per-hit @_source@ of @/_plugins/_ml/connectors/_search@. The body is
-- the bare stored connector document (no envelope); @credential@ is
-- never returned. Note @version@ comes back as a string, not a number.
-- @backend_roles@ and @access_mode@ are present when model access
-- control is enabled cluster-wide.
data ConnectorInfo = ConnectorInfo
  { connectorInfoName :: Maybe Text,
    connectorInfoDescription :: Maybe Text,
    connectorInfoVersion :: Maybe Text,
    connectorInfoProtocol :: Maybe ConnectorProtocol,
    connectorInfoParameters :: Maybe Value,
    connectorInfoActions :: Maybe [MLConnectorAction],
    connectorInfoBackendRoles :: Maybe [Text],
    connectorInfoAccessMode :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ConnectorInfo where
  parseJSON = withObject "ConnectorInfo" $ \v -> do
    connectorInfoName <- v .:? "name"
    connectorInfoDescription <- v .:? "description"
    connectorInfoVersion <- v .:? "version"
    connectorInfoProtocol <- v .:? "protocol"
    connectorInfoParameters <- v .:? "parameters"
    connectorInfoActions <- v .:? "actions"
    connectorInfoBackendRoles <- v .:? "backend_roles"
    connectorInfoAccessMode <- v .:? "access_mode"
    pure ConnectorInfo {..}

instance ToJSON ConnectorInfo where
  toJSON ConnectorInfo {..} =
    omitNulls
      [ "name" .= connectorInfoName,
        "description" .= connectorInfoDescription,
        "version" .= connectorInfoVersion,
        "protocol" .= connectorInfoProtocol,
        "parameters" .= connectorInfoParameters,
        "actions" .= connectorInfoActions,
        "backend_roles" .= connectorInfoBackendRoles,
        "access_mode" .= connectorInfoAccessMode
      ]
