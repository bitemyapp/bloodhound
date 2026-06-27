{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.Connectors
--
-- Request and response types for the Elasticsearch Connectors API
-- (@\/_connector*@, Elasticsearch 8.8+). A /connector/ is the
-- configuration entity the Elastic Connector Framework uses to sync an
-- external data source into an Elasticsearch index; a /connector sync
-- job/ represents a single run of that sync.
--
-- The API is ES8-specific (it does not exist in ES7 nor — under this
-- path — in OpenSearch, which exposes its own unrelated ML
-- @\/_plugins\/_ml\/connectors@ surface).
--
-- The response envelopes are deliberately /not/ uniform across the 29
-- operations, so this module declares a dedicated type per envelope
-- shape rather than one catch-all:
--
-- * Bare entity (GET)            — 'Connector' \/ 'ConnectorSyncJob'.
-- * @{"result": <string>}@       — 'ConnectorMutationResult' (check-in,
--   the 14 @update-*@ ops, sync-job @\/_cancel@).
-- * @{"result", "id"}@           — 'ConnectorCreateResponse' (POST and
--   PUT create).
-- * @{"id"}@ (bare, no result)   — 'ConnectorSyncJobCreateResponse'.
-- * @{"acknowledged": true}@     — 'Acknowledged' (DELETE).
-- * @{"count", "results"}@       — 'ConnectorListResponse' \/
--   'ConnectorSyncJobListResponse' (GET list).
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v8/group/endpoint-connector>.
module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.Connectors
  ( -- * Identity
    ConnectorId (..),
    unConnectorId,
    connectorIdLens,
    ConnectorSyncJobId (..),
    unConnectorSyncJobId,
    connectorSyncJobIdLens,

    -- * Entities (GET responses)
    Connector (..),
    ConnectorSyncJob (..),

    -- * Envelope responses
    ConnectorMutationResult (..),
    connectorMutationResultResultLens,
    ConnectorCreateResponse (..),
    connectorCreateResponseResultLens,
    connectorCreateResponseIdLens,
    ConnectorSyncJobCreateResponse (..),
    connectorSyncJobCreateResponseIdLens,
    ConnectorListResponse (..),
    connectorListResponseCountLens,
    connectorListResponseResultsLens,
    ConnectorSyncJobListResponse (..),
    connectorSyncJobListResponseCountLens,
    connectorSyncJobListResponseResultsLens,

    -- * List query parameters
    ConnectorListOptions (..),
    defaultConnectorListOptions,
    connectorListOptionsParams,
    ConnectorSyncJobListOptions (..),
    defaultConnectorSyncJobListOptions,
    connectorSyncJobListOptionsParams,

    -- * Create / update request bodies
    CreateConnectorRequest (..),
    defaultCreateConnectorRequest,
    UpdateConnectorApiKeyRequest (..),
    UpdateConnectorConfigurationRequest (..),
    UpdateConnectorErrorRequest (..),
    UpdateConnectorFeaturesRequest (..),
    UpdateConnectorFilteringRequest (..),
    UpdateConnectorFilteringValidationRequest (..),
    UpdateConnectorIndexNameRequest (..),
    UpdateConnectorNameDescriptionRequest (..),
    UpdateConnectorNativeRequest (..),
    UpdateConnectorPipelineRequest (..),
    UpdateConnectorSchedulingRequest (..),
    UpdateConnectorServiceTypeRequest (..),
    UpdateConnectorStatusRequest (..),
    CreateConnectorSyncJobRequest (..),
    ClaimConnectorSyncJobRequest (..),
    SetConnectorSyncJobErrorRequest (..),
    SetConnectorSyncJobStatsRequest (..),
  )
where

import Data.Aeson
import Data.Aeson.Key (fromText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports
  ( Hashable,
    Lens',
    lens,
    omitNulls,
    showText,
  )

------------------------------------------------------------------------------
-- Identity
------------------------------------------------------------------------------

-- | The @<connector_id>@ path segment of @\/_connector\/<connector_id>@.
newtype ConnectorId = ConnectorId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unConnectorId :: ConnectorId -> Text
unConnectorId (ConnectorId x) = x

connectorIdLens :: Lens' ConnectorId Text
connectorIdLens = lens unConnectorId (\_ y -> ConnectorId y)

-- | The @<connector_sync_job_id>@ path segment of
-- @\/_connector\/_sync_job\/<connector_sync_job_id>@.
newtype ConnectorSyncJobId = ConnectorSyncJobId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unConnectorSyncJobId :: ConnectorSyncJobId -> Text
unConnectorSyncJobId (ConnectorSyncJobId x) = x

connectorSyncJobIdLens :: Lens' ConnectorSyncJobId Text
connectorSyncJobIdLens =
  lens unConnectorSyncJobId (\_ y -> ConnectorSyncJobId y)

------------------------------------------------------------------------------
-- Entities (bare GET responses)
------------------------------------------------------------------------------

-- The stable scalar fields typed out of 'Connector'; everything else
-- (the @configuration@, @filtering@, @pipeline@, @scheduling@,
-- @features@, @custom_scheduling@, @sync_cursor@ sub-objects and the
-- string-or-number timestamp fields) lands in the 'cExtras'
-- forward-compat catch-all. The catch-all keeps the decoder robust to
-- the large and fast-moving connector schema.
connectorKnownKeys :: [Text]
connectorKnownKeys =
  [ "id",
    "name",
    "description",
    "index_name",
    "is_native",
    "language",
    "service_type",
    "status",
    "error",
    "api_key_id",
    "api_key_secret_id",
    "sync_now"
  ]

-- | A connector entity, as returned by @GET /_connector/{id}@. The
-- operationally-useful scalar fields are typed; the complex
-- sub-objects and timestamps land in 'cExtras' as an opaque
-- 'KeyMap'.
data Connector = Connector
  { cId :: Maybe Text,
    cName :: Maybe Text,
    cDescription :: Maybe Text,
    cIndexName :: Maybe Text,
    cIsNative :: Maybe Bool,
    cLanguage :: Maybe Text,
    cServiceType :: Maybe Text,
    cStatus :: Maybe Text,
    cError :: Maybe Text,
    cApiKeyId :: Maybe Text,
    cApiKeySecretId :: Maybe Text,
    cSyncNow :: Maybe Bool,
    cExtras :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON Connector where
  parseJSON = withObject "Connector" $ \o -> do
    cId <- o .:? "id"
    cName <- o .:? "name"
    cDescription <- o .:? "description"
    cIndexName <- o .:? "index_name"
    cIsNative <- o .:? "is_native"
    cLanguage <- o .:? "language"
    cServiceType <- o .:? "service_type"
    cStatus <- o .:? "status"
    cError <- o .:? "error"
    cApiKeyId <- o .:? "api_key_id"
    cApiKeySecretId <- o .:? "api_key_secret_id"
    cSyncNow <- o .:? "sync_now"
    let cExtras = stripKeys connectorKnownKeys o
    pure Connector {..}

instance ToJSON Connector where
  toJSON Connector {..} =
    mergeExtras cExtras $
      omitNulls $
        catMaybes
          [ ("id",) . toJSON <$> cId,
            ("name",) . toJSON <$> cName,
            ("description",) . toJSON <$> cDescription,
            ("index_name",) . toJSON <$> cIndexName,
            ("is_native",) . toJSON <$> cIsNative,
            ("language",) . toJSON <$> cLanguage,
            ("service_type",) . toJSON <$> cServiceType,
            ("status",) . toJSON <$> cStatus,
            ("error",) . toJSON <$> cError,
            ("api_key_id",) . toJSON <$> cApiKeyId,
            ("api_key_secret_id",) . toJSON <$> cApiKeySecretId,
            ("sync_now",) . toJSON <$> cSyncNow
          ]

connectorSyncJobKnownKeys :: [Text]
connectorSyncJobKnownKeys =
  ["id", "job_type", "trigger_method", "status", "error", "worker_hostname"]

-- | A connector sync-job entity, as returned by
-- @GET /_connector/_sync_job/{id}@. The stable scalar fields are
-- typed; the @connector@ sub-object, timestamps and per-run counts
-- land in 'csjExtras'.
data ConnectorSyncJob = ConnectorSyncJob
  { csjId :: Maybe Text,
    csjJobType :: Maybe Text,
    csjTriggerMethod :: Maybe Text,
    csjStatus :: Maybe Text,
    csjError :: Maybe Text,
    csjWorkerHostname :: Maybe Text,
    csjExtras :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON ConnectorSyncJob where
  parseJSON = withObject "ConnectorSyncJob" $ \o -> do
    csjId <- o .:? "id"
    csjJobType <- o .:? "job_type"
    csjTriggerMethod <- o .:? "trigger_method"
    csjStatus <- o .:? "status"
    csjError <- o .:? "error"
    csjWorkerHostname <- o .:? "worker_hostname"
    let csjExtras = stripKeys connectorSyncJobKnownKeys o
    pure ConnectorSyncJob {..}

instance ToJSON ConnectorSyncJob where
  toJSON ConnectorSyncJob {..} =
    mergeExtras csjExtras $
      omitNulls $
        catMaybes
          [ ("id",) . toJSON <$> csjId,
            ("job_type",) . toJSON <$> csjJobType,
            ("trigger_method",) . toJSON <$> csjTriggerMethod,
            ("status",) . toJSON <$> csjStatus,
            ("error",) . toJSON <$> csjError,
            ("worker_hostname",) . toJSON <$> csjWorkerHostname
          ]

------------------------------------------------------------------------------
-- Envelope responses
------------------------------------------------------------------------------

-- | Response of the connector mutations that return @{"result": <string>}@:
-- 'checkInConnector', every @updateConnector*@ and
-- 'cancelConnectorSyncJob'. The @result@ string is a short status token
-- (e.g. @"created"@, @"updated"@, @"cancelled"@, @"noop"@).
newtype ConnectorMutationResult = ConnectorMutationResult
  { cmrResult :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ConnectorMutationResult where
  parseJSON = withObject "ConnectorMutationResult" $ \o ->
    ConnectorMutationResult <$> o .:? "result"

instance ToJSON ConnectorMutationResult where
  toJSON (ConnectorMutationResult r) =
    omitNulls $ catMaybes [("result",) . toJSON <$> r]

connectorMutationResultResultLens ::
  Lens' ConnectorMutationResult (Maybe Text)
connectorMutationResultResultLens =
  lens cmrResult (\x y -> x {cmrResult = y})

-- | Response of @POST /_connector@ and @PUT /_connector/{id}@ (create).
-- Carries the @result@ status token and the assigned @id@.
data ConnectorCreateResponse = ConnectorCreateResponse
  { ccrResult :: Maybe Text,
    ccrId :: Maybe ConnectorId
  }
  deriving stock (Eq, Show)

instance FromJSON ConnectorCreateResponse where
  parseJSON = withObject "ConnectorCreateResponse" $ \o ->
    ConnectorCreateResponse
      <$> o .:? "result"
      <*> (fmap ConnectorId <$> o .:? "id")

instance ToJSON ConnectorCreateResponse where
  toJSON ConnectorCreateResponse {..} =
    omitNulls $
      catMaybes
        [ ("result",) . toJSON <$> ccrResult,
          ("id",) . toJSON <$> ccrId
        ]

connectorCreateResponseResultLens ::
  Lens' ConnectorCreateResponse (Maybe Text)
connectorCreateResponseResultLens =
  lens ccrResult (\x y -> x {ccrResult = y})

connectorCreateResponseIdLens ::
  Lens' ConnectorCreateResponse (Maybe ConnectorId)
connectorCreateResponseIdLens =
  lens ccrId (\x y -> x {ccrId = y})

-- | Response of @POST /_connector/_sync_job@ (create sync job). Unlike
-- 'ConnectorCreateResponse' this is a bare @{"id": ...}@ with no
-- @result@ field — the envelope inconsistency is intentional and
-- documented in the module Haddock.
newtype ConnectorSyncJobCreateResponse = ConnectorSyncJobCreateResponse
  { sjcrId :: Maybe ConnectorSyncJobId
  }
  deriving stock (Eq, Show)

instance FromJSON ConnectorSyncJobCreateResponse where
  parseJSON = withObject "ConnectorSyncJobCreateResponse" $ \o ->
    ConnectorSyncJobCreateResponse
      <$> (fmap ConnectorSyncJobId <$> o .:? "id")

instance ToJSON ConnectorSyncJobCreateResponse where
  toJSON (ConnectorSyncJobCreateResponse i) =
    omitNulls $ catMaybes [("id",) . toJSON <$> i]

connectorSyncJobCreateResponseIdLens ::
  Lens' ConnectorSyncJobCreateResponse (Maybe ConnectorSyncJobId)
connectorSyncJobCreateResponseIdLens =
  lens sjcrId (\x y -> x {sjcrId = y})

-- | Response of @GET /_connector@ (list all connectors). The server
-- returns a total @count@ and a @results@ array of 'Connector'.
data ConnectorListResponse = ConnectorListResponse
  { clrCount :: Maybe Word,
    clrResults :: [Connector]
  }
  deriving stock (Eq, Show)

instance FromJSON ConnectorListResponse where
  parseJSON = withObject "ConnectorListResponse" $ \o ->
    ConnectorListResponse
      <$> o .:? "count"
      <*> o .:? "results" .!= []

instance ToJSON ConnectorListResponse where
  toJSON ConnectorListResponse {..} =
    omitNulls $
      catMaybes
        [ ("count",) . toJSON <$> clrCount,
          Just ("results" .= clrResults)
        ]

connectorListResponseCountLens :: Lens' ConnectorListResponse (Maybe Word)
connectorListResponseCountLens =
  lens clrCount (\x y -> x {clrCount = y})

connectorListResponseResultsLens ::
  Lens' ConnectorListResponse [Connector]
connectorListResponseResultsLens =
  lens clrResults (\x y -> x {clrResults = y})

-- | Response of @GET /_connector/_sync_job@ (list all sync jobs).
data ConnectorSyncJobListResponse = ConnectorSyncJobListResponse
  { csjlrCount :: Maybe Word,
    csjlrResults :: [ConnectorSyncJob]
  }
  deriving stock (Eq, Show)

instance FromJSON ConnectorSyncJobListResponse where
  parseJSON = withObject "ConnectorSyncJobListResponse" $ \o ->
    ConnectorSyncJobListResponse
      <$> o .:? "count"
      <*> o .:? "results" .!= []

instance ToJSON ConnectorSyncJobListResponse where
  toJSON ConnectorSyncJobListResponse {..} =
    omitNulls $
      catMaybes
        [ ("count",) . toJSON <$> csjlrCount,
          Just ("results" .= csjlrResults)
        ]

connectorSyncJobListResponseCountLens ::
  Lens' ConnectorSyncJobListResponse (Maybe Word)
connectorSyncJobListResponseCountLens =
  lens csjlrCount (\x y -> x {csjlrCount = y})

connectorSyncJobListResponseResultsLens ::
  Lens' ConnectorSyncJobListResponse [ConnectorSyncJob]
connectorSyncJobListResponseResultsLens =
  lens csjlrResults (\x y -> x {csjlrResults = y})

------------------------------------------------------------------------------
-- List query parameters
------------------------------------------------------------------------------

-- | URI parameters accepted by @GET /_connector@. Every field is
-- 'Maybe'; 'defaultConnectorListOptions' emits no query string.
data ConnectorListOptions = ConnectorListOptions
  { cloFrom :: Maybe Word,
    cloSize :: Maybe Word,
    cloIndexName :: Maybe Text,
    cloConnectorName :: Maybe Text,
    cloServiceType :: Maybe Text,
    cloQuery :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultConnectorListOptions :: ConnectorListOptions
defaultConnectorListOptions =
  ConnectorListOptions
    { cloFrom = Nothing,
      cloSize = Nothing,
      cloIndexName = Nothing,
      cloConnectorName = Nothing,
      cloServiceType = Nothing,
      cloQuery = Nothing
    }

connectorListOptionsParams :: ConnectorListOptions -> [(Text, Maybe Text)]
connectorListOptionsParams ConnectorListOptions {..} =
  catMaybes
    [ ("from",) . Just . showText <$> cloFrom,
      ("size",) . Just . showText <$> cloSize,
      ("index_name",) . Just <$> cloIndexName,
      ("connector_name",) . Just <$> cloConnectorName,
      ("service_type",) . Just <$> cloServiceType,
      ("q",) . Just <$> cloQuery
    ]

-- | URI parameters accepted by @GET /_connector/_sync_job@.
data ConnectorSyncJobListOptions = ConnectorSyncJobListOptions
  { csjloFrom :: Maybe Word,
    csjloSize :: Maybe Word,
    csjloStatus :: Maybe Text,
    csjloConnectorId :: Maybe Text,
    csjloJobType :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultConnectorSyncJobListOptions :: ConnectorSyncJobListOptions
defaultConnectorSyncJobListOptions =
  ConnectorSyncJobListOptions
    { csjloFrom = Nothing,
      csjloSize = Nothing,
      csjloStatus = Nothing,
      csjloConnectorId = Nothing,
      csjloJobType = Nothing
    }

connectorSyncJobListOptionsParams ::
  ConnectorSyncJobListOptions -> [(Text, Maybe Text)]
connectorSyncJobListOptionsParams ConnectorSyncJobListOptions {..} =
  catMaybes
    [ ("from",) . Just . showText <$> csjloFrom,
      ("size",) . Just . showText <$> csjloSize,
      ("status",) . Just <$> csjloStatus,
      ("connector_id",) . Just <$> csjloConnectorId,
      ("job_type",) . Just <$> csjloJobType
    ]

------------------------------------------------------------------------------
-- Create / update request bodies
------------------------------------------------------------------------------

-- | Request body of @POST /_connector@ and @PUT /_connector/{id}@
-- (create or full replace). Every field is optional — the server mints
-- defaults — but a useful connector typically sets at least 'ccrName',
-- 'ccrIndexName' and 'ccrServiceType'.
data CreateConnectorRequest = CreateConnectorRequest
  { ccrDescription :: Maybe Text,
    ccrIndexName :: Maybe Text,
    ccrIsNative :: Maybe Bool,
    ccrLanguage :: Maybe Text,
    ccrName :: Maybe Text,
    ccrServiceType :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultCreateConnectorRequest :: CreateConnectorRequest
defaultCreateConnectorRequest =
  CreateConnectorRequest
    { ccrDescription = Nothing,
      ccrIndexName = Nothing,
      ccrIsNative = Nothing,
      ccrLanguage = Nothing,
      ccrName = Nothing,
      ccrServiceType = Nothing
    }

instance ToJSON CreateConnectorRequest where
  toJSON CreateConnectorRequest {..} =
    omitNulls
      [ "description" .= ccrDescription,
        "index_name" .= ccrIndexName,
        "is_native" .= ccrIsNative,
        "language" .= ccrLanguage,
        "name" .= ccrName,
        "service_type" .= ccrServiceType
      ]

instance FromJSON CreateConnectorRequest where
  parseJSON = withObject "CreateConnectorRequest" $ \o ->
    CreateConnectorRequest
      <$> o .:? "description"
      <*> o .:? "index_name"
      <*> o .:? "is_native"
      <*> o .:? "language"
      <*> o .:? "name"
      <*> o .:? "service_type"

-- | Body of @PUT /_connector/{id}/_api_key_id@.
data UpdateConnectorApiKeyRequest = UpdateConnectorApiKeyRequest
  { uakrApiKeyId :: Maybe Text,
    uakrApiKeySecretId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorApiKeyRequest where
  toJSON UpdateConnectorApiKeyRequest {..} =
    omitNulls
      [ "api_key_id" .= uakrApiKeyId,
        "api_key_secret_id" .= uakrApiKeySecretId
      ]

instance FromJSON UpdateConnectorApiKeyRequest where
  parseJSON = withObject "UpdateConnectorApiKeyRequest" $ \o ->
    UpdateConnectorApiKeyRequest
      <$> o .:? "api_key_id"
      <*> o .:? "api_key_secret_id"

-- | Body of @PUT /_connector/{id}/_configuration@. The
-- @configuration@ \/ @values@ sub-objects are connector-specific and
-- version-evolving, so they are carried as opaque 'Value'.
data UpdateConnectorConfigurationRequest = UpdateConnectorConfigurationRequest
  { ucrConfiguration :: Maybe Value,
    ucrValues :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorConfigurationRequest where
  toJSON UpdateConnectorConfigurationRequest {..} =
    omitNulls
      [ "configuration" .= ucrConfiguration,
        "values" .= ucrValues
      ]

instance FromJSON UpdateConnectorConfigurationRequest where
  parseJSON = withObject "UpdateConnectorConfigurationRequest" $ \o ->
    UpdateConnectorConfigurationRequest
      <$> o .:? "configuration"
      <*> o .:? "values"

-- | Body of @PUT /_connector/{id}/_error@. A non-null 'uerError' flips
-- the connector status to @error@; 'Nothing' (encoded as JSON null on
-- the wire by the builder) clears it and flips the status to
-- @connected@.
newtype UpdateConnectorErrorRequest = UpdateConnectorErrorRequest
  { uerError :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorErrorRequest where
  toJSON (UpdateConnectorErrorRequest e) = object ["error" .= e]

instance FromJSON UpdateConnectorErrorRequest where
  parseJSON = withObject "UpdateConnectorErrorRequest" $ \o ->
    UpdateConnectorErrorRequest <$> o .:? "error"

-- | Body of @PUT /_connector/{id}/_features@. The @features@ object
-- (DLS, incremental, sync-rule overrides) is opaque 'Value'.
newtype UpdateConnectorFeaturesRequest = UpdateConnectorFeaturesRequest
  { ufrFeatures :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorFeaturesRequest where
  toJSON (UpdateConnectorFeaturesRequest f) = object ["features" .= f]

instance FromJSON UpdateConnectorFeaturesRequest where
  parseJSON = withObject "UpdateConnectorFeaturesRequest" $ \o ->
    UpdateConnectorFeaturesRequest <$> o .:? "features"

-- | Body of @PUT /_connector/{id}/_filtering@. The draft filtering
-- arrays (basic + advanced sync rules) are opaque 'Value'.
data UpdateConnectorFilteringRequest = UpdateConnectorFilteringRequest
  { uflrFiltering :: Maybe Value,
    uflrRules :: Maybe Value,
    uflrAdvancedSnippet :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorFilteringRequest where
  toJSON UpdateConnectorFilteringRequest {..} =
    omitNulls
      [ "filtering" .= uflrFiltering,
        "rules" .= uflrRules,
        "advanced_snippet" .= uflrAdvancedSnippet
      ]

instance FromJSON UpdateConnectorFilteringRequest where
  parseJSON = withObject "UpdateConnectorFilteringRequest" $ \o ->
    UpdateConnectorFilteringRequest
      <$> o .:? "filtering"
      <*> o .:? "rules"
      <*> o .:? "advanced_snippet"

-- | Body of @PUT /_connector/{id}/_filtering/_validation@. The draft
-- filtering validation object is opaque 'Value'.
newtype UpdateConnectorFilteringValidationRequest = UpdateConnectorFilteringValidationRequest
  { ucvrValidation :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorFilteringValidationRequest where
  toJSON (UpdateConnectorFilteringValidationRequest v) =
    object ["validation" .= v]

instance FromJSON UpdateConnectorFilteringValidationRequest where
  parseJSON = withObject "UpdateConnectorFilteringValidationRequest" $ \o ->
    UpdateConnectorFilteringValidationRequest <$> o .:? "validation"

-- | Body of @PUT /_connector/{id}/_index_name@. 'Nothing' clears the
-- destination index.
newtype UpdateConnectorIndexNameRequest = UpdateConnectorIndexNameRequest
  { uinrIndexName :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorIndexNameRequest where
  toJSON (UpdateConnectorIndexNameRequest n) = object ["index_name" .= n]

instance FromJSON UpdateConnectorIndexNameRequest where
  parseJSON = withObject "UpdateConnectorIndexNameRequest" $ \o ->
    UpdateConnectorIndexNameRequest <$> o .:? "index_name"

-- | Body of @PUT /_connector/{id}/_name@.
data UpdateConnectorNameDescriptionRequest = UpdateConnectorNameDescriptionRequest
  { undrName :: Maybe Text,
    undrDescription :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorNameDescriptionRequest where
  toJSON UpdateConnectorNameDescriptionRequest {..} =
    omitNulls
      [ "name" .= undrName,
        "description" .= undrDescription
      ]

instance FromJSON UpdateConnectorNameDescriptionRequest where
  parseJSON = withObject "UpdateConnectorNameDescriptionRequest" $ \o ->
    UpdateConnectorNameDescriptionRequest
      <$> o .:? "name"
      <*> o .:? "description"

-- | Body of @PUT /_connector/{id}/_native@.
newtype UpdateConnectorNativeRequest = UpdateConnectorNativeRequest
  { unrIsNative :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorNativeRequest where
  toJSON (UpdateConnectorNativeRequest n) = object ["is_native" .= n]

instance FromJSON UpdateConnectorNativeRequest where
  parseJSON = withObject "UpdateConnectorNativeRequest" $ \o ->
    UpdateConnectorNativeRequest <$> o .:? "is_native"

-- | Body of @PUT /_connector/{id}/_pipeline@. The ingest pipeline
-- definition is opaque 'Value'.
newtype UpdateConnectorPipelineRequest = UpdateConnectorPipelineRequest
  { uprPipeline :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorPipelineRequest where
  toJSON (UpdateConnectorPipelineRequest p) = object ["pipeline" .= p]

instance FromJSON UpdateConnectorPipelineRequest where
  parseJSON = withObject "UpdateConnectorPipelineRequest" $ \o ->
    UpdateConnectorPipelineRequest <$> o .:? "pipeline"

-- | Body of @PUT /_connector/{id}/_scheduling@. The scheduling object
-- is opaque 'Value'.
newtype UpdateConnectorSchedulingRequest = UpdateConnectorSchedulingRequest
  { usrScheduling :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorSchedulingRequest where
  toJSON (UpdateConnectorSchedulingRequest s) = object ["scheduling" .= s]

instance FromJSON UpdateConnectorSchedulingRequest where
  parseJSON = withObject "UpdateConnectorSchedulingRequest" $ \o ->
    UpdateConnectorSchedulingRequest <$> o .:? "scheduling"

-- | Body of @PUT /_connector/{id}/_service_type@.
newtype UpdateConnectorServiceTypeRequest = UpdateConnectorServiceTypeRequest
  { ustrServiceType :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorServiceTypeRequest where
  toJSON (UpdateConnectorServiceTypeRequest s) =
    object ["service_type" .= s]

instance FromJSON UpdateConnectorServiceTypeRequest where
  parseJSON = withObject "UpdateConnectorServiceTypeRequest" $ \o ->
    UpdateConnectorServiceTypeRequest <$> o .:? "service_type"

-- | Body of @PUT /_connector/{id}/_status@.
newtype UpdateConnectorStatusRequest = UpdateConnectorStatusRequest
  { ustr2Status :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateConnectorStatusRequest where
  toJSON (UpdateConnectorStatusRequest s) = object ["status" .= s]

instance FromJSON UpdateConnectorStatusRequest where
  parseJSON = withObject "UpdateConnectorStatusRequest" $ \o ->
    UpdateConnectorStatusRequest <$> o .:? "status"

-- | Body of @POST /_connector/_sync_job@ (create sync job). The
-- @id@ names the connector to run, @job_type@ selects @full@,
-- @incremental@ or @access_control@, and @trigger_method@ is
-- @scheduled@ or @on_demand@.
data CreateConnectorSyncJobRequest = CreateConnectorSyncJobRequest
  { csjrId :: Maybe Text,
    csjrJobType :: Maybe Text,
    csjrTriggerMethod :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON CreateConnectorSyncJobRequest where
  toJSON CreateConnectorSyncJobRequest {..} =
    omitNulls
      [ "id" .= csjrId,
        "job_type" .= csjrJobType,
        "trigger_method" .= csjrTriggerMethod
      ]

instance FromJSON CreateConnectorSyncJobRequest where
  parseJSON = withObject "CreateConnectorSyncJobRequest" $ \o ->
    CreateConnectorSyncJobRequest
      <$> o .:? "id"
      <*> o .:? "job_type"
      <*> o .:? "trigger_method"

-- | Body of @PUT /_connector/_sync_job/{id}/_claim@.
data ClaimConnectorSyncJobRequest = ClaimConnectorSyncJobRequest
  { csrSyncCursor :: Maybe Value,
    csrWorkerHostname :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON ClaimConnectorSyncJobRequest where
  toJSON ClaimConnectorSyncJobRequest {..} =
    omitNulls
      [ "sync_cursor" .= csrSyncCursor,
        "worker_hostname" .= csrWorkerHostname
      ]

instance FromJSON ClaimConnectorSyncJobRequest where
  parseJSON = withObject "ClaimConnectorSyncJobRequest" $ \o ->
    ClaimConnectorSyncJobRequest
      <$> o .:? "sync_cursor"
      <*> o .:? "worker_hostname"

-- | Body of @PUT /_connector/_sync_job/{id}/_error@.
newtype SetConnectorSyncJobErrorRequest = SetConnectorSyncJobErrorRequest
  { ssjerError :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON SetConnectorSyncJobErrorRequest where
  toJSON (SetConnectorSyncJobErrorRequest e) = object ["error" .= e]

instance FromJSON SetConnectorSyncJobErrorRequest where
  parseJSON = withObject "SetConnectorSyncJobErrorRequest" $ \o ->
    SetConnectorSyncJobErrorRequest <$> o .:? "error"

-- | Body of @PUT /_connector/_sync_job/{id}/_stats@. Every field is
-- optional; the server updates only the supplied counters. The
-- @last_seen@ and @metadata@ fields are opaque 'Value' (their shape is
-- connector-specific).
data SetConnectorSyncJobStatsRequest = SetConnectorSyncJobStatsRequest
  { ssjsrDeletedDocumentCount :: Maybe Word,
    ssjsrIndexedDocumentCount :: Maybe Word,
    ssjsrIndexedDocumentVolume :: Maybe Word,
    ssjsrTotalDocumentCount :: Maybe Word,
    ssjsrLastSeen :: Maybe Value,
    ssjsrMetadata :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON SetConnectorSyncJobStatsRequest where
  toJSON SetConnectorSyncJobStatsRequest {..} =
    omitNulls
      [ "deleted_document_count" .= ssjsrDeletedDocumentCount,
        "indexed_document_count" .= ssjsrIndexedDocumentCount,
        "indexed_document_volume" .= ssjsrIndexedDocumentVolume,
        "total_document_count" .= ssjsrTotalDocumentCount,
        "last_seen" .= ssjsrLastSeen,
        "metadata" .= ssjsrMetadata
      ]

instance FromJSON SetConnectorSyncJobStatsRequest where
  parseJSON = withObject "SetConnectorSyncJobStatsRequest" $ \o ->
    SetConnectorSyncJobStatsRequest
      <$> o .:? "deleted_document_count"
      <*> o .:? "indexed_document_count"
      <*> o .:? "indexed_document_volume"
      <*> o .:? "total_document_count"
      <*> o .:? "last_seen"
      <*> o .:? "metadata"

------------------------------------------------------------------------------
-- Helpers (forward-compat catch-all, mirroring the Watcher module)
------------------------------------------------------------------------------

stripKeys :: [Text] -> KeyMap Value -> Maybe (KeyMap Value)
stripKeys keys km =
  let stripped = foldr (KM.delete . fromText) km keys
   in if KM.null stripped then Nothing else Just stripped

mergeExtras :: Maybe (KeyMap Value) -> Value -> Value
mergeExtras Nothing base = base
mergeExtras (Just extras) (Object base) =
  Object (KM.union base extras)
mergeExtras _ base = base
