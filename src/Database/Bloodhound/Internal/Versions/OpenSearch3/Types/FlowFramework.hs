{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.FlowFramework
  ( WorkflowId (..),
    WorkflowTemplate (..),
    WorkflowVersion (..),
    WorkflowState (..),
    workflowStateText,
    WorkflowEntry (..),
    WorkflowNode (..),
    WorkflowEdge (..),
    NodeInputs (..),
    nodeInputsType,
    CreateConnectorUserInputs (..),
    WorkflowConnectorAction (..),
    RegisterRemoteModelUserInputs (..),
    DeployModelUserInputs (..),
    CreateIndexUserInputs (..),
    CreateIngestPipelineUserInputs (..),
    ResourceCreated (..),
    CreateWorkflowResponse (..),
    CreateWorkflowOptions (..),
    defaultCreateWorkflowOptions,
    createWorkflowOptionsParams,
    ValidationMode (..),
    validationModeText,
    ProvisionOptions (..),
    defaultProvisionOptions,
    provisionOptionsParams,
    DeleteWorkflowOptions (..),
    defaultDeleteWorkflowOptions,
    deleteWorkflowOptionsParams,
    DeprovisionWorkflowOptions (..),
    defaultDeprovisionWorkflowOptions,
    deprovisionWorkflowOptionsParams,
    DeprovisionWorkflowResponse (..),
    WorkflowStateOptions (..),
    defaultWorkflowStateOptions,
    workflowStateOptionsParams,
    WorkflowStateResponse (..),
    WorkflowStep (..),
    WorkflowStepsResponse (..),
    WorkflowStepsOptions (..),
    defaultWorkflowStepsOptions,
    workflowStepsOptionsParams,
  )
where

import Data.Aeson
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The Flow Framework plugin (see
-- <https://docs.opensearch.org/3.7/automating-configurations/flow-framework/>)
-- automates the provisioning of AI/ML workflows: a caller submits a
-- /workflow template/ describing the resources to stand up (connectors,
-- models, ingest pipelines, indices, ...) and the dependencies between
-- them, and the plugin materializes the whole graph as a single
-- operation.
--
-- The lifecycle is:
--
-- (1) 'createWorkflow' persists the template (returns a 'WorkflowId').
-- (2) 'provisionWorkflow' walks the template's @provision@ entry and
--     creates the resources in dependency order.
-- (3) 'getWorkflow' reads back the stored template.
-- (4) 'deleteWorkflow' removes the stored template (resources must be
--     deprovisioned separately).
--
-- The plugin ships 24 step @type@s registered by @WorkflowStepFactory@.
-- Five of them cover the flagship \"stand up semantic search / RAG\"
-- flow and are modelled here as typed records; the remaining 19
-- (deprovisioning steps, rare registration paths, noop) round-trip
-- through the 'OtherInputs' escape hatch so adding a new type to the
-- plugin does not require a library release.
--
-- Doc ambiguities handled here deliberately:
--
-- * Status codes are nowhere documented for any of the four endpoints
--   we expose. We treat all four as 'StatusDependant' (matching the
--   'deleteModel' / 'deleteNotificationConfig' precedent) so 4xx
--   surfaces as 'EsError' rather than throwing. Verify against a live
--   cluster if you depend on the exact codes.
-- * The delete response is the raw index-delete envelope, not
--   'Acknowledged'. We reuse 'IndexedDocument' (matching the
--   'deleteISMPolicy' / 'deleteModel' precedent).
-- * The @WorkflowState@ enum is under-documented (only @COMPLETED@
--   and @PROVISIONING@ appear in the four endpoint pages). The known
--   values are modelled here as a sum type; unknown values parse into
--   the 'WorkflowStateOther' escape hatch so a future plugin release
--   adding a new state does not break decode.
-- * The @workflows@ map is documented as accepting only the
--   @provision@ key today. We type it as a 'Map' 'Text' 'WorkflowEntry'
--   so the wire shape is preserved when the plugin widens the surface.
-- * The bead acceptance for bloodhound-egf named a @retryWorkflow@
--   endpoint (@POST .../workflow/{id}/_retry@) that does not exist
--   upstream: there is no @RestRetryWorkflowAction@ in
--   @opensearch-project/flow-framework@ and the OS docs site documents
--   no such endpoint. Intentionally not implemented; revisit if a
--   future plugin release adds it.

-- | A workflow ID for the
-- @\/_plugins\/_flow_framework\/workflow\/{workflow_id}@ path segment
-- and the @workflow_id@ field returned by create \/ provision. The
-- value is assigned by the server. Wrapped 'Text' so it round-trips as
-- a bare JSON string but is distinct from 'ModelId' \/ 'PolicyId' at
-- the type level.
newtype WorkflowId = WorkflowId {unWorkflowId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- =========================================================================
-- Workflow template (create request body / get response body)
-- =========================================================================

-- | The body of 'createWorkflow' and the payload returned by
-- 'getWorkflow'. Only @name@ is required; every other field is
-- conditionally present depending on what the workflow sets up.
--
-- The @use_case@ body field is /distinct from/ the @use_case@ query
-- parameter accepted by the create endpoint: the body field is a
-- user-chosen tag for searching, while the query parameter names a
-- built-in template (and overrides the body when supplied). The
-- OpenSearch docs explicitly call this conflation out.
data WorkflowTemplate = WorkflowTemplate
  { workflowTemplateName :: Text,
    workflowTemplateDescription :: Maybe Text,
    workflowTemplateUseCase :: Maybe Text,
    workflowTemplateVersion :: Maybe WorkflowVersion,
    workflowTemplateWorkflows :: Maybe (Map Text WorkflowEntry)
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowTemplate where
  parseJSON = withObject "WorkflowTemplate" $ \v -> do
    workflowTemplateName <- v .: "name"
    workflowTemplateDescription <- v .:? "description"
    workflowTemplateUseCase <- v .:? "use_case"
    workflowTemplateVersion <- v .:? "version"
    workflowTemplateWorkflows <- v .:? "workflows"
    pure WorkflowTemplate {..}

instance ToJSON WorkflowTemplate where
  toJSON WorkflowTemplate {..} =
    omitNulls
      [ "name" .= workflowTemplateName,
        "description" .= workflowTemplateDescription,
        "use_case" .= workflowTemplateUseCase,
        "version" .= workflowTemplateVersion,
        "workflows" .= workflowTemplateWorkflows
      ]

-- | The @version@ object inside a 'WorkflowTemplate'. @template@ is the
-- template-schema version (currently @1.0.0@); @compatibility@ is the
-- list of OpenSearch versions the template is known to work on.
data WorkflowVersion = WorkflowVersion
  { workflowVersionTemplate :: Maybe Text,
    workflowVersionCompatibility :: Maybe [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowVersion where
  parseJSON = withObject "WorkflowVersion" $ \v -> do
    workflowVersionTemplate <- v .:? "template"
    workflowVersionCompatibility <- v .:? "compatibility"
    pure WorkflowVersion {..}

instance ToJSON WorkflowVersion where
  toJSON WorkflowVersion {..} =
    omitNulls
      [ "template" .= workflowVersionTemplate,
        "compatibility" .= workflowVersionCompatibility
      ]

-- | The lifecycle state of a provision operation, as reported in the
-- @state@ field of 'CreateWorkflowResponse' (when a
-- @wait_for_completion_timeout@ is supplied) and by the separate Get
-- Workflow State API. The spec enum is @COMPLETED@, @FAILED@,
-- @NOT_STARTED@, @PROVISIONING@ (the in-flight state). Unknown values
-- parse into 'WorkflowStateOther' so a future plugin release adding a
-- state does not break decode.
data WorkflowState
  = WorkflowStateNotStarted
  | WorkflowStateProvisioning
  | WorkflowStateCompleted
  | WorkflowStateFailed
  | WorkflowStateOther Text
  deriving stock (Eq, Show)

workflowStateText :: WorkflowState -> Text
workflowStateText = \case
  WorkflowStateNotStarted -> "NOT_STARTED"
  WorkflowStateProvisioning -> "PROVISIONING"
  WorkflowStateCompleted -> "COMPLETED"
  WorkflowStateFailed -> "FAILED"
  WorkflowStateOther t -> t

instance ToJSON WorkflowState where
  toJSON = toJSON . workflowStateText

instance FromJSON WorkflowState where
  parseJSON = withText "WorkflowState" $ \case
    "NOT_STARTED" -> pure WorkflowStateNotStarted
    "PROVISIONING" -> pure WorkflowStateProvisioning
    "COMPLETED" -> pure WorkflowStateCompleted
    "FAILED" -> pure WorkflowStateFailed
    other -> pure (WorkflowStateOther other)

-- | A named entry inside the @workflows@ map of a 'WorkflowTemplate'.
-- Today the only documented key is @provision@; the shape is preserved
-- as a 'Map' so the surface widens without a library release.
-- @user_params@ is the optional substitution map referenced by
-- @${{ var }}@ placeholders in node @user_inputs@; @nodes@ is the
-- graph of resources to provision; @edges@ is optional and derived
-- from @previous_node_inputs@ when omitted.
data WorkflowEntry = WorkflowEntry
  { workflowEntryUserParams :: Maybe Object,
    workflowEntryNodes :: [WorkflowNode],
    workflowEntryEdges :: Maybe [WorkflowEdge]
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowEntry where
  parseJSON = withObject "WorkflowEntry" $ \v -> do
    workflowEntryUserParams <- v .:? "user_params"
    workflowEntryNodes <- v .:? "nodes" .!= []
    workflowEntryEdges <- v .:? "edges"
    pure WorkflowEntry {..}

instance ToJSON WorkflowEntry where
  toJSON WorkflowEntry {..} =
    omitNulls
      [ "user_params" .= workflowEntryUserParams,
        "nodes" .= workflowEntryNodes,
        "edges" .= workflowEntryEdges
      ]

-- | A node in a 'WorkflowEntry' graph: a single resource to create,
-- identified by a workflow-unique @id@, typed by 'nodeInputsType', and
-- optionally wired to upstream nodes via @previous_node_inputs@ (a map
-- of upstream-node-id to the output-field-name to inject).
data WorkflowNode = WorkflowNode
  { workflowNodeId :: Text,
    workflowNodeInputs :: NodeInputs,
    workflowNodePreviousInputs :: Maybe (Map Text Text)
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowNode where
  parseJSON = withObject "WorkflowNode" $ \v -> do
    workflowNodeId <- v .: "id"
    workflowNodePreviousInputs <- v .:? "previous_node_inputs"
    ty <- v .: "type"
    userInputsVal <- v .:? "user_inputs" .!= emptyObject
    workflowNodeInputs <- case ty of
      "create_connector" -> CreateConnectorInputs <$> parseJSON userInputsVal
      "register_remote_model" -> RegisterRemoteModelInputs <$> parseJSON userInputsVal
      "deploy_model" -> DeployModelInputs <$> parseJSON userInputsVal
      "create_index" -> CreateIndexInputs <$> parseJSON userInputsVal
      "create_ingest_pipeline" -> CreateIngestPipelineInputs <$> parseJSON userInputsVal
      _ -> pure (OtherInputs ty userInputsVal)
    pure WorkflowNode {..}

instance ToJSON WorkflowNode where
  toJSON WorkflowNode {..} =
    omitNulls $
      [ "id" .= workflowNodeId,
        "type" .= nodeInputsType workflowNodeInputs,
        "user_inputs" .= nodeInputsValue workflowNodeInputs
      ]
        <> maybe [] (\pni -> ["previous_node_inputs" .= pni]) workflowNodePreviousInputs

-- | A directed edge in a 'WorkflowEntry' graph. Edges are optional —
-- the plugin derives them from @previous_node_inputs@ when omitted —
-- but are documented and round-tripped for completeness.
data WorkflowEdge = WorkflowEdge
  { workflowEdgeSource :: Text,
    workflowEdgeDest :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowEdge where
  parseJSON = withObject "WorkflowEdge" $ \v -> do
    workflowEdgeSource <- v .: "source"
    workflowEdgeDest <- v .: "dest"
    pure WorkflowEdge {..}

instance ToJSON WorkflowEdge where
  toJSON WorkflowEdge {..} =
    object
      [ "source" .= workflowEdgeSource,
        "dest" .= workflowEdgeDest
      ]

-- =========================================================================
-- Node inputs (open sum type over 24 step types)
-- =========================================================================

-- | The typed payload of a 'WorkflowNode'. Five of the most common
-- step @type@s are modelled here as typed records; the remaining 19
-- round-trip through 'OtherInputs' as an opaque 'Value'.
--
-- Promotion candidates for future typing (in rough priority order):
-- @register_agent@, @create_tool@, @create_search_pipeline@,
-- @register_local_pretrained_model@, @register_model_group@,
-- @reindex@. They are skipped here because their @user_inputs@
-- contain deeply nested JSON-stringified sub-objects
-- (@llm@, @tools@, @model@, @context_management@) that do not pay
-- back the modelling cost on a first pass.
data NodeInputs
  = CreateConnectorInputs CreateConnectorUserInputs
  | RegisterRemoteModelInputs RegisterRemoteModelUserInputs
  | DeployModelInputs DeployModelUserInputs
  | CreateIndexInputs CreateIndexUserInputs
  | CreateIngestPipelineInputs CreateIngestPipelineUserInputs
  | OtherInputs Text Value
  deriving stock (Eq, Show)

-- | The wire @type@ string a 'NodeInputs' variant serializes to.
nodeInputsType :: NodeInputs -> Text
nodeInputsType = \case
  CreateConnectorInputs _ -> "create_connector"
  RegisterRemoteModelInputs _ -> "register_remote_model"
  DeployModelInputs _ -> "deploy_model"
  CreateIndexInputs _ -> "create_index"
  CreateIngestPipelineInputs _ -> "create_ingest_pipeline"
  OtherInputs ty _ -> ty

-- | The wire @user_inputs@ payload. Used by 'WorkflowNode''s
-- 'ToJSON' instance; not exported.
nodeInputsValue :: NodeInputs -> Value
nodeInputsValue = \case
  CreateConnectorInputs x -> toJSON x
  RegisterRemoteModelInputs x -> toJSON x
  DeployModelInputs x -> toJSON x
  CreateIndexInputs x -> toJSON x
  CreateIngestPipelineInputs x -> toJSON x
  OtherInputs _ v -> v

-- =========================================================================
-- create_connector
-- =========================================================================

-- | @user_inputs@ for the @create_connector@ step. Creates an
-- ML-Commons connector to an external model provider (OpenAI,
-- Bedrock, SageMaker, Cohere, ...). The richest of the five typed
-- shapes; the @actions@ array carries per-action HTTP templates that
-- the connector evaluates on each invocation.
data CreateConnectorUserInputs = CreateConnectorUserInputs
  { createConnectorUserInputsName :: Text,
    createConnectorUserInputsDescription :: Text,
    createConnectorUserInputsVersion :: Text,
    createConnectorUserInputsProtocol :: Text,
    createConnectorUserInputsParameters :: Map Text Value,
    createConnectorUserInputsCredential :: Map Text Value,
    createConnectorUserInputsActions :: [WorkflowConnectorAction],
    createConnectorUserInputsBackendRoles :: Maybe [Text],
    createConnectorUserInputsAddAllBackendRoles :: Maybe Bool,
    createConnectorUserInputsAccessMode :: Maybe Text,
    createConnectorUserInputsClientConfig :: Maybe Value,
    createConnectorUserInputsUrl :: Maybe Text,
    createConnectorUserInputsHeaders :: Maybe (Map Text Value)
  }
  deriving stock (Eq, Show)

instance FromJSON CreateConnectorUserInputs where
  parseJSON = withObject "CreateConnectorUserInputs" $ \v -> do
    createConnectorUserInputsName <- v .: "name"
    createConnectorUserInputsDescription <- v .: "description"
    createConnectorUserInputsVersion <- v .: "version"
    createConnectorUserInputsProtocol <- v .: "protocol"
    createConnectorUserInputsParameters <- v .: "parameters"
    createConnectorUserInputsCredential <- v .: "credential"
    createConnectorUserInputsActions <- v .: "actions"
    createConnectorUserInputsBackendRoles <- v .:? "backend_roles"
    createConnectorUserInputsAddAllBackendRoles <- v .:? "add_all_backend_roles"
    createConnectorUserInputsAccessMode <- v .:? "access_mode"
    createConnectorUserInputsClientConfig <- v .:? "client_config"
    createConnectorUserInputsUrl <- v .:? "url"
    createConnectorUserInputsHeaders <- v .:? "headers"
    pure CreateConnectorUserInputs {..}

instance ToJSON CreateConnectorUserInputs where
  toJSON CreateConnectorUserInputs {..} =
    omitNulls
      [ "name" .= createConnectorUserInputsName,
        "description" .= createConnectorUserInputsDescription,
        "version" .= createConnectorUserInputsVersion,
        "protocol" .= createConnectorUserInputsProtocol,
        "parameters" .= createConnectorUserInputsParameters,
        "credential" .= createConnectorUserInputsCredential,
        "actions" .= createConnectorUserInputsActions,
        "backend_roles" .= createConnectorUserInputsBackendRoles,
        "add_all_backend_roles" .= createConnectorUserInputsAddAllBackendRoles,
        "access_mode" .= createConnectorUserInputsAccessMode,
        "client_config" .= createConnectorUserInputsClientConfig,
        "url" .= createConnectorUserInputsUrl,
        "headers" .= createConnectorUserInputsHeaders
      ]

-- | A single entry in the @actions@ array of a connector. The
-- connector evaluates the @request_body@ template on each invocation,
-- passing the user input through, and runs the optional
-- pre/post-process JavaScript snippets against the request/response
-- respectively. @pre_process_function@ and @post_process_function@
-- are kept as 'Maybe' 'Text' because they are documented as
-- script strings, not structured code.
data WorkflowConnectorAction = WorkflowConnectorAction
  { workflowConnectorActionType :: Text,
    workflowConnectorActionMethod :: Text,
    workflowConnectorActionUrl :: Text,
    workflowConnectorActionHeaders :: Maybe (Map Text Value),
    workflowConnectorActionRequestBody :: Maybe Value,
    workflowConnectorActionPreProcessFunction :: Maybe Text,
    workflowConnectorActionPostProcessFunction :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowConnectorAction where
  parseJSON = withObject "WorkflowConnectorAction" $ \v -> do
    workflowConnectorActionType <- v .: "action_type"
    workflowConnectorActionMethod <- v .: "method"
    workflowConnectorActionUrl <- v .: "url"
    workflowConnectorActionHeaders <- v .:? "headers"
    workflowConnectorActionRequestBody <- v .:? "request_body"
    workflowConnectorActionPreProcessFunction <- v .:? "pre_process_function"
    workflowConnectorActionPostProcessFunction <- v .:? "post_process_function"
    pure WorkflowConnectorAction {..}

instance ToJSON WorkflowConnectorAction where
  toJSON WorkflowConnectorAction {..} =
    omitNulls
      [ "action_type" .= workflowConnectorActionType,
        "method" .= workflowConnectorActionMethod,
        "url" .= workflowConnectorActionUrl,
        "headers" .= workflowConnectorActionHeaders,
        "request_body" .= workflowConnectorActionRequestBody,
        "pre_process_function" .= workflowConnectorActionPreProcessFunction,
        "post_process_function" .= workflowConnectorActionPostProcessFunction
      ]

-- =========================================================================
-- register_remote_model
-- =========================================================================

-- | @user_inputs@ for the @register_remote_model@ step. Registers a
-- model backed by an existing connector — the @connector_id@ is
-- typically injected from a preceding @create_connector@ node via
-- 'workflowNodePreviousInputs', so the field is 'Maybe' here even
-- though the plugin marks it required at runtime (the check is on the
-- merged @previous_node_inputs + user_inputs@ set, not on the
-- authored user_inputs alone). Setting @deploy = Just True@ chains a
-- deploy inline, saving a separate @deploy_model@ node.
-- @function_name@ defaults to @remote@ server-side when omitted but
-- is exposed here because the canonical doc sample sets it
-- explicitly.
data RegisterRemoteModelUserInputs = RegisterRemoteModelUserInputs
  { registerRemoteModelUserInputsName :: Text,
    registerRemoteModelUserInputsConnectorId :: Maybe Text,
    registerRemoteModelUserInputsFunctionName :: Maybe Text,
    registerRemoteModelUserInputsModelGroupId :: Maybe Text,
    registerRemoteModelUserInputsDescription :: Maybe Text,
    registerRemoteModelUserInputsDeploy :: Maybe Bool,
    registerRemoteModelUserInputsGuardrails :: Maybe Value,
    registerRemoteModelUserInputsInterface :: Maybe Value,
    registerRemoteModelUserInputsIsEnabled :: Maybe Bool,
    registerRemoteModelUserInputsRateLimiter :: Maybe Value,
    registerRemoteModelUserInputsDeploySetting :: Maybe Value,
    registerRemoteModelUserInputsBackendRoles :: Maybe [Text],
    registerRemoteModelUserInputsAddAllBackendRoles :: Maybe Bool,
    registerRemoteModelUserInputsAccessMode :: Maybe Text,
    registerRemoteModelUserInputsModelNodeIds :: Maybe [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON RegisterRemoteModelUserInputs where
  parseJSON = withObject "RegisterRemoteModelUserInputs" $ \v -> do
    registerRemoteModelUserInputsName <- v .: "name"
    registerRemoteModelUserInputsConnectorId <- v .:? "connector_id"
    registerRemoteModelUserInputsFunctionName <- v .:? "function_name"
    registerRemoteModelUserInputsModelGroupId <- v .:? "model_group_id"
    registerRemoteModelUserInputsDescription <- v .:? "description"
    registerRemoteModelUserInputsDeploy <- v .:? "deploy"
    registerRemoteModelUserInputsGuardrails <- v .:? "guardrails"
    registerRemoteModelUserInputsInterface <- v .:? "interface"
    registerRemoteModelUserInputsIsEnabled <- v .:? "is_enabled"
    registerRemoteModelUserInputsRateLimiter <- v .:? "rate_limiter"
    registerRemoteModelUserInputsDeploySetting <- v .:? "deploy_setting"
    registerRemoteModelUserInputsBackendRoles <- v .:? "backend_roles"
    registerRemoteModelUserInputsAddAllBackendRoles <- v .:? "add_all_backend_roles"
    registerRemoteModelUserInputsAccessMode <- v .:? "access_mode"
    registerRemoteModelUserInputsModelNodeIds <- v .:? "model_node_ids"
    pure RegisterRemoteModelUserInputs {..}

instance ToJSON RegisterRemoteModelUserInputs where
  toJSON RegisterRemoteModelUserInputs {..} =
    omitNulls
      [ "name" .= registerRemoteModelUserInputsName,
        "connector_id" .= registerRemoteModelUserInputsConnectorId,
        "function_name" .= registerRemoteModelUserInputsFunctionName,
        "model_group_id" .= registerRemoteModelUserInputsModelGroupId,
        "description" .= registerRemoteModelUserInputsDescription,
        "deploy" .= registerRemoteModelUserInputsDeploy,
        "guardrails" .= registerRemoteModelUserInputsGuardrails,
        "interface" .= registerRemoteModelUserInputsInterface,
        "is_enabled" .= registerRemoteModelUserInputsIsEnabled,
        "rate_limiter" .= registerRemoteModelUserInputsRateLimiter,
        "deploy_setting" .= registerRemoteModelUserInputsDeploySetting,
        "backend_roles" .= registerRemoteModelUserInputsBackendRoles,
        "add_all_backend_roles" .= registerRemoteModelUserInputsAddAllBackendRoles,
        "access_mode" .= registerRemoteModelUserInputsAccessMode,
        "model_node_ids" .= registerRemoteModelUserInputsModelNodeIds
      ]

-- =========================================================================
-- deploy_model
-- =========================================================================

-- | @user_inputs@ for the @deploy_model@ step. Deploys (loads into
-- memory on ML worker nodes) a previously registered model. The
-- @model_id@ is typically injected from a preceding
-- @register_remote_model@ node via 'workflowNodePreviousInputs' and
-- is therefore 'Maybe' here even though the plugin marks it required
-- at runtime (the check is on the merged @previous_node_inputs +
-- user_inputs@ set, not on the authored user_inputs alone).
newtype DeployModelUserInputs = DeployModelUserInputs
  { deployModelUserInputsModelId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON DeployModelUserInputs where
  parseJSON = withObject "DeployModelUserInputs" $ \v -> do
    deployModelUserInputsModelId <- v .:? "model_id"
    pure DeployModelUserInputs {..}

instance ToJSON DeployModelUserInputs where
  toJSON DeployModelUserInputs {..} =
    omitNulls
      [ "model_id" .= deployModelUserInputsModelId
      ]

-- =========================================================================
-- create_index
-- =========================================================================

-- | @user_inputs@ for the @create_index@ step. Creates an OpenSearch
-- index with the supplied settings and mappings. @configurations@ is
-- a JSON-stringified body (the plugin re-parses it server-side) —
-- typed here as 'Text' to match the wire shape. The plugin rejects
-- mappings nested under a @_doc@ type.
data CreateIndexUserInputs = CreateIndexUserInputs
  { createIndexUserInputsIndexName :: Text,
    createIndexUserInputsConfigurations :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON CreateIndexUserInputs where
  parseJSON = withObject "CreateIndexUserInputs" $ \v -> do
    createIndexUserInputsIndexName <- v .: "index_name"
    createIndexUserInputsConfigurations <- v .: "configurations"
    pure CreateIndexUserInputs {..}

instance ToJSON CreateIndexUserInputs where
  toJSON CreateIndexUserInputs {..} =
    object
      [ "index_name" .= createIndexUserInputsIndexName,
        "configurations" .= createIndexUserInputsConfigurations
      ]

-- =========================================================================
-- create_ingest_pipeline
-- =========================================================================

-- | @user_inputs@ for the @create_ingest_pipeline@ step. Creates an
-- OpenSearch ingest pipeline (e.g. a @text_embedding@ processor
-- pipeline). @configurations@ is a JSON-stringified body — typed
-- here as 'Text' to match the wire shape.
data CreateIngestPipelineUserInputs = CreateIngestPipelineUserInputs
  { createIngestPipelineUserInputsPipelineId :: Text,
    createIngestPipelineUserInputsConfigurations :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON CreateIngestPipelineUserInputs where
  parseJSON = withObject "CreateIngestPipelineUserInputs" $ \v -> do
    createIngestPipelineUserInputsPipelineId <- v .: "pipeline_id"
    createIngestPipelineUserInputsConfigurations <- v .: "configurations"
    pure CreateIngestPipelineUserInputs {..}

instance ToJSON CreateIngestPipelineUserInputs where
  toJSON CreateIngestPipelineUserInputs {..} =
    object
      [ "pipeline_id" .= createIngestPipelineUserInputsPipelineId,
        "configurations" .= createIngestPipelineUserInputsConfigurations
      ]

-- =========================================================================
-- Provision response: resources_created entry
-- =========================================================================

-- | A single entry in the @resources_created@ array of a
-- 'CreateWorkflowResponse' returned with a
-- @wait_for_completion_timeout@. The plugin reports the step that
-- created the resource, the resource's id, and its /type/ (the
-- output field name on the upstream step, e.g. @connector_id@,
-- @model_id@, @index_name@, @pipeline_id@).
--
-- Doc ambiguity: examples show @workflow_step_id@ and
-- @workflow_step_name@ appearing in either order across entries —
-- the field set is stable, the ordering is not. Aeson decoding is
-- order-independent so this is harmless here.
data ResourceCreated = ResourceCreated
  { resourceCreatedWorkflowStepId :: Text,
    resourceCreatedWorkflowStepName :: Text,
    resourceCreatedResourceId :: Text,
    resourceCreatedResourceType :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ResourceCreated where
  parseJSON = withObject "ResourceCreated" $ \v -> do
    resourceCreatedWorkflowStepId <- v .: "workflow_step_id"
    resourceCreatedWorkflowStepName <- v .: "workflow_step_name"
    resourceCreatedResourceId <- v .: "resource_id"
    resourceCreatedResourceType <- v .: "resource_type"
    pure ResourceCreated {..}

instance ToJSON ResourceCreated where
  toJSON ResourceCreated {..} =
    object
      [ "workflow_step_id" .= resourceCreatedWorkflowStepId,
        "workflow_step_name" .= resourceCreatedWorkflowStepName,
        "resource_id" .= resourceCreatedResourceId,
        "resource_type" .= resourceCreatedResourceType
      ]

-- =========================================================================
-- Create / Provision response shape
-- =========================================================================

-- | The response of 'createWorkflow' and 'provisionWorkflow'. The
-- minimal fire-and-forget response carries only the @workflow_id@;
-- when @wait_for_completion_timeout@ is supplied, the plugin also
-- returns the current @state@ and the @resources_created@ list. The
-- two optional fields are decoded when present and 'Nothing'
-- otherwise, so callers can pattern-match on either shape with one
-- type.
data CreateWorkflowResponse = CreateWorkflowResponse
  { createWorkflowResponseWorkflowId :: WorkflowId,
    createWorkflowResponseState :: Maybe WorkflowState,
    createWorkflowResponseResourcesCreated :: Maybe [ResourceCreated]
  }
  deriving stock (Eq, Show)

instance FromJSON CreateWorkflowResponse where
  parseJSON = withObject "CreateWorkflowResponse" $ \v -> do
    createWorkflowResponseWorkflowId <- v .: "workflow_id"
    createWorkflowResponseState <- v .:? "state"
    createWorkflowResponseResourcesCreated <- v .:? "resources_created"
    pure CreateWorkflowResponse {..}

instance ToJSON CreateWorkflowResponse where
  toJSON CreateWorkflowResponse {..} =
    omitNulls
      [ "workflow_id" .= createWorkflowResponseWorkflowId,
        "state" .= createWorkflowResponseState,
        "resources_created" .= createWorkflowResponseResourcesCreated
      ]

-- =========================================================================
-- Create workflow options
-- =========================================================================

-- | Validation mode for 'createWorkflowWith'. @all@ runs the full
-- template validation (the default); @none@ skips it, letting the
-- plugin store work-in-progress templates.
data ValidationMode
  = ValidationAll
  | ValidationNone
  deriving stock (Eq, Show)

validationModeText :: ValidationMode -> Text
validationModeText = \case
  ValidationAll -> "all"
  ValidationNone -> "none"

instance ToJSON ValidationMode where
  toJSON = toJSON . validationModeText

instance FromJSON ValidationMode where
  parseJSON = withText "ValidationMode" $ \case
    "all" -> pure ValidationAll
    "none" -> pure ValidationNone
    other -> fail ("Unknown ValidationMode: " <> T.unpack other)

-- | Query-string parameters accepted by 'createWorkflowWith'. Every
-- field is optional; 'defaultCreateWorkflowOptions' produces an empty
-- parameter list, reproducing the plain POST. The
-- @wait_for_completion_timeout@ field is only meaningful when
-- @provision = Just True@ (or when used as PUT with
-- @reprovision = Just True@); the plugin silently ignores it
-- otherwise.
--
-- PUT-only flags (@update_fields@, @reprovision@) are exposed here
-- for symmetry — they are no-ops on the POST path. The
-- @use_case@ field names a built-in
-- <https://docs.opensearch.org/3.7/automating-configurations/workflow-templates/ template>
-- and overrides the request body when supplied.
data CreateWorkflowOptions = CreateWorkflowOptions
  { createWorkflowOptionsProvision :: Maybe Bool,
    createWorkflowOptionsValidation :: Maybe ValidationMode,
    createWorkflowOptionsUseCase :: Maybe Text,
    createWorkflowOptionsWaitForCompletionTimeout :: Maybe Text,
    createWorkflowOptionsUpdateFields :: Maybe Bool,
    createWorkflowOptionsReprovision :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the
-- plain @POST /_plugins/_flow_framework/workflow@ when passed to
-- 'createWorkflowWith'.
defaultCreateWorkflowOptions :: CreateWorkflowOptions
defaultCreateWorkflowOptions =
  CreateWorkflowOptions
    { createWorkflowOptionsProvision = Nothing,
      createWorkflowOptionsValidation = Nothing,
      createWorkflowOptionsUseCase = Nothing,
      createWorkflowOptionsWaitForCompletionTimeout = Nothing,
      createWorkflowOptionsUpdateFields = Nothing,
      createWorkflowOptionsReprovision = Nothing
    }

-- | Render a 'CreateWorkflowOptions' to the query-string pairs
-- accepted by the create endpoint. Fields set to 'Nothing' are
-- omitted.
createWorkflowOptionsParams :: CreateWorkflowOptions -> [(Text, Maybe Text)]
createWorkflowOptionsParams CreateWorkflowOptions {..} =
  catMaybes
    [ (("provision",) . Just . boolText) <$> createWorkflowOptionsProvision,
      (("validation",) . Just . validationModeText) <$> createWorkflowOptionsValidation,
      (("use_case",) . Just) <$> createWorkflowOptionsUseCase,
      (("wait_for_completion_timeout",) . Just) <$> createWorkflowOptionsWaitForCompletionTimeout,
      (("update_fields",) . Just . boolText) <$> createWorkflowOptionsUpdateFields,
      (("reprovision",) . Just . boolText) <$> createWorkflowOptionsReprovision
    ]
  where
    boolText True = "true"
    boolText False = "false"

-- =========================================================================
-- Provision workflow options
-- =========================================================================

-- | Query-string and body parameters accepted by
-- 'provisionWorkflowWith'. @provisionOptionsTimeout@ is a
-- human-readable duration (e.g. @2s@, @500ms@) forwarded as
-- @wait_for_completion_timeout@; @provisionOptionsSubstitutions@ is
-- the optional substitution map forwarded both as query-string pairs
-- (the keys here) and /or/ as the request body. The two channels
-- are equivalent — pass them via whichever is more convenient.
data ProvisionOptions = ProvisionOptions
  { provisionOptionsTimeout :: Maybe Text,
    provisionOptionsSubstitutions :: Maybe (Map Text Text)
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters and no body.
-- Reproduces the plain fire-and-forget
-- @POST /_plugins/_flow_framework/workflow/{id}/_provision@ when
-- passed to 'provisionWorkflowWith'.
defaultProvisionOptions :: ProvisionOptions
defaultProvisionOptions =
  ProvisionOptions
    { provisionOptionsTimeout = Nothing,
      provisionOptionsSubstitutions = Nothing
    }

-- | Render a 'ProvisionOptions' to the query-string pairs accepted by
-- the provision endpoint. Fields set to 'Nothing' are omitted.
provisionOptionsParams :: ProvisionOptions -> [(Text, Maybe Text)]
provisionOptionsParams ProvisionOptions {..} =
  catMaybes
    [ (("wait_for_completion_timeout",) . Just) <$> provisionOptionsTimeout
    ]
    <> foldMap
      ( map (\(k, v) -> (k, Just v)) . Map.toList
      )
      provisionOptionsSubstitutions

-- =========================================================================
-- Delete workflow options
-- =========================================================================

-- | Query-string parameters accepted by 'deleteWorkflowWith'. The
-- single @clear_status@ flag controls whether the plugin also
-- deletes the workflow state (the separate Workflow State API
-- document) alongside the template. The plugin only honors
-- @clear_status = True@ when the provisioning state is not
-- @PROVISIONING@.
data DeleteWorkflowOptions = DeleteWorkflowOptions
  { deleteWorkflowOptionsClearStatus :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the
-- plain @DELETE /_plugins/_flow_framework/workflow/{workflow_id}@
-- when passed to 'deleteWorkflowWith'.
defaultDeleteWorkflowOptions :: DeleteWorkflowOptions
defaultDeleteWorkflowOptions =
  DeleteWorkflowOptions
    { deleteWorkflowOptionsClearStatus = Nothing
    }

-- | Render a 'DeleteWorkflowOptions' to the query-string pairs
-- accepted by the delete endpoint. Fields set to 'Nothing' are
-- omitted.
deleteWorkflowOptionsParams :: DeleteWorkflowOptions -> [(Text, Maybe Text)]
deleteWorkflowOptionsParams DeleteWorkflowOptions {..} =
  catMaybes
    [ (("clear_status",) . Just . boolText) <$> deleteWorkflowOptionsClearStatus
    ]
  where
    boolText True = "true"
    boolText False = "false"

-- =========================================================================
-- Deprovision workflow options + response
-- =========================================================================

-- | Query-string parameters accepted by 'deprovisionWorkflowWith'. The
-- single @allow_delete@ parameter is a comma-separated list of resource
-- ids that the plugin refuses to delete without explicit
-- acknowledgement — required only when the workflow provisioned
-- resources of type @index_name@ or @pipeline_id@. Omitted from the
-- query string otherwise.
--
-- Doc ambiguity: the OpenSearch docs page mislabels @allow-delete@ as a
-- \"path parameter\"; the plugin source
-- (@RestDeprovisionWorkflowAction@) reads it via @request.param@, i.e.
-- it is a query parameter, modelled as such here.
data DeprovisionWorkflowOptions = DeprovisionWorkflowOptions
  { deprovisionWorkflowOptionsAllowDelete :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the plain
-- @POST /_plugins/_flow_framework/workflow/{workflow_id}/_deprovision@
-- when passed to 'deprovisionWorkflowWith'.
defaultDeprovisionWorkflowOptions :: DeprovisionWorkflowOptions
defaultDeprovisionWorkflowOptions =
  DeprovisionWorkflowOptions
    { deprovisionWorkflowOptionsAllowDelete = Nothing
    }

-- | Render a 'DeprovisionWorkflowOptions' to the query-string pairs
-- accepted by the deprovision endpoint. Fields set to 'Nothing' are
-- omitted.
deprovisionWorkflowOptionsParams :: DeprovisionWorkflowOptions -> [(Text, Maybe Text)]
deprovisionWorkflowOptionsParams DeprovisionWorkflowOptions {..} =
  catMaybes
    [ (("allow_delete",) . Just) <$> deprovisionWorkflowOptionsAllowDelete
    ]

-- | The success response of 'deprovisionWorkflow': echoes only the
-- @workflow_id@ (the workflow returns to the @NOT_STARTED@ state). Two
-- non-success paths surface as an 'EsError' via the 'StatusDependant'
-- decoding rather than as this type:
--
-- * @403 FORBIDDEN@ when @allow_delete@ is required but missing — the
--   body decodes directly as 'EsError' via the non-2xx branch of
--   'parseEsResponse'.
-- * @202 ACCEPTED@ on partial deprovisioning — the body carries an
--   @error@ field instead of @workflow_id@, so the typed decode fails
--   and 'parseEsResponse' falls back to decoding the body as 'EsError'
--   (202 is a 2xx status, but its body is not this type).
--
-- Verify against a live cluster if you depend on the @202@ distinction.
newtype DeprovisionWorkflowResponse = DeprovisionWorkflowResponse
  { deprovisionWorkflowResponseWorkflowId :: WorkflowId
  }
  deriving stock (Eq, Show)

instance FromJSON DeprovisionWorkflowResponse where
  parseJSON = withObject "DeprovisionWorkflowResponse" $ \v -> do
    deprovisionWorkflowResponseWorkflowId <- v .: "workflow_id"
    pure DeprovisionWorkflowResponse {..}

instance ToJSON DeprovisionWorkflowResponse where
  toJSON DeprovisionWorkflowResponse {..} =
    object
      [ "workflow_id" .= deprovisionWorkflowResponseWorkflowId
      ]

-- =========================================================================
-- Get workflow state options + response
-- =========================================================================

-- | Query-string parameters accepted by 'getWorkflowStateWith'. The
-- single @all@ flag requests the full state document (adding
-- @provisioning_progress@, @provision_start_time@,
-- @provision_end_time@, @user@ and @user_outputs@); the default
-- (@all = False@) returns only @workflow_id@, @state@, @error@ and
-- @resources_created@.
data WorkflowStateOptions = WorkflowStateOptions
  { workflowStateOptionsAll :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the
-- bare @GET /_plugins/_flow_framework/workflow/{workflow_id}/_status@
-- when passed to 'getWorkflowStateWith'.
defaultWorkflowStateOptions :: WorkflowStateOptions
defaultWorkflowStateOptions =
  WorkflowStateOptions
    { workflowStateOptionsAll = Nothing
    }

-- | Render a 'WorkflowStateOptions' to the query-string pairs accepted
-- by the Get Workflow State endpoint. Fields set to 'Nothing' are
-- omitted.
workflowStateOptionsParams :: WorkflowStateOptions -> [(Text, Maybe Text)]
workflowStateOptionsParams WorkflowStateOptions {..} =
  catMaybes
    [ (("all",) . Just . boolText) <$> workflowStateOptionsAll
    ]
  where
    boolText True = "true"
    boolText False = "false"

-- | The response of the Get Workflow State API
-- (@GET /_plugins/_flow_framework/workflow/{workflow_id}/_status@).
-- @workflow_id@ and @state@ are always present; @error@ and
-- @resources_created@ appear conditionally. The remaining fields
-- emitted only under @all = True@ (@provisioning_progress@,
-- @provision_start_time@, @provision_end_time@, @user@,
-- @user_outputs@) are preserved verbatim in
-- 'workflowStateResponseOther' for forward compatibility. This is a
-- read-only server response, so only a 'FromJSON' instance is
-- provided (mirrors the cat-endpoint @*Other@ convention).
data WorkflowStateResponse = WorkflowStateResponse
  { workflowStateResponseWorkflowId :: WorkflowId,
    workflowStateResponseState :: WorkflowState,
    workflowStateResponseError :: Maybe Text,
    workflowStateResponseResourcesCreated :: Maybe [ResourceCreated],
    workflowStateResponseOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowStateResponse where
  parseJSON = withObject "WorkflowStateResponse" $ \v -> do
    workflowStateResponseWorkflowId <- v .: "workflow_id"
    workflowStateResponseState <- v .: "state"
    workflowStateResponseError <- v .:? "error"
    workflowStateResponseResourcesCreated <- v .:? "resources_created"
    let workflowStateResponseOther = Object v
    pure WorkflowStateResponse {..}

-- =========================================================================
-- Get workflow steps response + options
-- =========================================================================

-- | A single workflow-step descriptor returned by the Get Workflow Steps
-- API (@GET /_plugins/_flow_framework/workflow/_steps@). The plugin
-- reports the step's @inputs@ (the @user_inputs@ keys the step reads),
-- @outputs@ (the field names it injects into downstream nodes via
-- 'workflowNodePreviousInputs'), and @required_plugins@ (the plugin(s)
-- that register the step, e.g. @opensearch-ml@). The docs also promise a
-- \"default timeout value\" per step but never name or show the field, so
-- any additional keys survive verbatim in 'workflowStepOther' (mirrors the
-- 'workflowStateResponseOther' forward-compat convention).
--
-- This is a read-only server response, so only a 'FromJSON' instance is
-- provided.
data WorkflowStep = WorkflowStep
  { workflowStepInputs :: [Text],
    workflowStepOutputs :: [Text],
    workflowStepRequiredPlugins :: [Text],
    workflowStepOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowStep where
  parseJSON = withObject "WorkflowStep" $ \v -> do
    workflowStepInputs <- v .:? "inputs" .!= []
    workflowStepOutputs <- v .:? "outputs" .!= []
    workflowStepRequiredPlugins <- v .:? "required_plugins" .!= []
    let workflowStepOther = Object v
    pure WorkflowStep {..}

-- | The response of the Get Workflow Steps API: a map keyed by step name
-- (e.g. @create_connector@, @register_remote_model@) to its
-- 'WorkflowStep' descriptor. Wrapped as a newtype so the response has a
-- discoverable type name (matching the module's named-response
-- convention) while delegating (de)serialization to the underlying 'Map'.
newtype WorkflowStepsResponse = WorkflowStepsResponse
  { unWorkflowStepsResponse :: Map Text WorkflowStep
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowStepsResponse where
  parseJSON v = WorkflowStepsResponse <$> parseJSON v

-- | Query-string parameters accepted by 'getWorkflowStepsWith'. The single
-- @workflow_step@ field is a comma-separated list of step names to fetch
-- (e.g. @"create_connector,deploy_model"@); omitted, the endpoint returns
-- every registered step.
--
-- Doc ambiguity: the OpenSearch docs site is internally inconsistent about
-- the query parameter name — the \"Endpoints\" section documents
-- @workflow_step@ (singular) while one sample request writes
-- @workflow_steps@ (plural). The @RestGetWorkflowStepAction@ plugin entry
-- point reads @workflow_step@, which is modelled here; revisit if a future
-- plugin release widens the surface.
data WorkflowStepsOptions = WorkflowStepsOptions
  { workflowStepsStep :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the bare
-- @GET /_plugins/_flow_framework/workflow/_steps@ when passed to
-- 'getWorkflowStepsWith'.
defaultWorkflowStepsOptions :: WorkflowStepsOptions
defaultWorkflowStepsOptions =
  WorkflowStepsOptions
    { workflowStepsStep = Nothing
    }

-- | Render a 'WorkflowStepsOptions' to the query-string pairs accepted by
-- the Get Workflow Steps endpoint. Fields set to 'Nothing' are omitted.
workflowStepsOptionsParams :: WorkflowStepsOptions -> [(Text, Maybe Text)]
workflowStepsOptionsParams WorkflowStepsOptions {..} =
  catMaybes
    [ (("workflow_step",) . Just) <$> workflowStepsStep
    ]
