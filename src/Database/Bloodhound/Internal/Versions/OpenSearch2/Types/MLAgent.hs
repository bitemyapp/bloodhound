{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.MLAgent
  ( AgentId (..),
    AgentType (..),
    LlmConfig (..),
    MemoryConfig (..),
    ToolConfig (..),
    ToolInlineConfig (..),
    RegisterAgentRequest (..),
    RegisterAgentResponse (..),
  )
where

import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The ML Commons agent APIs (see
-- <https://docs.opensearch.org/latest/ml-commons-plugin/api/agent-apis/register-agent/>)
-- cover agentic orchestration on top of deployed models: an agent binds a
-- large-language model (or a routed population of sub-agents and tools)
-- behind a registered @agent_id@ that the Conversational / Agentic APIs
-- invoke.
--
-- Unlike the model register endpoint, agent registration is
-- /synchronous/: the POST persists a single config document in the
-- @.plugins-ml-agent@ system index and returns
-- @{"agent_id": "..."}@ directly — no @task_id@ to poll. The response is
-- therefore modelled here as 'RegisterAgentResponse', not 'MLTaskAck'.
--
-- The agent request body is intentionally permissive
-- ('RegisterAgentRequest'): the four documented agent shapes (flow,
-- conversation, router\/coordinator, template) reuse the same fields in
-- different combinations, and the plugin adds new tool @type@s across
-- releases, so 'rarLlm' \/ 'rarTools' \/ 'rarParameters' carry the
-- open-ended parts as structured-but-tolerant records or opaque 'Value's
-- rather than a closed sum.

-- | An agent ID for the @\/_plugins\/_ml\/agents\/{agent_id}@ path segment
-- and the @agent_id@ field returned by register. The value is assigned by
-- the server. Wrapped 'Text' so it round-trips as a bare JSON string but
-- is distinct from 'ModelId' at the type level.
newtype AgentId = AgentId {unAgentId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | The agent kind, as required by the @type@ field of
-- 'RegisterAgentRequest'. The six documented values are listed at
-- <https://docs.opensearch.org/latest/ml-commons-plugin/api/agent-apis/register-agent/>;
-- unknown values parse-fail so a future plugin release adding a seventh
-- surfaces as a deliberate error rather than a silent drop, matching the
-- 'ModelState' precedent.
data AgentType
  = AgentTypeFlow
  | AgentTypeConversation
  | AgentTypeRouter
  | AgentTypeCoordinator
  | AgentTypeTemplate
  | AgentTypeManual
  deriving stock (Eq, Show)

instance ToJSON AgentType where
  toJSON = \case
    AgentTypeFlow -> "flow"
    AgentTypeConversation -> "conversation"
    AgentTypeRouter -> "router"
    AgentTypeCoordinator -> "coordinator"
    AgentTypeTemplate -> "template"
    AgentTypeManual -> "manual"

instance FromJSON AgentType where
  parseJSON = withText "AgentType" $ \case
    "flow" -> pure AgentTypeFlow
    "conversation" -> pure AgentTypeConversation
    "router" -> pure AgentTypeRouter
    "coordinator" -> pure AgentTypeCoordinator
    "template" -> pure AgentTypeTemplate
    "manual" -> pure AgentTypeManual
    other -> fail ("Unknown AgentType: " <> T.unpack other)

-- | The @llm@ binding for a flow or conversation agent. @model_id@ must
-- reference a deployed model (or a remote connector) registered via
-- @POST /_plugins/_ml/models/_register@; @parameters@ is the opaque
-- default parameter map forwarded to the model on every call (e.g.
-- @temperature@, @context_size@) — typed as 'Value' because the schema is
-- model-defined and heterogeneous across algorithms.
data LlmConfig = LlmConfig
  { llmConfigModelId :: Text,
    llmConfigParameters :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON LlmConfig where
  parseJSON = withObject "LlmConfig" $ \v -> do
    llmConfigModelId <- v .: "model_id"
    llmConfigParameters <- v .:? "parameters"
    pure LlmConfig {..}

instance ToJSON LlmConfig where
  toJSON LlmConfig {..} =
    omitNulls
      [ "model_id" .= llmConfigModelId,
        "parameters" .= llmConfigParameters
      ]

-- | The @memory@ binding for a conversation agent. @type@ is currently
-- the only documented discriminator (value @conversation@); the remaining
-- configuration (e.g. @session_max_size@) is forwarded as an opaque
-- 'Value' pending wider plugin coverage.
data MemoryConfig = MemoryConfig
  { memoryConfigType :: Text,
    memoryConfigParameters :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON MemoryConfig where
  parseJSON = withObject "MemoryConfig" $ \v -> do
    memoryConfigType <- v .: "type"
    memoryConfigParameters <- v .:? "parameters"
    pure MemoryConfig {..}

instance ToJSON MemoryConfig where
  toJSON MemoryConfig {..} =
    omitNulls
      [ "type" .= memoryConfigType,
        "parameters" .= memoryConfigParameters
      ]

-- | A single @tools@ entry. The ML Commons API accepts two wire shapes
-- for each element: a bare tool @type@ string (e.g.
-- @\"CatIndexTool\"@), or an inline object that adds per-invocation
-- @parameters@ and an optional @description@. Both round-trip through
-- this sum type so callers can use the shorthand for parameterless tools
-- and the full record for configured ones.
data ToolConfig
  = ToolConfigNamed Text
  | ToolConfigInline ToolInlineConfig
  deriving stock (Eq, Show)

instance FromJSON ToolConfig where
  parseJSON = \case
    String t -> pure (ToolConfigNamed t)
    o@(Object _) -> ToolConfigInline <$> parseJSON o
    other -> typeMismatch "ToolConfig (string or object)" other

instance ToJSON ToolConfig where
  toJSON = \case
    ToolConfigNamed t -> toJSON t
    ToolConfigInline c -> toJSON c

-- | The object form of a 'ToolConfig' entry. @type@ is the tool kind
-- (e.g. @VectorDBTool@, @AgentTool@, @CatIndexTool@); @parameters@ is the
-- opaque default parameter map (typed as 'Value' because tool parameters
-- are plugin-defined and heterogeneous); @description@ is the optional
-- human-readable note surfaced in trace output.
data ToolInlineConfig = ToolInlineConfig
  { toolInlineConfigType :: Text,
    toolInlineConfigParameters :: Maybe Value,
    toolInlineConfigDescription :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ToolInlineConfig where
  parseJSON = withObject "ToolInlineConfig" $ \v -> do
    toolInlineConfigType <- v .: "type"
    toolInlineConfigParameters <- v .:? "parameters"
    toolInlineConfigDescription <- v .:? "description"
    pure ToolInlineConfig {..}

instance ToJSON ToolInlineConfig where
  toJSON ToolInlineConfig {..} =
    omitNulls
      [ "type" .= toolInlineConfigType,
        "parameters" .= toolInlineConfigParameters,
        "description" .= toolInlineConfigDescription
      ]

-- | Request body for @POST /_plugins/_ml/agents/_register@. @name@ and
-- @type@ are required; every other field is conditionally present
-- depending on the agent kind (conversation agents carry @llm@ and
-- optionally @memory@; router\/coordinator agents carry @tools@;
-- template agents carry @app_type@). The request is sent verbatim;
-- OpenSearch validates the combination and returns HTTP 400 for
-- nonsensical request shapes (e.g. a @conversation@ agent with no
-- @llm@).
data RegisterAgentRequest = RegisterAgentRequest
  { registerAgentName :: Text,
    registerAgentType :: AgentType,
    registerAgentDescription :: Maybe Text,
    registerAgentLlm :: Maybe LlmConfig,
    registerAgentTools :: Maybe [ToolConfig],
    registerAgentParameters :: Maybe Value,
    registerAgentMemory :: Maybe MemoryConfig,
    registerAgentAppType :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON RegisterAgentRequest where
  parseJSON = withObject "RegisterAgentRequest" $ \v -> do
    registerAgentName <- v .: "name"
    registerAgentType <- v .: "type"
    registerAgentDescription <- v .:? "description"
    registerAgentLlm <- v .:? "llm"
    registerAgentTools <- v .:? "tools"
    registerAgentParameters <- v .:? "parameters"
    registerAgentMemory <- v .:? "memory"
    registerAgentAppType <- v .:? "app_type"
    pure RegisterAgentRequest {..}

instance ToJSON RegisterAgentRequest where
  toJSON RegisterAgentRequest {..} =
    omitNulls
      [ "name" .= registerAgentName,
        "type" .= registerAgentType,
        "description" .= registerAgentDescription,
        "llm" .= registerAgentLlm,
        "tools" .= registerAgentTools,
        "parameters" .= registerAgentParameters,
        "memory" .= registerAgentMemory,
        "app_type" .= registerAgentAppType
      ]

-- | Response of @POST /_plugins/_ml/agents/_register@. The body is a bare
-- object carrying the server-assigned @agent_id@ of the newly
-- registered agent. Registration is synchronous, so — unlike
-- 'MLTaskAck' — there is no @task_id@ to poll: the agent is callable
-- immediately (subject to its bound model being deployed).
newtype RegisterAgentResponse = RegisterAgentResponse
  { registerAgentResponseAgentId :: AgentId
  }
  deriving stock (Eq, Show)

instance FromJSON RegisterAgentResponse where
  parseJSON = withObject "RegisterAgentResponse" $ \v -> do
    registerAgentResponseAgentId <- v .: "agent_id"
    pure RegisterAgentResponse {..}

instance ToJSON RegisterAgentResponse where
  toJSON (RegisterAgentResponse agentId) =
    object ["agent_id" .= agentId]
