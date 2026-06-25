{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.MLAgent
  ( AgentId (..),
    AgentType (..),
    LlmConfig (..),
    MemoryConfig (..),
    ToolConfig (..),
    ToolInlineConfig (..),
    RegisterAgentRequest (..),
    RegisterAgentResponse (..),
    UpdateAgentRequest (..),
    ExecuteAgentRequest (..),
    ExecuteAgentResponse (..),
    InferenceResult (..),
    ExecuteOutput (..),
    AgUIEvent (..),
    ExecuteStreamChunk (..),
    isStreamChunkLast,
    AgentInfo (..),
    AgentShards (..),
    AgentTotal (..),
    AgentTotalRelation (..),
    AgentHit (..),
    AgentSearchResponse (..),
    emptyAgentSearchResponse,
  )
where

import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM
import Data.Int (Int64)
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The ML Commons agent APIs (see
-- <https://docs.opensearch.org/3.7/ml-commons-plugin/api/agent-apis/register-agent/>)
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
-- 'RegisterAgentRequest'. The spec-documented values
-- (<https://docs.opensearch.org/3.7/ml-commons-plugin/api/agent-apis/register-agent/>)
-- are 'AgentTypeFlow', 'AgentTypeConversational',
-- 'AgentTypeConversationalFlow' and 'AgentTypePlanExecuteAndReflect'.
-- 'AgentTypeRouter', 'AgentTypeCoordinator', 'AgentTypeTemplate' and
-- 'AgentTypeManual' cover the historically documented agent kinds that
-- older OpenSearch 2.x releases accept. Any other value decodes to
-- 'AgentTypeOther' rather than failing, so a future plugin release
-- adding a new kind (or a cluster storing the legacy misspelling
-- @\"conversation\"@) round-trips instead of throwing — matching the
-- 'AgentTotalRelation' precedent.
data AgentType
  = AgentTypeFlow
  | AgentTypeConversational
  | AgentTypeConversationalFlow
  | AgentTypePlanExecuteAndReflect
  | AgentTypeRouter
  | AgentTypeCoordinator
  | AgentTypeTemplate
  | AgentTypeManual
  | AgentTypeOther Text
  deriving stock (Eq, Show)

agentTypeText :: AgentType -> Text
agentTypeText = \case
  AgentTypeFlow -> "flow"
  AgentTypeConversational -> "conversational"
  AgentTypeConversationalFlow -> "conversational_flow"
  AgentTypePlanExecuteAndReflect -> "plan_execute_and_reflect"
  AgentTypeRouter -> "router"
  AgentTypeCoordinator -> "coordinator"
  AgentTypeTemplate -> "template"
  AgentTypeManual -> "manual"
  AgentTypeOther t -> t

instance ToJSON AgentType where
  toJSON = toJSON . agentTypeText

instance FromJSON AgentType where
  parseJSON = withText "AgentType" $ \t ->
    pure $
      case t of
        "flow" -> AgentTypeFlow
        "conversational" -> AgentTypeConversational
        "conversational_flow" -> AgentTypeConversationalFlow
        "plan_execute_and_reflect" -> AgentTypePlanExecuteAndReflect
        "router" -> AgentTypeRouter
        "coordinator" -> AgentTypeCoordinator
        "template" -> AgentTypeTemplate
        "manual" -> AgentTypeManual
        other -> AgentTypeOther other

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

-- | Request body for @PUT /_plugins/_ml/agents/{agent_id}@ (the Update
-- Agent API, introduced in OpenSearch 3.1). Every field is 'Maybe'
-- because the update is a partial write: only the supplied fields are
-- patched onto the stored agent document, and 'Nothing' fields are
-- dropped on encode (via 'omitNulls'). The field set is the subset of
-- 'RegisterAgentRequest' fields the docs mark as updatable
-- (<https://docs.opensearch.org/3.7/ml-commons-plugin/api/agent-apis/update-agent/>):
-- @name@, @description@, @tools@, @app_type@, @memory.type@ and the
-- @llm@ binding (@llm.model_id@ and the documented @llm.parameters@
-- keys). The @type@ field itself is /not/ updatable (an agent's kind
-- is fixed at registration time), so this record has no
-- @updateAgentType@.
--
-- The @tools@ / @memory@ / @llm@ sub-objects reuse the registration
-- types ('ToolConfig', 'MemoryConfig', 'LlmConfig') verbatim: the
-- update wire shape for each is identical to its registration
-- counterpart, so callers can build the partial update with the same
-- constructors.
data UpdateAgentRequest = UpdateAgentRequest
  { updateAgentName :: Maybe Text,
    updateAgentDescription :: Maybe Text,
    updateAgentTools :: Maybe [ToolConfig],
    updateAgentAppType :: Maybe Text,
    updateAgentMemory :: Maybe MemoryConfig,
    updateAgentLlm :: Maybe LlmConfig
  }
  deriving stock (Eq, Show)

instance FromJSON UpdateAgentRequest where
  parseJSON = withObject "UpdateAgentRequest" $ \v -> do
    updateAgentName <- v .:? "name"
    updateAgentDescription <- v .:? "description"
    updateAgentTools <- v .:? "tools"
    updateAgentAppType <- v .:? "app_type"
    updateAgentMemory <- v .:? "memory"
    updateAgentLlm <- v .:? "llm"
    pure UpdateAgentRequest {..}

instance ToJSON UpdateAgentRequest where
  toJSON UpdateAgentRequest {..} =
    omitNulls
      [ "name" .= updateAgentName,
        "description" .= updateAgentDescription,
        "tools" .= updateAgentTools,
        "app_type" .= updateAgentAppType,
        "memory" .= updateAgentMemory,
        "llm" .= updateAgentLlm
      ]

-- | Request body for @POST /_plugins/_ml/agents/{agent_id}/_execute@
-- (the Execute Agent API, introduced in OpenSearch 2.13). The body is
-- intentionally permissive: @parameters@ is an opaque 'Value' map (the
-- regular-registration method reads keys like @question@, @verbose@,
-- @memory_id@, @memory_container_id@, @include_token_usage@ — the set
-- grows across plugin releases and varies by agent kind), and @input@
-- is the unified-registration entry point whose wire shape is
-- polymorphic (a plain 'String' for text, an 'Array' of content blocks
-- for multimodal, or an 'Array' of message objects for
-- conversations). Carrying both as 'Value' — rather than a closed sum
-- — keeps the type forward-compatible with future plugin releases and
-- matches the precedent set by 'predict' and 'searchAgents'.
--
-- Both fields are optional: a bare @{}@ body is a legal execute
-- request for an agent whose configuration supplies defaults.
-- 'omitNulls' on encode means an unset field is omitted rather than
-- sent as @null@.
data ExecuteAgentRequest = ExecuteAgentRequest
  { executeAgentParameters :: Maybe Value,
    executeAgentInput :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON ExecuteAgentRequest where
  parseJSON = withObject "ExecuteAgentRequest" $ \v -> do
    executeAgentParameters <- v .:? "parameters"
    executeAgentInput <- v .:? "input"
    pure ExecuteAgentRequest {..}

instance ToJSON ExecuteAgentRequest where
  toJSON ExecuteAgentRequest {..} =
    omitNulls
      [ "parameters" .= executeAgentParameters,
        "input" .= executeAgentInput
      ]

-- | Response of @POST /_plugins/_ml/agents/{agent_id}/_execute@. The
-- body is the @inference_results@ array; each element carries an
-- @output@ list whose entries are discriminated by their @name@ field
-- (@response@, @memory_id@, @parent_interaction_id@, @token_usage@).
-- Each output carries /either/ a @result@ (a bare string, present for
-- the @response@\/@memory_id@\/@parent_interaction_id@ names) /or/ a
-- @dataAsMap@ (a structured object, present for the @response@ name on
-- @conversational_v2@ agents and for @token_usage@). The two payload
-- shapes are kept as 'Maybe' on a single record (rather than a sum
-- type) so an unknown @name@ with either shape decodes cleanly —
-- matching the 'AgentInfo' forward-compatibility precedent.
-- See <https://docs.opensearch.org/3.7/ml-commons-plugin/api/agent-apis/execute-agent/>.
newtype ExecuteAgentResponse = ExecuteAgentResponse
  { executeAgentInferenceResults :: [InferenceResult]
  }
  deriving stock (Eq, Show)

instance FromJSON ExecuteAgentResponse where
  parseJSON = withObject "ExecuteAgentResponse" $ \v -> do
    executeAgentInferenceResults <- v .:? "inference_results" .!= []
    pure ExecuteAgentResponse {..}

instance ToJSON ExecuteAgentResponse where
  toJSON ExecuteAgentResponse {..} =
    object ["inference_results" .= executeAgentInferenceResults]

-- | A single element of @inference_results[]@. The wire object only
-- ever carries the @output@ array; future plugin releases adding keys
-- here would be dropped on round-trip (acceptable — the typed surface
-- is the @output@ list).
newtype InferenceResult = InferenceResult
  { inferenceResultOutput :: [ExecuteOutput]
  }
  deriving stock (Eq, Show)

instance FromJSON InferenceResult where
  parseJSON = withObject "InferenceResult" $ \v -> do
    inferenceResultOutput <- v .:? "output" .!= []
    pure InferenceResult {..}

instance ToJSON InferenceResult where
  toJSON InferenceResult {..} =
    object ["output" .= inferenceResultOutput]

-- | A single entry in an 'InferenceResult'\'s @output@ list. The
-- @name@ discriminator ('executeOutputName') selects the payload kind:
--
--   [@response@] either a 'executeOutputResult' string (regular and
--   message-based agents) or an 'executeOutputDataAsMap' object
--   (@conversational_v2@ agents, where it carries @stop_reason@,
--   @message@, @memory_id@, @metrics@).
--   [@memory_id@ \/ @parent_interaction_id@] always a
--   'executeOutputResult' string.
--   [@token_usage@] an 'executeOutputDataAsMap' object (per-turn and
--   per-model token usage arrays), emitted only when the request set
--   @include_token_usage: true@.
--
-- The record tolerates both payloads being absent (an output with
-- neither key decodes to 'Nothing' \/ 'Nothing'), and both being
-- present (the server does not do this, but the decoder does not
-- enforce mutual exclusion).
data ExecuteOutput = ExecuteOutput
  { executeOutputName :: Maybe Text,
    executeOutputResult :: Maybe Text,
    executeOutputDataAsMap :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON ExecuteOutput where
  parseJSON = withObject "ExecuteOutput" $ \v -> do
    executeOutputName <- v .:? "name"
    executeOutputResult <- v .:? "result"
    executeOutputDataAsMap <- v .:? "dataAsMap"
    pure ExecuteOutput {..}

instance ToJSON ExecuteOutput where
  toJSON ExecuteOutput {..} =
    omitNulls
      [ "name" .= executeOutputName,
        "result" .= executeOutputResult,
        "dataAsMap" .= executeOutputDataAsMap
      ]

-- =========================================================================
-- Execute Stream Agent (POST .../{id}/_execute/stream, OS 3.3+)
-- =========================================================================
--
-- The streaming endpoint emits one Server-Sent Event per chunk. The
-- per-chunk JSON shape depends on the agent family:
--
--   [@conversational@ agents] each chunk is the same
--   'ExecuteAgentResponse' envelope (@inference_results.output[]@)
--   alongside a per-chunk @response.dataAsMap.is_last@ flag. The
--   stream terminates when a chunk carries @is_last: true@.
--
--   [@AG-UI@ agents (3.5+)] each chunk is a flat object discriminated
--   by a @type@ field (@RUN_STARTED@, @TEXT_MESSAGE_START@, ...,
--   @RUN_FINISHED@). The stream terminates on @RUN_FINISHED@.
--
-- See <https://docs.opensearch.org/3.7/ml-commons-plugin/api/agent-apis/execute-stream-agent/>.

-- | A decoded chunk of the conversational-agent stream. This is the
-- regular 'ExecuteAgentResponse' payload paired with the per-chunk
-- @is_last@ flag (extracted from the @response@ output's
-- @dataAsMap@). Use 'isStreamChunkLast' to test for the terminator.
data ExecuteStreamChunk = ExecuteStreamChunk
  { executeStreamChunkPayload :: ExecuteAgentResponse,
    executeStreamChunkIsLast :: Bool
  }
  deriving stock (Eq, Show)

-- | 'True' when the chunk is the terminal one for its stream (the
-- conversational agent emits a final empty-content chunk with
-- @is_last: true@). The streaming source stops after yielding a chunk
-- for which this is 'True'.
isStreamChunkLast :: ExecuteStreamChunk -> Bool
isStreamChunkLast = executeStreamChunkIsLast

-- | One event of the AG-UI protocol stream. The documented event set
-- is @RUN_STARTED@, @TEXT_MESSAGE_START@, @TEXT_MESSAGE_CONTENT@,
-- @TEXT_MESSAGE_END@, @RUN_FINISHED@; the 'AgUIOther' constructor is
-- an escape hatch for event types the plugin adds in future releases
-- (mirroring the 'AgentTypeOther'\/'AgentTotalRelationOther'
-- precedent), carrying the raw @type@ string and the verbatim JSON
-- object so unknown events round-trip rather than throwing.
-- See <https://docs.opensearch.org/3.7/ml-commons-plugin/api/agent-apis/execute-stream-agent/>
-- and the AG-UI protocol spec.
data AgUIEvent
  = AgUIRunStarted {agUIRunStartedTimestamp :: Int64, agUIRunStartedThreadId :: Text, agUIRunStartedRunId :: Text}
  | AgUITextMessageStart {agUITextMessageStartTimestamp :: Int64, agUITextMessageStartMessageId :: Text, agUITextMessageStartRole :: Text}
  | AgUITextMessageContent {agUITextMessageContentTimestamp :: Int64, agUITextMessageContentMessageId :: Text, agUITextMessageContentDelta :: Text}
  | AgUITextMessageEnd {agUITextMessageEndTimestamp :: Int64, agUITextMessageEndMessageId :: Text}
  | AgUIRunFinished {agUIRunFinishedTimestamp :: Int64, agUIRunFinishedThreadId :: Text, agUIRunFinishedRunId :: Text}
  | AgUIOther {agUIEventType :: Text, agUIEventFields :: Value}
  deriving stock (Eq, Show)

instance FromJSON AgUIEvent where
  parseJSON = withObject "AgUIEvent" $ \v -> do
    typ <- v .: "type"
    case typ :: Text of
      "RUN_STARTED" ->
        AgUIRunStarted
          <$> v .: "timestamp"
          <*> v .: "threadId"
          <*> v .: "runId"
      "TEXT_MESSAGE_START" ->
        AgUITextMessageStart
          <$> v .: "timestamp"
          <*> v .: "messageId"
          <*> v .:? "role" .!= "assistant"
      "TEXT_MESSAGE_CONTENT" ->
        AgUITextMessageContent
          <$> v .: "timestamp"
          <*> v .: "messageId"
          <*> v .: "delta"
      "TEXT_MESSAGE_END" ->
        AgUITextMessageEnd
          <$> v .: "timestamp"
          <*> v .: "messageId"
      "RUN_FINISHED" ->
        AgUIRunFinished
          <$> v .: "timestamp"
          <*> v .: "threadId"
          <*> v .: "runId"
      _ -> pure (AgUIOther typ (Object v))

instance ToJSON AgUIEvent where
  toJSON = \case
    AgUIRunStarted ts tid rid ->
      object ["type" .= ("RUN_STARTED" :: Text), "timestamp" .= ts, "threadId" .= tid, "runId" .= rid]
    AgUITextMessageStart ts mid role ->
      object ["type" .= ("TEXT_MESSAGE_START" :: Text), "timestamp" .= ts, "messageId" .= mid, "role" .= role]
    AgUITextMessageContent ts mid delta ->
      object ["type" .= ("TEXT_MESSAGE_CONTENT" :: Text), "timestamp" .= ts, "messageId" .= mid, "delta" .= delta]
    AgUITextMessageEnd ts mid ->
      object ["type" .= ("TEXT_MESSAGE_END" :: Text), "timestamp" .= ts, "messageId" .= mid]
    AgUIRunFinished ts tid rid ->
      object ["type" .= ("RUN_FINISHED" :: Text), "timestamp" .= ts, "threadId" .= tid, "runId" .= rid]
    AgUIOther typ fields ->
      case fields of
        Object o -> Object (KM.insert "type" (toJSON typ) o)
        _ -> object ["type" .= typ, "fields" .= fields]

-- | Response of @GET /_plugins/_ml/agents/{agent_id}@. The body is
-- the bare stored agent document (no envelope, no @_source@ wrapper).
-- Every field is 'Maybe' because the agent kind determines which
-- fields are present (a @flow@ agent carries @tools@, a
-- @conversation@ agent carries @llm@ and optionally @memory@, a
-- @template@ agent carries @app_type@). The @agent_id@ is not in the
-- body for the GET-by-id endpoint; for search hits, the @agent_id@
-- surfaces as the hit's @_id@ rather than as a body field.
--
-- The 'agentInfoOther' field captures the *entire* source object
-- verbatim on decode (via @pure (Object o)@). On encode,
-- 'mergeIgnoringNulls' overlays the typed fields on top of this
-- captured object, dropping @null@ values, so typed fields are
-- re-serialized under their typed form while any unknown key (forward
-- compatibility: future plugin releases adding new fields) round-trips
-- untouched. Callers constructing an 'AgentInfo' directly should set
-- 'agentInfoOther' to @Object mempty@ (or @object []@) to opt into
-- this merge behaviour; a non-'Object' value short-circuits the merge
-- and falls back to 'omitNulls' over the typed fields alone.
-- See <https://docs.opensearch.org/3.7/ml-commons-plugin/api/agent-apis/get-agent/>.
data AgentInfo = AgentInfo
  { agentInfoName :: Maybe Text,
    agentInfoType :: Maybe AgentType,
    agentInfoDescription :: Maybe Text,
    agentInfoLlm :: Maybe LlmConfig,
    agentInfoTools :: Maybe [ToolConfig],
    agentInfoParameters :: Maybe Value,
    agentInfoMemory :: Maybe MemoryConfig,
    agentInfoAppType :: Maybe Text,
    agentInfoCreatedTime :: Maybe Int64,
    agentInfoLastUpdatedTime :: Maybe Int64,
    agentInfoUser :: Maybe Value,
    agentInfoOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON AgentInfo where
  parseJSON = withObject "AgentInfo" $ \o ->
    AgentInfo
      <$> o .:? "name"
      <*> o .:? "type"
      <*> o .:? "description"
      <*> o .:? "llm"
      <*> o .:? "tools"
      <*> o .:? "parameters"
      <*> o .:? "memory"
      <*> o .:? "app_type"
      <*> o .:? "created_time"
      <*> o .:? "last_updated_time"
      <*> o .:? "user"
      <*> pure (Object o)

instance ToJSON AgentInfo where
  toJSON a =
    case agentInfoOther a of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "name" .= agentInfoName a,
          "type" .= agentInfoType a,
          "description" .= agentInfoDescription a,
          "llm" .= agentInfoLlm a,
          "tools" .= agentInfoTools a,
          "parameters" .= agentInfoParameters a,
          "memory" .= agentInfoMemory a,
          "app_type" .= agentInfoAppType a,
          "created_time" .= agentInfoCreatedTime a,
          "last_updated_time" .= agentInfoLastUpdatedTime a,
          "user" .= agentInfoUser a
        ]

-- | Overlay the typed key-value pairs on top of a captured object,
-- dropping any @null@ values so partial-update round-trips stay
-- minimal. Mirrors the Security Analytics merge helper.
mergeIgnoringNulls :: [(Key, Value)] -> Object -> Object
mergeIgnoringNulls kvs o =
  foldr (\(k, v) acc -> if v == Null then acc else KM.insert k v acc) o kvs

-- | The @hits.total.relation@ discriminator on an agent search
-- response. Mirrors the Security Analytics 'SARulesTotalRelation'
-- precedent.
data AgentTotalRelation
  = AgentTotalRelationEq
  | AgentTotalRelationGe
  | AgentTotalRelationOther Text
  deriving stock (Eq, Show)

agentTotalRelationText :: AgentTotalRelation -> Text
agentTotalRelationText = \case
  AgentTotalRelationEq -> "eq"
  AgentTotalRelationGe -> "ge"
  AgentTotalRelationOther t -> t

instance ToJSON AgentTotalRelation where
  toJSON = toJSON . agentTotalRelationText

instance FromJSON AgentTotalRelation where
  parseJSON = withText "AgentTotalRelation" $ \t ->
    pure $
      case t of
        "eq" -> AgentTotalRelationEq
        "ge" -> AgentTotalRelationGe
        other -> AgentTotalRelationOther other

-- | The @hits.total@ sub-object on an agent search response
-- (@{value, relation}@).
data AgentTotal = AgentTotal
  { agentTotalValue :: Int64,
    agentTotalRelation :: AgentTotalRelation
  }
  deriving stock (Eq, Show)

instance FromJSON AgentTotal where
  parseJSON = withObject "AgentTotal" $ \o ->
    AgentTotal
      <$> o .: "value"
      <*> o .: "relation"

instance ToJSON AgentTotal where
  toJSON AgentTotal {..} =
    object
      [ "value" .= agentTotalValue,
        "relation" .= agentTotalRelation
      ]

-- | The @_shards@ sub-object on an agent search response. Defined
-- locally under an @Agent@ prefix (mirroring the 'SARulesShards' and
-- 'ModelShards' precedent) rather than re-using the cluster-level
-- 'ShardsResult' envelope, which wraps the outer
-- @{\"_shards\": {...}}@ shape — one level too high for inline use
-- here.
data AgentShards = AgentShards
  { agentShardsTotal :: Int,
    agentShardsSuccessful :: Int,
    agentShardsSkipped :: Int,
    agentShardsFailed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON AgentShards where
  parseJSON = withObject "AgentShards" $ \o ->
    AgentShards
      <$> o .:? "total" .!= 0
      <*> o .:? "successful" .!= 0
      <*> o .:? "skipped" .!= 0
      <*> o .:? "failed" .!= 0

instance ToJSON AgentShards where
  toJSON AgentShards {..} =
    object
      [ "total" .= agentShardsTotal,
        "successful" .= agentShardsSuccessful,
        "skipped" .= agentShardsSkipped,
        "failed" .= agentShardsFailed
      ]

-- | A single hit in @hits.hits[]@ on an agent search response. Note:
-- the agent's @agent_id@ surfaces as the hit's @_id@, not as a field
-- inside @_source@ (see 'AgentInfo').
data AgentHit = AgentHit
  { agentHitIndex :: Maybe Text,
    agentHitId :: Text,
    agentHitVersion :: Maybe Int64,
    agentHitSeqNo :: Maybe Int64,
    agentHitPrimaryTerm :: Maybe Int64,
    agentHitScore :: Maybe Double,
    agentHitSource :: AgentInfo
  }
  deriving stock (Eq, Show)

instance FromJSON AgentHit where
  parseJSON = withObject "AgentHit" $ \o ->
    AgentHit
      <$> o .:? "_index"
      <*> o .: "_id"
      <*> o .:? "_version"
      <*> o .:? "_seq_no"
      <*> o .:? "_primary_term"
      <*> o .:? "_score"
      <*> o .: "_source"

instance ToJSON AgentHit where
  toJSON AgentHit {..} =
    omitNulls
      [ "_index" .= agentHitIndex,
        "_id" .= agentHitId,
        "_version" .= agentHitVersion,
        "_seq_no" .= agentHitSeqNo,
        "_primary_term" .= agentHitPrimaryTerm,
        "_score" .= agentHitScore,
        "_source" .= agentHitSource
      ]

-- | Response envelope for @POST /_plugins/_ml/agents/_search@.
-- Decoded verbatim from the standard OpenSearch search-response
-- shape; the paging metadata (@took@, @timed_out@, @_shards@,
-- @hits.total@, @hits.max_score@) is preserved alongside the agent
-- list so callers can drive pagination and observe shard health.
data AgentSearchResponse = AgentSearchResponse
  { agentSearchResponseTook :: Int64,
    agentSearchResponseTimedOut :: Bool,
    agentSearchResponseShards :: AgentShards,
    agentSearchResponseTotal :: AgentTotal,
    agentSearchResponseMaxScore :: Maybe Double,
    agentSearchResponseHits :: [AgentHit]
  }
  deriving stock (Eq, Show)

instance FromJSON AgentSearchResponse where
  parseJSON = withObject "AgentSearchResponse" $ \o -> do
    hits <- o .: "hits"
    AgentSearchResponse
      <$> o .: "took"
      <*> o .: "timed_out"
      <*> o .: "_shards"
      <*> hits .: "total"
      <*> hits .:? "max_score"
      <*> hits .:? "hits" .!= []

instance ToJSON AgentSearchResponse where
  toJSON AgentSearchResponse {..} =
    object
      [ "took" .= agentSearchResponseTook,
        "timed_out" .= agentSearchResponseTimedOut,
        "_shards" .= agentSearchResponseShards,
        "hits"
          .= object
            [ "total" .= agentSearchResponseTotal,
              "max_score" .= agentSearchResponseMaxScore,
              "hits" .= agentSearchResponseHits
            ]
      ]

-- | An 'AgentSearchResponse' with zero hits and neutral metadata, used
-- as the synthetic result when the @.plugins-ml-agent@ system index
-- does not yet exist (OpenSearch returns HTTP 404
-- @index_not_found_exception@ in that case rather than an empty search
-- result). 'Database.Bloodhound.OpenSearch3.Requests.searchAgents'
-- substitutes this for such 404 responses so callers see a uniform
-- @Right emptyResult@ regardless of whether any agent has ever been
-- registered.
emptyAgentSearchResponse :: AgentSearchResponse
emptyAgentSearchResponse =
  AgentSearchResponse
    { agentSearchResponseTook = 0,
      agentSearchResponseTimedOut = False,
      agentSearchResponseShards =
        AgentShards
          { agentShardsTotal = 0,
            agentShardsSuccessful = 0,
            agentShardsSkipped = 0,
            agentShardsFailed = 0
          },
      agentSearchResponseTotal =
        AgentTotal
          { agentTotalValue = 0,
            agentTotalRelation = AgentTotalRelationEq
          },
      agentSearchResponseMaxScore = Nothing,
      agentSearchResponseHits = []
    }
