{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.MLMemory
  ( MemoryId (..),
    MessageId (..),
    Memory (..),
    CreateMemoryRequest (..),
    CreateMemoryResponse (..),
    DeleteMemoryResponse (..),
    ListMemoriesResponse (..),
    MemoryMessage (..),
    CreateMemoryMessageRequest (..),
    CreateMemoryMessageResponse (..),
    ListMemoryMessagesResponse (..),
    MemoryMessageTraces (..),
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, withObject, (.!=), (.:?), (.=))
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (omitNulls)

-- $schema
--
-- The ML Commons memory APIs (see
-- <https://docs.opensearch.org/2.18/ml-commons-plugin/api/memory-apis/>,
-- introduced in OS 2.12) persist conversational context for ML agents:
-- each 'Memory' is a thread containing 'MemoryMessage's (a human @input@
-- paired with an AI @response@), and each message may in turn have
-- @traces@ — diagnostic sub-messages recording the agent's intermediate
-- tool calls.
--
-- /Wire notes honoured below:/
--
-- * Timestamps (@create_time@, @updated_time@) are RFC 3339 strings
--   (e.g. @2024-02-02T18:07:06.887061463Z@), not epoch milliseconds, so
--   they are kept as opaque 'Text' rather than parsed to 'UTCTime'.
-- * With the Security plugin enabled, memories and messages are always
--   private to their creator.
-- * Memory delete is /not/ idempotent: a missing memory returns HTTP
--   404 (unlike connector \/ model-group delete).

-- | A memory identifier for the
-- @\/_plugins\/_ml\/memory\/{memory_id}@ path segment.
newtype MemoryId = MemoryId {unMemoryId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | A message identifier for the
-- @\/_plugins\/_ml\/memory\/message\/{message_id}@ path segment.
newtype MessageId = MessageId {unMessageId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | A single memory record, as returned by @GET /_plugins/_ml/memory/{memory_id}@
-- and as each entry of @GET /_plugins/_ml/memory@ (the list form) and
-- each per-hit @_source@ of @/_plugins/_ml/memory/_search@. Every field
-- is 'Maybe' because the list and search shapes omit @memory_id@ /
-- @user@ in some plugin versions.
data Memory = Memory
  { memoryId :: Maybe Text,
    memoryCreateTime :: Maybe Text,
    memoryUpdatedTime :: Maybe Text,
    memoryName :: Maybe Text,
    memoryUser :: Maybe Text,
    memoryApplicationType :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON Memory where
  parseJSON = withObject "Memory" $ \v -> do
    memoryId <- v .:? "memory_id"
    memoryCreateTime <- v .:? "create_time"
    memoryUpdatedTime <- v .:? "updated_time"
    memoryName <- v .:? "name"
    memoryUser <- v .:? "user"
    memoryApplicationType <- v .:? "application_type"
    pure Memory {..}

instance ToJSON Memory where
  toJSON Memory {..} =
    omitNulls
      [ "memory_id" .= memoryId,
        "create_time" .= memoryCreateTime,
        "updated_time" .= memoryUpdatedTime,
        "name" .= memoryName,
        "user" .= memoryUser,
        "application_type" .= memoryApplicationType
      ]

-- | Request body for @POST /_plugins/_ml/memory/@. Only @name@ is
-- documented.
newtype CreateMemoryRequest = CreateMemoryRequest
  { createMemoryName :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON CreateMemoryRequest where
  parseJSON = withObject "CreateMemoryRequest" $ \v -> do
    createMemoryName <- v .:? "name"
    pure CreateMemoryRequest {..}

instance ToJSON CreateMemoryRequest where
  toJSON (CreateMemoryRequest mName) =
    omitNulls ["name" .= mName]

-- | Response of @POST /_plugins/_ml/memory/@: @{memory_id}@.
newtype CreateMemoryResponse = CreateMemoryResponse
  { createMemoryResponseId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON CreateMemoryResponse where
  parseJSON = withObject "CreateMemoryResponse" $ \v -> do
    createMemoryResponseId <- v .:? "memory_id"
    pure CreateMemoryResponse {..}

instance ToJSON CreateMemoryResponse where
  toJSON (CreateMemoryResponse mId) =
    omitNulls ["memory_id" .= mId]

-- | Response of @DELETE /_plugins/_ml/memory/{memory_id}@:
-- @{success: <bool>}@. Unlike connector \/ model-group delete, memory
-- delete is /not/ idempotent — a missing memory returns HTTP 404.
newtype DeleteMemoryResponse = DeleteMemoryResponse
  { deleteMemoryResponseSuccess :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteMemoryResponse where
  parseJSON = withObject "DeleteMemoryResponse" $ \v -> do
    deleteMemoryResponseSuccess <- v .:? "success"
    pure DeleteMemoryResponse {..}

instance ToJSON DeleteMemoryResponse where
  toJSON (DeleteMemoryResponse mSuccess) =
    omitNulls ["success" .= mSuccess]

-- | Response of the list form @GET /_plugins/_ml/memory@:
-- @{"memories": [...]}@.
newtype ListMemoriesResponse = ListMemoriesResponse
  { listMemoriesResponseMemories :: [Memory]
  }
  deriving stock (Eq, Show)

instance FromJSON ListMemoriesResponse where
  parseJSON = withObject "ListMemoriesResponse" $ \v -> do
    listMemoriesResponseMemories <- v .:? "memories" .!= []
    pure ListMemoriesResponse {..}

instance ToJSON ListMemoriesResponse where
  toJSON (ListMemoriesResponse ms) =
    omitNulls ["memories" .= ms]

-- | A single message within a memory. Returned by the get-message,
-- list-messages, search-message, and trace endpoints; every field is
-- 'Maybe' because traces carry @parent_message_id@ \/ @trace_number@
-- that ordinary messages omit, and because @input@ \/ @response@ may be
-- null when only @additional_info@ was supplied. @additional_info@ is an
-- opaque JSON object (arbitrary key/value metadata).
data MemoryMessage = MemoryMessage
  { memoryMessageMemoryId :: Maybe Text,
    memoryMessageId :: Maybe Text,
    memoryMessageCreateTime :: Maybe Text,
    memoryMessageUpdatedTime :: Maybe Text,
    memoryMessageInput :: Maybe Text,
    memoryMessagePromptTemplate :: Maybe Text,
    memoryMessageResponse :: Maybe Text,
    memoryMessageOrigin :: Maybe Text,
    memoryMessageAdditionalInfo :: Maybe Value,
    memoryMessageParentMessageId :: Maybe Text,
    memoryMessageTraceNumber :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON MemoryMessage where
  parseJSON = withObject "MemoryMessage" $ \v -> do
    memoryMessageMemoryId <- v .:? "memory_id"
    memoryMessageId <- v .:? "message_id"
    memoryMessageCreateTime <- v .:? "create_time"
    memoryMessageUpdatedTime <- v .:? "updated_time"
    memoryMessageInput <- v .:? "input"
    memoryMessagePromptTemplate <- v .:? "prompt_template"
    memoryMessageResponse <- v .:? "response"
    memoryMessageOrigin <- v .:? "origin"
    memoryMessageAdditionalInfo <- v .:? "additional_info"
    memoryMessageParentMessageId <- v .:? "parent_message_id"
    memoryMessageTraceNumber <- v .:? "trace_number"
    pure MemoryMessage {..}

instance ToJSON MemoryMessage where
  toJSON MemoryMessage {..} =
    omitNulls
      [ "memory_id" .= memoryMessageMemoryId,
        "message_id" .= memoryMessageId,
        "create_time" .= memoryMessageCreateTime,
        "updated_time" .= memoryMessageUpdatedTime,
        "input" .= memoryMessageInput,
        "prompt_template" .= memoryMessagePromptTemplate,
        "response" .= memoryMessageResponse,
        "origin" .= memoryMessageOrigin,
        "additional_info" .= memoryMessageAdditionalInfo,
        "parent_message_id" .= memoryMessageParentMessageId,
        "trace_number" .= memoryMessageTraceNumber
      ]

-- | Request body for @POST /_plugins/_ml/memory/{memory_id}/messages@.
-- At least one field must be non-null/non-empty. Only @additional_info@
-- is updatable via the PUT form; the other fields are write-once.
data CreateMemoryMessageRequest = CreateMemoryMessageRequest
  { createMemoryMessageInput :: Maybe Text,
    createMemoryMessagePromptTemplate :: Maybe Text,
    createMemoryMessageResponse :: Maybe Text,
    createMemoryMessageOrigin :: Maybe Text,
    createMemoryMessageAdditionalInfo :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON CreateMemoryMessageRequest where
  parseJSON = withObject "CreateMemoryMessageRequest" $ \v -> do
    createMemoryMessageInput <- v .:? "input"
    createMemoryMessagePromptTemplate <- v .:? "prompt_template"
    createMemoryMessageResponse <- v .:? "response"
    createMemoryMessageOrigin <- v .:? "origin"
    createMemoryMessageAdditionalInfo <- v .:? "additional_info"
    pure CreateMemoryMessageRequest {..}

instance ToJSON CreateMemoryMessageRequest where
  toJSON CreateMemoryMessageRequest {..} =
    omitNulls
      [ "input" .= createMemoryMessageInput,
        "prompt_template" .= createMemoryMessagePromptTemplate,
        "response" .= createMemoryMessageResponse,
        "origin" .= createMemoryMessageOrigin,
        "additional_info" .= createMemoryMessageAdditionalInfo
      ]

-- | Response of @POST /_plugins/_ml/memory/{memory_id}/messages@:
-- @{message_id}@.
newtype CreateMemoryMessageResponse = CreateMemoryMessageResponse
  { createMemoryMessageResponseId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON CreateMemoryMessageResponse where
  parseJSON = withObject "CreateMemoryMessageResponse" $ \v -> do
    createMemoryMessageResponseId <- v .:? "message_id"
    pure CreateMemoryMessageResponse {..}

instance ToJSON CreateMemoryMessageResponse where
  toJSON (CreateMemoryMessageResponse mId) =
    omitNulls ["message_id" .= mId]

-- | Response of the list form
-- @GET /_plugins/_ml/memory/{memory_id}/messages@: @{"messages": [...]}@.
newtype ListMemoryMessagesResponse = ListMemoryMessagesResponse
  { listMemoryMessagesResponseMessages :: [MemoryMessage]
  }
  deriving stock (Eq, Show)

instance FromJSON ListMemoryMessagesResponse where
  parseJSON = withObject "ListMemoryMessagesResponse" $ \v -> do
    listMemoryMessagesResponseMessages <- v .:? "messages" .!= []
    pure ListMemoryMessagesResponse {..}

instance ToJSON ListMemoryMessagesResponse where
  toJSON (ListMemoryMessagesResponse ms) =
    omitNulls ["messages" .= ms]

-- | Response of @GET /_plugins/_ml/memory/message/{message_id}/traces@:
-- @{"traces": [...]}@, where each entry has the full 'MemoryMessage'
-- shape (with @parent_message_id@ and @trace_number@ populated).
newtype MemoryMessageTraces = MemoryMessageTraces
  { memoryMessageTracesTraces :: [MemoryMessage]
  }
  deriving stock (Eq, Show)

instance FromJSON MemoryMessageTraces where
  parseJSON = withObject "MemoryMessageTraces" $ \v -> do
    memoryMessageTracesTraces <- v .:? "traces" .!= []
    pure MemoryMessageTraces {..}

instance ToJSON MemoryMessageTraces where
  toJSON (MemoryMessageTraces ts) =
    omitNulls ["traces" .= ts]
