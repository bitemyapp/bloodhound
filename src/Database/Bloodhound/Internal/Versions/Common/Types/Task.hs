{-# LANGUAGE OverloadedStrings #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Task where

import Control.Monad (forM)
import Data.Aeson
import Data.Aeson.Key (toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Text (Text)
import Data.Word (Word32)
import Database.Bloodhound.Internal.Versions.Common.Types.Units (TimeUnits)
import GHC.Generics
import Optics.Lens

data TaskResponse a = TaskResponse
  { taskResponseCompleted :: Bool,
    taskResponseTask :: Task a,
    taskResponseResponse :: Maybe a,
    taskResponseError :: Maybe Object
  }
  deriving stock (Eq, Show, Generic)

instance (FromJSON a) => FromJSON (TaskResponse a) where
  parseJSON = withObject "TaskResponse" $ \v ->
    TaskResponse
      <$> v .: "completed"
      <*> v .: "task"
      <*> (v .:? "response" >>= maybe (v .:? "reponse") (pure . Just))
      <*> v .:? "error"

taskResponseCompletedLens :: Lens' (TaskResponse a) Bool
taskResponseCompletedLens = lens taskResponseCompleted (\x y -> x {taskResponseCompleted = y})

taskResponseTaskLens :: Lens' (TaskResponse a) (Task a)
taskResponseTaskLens = lens taskResponseTask (\x y -> x {taskResponseTask = y})

taskResponseResponseLens :: Lens' (TaskResponse a) (Maybe a)
taskResponseResponseLens = lens taskResponseResponse (\x y -> x {taskResponseResponse = y})

taskResponseErrorLens :: Lens' (TaskResponse a) (Maybe Object)
taskResponseErrorLens = lens taskResponseError (\x y -> x {taskResponseError = y})

data Task a = Task
  { taskNode :: Text,
    taskId :: Int,
    taskType :: Text,
    taskAction :: Text,
    taskStatus :: a,
    taskDescription :: Text,
    taskStartTimeInMillis :: Integer,
    taskRunningTimeInNanos :: Integer,
    taskCancellable :: Bool,
    taskParentTaskId :: Maybe Text,
    taskHeaders :: Maybe Object
  }
  deriving stock (Eq, Show, Generic)

instance (FromJSON a) => FromJSON (Task a) where
  parseJSON = withObject "Task" $ \v ->
    Task
      <$> v .: "node"
      <*> v .: "id"
      <*> v .: "type"
      <*> v .: "action"
      <*> v .: "status"
      <*> v .: "description"
      <*> v .: "start_time_in_millis"
      <*> v .: "running_time_in_nanos"
      <*> v .: "cancellable"
      <*> v .:? "parent_task_id"
      <*> v .:? "headers"

newtype TaskNodeId = TaskNodeId Text
  deriving stock (Eq, Show)

instance FromJSON TaskNodeId where
  parseJSON = withObject "TaskNodeId" $ \o -> TaskNodeId <$> o .: "task"

taskNodeLens :: Lens' (Task a) Text
taskNodeLens = lens taskNode (\x y -> x {taskNode = y})

taskIdLens :: Lens' (Task a) Int
taskIdLens = lens taskId (\x y -> x {taskId = y})

taskTypeLens :: Lens' (Task a) Text
taskTypeLens = lens taskType (\x y -> x {taskType = y})

taskActionLens :: Lens' (Task a) Text
taskActionLens = lens taskAction (\x y -> x {taskAction = y})

taskStatusLens :: Lens' (Task a) a
taskStatusLens = lens taskStatus (\x y -> x {taskStatus = y})

taskDescriptionLens :: Lens' (Task a) Text
taskDescriptionLens = lens taskDescription (\x y -> x {taskDescription = y})

taskStartTimeInMillisLens :: Lens' (Task a) Integer
taskStartTimeInMillisLens = lens taskStartTimeInMillis (\x y -> x {taskStartTimeInMillis = y})

taskRunningTimeInNanosLens :: Lens' (Task a) Integer
taskRunningTimeInNanosLens = lens taskRunningTimeInNanos (\x y -> x {taskRunningTimeInNanos = y})

taskCancellableLens :: Lens' (Task a) Bool
taskCancellableLens = lens taskCancellable (\x y -> x {taskCancellable = y})

taskParentTaskIdLens :: Lens' (Task a) (Maybe Text)
taskParentTaskIdLens = lens taskParentTaskId (\x y -> x {taskParentTaskId = y})

taskHeadersLens :: Lens' (Task a) (Maybe Object)
taskHeadersLens = lens taskHeaders (\x y -> x {taskHeaders = y})

-- $taskParentTaskIdSentinel
--
-- /Note/: like 'TaskInfo', Elasticsearch emits @"parent_task_id": "-1"@
-- (present, not absent) for top-level tasks with no parent on the
-- single-task GET endpoint. The decoder keeps this verbatim, so
-- 'taskParentTaskId' is @'Just' "-1"@ — not 'Nothing' — for such
-- tasks. Callers that want \"has no parent\" semantics should test for
-- both 'Nothing' and @'Just' "-1"@.

-- $taskList
--
-- /List tasks/ (@GET /_tasks@) returns every currently running task on
-- the cluster (optionally filtered). Unlike the single-task 'Task a'
-- record, the list endpoint does not return a typed per-task @status@
-- payload, so 'TaskInfo' models only the task's own fields. The response
-- is grouped by node by default; see 'TaskListResponse' and
-- 'taskListFlat'.

-- | A single task as returned by @GET /_tasks@. Each 'taskInfoNode'
-- carries its originating node id, so flattening a 'TaskListResponse'
-- with 'taskListFlat' loses no task-level context.
data TaskInfo = TaskInfo
  { taskInfoNode :: Text,
    taskInfoId :: Int,
    taskInfoType :: Text,
    taskInfoAction :: Text,
    taskInfoDescription :: Maybe Text,
    taskInfoStartTimeInMillis :: Integer,
    taskInfoRunningTimeInNanos :: Integer,
    taskInfoCancellable :: Bool,
    taskInfoParentTaskId :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON TaskInfo where
  parseJSON = withObject "TaskInfo" $ \v ->
    TaskInfo
      <$> v .: "node"
      <*> v .: "id"
      <*> v .: "type"
      <*> v .: "action"
      <*> v .:? "description"
      <*> v .: "start_time_in_millis"
      <*> v .: "running_time_in_nanos"
      <*> v .: "cancellable"
      <*> v .:? "parent_task_id"

taskInfoNodeLens :: Lens' TaskInfo Text
taskInfoNodeLens = lens taskInfoNode (\x y -> x {taskInfoNode = y})

taskInfoIdLens :: Lens' TaskInfo Int
taskInfoIdLens = lens taskInfoId (\x y -> x {taskInfoId = y})

taskInfoTypeLens :: Lens' TaskInfo Text
taskInfoTypeLens = lens taskInfoType (\x y -> x {taskInfoType = y})

taskInfoActionLens :: Lens' TaskInfo Text
taskInfoActionLens = lens taskInfoAction (\x y -> x {taskInfoAction = y})

taskInfoDescriptionLens :: Lens' TaskInfo (Maybe Text)
taskInfoDescriptionLens = lens taskInfoDescription (\x y -> x {taskInfoDescription = y})

taskInfoStartTimeInMillisLens :: Lens' TaskInfo Integer
taskInfoStartTimeInMillisLens = lens taskInfoStartTimeInMillis (\x y -> x {taskInfoStartTimeInMillis = y})

taskInfoRunningTimeInNanosLens :: Lens' TaskInfo Integer
taskInfoRunningTimeInNanosLens = lens taskInfoRunningTimeInNanos (\x y -> x {taskInfoRunningTimeInNanos = y})

taskInfoCancellableLens :: Lens' TaskInfo Bool
taskInfoCancellableLens = lens taskInfoCancellable (\x y -> x {taskInfoCancellable = y})

taskInfoParentTaskIdLens :: Lens' TaskInfo (Maybe Text)
taskInfoParentTaskIdLens = lens taskInfoParentTaskId (\x y -> x {taskInfoParentTaskId = y})

-- $parentTaskIdSentinel
--
-- /Note/: Elasticsearch emits @"parent_task_id": "-1"@ (present, not
-- absent) for top-level tasks with no parent. The decoder keeps this
-- verbatim, so 'taskInfoParentTaskId' is @'Just' "-1"@ — not
-- 'Nothing' — for such tasks. Callers that want \"has no parent\"
-- semantics should test for both 'Nothing' and @'Just' "-1"@.

-- | One node entry within the @nodes@ map of a 'TaskListResponse'. The
-- @tasks@ sub-object is decoded into a flat list of 'TaskInfo'. Node
-- envelope fields other than the id are optional because backends (ES
-- vs OpenSearch) and versions differ in which they emit.
--
-- /Note/: 'taskListNodeId' is a placeholder (@""@) when a node value is
-- decoded in isolation; the 'TaskListResponse' decoder stamps it with
-- the @nodes@ map key (the real node id), mirroring the
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ILM.ILMPolicies'
-- id-stamping convention.
data TaskListNode = TaskListNode
  { taskListNodeId :: Text,
    taskListNodeName :: Maybe Text,
    taskListNodeTransportAddress :: Maybe Text,
    taskListNodeHost :: Maybe Text,
    taskListNodeIp :: Maybe Text,
    taskListNodeTasks :: [TaskInfo]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON TaskListNode where
  parseJSON = withObject "TaskListNode" $ \v -> do
    tasksObj <- v .:? "tasks" .!= KM.empty
    tasks <- forM (KM.toList tasksObj) $ \(_, taskVal) -> parseJSON taskVal
    name <- v .:? "name"
    transportAddress <- v .:? "transport_address"
    host <- v .:? "host"
    ip <- v .:? "ip"
    pure
      TaskListNode
        { taskListNodeId = "",
          taskListNodeName = name,
          taskListNodeTransportAddress = transportAddress,
          taskListNodeHost = host,
          taskListNodeIp = ip,
          taskListNodeTasks = tasks
        }

taskListNodeIdLens :: Lens' TaskListNode Text
taskListNodeIdLens = lens taskListNodeId (\x y -> x {taskListNodeId = y})

taskListNodeNameLens :: Lens' TaskListNode (Maybe Text)
taskListNodeNameLens = lens taskListNodeName (\x y -> x {taskListNodeName = y})

taskListNodeTransportAddressLens :: Lens' TaskListNode (Maybe Text)
taskListNodeTransportAddressLens = lens taskListNodeTransportAddress (\x y -> x {taskListNodeTransportAddress = y})

taskListNodeHostLens :: Lens' TaskListNode (Maybe Text)
taskListNodeHostLens = lens taskListNodeHost (\x y -> x {taskListNodeHost = y})

taskListNodeIpLens :: Lens' TaskListNode (Maybe Text)
taskListNodeIpLens = lens taskListNodeIp (\x y -> x {taskListNodeIp = y})

taskListNodeTasksLens :: Lens' TaskListNode [TaskInfo]
taskListNodeTasksLens = lens taskListNodeTasks (\x y -> x {taskListNodeTasks = y})

-- | The response of @GET /_tasks@ with the default @group_by=nodes@
-- (the server default). The top-level @nodes@ object is decoded into a
-- list of 'TaskListNode'; the map key (the node id) is stamped onto
-- 'taskListNodeId'. Use 'taskListFlat' to recover a flat list of every
-- task across all nodes.
--
-- /Note/: the @group_by@ URI parameter (@parents@ or @none@) changes
-- the response shape; only the default @nodes@ grouping is modelled
-- here, matching the precedent of other list endpoints in this module.
newtype TaskListResponse = TaskListResponse
  { taskListResponseNodes :: [TaskListNode]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON TaskListResponse where
  parseJSON = withObject "TaskListResponse" $ \o -> do
    nodesMap <- o .: "nodes"
    nodes <- forM (KM.toList nodesMap) $ \(nodeKey, nodeVal) -> do
      node <- parseJSON nodeVal
      pure (node {taskListNodeId = toText nodeKey})
    pure (TaskListResponse nodes)

taskListResponseNodesLens :: Lens' TaskListResponse [TaskListNode]
taskListResponseNodesLens = lens taskListResponseNodes (\x y -> x {taskListResponseNodes = y})

-- | Flatten a 'TaskListResponse' into the list of every 'TaskInfo' it
-- contains, across all nodes. This recovers the @['TaskInfo']@ view
-- implied by the @GET /_tasks@ acceptance.
taskListFlat :: TaskListResponse -> [TaskInfo]
taskListFlat = concatMap taskListNodeTasks . taskListResponseNodes

-- | @group_by@ URI parameter for @GET /_tasks@. Controls how the server
-- groups tasks in the response. Only 'TaskListGroupByNodes' (the server
-- default) is faithfully modelled by 'TaskListResponse'; the other
-- variants still render correctly on the wire but their response shape
-- is not decoded.
data TaskListGroupBy
  = TaskListGroupByNodes
  | TaskListGroupByParents
  | TaskListGroupByNone
  deriving stock (Eq, Show)

renderTaskListGroupBy :: TaskListGroupBy -> Text
renderTaskListGroupBy TaskListGroupByNodes = "nodes"
renderTaskListGroupBy TaskListGroupByParents = "parents"
renderTaskListGroupBy TaskListGroupByNone = "none"

-- | The commonly-used URI parameters accepted by @GET /_tasks@:
-- @nodes@, @actions@, @detailed@, @parent_task_id@,
-- @wait_for_completion@, @timeout@ and @group_by@. Every field is
-- optional so 'defaultTaskListOptions' renders to no parameters at all
-- — byte-for-byte identical to a parameterless call.
data TaskListOptions = TaskListOptions
  { taskListOptionsNodes :: Maybe [Text],
    taskListOptionsActions :: Maybe [Text],
    taskListOptionsDetailed :: Maybe Bool,
    taskListOptionsParentTaskId :: Maybe Text,
    taskListOptionsWaitForCompletion :: Maybe Bool,
    taskListOptionsTimeout :: Maybe (TimeUnits, Word32),
    taskListOptionsGroupBy :: Maybe TaskListGroupBy
  }
  deriving stock (Eq, Show)

-- | 'TaskListOptions' with every parameter set to 'Nothing'. Produces no
-- query string, so @'listTasks' ('Just' 'defaultTaskListOptions')@ emits
-- a request identical to @'listTasks' 'Nothing'@.
defaultTaskListOptions :: TaskListOptions
defaultTaskListOptions =
  TaskListOptions
    { taskListOptionsNodes = Nothing,
      taskListOptionsActions = Nothing,
      taskListOptionsDetailed = Nothing,
      taskListOptionsParentTaskId = Nothing,
      taskListOptionsWaitForCompletion = Nothing,
      taskListOptionsTimeout = Nothing,
      taskListOptionsGroupBy = Nothing
    }

taskListOptionsNodesLens :: Lens' TaskListOptions (Maybe [Text])
taskListOptionsNodesLens = lens taskListOptionsNodes (\x y -> x {taskListOptionsNodes = y})

taskListOptionsActionsLens :: Lens' TaskListOptions (Maybe [Text])
taskListOptionsActionsLens = lens taskListOptionsActions (\x y -> x {taskListOptionsActions = y})

taskListOptionsDetailedLens :: Lens' TaskListOptions (Maybe Bool)
taskListOptionsDetailedLens = lens taskListOptionsDetailed (\x y -> x {taskListOptionsDetailed = y})

taskListOptionsParentTaskIdLens :: Lens' TaskListOptions (Maybe Text)
taskListOptionsParentTaskIdLens = lens taskListOptionsParentTaskId (\x y -> x {taskListOptionsParentTaskId = y})

taskListOptionsWaitForCompletionLens :: Lens' TaskListOptions (Maybe Bool)
taskListOptionsWaitForCompletionLens = lens taskListOptionsWaitForCompletion (\x y -> x {taskListOptionsWaitForCompletion = y})

taskListOptionsTimeoutLens :: Lens' TaskListOptions (Maybe (TimeUnits, Word32))
taskListOptionsTimeoutLens = lens taskListOptionsTimeout (\x y -> x {taskListOptionsTimeout = y})

taskListOptionsGroupByLens :: Lens' TaskListOptions (Maybe TaskListGroupBy)
taskListOptionsGroupByLens = lens taskListOptionsGroupBy (\x y -> x {taskListOptionsGroupBy = y})

-- $taskGet
--
-- /Get task/ (@GET /_tasks/{task_id}@) returns the current state of a
-- single task. Unlike the list endpoint, it cannot be filtered by node
-- or action, so 'TaskGetOptions' exposes only the URI parameters
-- documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/tasks.html#get-task>
-- and
-- <https://docs.opensearch.org/latest/api-reference/tasks/#get-a-task>:
-- @wait_for_completion@ and @timeout@.
--
-- /Note/: @detailed@ is intentionally omitted. Unlike @GET /_tasks@
-- ('TaskListOptions'), the single-task endpoint always returns the full
-- task description, so Elasticsearch and OpenSearch reject
-- @?detailed=...@ with HTTP 400 (@contains unrecognized parameter:
-- [detailed]@). The same applies to @nodes@, @actions@, @parent_task_id@
-- and @group_by@ — see 'TaskListOptions' for those.
--
-- OpenSearch additionally documents @master_timeout@,
-- @cluster_manager_timeout@ and @request_timeout@ for this endpoint;
-- they are intentionally omitted here to match the Elasticsearch
-- contract. A future bead can widen the type if cross-backend parity is
-- needed.

-- | The URI parameters accepted by @GET /_tasks/{task_id}@:
-- @wait_for_completion@ and @timeout@. Every field is optional so
-- 'defaultTaskGetOptions' renders to no parameters at all —
-- byte-for-byte identical to a parameterless call.
data TaskGetOptions = TaskGetOptions
  { taskGetOptionsWaitForCompletion :: Maybe Bool,
    taskGetOptionsTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'TaskGetOptions' with every parameter set to 'Nothing'. Produces no
-- query string, so @'Database.Bloodhound.Common.Requests.getTaskWith'
-- 'defaultTaskGetOptions'@ emits a request identical to
-- 'Database.Bloodhound.Common.Requests.getTask'.
defaultTaskGetOptions :: TaskGetOptions
defaultTaskGetOptions =
  TaskGetOptions
    { taskGetOptionsWaitForCompletion = Nothing,
      taskGetOptionsTimeout = Nothing
    }

taskGetOptionsWaitForCompletionLens :: Lens' TaskGetOptions (Maybe Bool)
taskGetOptionsWaitForCompletionLens = lens taskGetOptionsWaitForCompletion (\x y -> x {taskGetOptionsWaitForCompletion = y})

taskGetOptionsTimeoutLens :: Lens' TaskGetOptions (Maybe (TimeUnits, Word32))
taskGetOptionsTimeoutLens = lens taskGetOptionsTimeout (\x y -> x {taskGetOptionsTimeout = y})
