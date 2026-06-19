{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.TasksSpec (spec) where

import qualified Data.List as L
import qualified Data.Text as T
import TestsUtils.Common
import TestsUtils.Import

spec :: Spec
spec = do
  -- ------------------------------------------------------------------ --
  -- FromJSON decoding (pure, no ES required)                            --
  -- ------------------------------------------------------------------ --
  describe "TaskListResponse FromJSON" $ do
    let singleTask =
          "{\"nodes\":{\"n1\":{"
            <> "\"name\":\"node-1\","
            <> "\"transport_address\":\"127.0.0.1:9300\","
            <> "\"host\":\"127.0.0.1\","
            <> "\"ip\":\"127.0.0.1\","
            <> "\"tasks\":{\"n1:42\":{"
            <> "\"node\":\"n1\","
            <> "\"id\":42,"
            <> "\"type\":\"transport\","
            <> "\"action\":\"indices:data/write/reindex\","
            <> "\"description\":\"reindex [bloodhound-tests-twitter-1]\","
            <> "\"start_time_in_millis\":1700000000000,"
            <> "\"running_time_in_nanos\":5000000000,"
            <> "\"cancellable\":true,"
            <> "\"parent_task_id\":\"n1:1\""
            <> "}}}}}"

    it "parses a nodes-grouped response and stamps the node id" $ do
      let parsed = decode singleTask :: Maybe TaskListResponse
      parsed `shouldSatisfy` isJust
      case parsed of
        Just resp -> do
          length (taskListResponseNodes resp) `shouldBe` 1
          case taskListResponseNodes resp of
            (node : _) -> taskListNodeId node `shouldBe` "n1"
            _ -> expectationFailure "expected at least one node"
        Nothing -> expectationFailure "expected TaskListResponse parse"

    it "flattens to a single TaskInfo with the expected fields" $
      case decode singleTask :: Maybe TaskListResponse of
        Just resp ->
          case taskListFlat resp of
            [t] -> do
              taskInfoNode t `shouldBe` "n1"
              taskInfoId t `shouldBe` 42
              taskInfoType t `shouldBe` "transport"
              taskInfoAction t `shouldBe` "indices:data/write/reindex"
              taskInfoDescription t `shouldBe` Just "reindex [bloodhound-tests-twitter-1]"
              taskInfoStartTimeInMillis t `shouldBe` 1700000000000
              taskInfoRunningTimeInNanos t `shouldBe` 5000000000
              taskInfoCancellable t `shouldBe` True
              taskInfoParentTaskId t `shouldBe` Just "n1:1"
            _ -> expectationFailure "expected exactly one task"
        Nothing -> expectationFailure "expected TaskListResponse parse"

    it "parses a node with no tasks into an empty flat list" $ do
      let payload =
            "{\"nodes\":{\"n1\":{\"name\":\"node-1\",\"tasks\":{}}}}"
      case decode payload :: Maybe TaskListResponse of
        Just resp -> taskListFlat resp `shouldBe` []
        Nothing -> expectationFailure "expected TaskListResponse parse"

    it "tolerates a missing tasks key on a node" $ do
      let payload =
            "{\"nodes\":{\"n1\":{\"name\":\"node-1\"}}}"
      case decode payload :: Maybe TaskListResponse of
        Just resp -> taskListFlat resp `shouldBe` []
        Nothing -> expectationFailure "expected TaskListResponse parse"

    it "parses multiple nodes and tasks" $ do
      let payload =
            "{\"nodes\":{"
              <> "\"n1\":{\"tasks\":{\"n1:1\":{\"node\":\"n1\",\"id\":1,\"type\":\"transport\",\"action\":\"a1\",\"start_time_in_millis\":1,\"running_time_in_nanos\":1,\"cancellable\":false}}},"
              <> "\"n2\":{\"tasks\":{\"n2:2\":{\"node\":\"n2\",\"id\":2,\"type\":\"transport\",\"action\":\"a2\",\"start_time_in_millis\":2,\"running_time_in_nanos\":2,\"cancellable\":true}}}"
              <> "}}"
      case decode payload :: Maybe TaskListResponse of
        Just resp -> do
          let tasks = taskListFlat resp
          L.sort (taskInfoAction <$> tasks) `shouldBe` ["a1", "a2"]
          -- payload omits description / parent_task_id, so the .:?
          -- decode path must yield Nothing for every task.
          let descriptions = taskInfoDescription <$> tasks
              parents = taskInfoParentTaskId <$> tasks
          all isNothing descriptions `shouldBe` True
          all isNothing parents `shouldBe` True
        Nothing -> expectationFailure "expected TaskListResponse parse"

  -- ------------------------------------------------------------------ --
  -- taskListOptionsParams: pure URI rendering (no ES required)          --
  -- ------------------------------------------------------------------ --
  describe "taskListOptionsParams URI rendering" $ do
    let normalize :: [(T.Text, Maybe T.Text)] -> [(T.Text, Maybe T.Text)]
        normalize = L.sort

    it "defaultTaskListOptions emits no params" $
      taskListOptionsParams defaultTaskListOptions
        `shouldBe` []

    it "renders nodes as a comma-joined list" $ do
      let opts =
            defaultTaskListOptions
              { taskListOptionsNodes = Just ["node-a", "node-b"]
              }
      taskListOptionsParams opts
        `shouldBe` [("nodes", Just "node-a,node-b")]

    it "renders actions as a comma-joined list" $ do
      let opts =
            defaultTaskListOptions
              { taskListOptionsActions =
                  Just ["indices:data/write/reindex", "indices:data/read/search"]
              }
      taskListOptionsParams opts
        `shouldBe` [("actions", Just "indices:data/write/reindex,indices:data/read/search")]

    it "renders booleans as lowercase true/false" $ do
      let opts =
            defaultTaskListOptions
              { taskListOptionsDetailed = Just True,
                taskListOptionsWaitForCompletion = Just False
              }
      normalize (taskListOptionsParams opts)
        `shouldBe` [ ("detailed", Just "true"),
                     ("wait_for_completion", Just "false")
                   ]

    it "renders parent_task_id verbatim" $ do
      let opts =
            defaultTaskListOptions
              { taskListOptionsParentTaskId = Just "n1:1"
              }
      taskListOptionsParams opts
        `shouldBe` [("parent_task_id", Just "n1:1")]

    it "renders timeout as <n><suffix>" $ do
      let opts =
            defaultTaskListOptions
              { taskListOptionsTimeout = Just (TimeUnitSeconds, 30)
              }
      taskListOptionsParams opts
        `shouldBe` [("timeout", Just "30s")]

    it "renders group_by via renderTaskListGroupBy" $ do
      let opts =
            defaultTaskListOptions
              { taskListOptionsGroupBy = Just TaskListGroupByParents
              }
      taskListOptionsParams opts
        `shouldBe` [("group_by", Just "parents")]

    it "emits every param together when all are set" $ do
      let opts =
            defaultTaskListOptions
              { taskListOptionsNodes = Just ["n1"],
                taskListOptionsActions = Just ["indices:data/write/reindex"],
                taskListOptionsDetailed = Just True,
                taskListOptionsParentTaskId = Just "n1:0",
                taskListOptionsWaitForCompletion = Just True,
                taskListOptionsTimeout = Just (TimeUnitMilliseconds, 500),
                taskListOptionsGroupBy = Just TaskListGroupByNodes
              }
      normalize (taskListOptionsParams opts)
        `shouldBe` [ ("actions", Just "indices:data/write/reindex"),
                     ("detailed", Just "true"),
                     ("group_by", Just "nodes"),
                     ("nodes", Just "n1"),
                     ("parent_task_id", Just "n1:0"),
                     ("timeout", Just "500ms"),
                     ("wait_for_completion", Just "true")
                   ]

  -- ------------------------------------------------------------------ --
  -- Live integration (requires ES/OpenSearch at ES_TEST_SERVER)         --
  -- ------------------------------------------------------------------ --
  describe "listTasks live" $ do
    it "returns the responding node when called unfiltered" $
      withTestEnv $ do
        resp <- performBHRequest $ listTasks Nothing
        liftIO $ length (taskListResponseNodes resp) `shouldSatisfy` (>= 1)

    it "accepts detailed=true and still parses" $
      withTestEnv $ do
        let opts = defaultTaskListOptions {taskListOptionsDetailed = Just True}
        resp <- performBHRequest $ listTasks (Just opts)
        liftIO $ length (taskListResponseNodes resp) `shouldSatisfy` (>= 1)

  -- ------------------------------------------------------------------ --
  -- cancelTask live (requires ES/OpenSearch at ES_TEST_SERVER)          --
  -- ------------------------------------------------------------------ --
  describe "cancelTask live" $ do
    it "cancels a running async reindex and lists the cancelled task" $
      withTestEnv $ do
        _ <- insertData
        let target = [qqIndexName|bloodhound-tests-twitter-cancel-target|]
        _ <- tryPerformBHRequest $ deleteIndex target
        _ <-
          performBHRequest $
            createIndex (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits) target
        taskNodeId <- assertRight =<< tryPerformBHRequest (reindexAsync $ mkReindexRequest testIndex target)
        -- Small race window: the single-doc reindex may finish before the
        -- cancel lands, in which case the response lists no nodes. When the
        -- task is still running the cancel response lists it (>= 1 node).
        cancelled <- performBHRequest $ cancelTask taskNodeId
        liftIO $ length (taskListResponseNodes cancelled) `shouldSatisfy` (>= 1)

assertRight :: (Show a, MonadFail m) => Either a b -> m b
assertRight (Left x) = fail $ "Expected Right, got Left: " <> show x
assertRight (Right x) = pure x
