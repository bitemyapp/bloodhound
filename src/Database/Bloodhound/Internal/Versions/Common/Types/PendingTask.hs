{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.PendingTask
  ( -- * Pending cluster task
    PendingTask (..),
    PendingTaskPriority (..),

    -- * Optics
    pendingTaskInsertOrderLens,
    pendingTaskPriorityLens,
    pendingTaskSourceLens,
    pendingTaskExecutingLens,
    pendingTaskTimeInQueueMillisLens,
    pendingTaskTimeInQueueLens,
    pendingTaskOtherLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- | A single entry of the @tasks@ array returned by
-- @GET /_cluster/pending_tasks@ — the cluster-level changes not yet
-- executed by the master (e.g. index creation, mapping updates, shard
-- starts, reroutes). The typed fields mirror the universally-present
-- keys of the ES response; anything else the server reports is kept
-- verbatim in 'pendingTaskOther' so future ES additions decode cleanly.
--
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-pending.html>)
data PendingTask = PendingTask
  { pendingTaskInsertOrder :: Int,
    pendingTaskPriority :: PendingTaskPriority,
    pendingTaskSource :: Text,
    pendingTaskExecuting :: Bool,
    pendingTaskTimeInQueueMillis :: Int,
    pendingTaskTimeInQueue :: Text,
    pendingTaskOther :: Value
  }
  deriving stock (Eq, Show)

-- | The @priority@ ES assigns to a queued cluster task. These are the
-- fixed values of Elasticsearch's @org.elasticsearch.cluster.Priority@
-- enum, rendered as upper-case strings on the wire.
data PendingTaskPriority
  = PendingTaskImmediate
  | PendingTaskUrgent
  | PendingTaskHigh
  | PendingTaskNormal
  | PendingTaskLow
  deriving stock (Eq, Show)

instance FromJSON PendingTaskPriority where
  parseJSON = withText "PendingTaskPriority" $ \case
    "IMMEDIATE" -> pure PendingTaskImmediate
    "URGENT" -> pure PendingTaskUrgent
    "HIGH" -> pure PendingTaskHigh
    "NORMAL" -> pure PendingTaskNormal
    "LOW" -> pure PendingTaskLow
    other -> fail ("Invalid pending task priority: " <> T.unpack other)

instance ToJSON PendingTaskPriority where
  toJSON PendingTaskImmediate = String "IMMEDIATE"
  toJSON PendingTaskUrgent = String "URGENT"
  toJSON PendingTaskHigh = String "HIGH"
  toJSON PendingTaskNormal = String "NORMAL"
  toJSON PendingTaskLow = String "LOW"

pendingTaskInsertOrderLens :: Lens' PendingTask Int
pendingTaskInsertOrderLens = lens pendingTaskInsertOrder (\x y -> x {pendingTaskInsertOrder = y})

pendingTaskPriorityLens :: Lens' PendingTask PendingTaskPriority
pendingTaskPriorityLens = lens pendingTaskPriority (\x y -> x {pendingTaskPriority = y})

pendingTaskSourceLens :: Lens' PendingTask Text
pendingTaskSourceLens = lens pendingTaskSource (\x y -> x {pendingTaskSource = y})

pendingTaskExecutingLens :: Lens' PendingTask Bool
pendingTaskExecutingLens = lens pendingTaskExecuting (\x y -> x {pendingTaskExecuting = y})

pendingTaskTimeInQueueMillisLens :: Lens' PendingTask Int
pendingTaskTimeInQueueMillisLens = lens pendingTaskTimeInQueueMillis (\x y -> x {pendingTaskTimeInQueueMillis = y})

pendingTaskTimeInQueueLens :: Lens' PendingTask Text
pendingTaskTimeInQueueLens = lens pendingTaskTimeInQueue (\x y -> x {pendingTaskTimeInQueue = y})

pendingTaskOtherLens :: Lens' PendingTask Value
pendingTaskOtherLens = lens pendingTaskOther (\x y -> x {pendingTaskOther = y})

instance FromJSON PendingTask where
  parseJSON = withObject "PendingTask" $ \o ->
    PendingTask
      <$> o .:? "insert_order" .!= 0
      <*> o .:? "priority" .!= PendingTaskNormal
      <*> o .:? "source" .!= ""
      <*> o .:? "executing" .!= False
      <*> o .:? "time_in_queue_millis" .!= 0
      <*> o .:? "time_in_queue" .!= ""
      <*> pure (Object o)

instance ToJSON PendingTask where
  toJSON pt =
    case pendingTaskOther pt of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "insert_order" .= pendingTaskInsertOrder pt,
          "priority" .= pendingTaskPriority pt,
          "source" .= pendingTaskSource pt,
          "executing" .= pendingTaskExecuting pt,
          "time_in_queue_millis" .= pendingTaskTimeInQueueMillis pt,
          "time_in_queue" .= pendingTaskTimeInQueue pt
        ]

mergeIgnoringNulls :: [(Key, Value)] -> KM.KeyMap Value -> KM.KeyMap Value
mergeIgnoringNulls kvs o = KM.union (KM.fromList (filter notNull kvs)) o
  where
    notNull (_, Null) = False
    notNull _ = True
