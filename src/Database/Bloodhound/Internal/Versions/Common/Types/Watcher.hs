{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Watcher
-- Description : Types for the Elasticsearch X-Pack Watcher API
--
-- Defines the request and response shapes for the ES Watcher API:
--
-- * @PUT /_watcher/watch/{id}@ — 'WatchBody' request, 'Acknowledged' on success.
-- * @GET /_watcher/watch/{id}@ — 'Watch' response.
-- * @DELETE /_watcher/watch/{id}@ — 'Acknowledged'.
-- * @POST /_watcher/watch/{id}/_execute@ — 'ExecuteWatchResponse'; an optional
--   'ExecuteWatchRequest' body runs an inline watch instead of the stored one.
-- * @PUT /_watcher/watch/{id}/_ack@ — 'AckWatchResponse'.
-- * @PUT /_watcher/watch/{id}/_activate@ — 'WatchStateResponse'.
-- * @PUT /_watcher/watch/{id}/_deactivate@ — 'WatchStateResponse'.
-- * @GET /_watcher/_stats[/{metric}]@ — 'WatcherStatsResponse'.
-- * @GET /_watcher/settings@ — 'WatcherSettings'.
-- * @PUT /_watcher/settings@ — 'WatcherSettings' body, 'Acknowledged' on success.
-- * @POST /_watcher/_start@ — 'Acknowledged'.
-- * @POST /_watcher/_stop@ — 'Acknowledged'.
--
-- Watcher is an X-Pack feature (Platinum or Enterprise licence, available on
-- Elasticsearch 2.1+). It ships on ES 7.x, 8.x and 9.x with the same REST
-- surface — the types therefore live in the Common layer alongside SLM\/ILM,
-- even though OpenSearch does not implement Watcher (calls against an
-- OpenSearch cluster will fail at runtime). The watch DSL itself
-- (trigger\/input\/condition\/transform\/actions) is large and fast-moving, so
-- per the project's MlAnomalyJob \/ Enrich precedent those sub-objects are
-- carried as opaque 'Value's while the envelope and the small status\/state
-- enums are typed.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/watcher-api.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Watcher
  ( -- * Identifiers
    WatchId (..),

    -- * Watch CRUD
    WatchBody (..),
    Watch (..),
    WatchStatus (..),
    WatchState (..),
    watchStateText,
    parseWatchState,

    -- * Execute watch
    ExecuteWatchRequest (..),
    ExecuteWatchResponse (..),
    ExecuteWatchOptions (..),
    defaultExecuteWatchOptions,
    executeWatchOptionsParams,

    -- * Acknowledge / activate / deactivate
    AckWatchResponse (..),
    WatchStateResponse (..),
    AckState (..),
    ackStateText,
    parseAckState,
    WatchExecutionState (..),
    watchExecutionStateText,
    parseWatchExecutionState,

    -- * Cluster stats
    WatcherStatsResponse (..),
    WatcherStatsSummary (..),
    WatcherStatsMetric (..),
    watcherStatsMetricPath,

    -- * Settings
    WatcherSettings (..),

    -- * Optics
    watchIdLens,
    watchFoundLens,
    watchVersionLens,
    watchSeqNoLens,
    watchPrimaryTermLens,
    watchBodyLens,
    watchStatusLens,
    wsStateLens,
    wsVersionLens,
    wsActionsLens,
    wsExtrasLens,
    watchBodyContentLens,
    ewrIdLens,
    ewrWatchRecordLens,
    ewrExtrasLens,
    ewoDebugLens,
    ewoRecordExecutionLens,
    awrAckStateLens,
    awrWatchStatusLens,
    awrExtrasLens,
    wsrAckStateLens,
    wsrStateLens,
    wsrVersionLens,
    wsrExtrasLens,
    watcherStatsNodesLens,
    watcherStatsClusterNameLens,
    watcherStatsStatsLens,
    watcherStatsExtrasLens,
    wssWatchCountLens,
    wssExecutionStateLens,
    wssThreadPoolLens,
    wssPendingWatchesLens,
    wssExtrasLens,
    watcherSettingsPersistentLens,
    watcherSettingsTransientLens,
    watcherSettingsDefaultsLens,
    watcherSettingsExtrasLens,
  )
where

import Data.Aeson
import Data.Aeson.Key (fromText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens, omitNulls)

-- | Identifies a watch in the @\/_watcher\/watch\/{id}@ URL path. Wraps
-- 'Text' so it round-trips through JSON as a bare string but is distinct at
-- the Haskell type level from 'Database.Bloodhound.Internal.Versions.Common.Types.SLM.SLMPolicyId'
-- and other id newtypes.
newtype WatchId = WatchId {unWatchId :: Text}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Request body of @PUT /_watcher/watch/{id}@ and the optional inline body
-- of @POST /_watcher/watch/{id}/_execute@. The watch DSL
-- (trigger\/input\/condition\/transform\/actions\/metadata) is large and
-- version-evolving, so per the MlAnomalyJob\/Enrich precedent the body is
-- carried as an opaque 'Value' that 'ToJSON' emits verbatim; a typed watch
-- schema is tracked as a follow-up (the same treatment SLM gives
-- 'Database.Bloodhound.Internal.Versions.Common.Types.SLM.SLMPolicy').
newtype WatchBody = WatchBody {unWatchBody :: Value}
  deriving stock (Eq, Show)

instance ToJSON WatchBody where
  toJSON (WatchBody body) = body

instance FromJSON WatchBody where
  -- Watch bodies are JSON objects. Reject non-objects so trivially
  -- malformed input decodes to 'Nothing' (mirrors SLMPolicy's guard).
  parseJSON = withObject "WatchBody" (pure . WatchBody . Object)

-- | The high-level state of a stored watch, as reported by the @status.state@
-- field of a 'Watch'. The enum has been stable since Watcher shipped in
-- ES 2.1.
data WatchState
  = WatchStateActive
  | WatchStateInactive
  | WatchStateAcknowledged
  | WatchStateExecutionFailed
  | WatchStateCustom Text
  deriving stock (Eq, Show)

watchStateText :: WatchState -> Text
watchStateText WatchStateActive = "active"
watchStateText WatchStateInactive = "inactive"
watchStateText WatchStateAcknowledged = "acknowledged"
watchStateText WatchStateExecutionFailed = "execution_failed"
watchStateText (WatchStateCustom t) = t

parseWatchState :: Text -> WatchState
parseWatchState "active" = WatchStateActive
parseWatchState "inactive" = WatchStateInactive
parseWatchState "acknowledged" = WatchStateAcknowledged
parseWatchState "execution_failed" = WatchStateExecutionFailed
parseWatchState other = WatchStateCustom other

instance ToJSON WatchState where
  toJSON = String . watchStateText

instance FromJSON WatchState where
  parseJSON = withText "WatchState" (pure . parseWatchState)

-- | The @status@ sub-object of a 'Watch' response: the operationally
-- interesting bits (version, state) are typed; the per-action execution
-- state (@status.actions@) is carried as an opaque 'KeyMap' since action
-- names are caller-defined, and any other field ES adds (@last_checked@,
-- @last_met_condition@, @last_execution_time@, ...) lands in the
-- 'wsExtras' catch-all so the decoder is forward-compatible.
data WatchStatus = WatchStatus
  { wsVersion :: Maybe Int,
    wsState :: Maybe WatchState,
    -- | @status.actions@ — per-action execution state keyed by action
    -- name. Opaque because action names and their per-action status
    -- payloads are caller-defined.
    wsActions :: Maybe (KeyMap Value),
    -- | Forward-compat catch-all for every other @status.*@ sibling.
    wsExtras :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON WatchStatus where
  parseJSON = withObject "WatchStatus" $ \o -> do
    wsVersion <- o .:? "version"
    wsState <- o .:? "state"
    wsActions <- o .:? "actions"
    let wsExtras = stripKeys ["version", "state", "actions"] o
    pure WatchStatus {..}

instance ToJSON WatchStatus where
  toJSON WatchStatus {..} =
    mergeExtras
      wsExtras
      ( omitNulls $
          catMaybes
            [ ("version",) . toJSON <$> wsVersion,
              ("state",) . toJSON <$> wsState,
              ("actions",) . toJSON <$> wsActions
            ]
      )

-- | Response of @GET /_watcher/watch/{id}@. The top-level fields are typed
-- (@_id@, @_version@, @_seq_no@, @_primary_term@, @found@); the @watch@
-- sub-object (the full DSL) and any other ES-added sibling are carried as
-- opaque 'Value' / 'KeyMap Value' catch-alls.
data Watch = Watch
  { watchId :: WatchId,
    watchFound :: Maybe Bool,
    watchVersion :: Maybe Int,
    watchSeqNo :: Maybe Int,
    watchPrimaryTerm :: Maybe Int,
    -- | @watch@ — the full watch DSL (trigger\/input\/condition\/transform\/
    -- actions\/metadata). Opaque 'Value'.
    watchBody :: Maybe Value,
    -- | @status@ — typed execution status. 'Nothing' if ES omits the
    -- sub-object (e.g. on a freshly-PUT watch whose status has not yet
    -- been computed).
    watchStatus :: Maybe WatchStatus
  }
  deriving stock (Eq, Show)

instance FromJSON Watch where
  parseJSON = withObject "Watch" $ \o -> do
    rawId <- o .:? "_id"
    watchFound <- o .:? "found"
    watchVersion <- o .:? "_version"
    watchSeqNo <- o .:? "_seq_no"
    watchPrimaryTerm <- o .:? "_primary_term"
    watchBody <- o .:? "watch"
    watchStatus <- o .:? "status"
    let watchId = maybe (WatchId "") WatchId rawId
    pure Watch {..}

instance ToJSON Watch where
  toJSON Watch {..} =
    omitNulls $
      catMaybes
        [ Just ("_id" .= watchId),
          ("found",) . toJSON <$> watchFound,
          ("_version",) . toJSON <$> watchVersion,
          ("_seq_no",) . toJSON <$> watchSeqNo,
          ("_primary_term",) . toJSON <$> watchPrimaryTerm,
          ("watch",) . toJSON <$> watchBody,
          ("status",) . toJSON <$> watchStatus
        ]

-- | Request body of @POST /_watcher/watch/{id}/_execute@. When supplied,
-- the watch is run inline (the stored watch with the same id is ignored);
-- when omitted, the stored watch is executed. Carried as an opaque
-- 'Value' for the same reason as 'WatchBody'.
newtype ExecuteWatchRequest = ExecuteWatchRequest {unExecuteWatchRequest :: Value}
  deriving stock (Eq, Show)

instance ToJSON ExecuteWatchRequest where
  toJSON (ExecuteWatchRequest body) = body

instance FromJSON ExecuteWatchRequest where
  parseJSON = withObject "ExecuteWatchRequest" (pure . ExecuteWatchRequest . Object)

-- | Response of @POST /_watcher/watch/{id}/_execute@. The @_id@ is typed
-- (stamped from the watch id); @watch_record@ (the full execution trace —
-- input_event, metadata, actions, state transitions) is opaque because it
-- is large and varies by watch configuration; any other sibling lands in
-- the 'ewrExtras' catch-all.
data ExecuteWatchResponse = ExecuteWatchResponse
  { ewrId :: WatchId,
    ewrWatchRecord :: Maybe Value,
    ewrExtras :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON ExecuteWatchResponse where
  parseJSON = withObject "ExecuteWatchResponse" $ \o -> do
    rawId <- o .:? "_id"
    ewrWatchRecord <- o .:? "watch_record"
    let knownKeys = ["_id", "watch_record"]
        ewrExtras = stripKeys knownKeys o
        ewrId = maybe (WatchId "") WatchId rawId
    pure ExecuteWatchResponse {..}

instance ToJSON ExecuteWatchResponse where
  toJSON ExecuteWatchResponse {..} =
    mergeExtras
      ewrExtras
      ( omitNulls $
          catMaybes
            [ Just ("_id" .= ewrId),
              ("watch_record",) . toJSON <$> ewrWatchRecord
            ]
      )

-- | URI parameters accepted by @POST /_watcher/watch/{id}/_execute@. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/watcher-api-execute-watch.html>.
data ExecuteWatchOptions = ExecuteWatchOptions
  { -- | @debug@ — when @True@, the response includes the @watch_record@
    -- with extra debug information about each action's execution.
    ewoDebug :: Maybe Bool,
    -- | @record_execution@ — when @False@, the execution bypasses the
    -- usual watch-record persistence (the @.watches@ index is not
    -- updated). Defaults to @True@ on the server when omitted.
    ewoRecordExecution :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'ExecuteWatchOptions' with both parameters @Nothing@ — reproduces the
-- parameterless 'executeWatch' behaviour.
defaultExecuteWatchOptions :: ExecuteWatchOptions
defaultExecuteWatchOptions =
  ExecuteWatchOptions
    { ewoDebug = Nothing,
      ewoRecordExecution = Nothing
    }

-- | Render an 'ExecuteWatchOptions' as a @(key, value)@ list for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'. 'Nothing'
-- fields are omitted.
executeWatchOptionsParams :: ExecuteWatchOptions -> [(Text, Maybe Text)]
executeWatchOptionsParams ExecuteWatchOptions {..} =
  catMaybes
    [ ("debug",) . Just . boolText <$> ewoDebug,
      ("record_execution",) . Just . boolText <$> ewoRecordExecution
    ]
  where
    boolText True = "true"
    boolText False = "false"

-- | The acknowledge state of a watch, reported as @ack_state@ by the
-- ack\/activate\/deactivate endpoints. @acks_needed@ means the watch still
-- requires acknowledgement; @acks_required@ means the watch's @ack_action@
-- has not yet been satisfied. An unknown value round-trips through
-- 'AckStateCustom'.
data AckState
  = AckStateAcksNeeded
  | AckStateAcksRequired
  | AckStateCustom Text
  deriving stock (Eq, Show)

ackStateText :: AckState -> Text
ackStateText AckStateAcksNeeded = "acks_needed"
ackStateText AckStateAcksRequired = "acks_required"
ackStateText (AckStateCustom t) = t

parseAckState :: Text -> AckState
parseAckState "acks_needed" = AckStateAcksNeeded
parseAckState "acks_required" = AckStateAcksRequired
parseAckState other = AckStateCustom other

instance ToJSON AckState where
  toJSON = String . ackStateText

instance FromJSON AckState where
  parseJSON = withText "AckState" (pure . parseAckState)

-- | The execution state reported by activate\/deactivate (and nested inside
-- the ack response's @ack_watch_status@). @active@\/@inactive@ are the two
-- values the activate\/deactivate endpoints can produce directly; the
-- remaining constructors cover the broader @status.state@ enum Watcher
-- reports elsewhere, so the same type is reused for 'WatchStatus'.
data WatchExecutionState
  = WatchExecutionStateActive
  | WatchExecutionStateInactive
  | WatchExecutionStateAcknowledged
  | WatchExecutionStateFailed
  | WatchExecutionStateExecutionNotRun
  | WatchExecutionStateThrottled
  | WatchExecutionStateExecuted
  | WatchExecutionStateCustom Text
  deriving stock (Eq, Show)

watchExecutionStateText :: WatchExecutionState -> Text
watchExecutionStateText WatchExecutionStateActive = "active"
watchExecutionStateText WatchExecutionStateInactive = "inactive"
watchExecutionStateText WatchExecutionStateAcknowledged = "acknowledged"
watchExecutionStateText WatchExecutionStateFailed = "failed"
watchExecutionStateText WatchExecutionStateExecutionNotRun = "execution_not_run"
watchExecutionStateText WatchExecutionStateThrottled = "throttled"
watchExecutionStateText WatchExecutionStateExecuted = "executed"
watchExecutionStateText (WatchExecutionStateCustom t) = t

parseWatchExecutionState :: Text -> WatchExecutionState
parseWatchExecutionState "active" = WatchExecutionStateActive
parseWatchExecutionState "inactive" = WatchExecutionStateInactive
parseWatchExecutionState "acknowledged" = WatchExecutionStateAcknowledged
parseWatchExecutionState "failed" = WatchExecutionStateFailed
parseWatchExecutionState "execution_not_run" = WatchExecutionStateExecutionNotRun
parseWatchExecutionState "throttled" = WatchExecutionStateThrottled
parseWatchExecutionState "executed" = WatchExecutionStateExecuted
parseWatchExecutionState other = WatchExecutionStateCustom other

instance ToJSON WatchExecutionState where
  toJSON = String . watchExecutionStateText

instance FromJSON WatchExecutionState where
  parseJSON = withText "WatchExecutionState" (pure . parseWatchExecutionState)

-- | Response of @PUT /_watcher/watch/{id}/_ack@. ES replies with a
-- top-level @ack_state@ plus a nested @ack_watch_status@ carrying the
-- watch's current @ack_state@\/@state@\/@version@.
data AckWatchResponse = AckWatchResponse
  { awrAckState :: Maybe AckState,
    awrWatchStatus :: Maybe WatchStateResponse,
    awrExtras :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON AckWatchResponse where
  parseJSON = withObject "AckWatchResponse" $ \o -> do
    awrAckState <- o .:? "ack_state"
    awrWatchStatus <- o .:? "ack_watch_status"
    let awrExtras = stripKeys ["ack_state", "ack_watch_status"] o
    pure AckWatchResponse {..}

instance ToJSON AckWatchResponse where
  toJSON AckWatchResponse {..} =
    mergeExtras
      awrExtras
      ( omitNulls $
          catMaybes
            [ ("ack_state",) . toJSON <$> awrAckState,
              ("ack_watch_status",) . toJSON <$> awrWatchStatus
            ]
      )

-- | Response of @PUT /_watcher/watch/{id}/_activate@ and
-- @PUT /_watcher/watch/{id}/_deactivate@, and the nested
-- @ack_watch_status@ shape inside an 'AckWatchResponse'. ES replies with
-- @ack_state@, @state@ and @version@ (all optional across versions).
data WatchStateResponse = WatchStateResponse
  { wsrAckState :: Maybe AckState,
    wsrState :: Maybe WatchExecutionState,
    wsrVersion :: Maybe Int,
    wsrExtras :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON WatchStateResponse where
  parseJSON = withObject "WatchStateResponse" $ \o -> do
    wsrAckState <- o .:? "ack_state"
    wsrState <- o .:? "state"
    wsrVersion <- o .:? "version"
    let wsrExtras = stripKeys ["ack_state", "state", "version"] o
    pure WatchStateResponse {..}

instance ToJSON WatchStateResponse where
  toJSON WatchStateResponse {..} =
    mergeExtras
      wsrExtras
      ( omitNulls $
          catMaybes
            [ ("ack_state",) . toJSON <$> wsrAckState,
              ("state",) . toJSON <$> wsrState,
              ("version",) . toJSON <$> wsrVersion
            ]
      )

-- | Metric path segment for @GET /_watcher/_stats/{metric}@. @Nothing@ (or
-- 'WatcherStatsMetricAll') requests every metric; the other constructors
-- narrow the response. Unknown values round-trip through
-- 'WatcherStatsMetricCustom'.
data WatcherStatsMetric
  = WatcherStatsMetricAll
  | WatcherStatsMetricQueuedWatches
  | WatcherStatsMetricPendingWatches
  | WatcherStatsMetricExecutionThreadPool
  | WatcherStatsMetricCustom Text
  deriving stock (Eq, Show)

-- | Render a 'WatcherStatsMetric' as the single path segment ES expects
-- (or the empty string for 'WatcherStatsMetricAll', so the caller can
-- unconditionally append it).
watcherStatsMetricPath :: WatcherStatsMetric -> Text
watcherStatsMetricPath WatcherStatsMetricAll = "_all"
watcherStatsMetricPath WatcherStatsMetricQueuedWatches = "queued_watches"
watcherStatsMetricPath WatcherStatsMetricPendingWatches = "pending_watches"
watcherStatsMetricPath WatcherStatsMetricExecutionThreadPool = "execution_thread_pool"
watcherStatsMetricPath (WatcherStatsMetricCustom t) = t

-- | The per-cluster summary nested under @stats@ in a
-- 'WatcherStatsResponse'. Operationally interesting counters (@watch_count@,
-- @pending_watches@, @execution_state@) are typed; @thread_pool@ and any
-- other sibling are opaque.
data WatcherStatsSummary = WatcherStatsSummary
  { wssWatchCount :: Maybe Int,
    wssExecutionState :: Maybe Text,
    -- | @thread_pool@ — opaque 'Value' (thread-pool queue\/rejected
    -- counters; shape varies across ES versions).
    wssThreadPool :: Maybe Value,
    wssPendingWatches :: Maybe Int,
    wssExtras :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON WatcherStatsSummary where
  parseJSON = withObject "WatcherStatsSummary" $ \o -> do
    wssWatchCount <- o .:? "watch_count"
    wssExecutionState <- o .:? "execution_state"
    wssThreadPool <- o .:? "thread_pool"
    wssPendingWatches <- o .:? "pending_watches"
    let wssExtras = stripKeys ["watch_count", "execution_state", "thread_pool", "pending_watches"] o
    pure WatcherStatsSummary {..}

instance ToJSON WatcherStatsSummary where
  toJSON WatcherStatsSummary {..} =
    mergeExtras
      wssExtras
      ( omitNulls $
          catMaybes
            [ ("watch_count",) . toJSON <$> wssWatchCount,
              ("execution_state",) . toJSON <$> wssExecutionState,
              ("thread_pool",) . toJSON <$> wssThreadPool,
              ("pending_watches",) . toJSON <$> wssPendingWatches
            ]
      )

-- | Response of @GET /_watcher/_stats[/{metric}]@. The @_nodes@ summary,
-- @cluster_name@ and the @stats@ summary are typed at the top level;
-- anything else ES adds lands in 'watcherStatsExtras'.
data WatcherStatsResponse = WatcherStatsResponse
  { watcherStatsNodes :: Maybe Value,
    watcherStatsClusterName :: Maybe Text,
    watcherStatsStats :: Maybe WatcherStatsSummary,
    watcherStatsExtras :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON WatcherStatsResponse where
  parseJSON = withObject "WatcherStatsResponse" $ \o -> do
    watcherStatsNodes <- o .:? "_nodes"
    watcherStatsClusterName <- o .:? "cluster_name"
    watcherStatsStats <- o .:? "stats"
    let watcherStatsExtras = stripKeys ["_nodes", "cluster_name", "stats"] o
    pure WatcherStatsResponse {..}

instance ToJSON WatcherStatsResponse where
  toJSON WatcherStatsResponse {..} =
    mergeExtras
      watcherStatsExtras
      ( omitNulls $
          catMaybes
            [ ("_nodes",) . toJSON <$> watcherStatsNodes,
              ("cluster_name",) . toJSON <$> watcherStatsClusterName,
              ("stats",) . toJSON <$> watcherStatsStats
            ]
      )

-- | Request body of @PUT /_watcher/settings@ and response body of
-- @GET /_watcher/settings@. ES uses the standard cluster-settings
-- envelope (@persistent@, @transient@, @defaults@), carried here as
-- opaque 'Value's because the @xpack.watcher.*@ settings tree is large
-- and version-evolving; any other sibling lands in
-- 'watcherSettingsExtras'.
data WatcherSettings = WatcherSettings
  { watcherSettingsPersistent :: Maybe Value,
    watcherSettingsTransient :: Maybe Value,
    watcherSettingsDefaults :: Maybe Value,
    watcherSettingsExtras :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON WatcherSettings where
  parseJSON = withObject "WatcherSettings" $ \o -> do
    watcherSettingsPersistent <- o .:? "persistent"
    watcherSettingsTransient <- o .:? "transient"
    watcherSettingsDefaults <- o .:? "defaults"
    let watcherSettingsExtras = stripKeys ["persistent", "transient", "defaults"] o
    pure WatcherSettings {..}

instance ToJSON WatcherSettings where
  toJSON WatcherSettings {..} =
    mergeExtras
      watcherSettingsExtras
      ( omitNulls $
          catMaybes
            [ ("persistent",) . toJSON <$> watcherSettingsPersistent,
              ("transient",) . toJSON <$> watcherSettingsTransient,
              ("defaults",) . toJSON <$> watcherSettingsDefaults
            ]
      )

-- Lenses

watchIdLens :: Lens' Watch WatchId
watchIdLens = lens watchId (\x y -> x {watchId = y})

watchFoundLens :: Lens' Watch (Maybe Bool)
watchFoundLens = lens watchFound (\x y -> x {watchFound = y})

watchVersionLens :: Lens' Watch (Maybe Int)
watchVersionLens = lens watchVersion (\x y -> x {watchVersion = y})

watchSeqNoLens :: Lens' Watch (Maybe Int)
watchSeqNoLens = lens watchSeqNo (\x y -> x {watchSeqNo = y})

watchPrimaryTermLens :: Lens' Watch (Maybe Int)
watchPrimaryTermLens = lens watchPrimaryTerm (\x y -> x {watchPrimaryTerm = y})

watchBodyLens :: Lens' Watch (Maybe Value)
watchBodyLens = lens watchBody (\x y -> x {watchBody = y})

watchStatusLens :: Lens' Watch (Maybe WatchStatus)
watchStatusLens = lens watchStatus (\x y -> x {watchStatus = y})

wsStateLens :: Lens' WatchStatus (Maybe WatchState)
wsStateLens = lens wsState (\x y -> x {wsState = y})

wsVersionLens :: Lens' WatchStatus (Maybe Int)
wsVersionLens = lens wsVersion (\x y -> x {wsVersion = y})

wsActionsLens :: Lens' WatchStatus (Maybe (KeyMap Value))
wsActionsLens = lens wsActions (\x y -> x {wsActions = y})

wsExtrasLens :: Lens' WatchStatus (Maybe (KeyMap Value))
wsExtrasLens = lens wsExtras (\x y -> x {wsExtras = y})

watchBodyContentLens :: Lens' WatchBody Value
watchBodyContentLens = lens unWatchBody (\x y -> x {unWatchBody = y})

ewrIdLens :: Lens' ExecuteWatchResponse WatchId
ewrIdLens = lens ewrId (\x y -> x {ewrId = y})

ewrWatchRecordLens :: Lens' ExecuteWatchResponse (Maybe Value)
ewrWatchRecordLens = lens ewrWatchRecord (\x y -> x {ewrWatchRecord = y})

ewrExtrasLens :: Lens' ExecuteWatchResponse (Maybe (KeyMap Value))
ewrExtrasLens = lens ewrExtras (\x y -> x {ewrExtras = y})

ewoDebugLens :: Lens' ExecuteWatchOptions (Maybe Bool)
ewoDebugLens = lens ewoDebug (\x y -> x {ewoDebug = y})

ewoRecordExecutionLens :: Lens' ExecuteWatchOptions (Maybe Bool)
ewoRecordExecutionLens = lens ewoRecordExecution (\x y -> x {ewoRecordExecution = y})

awrAckStateLens :: Lens' AckWatchResponse (Maybe AckState)
awrAckStateLens = lens awrAckState (\x y -> x {awrAckState = y})

awrWatchStatusLens :: Lens' AckWatchResponse (Maybe WatchStateResponse)
awrWatchStatusLens = lens awrWatchStatus (\x y -> x {awrWatchStatus = y})

awrExtrasLens :: Lens' AckWatchResponse (Maybe (KeyMap Value))
awrExtrasLens = lens awrExtras (\x y -> x {awrExtras = y})

wsrAckStateLens :: Lens' WatchStateResponse (Maybe AckState)
wsrAckStateLens = lens wsrAckState (\x y -> x {wsrAckState = y})

wsrStateLens :: Lens' WatchStateResponse (Maybe WatchExecutionState)
wsrStateLens = lens wsrState (\x y -> x {wsrState = y})

wsrVersionLens :: Lens' WatchStateResponse (Maybe Int)
wsrVersionLens = lens wsrVersion (\x y -> x {wsrVersion = y})

wsrExtrasLens :: Lens' WatchStateResponse (Maybe (KeyMap Value))
wsrExtrasLens = lens wsrExtras (\x y -> x {wsrExtras = y})

watcherStatsNodesLens :: Lens' WatcherStatsResponse (Maybe Value)
watcherStatsNodesLens = lens watcherStatsNodes (\x y -> x {watcherStatsNodes = y})

watcherStatsClusterNameLens :: Lens' WatcherStatsResponse (Maybe Text)
watcherStatsClusterNameLens =
  lens watcherStatsClusterName (\x y -> x {watcherStatsClusterName = y})

watcherStatsStatsLens :: Lens' WatcherStatsResponse (Maybe WatcherStatsSummary)
watcherStatsStatsLens =
  lens watcherStatsStats (\x y -> x {watcherStatsStats = y})

watcherStatsExtrasLens :: Lens' WatcherStatsResponse (Maybe (KeyMap Value))
watcherStatsExtrasLens =
  lens watcherStatsExtras (\x y -> x {watcherStatsExtras = y})

wssWatchCountLens :: Lens' WatcherStatsSummary (Maybe Int)
wssWatchCountLens = lens wssWatchCount (\x y -> x {wssWatchCount = y})

wssExecutionStateLens :: Lens' WatcherStatsSummary (Maybe Text)
wssExecutionStateLens =
  lens wssExecutionState (\x y -> x {wssExecutionState = y})

wssThreadPoolLens :: Lens' WatcherStatsSummary (Maybe Value)
wssThreadPoolLens = lens wssThreadPool (\x y -> x {wssThreadPool = y})

wssPendingWatchesLens :: Lens' WatcherStatsSummary (Maybe Int)
wssPendingWatchesLens =
  lens wssPendingWatches (\x y -> x {wssPendingWatches = y})

wssExtrasLens :: Lens' WatcherStatsSummary (Maybe (KeyMap Value))
wssExtrasLens = lens wssExtras (\x y -> x {wssExtras = y})

watcherSettingsPersistentLens :: Lens' WatcherSettings (Maybe Value)
watcherSettingsPersistentLens =
  lens watcherSettingsPersistent (\x y -> x {watcherSettingsPersistent = y})

watcherSettingsTransientLens :: Lens' WatcherSettings (Maybe Value)
watcherSettingsTransientLens =
  lens watcherSettingsTransient (\x y -> x {watcherSettingsTransient = y})

watcherSettingsDefaultsLens :: Lens' WatcherSettings (Maybe Value)
watcherSettingsDefaultsLens =
  lens watcherSettingsDefaults (\x y -> x {watcherSettingsDefaults = y})

watcherSettingsExtrasLens :: Lens' WatcherSettings (Maybe (KeyMap Value))
watcherSettingsExtrasLens =
  lens watcherSettingsExtras (\x y -> x {watcherSettingsExtras = y})

--------------------------------------------------------------------------------
-- Internal helpers
--------------------------------------------------------------------------------

-- | Drop the supplied top-level keys from a 'KeyMap', returning 'Nothing'
-- when nothing remains. Used to build forward-compatible @extras@
-- catch-alls: every key the typed decoder already consumed is removed, and
-- any unrecognised sibling survives in the returned 'KeyMap'.
stripKeys :: [Text] -> KeyMap Value -> Maybe (KeyMap Value)
stripKeys keys km =
  let stripped = foldr (KM.delete . fromText) km keys
   in if KM.null stripped then Nothing else Just stripped

-- | Merge an @extras@ 'KeyMap' (if any) into a JSON 'Value' produced by
-- 'omitNulls'. The base value is expected to be an 'Object'; non-object
-- bases are returned unchanged (defensive — should not happen for the
-- types in this module).
mergeExtras :: Maybe (KeyMap Value) -> Value -> Value
mergeExtras Nothing base = base
mergeExtras (Just extras) (Object base) =
  Object (KM.union base extras)
mergeExtras _ base = base
