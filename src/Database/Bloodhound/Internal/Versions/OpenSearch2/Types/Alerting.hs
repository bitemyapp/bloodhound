{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.Alerting
  ( -- * Identifiers
    MonitorId (..),

    -- * Discriminators
    AlertType (..),
    alertTypeText,
    MonitorType (..),
    monitorTypeText,

    -- * Schedule
    Schedule (..),
    SchedulePeriod (..),
    ScheduleCron (..),

    -- * Inputs, triggers, actions
    MonitorInput (..),
    Trigger (..),
    Action (..),
    MessageTemplate (..),
    Throttle (..),
    AlertingShards (..),

    -- * Monitor and response wrappers
    Monitor (..),
    MonitorResponse (..),
    DeleteMonitorResponse (..),

    -- * Internal helpers (re-exported for the test suite)
    alertingTriggerWrapperKeys,
  )
where

import Data.Aeson
import qualified Data.Aeson.Key as K (fromText)
import qualified Data.Aeson.KeyMap as KM
import Data.Int (Int64)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The Alerting plugin (see
-- <https://docs.opensearch.org/latest/observing-your-data/alerting/api/>)
-- runs scheduled monitors over cluster data and dispatches actions
-- (notifications) to destinations when trigger conditions fire. This
-- module covers the monitor lifecycle endpoints
-- (@POST \/\/_plugins\/_alerting\/monitors@ etc.) for OpenSearch 3.x.
--
-- The wire shape of a 'Monitor' is a discriminated object: the
-- @monitor_type@ field selects one of several execution models
-- (query-level, bucket-level, document-level, cluster-metrics, remote),
-- and the @inputs@ and @triggers@ arrays carry per-kind payloads whose
-- exact shape varies widely. Following the pragmatic precedent set by
-- the ML Commons @predict@ endpoint, this module types the /shell/ —
-- the stable fields common to every monitor (name, enabled, schedule,
-- trigger names\/severities, action destination ids) — and models the
-- per-kind payloads as opaque aeson 'Value's. This keeps the public
-- surface small and stable while letting callers construct and inspect
-- any monitor kind, including ones the docs page does not enumerate.
-- Unknown top-level keys are preserved verbatim in 'monitorOther' so
-- future plugin additions and the @ui_metadata@\/@metadata@ fields
-- round-trip cleanly.
--
-- The three response wrappers are modelled distinctly because they are
-- distinct on the wire:
--
-- * 'MonitorResponse' wraps the create\/update response
--   (@{_id,_version,_seq_no,_primary_term, monitor:{...}}@).
-- * A bare 'Monitor' is the get-monitor response body (the @monitor@
--   field is unwrapped by the 'FromJSON' instance of the endpoint
--   wrapper — see 'getMonitor').
-- * 'DeleteMonitorResponse' mirrors the standard Elasticsearch
--   delete-document response. It deliberately deviates from the bead's
--   @m 'Acknowledged'@ acceptance (the endpoint returns @_shards@, not
--   @acknowledged@ — see the Haddock on 'DeleteMonitorResponse' and the
--   changelog entry for bloodhound-04f.6.7.4).
--
-- Doc-level monitors were introduced in OpenSearch 2.0, so OS 1.x
-- callers must not construct 'MonitorTypeDocLevel'; the type still
-- carries the constructor because the wire grammar is identical.

-- | The server-assigned identifier of a monitor. Wraps 'Text' so it
-- round-trips as a bare JSON string but stays distinct from
-- 'Database.Bloodhound.Common.Types.IndexName' and friends at the type
-- level.
newtype MonitorId = MonitorId {unMonitorId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | The top-level @type@ field of a monitor document. Documented as the
-- constant @"monitor"@ for non-composite monitors (composite monitors
-- use @"workflow"@ and live behind a separate API not covered here).
-- Unknown values fall through to 'AlertTypeOther' rather than
-- parse-failing, because the field is informational on requests and the
-- server is the authority.
data AlertType
  = AlertTypeMonitor
  | AlertTypeOther Text
  deriving stock (Eq, Show)

-- | Wire string for an 'AlertType'.
alertTypeText :: AlertType -> Text
alertTypeText AlertTypeMonitor = "monitor"
alertTypeText (AlertTypeOther t) = t

instance ToJSON AlertType where
  toJSON = toJSON . alertTypeText

instance FromJSON AlertType where
  parseJSON = withText "AlertType" $ \case
    "monitor" -> pure AlertTypeMonitor
    other -> pure (AlertTypeOther other)

-- | The @monitor_type@ discriminator selecting the monitor's execution
-- model. The three documented on the API page are given dedicated
-- constructors; @cluster_metrics@, @remote@, and any future kind fall
-- through to 'MonitorTypeOther'. 'monitorTypeText' round-trips every
-- constructor.
data MonitorType
  = MonitorTypeQueryLevel
  | MonitorTypeBucketLevel
  | MonitorTypeDocLevel
  | MonitorTypeClusterMetrics
  | MonitorTypeRemote
  | MonitorTypeOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'MonitorType'. Values are the lower-snake forms
-- documented at
-- <https://docs.opensearch.org/latest/observing-your-data/alerting/api/>.
monitorTypeText :: MonitorType -> Text
monitorTypeText = \case
  MonitorTypeQueryLevel -> "query_level_monitor"
  MonitorTypeBucketLevel -> "bucket_level_monitor"
  MonitorTypeDocLevel -> "doc_level_monitor"
  MonitorTypeClusterMetrics -> "cluster_metrics_monitor"
  MonitorTypeRemote -> "remote_monitor"
  MonitorTypeOther t -> t

instance ToJSON MonitorType where
  toJSON = toJSON . monitorTypeText

instance FromJSON MonitorType where
  parseJSON =
    withText "MonitorType" $ \t ->
      pure $
        case t of
          "query_level_monitor" -> MonitorTypeQueryLevel
          "bucket_level_monitor" -> MonitorTypeBucketLevel
          "doc_level_monitor" -> MonitorTypeDocLevel
          "cluster_metrics_monitor" -> MonitorTypeClusterMetrics
          "remote_monitor" -> MonitorTypeRemote
          other -> MonitorTypeOther other

-- | The @schedule@ sub-object. The API documents two variants
-- (@period {interval, unit}@ and @cron {expression, timezone}@); any
-- other shape (e.g. a future schedule kind) is preserved verbatim via
-- 'ScheduleOther' so a decode never drops user data.
data Schedule
  = PeriodSchedule SchedulePeriod
  | CronSchedule ScheduleCron
  | OtherSchedule Value
  deriving stock (Eq, Show)

instance ToJSON Schedule where
  toJSON = \case
    PeriodSchedule p -> object ["period" .= p]
    CronSchedule c -> object ["cron" .= c]
    OtherSchedule v -> v

instance FromJSON Schedule where
  parseJSON = withObject "Schedule" $ \o ->
    (PeriodSchedule <$> o .: "period")
      <|> (CronSchedule <$> o .: "cron")
      <|> pure (OtherSchedule (Object o))

-- | The @period@ schedule variant. @unit@ is an upper-case string such
-- as @"MINUTES"@; the docs only enumerate @MINUTES@ in examples, so the
-- field is typed as 'Text' (not a closed enum) to avoid a library
-- release when OpenSearch advertises another unit.
data SchedulePeriod = SchedulePeriod
  { schedulePeriodInterval :: Int,
    schedulePeriodUnit :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON SchedulePeriod where
  toJSON SchedulePeriod {..} =
    object
      [ "interval" .= schedulePeriodInterval,
        "unit" .= schedulePeriodUnit
      ]

instance FromJSON SchedulePeriod where
  parseJSON = withObject "SchedulePeriod" $ \o ->
    SchedulePeriod
      <$> o .: "interval"
      <*> o .: "unit"

-- | The @cron@ schedule variant. @expression@ is a cron expression,
-- @timezone@ is a Java @ZoneId@ (e.g. @"America/Los_Angeles"@).
data ScheduleCron = ScheduleCron
  { scheduleCronExpression :: Text,
    scheduleCronTimezone :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON ScheduleCron where
  toJSON ScheduleCron {..} =
    omitNulls
      [ "expression" .= scheduleCronExpression,
        "timezone" .= scheduleCronTimezone
      ]

instance FromJSON ScheduleCron where
  parseJSON = withObject "ScheduleCron" $ \o ->
    ScheduleCron
      <$> o .: "expression"
      <*> o .:? "timezone"

-- | A single element of the @inputs@ array. The shape varies by monitor
-- kind (@search@ for query\/bucket-level, @doc_level_input@ for
-- document-level, @clusters@ for cluster-metrics, ...), so the payload
-- is kept as an opaque 'Value' and callers decode it with their own
-- kind-specific parser. This mirrors the ML Commons @predict@ precedent.
newtype MonitorInput = MonitorInput {unMonitorInput :: Value}
  deriving stock (Eq, Show)
  deriving newtype (ToJSON, FromJSON)

-- | A @message_template@ \/ @subject_template@ sub-object. The server
-- injects @"lang": "mustache"@ on responses even when the request omits
-- it; both directions round-trip here.
data MessageTemplate = MessageTemplate
  { messageTemplateSource :: Text,
    messageTemplateLang :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON MessageTemplate where
  toJSON MessageTemplate {..} =
    omitNulls
      [ "source" .= messageTemplateSource,
        "lang" .= messageTemplateLang
      ]

instance FromJSON MessageTemplate where
  parseJSON = withObject "MessageTemplate" $ \o ->
    MessageTemplate
      <$> o .: "source"
      <*> o .:? "lang"

-- | A @throttle@ sub-object (@{value, unit}@). Present on every action
-- response regardless of the @throttle_enabled@ flag.
data Throttle = Throttle
  { throttleValue :: Int,
    throttleUnit :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON Throttle where
  toJSON Throttle {..} =
    object
      [ "value" .= throttleValue,
        "unit" .= throttleUnit
      ]

instance FromJSON Throttle where
  parseJSON = withObject "Throttle" $ \o ->
    Throttle
      <$> o .: "value"
      <*> o .: "unit"

-- | A single action within a trigger. The typed fields are those
-- documented across every action shape; the @action_execution_policy@
-- sub-object (whose @action_execution_scope@ varies between
-- @per_alert@\/@per_action@ and carries @actionable_alerts@ enums) is
-- kept as an opaque 'Value', as is any forward-compat key in
-- 'actionOther'.
data Action = Action
  { actionName :: Text,
    actionDestinationId :: Text,
    actionMessageTemplate :: MessageTemplate,
    actionSubjectTemplate :: Maybe MessageTemplate,
    actionThrottleEnabled :: Maybe Bool,
    actionThrottle :: Maybe Throttle,
    actionExecutionPolicy :: Maybe Value,
    actionOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON Action where
  toJSON a =
    case actionOther a of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "name" .= actionName a,
          "destination_id" .= actionDestinationId a,
          "message_template" .= actionMessageTemplate a,
          "subject_template" .= actionSubjectTemplate a,
          "throttle_enabled" .= actionThrottleEnabled a,
          "throttle" .= actionThrottle a,
          "action_execution_policy" .= actionExecutionPolicy a
        ]

instance FromJSON Action where
  parseJSON = withObject "Action" $ \o -> do
    Action
      <$> o .: "name"
      <*> o .: "destination_id"
      <*> o .: "message_template"
      <*> o .:? "subject_template"
      <*> o .:? "throttle_enabled"
      <*> o .:? "throttle"
      <*> o .:? "action_execution_policy"
      <*> pure (Object o)

-- | The set of wrapper keys the Alerting plugin uses to discriminate
-- non-query-level triggers inside the @triggers@ array. Query-level
-- triggers carry their fields directly on the element; bucket-level and
-- document-level triggers wrap them under exactly one of these keys.
-- Re-exported so the test suite can pin the set.
alertingTriggerWrapperKeys :: [Text]
alertingTriggerWrapperKeys = ["bucket_level_trigger", "document_level_trigger"]

-- | A single trigger. The wire shape differs by monitor kind: query-level
-- triggers put the fields directly on the element, while bucket-level
-- and document-level triggers wrap them under a discriminator key (see
-- 'alertingTriggerWrapperKeys'). The 'FromJSON' instance transparently
-- descends into the wrapper when present, so the typed fields are
-- readable uniformly; the full original element (wrapper and all) is
-- preserved in 'triggerOther' so a round-trip encode is lossless.
--
-- @triggerSeverity@ is a 'Text' rather than an 'Int' because the wire
-- emits a string-encoded integer (e.g. @"1"@); parsing it as a number
-- would silently drop real monitor documents.
--
-- @triggerCondition@ is an opaque 'Value' because the condition body
-- varies by trigger kind (@script {source, lang}@ for query-level;
-- @buckets_path@ + @parent_bucket_path@ + @script@ for bucket-level).
data Trigger = Trigger
  { triggerName :: Text,
    triggerSeverity :: Text,
    triggerCondition :: Value,
    triggerActions :: [Action],
    triggerOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON Trigger where
  toJSON t =
    case triggerOther t of
      Object o
        | (wrapperKey, Object body) : _ <- wrappedBodies o ->
            -- Captured element carried a discriminator wrapper key
            -- (bucket-level / document-level). Re-inject the typed fields
            -- into the wrapper body so caller modifications survive a
            -- round-trip, and keep the wrapper as the sole top-level key
            -- (matching the wire shape).
            Object (KM.insert wrapperKey (Object (mergeIgnoringNulls typed body)) (deleteSeveral [wrapperKey] o))
        | otherwise ->
            -- Query-level trigger: fields live directly on the element.
            -- Overlay the typed fields on the captured object.
            Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "name" .= triggerName t,
          "severity" .= triggerSeverity t,
          "condition" .= triggerCondition t,
          "actions" .= triggerActions t
        ]
      wrappedBodies o =
        [ (wk, v)
          | k <- alertingTriggerWrapperKeys,
            let wk = K.fromText k,
            Just v <- [KM.lookup wk o]
        ]

instance FromJSON Trigger where
  parseJSON = withObject "Trigger" $ \o' -> do
    let body = unwrapTrigger o'
    Trigger
      <$> body .: "name"
      <*> body .: "severity"
      <*> body .: "condition"
      <*> body .:? "actions" .!= []
      <*> pure (Object o')
    where
      unwrapTrigger o =
        case catMaybes (mapMaybeWrapper o) of
          (inner : _) -> inner
          [] -> o
      mapMaybeWrapper o =
        [ KM.lookup (K.fromText k) o >>= (\case Object ob -> Just ob; _ -> Nothing)
          | k <- alertingTriggerWrapperKeys
        ]

-- | The top-level 'Monitor' document. Typed fields cover every key the
-- API documents on requests and responses; 'monitorOther' captures the
-- whole original object so @ui_metadata@, @metadata@, future plugin
-- keys, and any field this type does not yet model round-trip
-- losslessly (mirrors the 'PendingTask' precedent).
data Monitor = Monitor
  { monitorName :: Text,
    monitorType :: Maybe AlertType,
    monitorMonitorType :: Maybe MonitorType,
    monitorEnabled :: Maybe Bool,
    monitorEnabledTime :: Maybe Int64,
    monitorLastUpdateTime :: Maybe Int64,
    monitorSchemaVersion :: Maybe Int,
    monitorSchedule :: Schedule,
    monitorInputs :: [MonitorInput],
    monitorTriggers :: [Trigger],
    monitorUser :: Maybe Value,
    monitorRbacRoles :: Maybe [Text],
    monitorOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON Monitor where
  toJSON m =
    case monitorOther m of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "name" .= monitorName m,
          "type" .= monitorType m,
          "monitor_type" .= monitorMonitorType m,
          "enabled" .= monitorEnabled m,
          "enabled_time" .= monitorEnabledTime m,
          "last_update_time" .= monitorLastUpdateTime m,
          "schema_version" .= monitorSchemaVersion m,
          "schedule" .= monitorSchedule m,
          "inputs" .= monitorInputs m,
          "triggers" .= monitorTriggers m,
          "user" .= monitorUser m,
          "rbac_roles" .= monitorRbacRoles m
        ]

instance FromJSON Monitor where
  parseJSON = withObject "Monitor" $ \o ->
    Monitor
      <$> o .: "name"
      <*> o .:? "type"
      <*> o .:? "monitor_type"
      <*> o .:? "enabled"
      <*> o .:? "enabled_time"
      <*> o .:? "last_update_time"
      <*> o .:? "schema_version"
      <*> o .: "schedule"
      <*> o .:? "inputs" .!= []
      <*> o .:? "triggers" .!= []
      <*> o .:? "user"
      <*> o .:? "rbac_roles"
      <*> pure (Object o)

-- | Response wrapper for @POST@ and @PUT@ on
-- @/_plugins/_alerting/monitors[\/{id}]@. Carries the indexing metadata
-- alongside the persisted monitor document.
data MonitorResponse = MonitorResponse
  { monitorResponseId :: Text,
    monitorResponseVersion :: Int64,
    monitorResponseSeqNo :: Int64,
    monitorResponsePrimaryTerm :: Int64,
    monitorResponseMonitor :: Monitor
  }
  deriving stock (Eq, Show)

instance FromJSON MonitorResponse where
  parseJSON = withObject "MonitorResponse" $ \o ->
    MonitorResponse
      <$> o .: "_id"
      <*> o .: "_version"
      <*> o .: "_seq_no"
      <*> o .: "_primary_term"
      <*> o .: "monitor"

instance ToJSON MonitorResponse where
  toJSON MonitorResponse {..} =
    object
      [ "_id" .= monitorResponseId,
        "_version" .= monitorResponseVersion,
        "_seq_no" .= monitorResponseSeqNo,
        "_primary_term" .= monitorResponsePrimaryTerm,
        "monitor" .= monitorResponseMonitor
      ]

-- | The @_shards@ sub-object of 'DeleteMonitorResponse'. Modelled
-- locally rather than reusing
-- "Database.Bloodhound.Internal.Versions.Common.Types.Nodes".'ShardsResult'
-- because that type wraps the outer @{"_shards": {...}}@ envelope (one
-- level too high for inline use here), and keeping the local shape
-- avoids widening the export surface of the Common types for this
-- single-purpose borrow.
data AlertingShards = AlertingShards
  { alertingShardsTotal :: Int,
    alertingShardsSuccessful :: Int,
    alertingShardsSkipped :: Int,
    alertingShardsFailed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON AlertingShards where
  parseJSON = withObject "AlertingShards" $ \o ->
    AlertingShards
      <$> o .:? "total" .!= 0
      <*> o .:? "successful" .!= 0
      <*> o .:? "skipped" .!= 0
      <*> o .:? "failed" .!= 0

instance ToJSON AlertingShards where
  toJSON AlertingShards {..} =
    object
      [ "total" .= alertingShardsTotal,
        "successful" .= alertingShardsSuccessful,
        "skipped" .= alertingShardsSkipped,
        "failed" .= alertingShardsFailed
      ]

-- | Response shape for @DELETE /_plugins/_alerting/monitors/{id}@.
--
-- Deviates from the bead's @m 'Acknowledged'@ acceptance: the
-- OpenSearch alerting delete endpoint returns the standard
-- Elasticsearch delete-document response — bare, no monitor echo, no
-- @acknowledged@ key, with a @_shards@ report. Typing it as
-- 'Acknowledged' would raise 'EsProtocolException' at runtime because
-- the body lacks the @acknowledged@ key. Modelled here verbatim. (Same
-- deviation pattern as bloodhound-04f.3.13 rethrottle, where the bead's
-- stated @Acknowledged@ return was wrong and a typed response was
-- shipped instead — see the Haddock on @rethrottleReindex@.)
data DeleteMonitorResponse = DeleteMonitorResponse
  { deleteMonitorResponseIndex :: Text,
    deleteMonitorResponseId :: Text,
    deleteMonitorResponseVersion :: Int64,
    deleteMonitorResponseResult :: Text,
    deleteMonitorResponseForcedRefresh :: Bool,
    deleteMonitorResponseShards :: AlertingShards,
    deleteMonitorResponseSeqNo :: Int64,
    deleteMonitorResponsePrimaryTerm :: Int64
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteMonitorResponse where
  parseJSON = withObject "DeleteMonitorResponse" $ \o ->
    DeleteMonitorResponse
      <$> o .: "_index"
      <*> o .: "_id"
      <*> o .: "_version"
      <*> o .: "result"
      <*> o .:? "forced_refresh" .!= False
      <*> o .: "_shards"
      <*> o .: "_seq_no"
      <*> o .: "_primary_term"

instance ToJSON DeleteMonitorResponse where
  toJSON DeleteMonitorResponse {..} =
    object
      [ "_index" .= deleteMonitorResponseIndex,
        "_id" .= deleteMonitorResponseId,
        "_version" .= deleteMonitorResponseVersion,
        "result" .= deleteMonitorResponseResult,
        "forced_refresh" .= deleteMonitorResponseForcedRefresh,
        "_shards" .= deleteMonitorResponseShards,
        "_seq_no" .= deleteMonitorResponseSeqNo,
        "_primary_term" .= deleteMonitorResponsePrimaryTerm
      ]

-- | Overlay the typed key-value pairs on top of a captured object,
-- dropping typed pairs whose value is @null@ (so optional fields left
-- 'Nothing' do not clobber a non-null value captured from the wire).
-- Mirrors the helper in
-- "Database.Bloodhound.Internal.Versions.Common.Types.PendingTask".
mergeIgnoringNulls :: [(Key, Value)] -> KM.KeyMap Value -> KM.KeyMap Value
mergeIgnoringNulls kvs o = KM.union (KM.fromList (filter notNull kvs)) o
  where
    notNull (_, Null) = False
    notNull _ = True
