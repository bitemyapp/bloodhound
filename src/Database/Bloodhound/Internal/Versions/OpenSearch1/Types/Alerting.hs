{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.OpenSearch1.Types.Alerting
  ( -- * Identifiers
    MonitorId (..),
    DestinationId (..),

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

    -- * Monitor search (POST /_plugins/_alerting/monitors/_search)
    MonitorsSearchQuery (..),
    defaultMonitorsSearchQuery,
    MonitorHit (..),
    MonitorsTotal (..),
    MonitorsTotalRelation (..),
    monitorsTotalRelationText,
    SearchMonitorsResponse (..),
    searchMonitorsResponseMonitors,

    -- * Execute monitor (POST /_plugins/_alerting/monitors/{id}/_execute)
    ExecuteMonitorRequest (..),
    defaultExecuteMonitorRequest,
    ExecuteMonitorResponse (..),

    -- * Destinations (GET /_plugins/_alerting/destinations)
    DestinationType (..),
    destinationTypeText,
    Destination (..),
    DestinationSortOrder (..),
    destinationSortOrderText,
    DestinationListOptions (..),
    defaultDestinationListOptions,
    destinationListOptionsParams,
    GetDestinationsResponse (..),

    -- * Destination lifecycle (POST/PUT/DELETE /_plugins/_alerting/destinations[/{id}])
    DestinationResponse (..),
    DeleteDestinationResponse (..),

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
import Numeric.Natural (Natural)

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

-- | The server-assigned identifier of an alerting destination. Wraps
-- 'Text' so it round-trips as a bare JSON string but stays distinct
-- from 'MonitorId' and 'Database.Bloodhound.Common.Types.IndexName' at
-- the type level. Used by the update\/delete destination endpoints
-- (@PUT@\/@DELETE /_plugins/_alerting/destinations/{id}@).
newtype DestinationId = DestinationId {unDestinationId :: Text}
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

-- =========================================================================
-- Destinations: GET /_plugins/_alerting/destinations
-- =========================================================================
--
-- The Alerting plugin's destinations API is the legacy notification
-- surface that pre-dates the Notifications plugin (covered separately
-- in "OpenSearchN.Types.Notifications"). A destination is a typed
-- notification target: a Slack incoming webhook, a Chime webhook, a
-- custom webhook, or an email account. Monitors reference destinations
-- by id via the @destination_id@ field on each 'Action'. The
-- @GET /_plugins/_alerting/destinations@ endpoint lists configured
-- destinations; the OpenSearch docs
-- (<https://docs.opensearch.org/latest/observing-your-data/alerting/api/#get-destinations>)
-- document the wire shape.
--
-- The destination record follows the same pragmatic pattern used by
-- 'Monitor' in this module: typed shell for the stable, common fields
-- (@id@, @type@, @name@, @schema_version@, @seq_no@, @primary_term@,
-- @last_update_time@, optional @user@) plus an opaque aeson 'Value' for
-- the per-type sub-object (the @slack@ \/ @chime@ \/ @custom_webhook@
-- \/ @email@ key whose name matches the @type@ discriminator). The
-- shape of that sub-object varies by type and the docs do not fully
-- enumerate every variant, so it is kept opaque; callers decode it
-- with their own type-specific parser. The full original object is
-- captured in 'destinationOther' so unknown top-level keys round-trip
-- losslessly (same approach as 'monitorOther').

-- | The @type@ discriminator of a destination. The five values
-- enumerated by the @DestinationType@ enum in the plugin source are
-- given dedicated constructors; any future value falls through to
-- 'DestinationTypeOther' rather than parse-failing, because the field
-- is informational on requests and the server is the authority.
data DestinationType
  = DestinationTypeSlack
  | DestinationTypeChime
  | DestinationTypeCustomWebhook
  | DestinationTypeEmail
  | DestinationTypeTestAction
  | DestinationTypeOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'DestinationType'.
destinationTypeText :: DestinationType -> Text
destinationTypeText = \case
  DestinationTypeSlack -> "slack"
  DestinationTypeChime -> "chime"
  DestinationTypeCustomWebhook -> "custom_webhook"
  DestinationTypeEmail -> "email"
  DestinationTypeTestAction -> "test_action"
  DestinationTypeOther t -> t

instance ToJSON DestinationType where
  toJSON = toJSON . destinationTypeText

instance FromJSON DestinationType where
  parseJSON = withText "DestinationType" $ \t ->
    pure $
      case t of
        "slack" -> DestinationTypeSlack
        "chime" -> DestinationTypeChime
        "custom_webhook" -> DestinationTypeCustomWebhook
        "email" -> DestinationTypeEmail
        "test_action" -> DestinationTypeTestAction
        other -> DestinationTypeOther other

-- | A single destination record returned by
-- @GET /_plugins/_alerting/destinations@. The typed fields cover every
-- key the API documents on responses; 'destinationBody' carries the
-- per-type sub-object keyed by 'destinationTypeText' (so
-- 'DestinationTypeSlack' implies a @slack@ sub-object,
-- 'DestinationTypeEmail' implies an @email@ sub-object, etc.). The
-- @test_action@ type carries no sub-object; its 'destinationBody' is
-- 'Null' on decode and omitted on encode. 'destinationOther' captures
-- the whole original object so any forward-compat top-level key
-- round-trips losslessly (mirrors the 'monitorOther' precedent).
data Destination = Destination
  { destinationId :: Text,
    destinationType :: DestinationType,
    destinationName :: Text,
    destinationSchemaVersion :: Int,
    destinationSeqNo :: Int64,
    destinationPrimaryTerm :: Int64,
    destinationLastUpdateTime :: Maybe Int64,
    destinationUser :: Maybe Value,
    destinationBody :: Value,
    destinationOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON Destination where
  parseJSON = withObject "Destination" $ \o -> do
    destinationId <- o .: "id"
    destinationType <- o .: "type"
    destinationName <- o .: "name"
    destinationSchemaVersion <- o .:? "schema_version" .!= 0
    destinationSeqNo <- o .:? "seq_no" .!= 0
    destinationPrimaryTerm <- o .:? "primary_term" .!= 0
    destinationLastUpdateTime <- o .:? "last_update_time"
    destinationUser <- o .:? "user"
    let typeKey = K.fromText (destinationTypeText destinationType)
        destinationBody = maybe Null id (KM.lookup typeKey o)
    pure Destination {destinationOther = Object o, ..}

instance ToJSON Destination where
  toJSON d =
    case destinationOther d of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "id" .= destinationId d,
          "type" .= destinationType d,
          "name" .= destinationName d,
          "schema_version" .= destinationSchemaVersion d,
          "seq_no" .= destinationSeqNo d,
          "primary_term" .= destinationPrimaryTerm d,
          "last_update_time" .= destinationLastUpdateTime d,
          "user" .= destinationUser d,
          K.fromText (destinationTypeText (destinationType d)) .= destinationBody d
        ]

-- | Sort direction for @GET /_plugins/_alerting/destinations@. The
-- plugin docs only document @"asc"@ and @"desc"@.
data DestinationSortOrder
  = DestinationSortOrderAsc
  | DestinationSortOrderDesc
  deriving stock (Eq, Show)

-- | Wire string for a 'DestinationSortOrder'.
destinationSortOrderText :: DestinationSortOrder -> Text
destinationSortOrderText = \case
  DestinationSortOrderAsc -> "asc"
  DestinationSortOrderDesc -> "desc"

-- | Query-string parameters accepted by
-- @GET /_plugins/_alerting/destinations@. Every field is optional;
-- 'defaultDestinationListOptions' produces an empty parameter list,
-- reproducing the plain no-arg GET. The server-side defaults when the
-- parameter is omitted are: @size=20@, @start_index=0@,
-- @sortString=destination.name.keyword@, @sortOrder=asc@,
-- @missing=null@, @searchString=""@, @destinationType=ALL@.
data DestinationListOptions = DestinationListOptions
  { destinationListOptionsSize :: Maybe Natural,
    destinationListOptionsStartIndex :: Maybe Natural,
    destinationListOptionsSortString :: Maybe Text,
    destinationListOptionsSortOrder :: Maybe DestinationSortOrder,
    destinationListOptionsMissing :: Maybe Text,
    destinationListOptionsSearchString :: Maybe Text,
    destinationListOptionsDestinationType :: Maybe DestinationType
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the
-- plain @GET /_plugins/_alerting/destinations@ (server defaults apply)
-- when passed to 'getDestinationsWith'.
defaultDestinationListOptions :: DestinationListOptions
defaultDestinationListOptions =
  DestinationListOptions
    { destinationListOptionsSize = Nothing,
      destinationListOptionsStartIndex = Nothing,
      destinationListOptionsSortString = Nothing,
      destinationListOptionsSortOrder = Nothing,
      destinationListOptionsMissing = Nothing,
      destinationListOptionsSearchString = Nothing,
      destinationListOptionsDestinationType = Nothing
    }

-- | Render a 'DestinationListOptions' to the query-string pairs
-- accepted by the GET endpoint. Fields set to 'Nothing' are omitted
-- (not rendered with an empty value). The parameter names are
-- camelCase, matching the alerting plugin's @RestGetDestinationsAction@
-- (note: the Notifications plugin uses snake_case for its sibling
-- parameters — these are distinct plugin surfaces and the casings
-- genuinely differ on the wire).
destinationListOptionsParams :: DestinationListOptions -> [(Text, Maybe Text)]
destinationListOptionsParams DestinationListOptions {..} =
  catMaybes
    [ (("size",) . Just . tshow) <$> destinationListOptionsSize,
      (("start_index",) . Just . tshow) <$> destinationListOptionsStartIndex,
      (("sortString",) . Just) <$> destinationListOptionsSortString,
      (("sortOrder",) . Just . destinationSortOrderText) <$> destinationListOptionsSortOrder,
      (("missing",) . Just) <$> destinationListOptionsMissing,
      (("searchString",) . Just) <$> destinationListOptionsSearchString,
      (("destinationType",) . Just . destinationTypeText) <$> destinationListOptionsDestinationType
    ]

-- | Envelope returned by @GET /_plugins/_alerting/destinations@.
-- @totalDestinations@ is the total hit count matching the query (not
-- the size of @destinations@, which is the current page constrained by
-- the @size@ \/ @start_index@ parameters); @destinations@ is the
-- current page of records. The paging metadata is decoded for
-- completeness but discarded by the public 'getDestinations' wrapper,
-- which returns only the @destinations@ list.
data GetDestinationsResponse = GetDestinationsResponse
  { getDestinationsResponseTotalDestinations :: Int,
    getDestinationsResponseDestinations :: [Destination]
  }
  deriving stock (Eq, Show)

instance FromJSON GetDestinationsResponse where
  parseJSON = withObject "GetDestinationsResponse" $ \o -> do
    getDestinationsResponseTotalDestinations <- o .:? "totalDestinations" .!= 0
    getDestinationsResponseDestinations <- o .:? "destinations" .!= []
    pure GetDestinationsResponse {..}

instance ToJSON GetDestinationsResponse where
  toJSON GetDestinationsResponse {..} =
    object
      [ "totalDestinations" .= getDestinationsResponseTotalDestinations,
        "destinations" .= getDestinationsResponseDestinations
      ]

-- =========================================================================
-- Monitor search: POST /_plugins/_alerting/monitors/_search
-- =========================================================================
--
-- The Alerting plugin exposes the monitor store as a regular
-- OpenSearch index (@.opendistro-allocator-config@ \/
-- @.opensearch-scheduled-jobs@, depending on version), so the search
-- endpoint takes the standard OpenSearch query DSL and returns the
-- standard search envelope. The 'MonitorsSearchQuery' body mirrors the
-- 'SARulesQuery' shape (opaque @query@ DSL plus @from@ \/ @size@
-- pagination); the 'SearchMonitorsResponse' envelope mirrors
-- 'SARulesSearchResponse'. Each hit's @_source@ is a bare 'Monitor'
-- (the indexed document source — no @monitor@ wrapper, unlike the
-- create\/update response).

-- | Optional query body for 'searchMonitors'. The @from@ \/ @size@
-- pair is the standard OpenSearch pagination cursor; @query@ is the
-- standard OpenSearch query DSL, kept opaque because its shape varies
-- by use case (term match on @monitor.name@, range on
-- @enabled_time@, ...). Pass 'Nothing' to 'searchMonitors' (or
-- 'defaultMonitorsSearchQuery' to the body renderer) for the plain
-- empty-body @{}@ POST that returns the first page of all monitors.
data MonitorsSearchQuery = MonitorsSearchQuery
  { monitorsSearchQueryFrom :: Maybe Int,
    monitorsSearchQuerySize :: Maybe Int,
    monitorsSearchQueryQuery :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | The empty query: renders to @{}@ on the wire.
defaultMonitorsSearchQuery :: MonitorsSearchQuery
defaultMonitorsSearchQuery = MonitorsSearchQuery Nothing Nothing Nothing

instance ToJSON MonitorsSearchQuery where
  toJSON MonitorsSearchQuery {..} =
    omitNulls
      [ "from" .= monitorsSearchQueryFrom,
        "size" .= monitorsSearchQuerySize,
        "query" .= monitorsSearchQueryQuery
      ]

instance FromJSON MonitorsSearchQuery where
  parseJSON = withObject "MonitorsSearchQuery" $ \o ->
    MonitorsSearchQuery
      <$> o .:? "from"
      <*> o .:? "size"
      <*> o .:? "query"

-- | The @hits.total.relation@ discriminator on a monitor search
-- response. OpenSearch documents @"eq"@ (exact count) and @"ge"@
-- (lower bound, when @track_total_hits@ is false); any future value
-- falls through to 'MonitorsTotalRelationOther' rather than
-- parse-failing.
data MonitorsTotalRelation
  = MonitorsTotalRelationEq
  | MonitorsTotalRelationGe
  | MonitorsTotalRelationOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'MonitorsTotalRelation'.
monitorsTotalRelationText :: MonitorsTotalRelation -> Text
monitorsTotalRelationText = \case
  MonitorsTotalRelationEq -> "eq"
  MonitorsTotalRelationGe -> "ge"
  MonitorsTotalRelationOther t -> t

instance ToJSON MonitorsTotalRelation where
  toJSON = toJSON . monitorsTotalRelationText

instance FromJSON MonitorsTotalRelation where
  parseJSON = withText "MonitorsTotalRelation" $ \t ->
    pure $
      case t of
        "eq" -> MonitorsTotalRelationEq
        "ge" -> MonitorsTotalRelationGe
        other -> MonitorsTotalRelationOther other

-- | The @hits.total@ sub-object on a monitor search response
-- (@{value, relation}@).
data MonitorsTotal = MonitorsTotal
  { monitorsTotalValue :: Int64,
    monitorsTotalRelation :: MonitorsTotalRelation
  }
  deriving stock (Eq, Show)

instance FromJSON MonitorsTotal where
  parseJSON = withObject "MonitorsTotal" $ \o ->
    MonitorsTotal
      <$> o .: "value"
      <*> o .: "relation"

instance ToJSON MonitorsTotal where
  toJSON MonitorsTotal {..} =
    object
      [ "value" .= monitorsTotalValue,
        "relation" .= monitorsTotalRelation
      ]

-- | A single hit in @hits.hits[]@ on a monitor search response. The
-- typed fields mirror the standard search-hit envelope; the @_source@
-- is decoded as a bare 'Monitor' (the indexed document source).
data MonitorHit = MonitorHit
  { monitorHitIndex :: Maybe Text,
    monitorHitId :: Text,
    monitorHitVersion :: Maybe Int64,
    monitorHitSeqNo :: Maybe Int64,
    monitorHitPrimaryTerm :: Maybe Int64,
    monitorHitScore :: Maybe Double,
    monitorHitSource :: Monitor
  }
  deriving stock (Eq, Show)

instance FromJSON MonitorHit where
  parseJSON = withObject "MonitorHit" $ \o ->
    MonitorHit
      <$> o .:? "_index"
      <*> o .: "_id"
      <*> o .:? "_version"
      <*> o .:? "_seq_no"
      <*> o .:? "_primary_term"
      <*> o .:? "_score"
      <*> o .: "_source"

instance ToJSON MonitorHit where
  toJSON MonitorHit {..} =
    omitNulls
      [ "_index" .= monitorHitIndex,
        "_id" .= monitorHitId,
        "_version" .= monitorHitVersion,
        "_seq_no" .= monitorHitSeqNo,
        "_primary_term" .= monitorHitPrimaryTerm,
        "_score" .= monitorHitScore,
        "_source" .= monitorHitSource
      ]

-- | Response envelope for 'searchMonitors'. Decoded verbatim from the
-- standard OpenSearch search-response shape; the paging metadata
-- (@took@, @timed_out@, @_shards@, @hits.total@, @hits.max_score@) is
-- preserved alongside the monitor list so callers can drive pagination
-- and observe shard health. The @_shards@ sub-object reuses the local
-- 'AlertingShards' (the standard @{total,successful,skipped,failed}@
-- shape already modelled for 'DeleteMonitorResponse').
data SearchMonitorsResponse = SearchMonitorsResponse
  { searchMonitorsResponseTook :: Int64,
    searchMonitorsResponseTimedOut :: Bool,
    searchMonitorsResponseShards :: AlertingShards,
    searchMonitorsResponseTotal :: MonitorsTotal,
    searchMonitorsResponseMaxScore :: Maybe Double,
    searchMonitorsResponseHits :: [MonitorHit]
  }
  deriving stock (Eq, Show)

instance FromJSON SearchMonitorsResponse where
  parseJSON = withObject "SearchMonitorsResponse" $ \o -> do
    hits <- o .: "hits"
    SearchMonitorsResponse
      <$> o .: "took"
      <*> o .: "timed_out"
      <*> o .: "_shards"
      <*> hits .: "total"
      <*> hits .:? "max_score"
      <*> hits .:? "hits" .!= []

instance ToJSON SearchMonitorsResponse where
  toJSON SearchMonitorsResponse {..} =
    object
      [ "took" .= searchMonitorsResponseTook,
        "timed_out" .= searchMonitorsResponseTimedOut,
        "_shards" .= searchMonitorsResponseShards,
        "hits"
          .= object
            [ "total" .= searchMonitorsResponseTotal,
              "max_score" .= searchMonitorsResponseMaxScore,
              "hits" .= searchMonitorsResponseHits
            ]
      ]

-- | Project the decoded 'Monitor' list out of a 'SearchMonitorsResponse'
-- (convenience for callers who only want the monitors and not the
-- paging envelope).
searchMonitorsResponseMonitors :: SearchMonitorsResponse -> [Monitor]
searchMonitorsResponseMonitors = map monitorHitSource . searchMonitorsResponseHits

-- =========================================================================
-- Execute monitor: POST /_plugins/_alerting/monitors/{id}/_execute
-- =========================================================================
--
-- The execute endpoint runs a monitor's inputs and triggers immediately
-- (out of schedule) and returns the per-trigger execution result. The
-- response shape varies widely by monitor kind (@trigger_results@ is a
-- map keyed by trigger name whose value differs for query-level,
-- bucket-level, and document-level triggers; @input_results@ carries
-- the search response the monitor ran against). Following the ML
-- Commons @predict@ precedent, the stable shell fields
-- (@monitor_name@, @period_start@, @period_end@, @dry_run@) are typed
-- and the variable result sub-objects are kept as opaque aeson
-- 'Value's so any monitor kind round-trips losslessly.

-- | Optional request body for 'executeMonitor'. @dryrun@ (default
-- 'False' on the server) skips dispatching actions to destinations;
-- @params@ supplies template variables for parametrised monitors. Pass
-- 'Nothing' to 'executeMonitor' (or 'defaultExecuteMonitorRequest' to
-- the body renderer) for the plain empty-body @{}@ POST.
data ExecuteMonitorRequest = ExecuteMonitorRequest
  { executeMonitorRequestDryrun :: Maybe Bool,
    executeMonitorRequestParams :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | The empty request: renders to @{}@ on the wire (a real execution
-- with action dispatch).
defaultExecuteMonitorRequest :: ExecuteMonitorRequest
defaultExecuteMonitorRequest = ExecuteMonitorRequest Nothing Nothing

instance ToJSON ExecuteMonitorRequest where
  toJSON ExecuteMonitorRequest {..} =
    omitNulls
      [ "dryrun" .= executeMonitorRequestDryrun,
        "params" .= executeMonitorRequestParams
      ]

instance FromJSON ExecuteMonitorRequest where
  parseJSON = withObject "ExecuteMonitorRequest" $ \o ->
    ExecuteMonitorRequest
      <$> o .:? "dryrun"
      <*> o .:? "params"

-- | Response shape for @POST /_plugins/_alerting/monitors/{id}/_execute@.
-- The typed shell carries the stable fields every execution result
-- shares; @trigger_results@, @input_results@, and @script_actions@ are
-- kept as opaque aeson 'Value's because their shape varies by monitor
-- kind and trigger type (mirrors the ML Commons @predict@ precedent).
-- The full original object is captured in 'executeMonitorResponseOther'
-- so any forward-compat key round-trips losslessly.
data ExecuteMonitorResponse = ExecuteMonitorResponse
  { executeMonitorResponseMonitorName :: Maybe Text,
    executeMonitorResponsePeriodStart :: Maybe Int64,
    executeMonitorResponsePeriodEnd :: Maybe Int64,
    executeMonitorResponseDryRun :: Maybe Bool,
    executeMonitorResponseTriggerResults :: Maybe Value,
    executeMonitorResponseInputResults :: Maybe Value,
    executeMonitorResponseScriptActions :: Maybe Value,
    executeMonitorResponseOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON ExecuteMonitorResponse where
  parseJSON = withObject "ExecuteMonitorResponse" $ \o ->
    ExecuteMonitorResponse
      <$> o .:? "monitor_name"
      <*> o .:? "period_start"
      <*> o .:? "period_end"
      <*> o .:? "dry_run"
      <*> o .:? "trigger_results"
      <*> o .:? "input_results"
      <*> o .:? "script_actions"
      <*> pure (Object o)

instance ToJSON ExecuteMonitorResponse where
  toJSON r =
    case executeMonitorResponseOther r of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "monitor_name" .= executeMonitorResponseMonitorName r,
          "period_start" .= executeMonitorResponsePeriodStart r,
          "period_end" .= executeMonitorResponsePeriodEnd r,
          "dry_run" .= executeMonitorResponseDryRun r,
          "trigger_results" .= executeMonitorResponseTriggerResults r,
          "input_results" .= executeMonitorResponseInputResults r,
          "script_actions" .= executeMonitorResponseScriptActions r
        ]

-- =========================================================================
-- Destination lifecycle: POST/PUT/DELETE /_plugins/_alerting/destinations[/{id}]
-- =========================================================================
--
-- The create and update destination endpoints take a 'Destination' as
-- the request body (the server assigns @id@, @schema_version@,
-- @seq_no@, @primary_term@ on write) and return the
-- 'DestinationResponse' wrapper (@{_id,_version,_seq_no,_primary_term,
-- destination:{...}}@) — the destination analogue of 'MonitorResponse'.
-- The delete endpoint returns the standard Elasticsearch
-- delete-document response (bare, no @acknowledged@ key, with a
-- @_shards@ report), modelled distinctly as 'DeleteDestinationResponse'
-- for the same reason as 'DeleteMonitorResponse' (an 'Acknowledged'
-- decoder would raise 'EsProtocolException' at runtime).

-- | Response wrapper for @POST@ and @PUT@ on
-- @/_plugins/_alerting/destinations[/{id}]@. Carries the indexing
-- metadata alongside the persisted destination document. Mirrors
-- 'MonitorResponse'.
data DestinationResponse = DestinationResponse
  { destinationResponseId :: Text,
    destinationResponseVersion :: Int64,
    destinationResponseSeqNo :: Int64,
    destinationResponsePrimaryTerm :: Int64,
    destinationResponseDestination :: Destination
  }
  deriving stock (Eq, Show)

instance FromJSON DestinationResponse where
  parseJSON = withObject "DestinationResponse" $ \o ->
    DestinationResponse
      <$> o .: "_id"
      <*> o .: "_version"
      <*> o .: "_seq_no"
      <*> o .: "_primary_term"
      <*> o .: "destination"

instance ToJSON DestinationResponse where
  toJSON DestinationResponse {..} =
    object
      [ "_id" .= destinationResponseId,
        "_version" .= destinationResponseVersion,
        "_seq_no" .= destinationResponseSeqNo,
        "_primary_term" .= destinationResponsePrimaryTerm,
        "destination" .= destinationResponseDestination
      ]

-- | Response shape for @DELETE /_plugins/_alerting/destinations/{id}@.
-- Wire-identical to 'DeleteMonitorResponse' (the standard Elasticsearch
-- delete-document response — bare, no destination echo, no
-- @acknowledged@ key, with a @_shards@ report) but modelled as a
-- distinct type so the public API reads correctly at call sites.
-- 'AlertingShards' is reused for the @_shards@ sub-object.
data DeleteDestinationResponse = DeleteDestinationResponse
  { deleteDestinationResponseIndex :: Text,
    deleteDestinationResponseId :: Text,
    deleteDestinationResponseVersion :: Int64,
    deleteDestinationResponseResult :: Text,
    deleteDestinationResponseForcedRefresh :: Bool,
    deleteDestinationResponseShards :: AlertingShards,
    deleteDestinationResponseSeqNo :: Int64,
    deleteDestinationResponsePrimaryTerm :: Int64
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteDestinationResponse where
  parseJSON = withObject "DeleteDestinationResponse" $ \o ->
    DeleteDestinationResponse
      <$> o .: "_index"
      <*> o .: "_id"
      <*> o .: "_version"
      <*> o .: "result"
      <*> o .:? "forced_refresh" .!= False
      <*> o .: "_shards"
      <*> o .: "_seq_no"
      <*> o .: "_primary_term"

instance ToJSON DeleteDestinationResponse where
  toJSON DeleteDestinationResponse {..} =
    object
      [ "_index" .= deleteDestinationResponseIndex,
        "_id" .= deleteDestinationResponseId,
        "_version" .= deleteDestinationResponseVersion,
        "result" .= deleteDestinationResponseResult,
        "forced_refresh" .= deleteDestinationResponseForcedRefresh,
        "_shards" .= deleteDestinationResponseShards,
        "_seq_no" .= deleteDestinationResponseSeqNo,
        "_primary_term" .= deleteDestinationResponsePrimaryTerm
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
