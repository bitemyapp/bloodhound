{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.Alerting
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

    -- * Get alerts (GET /_plugins/_alerting/monitors/alerts)
    AlertSortOrder (..),
    alertSortOrderText,
    AlertState (..),
    alertStateText,
    GetAlertsOptions (..),
    defaultGetAlertsOptions,
    getAlertsOptionsParams,
    Alert (..),
    GetAlertsResponse (..),

    -- * Acknowledge alert (POST /_plugins/_alerting/monitors/{id}/_acknowledge/alerts)
    AcknowledgeAlertRequest (..),
    defaultAcknowledgeAlertRequest,
    AcknowledgeAlertResponse (..),

    -- * Monitor stats (GET /_plugins/_alerting/stats[/...])
    MonitorStats (..),
    MonitorStatsNodesCount (..),

    -- * Email account lifecycle (POST/PUT/GET/DELETE /_plugins/_alerting/destinations/email_accounts[/{id}])
    EmailAccountId (..),
    EmailAccount (..),
    EmailAccountResponse (..),
    DeleteEmailAccountResponse (..),

    -- * Email group lifecycle (POST/PUT/GET/DELETE /_plugins/_alerting/destinations/email_groups[/{id}])
    EmailGroupId (..),
    EmailGroupRecipient (..),
    EmailGroup (..),
    EmailGroupResponse (..),
    DeleteEmailGroupResponse (..),

    -- * Email account search (POST /_plugins/_alerting/destinations/email_accounts/_search)
    EmailAccountSearchQuery (..),
    defaultEmailAccountSearchQuery,
    EmailAccountSearchHit (..),
    SearchEmailAccountsResponse (..),

    -- * Email group search (POST /_plugins/_alerting/destinations/email_groups/_search)
    EmailGroupSearchQuery (..),
    defaultEmailGroupSearchQuery,
    EmailGroupSearchHit (..),
    SearchEmailGroupsResponse (..),

    -- * Findings search (GET /_plugins/_alerting/findings/_search)
    FindingsSearchOptions (..),
    defaultFindingsSearchOptions,
    findingsSearchOptionsParams,
    SearchFindingsResponse (..),

    -- * Comments API (POST/PUT/GET/DELETE /_plugins/_alerting/comments[/{id}])
    CommentId (..),
    Comment (..),
    CreateCommentRequest (..),
    UpdateCommentRequest (..),
    CommentResponse (..),
    CommentSearchQuery (..),
    defaultCommentSearchQuery,
    CommentSearchHit (..),
    SearchCommentsResponse (..),
    DeleteCommentResponse (..),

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
-- <https://docs.opensearch.org/2.18/observing-your-data/alerting/api/>)
-- runs scheduled monitors over cluster data and dispatches actions
-- (notifications) to destinations when trigger conditions fire. This
-- module covers the monitor lifecycle endpoints
-- (@POST \/\/_plugins\/_alerting\/monitors@ etc.) for OpenSearch 2.x.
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
-- <https://docs.opensearch.org/2.18/observing-your-data/alerting/api/>.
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
-- Deviates from the bead's @m 'Acknowledged'@ acceptance: the body
-- never carries an @acknowledged@ key, so an 'Acknowledged' decoder
-- would raise 'EsProtocolException' at runtime (same deviation pattern
-- as bloodhound-04f.3.13 rethrottle).
--
-- The exact shape is version-dependent (live-verified in bead
-- bloodhound-z5j on OS 1.3.19, 2.19.5 and 3.7.0):
--
-- * OS 1.3.x returns the full bare Elasticsearch delete-document
--   response — @_index@, @_type@, @_id@, @_version@, @result@,
--   @forced_refresh@, @_shards@, @_seq_no@, @_primary_term@.
-- * OS 2.x and 3.x return a minimal @_id@ + @_version@ envelope; the
--   indexing-metadata fields (@_index@, @result@, @_shards@,
--   @_seq_no@, ...) are omitted entirely.
--
-- Only @_id@ and @_version@ are present on every version, so they are
-- the sole required fields; the rest are 'Maybe' and decode as
-- 'Nothing' on OS 2.x\/3.x.
data DeleteMonitorResponse = DeleteMonitorResponse
  { deleteMonitorResponseId :: Text,
    deleteMonitorResponseVersion :: Int64,
    deleteMonitorResponseIndex :: Maybe Text,
    deleteMonitorResponseResult :: Maybe Text,
    deleteMonitorResponseForcedRefresh :: Maybe Bool,
    deleteMonitorResponseShards :: Maybe AlertingShards,
    deleteMonitorResponseSeqNo :: Maybe Int64,
    deleteMonitorResponsePrimaryTerm :: Maybe Int64
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteMonitorResponse where
  parseJSON = withObject "DeleteMonitorResponse" $ \o ->
    DeleteMonitorResponse
      <$> o .: "_id"
      <*> o .: "_version"
      <*> o .:? "_index"
      <*> o .:? "result"
      <*> o .:? "forced_refresh"
      <*> o .:? "_shards"
      <*> o .:? "_seq_no"
      <*> o .:? "_primary_term"

instance ToJSON DeleteMonitorResponse where
  toJSON DeleteMonitorResponse {..} =
    omitNulls
      [ "_id" .= deleteMonitorResponseId,
        "_version" .= deleteMonitorResponseVersion,
        "_index" .= deleteMonitorResponseIndex,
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
-- (<https://docs.opensearch.org/2.18/observing-your-data/alerting/api/#get-destinations>)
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

-- | Optional request parameters for 'executeMonitor'. @dryrun@ (default
-- 'False' on the server) skips dispatching actions to destinations; it
-- is sent as the @?dryrun=true@ query parameter (the @_execute@
-- endpoint takes no request body). Pass 'Nothing' to 'executeMonitor'
-- (or 'defaultExecuteMonitorRequest') for a real execution with action
-- dispatch.
data ExecuteMonitorRequest = ExecuteMonitorRequest
  { executeMonitorRequestDryrun :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | The empty request: a real execution with action dispatch (no
-- @?dryrun@ query parameter).
defaultExecuteMonitorRequest :: ExecuteMonitorRequest
defaultExecuteMonitorRequest = ExecuteMonitorRequest Nothing

instance ToJSON ExecuteMonitorRequest where
  toJSON ExecuteMonitorRequest {..} =
    omitNulls ["dryrun" .= executeMonitorRequestDryrun]

instance FromJSON ExecuteMonitorRequest where
  parseJSON = withObject "ExecuteMonitorRequest" $ \o ->
    ExecuteMonitorRequest <$> o .:? "dryrun"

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

-- =========================================================================
-- Get alerts: GET /_plugins/_alerting/monitors/alerts
-- =========================================================================
--
-- The get-alerts endpoint returns the active alert documents for the
-- whole cluster (optionally filtered by a rich set of query-string
-- parameters). An alert document carries a large, partly variable body
-- (@monitor_user@, @alert_history@, @action_execution_results@ sub-objects
-- whose shape tracks the monitor kind and action type). Following the
-- pragmatic precedent used by 'Monitor' and 'ExecuteMonitorResponse',
-- the stable shell fields are typed and the variable sub-objects are
-- kept as opaque aeson 'Value's (captured together in 'alertOther') so
-- any alert round-trips losslessly. The OpenSearch docs
-- (<https://docs.opensearch.org/2.18/observing-your-data/alerting/api/#get-alerts>)
-- document the wire shape.

-- | Sort direction for @GET /_plugins/_alerting/monitors/alerts@. The
-- plugin documents only @"asc"@ and @"desc"@. Modelled as a distinct
-- type from 'DestinationSortOrder' so the call site reads correctly,
-- even though the wire values coincide.
data AlertSortOrder
  = AlertSortOrderAsc
  | AlertSortOrderDesc
  deriving stock (Eq, Show)

-- | Wire string for an 'AlertSortOrder'.
alertSortOrderText :: AlertSortOrder -> Text
alertSortOrderText = \case
  AlertSortOrderAsc -> "asc"
  AlertSortOrderDesc -> "desc"

instance ToJSON AlertSortOrder where
  toJSON = toJSON . alertSortOrderText

-- | The @state@ field of an alert document, and the @alertState@ query
-- parameter. The four documented states are given dedicated
-- constructors; any future value falls through to 'AlertStateOther'
-- rather than parse-failing, because the server is the authority.
data AlertState
  = AlertStateActive
  | AlertStateCompleted
  | AlertStateError
  | AlertStateAcknowledged
  | AlertStateOther Text
  deriving stock (Eq, Show)

-- | Wire string for an 'AlertState'.
alertStateText :: AlertState -> Text
alertStateText = \case
  AlertStateActive -> "ACTIVE"
  AlertStateCompleted -> "COMPLETED"
  AlertStateError -> "ERROR"
  AlertStateAcknowledged -> "ACKNOWLEDGED"
  AlertStateOther t -> t

instance ToJSON AlertState where
  toJSON = toJSON . alertStateText

instance FromJSON AlertState where
  parseJSON = withText "AlertState" $ \t ->
    pure $
      case t of
        "ACTIVE" -> AlertStateActive
        "COMPLETED" -> AlertStateCompleted
        "ERROR" -> AlertStateError
        "ACKNOWLEDGED" -> AlertStateAcknowledged
        other -> AlertStateOther other

-- | Query-string parameters accepted by
-- @GET /_plugins/_alerting/monitors/alerts@. Every field is optional;
-- 'defaultGetAlertsOptions' produces an empty parameter list,
-- reproducing the plain no-arg GET. The server-side defaults when a
-- parameter is omitted are: @size=20@, @startIndex=0@,
-- @sortString=monitor_name.keyword@, @sortOrder=asc@,
-- @searchString=""@, @severityLevel=ALL@, @alertState=ALL@. The
-- @severityLevel@ is kept as 'Text' because the wire values are
-- string-encoded severities (@\"1\"@..@\"4\"@) plus the literal
-- @\"ALL\"@, which is awkward to model as a closed enum. The
-- @workflowIds@ parameter is documented for OpenSearch 2.9+ (comma-
-- separated workflow ids for chained-alert dashboards); it is harmlessly
-- ignored by older servers, so it is exposed uniformly across OS1\/2\/3.
data GetAlertsOptions = GetAlertsOptions
  { getAlertsOptionsSortString :: Maybe Text,
    getAlertsOptionsSortOrder :: Maybe AlertSortOrder,
    getAlertsOptionsMissing :: Maybe Text,
    getAlertsOptionsSize :: Maybe Natural,
    getAlertsOptionsStartIndex :: Maybe Natural,
    getAlertsOptionsSearchString :: Maybe Text,
    getAlertsOptionsSeverityLevel :: Maybe Text,
    getAlertsOptionsAlertState :: Maybe AlertState,
    getAlertsOptionsMonitorId :: Maybe Text,
    getAlertsOptionsWorkflowIds :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the plain
-- @GET /_plugins/_alerting/monitors/alerts@ (server defaults apply) when
-- passed to 'getAlertsWith'.
defaultGetAlertsOptions :: GetAlertsOptions
defaultGetAlertsOptions =
  GetAlertsOptions
    { getAlertsOptionsSortString = Nothing,
      getAlertsOptionsSortOrder = Nothing,
      getAlertsOptionsMissing = Nothing,
      getAlertsOptionsSize = Nothing,
      getAlertsOptionsStartIndex = Nothing,
      getAlertsOptionsSearchString = Nothing,
      getAlertsOptionsSeverityLevel = Nothing,
      getAlertsOptionsAlertState = Nothing,
      getAlertsOptionsMonitorId = Nothing,
      getAlertsOptionsWorkflowIds = Nothing
    }

-- | Render a 'GetAlertsOptions' to the query-string pairs accepted by
-- the get-alerts endpoint. Fields set to 'Nothing' are omitted (not
-- rendered with an empty value). The parameter names are camelCase,
-- matching the alerting plugin's @RestGetAlertsAction@ (note:
-- @startIndex@ is camelCase here, whereas the destinations GET uses
-- snake_case @start_index@ — these are distinct plugin routes and the
-- casings genuinely differ on the wire).
getAlertsOptionsParams :: GetAlertsOptions -> [(Text, Maybe Text)]
getAlertsOptionsParams GetAlertsOptions {..} =
  catMaybes
    [ ("sortString",) . Just <$> getAlertsOptionsSortString,
      ("sortOrder",) . Just . alertSortOrderText <$> getAlertsOptionsSortOrder,
      ("missing",) . Just <$> getAlertsOptionsMissing,
      ("size",) . Just . tshow <$> getAlertsOptionsSize,
      ("startIndex",) . Just . tshow <$> getAlertsOptionsStartIndex,
      ("searchString",) . Just <$> getAlertsOptionsSearchString,
      ("severityLevel",) . Just <$> getAlertsOptionsSeverityLevel,
      ("alertState",) . Just . alertStateText <$> getAlertsOptionsAlertState,
      ("monitorId",) . Just <$> getAlertsOptionsMonitorId,
      ("workflowIds",) . Just <$> getAlertsOptionsWorkflowIds
    ]

-- | A single alert document returned by
-- @GET /_plugins/_alerting/monitors/alerts@. The typed shell covers the
-- stable fields every alert shares; @monitor_user@, @alert_history@, and
-- @action_execution_results@ are kept as opaque aeson 'Value's (captured
-- in 'alertOther') because their shape varies by monitor kind and action
-- type. @alertSeverity@ is a 'Text' rather than an 'Int' because the
-- wire emits a string-encoded integer (e.g. @\"1\"@) — the same
-- deviation from the docs as 'triggerSeverity'. The full original
-- object is captured in 'alertOther' so any forward-compat key
-- round-trips losslessly (mirrors the 'monitorOther' precedent).
data Alert = Alert
  { alertId :: Text,
    alertVersion :: Int64,
    alertMonitorId :: Text,
    alertSchemaVersion :: Maybe Int,
    alertMonitorVersion :: Maybe Int64,
    alertMonitorName :: Text,
    alertTriggerId :: Text,
    alertTriggerName :: Text,
    alertState :: AlertState,
    alertSeverity :: Text,
    alertErrorMessage :: Maybe Text,
    alertStartTime :: Maybe Int64,
    alertLastNotificationTime :: Maybe Int64,
    alertEndTime :: Maybe Int64,
    alertAcknowledgedTime :: Maybe Int64,
    alertOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON Alert where
  parseJSON = withObject "Alert" $ \o ->
    Alert
      <$> o .: "id"
      <*> o .:? "version" .!= 0
      <*> o .: "monitor_id"
      <*> o .:? "schema_version"
      <*> o .:? "monitor_version"
      <*> o .: "monitor_name"
      <*> o .: "trigger_id"
      <*> o .: "trigger_name"
      <*> o .:? "state" .!= AlertStateOther ""
      <*> o .:? "severity" .!= ""
      <*> o .:? "error_message"
      <*> o .:? "start_time"
      <*> o .:? "last_notification_time"
      <*> o .:? "end_time"
      <*> o .:? "acknowledged_time"
      <*> pure (Object o)

instance ToJSON Alert where
  toJSON a =
    case alertOther a of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "id" .= alertId a,
          "version" .= alertVersion a,
          "monitor_id" .= alertMonitorId a,
          "schema_version" .= alertSchemaVersion a,
          "monitor_version" .= alertMonitorVersion a,
          "monitor_name" .= alertMonitorName a,
          "trigger_id" .= alertTriggerId a,
          "trigger_name" .= alertTriggerName a,
          "state" .= alertState a,
          "severity" .= alertSeverity a,
          "error_message" .= alertErrorMessage a,
          "start_time" .= alertStartTime a,
          "last_notification_time" .= alertLastNotificationTime a,
          "end_time" .= alertEndTime a,
          "acknowledged_time" .= alertAcknowledgedTime a
        ]

-- | Envelope returned by @GET /_plugins/_alerting/monitors/alerts@.
-- @totalAlerts@ is the total hit count matching the query (not the size
-- of @alerts@, which is the current page constrained by the @size@ \/
-- @startIndex@ parameters); @alerts@ is the current page of records.
data GetAlertsResponse = GetAlertsResponse
  { getAlertsResponseAlerts :: [Alert],
    getAlertsResponseTotalAlerts :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON GetAlertsResponse where
  parseJSON = withObject "GetAlertsResponse" $ \o -> do
    getAlertsResponseAlerts <- o .:? "alerts" .!= []
    getAlertsResponseTotalAlerts <- o .:? "totalAlerts" .!= 0
    pure GetAlertsResponse {..}

instance ToJSON GetAlertsResponse where
  toJSON GetAlertsResponse {..} =
    object
      [ "alerts" .= getAlertsResponseAlerts,
        "totalAlerts" .= getAlertsResponseTotalAlerts
      ]

-- =========================================================================
-- Acknowledge alert: POST /_plugins/_alerting/monitors/{id}/_acknowledge/alerts
-- =========================================================================
--
-- The acknowledge endpoint takes a list of alert ids (belonging to the
-- monitor in the path) and flips each to the @ACKNOWLEDGED@ state. Alerts
-- already in an @ERROR@, @COMPLETED@, or @ACKNOWLEDGED@ state are not
-- transitioned and are echoed back in the @failed@ array. See
-- <https://docs.opensearch.org/2.18/observing-your-data/alerting/api/#acknowledge-alert>.

-- | Request body for 'acknowledgeAlert'. @alerts@ is the list of alert
-- ids to acknowledge. 'defaultAcknowledgeAlertRequest' renders to the
-- empty-list body @{"alerts":[]}@.
newtype AcknowledgeAlertRequest = AcknowledgeAlertRequest
  { acknowledgeAlertRequestAlerts :: [Text]
  }
  deriving stock (Eq, Show)

defaultAcknowledgeAlertRequest :: AcknowledgeAlertRequest
defaultAcknowledgeAlertRequest = AcknowledgeAlertRequest []

instance ToJSON AcknowledgeAlertRequest where
  toJSON AcknowledgeAlertRequest {..} =
    object ["alerts" .= acknowledgeAlertRequestAlerts]

instance FromJSON AcknowledgeAlertRequest where
  parseJSON = withObject "AcknowledgeAlertRequest" $ \o ->
    AcknowledgeAlertRequest
      <$> o .:? "alerts" .!= []

-- | Response shape for
-- @POST /_plugins/_alerting/monitors/{id}/_acknowledge/alerts@. @success@
-- lists the alert ids that were transitioned to @ACKNOWLEDGED@; @failed@
-- lists the alert ids that were not (already in a terminal state).
data AcknowledgeAlertResponse = AcknowledgeAlertResponse
  { acknowledgeAlertResponseSuccess :: [Text],
    acknowledgeAlertResponseFailed :: [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON AcknowledgeAlertResponse where
  parseJSON = withObject "AcknowledgeAlertResponse" $ \o -> do
    acknowledgeAlertResponseSuccess <- o .:? "success" .!= []
    acknowledgeAlertResponseFailed <- o .:? "failed" .!= []
    pure AcknowledgeAlertResponse {..}

instance ToJSON AcknowledgeAlertResponse where
  toJSON AcknowledgeAlertResponse {..} =
    object
      [ "success" .= acknowledgeAlertResponseSuccess,
        "failed" .= acknowledgeAlertResponseFailed
      ]

-- =========================================================================
-- Monitor stats: GET /_plugins/_alerting/stats[/...]
-- =========================================================================
--
-- The stats endpoint returns node-level alerting scheduler metrics. The
-- response is a large, deeply-nested object: a stable shell
-- (@_nodes@ count, @cluster_name@, scheduled-job index health booleans,
-- @nodes_on_schedule@ \/ @nodes_not_on_schedule@ counts) wrapping a
-- @nodes@ map keyed by node id whose value carries per-node roles,
-- schedule status, job-scheduling metrics, and a per-job @jobs_info@
-- map. The @nodes@ sub-object's shape grows across OpenSearch releases,
-- so following the pragmatic precedent used by
-- 'ExecuteMonitorResponse', the stable shell is typed and the variable
-- @nodes@ map (plus any forward-compat key) is kept as an opaque aeson
-- 'Value' in 'monitorStatsOther'. See
-- <https://docs.opensearch.org/2.18/observing-your-data/alerting/api/#monitor-stats>.

-- | The @_nodes@ sub-object of 'MonitorStats'
-- (@{total, successful, failed}@). Modelled locally (rather than reusing
-- 'AlertingShards') because the stats @_nodes@ object carries no
-- @skipped@ field and the names describe cluster-node bookkeeping, not
-- shard execution.
data MonitorStatsNodesCount = MonitorStatsNodesCount
  { monitorStatsNodesCountTotal :: Int,
    monitorStatsNodesCountSuccessful :: Int,
    monitorStatsNodesCountFailed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON MonitorStatsNodesCount where
  parseJSON = withObject "MonitorStatsNodesCount" $ \o ->
    MonitorStatsNodesCount
      <$> o .:? "total" .!= 0
      <*> o .:? "successful" .!= 0
      <*> o .:? "failed" .!= 0

instance ToJSON MonitorStatsNodesCount where
  toJSON MonitorStatsNodesCount {..} =
    object
      [ "total" .= monitorStatsNodesCountTotal,
        "successful" .= monitorStatsNodesCountSuccessful,
        "failed" .= monitorStatsNodesCountFailed
      ]

-- | Response shape for @GET /_plugins/_alerting/stats[/...]@. The typed
-- shell carries the stable, cluster-level fields every stats response
-- shares; the deeply-nested @nodes@ map (and any forward-compat key) is
-- captured in 'monitorStatsOther' as an opaque aeson 'Value'. Note the
-- literal dotted key @plugins.scheduled_jobs.enabled@ on the wire.
data MonitorStats = MonitorStats
  { monitorStatsNodes :: Maybe MonitorStatsNodesCount,
    monitorStatsClusterName :: Maybe Text,
    monitorStatsScheduledJobsEnabled :: Maybe Bool,
    monitorStatsScheduledJobIndexExists :: Maybe Bool,
    monitorStatsScheduledJobIndexStatus :: Maybe Text,
    monitorStatsNodesOnSchedule :: Maybe Int,
    monitorStatsNodesNotOnSchedule :: Maybe Int,
    monitorStatsOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON MonitorStats where
  parseJSON = withObject "MonitorStats" $ \o ->
    MonitorStats
      <$> o .:? "_nodes"
      <*> o .:? "cluster_name"
      <*> o .:? "plugins.scheduled_jobs.enabled"
      <*> o .:? "scheduled_job_index_exists"
      <*> o .:? "scheduled_job_index_status"
      <*> o .:? "nodes_on_schedule"
      <*> o .:? "nodes_not_on_schedule"
      <*> pure (Object o)

instance ToJSON MonitorStats where
  toJSON s =
    case monitorStatsOther s of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "_nodes" .= monitorStatsNodes s,
          "cluster_name" .= monitorStatsClusterName s,
          "plugins.scheduled_jobs.enabled" .= monitorStatsScheduledJobsEnabled s,
          "scheduled_job_index_exists" .= monitorStatsScheduledJobIndexExists s,
          "scheduled_job_index_status" .= monitorStatsScheduledJobIndexStatus s,
          "nodes_on_schedule" .= monitorStatsNodesOnSchedule s,
          "nodes_not_on_schedule" .= monitorStatsNodesNotOnSchedule s
        ]

-- =========================================================================
-- Email account lifecycle: POST/PUT/GET/DELETE /_plugins/_alerting/destinations/email_accounts[/{id}]
-- =========================================================================
--
-- The legacy alerting email surface (predating the Notifications
-- plugin). An email account is an SMTP sender (host, port, method,
-- credentials) referenced by id from an email 'Destination'. The
-- create\/update endpoints take an 'EmailAccount' body and return the
-- 'EmailAccountResponse' wrapper
-- (@{_id,_version,_seq_no,_primary_term, email_account:{...}}@) — the
-- email-account analogue of 'MonitorResponse'. The delete endpoint
-- returns the standard Elasticsearch delete-document response (bare, no
-- @acknowledged@ key, with a @_shards@ report), modelled distinctly as
-- 'DeleteEmailAccountResponse'. See
-- <https://docs.opensearch.org/2.18/observing-your-data/alerting/api/#create-email-account>.

-- | The server-assigned identifier of an alerting email account. Wraps
-- 'Text' so it round-trips as a bare JSON string but stays distinct from
-- 'MonitorId' and 'DestinationId' at the type level.
newtype EmailAccountId = EmailAccountId {unEmailAccountId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | An SMTP sender account. @method@ is typed as 'Text' (the docs
-- enumerate @ssl@ \/ @none@ \/ @start_tls@ \/ @ssl_tls@ but the set is
-- not pinned in the plugin schema, so a closed enum would risk a
-- library release on the next addition — same reasoning as
-- 'schedulePeriodUnit'). The full original object is captured in
-- 'emailAccountOther' so any forward-compat key round-trips losslessly.
data EmailAccount = EmailAccount
  { emailAccountName :: Text,
    emailAccountEmail :: Text,
    emailAccountHost :: Text,
    emailAccountPort :: Int,
    emailAccountMethod :: Text,
    emailAccountSchemaVersion :: Maybe Int,
    emailAccountOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON EmailAccount where
  parseJSON = withObject "EmailAccount" $ \o -> do
    emailAccountName <- o .: "name"
    emailAccountEmail <- o .: "email"
    emailAccountHost <- o .: "host"
    emailAccountPort <- o .:? "port" .!= 0
    emailAccountMethod <- o .:? "method" .!= ""
    emailAccountSchemaVersion <- o .:? "schema_version"
    pure EmailAccount {emailAccountOther = Object o, ..}

instance ToJSON EmailAccount where
  toJSON a =
    case emailAccountOther a of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "name" .= emailAccountName a,
          "email" .= emailAccountEmail a,
          "host" .= emailAccountHost a,
          "port" .= emailAccountPort a,
          "method" .= emailAccountMethod a,
          "schema_version" .= emailAccountSchemaVersion a
        ]

-- | Response wrapper for @POST@ and @PUT@ on
-- @/_plugins/_alerting/destinations/email_accounts[/{id}]@. Carries the
-- indexing metadata alongside the persisted email account. Mirrors
-- 'MonitorResponse' \/ 'DestinationResponse'.
data EmailAccountResponse = EmailAccountResponse
  { emailAccountResponseId :: Text,
    emailAccountResponseVersion :: Int64,
    emailAccountResponseSeqNo :: Int64,
    emailAccountResponsePrimaryTerm :: Int64,
    emailAccountResponseEmailAccount :: EmailAccount
  }
  deriving stock (Eq, Show)

instance FromJSON EmailAccountResponse where
  parseJSON = withObject "EmailAccountResponse" $ \o ->
    EmailAccountResponse
      <$> o .: "_id"
      <*> o .: "_version"
      <*> o .: "_seq_no"
      <*> o .: "_primary_term"
      <*> o .: "email_account"

instance ToJSON EmailAccountResponse where
  toJSON EmailAccountResponse {..} =
    object
      [ "_id" .= emailAccountResponseId,
        "_version" .= emailAccountResponseVersion,
        "_seq_no" .= emailAccountResponseSeqNo,
        "_primary_term" .= emailAccountResponsePrimaryTerm,
        "email_account" .= emailAccountResponseEmailAccount
      ]

-- | Response shape for
-- @DELETE /_plugins/_alerting/destinations/email_accounts/{id}@.
-- Wire-identical to 'DeleteDestinationResponse' (the standard
-- Elasticsearch delete-document response) but modelled as a distinct
-- type so the public API reads correctly at call sites. 'AlertingShards'
-- is reused for the @_shards@ sub-object.
data DeleteEmailAccountResponse = DeleteEmailAccountResponse
  { deleteEmailAccountResponseIndex :: Text,
    deleteEmailAccountResponseId :: Text,
    deleteEmailAccountResponseVersion :: Int64,
    deleteEmailAccountResponseResult :: Text,
    deleteEmailAccountResponseForcedRefresh :: Bool,
    deleteEmailAccountResponseShards :: AlertingShards,
    deleteEmailAccountResponseSeqNo :: Int64,
    deleteEmailAccountResponsePrimaryTerm :: Int64
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteEmailAccountResponse where
  parseJSON = withObject "DeleteEmailAccountResponse" $ \o ->
    DeleteEmailAccountResponse
      <$> o .: "_index"
      <*> o .: "_id"
      <*> o .: "_version"
      <*> o .: "result"
      <*> o .:? "forced_refresh" .!= False
      <*> o .: "_shards"
      <*> o .: "_seq_no"
      <*> o .: "_primary_term"

instance ToJSON DeleteEmailAccountResponse where
  toJSON DeleteEmailAccountResponse {..} =
    object
      [ "_index" .= deleteEmailAccountResponseIndex,
        "_id" .= deleteEmailAccountResponseId,
        "_version" .= deleteEmailAccountResponseVersion,
        "result" .= deleteEmailAccountResponseResult,
        "forced_refresh" .= deleteEmailAccountResponseForcedRefresh,
        "_shards" .= deleteEmailAccountResponseShards,
        "_seq_no" .= deleteEmailAccountResponseSeqNo,
        "_primary_term" .= deleteEmailAccountResponsePrimaryTerm
      ]

-- =========================================================================
-- Email group lifecycle: POST/PUT/GET/DELETE /_plugins/_alerting/destinations/email_groups[/{id}]
-- =========================================================================
--
-- An email group is a named list of recipients (@emails@) referenced by
-- id from an email 'Destination'. The create\/update endpoints take an
-- 'EmailGroup' body and return the 'EmailGroupResponse' wrapper
-- (@{_id,_version,_seq_no,_primary_term, email_group:{...}}@); the delete
-- endpoint returns the standard Elasticsearch delete-document response,
-- modelled as 'DeleteEmailGroupResponse'. See
-- <https://docs.opensearch.org/2.18/observing-your-data/alerting/api/#create-email-group>.

-- | The server-assigned identifier of an alerting email group. Wraps
-- 'Text' so it round-trips as a bare JSON string but stays distinct from
-- the other alerting ids at the type level.
newtype EmailGroupId = EmailGroupId {unEmailGroupId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | A single recipient within an 'EmailGroup'. The wire object is
-- @{"email": "..."}@; any forward-compat key is captured in
-- 'emailGroupRecipientOther'.
data EmailGroupRecipient = EmailGroupRecipient
  { emailGroupRecipientEmail :: Text,
    emailGroupRecipientOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON EmailGroupRecipient where
  parseJSON = withObject "EmailGroupRecipient" $ \o -> do
    emailGroupRecipientEmail <- o .: "email"
    pure EmailGroupRecipient {emailGroupRecipientOther = Object o, ..}

instance ToJSON EmailGroupRecipient where
  toJSON r =
    case emailGroupRecipientOther r of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed = ["email" .= emailGroupRecipientEmail r]

-- | An email group document. The full original object is captured in
-- 'emailGroupOther' so any forward-compat key round-trips losslessly.
data EmailGroup = EmailGroup
  { emailGroupName :: Text,
    emailGroupEmails :: [EmailGroupRecipient],
    emailGroupSchemaVersion :: Maybe Int,
    emailGroupOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON EmailGroup where
  parseJSON = withObject "EmailGroup" $ \o -> do
    emailGroupName <- o .: "name"
    emailGroupEmails <- o .:? "emails" .!= []
    emailGroupSchemaVersion <- o .:? "schema_version"
    pure EmailGroup {emailGroupOther = Object o, ..}

instance ToJSON EmailGroup where
  toJSON g =
    case emailGroupOther g of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "name" .= emailGroupName g,
          "emails" .= emailGroupEmails g,
          "schema_version" .= emailGroupSchemaVersion g
        ]

-- | Response wrapper for @POST@ and @PUT@ on
-- @/_plugins/_alerting/destinations/email_groups[/{id}]@. Carries the
-- indexing metadata alongside the persisted email group. Mirrors
-- 'MonitorResponse' \/ 'DestinationResponse' \/ 'EmailAccountResponse'.
data EmailGroupResponse = EmailGroupResponse
  { emailGroupResponseId :: Text,
    emailGroupResponseVersion :: Int64,
    emailGroupResponseSeqNo :: Int64,
    emailGroupResponsePrimaryTerm :: Int64,
    emailGroupResponseEmailGroup :: EmailGroup
  }
  deriving stock (Eq, Show)

instance FromJSON EmailGroupResponse where
  parseJSON = withObject "EmailGroupResponse" $ \o ->
    EmailGroupResponse
      <$> o .: "_id"
      <*> o .: "_version"
      <*> o .: "_seq_no"
      <*> o .: "_primary_term"
      <*> o .: "email_group"

instance ToJSON EmailGroupResponse where
  toJSON EmailGroupResponse {..} =
    object
      [ "_id" .= emailGroupResponseId,
        "_version" .= emailGroupResponseVersion,
        "_seq_no" .= emailGroupResponseSeqNo,
        "_primary_term" .= emailGroupResponsePrimaryTerm,
        "email_group" .= emailGroupResponseEmailGroup
      ]

-- | Response shape for
-- @DELETE /_plugins/_alerting/destinations/email_groups/{id}@.
-- Wire-identical to 'DeleteDestinationResponse' (the standard
-- Elasticsearch delete-document response) but modelled as a distinct
-- type so the public API reads correctly at call sites. 'AlertingShards'
-- is reused for the @_shards@ sub-object.
data DeleteEmailGroupResponse = DeleteEmailGroupResponse
  { deleteEmailGroupResponseIndex :: Text,
    deleteEmailGroupResponseId :: Text,
    deleteEmailGroupResponseVersion :: Int64,
    deleteEmailGroupResponseResult :: Text,
    deleteEmailGroupResponseForcedRefresh :: Bool,
    deleteEmailGroupResponseShards :: AlertingShards,
    deleteEmailGroupResponseSeqNo :: Int64,
    deleteEmailGroupResponsePrimaryTerm :: Int64
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteEmailGroupResponse where
  parseJSON = withObject "DeleteEmailGroupResponse" $ \o ->
    DeleteEmailGroupResponse
      <$> o .: "_index"
      <*> o .: "_id"
      <*> o .: "_version"
      <*> o .: "result"
      <*> o .:? "forced_refresh" .!= False
      <*> o .: "_shards"
      <*> o .: "_seq_no"
      <*> o .: "_primary_term"

instance ToJSON DeleteEmailGroupResponse where
  toJSON DeleteEmailGroupResponse {..} =
    object
      [ "_index" .= deleteEmailGroupResponseIndex,
        "_id" .= deleteEmailGroupResponseId,
        "_version" .= deleteEmailGroupResponseVersion,
        "result" .= deleteEmailGroupResponseResult,
        "forced_refresh" .= deleteEmailGroupResponseForcedRefresh,
        "_shards" .= deleteEmailGroupResponseShards,
        "_seq_no" .= deleteEmailGroupResponseSeqNo,
        "_primary_term" .= deleteEmailGroupResponsePrimaryTerm
      ]

-- =========================================================================
-- Email account search: POST /_plugins/_alerting/destinations/email_accounts/_search
-- =========================================================================
--
-- The email account search endpoint exposes the email-account store as a
-- standard OpenSearch index, so the search body takes the standard query
-- DSL plus @from@ \/ @size@ \/ @sort@ and returns the standard search
-- envelope. Each hit's @_source@ is a bare 'EmailAccount' (the indexed
-- document source). Mirrors the 'MonitorsSearchQuery' /
-- 'SearchMonitorsResponse' pattern but with 'EmailAccount' sources.

-- | Optional query body for 'searchEmailAccounts'. The @from@ \/ @size@
-- pair is the standard OpenSearch pagination cursor; @sort@ is an opaque
-- 'Value' (the docs show @{"field.keyword": "desc"}@); @query@ is the
-- standard OpenSearch query DSL. Pass 'Nothing' to 'searchEmailAccounts'
-- (or 'defaultEmailAccountSearchQuery' to the body renderer) for the plain
-- empty-body @{}@ POST that returns the first page of all email accounts.
data EmailAccountSearchQuery = EmailAccountSearchQuery
  { emailAccountSearchQueryFrom :: Maybe Int,
    emailAccountSearchQuerySize :: Maybe Int,
    emailAccountSearchQuerySort :: Maybe Value,
    emailAccountSearchQueryQuery :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | The empty query: renders to @{}@ on the wire.
defaultEmailAccountSearchQuery :: EmailAccountSearchQuery
defaultEmailAccountSearchQuery = EmailAccountSearchQuery Nothing Nothing Nothing Nothing

instance ToJSON EmailAccountSearchQuery where
  toJSON EmailAccountSearchQuery {..} =
    omitNulls
      [ "from" .= emailAccountSearchQueryFrom,
        "size" .= emailAccountSearchQuerySize,
        "sort" .= emailAccountSearchQuerySort,
        "query" .= emailAccountSearchQueryQuery
      ]

instance FromJSON EmailAccountSearchQuery where
  parseJSON = withObject "EmailAccountSearchQuery" $ \o ->
    EmailAccountSearchQuery
      <$> o .:? "from"
      <*> o .:? "size"
      <*> o .:? "sort"
      <*> o .:? "query"

-- | A single hit in @hits.hits[]@ on an email account search response.
-- The typed fields mirror the standard search-hit envelope; the @_source@
-- is decoded as a bare 'EmailAccount'. The @sort@ field (present when a
-- sort is supplied in the query) is preserved as an opaque 'Value' in
-- 'emailAccountSearchHitSort' so callers can drive cursor-based
-- pagination.
data EmailAccountSearchHit = EmailAccountSearchHit
  { emailAccountSearchHitIndex :: Maybe Text,
    emailAccountSearchHitId :: Text,
    emailAccountSearchHitVersion :: Maybe Int64,
    emailAccountSearchHitSeqNo :: Maybe Int64,
    emailAccountSearchHitPrimaryTerm :: Maybe Int64,
    emailAccountSearchHitScore :: Maybe Double,
    emailAccountSearchHitSource :: EmailAccount,
    emailAccountSearchHitSort :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON EmailAccountSearchHit where
  parseJSON = withObject "EmailAccountSearchHit" $ \o ->
    EmailAccountSearchHit
      <$> o .:? "_index"
      <*> o .: "_id"
      <*> o .:? "_version"
      <*> o .:? "_seq_no"
      <*> o .:? "_primary_term"
      <*> o .:? "_score"
      <*> o .: "_source"
      <*> o .:? "sort"

instance ToJSON EmailAccountSearchHit where
  toJSON EmailAccountSearchHit {..} =
    omitNulls
      [ "_index" .= emailAccountSearchHitIndex,
        "_id" .= emailAccountSearchHitId,
        "_version" .= emailAccountSearchHitVersion,
        "_seq_no" .= emailAccountSearchHitSeqNo,
        "_primary_term" .= emailAccountSearchHitPrimaryTerm,
        "_score" .= emailAccountSearchHitScore,
        "_source" .= emailAccountSearchHitSource,
        "sort" .= emailAccountSearchHitSort
      ]

-- | Response envelope for 'searchEmailAccounts'. Reuses 'MonitorsTotal'
-- and 'MonitorsTotalRelation' for the @hits.total@ sub-object and
-- 'AlertingShards' for the @_shards@ sub-object (same wire shapes).
data SearchEmailAccountsResponse = SearchEmailAccountsResponse
  { searchEmailAccountsResponseTook :: Int64,
    searchEmailAccountsResponseTimedOut :: Bool,
    searchEmailAccountsResponseShards :: AlertingShards,
    searchEmailAccountsResponseTotal :: MonitorsTotal,
    searchEmailAccountsResponseMaxScore :: Maybe Double,
    searchEmailAccountsResponseHits :: [EmailAccountSearchHit]
  }
  deriving stock (Eq, Show)

instance FromJSON SearchEmailAccountsResponse where
  parseJSON = withObject "SearchEmailAccountsResponse" $ \o -> do
    hits <- o .: "hits"
    SearchEmailAccountsResponse
      <$> o .: "took"
      <*> o .: "timed_out"
      <*> o .: "_shards"
      <*> hits .: "total"
      <*> hits .:? "max_score"
      <*> hits .:? "hits" .!= []

instance ToJSON SearchEmailAccountsResponse where
  toJSON SearchEmailAccountsResponse {..} =
    object
      [ "took" .= searchEmailAccountsResponseTook,
        "timed_out" .= searchEmailAccountsResponseTimedOut,
        "_shards" .= searchEmailAccountsResponseShards,
        "hits"
          .= object
            [ "total" .= searchEmailAccountsResponseTotal,
              "max_score" .= searchEmailAccountsResponseMaxScore,
              "hits" .= searchEmailAccountsResponseHits
            ]
      ]

-- =========================================================================
-- Email group search: POST /_plugins/_alerting/destinations/email_groups/_search
-- =========================================================================
--
-- Wire-identical in shape to the email account search; the @_source@ of
-- each hit is a bare 'EmailGroup' instead.

-- | Optional query body for 'searchEmailGroups'. Same shape as
-- 'EmailAccountSearchQuery'. Pass 'Nothing' or
-- 'defaultEmailGroupSearchQuery' for the plain empty-body @{}@ POST.
data EmailGroupSearchQuery = EmailGroupSearchQuery
  { emailGroupSearchQueryFrom :: Maybe Int,
    emailGroupSearchQuerySize :: Maybe Int,
    emailGroupSearchQuerySort :: Maybe Value,
    emailGroupSearchQueryQuery :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | The empty query: renders to @{}@ on the wire.
defaultEmailGroupSearchQuery :: EmailGroupSearchQuery
defaultEmailGroupSearchQuery = EmailGroupSearchQuery Nothing Nothing Nothing Nothing

instance ToJSON EmailGroupSearchQuery where
  toJSON EmailGroupSearchQuery {..} =
    omitNulls
      [ "from" .= emailGroupSearchQueryFrom,
        "size" .= emailGroupSearchQuerySize,
        "sort" .= emailGroupSearchQuerySort,
        "query" .= emailGroupSearchQueryQuery
      ]

instance FromJSON EmailGroupSearchQuery where
  parseJSON = withObject "EmailGroupSearchQuery" $ \o ->
    EmailGroupSearchQuery
      <$> o .:? "from"
      <*> o .:? "size"
      <*> o .:? "sort"
      <*> o .:? "query"

-- | A single hit in @hits.hits[]@ on an email group search response.
-- Mirrors 'EmailAccountSearchHit' but with 'EmailGroup' source.
data EmailGroupSearchHit = EmailGroupSearchHit
  { emailGroupSearchHitIndex :: Maybe Text,
    emailGroupSearchHitId :: Text,
    emailGroupSearchHitVersion :: Maybe Int64,
    emailGroupSearchHitSeqNo :: Maybe Int64,
    emailGroupSearchHitPrimaryTerm :: Maybe Int64,
    emailGroupSearchHitScore :: Maybe Double,
    emailGroupSearchHitSource :: EmailGroup,
    emailGroupSearchHitSort :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON EmailGroupSearchHit where
  parseJSON = withObject "EmailGroupSearchHit" $ \o ->
    EmailGroupSearchHit
      <$> o .:? "_index"
      <*> o .: "_id"
      <*> o .:? "_version"
      <*> o .:? "_seq_no"
      <*> o .:? "_primary_term"
      <*> o .:? "_score"
      <*> o .: "_source"
      <*> o .:? "sort"

instance ToJSON EmailGroupSearchHit where
  toJSON EmailGroupSearchHit {..} =
    omitNulls
      [ "_index" .= emailGroupSearchHitIndex,
        "_id" .= emailGroupSearchHitId,
        "_version" .= emailGroupSearchHitVersion,
        "_seq_no" .= emailGroupSearchHitSeqNo,
        "_primary_term" .= emailGroupSearchHitPrimaryTerm,
        "_score" .= emailGroupSearchHitScore,
        "_source" .= emailGroupSearchHitSource,
        "sort" .= emailGroupSearchHitSort
      ]

-- | Response envelope for 'searchEmailGroups'. Reuses 'MonitorsTotal'
-- and 'AlertingShards'.
data SearchEmailGroupsResponse = SearchEmailGroupsResponse
  { searchEmailGroupsResponseTook :: Int64,
    searchEmailGroupsResponseTimedOut :: Bool,
    searchEmailGroupsResponseShards :: AlertingShards,
    searchEmailGroupsResponseTotal :: MonitorsTotal,
    searchEmailGroupsResponseMaxScore :: Maybe Double,
    searchEmailGroupsResponseHits :: [EmailGroupSearchHit]
  }
  deriving stock (Eq, Show)

instance FromJSON SearchEmailGroupsResponse where
  parseJSON = withObject "SearchEmailGroupsResponse" $ \o -> do
    hits <- o .: "hits"
    SearchEmailGroupsResponse
      <$> o .: "took"
      <*> o .: "timed_out"
      <*> o .: "_shards"
      <*> hits .: "total"
      <*> hits .:? "max_score"
      <*> hits .:? "hits" .!= []

instance ToJSON SearchEmailGroupsResponse where
  toJSON SearchEmailGroupsResponse {..} =
    object
      [ "took" .= searchEmailGroupsResponseTook,
        "timed_out" .= searchEmailGroupsResponseTimedOut,
        "_shards" .= searchEmailGroupsResponseShards,
        "hits"
          .= object
            [ "total" .= searchEmailGroupsResponseTotal,
              "max_score" .= searchEmailGroupsResponseMaxScore,
              "hits" .= searchEmailGroupsResponseHits
            ]
      ]

-- =========================================================================
-- Findings search: GET /_plugins/_alerting/findings/_search
-- =========================================================================
--
-- The findings search endpoint queries the
-- @.opensearch-alerting-finding*@ index for document-level monitor
-- findings. Unlike the monitor\/email-account\/email-group search
-- endpoints (which take a POST body with the standard query DSL), the
-- findings search is a GET with query-string parameters only. The
-- response carries a @total_findings@ count and a list of finding
-- objects. The OpenSearch docs
-- (<https://docs.opensearch.org/2.18/observing-your-data/alerting/api/#search-the-findings-index>)
-- document the query parameters but do not show a full finding response
-- example, so the findings list is kept as an opaque aeson 'Value' to
-- avoid guessing at an under-documented schema.

-- | Query-string parameters accepted by
-- @GET /_plugins/_alerting/findings/_search@. Every field is optional;
-- 'defaultFindingsSearchOptions' produces an empty parameter list,
-- reproducing the plain no-arg GET that returns all findings. The
-- server-side defaults are: @sortString=id@, @sortOrder=asc@,
-- @size=unlimited@, @startIndex=0@, @searchString=""@.
data FindingsSearchOptions = FindingsSearchOptions
  { findingsSearchOptionsFindingId :: Maybe Text,
    findingsSearchOptionsSortString :: Maybe Text,
    findingsSearchOptionsSortOrder :: Maybe DestinationSortOrder,
    findingsSearchOptionsSize :: Maybe Natural,
    findingsSearchOptionsStartIndex :: Maybe Natural,
    findingsSearchOptionsSearchString :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The empty options record -- no query parameters.
defaultFindingsSearchOptions :: FindingsSearchOptions
defaultFindingsSearchOptions =
  FindingsSearchOptions
    { findingsSearchOptionsFindingId = Nothing,
      findingsSearchOptionsSortString = Nothing,
      findingsSearchOptionsSortOrder = Nothing,
      findingsSearchOptionsSize = Nothing,
      findingsSearchOptionsStartIndex = Nothing,
      findingsSearchOptionsSearchString = Nothing
    }

-- | Render a 'FindingsSearchOptions' to the query-string pairs accepted
-- by the findings search endpoint. Fields set to 'Nothing' are omitted.
findingsSearchOptionsParams :: FindingsSearchOptions -> [(Text, Maybe Text)]
findingsSearchOptionsParams FindingsSearchOptions {..} =
  catMaybes
    [ ("findingId",) . Just <$> findingsSearchOptionsFindingId,
      ("sortString",) . Just <$> findingsSearchOptionsSortString,
      ("sortOrder",) . Just . destinationSortOrderText <$> findingsSearchOptionsSortOrder,
      ("size",) . Just . tshow <$> findingsSearchOptionsSize,
      ("startIndex",) . Just . tshow <$> findingsSearchOptionsStartIndex,
      ("searchString",) . Just <$> findingsSearchOptionsSearchString
    ]

-- | Response shape for
-- @GET /_plugins/_alerting/findings/_search@. @totalFindings@ is the
-- total hit count; @findings@ is the list of finding objects, kept as an
-- opaque aeson 'Value' because the docs do not document the full finding
-- schema. Mirrors the pragmatic-typing precedent (typed shell + opaque
-- variable payload).
data SearchFindingsResponse = SearchFindingsResponse
  { searchFindingsResponseTotalFindings :: Int,
    searchFindingsResponseFindings :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON SearchFindingsResponse where
  parseJSON = withObject "SearchFindingsResponse" $ \o ->
    SearchFindingsResponse
      <$> o .:? "total_findings" .!= 0
      <*> o .:? "findings" .!= Null

instance ToJSON SearchFindingsResponse where
  toJSON SearchFindingsResponse {..} =
    object
      [ "total_findings" .= searchFindingsResponseTotalFindings,
        "findings" .= searchFindingsResponseFindings
      ]

-- =========================================================================
-- Comments API: POST/PUT/GET/DELETE /_plugins/_alerting/comments[/{id}]
-- =========================================================================
--
-- The comments API provides CRUD over comment documents associated with
-- alert entities. Comments are stored in a
-- @.opensearch-alerting-comments-history-*@ index. Each comment carries
-- an @entity_id@ (the alert id), @entity_type@ (documented as @"alert"@),
-- the @content@ text, timestamps (@created_time@,
-- @last_updated_time@), and the @user@ who created it. See
-- <https://docs.opensearch.org/2.18/observing-your-data/alerting/api/#create-comment>.

-- | The server-assigned identifier of a comment. Wraps 'Text' so it
-- round-trips as a bare JSON string but stays distinct from the other
-- alerting ids at the type level.
newtype CommentId = CommentId {unCommentId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | A comment document. @entityType@ is typed as 'Text' (the docs only
-- show @"alert"@ but the field name implies extensibility). @user@ is
-- also 'Text' (the docs show a bare username string, not the rich user
-- object used by 'Destination'). The full original object is captured in
-- 'commentOther' so any forward-compat key round-trips losslessly.
data Comment = Comment
  { commentEntityId :: Text,
    commentEntityType :: Text,
    commentContent :: Text,
    commentCreatedTime :: Maybe Int64,
    commentLastUpdatedTime :: Maybe Int64,
    commentUser :: Maybe Text,
    commentOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON Comment where
  parseJSON = withObject "Comment" $ \o -> do
    commentEntityId <- o .: "entity_id"
    commentEntityType <- o .: "entity_type"
    commentContent <- o .: "content"
    commentCreatedTime <- o .:? "created_time"
    commentLastUpdatedTime <- o .:? "last_updated_time"
    commentUser <- o .:? "user"
    pure Comment {commentOther = Object o, ..}

instance ToJSON Comment where
  toJSON c =
    case commentOther c of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "entity_id" .= commentEntityId c,
          "entity_type" .= commentEntityType c,
          "content" .= commentContent c,
          "created_time" .= commentCreatedTime c,
          "last_updated_time" .= commentLastUpdatedTime c,
          "user" .= commentUser c
        ]

-- | Request body for 'createComment'. @content@ is the comment text.
newtype CreateCommentRequest = CreateCommentRequest
  { createCommentRequestContent :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON CreateCommentRequest where
  toJSON CreateCommentRequest {..} =
    object ["content" .= createCommentRequestContent]

instance FromJSON CreateCommentRequest where
  parseJSON = withObject "CreateCommentRequest" $ \o ->
    CreateCommentRequest <$> o .: "content"

-- | Request body for 'updateComment'. Same shape as
-- 'CreateCommentRequest'.
newtype UpdateCommentRequest = UpdateCommentRequest
  { updateCommentRequestContent :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateCommentRequest where
  toJSON UpdateCommentRequest {..} =
    object ["content" .= updateCommentRequestContent]

instance FromJSON UpdateCommentRequest where
  parseJSON = withObject "UpdateCommentRequest" $ \o ->
    UpdateCommentRequest <$> o .: "content"

-- | Response wrapper for @POST@ and @PUT@ on
-- @/_plugins/_alerting/comments[/{id}]@. Carries the indexing metadata
-- alongside the persisted comment. Mirrors 'MonitorResponse' /
-- 'EmailAccountResponse' but without @_version@ (the docs do not show
-- a @_version@ field on comment responses).
data CommentResponse = CommentResponse
  { commentResponseId :: Text,
    commentResponseSeqNo :: Int64,
    commentResponsePrimaryTerm :: Int64,
    commentResponseComment :: Comment
  }
  deriving stock (Eq, Show)

instance FromJSON CommentResponse where
  parseJSON = withObject "CommentResponse" $ \o ->
    CommentResponse
      <$> o .: "_id"
      <*> o .: "_seq_no"
      <*> o .: "_primary_term"
      <*> o .: "comment"

instance ToJSON CommentResponse where
  toJSON CommentResponse {..} =
    object
      [ "_id" .= commentResponseId,
        "_seq_no" .= commentResponseSeqNo,
        "_primary_term" .= commentResponsePrimaryTerm,
        "comment" .= commentResponseComment
      ]

-- | Optional query body for 'searchComments'. The @from@ \/ @size@
-- pair is the standard OpenSearch pagination cursor; @sort@ is an opaque
-- 'Value'; @query@ is the standard OpenSearch query DSL. Pass 'Nothing'
-- or 'defaultCommentSearchQuery' for the plain empty-body @{}@ request.
data CommentSearchQuery = CommentSearchQuery
  { commentSearchQueryFrom :: Maybe Int,
    commentSearchQuerySize :: Maybe Int,
    commentSearchQuerySort :: Maybe Value,
    commentSearchQueryQuery :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | The empty query: renders to @{}@ on the wire.
defaultCommentSearchQuery :: CommentSearchQuery
defaultCommentSearchQuery = CommentSearchQuery Nothing Nothing Nothing Nothing

instance ToJSON CommentSearchQuery where
  toJSON CommentSearchQuery {..} =
    omitNulls
      [ "from" .= commentSearchQueryFrom,
        "size" .= commentSearchQuerySize,
        "sort" .= commentSearchQuerySort,
        "query" .= commentSearchQueryQuery
      ]

instance FromJSON CommentSearchQuery where
  parseJSON = withObject "CommentSearchQuery" $ \o ->
    CommentSearchQuery
      <$> o .:? "from"
      <*> o .:? "size"
      <*> o .:? "sort"
      <*> o .:? "query"

-- | A single hit in @hits.hits[]@ on a comment search response. The
-- typed fields mirror the standard search-hit envelope; the @_source@ is
-- decoded as a bare 'Comment'.
data CommentSearchHit = CommentSearchHit
  { commentSearchHitIndex :: Maybe Text,
    commentSearchHitId :: Text,
    commentSearchHitVersion :: Maybe Int64,
    commentSearchHitSeqNo :: Maybe Int64,
    commentSearchHitPrimaryTerm :: Maybe Int64,
    commentSearchHitScore :: Maybe Double,
    commentSearchHitSource :: Comment
  }
  deriving stock (Eq, Show)

instance FromJSON CommentSearchHit where
  parseJSON = withObject "CommentSearchHit" $ \o ->
    CommentSearchHit
      <$> o .:? "_index"
      <*> o .: "_id"
      <*> o .:? "_version"
      <*> o .:? "_seq_no"
      <*> o .:? "_primary_term"
      <*> o .:? "_score"
      <*> o .: "_source"

instance ToJSON CommentSearchHit where
  toJSON CommentSearchHit {..} =
    omitNulls
      [ "_index" .= commentSearchHitIndex,
        "_id" .= commentSearchHitId,
        "_version" .= commentSearchHitVersion,
        "_seq_no" .= commentSearchHitSeqNo,
        "_primary_term" .= commentSearchHitPrimaryTerm,
        "_score" .= commentSearchHitScore,
        "_source" .= commentSearchHitSource
      ]

-- | Response envelope for 'searchComments'. Reuses 'MonitorsTotal' and
-- 'AlertingShards'.
data SearchCommentsResponse = SearchCommentsResponse
  { searchCommentsResponseTook :: Int64,
    searchCommentsResponseTimedOut :: Bool,
    searchCommentsResponseShards :: AlertingShards,
    searchCommentsResponseTotal :: MonitorsTotal,
    searchCommentsResponseMaxScore :: Maybe Double,
    searchCommentsResponseHits :: [CommentSearchHit]
  }
  deriving stock (Eq, Show)

instance FromJSON SearchCommentsResponse where
  parseJSON = withObject "SearchCommentsResponse" $ \o -> do
    hits <- o .: "hits"
    SearchCommentsResponse
      <$> o .: "took"
      <*> o .: "timed_out"
      <*> o .: "_shards"
      <*> hits .: "total"
      <*> hits .:? "max_score"
      <*> hits .:? "hits" .!= []

instance ToJSON SearchCommentsResponse where
  toJSON SearchCommentsResponse {..} =
    object
      [ "took" .= searchCommentsResponseTook,
        "timed_out" .= searchCommentsResponseTimedOut,
        "_shards" .= searchCommentsResponseShards,
        "hits"
          .= object
            [ "total" .= searchCommentsResponseTotal,
              "max_score" .= searchCommentsResponseMaxScore,
              "hits" .= searchCommentsResponseHits
            ]
      ]

-- | Response shape for @DELETE /_plugins/_alerting/comments/{id}@.
-- Minimal: just the @_id@ of the deleted comment.
newtype DeleteCommentResponse = DeleteCommentResponse
  { deleteCommentResponseId :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteCommentResponse where
  parseJSON = withObject "DeleteCommentResponse" $ \o ->
    DeleteCommentResponse <$> o .: "_id"

instance ToJSON DeleteCommentResponse where
  toJSON DeleteCommentResponse {..} =
    object ["_id" .= deleteCommentResponseId]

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
