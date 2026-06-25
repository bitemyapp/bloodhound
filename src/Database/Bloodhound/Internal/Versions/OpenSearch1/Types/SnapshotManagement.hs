{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.OpenSearch1.Types.SnapshotManagement where

import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- $overview
--
-- The OpenSearch Snapshot Management (SM) plugin runs snapshot creation and
-- deletion on a schedule. Policies live under
-- @\/_plugins\/_sm\/policies\/{policy_name}@ and carry:
--
-- 1. A user-supplied body ('SMPolicyBody') sent on @POST@\/@PUT@ — no
--    @name@, no @schema_version@, no @enabled_time@: the server injects
--    those.
-- 2. A server-augmented policy ('SMPolicy') returned on @GET@ and inside
--    the @sm_policy@ wrapper of @POST@\/@PUT@ responses — the body fields
--    plus @name@, @schema_version@, @schedule@, @enabled_time@,
--    @last_updated_time@.
--
-- The SM plugin was introduced in OpenSearch 2.1. The path is identical
-- across OS 2.x and OS 3.x; the only behavioural delta is that @creation@
-- becomes optional in OpenSearch 3.3+. We model it as 'Maybe' throughout.
--
-- See <https://docs.opensearch.org/3.7/tuning-your-cluster/availability-and-recovery/snapshots/sm-api/>

-- =========================================================================
-- Newtypes
-- =========================================================================

-- | 'SMPolicyName' identifies an SM policy in the URL path
-- @\/_plugins\/_sm\/policies\/{policy_name}@. Wraps 'Text' so it round-trips
-- through JSON as a bare string but is distinct at the Haskell type level.
newtype SMPolicyName = SMPolicyName {unSMPolicyName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- =========================================================================
-- Cron and schedules
-- =========================================================================

-- | A cron expression plus its timezone. Used inside 'SMCreation' and
-- 'SMDeletion' schedules. The timezone is a Java TimeZone ID
-- (e.g. @"UTC"@, @"America/Los_Angeles"@).
data SMCron = SMCron
  { smCronExpression :: Text,
    smCronTimezone :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON SMCron where
  parseJSON = withObject "SMCron" $ \o ->
    SMCron <$> o .: "expression" <*> o .: "timezone"

instance ToJSON SMCron where
  toJSON SMCron {..} =
    object
      [ "expression" .= smCronExpression,
        "timezone" .= smCronTimezone
      ]

-- | The user-facing schedule (a cron block). The Job Scheduler plugin also
-- emits an @interval@ form on responses ('SMJobSchedulerInterval'); the two
-- are mutually exclusive on the wire.
data SMSchedule = SMSchedule
  { smScheduleCron :: Maybe SMCron,
    smScheduleInterval :: Maybe SMJobSchedulerInterval
  }
  deriving stock (Eq, Show)

instance FromJSON SMSchedule where
  parseJSON = withObject "SMSchedule" $ \o -> do
    smScheduleCron <- o .:? "cron"
    smScheduleInterval <- o .:? "interval"
    return SMSchedule {..}

instance ToJSON SMSchedule where
  toJSON SMSchedule {..} =
    omitNulls
      [ "cron" .= smScheduleCron,
        "interval" .= smScheduleInterval
      ]

-- | Server-populated Job Scheduler @interval@ block, emitted in
-- 'SMPolicy'.'smPolicySchedule'. The @unit@ is a Java enum string
-- (e.g. @"Minutes"@, @"Hours"@).
data SMJobSchedulerInterval = SMJobSchedulerInterval
  { smJobSchedulerIntervalStartTime :: Maybe Int,
    smJobSchedulerIntervalPeriod :: Maybe Int,
    smJobSchedulerIntervalUnit :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SMJobSchedulerInterval where
  parseJSON = withObject "SMJobSchedulerInterval" $ \o -> do
    smJobSchedulerIntervalStartTime <- o .:? "start_time"
    smJobSchedulerIntervalPeriod <- o .:? "period"
    smJobSchedulerIntervalUnit <- o .:? "unit"
    return SMJobSchedulerInterval {..}

instance ToJSON SMJobSchedulerInterval where
  toJSON SMJobSchedulerInterval {..} =
    omitNulls
      [ "start_time" .= smJobSchedulerIntervalStartTime,
        "period" .= smJobSchedulerIntervalPeriod,
        "unit" .= smJobSchedulerIntervalUnit
      ]

-- =========================================================================
-- Creation and deletion config
-- =========================================================================

-- | Snapshot creation config. @creation.schedule.cron@ is required by the
-- server on OS < 3.3 when the @creation@ block is present; @time_limit@
-- is an optional duration like @"1h"@.
data SMCreation = SMCreation
  { smCreationSchedule :: Maybe SMSchedule,
    smCreationTimeLimit :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SMCreation where
  parseJSON = withObject "SMCreation" $ \o -> do
    smCreationSchedule <- o .:? "schedule"
    smCreationTimeLimit <- o .:? "time_limit"
    return SMCreation {..}

instance ToJSON SMCreation where
  toJSON SMCreation {..} =
    omitNulls
      [ "schedule" .= smCreationSchedule,
        "time_limit" .= smCreationTimeLimit
      ]

-- | Snapshot retention conditions. @max_age@ is a duration like @"7d"@;
-- @max_count@ / @min_count@ are integers (the server defaults @min_count@
-- to @1@ when omitted).
data SMDeleteCondition = SMDeleteCondition
  { smDeleteConditionMaxAge :: Maybe Text,
    smDeleteConditionMaxCount :: Maybe Int,
    smDeleteConditionMinCount :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON SMDeleteCondition where
  parseJSON = withObject "SMDeleteCondition" $ \o -> do
    smDeleteConditionMaxAge <- o .:? "max_age"
    smDeleteConditionMaxCount <- o .:? "max_count"
    smDeleteConditionMinCount <- o .:? "min_count"
    return SMDeleteCondition {..}

instance ToJSON SMDeleteCondition where
  toJSON SMDeleteCondition {..} =
    omitNulls
      [ "max_age" .= smDeleteConditionMaxAge,
        "max_count" .= smDeleteConditionMaxCount,
        "min_count" .= smDeleteConditionMinCount
      ]

-- | Snapshot deletion config. @deletion.schedule@ defaults to
-- 'SMCreation'.'smCreationSchedule' when omitted on the request.
data SMDeletion = SMDeletion
  { smDeletionSchedule :: Maybe SMSchedule,
    smDeletionTimeLimit :: Maybe Text,
    smDeletionCondition :: Maybe SMDeleteCondition,
    smDeletionSnapshotPattern :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SMDeletion where
  parseJSON = withObject "SMDeletion" $ \o -> do
    smDeletionSchedule <- o .:? "schedule"
    smDeletionTimeLimit <- o .:? "time_limit"
    -- See 'SMDeleteCondition': the JSON examples use the key @condition@,
    -- the parameter table documents @delete_condition@. Accept both,
    -- preferring @condition@ when both are present; emit @condition@ on
    -- encode. We use 'KM.lookup' rather than @(.:?) <|> (.:?)@ because
    -- @(.:?)@ succeeds with 'Nothing' (rather than failing) when the key
    -- is absent, so the alternative would never trigger.
    let mRawCondition = KM.lookup "condition" o <|> KM.lookup "delete_condition" o
    smDeletionCondition <- traverse parseJSON mRawCondition
    smDeletionSnapshotPattern <- o .:? "snapshot_pattern"
    return SMDeletion {..}

instance ToJSON SMDeletion where
  toJSON SMDeletion {..} =
    omitNulls
      [ "schedule" .= smDeletionSchedule,
        "time_limit" .= smDeletionTimeLimit,
        "condition" .= smDeletionCondition,
        "snapshot_pattern" .= smDeletionSnapshotPattern
      ]

-- =========================================================================
-- snapshot_config (passthrough to Create Snapshot API)
-- =========================================================================

-- | The @snapshot_config@ block is forwarded verbatim to the snapshot
-- Create API. The SM docs document a typed subset; we model the typed
-- subset and stash any extras in 'smSnapshotConfigExtras'.
--
-- /Documentation inconsistency:/ the docs type @ignore_unavailable@,
-- @include_global_state@, and @partial@ as Booleans, but every verbatim
-- example encodes them as the strings @"true"@ / @"false"@. We accept
-- both on decode (see 'parseLenientBool') and emit native Booleans on
-- encode.
data SMSnapshotConfig = SMSnapshotConfig
  { smSnapshotConfigRepository :: Maybe Text,
    smSnapshotConfigIndices :: Maybe Text,
    smSnapshotConfigDateFormat :: Maybe Text,
    smSnapshotConfigDateFormatTimezone :: Maybe Text,
    smSnapshotConfigTimezone :: Maybe Text,
    smSnapshotConfigIgnoreUnavailable :: Maybe Bool,
    smSnapshotConfigIncludeGlobalState :: Maybe Bool,
    smSnapshotConfigPartial :: Maybe Bool,
    smSnapshotConfigMetadata :: Maybe (Map.Map Text Value),
    smSnapshotConfigExtras :: Maybe (KM.KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON SMSnapshotConfig where
  parseJSON = withObject "SMSnapshotConfig" $ \o -> do
    smSnapshotConfigRepository <- o .:? "repository"
    smSnapshotConfigIndices <- o .:? "indices"
    smSnapshotConfigDateFormat <- o .:? "date_format"
    smSnapshotConfigDateFormatTimezone <- o .:? "date_format_timezone"
    smSnapshotConfigTimezone <- o .:? "timezone"
    smSnapshotConfigIgnoreUnavailable <- o .:? "ignore_unavailable" >>= traverse parseLenientBool
    smSnapshotConfigIncludeGlobalState <- o .:? "include_global_state" >>= traverse parseLenientBool
    smSnapshotConfigPartial <- o .:? "partial" >>= traverse parseLenientBool
    smSnapshotConfigMetadata <- o .:? "metadata"
    let knownKeys =
          [ "repository",
            "indices",
            "date_format",
            "date_format_timezone",
            "timezone",
            "ignore_unavailable",
            "include_global_state",
            "partial",
            "metadata"
          ]
        extras = deleteSeveral (fmap fromString knownKeys) o
    smSnapshotConfigExtras <-
      if null extras then pure Nothing else pure (Just extras)
    return SMSnapshotConfig {..}

instance ToJSON SMSnapshotConfig where
  toJSON SMSnapshotConfig {..} =
    let knownPairs =
          catMaybes
            [ ("repository" .=) <$> smSnapshotConfigRepository,
              ("indices" .=) <$> smSnapshotConfigIndices,
              ("date_format" .=) <$> smSnapshotConfigDateFormat,
              ("date_format_timezone" .=) <$> smSnapshotConfigDateFormatTimezone,
              ("timezone" .=) <$> smSnapshotConfigTimezone,
              ("ignore_unavailable" .=) <$> smSnapshotConfigIgnoreUnavailable,
              ("include_global_state" .=) <$> smSnapshotConfigIncludeGlobalState,
              ("partial" .=) <$> smSnapshotConfigPartial,
              ("metadata" .=) <$> smSnapshotConfigMetadata
            ]
        extraPairs = maybe [] KM.toList smSnapshotConfigExtras
     in object (knownPairs <> extraPairs)

-- | Parse a Bool that may arrive as a native Bool or as the strings
-- @"true"@ / @"false"@ (case-insensitive). The SM plugin's @snapshot_config@
-- block is forwarded verbatim to the snapshot Create API, which historically
-- accepts both representations for @ignore_unavailable@,
-- @include_global_state@, and @partial@.
parseLenientBool :: Value -> Parser Bool
parseLenientBool (Bool b) = pure b
parseLenientBool (String s)
  | T.toLower s == "true" = pure True
  | T.toLower s == "false" = pure False
parseLenientBool v =
  fail $
    "Expected Bool or \"true\"/\"false\" string, got: " <> show v

-- =========================================================================
-- notification
-- =========================================================================

data SMNotificationChannel = SMNotificationChannel
  { smNotificationChannelId :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON SMNotificationChannel where
  parseJSON = withObject "SMNotificationChannel" $ \o ->
    SMNotificationChannel <$> o .: "id"

instance ToJSON SMNotificationChannel where
  toJSON SMNotificationChannel {..} =
    object ["id" .= smNotificationChannelId]

-- | Which SM events trigger a notification. All fields default per the
-- docs: @creation@=@true@, the rest @false@.
data SMNotificationConditions = SMNotificationConditions
  { smNotificationConditionsCreation :: Maybe Bool,
    smNotificationConditionsDeletion :: Maybe Bool,
    smNotificationConditionsFailure :: Maybe Bool,
    smNotificationConditionsTimeLimitExceeded :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON SMNotificationConditions where
  parseJSON = withObject "SMNotificationConditions" $ \o -> do
    smNotificationConditionsCreation <- o .:? "creation"
    smNotificationConditionsDeletion <- o .:? "deletion"
    smNotificationConditionsFailure <- o .:? "failure"
    smNotificationConditionsTimeLimitExceeded <- o .:? "time_limit_exceeded"
    return SMNotificationConditions {..}

instance ToJSON SMNotificationConditions where
  toJSON SMNotificationConditions {..} =
    omitNulls
      [ "creation" .= smNotificationConditionsCreation,
        "deletion" .= smNotificationConditionsDeletion,
        "failure" .= smNotificationConditionsFailure,
        "time_limit_exceeded" .= smNotificationConditionsTimeLimitExceeded
      ]

data SMNotification = SMNotification
  { smNotificationChannel :: Maybe SMNotificationChannel,
    smNotificationConditions :: Maybe SMNotificationConditions
  }
  deriving stock (Eq, Show)

instance FromJSON SMNotification where
  parseJSON = withObject "SMNotification" $ \o -> do
    smNotificationChannel <- o .:? "channel"
    smNotificationConditions <- o .:? "conditions"
    return SMNotification {..}

instance ToJSON SMNotification where
  toJSON SMNotification {..} =
    omitNulls
      [ "channel" .= smNotificationChannel,
        "conditions" .= smNotificationConditions
      ]

-- =========================================================================
-- Request body and server-augmented policy
-- =========================================================================

-- | The user-supplied policy body sent on @POST@\/@PUT. Carries only
-- fields the client supplies; the server injects @name@,
-- @schema_version@, @schedule@, @enabled_time@, @last_updated_time@.
data SMPolicyBody = SMPolicyBody
  { smPolicyBodyDescription :: Maybe Text,
    smPolicyBodyEnabled :: Maybe Bool,
    smPolicyBodyCreation :: Maybe SMCreation,
    smPolicyBodyDeletion :: Maybe SMDeletion,
    smPolicyBodySnapshotConfig :: Maybe SMSnapshotConfig,
    smPolicyBodyNotification :: Maybe SMNotification
  }
  deriving stock (Eq, Show)

instance FromJSON SMPolicyBody where
  parseJSON = withObject "SMPolicyBody" $ \o -> do
    smPolicyBodyDescription <- o .:? "description"
    smPolicyBodyEnabled <- o .:? "enabled"
    smPolicyBodyCreation <- o .:? "creation"
    smPolicyBodyDeletion <- o .:? "deletion"
    smPolicyBodySnapshotConfig <- o .:? "snapshot_config"
    smPolicyBodyNotification <- o .:? "notification"
    return SMPolicyBody {..}

instance ToJSON SMPolicyBody where
  toJSON SMPolicyBody {..} =
    omitNulls
      [ "description" .= smPolicyBodyDescription,
        "enabled" .= smPolicyBodyEnabled,
        "creation" .= smPolicyBodyCreation,
        "deletion" .= smPolicyBodyDeletion,
        "snapshot_config" .= smPolicyBodySnapshotConfig,
        "notification" .= smPolicyBodyNotification
      ]

-- | A server-augmented SM policy — the body fields plus the
-- server-injected @name@, @schema_version@, @schedule@, @enabled_time@,
-- @last_updated_time@. This is the shape that lives inside the @sm_policy@
-- wrapper of every SM response.
data SMPolicy = SMPolicy
  { smPolicyBody :: SMPolicyBody,
    smPolicyName :: Maybe Text,
    smPolicySchemaVersion :: Maybe Int,
    smPolicySchedule :: Maybe SMSchedule,
    smPolicyEnabledTime :: Maybe Int,
    smPolicyLastUpdatedTime :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON SMPolicy where
  parseJSON v = do
    body <- parseJSON v
    withObject
      "SMPolicy"
      ( \o -> do
          smPolicyName <- o .:? "name"
          smPolicySchemaVersion <- o .:? "schema_version"
          smPolicySchedule <- o .:? "schedule"
          smPolicyEnabledTime <- o .:? "enabled_time"
          smPolicyLastUpdatedTime <- o .:? "last_updated_time"
          return SMPolicy {smPolicyBody = body, ..}
      )
      v

instance ToJSON SMPolicy where
  toJSON SMPolicy {..} =
    let bodyPairs = case toJSON smPolicyBody of
          Object o -> KM.toList o
          _ -> []
        serverPairs =
          catMaybes
            [ ("name" .=) <$> smPolicyName,
              ("schema_version" .=) <$> smPolicySchemaVersion,
              ("schedule" .=) <$> smPolicySchedule,
              ("enabled_time" .=) <$> smPolicyEnabledTime,
              ("last_updated_time" .=) <$> smPolicyLastUpdatedTime
            ]
     in object (serverPairs <> bodyPairs)

-- =========================================================================
-- Envelopes
-- =========================================================================

-- | Response of @POST@\/@PUT@\/@GET /_plugins/_sm/policies/{policy_name}@.
-- The standard document-write envelope (@_id@, @_version@, @_seq_no@,
-- @_primary_term@) wrapping a single @sm_policy@ object. The Create and
-- Update operations share this shape; Get returns it without modification.
data SMPolicyResponse = SMPolicyResponse
  { smPolicyResponseId :: Maybe Text,
    smPolicyResponseVersion :: Maybe Int,
    smPolicyResponseSeqNo :: Maybe Int,
    smPolicyResponsePrimaryTerm :: Maybe Int,
    smPolicyResponseSMPolicy :: Maybe SMPolicy
  }
  deriving stock (Eq, Show)

instance FromJSON SMPolicyResponse where
  parseJSON = withObject "SMPolicyResponse" $ \o -> do
    smPolicyResponseId <- o .:? "_id"
    smPolicyResponseVersion <- o .:? "_version"
    smPolicyResponseSeqNo <- o .:? "_seq_no"
    smPolicyResponsePrimaryTerm <- o .:? "_primary_term"
    rawPolicy <- o .:? "sm_policy"
    smPolicyResponseSMPolicy <- traverse parseJSON rawPolicy
    return SMPolicyResponse {..}

instance ToJSON SMPolicyResponse where
  toJSON SMPolicyResponse {..} =
    omitNulls $
      catMaybes
        [ ("_id" .=) <$> smPolicyResponseId,
          ("_version" .=) <$> smPolicyResponseVersion,
          ("_seq_no" .=) <$> smPolicyResponseSeqNo,
          ("_primary_term" .=) <$> smPolicyResponsePrimaryTerm,
          ("sm_policy" .=) <$> smPolicyResponseSMPolicy
        ]

-- | Response of @GET /_plugins/_sm/policies@. The SM docs do not give a
-- verbatim example for the list-all variant; we model the conventional
-- OpenSearch shape @\{"policies": [ ... ]\}@ where each entry is a
-- 'SMPolicy' (the same object that lives inside the single-policy
-- @sm_policy@ wrapper). Verify against a live cluster if exact-shape
-- correctness matters.
newtype GetSMPoliciesResponse = GetSMPoliciesResponse
  { getSMPoliciesResponsePolicies :: [SMPolicy]
  }
  deriving stock (Eq, Show)

instance FromJSON GetSMPoliciesResponse where
  parseJSON = withObject "GetSMPoliciesResponse" $ \o ->
    GetSMPoliciesResponse <$> (o .:? "policies" .!= [])

instance ToJSON GetSMPoliciesResponse where
  toJSON r = object ["policies" .= getSMPoliciesResponsePolicies r]

-- | Query parameters for @GET /_plugins/_sm/policies@.
data GetSMPoliciesQuery = GetSMPoliciesQuery
  { getSMPoliciesQueryFrom :: Maybe Int,
    getSMPoliciesQuerySize :: Maybe Int,
    getSMPoliciesQuerySortField :: Maybe Text,
    getSMPoliciesQuerySortOrder :: Maybe Text,
    getSMPoliciesQueryQueryString :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The empty query — no pagination, sort, or filter.
defaultGetSMPoliciesQuery :: GetSMPoliciesQuery
defaultGetSMPoliciesQuery =
  GetSMPoliciesQuery
    { getSMPoliciesQueryFrom = Nothing,
      getSMPoliciesQuerySize = Nothing,
      getSMPoliciesQuerySortField = Nothing,
      getSMPoliciesQuerySortOrder = Nothing,
      getSMPoliciesQueryQueryString = Nothing
    }

-- | Render a 'GetSMPoliciesQuery' to the query-string pairs expected by
-- @GET /_plugins/_sm/policies@. Empty fields are omitted so the default
-- query renders to no query string at all.
getSMPoliciesQueryParams :: GetSMPoliciesQuery -> [(Text, Maybe Text)]
getSMPoliciesQueryParams GetSMPoliciesQuery {..} =
  catMaybes
    [ ("from",) . Just . showText <$> getSMPoliciesQueryFrom,
      ("size",) . Just . showText <$> getSMPoliciesQuerySize,
      ("sortField",) . Just <$> getSMPoliciesQuerySortField,
      ("sortOrder",) . Just <$> getSMPoliciesQuerySortOrder,
      ("queryString",) . Just <$> getSMPoliciesQueryQueryString
    ]

-- | Response of @DELETE /_plugins/_sm/policies/{policy_name}@. The standard
-- OpenSearch document-delete envelope (SM policies are stored as documents
-- in @.opendistro-ism-config@).
data DeleteSMPolicyResponse = DeleteSMPolicyResponse
  { deleteSMPolicyResponseIndex :: Maybe Text,
    deleteSMPolicyResponseId :: Maybe Text,
    deleteSMPolicyResponseVersion :: Maybe Int,
    deleteSMPolicyResponseResult :: Maybe Text,
    deleteSMPolicyResponseForcedRefresh :: Maybe Bool,
    deleteSMPolicyResponseSeqNo :: Maybe Int,
    deleteSMPolicyResponsePrimaryTerm :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteSMPolicyResponse where
  parseJSON = withObject "DeleteSMPolicyResponse" $ \o -> do
    deleteSMPolicyResponseIndex <- o .:? "_index"
    deleteSMPolicyResponseId <- o .:? "_id"
    deleteSMPolicyResponseVersion <- o .:? "_version"
    deleteSMPolicyResponseResult <- o .:? "result"
    deleteSMPolicyResponseForcedRefresh <- o .:? "forced_refresh"
    deleteSMPolicyResponseSeqNo <- o .:? "_seq_no"
    deleteSMPolicyResponsePrimaryTerm <- o .:? "_primary_term"
    return DeleteSMPolicyResponse {..}

instance ToJSON DeleteSMPolicyResponse where
  toJSON DeleteSMPolicyResponse {..} =
    omitNulls
      [ "_index" .= deleteSMPolicyResponseIndex,
        "_id" .= deleteSMPolicyResponseId,
        "_version" .= deleteSMPolicyResponseVersion,
        "result" .= deleteSMPolicyResponseResult,
        "forced_refresh" .= deleteSMPolicyResponseForcedRefresh,
        "_seq_no" .= deleteSMPolicyResponseSeqNo,
        "_primary_term" .= deleteSMPolicyResponsePrimaryTerm
      ]

-- =========================================================================
-- Explain
-- =========================================================================

-- | Per-execution info inside 'SMExplainWorkflow'. Only present after at
-- least one execution cycle. @status@ is one of @IN_PROGRESS@, @SUCCESS@,
-- @RETRYING@, @FAILED@, @TIME_LIMIT_EXCEEDED@. The @info.cause@ field is
-- present only on failures.
data SMExplainExecution = SMExplainExecution
  { smExplainExecutionStatus :: Maybe Text,
    smExplainExecutionStartTime :: Maybe Int,
    smExplainExecutionEndTime :: Maybe Int,
    smExplainExecutionInfoMessage :: Maybe Text,
    smExplainExecutionInfoCause :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SMExplainExecution where
  parseJSON = withObject "SMExplainExecution" $ \o -> do
    smExplainExecutionStatus <- o .:? "status"
    smExplainExecutionStartTime <- o .:? "start_time"
    smExplainExecutionEndTime <- o .:? "end_time"
    info <- o .:? "info"
    (smExplainExecutionInfoMessage, smExplainExecutionInfoCause) <-
      case info of
        Nothing -> pure (Nothing, Nothing)
        Just i ->
          withObject
            "SMExplainExecution.info"
            ( \io -> do
                m <- io .:? "message"
                c <- io .:? "cause"
                pure (m, c)
            )
            i
    return SMExplainExecution {..}

instance ToJSON SMExplainExecution where
  toJSON SMExplainExecution {..} =
    let infoPairs =
          catMaybes
            [ ("message" .=) <$> smExplainExecutionInfoMessage,
              ("cause" .=) <$> smExplainExecutionInfoCause
            ]
        infoVal =
          if null infoPairs
            then Nothing
            else Just (object infoPairs)
     in omitNulls $
          catMaybes
            [ ("status" .=) <$> smExplainExecutionStatus,
              ("start_time" .=) <$> smExplainExecutionStartTime,
              ("end_time" .=) <$> smExplainExecutionEndTime,
              ("info" .=) <$> infoVal
            ]

-- | The @trigger.time@ sub-object. @time@ is milliseconds since epoch.
newtype SMExplainTrigger = SMExplainTrigger
  { smExplainTriggerTime :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON SMExplainTrigger where
  parseJSON = withObject "SMExplainTrigger" $ \o ->
    SMExplainTrigger <$> o .:? "time"

instance ToJSON SMExplainTrigger where
  toJSON SMExplainTrigger {..} =
    omitNulls ["time" .= smExplainTriggerTime]

-- | The @retry.count@ sub-object.
newtype SMExplainRetry = SMExplainRetry
  { smExplainRetryCount :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON SMExplainRetry where
  parseJSON = withObject "SMExplainRetry" $ \o ->
    SMExplainRetry <$> o .:? "count"

instance ToJSON SMExplainRetry where
  toJSON SMExplainRetry {..} =
    omitNulls ["count" .= smExplainRetryCount]

-- | The state of one half (creation or deletion) of an SM policy at
-- explain time. @current_state@ is one of @CREATION_START@,
-- @CREATION_CONDITION_MET@, @CREATING@, @CREATION_FINISHED@, or the
-- @DELETION_*@ equivalents.
data SMExplainWorkflow = SMExplainWorkflow
  { smExplainWorkflowCurrentState :: Maybe Text,
    smExplainWorkflowTrigger :: Maybe SMExplainTrigger,
    smExplainWorkflowLatestExecution :: Maybe SMExplainExecution,
    smExplainWorkflowRetry :: Maybe SMExplainRetry
  }
  deriving stock (Eq, Show)

instance FromJSON SMExplainWorkflow where
  parseJSON = withObject "SMExplainWorkflow" $ \o -> do
    smExplainWorkflowCurrentState <- o .:? "current_state"
    smExplainWorkflowTrigger <- o .:? "trigger"
    smExplainWorkflowLatestExecution <- o .:? "latest_execution"
    smExplainWorkflowRetry <- o .:? "retry"
    return SMExplainWorkflow {..}

instance ToJSON SMExplainWorkflow where
  toJSON SMExplainWorkflow {..} =
    omitNulls
      [ "current_state" .= smExplainWorkflowCurrentState,
        "trigger" .= smExplainWorkflowTrigger,
        "latest_execution" .= smExplainWorkflowLatestExecution,
        "retry" .= smExplainWorkflowRetry
      ]

-- | A single entry in the @policies@ array of an 'SMExplainResponse'.
data SMExplainEntry = SMExplainEntry
  { smExplainEntryName :: Maybe Text,
    smExplainEntryCreation :: Maybe SMExplainWorkflow,
    smExplainEntryDeletion :: Maybe SMExplainWorkflow,
    smExplainEntryPolicySeqNo :: Maybe Int,
    smExplainEntryPolicyPrimaryTerm :: Maybe Int,
    smExplainEntryEnabled :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON SMExplainEntry where
  parseJSON = withObject "SMExplainEntry" $ \o -> do
    smExplainEntryName <- o .:? "name"
    smExplainEntryCreation <- o .:? "creation"
    smExplainEntryDeletion <- o .:? "deletion"
    smExplainEntryPolicySeqNo <- o .:? "policy_seq_no"
    smExplainEntryPolicyPrimaryTerm <- o .:? "policy_primary_term"
    smExplainEntryEnabled <- o .:? "enabled"
    return SMExplainEntry {..}

instance ToJSON SMExplainEntry where
  toJSON SMExplainEntry {..} =
    omitNulls
      [ "name" .= smExplainEntryName,
        "creation" .= smExplainEntryCreation,
        "deletion" .= smExplainEntryDeletion,
        "policy_seq_no" .= smExplainEntryPolicySeqNo,
        "policy_primary_term" .= smExplainEntryPolicyPrimaryTerm,
        "enabled" .= smExplainEntryEnabled
      ]

-- | Response of @GET /_plugins/_sm/policies/{policy_names}/_explain@. The
-- path parameter is a comma-separated list and/or a wildcard pattern
-- (e.g. @"daily*"@).
newtype SMExplainResponse = SMExplainResponse
  { smExplainResponsePolicies :: [SMExplainEntry]
  }
  deriving stock (Eq, Show)

instance FromJSON SMExplainResponse where
  parseJSON = withObject "SMExplainResponse" $ \o ->
    SMExplainResponse <$> (o .:? "policies" .!= [])

instance ToJSON SMExplainResponse where
  toJSON r = object ["policies" .= smExplainResponsePolicies r]
