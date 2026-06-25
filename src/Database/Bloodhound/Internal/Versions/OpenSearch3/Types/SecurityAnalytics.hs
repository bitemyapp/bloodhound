{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.SecurityAnalytics
  ( -- * Identifiers
    RuleId (..),

    -- * Discriminators
    SADetectorType (..),
    saDetectorTypeText,

    -- * Schedule
    SASchedule (..),
    SASchedulePeriod (..),

    -- * Inputs, triggers, actions
    SARuleReference (..),
    SADetectorInput (..),
    SATrigger (..),
    SAAction (..),
    SAMessageTemplate (..),
    SAThrottle (..),

    -- * Detector and response wrappers
    SADetector (..),
    SADetectorResponse (..),

    -- * Rule search
    SARulesQuery (..),
    defaultSARulesQuery,
    SARulesTotal (..),
    SARulesTotalRelation (..),
    SARulesShards (..),
    SARuleValue (..),
    SARule (..),
    SARuleHit (..),
    SARulesSearchResponse (..),
    saRulesSearchResponseRules,

    -- * Rule create, update, and delete
    SARuleResponse (..),
    DeleteSARuleResponse (..),

    -- * Detector update, delete, and search
    SADetectorsSearchQuery (..),
    defaultSADetectorsSearchQuery,
    SADetectorsSearchResponse (..),
    SADetectorHit (..),
    SADetectorsTotal (..),
    SADetectorsTotalRelation (..),
    SADetectorsShards (..),
    saDetectorsSearchResponseDetectors,
    DeleteSADetectorResponse (..),

    -- * Mappings API
    SAMappingProperty (..),
    SAMappingsBody (..),
    SAMappingsIndexBody (..),
    SAMappingsViewRequest (..),
    SAMappingsViewResponse (..),
    SACreateMappingsRequest (..),
    SAUpdateMappingsRequest (..),
    SAGetMappingsResponse,

    -- * Alerts API
    SAGetAlertsOptions (..),
    defaultSAGetAlertsOptions,
    saGetAlertsOptionsParams,
    SAAlertState (..),
    saAlertStateText,
    SAActionExecutionResult (..),
    SAAlert (..),
    SAGetAlertsResponse (..),
    AcknowledgeSADetectorAlertsRequest (..),
    AcknowledgeSADetectorAlertsResponse (..),

    -- * Findings API
    SASearchFindingsOptions (..),
    defaultSASearchFindingsOptions,
    saSearchFindingsOptionsParams,
    SADetectionType (..),
    saDetectionTypeText,
    SASeverity (..),
    saSeverityText,
    SAFindingQuery (..),
    SAFindingDocument (..),
    SAFinding (..),
    SASearchFindingsResponse (..),

    -- * Correlation API
    SACorrelateEntry (..),
    CreateSACorrelationRuleRequest (..),
    SACorrelationRule (..),
    CreateSACorrelationRuleResponse (..),
    SACorrelationFinding (..),
    GetSACorrelationsOptions (..),
    defaultGetSACorrelationsOptions,
    getSACorrelationsOptionsParams,
    GetSACorrelationsResponse (..),
    FindSACorrelationOptions (..),
    defaultFindSACorrelationOptions,
    findSACorrelationOptionsParams,
    SACorrelationScore (..),
    FindSACorrelationResponse (..),
    SearchSACorrelationAlertsOptions (..),
    defaultSearchSACorrelationAlertsOptions,
    searchSACorrelationAlertsOptionsParams,
    SACorrelationAlert (..),
    SearchSACorrelationAlertsResponse (..),
    AcknowledgeSACorrelationAlertsRequest (..),
    AcknowledgeSACorrelationAlertsResponse (..),

    -- * Log type API
    SALogTypeSource (..),
    saLogTypeSourceText,
    SALogTypeTags (..),
    SALogType (..),
    SALogTypeResponse (..),
    SALogTypeSearchQuery (..),
    defaultSALogTypeSearchQuery,
    SALogTypeHit (..),
    SALogTypesTotal (..),
    SALogTypesTotalRelation (..),
    SALogTypesSearchResponse (..),
    saLogTypesSearchResponseLogTypes,
    DeleteSALogTypeResponse (..),
  )
where

import Data.Aeson
import qualified Data.Aeson.Key as K (fromText)
import qualified Data.Aeson.KeyMap as KM
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.OpenSearch3.Types.AnomalyDetection
  ( DetectorId,
  )

-- $schema
--
-- The Security Analytics plugin (see
-- <https://docs.opensearch.org/latest/security-analytics/api-tools/>)
-- runs scheduled detectors over log indexes, evaluates them against
-- Sigma rules (pre-packaged and custom), and dispatches alert
-- notifications when trigger conditions fire. This module covers the
-- detector create\/get endpoints
-- (@POST\/GET \/\/_plugins\/_security_analytics\/detectors[\/{id}]@) and
-- the rule search endpoints
-- (@POST \/\/_plugins\/_security_analytics\/rules\/_search?pre_packaged=@).
--
-- The wire shape of a 'SADetector' is a discriminated object: the
-- @detector_type@ field selects one of the documented log types
-- (linux, network, windows, ad_ldap, ...), the @inputs@ array carries
-- index references plus rule references, and the @triggers@ array
-- carries alert triggers with their own actions. Following the
-- pragmatic precedent set by the sibling Alerting 'Monitor' type, this
-- module types the /shell/ — the stable fields common to every
-- detector — and models the fields this library does not yet
-- interpret as opaque aeson 'Value's. Unknown top-level keys are
-- preserved verbatim in 'saDetectorOther' / 'saTriggerOther' /
-- 'saActionOther' so future plugin additions, server-injected
-- timestamps (@last_update_time@, @enabled_time@), and the
-- @rule_topic_index@ \/ @alert_index@ \/ @findings_index@ family of
-- server-managed fields round-trip cleanly.
--
-- Wire gotchas pinned by the test suite:
--
-- * @triggers[].severity@ is documented as an 'Int' but the wire emits
--   a string-encoded integer (e.g. @"1"@); typed as 'Text' to match
--   the wire, mirroring the Alerting 'triggerSeverity' precedent.
-- * @triggers[].actions@ is documented as an Object but is actually
--   an array of action objects on the wire; typed as @['SAAction']@.
-- * The @type@ discriminator (constant @"detector"@) and
--   @triggers[].types@ appear in the examples but are not in the
--   field table; captured as typed @Maybe 'Text'@ / @['Text']@ fields
--   rather than dropped into the catch-all.
-- * The request example encodes @detector_type@ in upper case
--   (@\"WINDOWS\"@); the response lower-cases it (@\"windows\"@). The
--   'SADetectorType' renderer emits the lower-case form so a
--   create-then-get round-trip is byte-stable on the @detector_type@
--   field; callers wanting the upper-case request form can use
--   'SADetectorTypeOther'.
--
-- The rule retrieval surface deviates from the bead's
-- @getSARules :: m [SARule]@ acceptance: the
-- @GET \/\/_plugins\/_security_analytics\/rules@ endpoint the bead
-- names does not exist on the server. Rule retrieval is via the
-- search endpoints @POST ...\/rules\/_search?pre_packaged=true|false@,
-- returning a standard OpenSearch search envelope
-- ('SARulesSearchResponse'). Two functions are shipped
-- ('searchSAPrePackagedRules' and 'searchSACustomRules'); see the
-- Haddock on those functions and the changelog entry for
-- bloodhound-04f.6.11.3 for the deviation rationale (mirrors the
-- 'deleteMonitor' / bloodhound-04f.6.7.4 precedent).

-- | The server-assigned identifier of a rule (custom or
-- pre-packaged). Wraps 'Text' for the same reason as 'DetectorId'.
newtype RuleId = RuleId {unRuleId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | The @detector_type@ discriminator selecting the log type the
-- detector runs against. The eight values documented on the API page
-- are given dedicated constructors; any future log type falls through
-- to 'SADetectorTypeOther'. 'saDetectorTypeText' round-trips every
-- constructor in the lower-case form the server persists.
data SADetectorType
  = SADetectorTypeLinux
  | SADetectorTypeNetwork
  | SADetectorTypeWindows
  | SADetectorTypeAdLdap
  | SADetectorTypeApacheAccess
  | SADetectorTypeCloudtrail
  | SADetectorTypeDns
  | SADetectorTypeS3
  | SADetectorTypeOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'SADetectorType'. Values are the lower-case
-- forms the server persists on the response; the request example in
-- the docs uses upper case (@\"WINDOWS\"@) but the server
-- normalises, so the lower-case form is emitted here for round-trip
-- stability.
saDetectorTypeText :: SADetectorType -> Text
saDetectorTypeText = \case
  SADetectorTypeLinux -> "linux"
  SADetectorTypeNetwork -> "network"
  SADetectorTypeWindows -> "windows"
  SADetectorTypeAdLdap -> "ad_ldap"
  SADetectorTypeApacheAccess -> "apache_access"
  SADetectorTypeCloudtrail -> "cloudtrail"
  SADetectorTypeDns -> "dns"
  SADetectorTypeS3 -> "s3"
  SADetectorTypeOther t -> t

instance ToJSON SADetectorType where
  toJSON = toJSON . saDetectorTypeText

instance FromJSON SADetectorType where
  parseJSON = withText "SADetectorType" $ \t ->
    pure $
      case T.toLower t of
        "linux" -> SADetectorTypeLinux
        "network" -> SADetectorTypeNetwork
        "windows" -> SADetectorTypeWindows
        "ad_ldap" -> SADetectorTypeAdLdap
        "apache_access" -> SADetectorTypeApacheAccess
        "cloudtrail" -> SADetectorTypeCloudtrail
        "dns" -> SADetectorTypeDns
        "s3" -> SADetectorTypeS3
        _ -> SADetectorTypeOther t

-- | The @schedule.period@ sub-object. Deliberately mirrors the shape
-- of 'Database.Bloodhound.Internal.Versions.OpenSearch3.Types.Alerting.SchedulePeriod'
-- but is modelled locally under an @SA@-prefixed name so the two
-- plugins can evolve independently (the same precedent the codebase
-- uses for per-plugin @Shards@ types).
data SASchedulePeriod = SASchedulePeriod
  { saSchedulePeriodInterval :: Int,
    saSchedulePeriodUnit :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON SASchedulePeriod where
  toJSON SASchedulePeriod {..} =
    object
      [ "interval" .= saSchedulePeriodInterval,
        "unit" .= saSchedulePeriodUnit
      ]

instance FromJSON SASchedulePeriod where
  parseJSON = withObject "SASchedulePeriod" $ \o ->
    SASchedulePeriod
      <$> o .: "interval"
      <*> o .: "unit"

-- | The @schedule@ sub-object. The Security Analytics detector API
-- documents only the @period {interval, unit}@ variant; any other
-- shape is preserved verbatim via 'OtherSASchedule' so a decode
-- never drops user data (mirrors the Alerting 'Schedule' design).
data SASchedule
  = PeriodSASchedule SASchedulePeriod
  | OtherSASchedule Value
  deriving stock (Eq, Show)

instance ToJSON SASchedule where
  toJSON = \case
    PeriodSASchedule p -> object ["period" .= p]
    OtherSASchedule v -> v

instance FromJSON SASchedule where
  parseJSON = withObject "SASchedule" $ \o ->
    (PeriodSASchedule <$> o .: "period")
      <|> pure (OtherSASchedule (Object o))

-- | The @{\"id\": ...}@ shape used by both @custom_rules@ and
-- @pre_packaged_rules@ in 'SADetectorInput'. The id is opaque to
-- this library — it can be a UUID or a server-assigned base64 string
-- depending on whether the rule is custom or pre-packaged.
newtype SARuleReference = SARuleReference {saRuleReferenceId :: Text}
  deriving stock (Eq, Show)

instance ToJSON SARuleReference where
  toJSON (SARuleReference i) = object ["id" .= i]

instance FromJSON SARuleReference where
  parseJSON = withObject "SARuleReference" $ \o ->
    SARuleReference <$> o .: "id"

-- | The @inputs[].detector_input@ sub-object: the index list plus
-- the rule references that the detector evaluates. The docs document
-- only one input element per detector (multi-input is on the
-- roadmap); typed as a single record rather than a list-of-records
-- to match the wire.
--
-- On the wire each @inputs[]@ element is wrapped in a constant
-- @{"detector_input": {...}}@ envelope. The 'FromJSON' instance
-- transparently descends into the wrapper so callers never see it;
-- 'ToJSON' re-injects it so a round-trip encode is lossless (mirrors
-- the Alerting 'Trigger' unwrap of @bucket_level_trigger@ /
-- @document_level_trigger@).
data SADetectorInput = SADetectorInput
  { saDetectorInputDescription :: Maybe Text,
    saDetectorInputIndices :: [Text],
    saDetectorInputCustomRules :: [SARuleReference],
    saDetectorInputPrePackagedRules :: [SARuleReference],
    saDetectorInputOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SADetectorInput where
  toJSON i = object ["detector_input" .= body]
    where
      body =
        case saDetectorInputOther i of
          Object o -> Object (mergeIgnoringNulls typed o)
          _ -> omitNulls typed
      typed =
        [ "description" .= saDetectorInputDescription i,
          "indices" .= saDetectorInputIndices i,
          "custom_rules" .= saDetectorInputCustomRules i,
          "pre_packaged_rules" .= saDetectorInputPrePackagedRules i
        ]

instance FromJSON SADetectorInput where
  parseJSON = withObject "SADetectorInput" $ \o -> do
    -- The wire wraps every element in {"detector_input": {...}}.
    -- Descend into the wrapper if present; otherwise parse the
    -- fields directly (defensive against a future wire change that
    -- drops the wrapper).
    let body = case KM.lookup (K.fromText "detector_input") o of
          Just (Object inner) -> inner
          _ -> o
    SADetectorInput
      <$> body .:? "description"
      <*> body .:? "indices" .!= []
      <*> body .:? "custom_rules" .!= []
      <*> body .:? "pre_packaged_rules" .!= []
      <*> pure (Object o)

-- | The @message_template@ \/ @subject_template@ sub-object on an
-- 'SAAction'. The server injects @"lang": "mustache"@ on responses
-- even when the request omits it; both directions round-trip here.
data SAMessageTemplate = SAMessageTemplate
  { saMessageTemplateSource :: Text,
    saMessageTemplateLang :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON SAMessageTemplate where
  toJSON SAMessageTemplate {..} =
    omitNulls
      [ "source" .= saMessageTemplateSource,
        "lang" .= saMessageTemplateLang
      ]

instance FromJSON SAMessageTemplate where
  parseJSON = withObject "SAMessageTemplate" $ \o ->
    SAMessageTemplate
      <$> o .: "source"
      <*> o .:? "lang"

-- | The @throttle@ sub-object on an 'SAAction' (@{value, unit}@).
data SAThrottle = SAThrottle
  { saThrottleValue :: Int,
    saThrottleUnit :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON SAThrottle where
  toJSON SAThrottle {..} =
    object
      [ "value" .= saThrottleValue,
        "unit" .= saThrottleUnit
      ]

instance FromJSON SAThrottle where
  parseJSON = withObject "SAThrottle" $ \o ->
    SAThrottle
      <$> o .: "value"
      <*> o .: "unit"

-- | A single action within a trigger. The typed fields are those
-- documented on the API page; any forward-compat key (or a field
-- this type does not yet model) is preserved verbatim in
-- 'saActionOther'.
data SAAction = SAAction
  { saActionId :: Maybe Text,
    saActionName :: Maybe Text,
    saActionDestinationId :: Maybe Text,
    saActionMessageTemplate :: Maybe SAMessageTemplate,
    saActionSubjectTemplate :: Maybe SAMessageTemplate,
    saActionThrottleEnabled :: Maybe Bool,
    saActionThrottle :: Maybe SAThrottle,
    saActionOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SAAction where
  toJSON a =
    case saActionOther a of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "id" .= saActionId a,
          "name" .= saActionName a,
          "destination_id" .= saActionDestinationId a,
          "message_template" .= saActionMessageTemplate a,
          "subject_template" .= saActionSubjectTemplate a,
          "throttle_enabled" .= saActionThrottleEnabled a,
          "throttle" .= saActionThrottle a
        ]

instance FromJSON SAAction where
  parseJSON = withObject "SAAction" $ \o ->
    SAAction
      <$> o .:? "id"
      <*> o .:? "name"
      <*> o .:? "destination_id"
      <*> o .:? "message_template"
      <*> o .:? "subject_template"
      <*> o .:? "throttle_enabled"
      <*> o .:? "throttle"
      <*> pure (Object o)

-- | A single trigger. The typed fields cover every key documented on
-- the API page plus the @types@ key that appears in the example but
-- not the field table. The full original element is preserved in
-- 'saTriggerOther' so a round-trip encode is lossless.
--
-- @saTriggerSeverity@ is a 'Text' rather than an 'Int' because the
-- wire emits a string-encoded integer (e.g. @"1"@) — same gotcha as
-- the sibling Alerting 'triggerSeverity' field.
data SATrigger = SATrigger
  { saTriggerId :: Maybe Text,
    saTriggerName :: Text,
    saTriggerSeverity :: Text,
    saTriggerIds :: [Text],
    saTriggerTypes :: [Text],
    saTriggerTags :: [Text],
    saTriggerSevLevels :: [Text],
    saTriggerActions :: [SAAction],
    saTriggerOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SATrigger where
  toJSON t =
    case saTriggerOther t of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "id" .= saTriggerId t,
          "name" .= saTriggerName t,
          "severity" .= saTriggerSeverity t,
          "ids" .= saTriggerIds t,
          "types" .= saTriggerTypes t,
          "tags" .= saTriggerTags t,
          "sev_levels" .= saTriggerSevLevels t,
          "actions" .= saTriggerActions t
        ]

instance FromJSON SATrigger where
  parseJSON = withObject "SATrigger" $ \o ->
    SATrigger
      <$> o .:? "id"
      <*> o .: "name"
      <*> o .:? "severity" .!= "1"
      <*> o .:? "ids" .!= []
      <*> o .:? "types" .!= []
      <*> o .:? "tags" .!= []
      <*> o .:? "sev_levels" .!= []
      <*> o .:? "actions" .!= []
      <*> pure (Object o)

-- | The top-level 'SADetector' document. Typed fields cover every
-- key the API documents on requests and responses; the
-- server-injected timestamps (@last_update_time@, @enabled_time@)
-- and any future plugin key round-trip via 'saDetectorOther'.
--
-- @saDetectorKind@ is the @type@ discriminator field (constant
-- @"detector"@); distinct from @saDetectorType@ which is the
-- @detector_type@ log-type enum.
data SADetector = SADetector
  { saDetectorName :: Text,
    saDetectorType :: SADetectorType,
    saDetectorKind :: Maybe Text,
    saDetectorEnabled :: Maybe Bool,
    saDetectorSchedule :: SASchedule,
    saDetectorInputs :: [SADetectorInput],
    saDetectorTriggers :: [SATrigger],
    saDetectorOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SADetector where
  toJSON d =
    case saDetectorOther d of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "name" .= saDetectorName d,
          "detector_type" .= saDetectorType d,
          "type" .= saDetectorKind d,
          "enabled" .= saDetectorEnabled d,
          "schedule" .= saDetectorSchedule d,
          "inputs" .= saDetectorInputs d,
          "triggers" .= saDetectorTriggers d
        ]

instance FromJSON SADetector where
  parseJSON = withObject "SADetector" $ \o ->
    SADetector
      <$> o .: "name"
      <*> o .: "detector_type"
      <*> o .:? "type"
      <*> o .:? "enabled"
      <*> o .: "schedule"
      <*> o .:? "inputs" .!= []
      <*> o .:? "triggers" .!= []
      <*> pure (Object o)

-- | Response wrapper for @POST@ and the inner field of @GET@ on
-- @\/_plugins\/_security_analytics\/detectors[\/{id}]@. Carries the
-- indexing metadata (@_id@, @_version@) alongside the persisted
-- detector document. The @GET@ endpoint returns the same wrapper on
-- the wire; 'getSADetector' decodes it and projects the inner
-- 'SADetector' out so the public type matches the bead acceptance
-- (@m 'SADetector'@). Callers needing @_id@ \/ @_version@ can build
-- the underlying request directly.
data SADetectorResponse = SADetectorResponse
  { saDetectorResponseId :: Text,
    saDetectorResponseVersion :: Int64,
    saDetectorResponseDetector :: SADetector
  }
  deriving stock (Eq, Show)

instance FromJSON SADetectorResponse where
  parseJSON = withObject "SADetectorResponse" $ \o ->
    SADetectorResponse
      <$> o .: "_id"
      <*> o .: "_version"
      <*> o .: "detector"

instance ToJSON SADetectorResponse where
  toJSON SADetectorResponse {..} =
    object
      [ "_id" .= saDetectorResponseId,
        "_version" .= saDetectorResponseVersion,
        "detector" .= saDetectorResponseDetector
      ]

-- =========================================================================
-- Rule search
-- =========================================================================

-- | Optional query body for the rule search endpoints. The
-- @from@ \/ @size@ pair is the standard OpenSearch pagination cursor;
-- @query@ is the standard OpenSearch query DSL, kept opaque because
-- its shape varies by use case. Pass 'Nothing' to the request
-- builder (or 'defaultSARulesQuery' to the body renderer) for the
-- plain empty-body @{}@ POST.
data SARulesQuery = SARulesQuery
  { saRulesQueryFrom :: Maybe Int,
    saRulesQuerySize :: Maybe Int,
    saRulesQueryQuery :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | The empty query: renders to @{}@ on the wire.
defaultSARulesQuery :: SARulesQuery
defaultSARulesQuery = SARulesQuery Nothing Nothing Nothing

instance ToJSON SARulesQuery where
  toJSON SARulesQuery {..} =
    omitNulls
      [ "from" .= saRulesQueryFrom,
        "size" .= saRulesQuerySize,
        "query" .= saRulesQueryQuery
      ]

instance FromJSON SARulesQuery where
  parseJSON = withObject "SARulesQuery" $ \o ->
    SARulesQuery
      <$> o .:? "from"
      <*> o .:? "size"
      <*> o .:? "query"

-- | The @hits.total.relation@ discriminator on a search response.
data SARulesTotalRelation
  = SARulesTotalRelationEq
  | SARulesTotalRelationGe
  | SARulesTotalRelationOther Text
  deriving stock (Eq, Show)

saRulesTotalRelationText :: SARulesTotalRelation -> Text
saRulesTotalRelationText = \case
  SARulesTotalRelationEq -> "eq"
  SARulesTotalRelationGe -> "ge"
  SARulesTotalRelationOther t -> t

instance ToJSON SARulesTotalRelation where
  toJSON = toJSON . saRulesTotalRelationText

instance FromJSON SARulesTotalRelation where
  parseJSON = withText "SARulesTotalRelation" $ \t ->
    pure $
      case t of
        "eq" -> SARulesTotalRelationEq
        "ge" -> SARulesTotalRelationGe
        other -> SARulesTotalRelationOther other

-- | The @hits.total@ sub-object on a search response
-- (@{value, relation}@).
data SARulesTotal = SARulesTotal
  { saRulesTotalValue :: Int64,
    saRulesTotalRelation :: SARulesTotalRelation
  }
  deriving stock (Eq, Show)

instance FromJSON SARulesTotal where
  parseJSON = withObject "SARulesTotal" $ \o ->
    SARulesTotal
      <$> o .: "value"
      <*> o .: "relation"

instance ToJSON SARulesTotal where
  toJSON SARulesTotal {..} =
    object
      [ "value" .= saRulesTotalValue,
        "relation" .= saRulesTotalRelation
      ]

-- | The @_shards@ sub-object on a search response. Modelled locally
-- under an @SA@-prefixed name (mirroring the Alerting
-- 'AlertingShards' precedent) rather than re-using the cluster-level
-- 'ShardsResult' envelope, which wraps the outer
-- @{\"_shards\": {...}}@ shape — one level too high for inline use
-- here.
data SARulesShards = SARulesShards
  { saRulesShardsTotal :: Int,
    saRulesShardsSuccessful :: Int,
    saRulesShardsSkipped :: Int,
    saRulesShardsFailed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON SARulesShards where
  parseJSON = withObject "SARulesShards" $ \o ->
    SARulesShards
      <$> o .:? "total" .!= 0
      <*> o .:? "successful" .!= 0
      <*> o .:? "skipped" .!= 0
      <*> o .:? "failed" .!= 0

instance ToJSON SARulesShards where
  toJSON SARulesShards {..} =
    object
      [ "total" .= saRulesShardsTotal,
        "successful" .= saRulesShardsSuccessful,
        "skipped" .= saRulesShardsSkipped,
        "failed" .= saRulesShardsFailed
      ]

-- | The @{\"value\": ...}@ wrapper used by @references@, @tags@,
-- @queries@, and @false_positives@ on a 'SARule'. Modelled once and
-- reused because all four fields share the same wire shape.
newtype SARuleValue = SARuleValue {saRuleValueValue :: Text}
  deriving stock (Eq, Show)

instance ToJSON SARuleValue where
  toJSON (SARuleValue v) = object ["value" .= v]

instance FromJSON SARuleValue where
  parseJSON = withObject "SARuleValue" $ \o -> SARuleValue <$> o .: "value"

-- | A Sigma rule document, as returned in @hits.hits[]._source@ by
-- the rule search endpoints. Typed fields cover every key observed
-- in the documented fixtures; @rule@ is kept as 'Text' (the original
-- Sigma YAML serialised to a string), and any forward-compat key
-- round-trips via 'saRuleOther'.
data SARule = SARule
  { saRuleCategory :: Maybe Text,
    saRuleTitle :: Maybe Text,
    saRuleLogSource :: Maybe Text,
    saRuleDescription :: Maybe Text,
    saRuleReferences :: [SARuleValue],
    saRuleTags :: [SARuleValue],
    saRuleLevel :: Maybe Text,
    saRuleFalsePositives :: [SARuleValue],
    saRuleAuthor :: Maybe Text,
    saRuleStatus :: Maybe Text,
    saRuleLastUpdateTime :: Maybe Text,
    saRuleQueries :: [SARuleValue],
    saRuleRule :: Maybe Text,
    saRuleOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON SARule where
  parseJSON = withObject "SARule" $ \o ->
    SARule
      <$> o .:? "category"
      <*> o .:? "title"
      <*> o .:? "log_source"
      <*> o .:? "description"
      <*> o .:? "references" .!= []
      <*> o .:? "tags" .!= []
      <*> o .:? "level"
      <*> o .:? "false_positives" .!= []
      <*> o .:? "author"
      <*> o .:? "status"
      <*> o .:? "last_update_time"
      <*> o .:? "queries" .!= []
      <*> o .:? "rule"
      <*> pure (Object o)

instance ToJSON SARule where
  toJSON r =
    case saRuleOther r of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "category" .= saRuleCategory r,
          "title" .= saRuleTitle r,
          "log_source" .= saRuleLogSource r,
          "description" .= saRuleDescription r,
          "references" .= saRuleReferences r,
          "tags" .= saRuleTags r,
          "level" .= saRuleLevel r,
          "false_positives" .= saRuleFalsePositives r,
          "author" .= saRuleAuthor r,
          "status" .= saRuleStatus r,
          "last_update_time" .= saRuleLastUpdateTime r,
          "queries" .= saRuleQueries r,
          "rule" .= saRuleRule r
        ]

-- | A single hit in @hits.hits[]@ on a rule search response.
data SARuleHit = SARuleHit
  { saRuleHitIndex :: Maybe Text,
    saRuleHitId :: Text,
    saRuleHitVersion :: Maybe Int64,
    saRuleHitSeqNo :: Maybe Int64,
    saRuleHitPrimaryTerm :: Maybe Int64,
    saRuleHitScore :: Maybe Double,
    saRuleHitSource :: SARule
  }
  deriving stock (Eq, Show)

instance FromJSON SARuleHit where
  parseJSON = withObject "SARuleHit" $ \o ->
    SARuleHit
      <$> o .:? "_index"
      <*> o .: "_id"
      <*> o .:? "_version"
      <*> o .:? "_seq_no"
      <*> o .:? "_primary_term"
      <*> o .:? "_score"
      <*> o .: "_source"

instance ToJSON SARuleHit where
  toJSON SARuleHit {..} =
    omitNulls
      [ "_index" .= saRuleHitIndex,
        "_id" .= saRuleHitId,
        "_version" .= saRuleHitVersion,
        "_seq_no" .= saRuleHitSeqNo,
        "_primary_term" .= saRuleHitPrimaryTerm,
        "_score" .= saRuleHitScore,
        "_source" .= saRuleHitSource
      ]

-- | Response envelope for the rule search endpoints. Decoded
-- verbatim from the standard OpenSearch search-response shape; the
-- paging metadata (@took@, @timed_out@, @_shards@, @hits.total@,
-- @hits.max_score@) is preserved alongside the rule list so callers
-- can drive pagination and observe shard health.
data SARulesSearchResponse = SARulesSearchResponse
  { saRulesSearchResponseTook :: Int64,
    saRulesSearchResponseTimedOut :: Bool,
    saRulesSearchResponseShards :: SARulesShards,
    saRulesSearchResponseTotal :: SARulesTotal,
    saRulesSearchResponseMaxScore :: Maybe Double,
    saRulesSearchResponseHits :: [SARuleHit]
  }
  deriving stock (Eq, Show)

instance FromJSON SARulesSearchResponse where
  parseJSON = withObject "SARulesSearchResponse" $ \o -> do
    hits <- o .: "hits"
    SARulesSearchResponse
      <$> o .: "took"
      <*> o .: "timed_out"
      <*> o .: "_shards"
      <*> hits .: "total"
      <*> hits .:? "max_score"
      <*> hits .:? "hits" .!= []

instance ToJSON SARulesSearchResponse where
  toJSON SARulesSearchResponse {..} =
    object
      [ "took" .= saRulesSearchResponseTook,
        "timed_out" .= saRulesSearchResponseTimedOut,
        "_shards" .= saRulesSearchResponseShards,
        "hits"
          .= object
            [ "total" .= saRulesSearchResponseTotal,
              "max_score" .= saRulesSearchResponseMaxScore,
              "hits" .= saRulesSearchResponseHits
            ]
      ]

-- | Project the decoded 'SARule' list out of a 'SARulesSearchResponse'
-- (convenience for callers who only want the rules and not the
-- paging envelope).
saRulesSearchResponseRules :: SARulesSearchResponse -> [SARule]
saRulesSearchResponseRules = map saRuleHitSource . saRulesSearchResponseHits

-- =========================================================================
-- Rule create, update, and delete
-- =========================================================================

-- | Response wrapper for the rule create and update endpoints
-- (@POST /_plugins/_security_analytics/rules@ and
-- @PUT /_plugins/_security_analytics/rules/{id}@). Carries the
-- indexing metadata (@_id@, @_version@) alongside the persisted
-- 'SARule' document (the server parses the submitted Sigma YAML,
-- normalises it into the typed fields, and echoes the original YAML
-- back in 'saRuleRule'). Mirrors 'SADetectorResponse' (which wraps
-- @detector@ instead of @rule@).
data SARuleResponse = SARuleResponse
  { saRuleResponseId :: Text,
    saRuleResponseVersion :: Int64,
    saRuleResponseRule :: SARule
  }
  deriving stock (Eq, Show)

instance FromJSON SARuleResponse where
  parseJSON = withObject "SARuleResponse" $ \o ->
    SARuleResponse
      <$> o .: "_id"
      <*> o .: "_version"
      <*> o .: "rule"

instance ToJSON SARuleResponse where
  toJSON SARuleResponse {..} =
    object
      [ "_id" .= saRuleResponseId,
        "_version" .= saRuleResponseVersion,
        "rule" .= saRuleResponseRule
      ]

-- | Response body for
-- @DELETE /_plugins/_security_analytics/rules/{rule_id}@. The Security
-- Analytics plugin delegates the delete to the standard OpenSearch
-- delete-document operation, so the response is the bare Elasticsearch
-- delete-document body
-- (@{_index,_id,_version,result,forced_refresh,_shards,_seq_no,_primary_term}@)
-- with NO @acknowledged@ key. Modelled here verbatim — an
-- 'Acknowledged' decoder would raise 'EsProtocolException' at runtime
-- (same deviation pattern as 'DeleteSADetectorResponse' and the
-- Alerting 'DeleteMonitorResponse'). The @_shards@ sub-object reuses
-- 'SARulesShards' (the identical @{total,successful,skipped,failed}@
-- shape shared by every SA search\/delete response).
data DeleteSARuleResponse = DeleteSARuleResponse
  { deleteSARuleResponseIndex :: Text,
    deleteSARuleResponseId :: Text,
    deleteSARuleResponseVersion :: Int64,
    deleteSARuleResponseResult :: Text,
    deleteSARuleResponseForcedRefresh :: Bool,
    deleteSARuleResponseShards :: SARulesShards,
    deleteSARuleResponseSeqNo :: Int64,
    deleteSARuleResponsePrimaryTerm :: Int64
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteSARuleResponse where
  parseJSON = withObject "DeleteSARuleResponse" $ \o ->
    DeleteSARuleResponse
      <$> o .: "_index"
      <*> o .: "_id"
      <*> o .: "_version"
      <*> o .: "result"
      <*> o .:? "forced_refresh" .!= False
      <*> o .: "_shards"
      <*> o .: "_seq_no"
      <*> o .: "_primary_term"

instance ToJSON DeleteSARuleResponse where
  toJSON DeleteSARuleResponse {..} =
    object
      [ "_index" .= deleteSARuleResponseIndex,
        "_id" .= deleteSARuleResponseId,
        "_version" .= deleteSARuleResponseVersion,
        "result" .= deleteSARuleResponseResult,
        "forced_refresh" .= deleteSARuleResponseForcedRefresh,
        "_shards" .= deleteSARuleResponseShards,
        "_seq_no" .= deleteSARuleResponseSeqNo,
        "_primary_term" .= deleteSARuleResponsePrimaryTerm
      ]

-- =========================================================================
-- Detector update, delete, and search
-- =========================================================================

-- | Optional query body for the detector search endpoint
-- (@POST /_plugins/_security_analytics/detectors/_search@). The
-- @from@ \/ @size@ pair is the standard OpenSearch pagination cursor;
-- @query@ is the standard OpenSearch query DSL, kept opaque because
-- its shape varies by use case. Pass 'Nothing' to the request
-- builder (or 'defaultSADetectorsSearchQuery' to the body renderer)
-- for the plain empty-body @{}@ POST. Mirrors 'SARulesQuery'.
data SADetectorsSearchQuery = SADetectorsSearchQuery
  { saDetectorsSearchQueryFrom :: Maybe Int,
    saDetectorsSearchQuerySize :: Maybe Int,
    saDetectorsSearchQueryQuery :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | The empty query: renders to @{}@ on the wire.
defaultSADetectorsSearchQuery :: SADetectorsSearchQuery
defaultSADetectorsSearchQuery = SADetectorsSearchQuery Nothing Nothing Nothing

instance ToJSON SADetectorsSearchQuery where
  toJSON SADetectorsSearchQuery {..} =
    omitNulls
      [ "from" .= saDetectorsSearchQueryFrom,
        "size" .= saDetectorsSearchQuerySize,
        "query" .= saDetectorsSearchQueryQuery
      ]

instance FromJSON SADetectorsSearchQuery where
  parseJSON = withObject "SADetectorsSearchQuery" $ \o ->
    SADetectorsSearchQuery
      <$> o .:? "from"
      <*> o .:? "size"
      <*> o .:? "query"

-- | The @hits.total.relation@ discriminator on a detector search
-- response. Mirrors 'SARulesTotalRelation'.
data SADetectorsTotalRelation
  = SADetectorsTotalRelationEq
  | SADetectorsTotalRelationGe
  | SADetectorsTotalRelationOther Text
  deriving stock (Eq, Show)

saDetectorsTotalRelationText :: SADetectorsTotalRelation -> Text
saDetectorsTotalRelationText = \case
  SADetectorsTotalRelationEq -> "eq"
  SADetectorsTotalRelationGe -> "ge"
  SADetectorsTotalRelationOther t -> t

instance ToJSON SADetectorsTotalRelation where
  toJSON = toJSON . saDetectorsTotalRelationText

instance FromJSON SADetectorsTotalRelation where
  parseJSON = withText "SADetectorsTotalRelation" $ \t ->
    pure $
      case t of
        "eq" -> SADetectorsTotalRelationEq
        "ge" -> SADetectorsTotalRelationGe
        other -> SADetectorsTotalRelationOther other

-- | The @hits.total@ sub-object on a detector search response
-- (@{value, relation}@). Mirrors 'SARulesTotal'.
data SADetectorsTotal = SADetectorsTotal
  { saDetectorsTotalValue :: Int64,
    saDetectorsTotalRelation :: SADetectorsTotalRelation
  }
  deriving stock (Eq, Show)

instance FromJSON SADetectorsTotal where
  parseJSON = withObject "SADetectorsTotal" $ \o ->
    SADetectorsTotal
      <$> o .: "value"
      <*> o .: "relation"

instance ToJSON SADetectorsTotal where
  toJSON SADetectorsTotal {..} =
    object
      [ "value" .= saDetectorsTotalValue,
        "relation" .= saDetectorsTotalRelation
      ]

-- | The @_shards@ sub-object on a detector search response and on
-- 'DeleteSADetectorResponse'. Modelled locally (mirroring the
-- 'SARulesShards' precedent for the rule search endpoints) rather
-- than re-using the cluster-level 'ShardsResult' envelope, which
-- wraps the outer @{\"_shards\": {...}}@ shape — one level too high
-- for inline use here. Reused across detector search and detector
-- delete (both are detector-plugin operations with the identical
-- @{total, successful, skipped, failed}@ shape).
data SADetectorsShards = SADetectorsShards
  { saDetectorsShardsTotal :: Int,
    saDetectorsShardsSuccessful :: Int,
    saDetectorsShardsSkipped :: Int,
    saDetectorsShardsFailed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON SADetectorsShards where
  parseJSON = withObject "SADetectorsShards" $ \o ->
    SADetectorsShards
      <$> o .:? "total" .!= 0
      <*> o .:? "successful" .!= 0
      <*> o .:? "skipped" .!= 0
      <*> o .:? "failed" .!= 0

instance ToJSON SADetectorsShards where
  toJSON SADetectorsShards {..} =
    object
      [ "total" .= saDetectorsShardsTotal,
        "successful" .= saDetectorsShardsSuccessful,
        "skipped" .= saDetectorsShardsSkipped,
        "failed" .= saDetectorsShardsFailed
      ]

-- | A single hit in @hits.hits[]@ on a detector search response. The
-- @_source@ field is the stored detector document, modelled as
-- 'SADetector' (its typed shell plus an opaque 'Value' catch-all for
-- server-injected @last_update_time@ \/ @enabled_time@ and any
-- forward-compat key). Mirrors 'SARuleHit'.
data SADetectorHit = SADetectorHit
  { saDetectorHitIndex :: Maybe Text,
    saDetectorHitId :: Text,
    saDetectorHitVersion :: Maybe Int64,
    saDetectorHitSeqNo :: Maybe Int64,
    saDetectorHitPrimaryTerm :: Maybe Int64,
    saDetectorHitScore :: Maybe Double,
    saDetectorHitSource :: SADetector
  }
  deriving stock (Eq, Show)

instance FromJSON SADetectorHit where
  parseJSON = withObject "SADetectorHit" $ \o ->
    SADetectorHit
      <$> o .:? "_index"
      <*> o .: "_id"
      <*> o .:? "_version"
      <*> o .:? "_seq_no"
      <*> o .:? "_primary_term"
      <*> o .:? "_score"
      <*> o .: "_source"

instance ToJSON SADetectorHit where
  toJSON SADetectorHit {..} =
    omitNulls
      [ "_index" .= saDetectorHitIndex,
        "_id" .= saDetectorHitId,
        "_version" .= saDetectorHitVersion,
        "_seq_no" .= saDetectorHitSeqNo,
        "_primary_term" .= saDetectorHitPrimaryTerm,
        "_score" .= saDetectorHitScore,
        "_source" .= saDetectorHitSource
      ]

-- | Response envelope for the detector search endpoint
-- (@POST /_plugins/_security_analytics/detectors/_search@). Decoded
-- verbatim from the standard OpenSearch search-response shape; the
-- paging metadata (@took@, @timed_out@, @_shards@, @hits.total@,
-- @hits.max_score@) is preserved alongside the detector list so
-- callers can drive pagination and observe shard health. Mirrors
-- 'SARulesSearchResponse'.
--
-- /Decode robustness/ (bloodhound-8o1): each hit's @_source@ is
-- decoded as a fully-typed 'SADetector' whose @name@, @detector_type@,
-- and @schedule@ are required. A single malformed stored detector
-- document therefore fails the ENTIRE response decode (aeson does not
-- skip bad hits). This is acceptable because the detector store is
-- plugin-managed and always writes the full schema (the GET\/create
-- paths share the same assumption); it is amplified only here because
-- search returns many documents per response.
data SADetectorsSearchResponse = SADetectorsSearchResponse
  { saDetectorsSearchResponseTook :: Int64,
    saDetectorsSearchResponseTimedOut :: Bool,
    saDetectorsSearchResponseShards :: SADetectorsShards,
    saDetectorsSearchResponseTotal :: SADetectorsTotal,
    saDetectorsSearchResponseMaxScore :: Maybe Double,
    saDetectorsSearchResponseHits :: [SADetectorHit]
  }
  deriving stock (Eq, Show)

instance FromJSON SADetectorsSearchResponse where
  parseJSON = withObject "SADetectorsSearchResponse" $ \o -> do
    hits <- o .: "hits"
    SADetectorsSearchResponse
      <$> o .: "took"
      <*> o .: "timed_out"
      <*> o .: "_shards"
      <*> hits .: "total"
      <*> hits .:? "max_score"
      <*> hits .:? "hits" .!= []

instance ToJSON SADetectorsSearchResponse where
  toJSON SADetectorsSearchResponse {..} =
    object
      [ "took" .= saDetectorsSearchResponseTook,
        "timed_out" .= saDetectorsSearchResponseTimedOut,
        "_shards" .= saDetectorsSearchResponseShards,
        "hits"
          .= object
            [ "total" .= saDetectorsSearchResponseTotal,
              "max_score" .= saDetectorsSearchResponseMaxScore,
              "hits" .= saDetectorsSearchResponseHits
            ]
      ]

-- | Project the decoded 'SADetector' list out of a
-- 'SADetectorsSearchResponse' (convenience for callers who only want
-- the detectors and not the paging envelope). Mirrors
-- 'saRulesSearchResponseRules'.
saDetectorsSearchResponseDetectors :: SADetectorsSearchResponse -> [SADetector]
saDetectorsSearchResponseDetectors = map saDetectorHitSource . saDetectorsSearchResponseHits

-- | Response body for
-- @DELETE /_plugins/_security_analytics/detectors/{detector_id}@. The
-- Security Analytics plugin delegates the delete to the standard
-- OpenSearch delete-document operation, so the body never carries an
-- @acknowledged@ key — an 'Acknowledged' decoder would raise
-- 'EsProtocolException' at runtime (same deviation pattern as the
-- Alerting 'DeleteMonitorResponse' and bloodhound-04f.3.13 rethrottle).
--
-- The exact shape is version-dependent (live-verified in bead
-- bloodhound-z5j):
--
-- * OS 2.x and 3.x return a minimal @_id@ + @_version@ envelope; the
--   indexing-metadata fields (@_index@, @result@, @_shards@,
--   @_seq_no@, ...) are omitted entirely.
-- * OS 1.3.x does not ship the Security Analytics plugin at all, so
--   the endpoint is unreachable there.
--
-- Only @_id@ and @_version@ are present, so they are the sole required
-- fields; the rest are 'Maybe'. Modelled distinctly under an
-- @SA@-prefixed name so a plugin-specific response shape belongs to its
-- own type.
data DeleteSADetectorResponse = DeleteSADetectorResponse
  { deleteSADetectorResponseId :: Text,
    deleteSADetectorResponseVersion :: Int64,
    deleteSADetectorResponseIndex :: Maybe Text,
    deleteSADetectorResponseResult :: Maybe Text,
    deleteSADetectorResponseForcedRefresh :: Maybe Bool,
    deleteSADetectorResponseShards :: Maybe SADetectorsShards,
    deleteSADetectorResponseSeqNo :: Maybe Int64,
    deleteSADetectorResponsePrimaryTerm :: Maybe Int64
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteSADetectorResponse where
  parseJSON = withObject "DeleteSADetectorResponse" $ \o ->
    DeleteSADetectorResponse
      <$> o .: "_id"
      <*> o .: "_version"
      <*> o .:? "_index"
      <*> o .:? "result"
      <*> o .:? "forced_refresh"
      <*> o .:? "_shards"
      <*> o .:? "_seq_no"
      <*> o .:? "_primary_term"

instance ToJSON DeleteSADetectorResponse where
  toJSON DeleteSADetectorResponse {..} =
    omitNulls
      [ "_id" .= deleteSADetectorResponseId,
        "_version" .= deleteSADetectorResponseVersion,
        "_index" .= deleteSADetectorResponseIndex,
        "result" .= deleteSADetectorResponseResult,
        "forced_refresh" .= deleteSADetectorResponseForcedRefresh,
        "_shards" .= deleteSADetectorResponseShards,
        "_seq_no" .= deleteSADetectorResponseSeqNo,
        "_primary_term" .= deleteSADetectorResponsePrimaryTerm
      ]

-- =========================================================================
-- Mappings API
-- =========================================================================

-- | The leaf property object (@{path, type}@) carried inside the
-- @properties@ map of every Mappings API body and response. The
-- @type@ field is conventionally @"alias"@ but the server may emit
-- other type discriminators, so it is typed as 'Text' rather than an
-- enum. Any forward-compat key round-trips via
-- 'saMappingPropertyOther' (mirrors the catch-all design of
-- 'SADetector' et al.).
data SAMappingProperty = SAMappingProperty
  { saMappingPropertyPath :: Maybe Text,
    saMappingPropertyType :: Maybe Text,
    saMappingPropertyOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SAMappingProperty where
  toJSON p =
    case saMappingPropertyOther p of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "path" .= saMappingPropertyPath p,
          "type" .= saMappingPropertyType p
        ]

instance FromJSON SAMappingProperty where
  parseJSON = withObject "SAMappingProperty" $ \o ->
    SAMappingProperty
      <$> o .:? "path"
      <*> o .:? "type"
      <*> pure (Object o)

-- | The @{properties: {...}}@ sub-object reused by the create-mappings
-- request (@alias_mappings@) and by the get-mappings \/ view-mappings
-- responses (@mappings.properties@ \/ top-level @properties@). The
-- property map is keyed by the source field name (e.g.
-- @"windows-event_data-CommandLine"@); unknown keys round-trip via
-- 'saMappingsBodyOther'.
data SAMappingsBody = SAMappingsBody
  { saMappingsBodyProperties :: Map Text SAMappingProperty,
    saMappingsBodyOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SAMappingsBody where
  toJSON b =
    case saMappingsBodyOther b of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed = ["properties" .= saMappingsBodyProperties b]

instance FromJSON SAMappingsBody where
  parseJSON = withObject "SAMappingsBody" $ \o ->
    SAMappingsBody
      <$> o .:? "properties" .!= mempty
      <*> pure (Object o)

-- | The per-index body of a get-mappings response
-- (@{mappings: {properties: {...}}}@). The outer key of a
-- 'SAGetMappingsResponse' is the index name itself.
data SAMappingsIndexBody = SAMappingsIndexBody
  { saMappingsIndexBodyMappings :: SAMappingsBody,
    saMappingsIndexBodyOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SAMappingsIndexBody where
  toJSON b =
    case saMappingsIndexBodyOther b of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed = ["mappings" .= saMappingsIndexBodyMappings b]

instance FromJSON SAMappingsIndexBody where
  parseJSON = withObject "SAMappingsIndexBody" $ \o ->
    SAMappingsIndexBody
      <$> o .: "mappings"
      <*> pure (Object o)

-- | Response body for
-- @GET /_plugins/_security_analytics/mappings?index_name={name}@,
-- keyed by index name
-- (@{<index_name>: {mappings: {properties: {...}}}}@). Modelled as a
-- 'Map' so the index-name keys decode directly; the per-index value is
-- 'SAMappingsIndexBody'.
type SAGetMappingsResponse = Map Text SAMappingsIndexBody

-- | Request body for
-- @GET /_plugins/_security_analytics/mappings/view@: the index whose
-- fields should be inspected and the log type (rule topic) whose
-- mapping view is requested. Sent as the body of a GET (the server
-- requires the parameters in the request body, not the query string).
data SAMappingsViewRequest = SAMappingsViewRequest
  { saMappingsViewIndexName :: Text,
    saMappingsViewRuleTopic :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON SAMappingsViewRequest where
  toJSON r =
    object
      [ "index_name" .= saMappingsViewIndexName r,
        "rule_topic" .= saMappingsViewRuleTopic r
      ]

instance FromJSON SAMappingsViewRequest where
  parseJSON = withObject "SAMappingsViewRequest" $ \o ->
    SAMappingsViewRequest
      <$> o .: "index_name"
      <*> o .: "rule_topic"

-- | Response body for
-- @GET /_plugins/_security_analytics/mappings/view@. The @properties@
-- map pairs each candidate alias name with its @{path, type}@ leaf
-- ('SAMappingProperty'); @unmapped_index_fields@ lists the source
-- fields that have no mapping. Any forward-compat key round-trips via
-- 'saMappingsViewResponseOther'.
data SAMappingsViewResponse = SAMappingsViewResponse
  { saMappingsViewResponseProperties :: Map Text SAMappingProperty,
    saMappingsViewResponseUnmappedIndexFields :: [Text],
    saMappingsViewResponseOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SAMappingsViewResponse where
  toJSON r =
    case saMappingsViewResponseOther r of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "properties" .= saMappingsViewResponseProperties r,
          "unmapped_index_fields" .= saMappingsViewResponseUnmappedIndexFields r
        ]

instance FromJSON SAMappingsViewResponse where
  parseJSON = withObject "SAMappingsViewResponse" $ \o ->
    SAMappingsViewResponse
      <$> o .:? "properties" .!= mempty
      <*> o .:? "unmapped_index_fields" .!= []
      <*> pure (Object o)

-- | Request body for
-- @POST /_plugins/_security_analytics/mappings@ (create mappings).
-- The @alias_mappings@ ('SAMappingsBody') carry the explicit
-- @{properties: {...}}@ to persist; @partial@ (when @'Just' True@)
-- allows creating a partial mapping. The server acknowledges with the
-- standard @{"acknowledged": true}@ envelope (decoded as the shared
-- 'Acknowledged' type, re-exported from
-- "Database.Bloodhound.Common.Requests").
data SACreateMappingsRequest = SACreateMappingsRequest
  { saCreateMappingsIndexName :: Text,
    saCreateMappingsRuleTopic :: Text,
    saCreateMappingsPartial :: Maybe Bool,
    saCreateMappingsAliasMappings :: SAMappingsBody
  }
  deriving stock (Eq, Show)

instance ToJSON SACreateMappingsRequest where
  toJSON r =
    omitNulls
      [ "index_name" .= saCreateMappingsIndexName r,
        "rule_topic" .= saCreateMappingsRuleTopic r,
        "partial" .= saCreateMappingsPartial r,
        "alias_mappings" .= saCreateMappingsAliasMappings r
      ]

instance FromJSON SACreateMappingsRequest where
  parseJSON = withObject "SACreateMappingsRequest" $ \o ->
    SACreateMappingsRequest
      <$> o .: "index_name"
      <*> o .: "rule_topic"
      <*> o .:? "partial"
      <*> o .: "alias_mappings"

-- | Request body for
-- @PUT /_plugins/_security_analytics/mappings@ (update mappings): the
-- index name, the source @field@ to map, and the @alias@ name to
-- assign it. The server acknowledges with the standard
-- @{"acknowledged": true}@ envelope ('Acknowledged').
data SAUpdateMappingsRequest = SAUpdateMappingsRequest
  { saUpdateMappingsIndexName :: Text,
    saUpdateMappingsField :: Text,
    saUpdateMappingsAlias :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON SAUpdateMappingsRequest where
  toJSON r =
    object
      [ "index_name" .= saUpdateMappingsIndexName r,
        "field" .= saUpdateMappingsField r,
        "alias" .= saUpdateMappingsAlias r
      ]

instance FromJSON SAUpdateMappingsRequest where
  parseJSON = withObject "SAUpdateMappingsRequest" $ \o ->
    SAUpdateMappingsRequest
      <$> o .: "index_name"
      <*> o .: "field"
      <*> o .: "alias"

-- =========================================================================
-- Alerts API
-- =========================================================================
--

-- $alertsapi
--
-- The Security Analytics plugin dispatches an alert document whenever a
-- detector trigger fires (see
-- <https://docs.opensearch.org/latest/security-analytics/api-tools/alert-finding-api/>).
-- Two endpoints are modelled here: the listing endpoint
-- (@GET \/\/_plugins\/_security_analytics\/alerts@, 'SAGetAlertsOptions')
-- and the per-detector acknowledge endpoint
-- (@POST \/\/_plugins\/_security_analytics\/detectors\/{detector_id}\/_acknowledge\/alerts@,
-- 'AcknowledgeSADetectorAlertsRequest'). Both share the same per-alert
-- 'SAAlert' shape (typed shell plus an opaque 'Value' catch-all for
-- forward-compat), mirroring the design of 'SADetector' and the sibling
-- Alerting 'Alert'.
--
-- Wire gotchas pinned by the docs:
--
-- * The @severity@ field is typed as 'Text' because the wire emits a
--   string-encoded integer (e.g. @"1"@); sometimes @null@. Mirrors the
--   Alerting precedent and 'SATrigger' @severity@.
-- * Timestamps (@start_time@, @end_time@, @acknowledged_time@,
--   @last_notification_time@) are ISO-8601 strings or @null@; typed as
--   @'Maybe' 'Text'@ and left to the caller to parse, since the docs do
--   not commit to a single timestamp format across endpoints.
-- * The acknowledge response carries three array keys (@acknowledged@,
--   @failed@, @missing@); the @failed@ and @missing@ shapes are
--   undocumented, so they are decoded as opaque 'Value's.

-- | The @state@ field of a Security Analytics alert document, and the
-- @alertState@ query parameter of 'SAGetAlertsOptions'. The five
-- documented values are given dedicated constructors; any future value
-- falls through to 'SAAlertStateOther' rather than parse-failing. The
-- enum matches the Alerting 'AlertState' surface but is replicated here
-- under an @SA@-prefixed name to keep plugin-specific types in their
-- own module (the Alerting and Security Analytics @state@ enums happen
-- to coincide today; they are not guaranteed to).
data SAAlertState
  = SAAlertStateActive
  | SAAlertStateAcknowledged
  | SAAlertStateCompleted
  | SAAlertStateError
  | SAAlertStateDeleted
  | SAAlertStateOther Text
  deriving stock (Eq, Show)

-- | Wire string for an 'SAAlertState'.
saAlertStateText :: SAAlertState -> Text
saAlertStateText = \case
  SAAlertStateActive -> "ACTIVE"
  SAAlertStateAcknowledged -> "ACKNOWLEDGED"
  SAAlertStateCompleted -> "COMPLETED"
  SAAlertStateError -> "ERROR"
  SAAlertStateDeleted -> "DELETED"
  SAAlertStateOther t -> t

instance ToJSON SAAlertState where
  toJSON = toJSON . saAlertStateText

instance FromJSON SAAlertState where
  parseJSON = withText "SAAlertState" $ \t ->
    pure $
      case t of
        "ACTIVE" -> SAAlertStateActive
        "ACKNOWLEDGED" -> SAAlertStateAcknowledged
        "COMPLETED" -> SAAlertStateCompleted
        "ERROR" -> SAAlertStateError
        "DELETED" -> SAAlertStateDeleted
        other -> SAAlertStateOther other

-- | Query-string parameters accepted by
-- @GET /_plugins/_security_analytics/alerts@. Every field is optional;
-- 'defaultSAGetAlertsOptions' produces an empty parameter list,
-- reproducing the plain no-arg GET. The server requires exactly one of
-- 'saGetAlertsOptionsDetectorId' \/ 'saGetAlertsOptionsDetectorType' to
-- be set (the docs mark each as \"optional when the other is
-- specified\"); this constraint is enforced by the server, not by this
-- type. The remaining parameters mirror the Alerting
-- 'GetAlertsOptions' surface (filtering by @alertState@ \/
-- @severityLevel@, pagination via @size@ \/ @startIndex@, sort via
-- @sortString@ \/ @sortOrder@ \/ @missing@, free-text @searchString@),
-- but use snake_case @start_index@ instead of the Alerting plugin's
-- camelCase @startIndex@ — these are distinct plugin routes and the
-- casings genuinely differ on the wire.
data SAGetAlertsOptions = SAGetAlertsOptions
  { saGetAlertsOptionsDetectorId :: Maybe Text,
    saGetAlertsOptionsDetectorType :: Maybe Text,
    saGetAlertsOptionsSeverityLevel :: Maybe Text,
    saGetAlertsOptionsAlertState :: Maybe SAAlertState,
    saGetAlertsOptionsSortString :: Maybe Text,
    saGetAlertsOptionsSortOrder :: Maybe Text,
    saGetAlertsOptionsMissing :: Maybe [Text],
    saGetAlertsOptionsSize :: Maybe Int,
    saGetAlertsOptionsStartIndex :: Maybe Int,
    saGetAlertsOptionsSearchString :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the plain
-- @GET /_plugins/_security_analytics/alerts@ (server defaults apply, but
-- the server still requires a @detector_id@ or @detectorType@ —
-- 'defaultSAGetAlertsOptions' is therefore only useful when combined
-- with one of those two fields, or when the caller wires them in via
-- record update).
defaultSAGetAlertsOptions :: SAGetAlertsOptions
defaultSAGetAlertsOptions =
  SAGetAlertsOptions
    { saGetAlertsOptionsDetectorId = Nothing,
      saGetAlertsOptionsDetectorType = Nothing,
      saGetAlertsOptionsSeverityLevel = Nothing,
      saGetAlertsOptionsAlertState = Nothing,
      saGetAlertsOptionsSortString = Nothing,
      saGetAlertsOptionsSortOrder = Nothing,
      saGetAlertsOptionsMissing = Nothing,
      saGetAlertsOptionsSize = Nothing,
      saGetAlertsOptionsStartIndex = Nothing,
      saGetAlertsOptionsSearchString = Nothing
    }

-- | Render a 'SAGetAlertsOptions' to the query-string pairs accepted by
-- the get-alerts endpoint. Fields set to 'Nothing' are omitted (not
-- rendered with an empty value). The @sortOrder@ parameter is kept as
-- raw 'Text' (the docs do not enumerate its allowed values, so no
-- closed enum is shipped — pass @"asc"@ or @"desc"@).
saGetAlertsOptionsParams :: SAGetAlertsOptions -> [(Text, Maybe Text)]
saGetAlertsOptionsParams SAGetAlertsOptions {..} =
  catMaybes
    [ ("detector_id",) . Just <$> saGetAlertsOptionsDetectorId,
      ("detectorType",) . Just <$> saGetAlertsOptionsDetectorType,
      ("severityLevel",) . Just <$> saGetAlertsOptionsSeverityLevel,
      ("alertState",) . Just . saAlertStateText <$> saGetAlertsOptionsAlertState,
      ("sortString",) . Just <$> saGetAlertsOptionsSortString,
      ("sortOrder",) . Just <$> saGetAlertsOptionsSortOrder,
      ("missing",) . Just . T.intercalate "," <$> saGetAlertsOptionsMissing,
      ("size",) . Just . T.pack . show <$> saGetAlertsOptionsSize,
      ("startIndex",) . Just . T.pack . show <$> saGetAlertsOptionsStartIndex,
      ("searchString",) . Just <$> saGetAlertsOptionsSearchString
    ]

-- | The @action_execution_results[]@ sub-object on an alert. The three
-- documented fields are typed; any forward-compat key round-trips via
-- 'saActionExecutionResultOther'. @last_execution_time@ is an epoch-millis
-- integer on the wire.
data SAActionExecutionResult = SAActionExecutionResult
  { saActionExecutionResultActionId :: Maybe Text,
    saActionExecutionResultLastExecutionTime :: Maybe Int64,
    saActionExecutionResultThrottledCount :: Maybe Int64,
    saActionExecutionResultOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SAActionExecutionResult where
  toJSON r =
    case saActionExecutionResultOther r of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "action_id" .= saActionExecutionResultActionId r,
          "last_execution_time" .= saActionExecutionResultLastExecutionTime r,
          "throttled_count" .= saActionExecutionResultThrottledCount r
        ]

instance FromJSON SAActionExecutionResult where
  parseJSON = withObject "SAActionExecutionResult" $ \o ->
    SAActionExecutionResult
      <$> o .:? "action_id"
      <*> o .:? "last_execution_time"
      <*> o .:? "throttled_count"
      <*> pure (Object o)

-- | A single Security Analytics alert document, as returned by
-- @GET /_plugins/_security_analytics/alerts@ (in the @alerts[]@ array of
-- 'SAGetAlertsResponse') and by the acknowledge endpoint (in the
-- @acknowledged[]@ array of 'AcknowledgeSADetectorAlertsResponse').
--
-- Typed fields cover every key documented on the get-alerts response;
-- unknown keys round-trip via 'saAlertOther'. Field-level notes:
--
-- * @version@ is a server-managed integer (the docs example shows a
--   negative value @-3@); typed as 'Int64'.
-- * @schema_version@ is a separate integer from @version@ and is
--   @0@-@4@ depending on alert age.
-- * @severity@ is a string-encoded integer (@\"1\"@..@\"4\"@) or
--   @null@; typed as 'Text' to round-trip both.
-- * @alert_history@ is documented as an array but its element shape is
--   unspecified; decoded as an opaque 'Value'.
-- * Timestamps are ISO-8601 strings or @null@.
data SAAlert = SAAlert
  { saAlertDetectorId :: Maybe Text,
    saAlertId :: Maybe Text,
    saAlertVersion :: Maybe Int64,
    saAlertSchemaVersion :: Maybe Int64,
    saAlertTriggerId :: Maybe Text,
    saAlertTriggerName :: Maybe Text,
    saAlertFindingIds :: Maybe [Text],
    saAlertRelatedDocIds :: Maybe [Text],
    saAlertState :: Maybe SAAlertState,
    saAlertErrorMessage :: Maybe Text,
    saAlertHistory :: Value,
    saAlertSeverity :: Maybe Text,
    saAlertActionExecutionResults :: Maybe [SAActionExecutionResult],
    saAlertStartTime :: Maybe Text,
    saAlertLastNotificationTime :: Maybe Text,
    saAlertEndTime :: Maybe Text,
    saAlertAcknowledgedTime :: Maybe Text,
    saAlertOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SAAlert where
  toJSON a =
    case saAlertOther a of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "detector_id" .= saAlertDetectorId a,
          "id" .= saAlertId a,
          "version" .= saAlertVersion a,
          "schema_version" .= saAlertSchemaVersion a,
          "trigger_id" .= saAlertTriggerId a,
          "trigger_name" .= saAlertTriggerName a,
          "finding_ids" .= saAlertFindingIds a,
          "related_doc_ids" .= saAlertRelatedDocIds a,
          "state" .= saAlertState a,
          "error_message" .= saAlertErrorMessage a,
          "alert_history" .= saAlertHistory a,
          "severity" .= saAlertSeverity a,
          "action_execution_results" .= saAlertActionExecutionResults a,
          "start_time" .= saAlertStartTime a,
          "last_notification_time" .= saAlertLastNotificationTime a,
          "end_time" .= saAlertEndTime a,
          "acknowledged_time" .= saAlertAcknowledgedTime a
        ]

instance FromJSON SAAlert where
  parseJSON = withObject "SAAlert" $ \o ->
    SAAlert
      <$> o .:? "detector_id"
      <*> o .:? "id"
      <*> o .:? "version"
      <*> o .:? "schema_version"
      <*> o .:? "trigger_id"
      <*> o .:? "trigger_name"
      <*> o .:? "finding_ids"
      <*> o .:? "related_doc_ids"
      <*> o .:? "state"
      <*> o .:? "error_message"
      <*> o .:? "alert_history" .!= Null
      <*> o .:? "severity"
      <*> o .:? "action_execution_results"
      <*> o .:? "start_time"
      <*> o .:? "last_notification_time"
      <*> o .:? "end_time"
      <*> o .:? "acknowledged_time"
      <*> pure (Object o)

-- | Response envelope for @GET /_plugins/_security_analytics/alerts@
-- (@{alerts, total_alerts, detectorType}@). @total_alerts@ and
-- @detectorType@ are decoded leniently (they are documented but the
-- live wire has been observed to drop @detectorType@ on some builds);
-- the @alerts@ array is strict.
data SAGetAlertsResponse = SAGetAlertsResponse
  { saGetAlertsResponseAlerts :: [SAAlert],
    saGetAlertsResponseTotalAlerts :: Maybe Int64,
    saGetAlertsResponseDetectorType :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SAGetAlertsResponse where
  parseJSON = withObject "SAGetAlertsResponse" $ \o ->
    SAGetAlertsResponse
      <$> o .:? "alerts" .!= []
      <*> o .:? "total_alerts"
      <*> o .:? "detectorType"

instance ToJSON SAGetAlertsResponse where
  toJSON r =
    omitNulls
      [ "alerts" .= saGetAlertsResponseAlerts r,
        "total_alerts" .= saGetAlertsResponseTotalAlerts r,
        "detectorType" .= saGetAlertsResponseDetectorType r
      ]

-- | Request body for
-- @POST /_plugins/_security_analytics/detectors/{detector_id}/_acknowledge/alerts@.
-- Wraps a list of alert ids; rendered on the wire as
-- @{"alerts":[id1, id2, ...]}@ (note: snake_case key @alerts@, mirroring
-- the Alerting plugin's 'AcknowledgeAlertRequest'; contrast with the
-- correlation-alerts acknowledge, which uses camelCase @alertIds@).
newtype AcknowledgeSADetectorAlertsRequest = AcknowledgeSADetectorAlertsRequest
  { acknowledgeSADetectorAlertsRequestAlerts :: [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON AcknowledgeSADetectorAlertsRequest where
  toJSON r = object ["alerts" .= acknowledgeSADetectorAlertsRequestAlerts r]

instance FromJSON AcknowledgeSADetectorAlertsRequest where
  parseJSON = withObject "AcknowledgeSADetectorAlertsRequest" $ \o ->
    AcknowledgeSADetectorAlertsRequest <$> o .:? "alerts" .!= []

-- | Response body for the per-detector alerts acknowledge endpoint. The
-- @acknowledged@ array carries the same 'SAAlert' shape as the get-alerts
-- response; @failed@ and @missing@ are documented as arrays but their
-- element shapes are unspecified, so they are decoded as opaque 'Value's.
data AcknowledgeSADetectorAlertsResponse = AcknowledgeSADetectorAlertsResponse
  { acknowledgeSADetectorAlertsResponseAcknowledged :: [SAAlert],
    acknowledgeSADetectorAlertsResponseFailed :: Value,
    acknowledgeSADetectorAlertsResponseMissing :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON AcknowledgeSADetectorAlertsResponse where
  parseJSON = withObject "AcknowledgeSADetectorAlertsResponse" $ \o ->
    AcknowledgeSADetectorAlertsResponse
      <$> o .:? "acknowledged" .!= []
      <*> o .:? "failed" .!= Null
      <*> o .:? "missing" .!= Null

instance ToJSON AcknowledgeSADetectorAlertsResponse where
  toJSON r =
    omitNulls
      [ "acknowledged" .= acknowledgeSADetectorAlertsResponseAcknowledged r,
        "failed" .= acknowledgeSADetectorAlertsResponseFailed r,
        "missing" .= acknowledgeSADetectorAlertsResponseMissing r
      ]

-- =========================================================================
-- Findings API
-- =========================================================================
--

-- $findingsapi
--
-- A finding is the per-match record produced by a detector rule against
-- an indexed log document (see
-- <https://docs.opensearch.org/latest/security-analytics/api-tools/alert-finding-api/#get-findings>).
-- Only the listing endpoint
-- (@GET \/\/_plugins\/_security_analytics\/findings\/_search@) is
-- documented; per-id GET is not. The response envelope diverges from a
-- standard OpenSearch search response: it carries
-- @{total_findings, findings: [...]}@ with the findings inline (not
-- wrapped in @hits.hits[]._source@).
--
-- Wire gotchas:
--
-- * @detectorId@ is camelCase in the findings response, whereas the
--   alerts response uses snake_case @detector_id@ — these are real
--   wire-format inconsistencies, not typos.
-- * @timestamp@ is an epoch-millis integer.
-- * @document_list[].document@ is a /string/ containing JSON, not a
--   nested object; typed as 'Text'.
-- * @queries[].tags@ is an array of strings (severity + log type).

-- | The @detectionType@ query parameter on the findings search endpoint.
-- @rule@ fetches findings produced by the detector's Sigma rule;
-- @threat@ fetches threat-intel-feed findings. Unknown values fall
-- through to 'SADetectionTypeOther' (mirrors the 'SAAlertState' design).
data SADetectionType
  = SADetectionTypeRule
  | SADetectionTypeThreat
  | SADetectionTypeOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'SADetectionType'.
saDetectionTypeText :: SADetectionType -> Text
saDetectionTypeText = \case
  SADetectionTypeRule -> "rule"
  SADetectionTypeThreat -> "threat"
  SADetectionTypeOther t -> t

instance ToJSON SADetectionType where
  toJSON = toJSON . saDetectionTypeText

instance FromJSON SADetectionType where
  parseJSON = withText "SADetectionType" $ \t ->
    pure $
      case t of
        "rule" -> SADetectionTypeRule
        "threat" -> SADetectionTypeThreat
        other -> SADetectionTypeOther other

-- | The @severity@ query parameter on the findings search endpoint.
-- Unknown values fall through to 'SASeverityOther'.
data SASeverity
  = SASeverityCritical
  | SASeverityHigh
  | SASeverityMedium
  | SASeverityLow
  | SASeverityOther Text
  deriving stock (Eq, Show)

-- | Wire string for an 'SASeverity'.
saSeverityText :: SASeverity -> Text
saSeverityText = \case
  SASeverityCritical -> "critical"
  SASeverityHigh -> "high"
  SASeverityMedium -> "medium"
  SASeverityLow -> "low"
  SASeverityOther t -> t

instance ToJSON SASeverity where
  toJSON = toJSON . saSeverityText

instance FromJSON SASeverity where
  parseJSON = withText "SASeverity" $ \t ->
    pure $
      case t of
        "critical" -> SASeverityCritical
        "high" -> SASeverityHigh
        "medium" -> SASeverityMedium
        "low" -> SASeverityLow
        other -> SASeverityOther other

-- | Query-string parameters accepted by
-- @GET /_plugins/_security_analytics/findings/_search@. Every field is
-- optional; 'defaultSASearchFindingsOptions' produces an empty parameter
-- list (the server returns the first page of all findings). The
-- @detector_type@ filter (snake_case) takes a log type name; the
-- @detectionType@ filter (camelCase) takes a 'SADetectionType' enum
-- value — note the inconsistent casing across the two parameters on the
-- same endpoint.
data SASearchFindingsOptions = SASearchFindingsOptions
  { saSearchFindingsOptionsDetectorId :: Maybe Text,
    saSearchFindingsOptionsDetectorType :: Maybe Text,
    saSearchFindingsOptionsSortOrder :: Maybe Text,
    saSearchFindingsOptionsSize :: Maybe Int,
    saSearchFindingsOptionsStartIndex :: Maybe Int,
    saSearchFindingsOptionsDetectionType :: Maybe SADetectionType,
    saSearchFindingsOptionsSeverity :: Maybe SASeverity
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the plain
-- @GET /_plugins/_security_analytics/findings/_search@.
defaultSASearchFindingsOptions :: SASearchFindingsOptions
defaultSASearchFindingsOptions =
  SASearchFindingsOptions
    { saSearchFindingsOptionsDetectorId = Nothing,
      saSearchFindingsOptionsDetectorType = Nothing,
      saSearchFindingsOptionsSortOrder = Nothing,
      saSearchFindingsOptionsSize = Nothing,
      saSearchFindingsOptionsStartIndex = Nothing,
      saSearchFindingsOptionsDetectionType = Nothing,
      saSearchFindingsOptionsSeverity = Nothing
    }

-- | Render a 'SASearchFindingsOptions' to the query-string pairs accepted
-- by the findings search endpoint. Fields set to 'Nothing' are omitted.
saSearchFindingsOptionsParams :: SASearchFindingsOptions -> [(Text, Maybe Text)]
saSearchFindingsOptionsParams SASearchFindingsOptions {..} =
  catMaybes
    [ ("detector_id",) . Just <$> saSearchFindingsOptionsDetectorId,
      ("detectorType",) . Just <$> saSearchFindingsOptionsDetectorType,
      ("sortOrder",) . Just <$> saSearchFindingsOptionsSortOrder,
      ("size",) . Just . T.pack . show <$> saSearchFindingsOptionsSize,
      ("startIndex",) . Just . T.pack . show <$> saSearchFindingsOptionsStartIndex,
      ("detectionType",) . Just . saDetectionTypeText <$> saSearchFindingsOptionsDetectionType,
      ("severity",) . Just . saSeverityText <$> saSearchFindingsOptionsSeverity
    ]

-- | The @queries[]@ sub-object inside a finding: the Sigma rule id, its
-- name, the matched fields, the rendered query string, and the rule
-- tags (severity + log type). Typed shell plus opaque catch-all.
data SAFindingQuery = SAFindingQuery
  { saFindingQueryId :: Maybe Text,
    saFindingQueryName :: Maybe Text,
    saFindingQueryFields :: Maybe [Text],
    saFindingQueryQuery :: Maybe Text,
    saFindingQueryTags :: Maybe [Text],
    saFindingQueryOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SAFindingQuery where
  toJSON q =
    case saFindingQueryOther q of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "id" .= saFindingQueryId q,
          "name" .= saFindingQueryName q,
          "fields" .= saFindingQueryFields q,
          "query" .= saFindingQueryQuery q,
          "tags" .= saFindingQueryTags q
        ]

instance FromJSON SAFindingQuery where
  parseJSON = withObject "SAFindingQuery" $ \o ->
    SAFindingQuery
      <$> o .:? "id"
      <*> o .:? "name"
      <*> o .:? "fields"
      <*> o .:? "query"
      <*> o .:? "tags"
      <*> pure (Object o)

-- | The @document_list[]@ sub-object inside a finding: the document's
-- index, id, found flag, and the source document serialised as a JSON
-- /string/ (NOT a nested object — the server stringifies the source).
data SAFindingDocument = SAFindingDocument
  { saFindingDocumentIndex :: Maybe Text,
    saFindingDocumentId :: Maybe Text,
    saFindingDocumentFound :: Maybe Bool,
    saFindingDocumentDocument :: Maybe Text,
    saFindingDocumentOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SAFindingDocument where
  toJSON d =
    case saFindingDocumentOther d of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "index" .= saFindingDocumentIndex d,
          "id" .= saFindingDocumentId d,
          "found" .= saFindingDocumentFound d,
          "document" .= saFindingDocumentDocument d
        ]

instance FromJSON SAFindingDocument where
  parseJSON = withObject "SAFindingDocument" $ \o ->
    SAFindingDocument
      <$> o .:? "index"
      <*> o .:? "id"
      <*> o .:? "found"
      <*> o .:? "document"
      <*> pure (Object o)

-- | A single finding document, as returned in the @findings[]@ array of
-- 'SASearchFindingsResponse'. Note the camelCase @detectorId@ (the
-- alerts API uses snake_case @detector_id@ — these genuinely differ on
-- the wire). @timestamp@ is an epoch-millis integer.
data SAFinding = SAFinding
  { saFindingDetectorId :: Maybe Text,
    saFindingId :: Maybe Text,
    saFindingRelatedDocIds :: Maybe [Text],
    saFindingIndex :: Maybe Text,
    saFindingQueries :: Maybe [SAFindingQuery],
    saFindingTimestamp :: Maybe Int64,
    saFindingDocumentList :: Maybe [SAFindingDocument],
    saFindingOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SAFinding where
  toJSON f =
    case saFindingOther f of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "detectorId" .= saFindingDetectorId f,
          "id" .= saFindingId f,
          "related_doc_ids" .= saFindingRelatedDocIds f,
          "index" .= saFindingIndex f,
          "queries" .= saFindingQueries f,
          "timestamp" .= saFindingTimestamp f,
          "document_list" .= saFindingDocumentList f
        ]

instance FromJSON SAFinding where
  parseJSON = withObject "SAFinding" $ \o ->
    SAFinding
      <$> o .:? "detectorId"
      <*> o .:? "id"
      <*> o .:? "related_doc_ids"
      <*> o .:? "index"
      <*> o .:? "queries"
      <*> o .:? "timestamp"
      <*> o .:? "document_list"
      <*> pure (Object o)

-- | Response envelope for
-- @GET /_plugins/_security_analytics/findings/_search@
-- (@{total_findings, findings: [...]}@). Note this is NOT the standard
-- OpenSearch search envelope (no @took@, no @hits@ wrapper); the
-- Security Analytics plugin returns the findings inline.
data SASearchFindingsResponse = SASearchFindingsResponse
  { saSearchFindingsResponseTotalFindings :: Maybe Int64,
    saSearchFindingsResponseFindings :: [SAFinding]
  }
  deriving stock (Eq, Show)

instance FromJSON SASearchFindingsResponse where
  parseJSON = withObject "SASearchFindingsResponse" $ \o ->
    SASearchFindingsResponse
      <$> o .:? "total_findings"
      <*> o .:? "findings" .!= []

instance ToJSON SASearchFindingsResponse where
  toJSON r =
    omitNulls
      [ "total_findings" .= saSearchFindingsResponseTotalFindings r,
        "findings" .= saSearchFindingsResponseFindings r
      ]

-- =========================================================================
-- Correlation API
-- =========================================================================
--

-- $correlationapi
--
-- The correlation engine correlates findings produced by different
-- detectors against different log types and dispatches correlation
-- alerts when a correlation rule matches (see
-- <https://docs.opensearch.org/latest/security-analytics/api-tools/correlation-eng/>).
-- Five endpoints are modelled here:
--
-- * [@POST \/\/correlation\/rules@] 'CreateSACorrelationRuleRequest' —
--   create a correlation rule from a list of index\/query\/category
--   triples.
-- * [@GET \/\/correlations@] 'GetSACorrelationsOptions' — list finding
--   correlations within a time window (pairwise @finding1@\/@finding2@).
-- * [@GET \/\/findings\/correlate@] 'FindSACorrelationOptions' — list
--   correlated findings for a given finding id, scored by proximity.
-- * [@GET \/\/correlationAlerts@] 'SearchSACorrelationAlertsOptions' —
--   list correlation alerts, optionally filtered by correlation rule.
-- * [@POST \/\/_acknowledge\/correlationAlerts@]
--   'AcknowledgeSACorrelationAlertsRequest' — acknowledge one or more
--   correlation alerts by id.
--
-- Wire gotchas pinned by the docs:
--
-- * The create endpoint is @POST \/correlation\/rules@ (singular
--   @rule@); the time-window listing endpoint is
--   @GET \/correlations@ (plural). Both are real.
-- * Acknowledge-correlation-alerts uses the path
--   @\/_acknowledge\/correlationAlerts@ (the @_acknowledge@ segment is a
--   sibling of @correlationAlerts@, not nested under it) and the
--   request body key is camelCase @alertIds@ (contrast with the
--   per-detector alerts acknowledge, which uses snake_case @alerts@).
-- * Acknowledge-correlation-alerts response has only
--   @acknowledged@ \/ @failed@ arrays (NO @missing@ key, contrast with
--   per-detector alerts acknowledge).
-- * The pairwise correlations response uses camelCase @logType1@ \/
--   @logType2@; the find-correlation response uses snake_case
--   @detector_type@. Both are real.
-- * The correlation alerts list endpoint is declared as
--   @GET \/correlationAlerts@ in the docs, but its example request uses
--   @GET \/correlations?correlation_rule_id=...@ — an inconsistency in
--   the docs. This module ships the declared path
--   @GET \/correlationAlerts@.

-- | A single entry in a correlation rule's @correlate@ array: the index
-- to search, the query string to apply, and the log type (category) of
-- the index.
data SACorrelateEntry = SACorrelateEntry
  { saCorrelateEntryIndex :: Text,
    saCorrelateEntryQuery :: Text,
    saCorrelateEntryCategory :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON SACorrelateEntry where
  toJSON e =
    object
      [ "index" .= saCorrelateEntryIndex e,
        "query" .= saCorrelateEntryQuery e,
        "category" .= saCorrelateEntryCategory e
      ]

instance FromJSON SACorrelateEntry where
  parseJSON = withObject "SACorrelateEntry" $ \o ->
    SACorrelateEntry
      <$> o .: "index"
      <*> o .: "query"
      <*> o .: "category"

-- | Request body for @POST /_plugins/_security_analytics/correlation/rules@.
-- Carries the list of index\/query\/category triples that define the
-- correlation; rendered as @{"correlate": [...]}@.
newtype CreateSACorrelationRuleRequest = CreateSACorrelationRuleRequest
  { createSACorrelationRuleRequestCorrelate :: [SACorrelateEntry]
  }
  deriving stock (Eq, Show)

instance ToJSON CreateSACorrelationRuleRequest where
  toJSON r = object ["correlate" .= createSACorrelationRuleRequestCorrelate r]

instance FromJSON CreateSACorrelationRuleRequest where
  parseJSON = withObject "CreateSACorrelationRuleRequest" $ \o ->
    CreateSACorrelationRuleRequest <$> o .:? "correlate" .!= []

-- | The @rule@ sub-object in the create-correlation-rule response.
-- @name@ is documented but the docs example returns @null@; typed as
-- 'Maybe' 'Text'. Unknown keys round-trip via 'saCorrelationRuleOther'.
data SACorrelationRule = SACorrelationRule
  { saCorrelationRuleName :: Maybe Text,
    saCorrelationRuleCorrelate :: [SACorrelateEntry],
    saCorrelationRuleOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON SACorrelationRule where
  parseJSON = withObject "SACorrelationRule" $ \o ->
    SACorrelationRule
      <$> o .:? "name"
      <*> o .:? "correlate" .!= []
      <*> pure (Object o)

instance ToJSON SACorrelationRule where
  toJSON r =
    case saCorrelationRuleOther r of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "name" .= saCorrelationRuleName r,
          "correlate" .= saCorrelationRuleCorrelate r
        ]

-- | Response body for @POST /_plugins/_security_analytics/correlation/rules@:
-- the server-assigned @_id@ and @_version@, plus the persisted
-- 'SACorrelationRule'.
data CreateSACorrelationRuleResponse = CreateSACorrelationRuleResponse
  { createSACorrelationRuleResponseId :: Text,
    createSACorrelationRuleResponseVersion :: Int64,
    createSACorrelationRuleResponseRule :: SACorrelationRule
  }
  deriving stock (Eq, Show)

instance FromJSON CreateSACorrelationRuleResponse where
  parseJSON = withObject "CreateSACorrelationRuleResponse" $ \o ->
    CreateSACorrelationRuleResponse
      <$> o .: "_id"
      <*> o .: "_version"
      <*> o .: "rule"

instance ToJSON CreateSACorrelationRuleResponse where
  toJSON r =
    object
      [ "_id" .= createSACorrelationRuleResponseId r,
        "_version" .= createSACorrelationRuleResponseVersion r,
        "rule" .= createSACorrelationRuleResponseRule r
      ]

-- | A single pairwise correlation in the
-- @GET /_plugins/_security_analytics/correlations@ response
-- (@{finding1, logType1, finding2, logType2, rules}@). The wire shape is
-- fixed to exactly two findings (no generalised N-finding array).
-- Unknown keys round-trip via 'saCorrelationFindingOther'.
data SACorrelationFinding = SACorrelationFinding
  { saCorrelationFindingFinding1 :: Maybe Text,
    saCorrelationFindingLogType1 :: Maybe Text,
    saCorrelationFindingFinding2 :: Maybe Text,
    saCorrelationFindingLogType2 :: Maybe Text,
    saCorrelationFindingRules :: Maybe [Text],
    saCorrelationFindingOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON SACorrelationFinding where
  parseJSON = withObject "SACorrelationFinding" $ \o ->
    SACorrelationFinding
      <$> o .:? "finding1"
      <*> o .:? "logType1"
      <*> o .:? "finding2"
      <*> o .:? "logType2"
      <*> o .:? "rules"
      <*> pure (Object o)

instance ToJSON SACorrelationFinding where
  toJSON r =
    case saCorrelationFindingOther r of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "finding1" .= saCorrelationFindingFinding1 r,
          "logType1" .= saCorrelationFindingLogType1 r,
          "finding2" .= saCorrelationFindingFinding2 r,
          "logType2" .= saCorrelationFindingLogType2 r,
          "rules" .= saCorrelationFindingRules r
        ]

-- | Query parameters for @GET /_plugins/_security_analytics/correlations@.
-- Both @start_timestamp@ and @end_timestamp@ are required by the server
-- (epoch-millis integers); the type does not enforce this, leaving the
-- caller to set them via record update on 'defaultGetSACorrelationsOptions'.
data GetSACorrelationsOptions = GetSACorrelationsOptions
  { getSACorrelationsOptionsStartTimestamp :: Maybe Int64,
    getSACorrelationsOptionsEndTimestamp :: Maybe Int64
  }
  deriving stock (Eq, Show)

-- | The empty options record — caller MUST set @start_timestamp@ and
-- @end_timestamp@ before sending (the server rejects the request
-- otherwise).
defaultGetSACorrelationsOptions :: GetSACorrelationsOptions
defaultGetSACorrelationsOptions =
  GetSACorrelationsOptions
    { getSACorrelationsOptionsStartTimestamp = Nothing,
      getSACorrelationsOptionsEndTimestamp = Nothing
    }

-- | Render a 'GetSACorrelationsOptions' to the query-string pairs
-- accepted by the correlations endpoint. Fields set to 'Nothing' are
-- omitted; the caller is responsible for ensuring both are set.
getSACorrelationsOptionsParams :: GetSACorrelationsOptions -> [(Text, Maybe Text)]
getSACorrelationsOptionsParams GetSACorrelationsOptions {..} =
  catMaybes
    [ ("start_timestamp",) . Just . T.pack . show <$> getSACorrelationsOptionsStartTimestamp,
      ("end_timestamp",) . Just . T.pack . show <$> getSACorrelationsOptionsEndTimestamp
    ]

-- | Response body for @GET /_plugins/_security_analytics/correlations@
-- (@{findings: [...]}@ — note the response key is @findings@ even though
-- the endpoint is @correlations@).
newtype GetSACorrelationsResponse = GetSACorrelationsResponse
  { getSACorrelationsResponseFindings :: [SACorrelationFinding]
  }
  deriving stock (Eq, Show)

instance FromJSON GetSACorrelationsResponse where
  parseJSON = withObject "GetSACorrelationsResponse" $ \o ->
    GetSACorrelationsResponse <$> o .:? "findings" .!= []

instance ToJSON GetSACorrelationsResponse where
  toJSON r = object ["findings" .= getSACorrelationsResponseFindings r]

-- | Query parameters for
-- @GET /_plugins/_security_analytics/findings/correlate@. @finding@ and
-- @detector_type@ are required by the server; @nearby_findings@ and
-- @time_window@ are optional. The caller MUST set the two required
-- fields via record update on 'defaultFindSACorrelationOptions'.
data FindSACorrelationOptions = FindSACorrelationOptions
  { findSACorrelationOptionsFinding :: Maybe Text,
    findSACorrelationOptionsDetectorType :: Maybe Text,
    findSACorrelationOptionsNearbyFindings :: Maybe Int,
    findSACorrelationOptionsTimeWindow :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The empty options record — caller MUST set @finding@ and
-- @detector_type@ before sending.
defaultFindSACorrelationOptions :: FindSACorrelationOptions
defaultFindSACorrelationOptions =
  FindSACorrelationOptions
    { findSACorrelationOptionsFinding = Nothing,
      findSACorrelationOptionsDetectorType = Nothing,
      findSACorrelationOptionsNearbyFindings = Nothing,
      findSACorrelationOptionsTimeWindow = Nothing
    }

-- | Render a 'FindSACorrelationOptions' to the query-string pairs
-- accepted by the find-correlation endpoint.
findSACorrelationOptionsParams :: FindSACorrelationOptions -> [(Text, Maybe Text)]
findSACorrelationOptionsParams FindSACorrelationOptions {..} =
  catMaybes
    [ ("finding",) . Just <$> findSACorrelationOptionsFinding,
      ("detector_type",) . Just <$> findSACorrelationOptionsDetectorType,
      ("nearby_findings",) . Just . T.pack . show <$> findSACorrelationOptionsNearbyFindings,
      ("time_window",) . Just <$> findSACorrelationOptionsTimeWindow
    ]

-- | A single scored correlation in the find-correlation response
-- (@{finding, detector_type, score}@). @score@ is a server-computed
-- proximity score (smaller = more relevant); typed as 'Double'.
-- Unknown keys round-trip via 'saCorrelationScoreOther'.
data SACorrelationScore = SACorrelationScore
  { saCorrelationScoreFinding :: Maybe Text,
    saCorrelationScoreDetectorType :: Maybe Text,
    saCorrelationScoreScore :: Maybe Double,
    saCorrelationScoreOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON SACorrelationScore where
  parseJSON = withObject "SACorrelationScore" $ \o ->
    SACorrelationScore
      <$> o .:? "finding"
      <*> o .:? "detector_type"
      <*> o .:? "score"
      <*> pure (Object o)

instance ToJSON SACorrelationScore where
  toJSON r =
    case saCorrelationScoreOther r of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "finding" .= saCorrelationScoreFinding r,
          "detector_type" .= saCorrelationScoreDetectorType r,
          "score" .= saCorrelationScoreScore r
        ]

-- | Response body for
-- @GET /_plugins/_security_analytics/findings/correlate@
-- (@{findings: [...]}@ — the response key is @findings@ here too).
newtype FindSACorrelationResponse = FindSACorrelationResponse
  { findSACorrelationResponseFindings :: [SACorrelationScore]
  }
  deriving stock (Eq, Show)

instance FromJSON FindSACorrelationResponse where
  parseJSON = withObject "FindSACorrelationResponse" $ \o ->
    FindSACorrelationResponse <$> o .:? "findings" .!= []

instance ToJSON FindSACorrelationResponse where
  toJSON r = object ["findings" .= findSACorrelationResponseFindings r]

-- | Query parameters for
-- @GET /_plugins/_security_analytics/correlationAlerts@. The optional
-- @correlation_rule_id@ filters the result to alerts produced by a
-- specific correlation rule.
newtype SearchSACorrelationAlertsOptions = SearchSACorrelationAlertsOptions
  { searchSACorrelationAlertsOptionsCorrelationRuleId :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The empty options record — returns all correlation alerts.
defaultSearchSACorrelationAlertsOptions :: SearchSACorrelationAlertsOptions
defaultSearchSACorrelationAlertsOptions =
  SearchSACorrelationAlertsOptions
    { searchSACorrelationAlertsOptionsCorrelationRuleId = Nothing
    }

-- | Render a 'SearchSACorrelationAlertsOptions' to the query-string pairs
-- accepted by the correlation alerts endpoint.
searchSACorrelationAlertsOptionsParams :: SearchSACorrelationAlertsOptions -> [(Text, Maybe Text)]
searchSACorrelationAlertsOptionsParams SearchSACorrelationAlertsOptions {..} =
  catMaybes
    [ ("correlation_rule_id",) . Just <$> searchSACorrelationAlertsOptionsCorrelationRuleId
    ]

-- | A single correlation alert, as returned in the @correlationAlerts[]@
-- array of 'SearchSACorrelationAlertsResponse' and the @acknowledged[]@
-- array of 'AcknowledgeSACorrelationAlertsResponse'. Carries the same
-- shell as 'SAAlert' (state, severity, timestamps, action execution
-- results) plus the correlation-specific @correlated_finding_ids@,
-- @correlation_rule_id@, and @correlation_rule_name@ fields. @user@ is
-- documented but the docs example returns @null@; typed as
-- 'Maybe' 'Text'. Typed shell plus opaque catch-all.
data SACorrelationAlert = SACorrelationAlert
  { saCorrelationAlertCorrelatedFindingIds :: Maybe [Text],
    saCorrelationAlertCorrelationRuleId :: Maybe Text,
    saCorrelationAlertCorrelationRuleName :: Maybe Text,
    saCorrelationAlertUser :: Maybe Text,
    saCorrelationAlertId :: Maybe Text,
    saCorrelationAlertVersion :: Maybe Int64,
    saCorrelationAlertSchemaVersion :: Maybe Int64,
    saCorrelationAlertTriggerName :: Maybe Text,
    saCorrelationAlertState :: Maybe SAAlertState,
    saCorrelationAlertErrorMessage :: Maybe Text,
    saCorrelationAlertSeverity :: Maybe Text,
    saCorrelationAlertActionExecutionResults :: Maybe [SAActionExecutionResult],
    saCorrelationAlertStartTime :: Maybe Text,
    saCorrelationAlertEndTime :: Maybe Text,
    saCorrelationAlertAcknowledgedTime :: Maybe Text,
    saCorrelationAlertOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON SACorrelationAlert where
  parseJSON = withObject "SACorrelationAlert" $ \o ->
    SACorrelationAlert
      <$> o .:? "correlated_finding_ids"
      <*> o .:? "correlation_rule_id"
      <*> o .:? "correlation_rule_name"
      <*> o .:? "user"
      <*> o .:? "id"
      <*> o .:? "version"
      <*> o .:? "schema_version"
      <*> o .:? "trigger_name"
      <*> o .:? "state"
      <*> o .:? "error_message"
      <*> o .:? "severity"
      <*> o .:? "action_execution_results"
      <*> o .:? "start_time"
      <*> o .:? "end_time"
      <*> o .:? "acknowledged_time"
      <*> pure (Object o)

instance ToJSON SACorrelationAlert where
  toJSON a =
    case saCorrelationAlertOther a of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "correlated_finding_ids" .= saCorrelationAlertCorrelatedFindingIds a,
          "correlation_rule_id" .= saCorrelationAlertCorrelationRuleId a,
          "correlation_rule_name" .= saCorrelationAlertCorrelationRuleName a,
          "user" .= saCorrelationAlertUser a,
          "id" .= saCorrelationAlertId a,
          "version" .= saCorrelationAlertVersion a,
          "schema_version" .= saCorrelationAlertSchemaVersion a,
          "trigger_name" .= saCorrelationAlertTriggerName a,
          "state" .= saCorrelationAlertState a,
          "error_message" .= saCorrelationAlertErrorMessage a,
          "severity" .= saCorrelationAlertSeverity a,
          "action_execution_results" .= saCorrelationAlertActionExecutionResults a,
          "start_time" .= saCorrelationAlertStartTime a,
          "end_time" .= saCorrelationAlertEndTime a,
          "acknowledged_time" .= saCorrelationAlertAcknowledgedTime a
        ]

-- | Response envelope for
-- @GET /_plugins/_security_analytics/correlationAlerts@
-- (@{correlationAlerts: [...], total_alerts}@).
data SearchSACorrelationAlertsResponse = SearchSACorrelationAlertsResponse
  { searchSACorrelationAlertsResponseCorrelationAlerts :: [SACorrelationAlert],
    searchSACorrelationAlertsResponseTotalAlerts :: Maybe Int64
  }
  deriving stock (Eq, Show)

instance FromJSON SearchSACorrelationAlertsResponse where
  parseJSON = withObject "SearchSACorrelationAlertsResponse" $ \o ->
    SearchSACorrelationAlertsResponse
      <$> o .:? "correlationAlerts" .!= []
      <*> o .:? "total_alerts"

instance ToJSON SearchSACorrelationAlertsResponse where
  toJSON r =
    omitNulls
      [ "correlationAlerts" .= searchSACorrelationAlertsResponseCorrelationAlerts r,
        "total_alerts" .= searchSACorrelationAlertsResponseTotalAlerts r
      ]

-- | Request body for
-- @POST /_plugins/_security_analytics/_acknowledge/correlationAlerts@.
-- Wraps a list of correlation-alert ids; rendered on the wire as
-- @{"alertIds":[id1, id2, ...]}@ (note: camelCase key @alertIds@,
-- contrast with the per-detector alerts acknowledge which uses
-- snake_case @alerts@).
newtype AcknowledgeSACorrelationAlertsRequest = AcknowledgeSACorrelationAlertsRequest
  { acknowledgeSACorrelationAlertsRequestAlertIds :: [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON AcknowledgeSACorrelationAlertsRequest where
  toJSON r = object ["alertIds" .= acknowledgeSACorrelationAlertsRequestAlertIds r]

instance FromJSON AcknowledgeSACorrelationAlertsRequest where
  parseJSON = withObject "AcknowledgeSACorrelationAlertsRequest" $ \o ->
    AcknowledgeSACorrelationAlertsRequest <$> o .:? "alertIds" .!= []

-- | Response body for acknowledge-correlation-alerts. Note the response
-- has only @acknowledged@ and @failed@ arrays (NO @missing@ key —
-- contrast with 'AcknowledgeSADetectorAlertsResponse' which has all
-- three).
data AcknowledgeSACorrelationAlertsResponse = AcknowledgeSACorrelationAlertsResponse
  { acknowledgeSACorrelationAlertsResponseAcknowledged :: [SACorrelationAlert],
    acknowledgeSACorrelationAlertsResponseFailed :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON AcknowledgeSACorrelationAlertsResponse where
  parseJSON = withObject "AcknowledgeSACorrelationAlertsResponse" $ \o ->
    AcknowledgeSACorrelationAlertsResponse
      <$> o .:? "acknowledged" .!= []
      <*> o .:? "failed" .!= Null

instance ToJSON AcknowledgeSACorrelationAlertsResponse where
  toJSON r =
    omitNulls
      [ "acknowledged" .= acknowledgeSACorrelationAlertsResponseAcknowledged r,
        "failed" .= acknowledgeSACorrelationAlertsResponseFailed r
      ]

-- =========================================================================
-- Log type API
-- =========================================================================
--

-- $logtypeapi
--
-- Log types are the categories that pair an index with a Sigma rule
-- topic (windows, network, ad_ldap, ...). The plugin ships a set of
-- built-in log types (@source: "Sigma"@); custom log types
-- (@source: "Custom"@) can be created, updated, searched, and deleted
-- (see
-- <https://docs.opensearch.org/latest/security-analytics/api-tools/log-type-api/>).
-- Per-id GET is not documented, so only the four CRUD-shape endpoints
-- actually documented are shipped (create, search, update, delete).
--
-- Wire gotchas:
--
-- * The singular create/update response wraps the body in a @logType@
--   key (camelCase); the URL path uses lowercase @logtype@. Both are
--   real.
-- * The search endpoint returns a standard OpenSearch search envelope
--   (@took@, @_shards@, @hits.total.{value,relation}@,
--   @hits.hits[]._source@) — the log type lives in @_source@.
-- * @tags@ is @null@ for some custom log types and an object for
--   others; the only documented sub-key is @correlation_id@ (integer).
-- * Built-in log type @_id@ equals its @name@ (e.g. @_id: "s3"@);
--   custom log type @_id@s are opaque server-assigned hashes.

-- | The @source@ field on a log type. @"Sigma"@ marks built-in types,
-- @"Custom"@ marks user-defined types; any other value round-trips via
-- 'SALogTypeSourceOther'.
data SALogTypeSource
  = SALogTypeSourceSigma
  | SALogTypeSourceCustom
  | SALogTypeSourceOther Text
  deriving stock (Eq, Show)

-- | Wire string for an 'SALogTypeSource'.
saLogTypeSourceText :: SALogTypeSource -> Text
saLogTypeSourceText = \case
  SALogTypeSourceSigma -> "Sigma"
  SALogTypeSourceCustom -> "Custom"
  SALogTypeSourceOther t -> t

instance ToJSON SALogTypeSource where
  toJSON = toJSON . saLogTypeSourceText

instance FromJSON SALogTypeSource where
  parseJSON = withText "SALogTypeSource" $ \t ->
    pure $
      case t of
        "Sigma" -> SALogTypeSourceSigma
        "Custom" -> SALogTypeSourceCustom
        other -> SALogTypeSourceOther other

-- | The @tags@ sub-object on a log type. The only documented sub-key is
-- @correlation_id@ (an integer assigned by the server); unknown keys
-- round-trip via 'saLogTypeTagsOther'. @tags@ may be @null@ on the wire
-- for some custom log types — the 'Maybe SALogTypeTags' on 'SALogType'
-- captures that.
data SALogTypeTags = SALogTypeTags
  { saLogTypeTagsCorrelationId :: Maybe Int64,
    saLogTypeTagsOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SALogTypeTags where
  toJSON t =
    case saLogTypeTagsOther t of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed = ["correlation_id" .= saLogTypeTagsCorrelationId t]

instance FromJSON SALogTypeTags where
  parseJSON = withObject "SALogTypeTags" $ \o ->
    SALogTypeTags
      <$> o .:? "correlation_id"
      <*> pure (Object o)

-- | The log type body, reused by the create request body, the create
-- response's @logType@ sub-object, and the update request body. The
-- @name@ is required on create; @description@, @source@, and @tags@ are
-- optional (server-populated where omitted). Unknown keys round-trip
-- via 'saLogTypeOther'.
data SALogType = SALogType
  { saLogTypeName :: Text,
    saLogTypeDescription :: Maybe Text,
    saLogTypeSource :: Maybe SALogTypeSource,
    saLogTypeTags :: Maybe SALogTypeTags,
    saLogTypeOther :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SALogType where
  toJSON l =
    case saLogTypeOther l of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "name" .= saLogTypeName l,
          "description" .= saLogTypeDescription l,
          "source" .= saLogTypeSource l,
          "tags" .= saLogTypeTags l
        ]

instance FromJSON SALogType where
  parseJSON = withObject "SALogType" $ \o ->
    SALogType
      <$> o .: "name"
      <*> o .:? "description"
      <*> o .:? "source"
      <*> o .:? "tags"
      <*> pure (Object o)

-- | Response body for @POST /_plugins/_security_analytics/logtype@ and
-- @PUT /_plugins/_security_analytics/logtype/{log_type_id}@: the
-- server-assigned @_id@ and @_version@ plus the persisted 'SALogType'
-- (wrapped in a @logType@ key on the wire).
data SALogTypeResponse = SALogTypeResponse
  { saLogTypeResponseId :: Text,
    saLogTypeResponseVersion :: Int64,
    saLogTypeResponseLogType :: SALogType
  }
  deriving stock (Eq, Show)

instance FromJSON SALogTypeResponse where
  parseJSON = withObject "SALogTypeResponse" $ \o ->
    SALogTypeResponse
      <$> o .: "_id"
      <*> o .: "_version"
      <*> o .: "logType"

instance ToJSON SALogTypeResponse where
  toJSON r =
    object
      [ "_id" .= saLogTypeResponseId r,
        "_version" .= saLogTypeResponseVersion r,
        "logType" .= saLogTypeResponseLogType r
      ]

-- | Optional query body for
-- @POST /_plugins/_security_analytics/logtype/_search@. The query DSL
-- is the standard OpenSearch query language; pass
-- 'defaultSALogTypeSearchQuery' for the plain @{"query": {"match_all": {}}}@
-- that returns the first page of all log types.
data SALogTypeSearchQuery = SALogTypeSearchQuery
  { saLogTypeSearchQueryQuery :: Value
  }
  deriving stock (Eq, Show)

-- | The empty query: @{"query": {"match_all": {}}}@ on the wire.
defaultSALogTypeSearchQuery :: SALogTypeSearchQuery
defaultSALogTypeSearchQuery =
  SALogTypeSearchQuery
    { saLogTypeSearchQueryQuery = object ["match_all" .= object []]
    }

instance ToJSON SALogTypeSearchQuery where
  toJSON q = object ["query" .= saLogTypeSearchQueryQuery q]

instance FromJSON SALogTypeSearchQuery where
  parseJSON = withObject "SALogTypeSearchQuery" $ \o ->
    SALogTypeSearchQuery <$> o .:? "query" .!= object []

-- | A single hit in @hits.hits[]@ on a log type search response. The
-- 'SALogType' body lives in @_source@.
data SALogTypeHit = SALogTypeHit
  { saLogTypeHitIndex :: Maybe Text,
    saLogTypeHitId :: Maybe Text,
    saLogTypeHitScore :: Maybe Double,
    saLogTypeHitSource :: SALogType,
    saLogTypeHitOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON SALogTypeHit where
  parseJSON = withObject "SALogTypeHit" $ \o ->
    SALogTypeHit
      <$> o .:? "_index"
      <*> o .:? "_id"
      <*> o .:? "_score"
      <*> o .: "_source"
      <*> pure (Object o)

instance ToJSON SALogTypeHit where
  toJSON h =
    case saLogTypeHitOther h of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "_index" .= saLogTypeHitIndex h,
          "_id" .= saLogTypeHitId h,
          "_score" .= saLogTypeHitScore h,
          "_source" .= saLogTypeHitSource h
        ]

-- | The @hits.total@ sub-object on a log type search response. Carries
-- the count (@value@) and whether it is exact (@relation@: @"eq"@ or
-- @"gte"@). Same shape as 'SARulesTotal'.
data SALogTypesTotal = SALogTypesTotal
  { saLogTypesTotalValue :: Int64,
    saLogTypesTotalRelation :: SALogTypesTotalRelation
  }
  deriving stock (Eq, Show)

instance FromJSON SALogTypesTotal where
  parseJSON = withObject "SALogTypesTotal" $ \o ->
    SALogTypesTotal
      <$> o .: "value"
      <*> o .: "relation"

instance ToJSON SALogTypesTotal where
  toJSON t =
    object
      [ "value" .= saLogTypesTotalValue t,
        "relation" .= saLogTypesTotalRelation t
      ]

-- | The @hits.total.relation@ discriminator on a log type search
-- response. Mirrors 'SARulesTotalRelation' (with an @SA@-prefixed
-- name to keep plugin-specific types in their own module) and uses
-- the spec-correct @"gte"@ wire string. Unknown values fall through
-- to 'SALogTypesTotalRelationOther'.
data SALogTypesTotalRelation
  = SALogTypesTotalRelationEq
  | SALogTypesTotalRelationGte
  | SALogTypesTotalRelationOther Text
  deriving stock (Eq, Show)

instance FromJSON SALogTypesTotalRelation where
  parseJSON = withText "SALogTypesTotalRelation" $ \t ->
    pure $
      case t of
        "eq" -> SALogTypesTotalRelationEq
        "gte" -> SALogTypesTotalRelationGte
        other -> SALogTypesTotalRelationOther other

instance ToJSON SALogTypesTotalRelation where
  toJSON SALogTypesTotalRelationEq = "eq"
  toJSON SALogTypesTotalRelationGte = "gte"
  toJSON (SALogTypesTotalRelationOther t) = toJSON t

-- | Response envelope for
-- @POST /_plugins/_security_analytics/logtype/_search@. Standard
-- OpenSearch search envelope (@took@, @timed_out@, @_shards@,
-- @hits.total.{value,relation}@, @hits.hits[]@, @hits.max_score@).
-- 'saLogTypesSearchResponseLogTypes' projects out the @['SALogType']@
-- list for convenience.
data SALogTypesSearchResponse = SALogTypesSearchResponse
  { saLogTypesSearchResponseTook :: Maybe Int64,
    saLogTypesSearchResponseTimedOut :: Maybe Bool,
    saLogTypesSearchResponseShards :: Maybe SARulesShards,
    saLogTypesSearchResponseHitsTotal :: Maybe SALogTypesTotal,
    saLogTypesSearchResponseMaxScore :: Maybe Double,
    saLogTypesSearchResponseHits :: [SALogTypeHit]
  }
  deriving stock (Eq, Show)

instance FromJSON SALogTypesSearchResponse where
  parseJSON = withObject "SALogTypesSearchResponse" $ \o -> do
    hits <- o .:? "hits" .!= object []
    hitsObj <- case hits of
      Object ho -> pure ho
      _ -> fail "SALogTypesSearchResponse: hits is not an object"
    SALogTypesSearchResponse
      <$> o .:? "took"
      <*> o .:? "timed_out"
      <*> o .:? "_shards"
      <*> hitsObj .:? "total"
      <*> hitsObj .:? "max_score"
      <*> hitsObj .:? "hits" .!= []

instance ToJSON SALogTypesSearchResponse where
  toJSON r =
    omitNulls
      [ "took" .= saLogTypesSearchResponseTook r,
        "timed_out" .= saLogTypesSearchResponseTimedOut r,
        "_shards" .= saLogTypesSearchResponseShards r,
        "hits"
          .= omitNulls
            [ "total" .= saLogTypesSearchResponseHitsTotal r,
              "max_score" .= saLogTypesSearchResponseMaxScore r,
              "hits" .= saLogTypesSearchResponseHits r
            ]
      ]

-- | Project the decoded 'SALogType' list out of a
-- 'SALogTypesSearchResponse' (convenience for the common case where the
-- caller does not need pagination metadata).
saLogTypesSearchResponseLogTypes :: SALogTypesSearchResponse -> [SALogType]
saLogTypesSearchResponseLogTypes = map saLogTypeHitSource . saLogTypesSearchResponseHits

-- | Response body for
-- @DELETE /_plugins/_security_analytics/logtype/{log_type_id}@. Only
-- @_id@ and @_version@ are returned. Trying to delete a built-in
-- (non-custom) log type is rejected by the server.
data DeleteSALogTypeResponse = DeleteSALogTypeResponse
  { deleteSALogTypeResponseId :: Text,
    deleteSALogTypeResponseVersion :: Int64
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteSALogTypeResponse where
  parseJSON = withObject "DeleteSALogTypeResponse" $ \o ->
    DeleteSALogTypeResponse
      <$> o .: "_id"
      <*> o .: "_version"

instance ToJSON DeleteSALogTypeResponse where
  toJSON r =
    object
      [ "_id" .= deleteSALogTypeResponseId r,
        "_version" .= deleteSALogTypeResponseVersion r
      ]

-- | Overlay the typed key-value pairs on top of a captured object,
-- dropping typed pairs whose value is @null@ (so optional fields
-- left 'Nothing' do not clobber a non-null value captured from the
-- wire). Mirrors the helper in
-- "Database.Bloodhound.Internal.Versions.OpenSearch3.Types.Alerting".
mergeIgnoringNulls :: [(Key, Value)] -> KM.KeyMap Value -> KM.KeyMap Value
mergeIgnoringNulls kvs o = KM.union (KM.fromList (filter notNull kvs)) o
  where
    notNull (_, Null) = False
    notNull _ = True
