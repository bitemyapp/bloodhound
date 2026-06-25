{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.SecurityAnalytics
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
  )
where

import Data.Aeson
import qualified Data.Aeson.Key as K (fromText)
import qualified Data.Aeson.KeyMap as KM
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.OpenSearch2.Types.AnomalyDetection
  ( DetectorId,
  )

-- $schema
--
-- The Security Analytics plugin (see
-- <https://docs.opensearch.org/2.18/security-analytics/api-tools/>)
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
-- of 'Database.Bloodhound.Internal.Versions.OpenSearch2.Types.Alerting.SchedulePeriod'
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

-- | Overlay the typed key-value pairs on top of a captured object,
-- dropping typed pairs whose value is @null@ (so optional fields
-- left 'Nothing' do not clobber a non-null value captured from the
-- wire). Mirrors the helper in
-- "Database.Bloodhound.Internal.Versions.OpenSearch2.Types.Alerting".
mergeIgnoringNulls :: [(Key, Value)] -> KM.KeyMap Value -> KM.KeyMap Value
mergeIgnoringNulls kvs o = KM.union (KM.fromList (filter notNull kvs)) o
  where
    notNull (_, Null) = False
    notNull _ = True
