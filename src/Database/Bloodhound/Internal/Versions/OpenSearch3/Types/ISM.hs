{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.ISM where

import qualified Data.Aeson.Key as AKey
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Database.Bloodhound.Internal.Client.Doc (DocVersion)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )

-- $policySchema
--
-- The OpenSearch ISM policy body has two faces:
--
-- 1. The @PUT /_plugins/_ism/policies/{id}@ request carries the user-supplied
--    policy definition (no @policy_id@, no @schema_version@, no
--    @last_updated_time@ — the server injects those).
-- 2. The @GET /_plugins/_ism/policies\/{_id}@ response (and the inner @policy@
--    object of the @PUT@ response) carries the same body with server-injected
--    metadata mixed in.
--
-- We split these into 'ISMPolicyRequest' and 'ISMPolicyResponse' so the
-- request shape cannot accidentally carry server-only fields and the
-- response shape can still round-trip the full server payload.
--
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/>

-- | The shared user-supplied policy body, used by both 'ISMPolicyRequest' and
-- 'ISMPolicyResponse'. Carries only the fields the client supplies:
-- @description@, @default_state@, @states@, optional @ism_template@,
-- optional @error_notification@, optional @user_vars@.
data ISMPolicyBody = ISMPolicyBody
  { ismPolicyBodyDescription :: Maybe Text,
    ismPolicyBodyDefaultState :: Text,
    ismPolicyBodyStates :: [ISMState],
    ismPolicyBodyIsmTemplate :: [ISMTemplate],
    ismPolicyBodyErrorNotification :: Maybe ISMErrorNotification,
    ismPolicyBodyUserVariables :: Maybe ISMUserVariables
  }
  deriving stock (Eq, Show)

instance FromJSON ISMPolicyBody where
  parseJSON = withObject "ISMPolicyBody" $ \v -> do
    ismPolicyBodyDescription <- v .:? "description"
    ismPolicyBodyDefaultState <- v .: "default_state"
    -- 'states' is required by OpenSearch and must be non-empty; we read it
    -- strictly so malformed bodies missing the key fail-fast instead of
    -- silently producing a policy whose 'default_state' points at nothing.
    ismPolicyBodyStates <- v .: "states"
    -- The spec allows @ism_template@ as a single object, @null@, or an array
    -- of objects; a policy may carry one or more templates. Normalise all
    -- three forms into a list: missing/null -> [], a bare object -> [obj],
    -- an array -> its elements.
    rawTemplate <- v .:? "ism_template"
    ismPolicyBodyIsmTemplate <- case rawTemplate of
      Nothing -> pure []
      Just Null -> pure []
      Just arr@(Array _) -> parseJSON arr
      Just other -> (: []) <$> parseJSON other
    ismPolicyBodyErrorNotification <- v .:? "error_notification"
    ismPolicyBodyUserVariables <- v .:? "user_vars"
    return ISMPolicyBody {..}

instance ToJSON ISMPolicyBody where
  toJSON ISMPolicyBody {..} =
    omitNulls
      [ "description" .= ismPolicyBodyDescription,
        "default_state" .= ismPolicyBodyDefaultState,
        "states" .= ismPolicyBodyStates,
        "ism_template" .= ismPolicyBodyIsmTemplate,
        "error_notification" .= ismPolicyBodyErrorNotification,
        "user_vars" .= ismPolicyBodyUserVariables
      ]

-- | The request body for @PUT /_plugins/_ism/policies/{id}@. OpenSearch
-- requires the user-supplied policy body to be wrapped in a top-level
-- @policy@ key, so 'ISMPolicyRequest' encodes as
-- @{"policy": {…body…}}@. The wrapper is invisible at the type level: callers
-- build an 'ISMPolicyBody', wrap it in 'ISMPolicyRequest', and the
-- 'ToJSON' instance handles the wire-level wrapping.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/#create-policy>
newtype ISMPolicyRequest = ISMPolicyRequest {unISMPolicyRequest :: ISMPolicyBody}
  deriving stock (Eq, Show)

instance FromJSON ISMPolicyRequest where
  parseJSON original@(Object o) =
    -- Prefer the wrapped shape @{"policy": {…}}@; fall back to a bare body
    -- so hand-built fixtures that skip the wrapper still decode cleanly.
    (ISMPolicyRequest <$> o .: "policy")
      <|> (ISMPolicyRequest <$> parseJSON original)
  parseJSON v = ISMPolicyRequest <$> parseJSON v

instance ToJSON ISMPolicyRequest where
  toJSON req = object ["policy" .= unISMPolicyRequest req]

-- | The policy shape returned in responses (@GET /_plugins/_ism/policies@, the
-- inner @policy@ object of a @PUT@ response). Adds the three server-injected
-- fields (@policy_id@, @schema_version@, @last_updated_time@) alongside the
-- shared body fields. OpenSearch populates them inside the inner policy body
-- on @GET /_plugins/_ism/policies\/{_id}@; @PUT@ responses historically put
-- them on the outer @policy@ wrapper. 'PutISMPolicyResponse' reconciles both
-- placements by reading the inner body verbatim and falling back to the outer
-- wrapper fields when the inner doesn't carry them.
data ISMPolicyResponse = ISMPolicyResponse
  { ismPolicyResponsePolicyId :: Maybe Text,
    ismPolicyResponseSchemaVersion :: Maybe Int,
    ismPolicyResponseLastUpdatedTime :: Maybe Int,
    ismPolicyResponseBody :: ISMPolicyBody
  }
  deriving stock (Eq, Show)

instance FromJSON ISMPolicyResponse where
  parseJSON v = do
    body <- parseJSON v
    withObject
      "ISMPolicyResponse"
      ( \o -> do
          ismPolicyResponsePolicyId <- o .:? "policy_id"
          ismPolicyResponseSchemaVersion <- o .:? "schema_version"
          ismPolicyResponseLastUpdatedTime <- o .:? "last_updated_time"
          return ISMPolicyResponse {ismPolicyResponseBody = body, ..}
      )
      v

instance ToJSON ISMPolicyResponse where
  toJSON ISMPolicyResponse {..} =
    omitNulls $
      catMaybes
        [ fmap ("policy_id" .=) ismPolicyResponsePolicyId,
          fmap ("schema_version" .=) ismPolicyResponseSchemaVersion,
          fmap ("last_updated_time" .=) ismPolicyResponseLastUpdatedTime
        ]
        <> bodyPairs
    where
      bodyPairs =
        case toJSON ismPolicyResponseBody of
          Object o -> KM.toList o
          _ -> []

-- | 'PolicyId' identifies an ISM policy in the
-- @\/_plugins\/_ism\/policies\/{id}@ URL path. Wraps 'Text' so it round-trips
-- through JSON as a bare string but is distinct at the Haskell type level.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/>
newtype PolicyId = PolicyId {unPolicyId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | Response of @PUT /_plugins/_ism/policies/{id}@. The server returns the
-- standard document-write envelope (@_id@, @_version@, @_seq_no@,
-- @_primary_term@) wrapping a single @policy@ key. That @policy@ object
-- itself contains @schema_version@, @last_updated_time@ and an inner
-- @policy@ body. Different OpenSearch versions disagree on whether
-- @schema_version@ / @last_updated_time@ live on the outer wrapper or inside
-- the inner body, so the decoder merges both sources into the inner
-- 'ISMPolicyResponse'. Callers should read those fields from
-- 'putISMPolicyResponsePolicy' rather than expecting them at the outer level.
data PutISMPolicyResponse = PutISMPolicyResponse
  { putISMPolicyResponseId :: Text,
    putISMPolicyResponseVersion :: DocVersion,
    putISMPolicyResponsePrimaryTerm :: Int,
    putISMPolicyResponseSeqNo :: Int,
    putISMPolicyResponsePolicy :: ISMPolicyResponse
  }
  deriving stock (Eq, Show)

instance FromJSON PutISMPolicyResponse where
  parseJSON = withObject "PutISMPolicyResponse" $ \v -> do
    putISMPolicyResponseId <- v .: "_id"
    putISMPolicyResponseVersion <- v .: "_version"
    putISMPolicyResponsePrimaryTerm <- v .: "_primary_term"
    putISMPolicyResponseSeqNo <- v .: "_seq_no"
    envelope <- v .: "policy"
    -- OpenSearch's documented shape nests the user body inside
    -- policy.policy and carries schema_version/last_updated_time there
    -- (and sometimes also on the outer policy wrapper). Read the inner
    -- body verbatim into ISMPolicyResponse (which already picks up
    -- schema_version/last_updated_time when present) and merge the outer
    -- envelope fields in when the inner doesn't carry them.
    innerBody <- envelope .: "policy"
    outerSchemaVersion <- envelope .:? "schema_version"
    outerLastUpdated <- envelope .:? "last_updated_time"
    parsedInner <- parseJSON innerBody
    let merged =
          parsedInner
            { ismPolicyResponseSchemaVersion =
                ismPolicyResponseSchemaVersion parsedInner <|> outerSchemaVersion,
              ismPolicyResponseLastUpdatedTime =
                ismPolicyResponseLastUpdatedTime parsedInner <|> outerLastUpdated
            }
    return PutISMPolicyResponse {putISMPolicyResponsePolicy = merged, ..}

instance ToJSON PutISMPolicyResponse where
  toJSON PutISMPolicyResponse {..} =
    omitNulls
      [ "_id" .= putISMPolicyResponseId,
        "_version" .= putISMPolicyResponseVersion,
        "_primary_term" .= putISMPolicyResponsePrimaryTerm,
        "_seq_no" .= putISMPolicyResponseSeqNo,
        "policy" .= object ["policy" .= putISMPolicyResponsePolicy]
      ]

-- | A named state in the policy state machine. The managed index transitions
-- from @name@ to the next state when any of @transitions@ matches; on entry it
-- runs every @actions@ entry. Both lists default to empty so a minimal
-- @{\"name\": \"hot\"}@ state decodes cleanly.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#states>
data ISMState = ISMState
  { ismStateName :: Text,
    ismStateActions :: [ISMActionEntry],
    ismStateTransitions :: [ISMTransition]
  }
  deriving stock (Eq, Show)

instance FromJSON ISMState where
  parseJSON = withObject "ISMState" $ \v -> do
    ismStateName <- v .: "name"
    ismStateActions <- v .:? "actions" .!= []
    ismStateTransitions <- v .:? "transitions" .!= []
    return ISMState {..}

instance ToJSON ISMState where
  toJSON ISMState {..} =
    omitNulls
      [ "name" .= ismStateName,
        "actions" .= ismStateActions,
        "transitions" .= ismStateTransitions
      ]

-- | A state transition. @stateName@ names the destination state; @conditions@
-- is the optional guard. When @conditions@ is 'Nothing' the transition is
-- unconditional.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#transitions>
data ISMTransition = ISMTransition
  { ismTransitionStateName :: Text,
    ismTransitionConditions :: Maybe ISMCondition
  }
  deriving stock (Eq, Show)

instance FromJSON ISMTransition where
  parseJSON = withObject "ISMTransition" $ \v -> do
    ismTransitionStateName <- v .: "state_name"
    ismTransitionConditions <- v .:? "conditions"
    return ISMTransition {..}

instance ToJSON ISMTransition where
  toJSON ISMTransition {..} =
    omitNulls
      [ "state_name" .= ismTransitionStateName,
        "conditions" .= ismTransitionConditions
      ]

-- | The guard on a transition. OpenSearch accepts any subset of these
-- thresholds; all are 'Maybe' so callers can express just the ones they need.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#transitions>
data ISMCondition = ISMCondition
  { ismConditionMinSize :: Maybe Text,
    ismConditionMinDocCount :: Maybe Int,
    ismConditionMinIndexAge :: Maybe Text,
    ismConditionMinRolloverAge :: Maybe Text,
    ismConditionCron :: Maybe ISMCron,
    ismConditionDsl :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMCondition where
  parseJSON = withObject "ISMCondition" $ \v -> do
    ismConditionMinSize <- v .:? "min_size"
    ismConditionMinDocCount <- v .:? "min_doc_count"
    ismConditionMinIndexAge <- v .:? "min_index_age"
    ismConditionMinRolloverAge <- v .:? "min_rollover_age"
    ismConditionCron <- v .:? "cron"
    ismConditionDsl <- v .:? "dsl"
    return ISMCondition {..}

instance ToJSON ISMCondition where
  toJSON ISMCondition {..} =
    omitNulls
      [ "min_size" .= ismConditionMinSize,
        "min_doc_count" .= ismConditionMinDocCount,
        "min_index_age" .= ismConditionMinIndexAge,
        "min_rollover_age" .= ismConditionMinRolloverAge,
        "cron" .= ismConditionCron,
        "dsl" .= ismConditionDsl
      ]

-- | Inner payload of a cron transition condition: the cron expression and an
-- optional timezone. See 'ISMCron' for the outer wrapper OpenSearch expects.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#transitions>
data ISMCronCondition = ISMCronCondition
  { ismCronConditionExpression :: Text,
    ismCronConditionTimezone :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMCronCondition where
  parseJSON = withObject "ISMCronCondition" $ \v -> do
    ismCronConditionExpression <- v .: "expression"
    ismCronConditionTimezone <- v .:? "timezone"
    return ISMCronCondition {..}

instance ToJSON ISMCronCondition where
  toJSON ISMCronCondition {..} =
    omitNulls
      [ "expression" .= ismCronConditionExpression,
        "timezone" .= ismCronConditionTimezone
      ]

-- | Outer wrapper OpenSearch requires around an 'ISMCronCondition'. The
-- documented @conditions.cron@ value is an object containing a nested @cron@
-- key: @{\"cron\":{\"cron\":{\"expression\":...,\"timezone\":...}}}@. The
-- outer 'ISMCron' models the middle layer so 'ISMCondition''s parser can
-- decode the documented shape directly.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#transitions>
newtype ISMCron = ISMCron {ismCronInner :: ISMCronCondition}
  deriving stock (Eq, Show)

instance FromJSON ISMCron where
  parseJSON = withObject "ISMCron" $ \v -> do
    inner <- v .: "cron"
    return (ISMCron inner)

instance ToJSON ISMCron where
  toJSON (ISMCron inner) =
    omitNulls ["cron" .= inner]

-- | The auto-apply template that attaches this policy to newly-created indices
-- whose name matches one of @indexPatterns@. @priority@ breaks ties when
-- multiple templates match.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#ism-template>
data ISMTemplate = ISMTemplate
  { ismTemplateIndexPatterns :: [Text],
    ismTemplatePriority :: Maybe Scientific
  }
  deriving stock (Eq, Show)

instance FromJSON ISMTemplate where
  parseJSON = withObject "ISMTemplate" $ \v -> do
    ismTemplateIndexPatterns <- v .:? "index_patterns" .!= []
    ismTemplatePriority <- v .:? "priority"
    return ISMTemplate {..}

instance ToJSON ISMTemplate where
  toJSON ISMTemplate {..} =
    omitNulls
      [ "index_patterns" .= ismTemplateIndexPatterns,
        "priority" .= ismTemplatePriority
      ]

-- | The destination of an 'ISMErrorNotification'. OpenSearch's Policies doc
-- (https://docs.opensearch.org/3.7/im-plugin/ism/policies/#error-notification)
-- lists three destination kinds: @chime@, @custom_webhook@ and @slack@.
-- Unknown destination types fall through to 'ISMErrorNotificationDestinationCustom'.
data ISMErrorNotificationDestination
  = ISMErrorNotificationDestinationChime (Maybe Value)
  | ISMErrorNotificationDestinationCustomWebhook (Maybe Value)
  | ISMErrorNotificationDestinationSlack (Maybe Value)
  | ISMErrorNotificationDestinationCustom Text (Maybe Value)
  deriving stock (Eq, Show)

destinationTag :: ISMErrorNotificationDestination -> Text
destinationTag = \case
  ISMErrorNotificationDestinationChime _ -> "chime"
  ISMErrorNotificationDestinationCustomWebhook _ -> "custom_webhook"
  ISMErrorNotificationDestinationSlack _ -> "slack"
  ISMErrorNotificationDestinationCustom tag _ -> tag

destinationConfig :: ISMErrorNotificationDestination -> Maybe Value
destinationConfig = \case
  ISMErrorNotificationDestinationChime cfg -> cfg
  ISMErrorNotificationDestinationCustomWebhook cfg -> cfg
  ISMErrorNotificationDestinationSlack cfg -> cfg
  ISMErrorNotificationDestinationCustom _ cfg -> cfg

instance FromJSON ISMErrorNotificationDestination where
  parseJSON = withObject "ISMErrorNotificationDestination" $ \o -> case KM.toList o of
    [] -> fail "ISMErrorNotificationDestination: empty object"
    ((k, v) : _) -> case AKey.toText k of
      "chime" -> ISMErrorNotificationDestinationChime <$> parseJSON v
      "custom_webhook" -> ISMErrorNotificationDestinationCustomWebhook <$> parseJSON v
      "slack" -> ISMErrorNotificationDestinationSlack <$> parseJSON v
      other -> ISMErrorNotificationDestinationCustom other <$> parseJSON v

instance ToJSON ISMErrorNotificationDestination where
  toJSON d =
    object
      [ AKey.fromText (destinationTag d)
          .= maybe (object []) id (destinationConfig d)
      ]

-- | The Mustache template used to render an 'ISMErrorNotification' message.
-- OpenSearch documents only the @source@ field, but the server injects @lang@
-- (typically @"mustache"@) on responses; we carry it as 'Maybe' so a GET → PUT
-- round-trip is lossless (mirrors the Alerting plugin's @MessageTemplate@). See
-- the @message_template@ parameter at
-- <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#error-notification>.
data ISMMessageTemplate = ISMMessageTemplate
  { ismMessageTemplateSource :: Text,
    ismMessageTemplateLang :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMMessageTemplate where
  parseJSON = withObject "ISMMessageTemplate" $ \v -> do
    ismMessageTemplateSource <- v .: "source"
    ismMessageTemplateLang <- v .:? "lang"
    pure ISMMessageTemplate {..}

instance ToJSON ISMMessageTemplate where
  toJSON ISMMessageTemplate {..} =
    omitNulls
      [ "source" .= ismMessageTemplateSource,
        "lang" .= ismMessageTemplateLang
      ]

-- | Error-notification block attached to a policy: when an action fails, OS
-- notifies either a @destination@ (Slack/Chime/webhook URL) or a Notifications
-- plugin @channel@. Per the policies doc, exactly one of 'destination' /
-- 'channel' must be present (they are mutually exclusive); the parser enforces
-- that invariant.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#error-notification>
data ISMErrorNotification = ISMErrorNotification
  { ismErrorNotificationDestination :: Maybe ISMErrorNotificationDestination,
    ismErrorNotificationChannelId :: Maybe Text,
    ismErrorNotificationMessageTemplate :: ISMMessageTemplate
  }
  deriving stock (Eq, Show)

instance FromJSON ISMErrorNotification where
  parseJSON = withObject "ISMErrorNotification" $ \v -> do
    ismErrorNotificationDestination <- v .:? "destination"
    mChannel <- v .:? "channel"
    case (ismErrorNotificationDestination, mChannel) of
      (Nothing, Nothing) ->
        fail "ISMErrorNotification requires either 'destination' or 'channel'"
      (Just _, Just _) ->
        fail "ISMErrorNotification: 'destination' and 'channel' are mutually exclusive"
      _ -> pure ()
    ismErrorNotificationChannelId <- case mChannel of
      Nothing -> pure Nothing
      Just ch -> Just <$> withObject "ISMErrorNotification channel" (.: "id") ch
    ismErrorNotificationMessageTemplate <- v .: "message_template"
    return ISMErrorNotification {..}

instance ToJSON ISMErrorNotification where
  toJSON ISMErrorNotification {..} =
    omitNulls
      [ "destination" .= ismErrorNotificationDestination,
        "channel" .= channelValue ismErrorNotificationChannelId,
        "message_template" .= ismErrorNotificationMessageTemplate
      ]
    where
      channelValue = \case
        Nothing -> Null
        Just cid -> object ["id" .= cid]

-- | User-supplied variable substitutions, used inside Mustache templates
-- (@{{{ctx.user_vars.<name>}}}@). OS allows arbitrary JSON here; we expose the
-- common @Map Text Text@ shape and lose anything more exotic.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#user-variables>
newtype ISMUserVariables = ISMUserVariables {unISMUserVariables :: Map.Map Text Text}
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)

-- $actions
--
-- OpenSearch encodes a state @actions@ entry as a JSON object whose keys
-- are the action name plus optional @timeout@ \/ @retry@ siblings. The
-- action-name key carries that action's config (or @{}@ when there is
-- none). For example:
--
-- @{"rollover": {"min_size": "1gb"}}@, @{"delete": {}}@, and (with meta)
-- @{"rollover": {"min_size": "1gb"}, "timeout": "1d"}@.
--
-- 'ISMAction' models the action half (one constructor per known action
-- plus an 'ISMActionCustom' escape hatch that preserves unknown action
-- types losslessly); 'ISMActionEntry' pairs it with the optional
-- per-action meta. Only the three most common actions ('ISMActionRollover',
-- 'ISMActionForceMerge', 'ISMActionAllocation') carry typed configs today; the
-- remaining constructors carry their config as an opaque 'Value' (typing them
-- is tracked as follow-up work).

data ISMAction
  = ISMActionRollover (Maybe ISMRolloverConfig)
  | ISMActionDelete
  | ISMActionForceMerge (Maybe ISMForceMergeConfig)
  | ISMActionAllocation (Maybe ISMAllocationConfig)
  | ISMActionNotification (Maybe Value)
  | ISMActionSnapshot (Maybe Value)
  | ISMActionReadWrite (Maybe Value)
  | ISMActionReadOnly
  | ISMActionShrink (Maybe Value)
  | ISMActionOpen
  | ISMActionClose
  | ISMActionRollup (Maybe Value)
  | ISMActionIndexPriority (Maybe Value)
  | ISMActionFreeze
  | ISMActionUnfreeze
  | ISMActionWaitFor (Maybe Value)
  | ISMActionReplicaCount (Maybe ISMReplicaCountConfig)
  | ISMActionAlias (Maybe ISMAliasConfig)
  | ISMActionCustom Text (Maybe Value)
  deriving stock (Eq, Show)

-- | Name of the single JSON key that encodes this action (matches what OS
-- sends on the wire).
actionTagName :: ISMAction -> Text
actionTagName = \case
  ISMActionRollover _ -> "rollover"
  ISMActionDelete -> "delete"
  ISMActionForceMerge _ -> "force_merge"
  ISMActionAllocation _ -> "allocation"
  ISMActionNotification _ -> "notification"
  ISMActionSnapshot _ -> "snapshot"
  ISMActionReadWrite _ -> "read_write"
  ISMActionReadOnly -> "read_only"
  ISMActionShrink _ -> "shrink"
  ISMActionOpen -> "open"
  ISMActionClose -> "close"
  ISMActionRollup _ -> "rollup"
  ISMActionIndexPriority _ -> "index_priority"
  ISMActionFreeze -> "freeze"
  ISMActionUnfreeze -> "unfreeze"
  ISMActionWaitFor _ -> "wait_for"
  ISMActionReplicaCount _ -> "replica_count"
  ISMActionAlias _ -> "alias"
  ISMActionCustom tag _ -> tag

-- | Render the action's config as a 'Value'. For actions without a config this
-- is an empty object @{}@; for opaque actions it is whatever the caller put in
-- (or @{}@ if 'Nothing').
actionConfigValue :: ISMAction -> Value
actionConfigValue = \case
  ISMActionRollover cfg -> maybe (object []) toJSON cfg
  ISMActionDelete -> object []
  ISMActionForceMerge cfg -> maybe (object []) toJSON cfg
  ISMActionAllocation cfg -> maybe (object []) toJSON cfg
  ISMActionNotification cfg -> maybe (object []) toJSON cfg
  ISMActionSnapshot cfg -> maybe (object []) toJSON cfg
  ISMActionReadWrite cfg -> maybe (object []) toJSON cfg
  ISMActionReadOnly -> object []
  ISMActionShrink cfg -> maybe (object []) toJSON cfg
  ISMActionOpen -> object []
  ISMActionClose -> object []
  ISMActionRollup cfg -> maybe (object []) toJSON cfg
  ISMActionIndexPriority cfg -> maybe (object []) toJSON cfg
  ISMActionFreeze -> object []
  ISMActionUnfreeze -> object []
  ISMActionWaitFor cfg -> maybe (object []) toJSON cfg
  ISMActionReplicaCount cfg -> maybe (object []) toJSON cfg
  ISMActionAlias cfg -> maybe (object []) toJSON cfg
  ISMActionCustom _ cfg -> maybe (object []) toJSON cfg

instance FromJSON ISMAction where
  parseJSON = withObject "ISMAction" $ \o -> case KM.toList o of
    [] -> fail "ISMAction: empty object"
    ((k, v) : _) -> case AKey.toText k of
      "rollover" -> ISMActionRollover <$> parseJSON v
      "delete" -> pure ISMActionDelete
      "force_merge" -> ISMActionForceMerge <$> parseJSON v
      "allocation" -> ISMActionAllocation <$> parseJSON v
      "notification" -> ISMActionNotification <$> parseJSON v
      "snapshot" -> ISMActionSnapshot <$> parseJSON v
      "read_write" -> ISMActionReadWrite <$> parseJSON v
      "read_only" -> pure ISMActionReadOnly
      "shrink" -> ISMActionShrink <$> parseJSON v
      "open" -> pure ISMActionOpen
      "close" -> pure ISMActionClose
      "rollup" -> ISMActionRollup <$> parseJSON v
      "index_priority" -> ISMActionIndexPriority <$> parseJSON v
      "freeze" -> pure ISMActionFreeze
      "unfreeze" -> pure ISMActionUnfreeze
      "wait_for" -> ISMActionWaitFor <$> parseJSON v
      "replica_count" -> ISMActionReplicaCount <$> parseJSON v
      "alias" -> ISMActionAlias <$> parseJSON v
      other -> ISMActionCustom other <$> parseJSON v

instance ToJSON ISMAction where
  toJSON a = object [AKey.fromText (actionTagName a) .= actionConfigValue a]

-- $actionMeta
--
-- Beyond the action-specific config, OS accepts two orthogonal parameters
-- on every action entry: @timeout@ and @retry@
-- (<https://docs.opensearch.org/3.7/im-plugin/ism/policies/#actions>).
-- These sit alongside the action key as siblings in the same JSON object,
-- e.g.:
--
-- @
-- { "rollover": {"min_size": "50gb"},
-- , "timeout": "1d"
-- , "retry":  {"count": 3, "backoff": "exponential", "delay": "1m"}
-- }
-- @
--
-- 'ISMActionEntry' pairs an 'ISMAction' with its optional meta so the
-- per-action configuration stays orthogonal to the action type itself.
-- 'mkISMActionEntry' produces an entry whose wire shape is byte-for-byte
-- identical to the legacy bare 'ISMAction' for any *known* action (no
-- @timeout@\/@retry@ keys emitted), preserving backwards compatibility
-- with existing callers. The names @"timeout"@ and @"retry"@ are
-- reserved: an 'ISMActionCustom' that reuses either as its tag would be
-- shadowed by the meta merge — see the note on 'ISMActionEntry's
-- 'ToJSON' instance.
--
-- /Maintainer note:/ 'ISMActionEntry's codecs strip exactly
-- @["timeout", "retry"]@ before delegating to 'ISMAction'. If OS grows
-- additional per-action meta siblings in a future release, extend that
-- strip list in both 'FromJSON' and 'ToJSON' to keep the action parser
-- from mis-reading the new sibling as an 'ISMActionCustom'.

-- | Backoff strategy used by 'ISMRetryConfig'. OS accepts exactly these
-- three values; the 'FromJSON' instance rejects anything else so a typo
-- surfaces at decode time rather than being silently dropped.
data ISMRetryBackoff
  = ISMRetryBackoffExponential
  | ISMRetryBackoffConstant
  | ISMRetryBackoffLinear
  deriving stock (Eq, Show)

ismRetryBackoffText :: ISMRetryBackoff -> Text
ismRetryBackoffText ISMRetryBackoffExponential = "exponential"
ismRetryBackoffText ISMRetryBackoffConstant = "constant"
ismRetryBackoffText ISMRetryBackoffLinear = "linear"

instance FromJSON ISMRetryBackoff where
  parseJSON = withText "ISMRetryBackoff" $ \case
    "exponential" -> pure ISMRetryBackoffExponential
    "constant" -> pure ISMRetryBackoffConstant
    "linear" -> pure ISMRetryBackoffLinear
    other -> fail ("unknown ISM retry backoff: " <> T.unpack other)

instance ToJSON ISMRetryBackoff where
  toJSON = String . ismRetryBackoffText

-- | Per-action retry configuration. Every field is optional; OS fills in
-- sensible defaults when omitted.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#retry>
data ISMRetryConfig = ISMRetryConfig
  { ismRetryConfigCount :: Maybe Int,
    ismRetryConfigBackoff :: Maybe ISMRetryBackoff,
    ismRetryConfigDelay :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMRetryConfig where
  parseJSON = withObject "ISMRetryConfig" $ \v -> do
    ismRetryConfigCount <- v .:? "count"
    ismRetryConfigBackoff <- v .:? "backoff"
    ismRetryConfigDelay <- v .:? "delay"
    return ISMRetryConfig {..}

instance ToJSON ISMRetryConfig where
  toJSON ISMRetryConfig {..} =
    omitNulls
      [ "count" .= ismRetryConfigCount,
        "backoff" .= ismRetryConfigBackoff,
        "delay" .= ismRetryConfigDelay
      ]

-- | One entry in 'ismStateActions'. Pairs the action-specific config
-- ('ISMAction') with the orthogonal per-action meta (@timeout@, @retry@).
-- Use 'mkISMActionEntry' to construct an entry that decodes byte-for-byte
-- like the legacy bare 'ISMAction'.
data ISMActionEntry = ISMActionEntry
  { ismActionEntryAction :: ISMAction,
    -- | @timeout@ sibling. OS accepts time units for minutes, hours and
    -- days (e.g. @"1d"@, @"60m"@). Kept as plain 'Text' so callers can
    -- build any valid OS literal without the library having to model the
    -- restricted grammar.
    ismActionEntryTimeout :: Maybe Text,
    ismActionEntryRetry :: Maybe ISMRetryConfig
  }
  deriving stock (Eq, Show)

-- | Smart constructor that produces an entry with no meta. The resulting
-- wire shape is byte-for-byte identical to the bare 'ISMAction', so
-- callers migrating from the legacy @[ISMAction]@ shape can wrap each
-- element mechanically.
mkISMActionEntry :: ISMAction -> ISMActionEntry
mkISMActionEntry a = ISMActionEntry a Nothing Nothing

instance FromJSON ISMActionEntry where
  parseJSON = withObject "ISMActionEntry" $ \o -> do
    -- Strip the meta keys so the remaining single-key object parses as
    -- the underlying 'ISMAction' via its existing instance.
    let body = Object (deleteSeveral ["timeout", "retry"] o)
    ismActionEntryAction <- parseJSON body
    ismActionEntryTimeout <- o .:? "timeout"
    ismActionEntryRetry <- o .:? "retry"
    return ISMActionEntry {..}

instance ToJSON ISMActionEntry where
  toJSON ISMActionEntry {..} =
    case toJSON ismActionEntryAction of
      Object inner ->
        Object (deleteSeveral ["timeout", "retry"] inner <> meta)
        where
          meta =
            KM.fromList $
              [ ("timeout", toJSON t) | Just t <- [ismActionEntryTimeout]
              ]
                <> [ ("retry", toJSON r) | Just r <- [ismActionEntryRetry]
                   ]
      -- Defensive: 'ISMAction' always renders to a single-key 'Object',
      -- so this branch is unreachable in practice but keeps the instance
      -- total.
      other -> other

ismActionEntryActionLens :: Lens' ISMActionEntry ISMAction
ismActionEntryActionLens = lens ismActionEntryAction (\x y -> x {ismActionEntryAction = y})

ismActionEntryTimeoutLens :: Lens' ISMActionEntry (Maybe Text)
ismActionEntryTimeoutLens = lens ismActionEntryTimeout (\x y -> x {ismActionEntryTimeout = y})

ismActionEntryRetryLens :: Lens' ISMActionEntry (Maybe ISMRetryConfig)
ismActionEntryRetryLens = lens ismActionEntryRetry (\x y -> x {ismActionEntryRetry = y})

-- | Config for 'ISMActionRollover'. OS requires at least one threshold; we keep
-- all four 'Maybe' so callers can express any subset. Sizes/ages carry units
-- (e.g. @"1gb"@, @"1d"@) so they are 'Text', not numbers.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#rollover>
data ISMRolloverConfig = ISMRolloverConfig
  { ismRolloverConfigMinSize :: Maybe Text,
    ismRolloverConfigMinDocCount :: Maybe Int,
    ismRolloverConfigMinIndexAge :: Maybe Text,
    ismRolloverConfigMinPrimaryShardSize :: Maybe Text,
    ismRolloverConfigCopyAlias :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON ISMRolloverConfig where
  parseJSON = withObject "ISMRolloverConfig" $ \v -> do
    ismRolloverConfigMinSize <- v .:? "min_size"
    ismRolloverConfigMinDocCount <- v .:? "min_doc_count"
    ismRolloverConfigMinIndexAge <- v .:? "min_index_age"
    ismRolloverConfigMinPrimaryShardSize <- v .:? "min_primary_shard_size"
    ismRolloverConfigCopyAlias <- v .:? "copy_alias"
    return ISMRolloverConfig {..}

instance ToJSON ISMRolloverConfig where
  toJSON ISMRolloverConfig {..} =
    omitNulls
      [ "min_size" .= ismRolloverConfigMinSize,
        "min_doc_count" .= ismRolloverConfigMinDocCount,
        "min_index_age" .= ismRolloverConfigMinIndexAge,
        "min_primary_shard_size" .= ismRolloverConfigMinPrimaryShardSize,
        "copy_alias" .= ismRolloverConfigCopyAlias
      ]

-- | Config for 'ISMActionForceMerge'.
-- @max_num_segments@ is the only field documented for OS 1.3. OS 2.x added
-- @wait_for_completion@ (default @true@) and @task_execution_timeout@ (default
-- @1h@, only meaningful when @wait_for_completion@ is @false@); both are
-- optional and rendered as duration strings (e.g. @"1h"@), hence 'Text'.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#force-merge>
data ISMForceMergeConfig = ISMForceMergeConfig
  { ismForceMergeConfigMaxNumSegments :: Maybe Int,
    ismForceMergeConfigWaitForCompletion :: Maybe Bool,
    ismForceMergeConfigTaskExecutionTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMForceMergeConfig where
  parseJSON = withObject "ISMForceMergeConfig" $ \v -> do
    ismForceMergeConfigMaxNumSegments <- v .:? "max_num_segments"
    ismForceMergeConfigWaitForCompletion <- v .:? "wait_for_completion"
    ismForceMergeConfigTaskExecutionTimeout <- v .:? "task_execution_timeout"
    return ISMForceMergeConfig {..}

instance ToJSON ISMForceMergeConfig where
  toJSON ISMForceMergeConfig {..} =
    omitNulls
      [ "max_num_segments" .= ismForceMergeConfigMaxNumSegments,
        "wait_for_completion" .= ismForceMergeConfigWaitForCompletion,
        "task_execution_timeout" .= ismForceMergeConfigTaskExecutionTimeout
      ]

-- | Config for 'ISMActionAllocation'. Each of @require@, @include@, @exclude@
-- maps allocation attribute names to (comma-separated) values. @wait_for@
-- gates whether the policy blocks until the reallocation completes
-- (<https://github.com/opensearch-project/index-management/blob/main/src/main/kotlin/org/opensearch/indexmanagement/indexstatemanagement/action/AllocationAction.kt AllocationAction>:
-- @val waitFor: Boolean = false@).
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#allocation>
data ISMAllocationConfig = ISMAllocationConfig
  { ismAllocationConfigRequire :: Maybe (Map.Map Text Text),
    ismAllocationConfigInclude :: Maybe (Map.Map Text Text),
    ismAllocationConfigExclude :: Maybe (Map.Map Text Text),
    ismAllocationConfigWaitFor :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON ISMAllocationConfig where
  parseJSON = withObject "ISMAllocationConfig" $ \v -> do
    ismAllocationConfigRequire <- v .:? "require"
    ismAllocationConfigInclude <- v .:? "include"
    ismAllocationConfigExclude <- v .:? "exclude"
    ismAllocationConfigWaitFor <- v .:? "wait_for"
    return ISMAllocationConfig {..}

instance ToJSON ISMAllocationConfig where
  toJSON ISMAllocationConfig {..} =
    omitNulls
      [ "require" .= ismAllocationConfigRequire,
        "include" .= ismAllocationConfigInclude,
        "exclude" .= ismAllocationConfigExclude,
        "wait_for" .= ismAllocationConfigWaitFor
      ]

-- | Config for 'ISMActionReplicaCount'. OS requires @number_of_replicas@ to be
-- present (it has no sensible default), so the field is a strict 'Int' rather
-- than 'Maybe'. A caller who builds 'ISMActionReplicaCount' 'Nothing' encodes
-- as @{"replica_count":{}}@ which the server will reject — that path is
-- intended only for round-tripping malformed payloads.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#replica-count>
data ISMReplicaCountConfig = ISMReplicaCountConfig
  { ismReplicaCountConfigNumberOfReplicas :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON ISMReplicaCountConfig where
  parseJSON = withObject "ISMReplicaCountConfig" $ \v -> do
    ismReplicaCountConfigNumberOfReplicas <- v .: "number_of_replicas"
    return ISMReplicaCountConfig {..}

instance ToJSON ISMReplicaCountConfig where
  toJSON ISMReplicaCountConfig {..} =
    object ["number_of_replicas" .= ismReplicaCountConfigNumberOfReplicas]

-- | One sub-action inside an 'ISMAliasConfig' @actions@ array. OS supports
-- @add@ and @remove@; both carry at least the alias name. @add@ additionally
-- accepts @index@ (which index to attach) and @is_write_index@. This is the
-- minimal typed surface covering the documented example
-- (<https://docs.opensearch.org/3.7/im-plugin/ism/policies/#alias>); any
-- more exotic sub-action can still be carried losslessly via
-- 'ISMActionCustom' on the outer 'ISMAction'.
data ISMAliasAction
  = ISMAliasActionAdd
      { ismAliasActionAddAlias :: Text,
        ismAliasActionAddIndex :: Maybe Text,
        ismAliasActionAddIsWriteIndex :: Maybe Bool
      }
  | ISMAliasActionRemove
      { ismAliasActionRemoveAlias :: Text
      }
  deriving stock (Eq, Show)

instance FromJSON ISMAliasAction where
  parseJSON = withObject "ISMAliasAction" $ \o -> case KM.toList o of
    [] -> fail "ISMAliasAction: empty object"
    ((k, v) : _) -> case AKey.toText k of
      "add" ->
        withObject
          "ISMAliasActionAdd"
          ( \cfg -> do
              ismAliasActionAddAlias <- cfg .: "alias"
              ismAliasActionAddIndex <- cfg .:? "index"
              ismAliasActionAddIsWriteIndex <- cfg .:? "is_write_index"
              return ISMAliasActionAdd {..}
          )
          v
      "remove" ->
        withObject
          "ISMAliasActionRemove"
          ( \cfg -> do
              ismAliasActionRemoveAlias <- cfg .: "alias"
              return ISMAliasActionRemove {..}
          )
          v
      other -> fail ("ISMAliasAction: unexpected key " <> T.unpack other)

instance ToJSON ISMAliasAction where
  toJSON = \case
    ISMAliasActionAdd {..} ->
      object
        [ AKey.fromText "add"
            .= omitNulls
              [ "alias" .= ismAliasActionAddAlias,
                "index" .= ismAliasActionAddIndex,
                "is_write_index" .= ismAliasActionAddIsWriteIndex
              ]
        ]
    ISMAliasActionRemove {..} ->
      object
        [ AKey.fromText "remove"
            .= object ["alias" .= ismAliasActionRemoveAlias]
        ]

-- | Config for 'ISMActionAlias'. Wraps the @actions@ array of @add@ \/ @remove@
-- sub-actions (see 'ISMAliasAction').
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/policies/#alias>
newtype ISMAliasConfig = ISMAliasConfig
  { ismAliasConfigActions :: [ISMAliasAction]
  }
  deriving stock (Eq, Show)

instance FromJSON ISMAliasConfig where
  parseJSON = withObject "ISMAliasConfig" $ \v -> do
    ismAliasConfigActions <- v .:? "actions" .!= []
    return ISMAliasConfig {..}

instance ToJSON ISMAliasConfig where
  toJSON ISMAliasConfig {..} =
    object ["actions" .= ismAliasConfigActions]

-- | One entry in the @failed_indices@ array of an 'ISMUpdatedIndicesResponse'.
-- Carries the index that rejected an ISM policy operation along with the
-- reason. @index_uuid@ is @null@ when the index does not exist.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/#add-policy>
data ISMFailedIndex = ISMFailedIndex
  { ismFailedIndexName :: Text,
    ismFailedIndexUuid :: Maybe Text,
    ismFailedIndexReason :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMFailedIndex where
  parseJSON = withObject "ISMFailedIndex" $ \v -> do
    ismFailedIndexName <- v .: "index_name"
    ismFailedIndexUuid <- v .:? "index_uuid"
    ismFailedIndexReason <- v .: "reason"
    return ISMFailedIndex {..}

instance ToJSON ISMFailedIndex where
  toJSON ISMFailedIndex {..} =
    object
      [ "index_name" .= ismFailedIndexName,
        "index_uuid" .= ismFailedIndexUuid,
        "reason" .= ismFailedIndexReason
      ]

-- | Response body shared by the ISM index-mutation endpoints
-- @POST /_plugins/_ism/add\/remove\/change_policy\/retry\/{index}@.
-- OpenSearch reports @updated_indices@, whether any @failures@ occurred, and a
-- @failed_indices@ list describing each index that rejected the operation.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/>
data ISMUpdatedIndicesResponse = ISMUpdatedIndicesResponse
  { ismUpdatedIndicesResponseUpdatedIndices :: Int,
    ismUpdatedIndicesResponseFailures :: Bool,
    ismUpdatedIndicesResponseFailedIndices :: [ISMFailedIndex]
  }
  deriving stock (Eq, Show)

-- | Backwards-compatible alias. The @add@, @remove@, @change_policy@ and
-- @retry@ ISM endpoints all share this response shape; the type was originally
-- introduced as @AddISMPolicyResponse@ before the shared shape was recognised.
type AddISMPolicyResponse = ISMUpdatedIndicesResponse

instance FromJSON ISMUpdatedIndicesResponse where
  parseJSON = withObject "ISMUpdatedIndicesResponse" $ \v -> do
    ismUpdatedIndicesResponseUpdatedIndices <- v .: "updated_indices"
    ismUpdatedIndicesResponseFailures <- v .: "failures"
    ismUpdatedIndicesResponseFailedIndices <- v .:? "failed_indices" .!= []
    return ISMUpdatedIndicesResponse {..}

instance ToJSON ISMUpdatedIndicesResponse where
  toJSON ISMUpdatedIndicesResponse {..} =
    object
      [ "updated_indices" .= ismUpdatedIndicesResponseUpdatedIndices,
        "failures" .= ismUpdatedIndicesResponseFailures,
        "failed_indices" .= ismUpdatedIndicesResponseFailedIndices
      ]

-- | Optional filter inside a 'ChangePolicyRequest'. Restricts the policy change
-- to managed indices currently in the given @state@.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/#change-policy>
data ISMChangePolicyInclude = ISMChangePolicyInclude
  { ismChangePolicyIncludeState :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMChangePolicyInclude where
  parseJSON = withObject "ISMChangePolicyInclude" $ \v -> do
    ismChangePolicyIncludeState <- v .: "state"
    return ISMChangePolicyInclude {..}

instance ToJSON ISMChangePolicyInclude where
  toJSON ISMChangePolicyInclude {..} =
    object ["state" .= ismChangePolicyIncludeState]

-- | Request body for @POST /_plugins/_ism/change_policy\/{index}@.
-- @policy_id@ selects the new policy; @state@ optionally names the state the
-- managed index transitions to after the change takes effect; @include@
-- optionally filters which currently-managed indices the change applies to.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/#change-policy>
data ChangePolicyRequest = ChangePolicyRequest
  { changePolicyRequestId :: PolicyId,
    changePolicyRequestState :: Maybe Text,
    changePolicyRequestInclude :: [ISMChangePolicyInclude]
  }
  deriving stock (Eq, Show)

instance FromJSON ChangePolicyRequest where
  parseJSON = withObject "ChangePolicyRequest" $ \v -> do
    changePolicyRequestId <- v .: "policy_id"
    changePolicyRequestState <- v .:? "state"
    changePolicyRequestInclude <- v .:? "include" .!= []
    return ChangePolicyRequest {..}

instance ToJSON ChangePolicyRequest where
  toJSON ChangePolicyRequest {..} =
    omitNulls
      [ "policy_id" .= unPolicyId changePolicyRequestId,
        "state" .= changePolicyRequestState,
        "include" .= changePolicyRequestInclude
      ]

-- $explainSubshapes
--
-- The @GET /_plugins/_ism/explain/{index}@ response is a JSON object keyed by
-- index name. Each value mixes (a) arbitrary index settings whose keys contain
-- dots (e.g. @index.plugins.index_state_management.policy_id@) with (b) a
-- fixed set of managed-index fields (@index@, @state@, @action@, ...). To stay
-- lossless for the unmanaged case, the dotted @policy_id@ settings are
-- captured explicitly; every managed-index field is 'Maybe' so the minimal
-- unmanaged body @{"index.plugins...policy_id": "p"}@ decodes cleanly.
--
-- The full @policy@ sub-object is carried as an opaque 'Value' until the typed
-- ISM policy schema lands (tracked separately).
--
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/#explain-index>

-- | A named ISM runtime entity (a @state@ or an @action@) with the epoch-ms
-- instant at which it became active.
data ISMExplanationNamed = ISMExplanationNamed
  { ismExplanationNamedName :: Text,
    ismExplanationNamedStartTime :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationNamed where
  parseJSON = withObject "ISMExplanationNamed" $ \v -> do
    ismExplanationNamedName <- v .: "name"
    ismExplanationNamedStartTime <- v .:? "start_time"
    return ISMExplanationNamed {..}

instance ToJSON ISMExplanationNamed where
  toJSON ISMExplanationNamed {..} =
    omitNulls
      [ "name" .= ismExplanationNamedName,
        "start_time" .= ismExplanationNamedStartTime
      ]

-- | The @action@ object in an explain entry.
data ISMExplanationAction = ISMExplanationAction
  { ismExplanationActionName :: Text,
    ismExplanationActionStartTime :: Maybe Int,
    ismExplanationActionIndex :: Maybe Int,
    ismExplanationActionFailed :: Maybe Bool,
    ismExplanationActionConsumedRetries :: Maybe Int,
    ismExplanationActionLastRetryTime :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationAction where
  parseJSON = withObject "ISMExplanationAction" $ \v -> do
    ismExplanationActionName <- v .: "name"
    ismExplanationActionStartTime <- v .:? "start_time"
    ismExplanationActionIndex <- v .:? "index"
    ismExplanationActionFailed <- v .:? "failed"
    ismExplanationActionConsumedRetries <- v .:? "consumed_retries"
    ismExplanationActionLastRetryTime <- v .:? "last_retry_time"
    return ISMExplanationAction {..}

instance ToJSON ISMExplanationAction where
  toJSON ISMExplanationAction {..} =
    omitNulls
      [ "name" .= ismExplanationActionName,
        "start_time" .= ismExplanationActionStartTime,
        "index" .= ismExplanationActionIndex,
        "failed" .= ismExplanationActionFailed,
        "consumed_retries" .= ismExplanationActionConsumedRetries,
        "last_retry_time" .= ismExplanationActionLastRetryTime
      ]

-- | The @step@ object in an explain entry.
data ISMExplanationStep = ISMExplanationStep
  { ismExplanationStepName :: Text,
    ismExplanationStepStartTime :: Maybe Int,
    ismExplanationStepStepStatus :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationStep where
  parseJSON = withObject "ISMExplanationStep" $ \v -> do
    ismExplanationStepName <- v .: "name"
    ismExplanationStepStartTime <- v .:? "start_time"
    ismExplanationStepStepStatus <- v .:? "step_status"
    return ISMExplanationStep {..}

instance ToJSON ISMExplanationStep where
  toJSON ISMExplanationStep {..} =
    omitNulls
      [ "name" .= ismExplanationStepName,
        "start_time" .= ismExplanationStepStartTime,
        "step_status" .= ismExplanationStepStepStatus
      ]

-- | The @retry_info@ object in an explain entry.
data ISMExplanationRetryInfo = ISMExplanationRetryInfo
  { ismExplanationRetryInfoFailed :: Bool,
    ismExplanationRetryInfoConsumedRetries :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationRetryInfo where
  parseJSON = withObject "ISMExplanationRetryInfo" $ \v -> do
    ismExplanationRetryInfoFailed <- v .: "failed"
    ismExplanationRetryInfoConsumedRetries <- v .: "consumed_retries"
    return ISMExplanationRetryInfo {..}

instance ToJSON ISMExplanationRetryInfo where
  toJSON ISMExplanationRetryInfo {..} =
    object
      [ "failed" .= ismExplanationRetryInfoFailed,
        "consumed_retries" .= ismExplanationRetryInfoConsumedRetries
      ]

-- | The @info@ object in an explain entry.
data ISMExplanationInfo = ISMExplanationInfo
  { ismExplanationInfoMessage :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationInfo where
  parseJSON = withObject "ISMExplanationInfo" $ \v -> do
    ismExplanationInfoMessage <- v .: "message"
    return ISMExplanationInfo {..}

instance ToJSON ISMExplanationInfo where
  toJSON ISMExplanationInfo {..} =
    object ["message" .= ismExplanationInfoMessage]

-- | The @validate@ object returned when explain is called with
-- @validate_action=true@.
data ISMExplanationValidate = ISMExplanationValidate
  { ismExplanationValidateValidationMessage :: Text,
    ismExplanationValidateValidationStatus :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationValidate where
  parseJSON = withObject "ISMExplanationValidate" $ \v -> do
    ismExplanationValidateValidationMessage <- v .: "validation_message"
    ismExplanationValidateValidationStatus <- v .: "validation_status"
    return ISMExplanationValidate {..}

instance ToJSON ISMExplanationValidate where
  toJSON ISMExplanationValidate {..} =
    object
      [ "validation_message" .= ismExplanationValidateValidationMessage,
        "validation_status" .= ismExplanationValidateValidationStatus
      ]

-- | Per-index value in an 'ISMExplanation'. Every field is 'Maybe' because the
-- explain response ranges from a bare settings-only object (unmanaged index)
-- to the full managed-index status. The dotted @policy_id@ settings are
-- captured explicitly so the unmanaged case is not lossy.
data ISMExplanationEntry = ISMExplanationEntry
  { ismExplanationEntryIndex :: Maybe Text,
    ismExplanationEntryIndexUuid :: Maybe Text,
    ismExplanationEntryPolicyId :: Maybe Text,
    ismExplanationEntryEnabled :: Maybe Bool,
    ismExplanationEntryEnabledTime :: Maybe Int,
    ismExplanationEntryPolicySeqNo :: Maybe Int,
    ismExplanationEntryPolicyPrimaryTerm :: Maybe Int,
    ismExplanationEntryRolledOver :: Maybe Bool,
    ismExplanationEntryIndexCreationDate :: Maybe Int,
    ismExplanationEntryState :: Maybe ISMExplanationNamed,
    ismExplanationEntryAction :: Maybe ISMExplanationAction,
    ismExplanationEntryStep :: Maybe ISMExplanationStep,
    ismExplanationEntryRetryInfo :: Maybe ISMExplanationRetryInfo,
    ismExplanationEntryInfo :: Maybe ISMExplanationInfo,
    ismExplanationEntryPolicy :: Maybe Value,
    ismExplanationEntryValidate :: Maybe ISMExplanationValidate,
    ismExplanationEntryPolicyIdSetting :: Maybe Text,
    ismExplanationEntryOpendistroPolicyIdSetting :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationEntry where
  parseJSON = withObject "ISMExplanationEntry" $ \v -> do
    ismExplanationEntryIndex <- v .:? "index"
    ismExplanationEntryIndexUuid <- v .:? "index_uuid"
    ismExplanationEntryPolicyId <- v .:? "policy_id"
    ismExplanationEntryEnabled <- v .:? "enabled"
    ismExplanationEntryEnabledTime <- v .:? "enabled_time"
    ismExplanationEntryPolicySeqNo <- v .:? "policy_seq_no"
    ismExplanationEntryPolicyPrimaryTerm <- v .:? "policy_primary_term"
    ismExplanationEntryRolledOver <- v .:? "rolled_over"
    ismExplanationEntryIndexCreationDate <- v .:? "index_creation_date"
    ismExplanationEntryState <- v .:? "state"
    ismExplanationEntryAction <- v .:? "action"
    ismExplanationEntryStep <- v .:? "step"
    ismExplanationEntryRetryInfo <- v .:? "retry_info"
    ismExplanationEntryInfo <- v .:? "info"
    ismExplanationEntryPolicy <- v .:? "policy"
    ismExplanationEntryValidate <- v .:? "validate"
    ismExplanationEntryPolicyIdSetting <-
      v .:? "index.plugins.index_state_management.policy_id"
    ismExplanationEntryOpendistroPolicyIdSetting <-
      v .:? "index.opendistro.index_state_management.policy_id"
    return ISMExplanationEntry {..}

instance ToJSON ISMExplanationEntry where
  toJSON ISMExplanationEntry {..} =
    omitNulls
      [ "index" .= ismExplanationEntryIndex,
        "index_uuid" .= ismExplanationEntryIndexUuid,
        "policy_id" .= ismExplanationEntryPolicyId,
        "enabled" .= ismExplanationEntryEnabled,
        "enabled_time" .= ismExplanationEntryEnabledTime,
        "policy_seq_no" .= ismExplanationEntryPolicySeqNo,
        "policy_primary_term" .= ismExplanationEntryPolicyPrimaryTerm,
        "rolled_over" .= ismExplanationEntryRolledOver,
        "index_creation_date" .= ismExplanationEntryIndexCreationDate,
        "state" .= ismExplanationEntryState,
        "action" .= ismExplanationEntryAction,
        "step" .= ismExplanationEntryStep,
        "retry_info" .= ismExplanationEntryRetryInfo,
        "info" .= ismExplanationEntryInfo,
        "policy" .= ismExplanationEntryPolicy,
        "validate" .= ismExplanationEntryValidate,
        "index.plugins.index_state_management.policy_id" .= ismExplanationEntryPolicyIdSetting,
        "index.opendistro.index_state_management.policy_id" .= ismExplanationEntryOpendistroPolicyIdSetting
      ]

-- | Response of @GET /_plugins/_ism/explain/{index}@: a map keyed by index
-- name plus an optional @total_managed_indices@ count (present when at least
-- one queried index is managed). Unknown per-index keys are ignored; the
-- dotted @policy_id@ settings are captured by 'ISMExplanationEntry'.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/#explain-index>
data ISMExplanation = ISMExplanation
  { ismExplanationEntries :: Map.Map Text ISMExplanationEntry,
    ismExplanationTotalManagedIndices :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanation where
  parseJSON = withObject "ISMExplanation" $ \v -> do
    ismExplanationTotalManagedIndices <- v .:? "total_managed_indices"
    let entryPairs =
          [ (AKey.toText k, val)
            | (k, val) <- KM.toList v,
              k /= "total_managed_indices"
          ]
    ismExplanationEntries <-
      Map.fromList
        <$> traverse
          (\(k, val) -> fmap ((,) k) (parseJSON val))
          entryPairs
    return ISMExplanation {..}

instance ToJSON ISMExplanation where
  toJSON ISMExplanation {..} =
    Object $
      KM.fromList $
        [ (AKey.fromText k, toJSON e)
          | (k, e) <- Map.toList ismExplanationEntries
        ]
          <> [ (AKey.fromText "total_managed_indices", toJSON n)
               | Just n <- [ismExplanationTotalManagedIndices]
             ]

-- | Filter criteria for 'explainISMIndexFiltered'
-- (@POST /_plugins/_ism/explain/{index}@, "Explain index with filtering",
-- introduced in OpenSearch 2.12). Every field is optional; 'Nothing' means
-- "any value". The server returns only indexes matching /all/ specified
-- criteria. The wire body wraps this in a @filter@ key — see
-- 'ISMExplainFilterRequest'.
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/#explain-index-with-filtering>
data ISMExplainFilter = ISMExplainFilter
  { ismExplainFilterPolicyId :: Maybe Text,
    ismExplainFilterState :: Maybe Text,
    ismExplainFilterActionType :: Maybe Text,
    ismExplainFilterFailed :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'ISMExplainFilter' with every criterion set to 'Nothing' (no filtering).
-- Encodes to @{}@, so the resulting request body is @{"filter":{}}@.
defaultISMExplainFilter :: ISMExplainFilter
defaultISMExplainFilter =
  ISMExplainFilter
    { ismExplainFilterPolicyId = Nothing,
      ismExplainFilterState = Nothing,
      ismExplainFilterActionType = Nothing,
      ismExplainFilterFailed = Nothing
    }

instance ToJSON ISMExplainFilter where
  toJSON ISMExplainFilter {..} =
    omitNulls
      [ "policy_id" .= ismExplainFilterPolicyId,
        "state" .= ismExplainFilterState,
        "action_type" .= ismExplainFilterActionType,
        "failed" .= ismExplainFilterFailed
      ]

-- | Request body for 'explainISMIndexFiltered'. Wraps an 'ISMExplainFilter'
-- in the @filter@ key so the encoded body matches the documented
-- @{"filter": {...}}@ shape.
data ISMExplainFilterRequest = ISMExplainFilterRequest
  { ismExplainFilterRequestFilter :: ISMExplainFilter
  }
  deriving stock (Eq, Show)

instance ToJSON ISMExplainFilterRequest where
  toJSON ISMExplainFilterRequest {..} =
    object ["filter" .= ismExplainFilterRequestFilter]

-- | A single policy entry as returned by @GET /_plugins/_ism/policies[\/{id}]@.
-- The @policy@ sub-object is the full managed-policy wrapper (with
-- @policy_id@, @schema_version@, @states@, ...) and is carried as an opaque
-- 'Value' until the typed ISM policy schema lands (tracked separately).
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/#get-policies>
data ISMPolicyInfo = ISMPolicyInfo
  { ismPolicyInfoId :: Text,
    ismPolicyInfoVersion :: Maybe DocVersion,
    ismPolicyInfoSeqNo :: Int,
    ismPolicyInfoPrimaryTerm :: Int,
    ismPolicyInfoPolicy :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON ISMPolicyInfo where
  parseJSON = withObject "ISMPolicyInfo" $ \v -> do
    ismPolicyInfoId <- v .: "_id"
    ismPolicyInfoVersion <- v .:? "_version"
    ismPolicyInfoSeqNo <- v .: "_seq_no"
    ismPolicyInfoPrimaryTerm <- v .: "_primary_term"
    ismPolicyInfoPolicy <- v .: "policy"
    return ISMPolicyInfo {..}

instance ToJSON ISMPolicyInfo where
  toJSON ISMPolicyInfo {..} =
    omitNulls
      [ "_id" .= ismPolicyInfoId,
        "_version" .= ismPolicyInfoVersion,
        "_seq_no" .= ismPolicyInfoSeqNo,
        "_primary_term" .= ismPolicyInfoPrimaryTerm,
        "policy" .= ismPolicyInfoPolicy
      ]

-- | Response of @GET /_plugins/_ism/policies@ (the list variant).
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/#get-policies>
data GetISMPoliciesResponse = GetISMPoliciesResponse
  { getISMPoliciesResponsePolicies :: [ISMPolicyInfo]
  }
  deriving stock (Eq, Show)

instance FromJSON GetISMPoliciesResponse where
  parseJSON = withObject "GetISMPoliciesResponse" $ \v -> do
    getISMPoliciesResponsePolicies <- v .: "policies"
    return GetISMPoliciesResponse {..}

instance ToJSON GetISMPoliciesResponse where
  toJSON GetISMPoliciesResponse {..} =
    object ["policies" .= getISMPoliciesResponsePolicies]

-- | Optional filtering / pagination parameters for 'getISMPolicies'.
-- All fields are optional; see the @Get policies@ query parameters table.
data ISMPoliciesQuery = ISMPoliciesQuery
  { ismPoliciesQuerySize :: Maybe Int,
    ismPoliciesQueryFrom :: Maybe Int,
    ismPoliciesQuerySortField :: Maybe Text,
    ismPoliciesQuerySortOrder :: Maybe Text,
    ismPoliciesQueryQueryString :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Render an 'ISMPoliciesQuery' as the query-string pairs accepted by the
-- @GET /_plugins/_ism/policies@ endpoint. 'Nothing' fields are omitted so the
-- request only carries the parameters the caller set.
ismPoliciesQueryToPairs :: ISMPoliciesQuery -> [(Text, Maybe Text)]
ismPoliciesQueryToPairs ISMPoliciesQuery {..} =
  catMaybes
    [ fmap (\n -> ("size", Just (showText n))) ismPoliciesQuerySize,
      fmap (\n -> ("from", Just (showText n))) ismPoliciesQueryFrom,
      fmap (\t -> ("sortField", Just t)) ismPoliciesQuerySortField,
      fmap (\t -> ("sortOrder", Just t)) ismPoliciesQuerySortOrder,
      fmap (\t -> ("queryString", Just t)) ismPoliciesQueryQueryString
    ]

-- | Optional parameters for 'explainISMIndexWith'
-- (@GET /_plugins/_ism/explain/{index}@). All four documented query
-- parameters are modelled:
--
-- * @show_policy@ — returns the full managed-index policy in the response.
-- * @validate_action@ — validates the cached actions in the managed index
--   metadata.
-- * @local@ — /OpenSearch only/. Whether to return local information such
--   as the managed index metadata. Default is @false@.
-- * @expand_wildcards@ — controls wildcard index expansion (@open@,
--   @closed@, @hidden@, @all@, @none@). Reuses the 'ExpandWildcards' sum
--   type shared with the search and count endpoints; the server accepts a
--   comma-separated list so we model it as a 'NonEmpty' to encode "at
--   least one".
--
-- See <https://docs.opensearch.org/3.7/im-plugin/ism/api/#explain-index>
data ISMExplainOptions = ISMExplainOptions
  { ismExplainOptionsShowPolicy :: Bool,
    ismExplainOptionsValidateAction :: Bool,
    ismExplainOptionsLocal :: Maybe Bool,
    ismExplainOptionsExpandWildcards :: Maybe (NonEmpty ExpandWildcards)
  }
  deriving stock (Eq, Show)

-- | 'ISMExplainOptions' with every parameter set to its no-op value
-- (@show_policy = False@, @validate_action = False@, @local = Nothing@,
-- @expand_wildcards = Nothing@). Produces no query string, so a call made
-- with this value is byte-identical to the legacy @explainISMIndex@ wire
-- shape.
defaultISMExplainOptions :: ISMExplainOptions
defaultISMExplainOptions =
  ISMExplainOptions
    { ismExplainOptionsShowPolicy = False,
      ismExplainOptionsValidateAction = False,
      ismExplainOptionsLocal = Nothing,
      ismExplainOptionsExpandWildcards = Nothing
    }

-- | Render an 'ISMExplainOptions' as the query-string pairs accepted by the
-- @GET /_plugins/_ism/explain/{index}@ endpoint. 'False' bool flags and
-- 'Nothing' fields are omitted, so 'defaultISMExplainOptions' produces an
-- empty list. The order of the returned list is stable but /unspecified/ —
-- callers (including tests) should treat it as a set and not pattern-match
-- on the head. The underlying 'withQueries' is order-insensitive.
ismExplainOptionsParams :: ISMExplainOptions -> [(Text, Maybe Text)]
ismExplainOptionsParams ISMExplainOptions {..} =
  catMaybes
    [ if ismExplainOptionsShowPolicy
        then Just ("show_policy", Just "true")
        else Nothing,
      if ismExplainOptionsValidateAction
        then Just ("validate_action", Just "true")
        else Nothing,
      fmap (\b -> ("local", Just (if b then "true" else "false"))) ismExplainOptionsLocal,
      fmap (\xs -> ("expand_wildcards", Just (renderExpandWildcards xs))) ismExplainOptionsExpandWildcards
    ]
  where
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList

-- =========================================================================
-- Simulate policy (OS 3.7+)
-- =========================================================================

-- | Request body for @POST /_plugins/_ism/simulate@ (OS 3.7+). Exactly
-- one of 'simulateISMPolicyRequestPolicyId' or
-- 'simulateISMPolicyRequestPolicy' must be provided; the server rejects
-- the request with a 400 if both or neither are supplied. The
-- 'simulateISMPolicyRequestIndices' list names the indexes (or wildcard
-- patterns) to simulate the policy against; patterns that match no
-- indexes are silently ignored, and concrete index names that do not
-- exist return an inline per-index @error@ in the response (NOT an HTTP
-- 404).
data SimulateISMPolicyRequest = SimulateISMPolicyRequest
  { simulateISMPolicyRequestPolicyId :: Maybe Text,
    simulateISMPolicyRequestPolicy :: Maybe ISMPolicyBody,
    simulateISMPolicyRequestIndices :: [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON SimulateISMPolicyRequest where
  toJSON r =
    omitNulls
      [ "policy_id" .= simulateISMPolicyRequestPolicyId r,
        "policy" .= simulateISMPolicyRequestPolicy r,
        "indices" .= simulateISMPolicyRequestIndices r
      ]

instance FromJSON SimulateISMPolicyRequest where
  parseJSON = withObject "SimulateISMPolicyRequest" $ \o ->
    SimulateISMPolicyRequest
      <$> o .:? "policy_id"
      <*> o .:? "policy"
      <*> o .:? "indices" .!= []

-- | A single transition-condition evaluation inside a
-- 'SimulateISMPolicyResult'. When the index is in the transition phase,
-- the server evaluates each outgoing transition's conditions and reports
-- whether the condition was met. The @condition_type@ is @"unconditional"@
-- for transitions with no conditions; in that case @current_value@ and
-- @required_value@ are omitted.
data SimulateISMTransitionEvaluation = SimulateISMTransitionEvaluation
  { simulateISMTransitionEvaluationStateName :: Maybe Text,
    simulateISMTransitionEvaluationConditionMet :: Maybe Bool,
    simulateISMTransitionEvaluationConditionType :: Maybe Text,
    simulateISMTransitionEvaluationCurrentValue :: Maybe Text,
    simulateISMTransitionEvaluationRequiredValue :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SimulateISMTransitionEvaluation where
  parseJSON = withObject "SimulateISMTransitionEvaluation" $ \o ->
    SimulateISMTransitionEvaluation
      <$> o .:? "state_name"
      <*> o .:? "condition_met"
      <*> o .:? "condition_type"
      <*> o .:? "current_value"
      <*> o .:? "required_value"

instance ToJSON SimulateISMTransitionEvaluation where
  toJSON e =
    omitNulls
      [ "state_name" .= simulateISMTransitionEvaluationStateName e,
        "condition_met" .= simulateISMTransitionEvaluationConditionMet e,
        "condition_type" .= simulateISMTransitionEvaluationConditionType e,
        "current_value" .= simulateISMTransitionEvaluationCurrentValue e,
        "required_value" .= simulateISMTransitionEvaluationRequiredValue e
      ]

-- | A single per-index result in the simulate-policy response. The
-- @error@ field is present only when the index does not exist or another
-- index-level error occurs; when present, @current_state@,
-- @current_action@, @transition_evaluation@, and @next_state@ are
-- omitted. The @index_uuid@ is @null@ when the index was not found.
data SimulateISMPolicyResult = SimulateISMPolicyResult
  { simulateISMPolicyResultIndexName :: Maybe Text,
    simulateISMPolicyResultIndexUuid :: Maybe Text,
    simulateISMPolicyResultPolicyId :: Maybe Text,
    simulateISMPolicyResultIsManaged :: Maybe Bool,
    simulateISMPolicyResultCurrentState :: Maybe Text,
    simulateISMPolicyResultCurrentAction :: Maybe Text,
    simulateISMPolicyResultTransitionEvaluation :: Maybe [SimulateISMTransitionEvaluation],
    simulateISMPolicyResultNextState :: Maybe Text,
    simulateISMPolicyResultError :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SimulateISMPolicyResult where
  parseJSON = withObject "SimulateISMPolicyResult" $ \o ->
    SimulateISMPolicyResult
      <$> o .:? "index_name"
      <*> o .:? "index_uuid"
      <*> o .:? "policy_id"
      <*> o .:? "is_managed"
      <*> o .:? "current_state"
      <*> o .:? "current_action"
      <*> o .:? "transition_evaluation"
      <*> o .:? "next_state"
      <*> o .:? "error"

instance ToJSON SimulateISMPolicyResult where
  toJSON r =
    omitNulls
      [ "index_name" .= simulateISMPolicyResultIndexName r,
        "index_uuid" .= simulateISMPolicyResultIndexUuid r,
        "policy_id" .= simulateISMPolicyResultPolicyId r,
        "is_managed" .= simulateISMPolicyResultIsManaged r,
        "current_state" .= simulateISMPolicyResultCurrentState r,
        "current_action" .= simulateISMPolicyResultCurrentAction r,
        "transition_evaluation" .= simulateISMPolicyResultTransitionEvaluation r,
        "next_state" .= simulateISMPolicyResultNextState r,
        "error" .= simulateISMPolicyResultError r
      ]

-- | Response body for @POST /_plugins/_ism/simulate@
-- (@{simulate_results: [...]}@).
newtype SimulateISMPolicyResponse = SimulateISMPolicyResponse
  { simulateISMPolicyResponseSimulateResults :: [SimulateISMPolicyResult]
  }
  deriving stock (Eq, Show)

instance FromJSON SimulateISMPolicyResponse where
  parseJSON = withObject "SimulateISMPolicyResponse" $ \o ->
    SimulateISMPolicyResponse <$> o .:? "simulate_results" .!= []

instance ToJSON SimulateISMPolicyResponse where
  toJSON r = object ["simulate_results" .= simulateISMPolicyResponseSimulateResults r]
