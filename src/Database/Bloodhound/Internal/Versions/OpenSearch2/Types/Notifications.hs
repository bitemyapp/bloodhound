{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.Notifications
  ( NotificationConfigType (..),
    notificationConfigTypeText,
    NotificationTransport (..),
    NotificationConfig (..),
    NotificationConfigEntry (..),
    GetNotificationConfigsResponse (..),
    Channel (..),
    GetNotificationChannelsResponse (..),
    NotificationSortOrder (..),
    notificationSortOrderText,
    NotificationListOptions (..),
    defaultNotificationListOptions,
    notificationListOptionsParams,
    CreateNotificationConfigRequest (..),
    CreateNotificationConfigResponse (..),
    UpdateNotificationConfigRequest (..),
    DeleteNotificationConfigResponse (..),
    deleteResponseStatus,
    deleteResponseAllOK,
    NotificationFeaturesResponse (..),
    TestNotificationResponse (..),
    TestNotificationEventSource (..),
    TestNotificationStatus (..),
    TestNotificationDeliveryStatus (..),
    SlackTransport (..),
    ChimeTransport (..),
    WebhookTransport (..),
    MicrosoftTeamsTransport (..),
    SnsTransport (..),
    SesAccountTransport (..),
    SmtpAccountTransport (..),
    SmtpMethod (..),
    EmailGroupTransport (..),
    EmailTransport (..),
    EmailRecipient (..),
    NotificationTotalRelation (..),
    transportConfigType,
  )
where

import qualified Data.Aeson.Key as K (fromText)
import qualified Data.Aeson.KeyMap as KM
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports
import Numeric.Natural (Natural)

-- $schema
--
-- The Notifications plugin (see
-- <https://docs.opensearch.org/latest/observing-your-data/notifications/api/>)
-- centralizes outbound notification delivery for other OpenSearch plugins
-- (Alerting, Index State Management, Anomaly Detection, ...). A
-- 'NotificationConfig' binds a user-chosen name and description to a
-- /transport/ — the concrete delivery channel (Slack, Chime, Webhook,
-- Microsoft Teams, Amazon SNS, Amazon SES, SMTP account, email group,
-- or a fully-formed Email channel).
--
-- The plugin is shipped with OpenSearch 2.0+; it is not present on 1.x
-- clusters, hence this module exists only for OS2 and OS3.
--
-- The wire shape of a 'NotificationConfig' is a flat JSON object whose
-- @config_type@ field names the transport variant, and which additionally
-- embeds /exactly one/ transport object under a variant-specific key
-- (@slack@, @chime@, @webhook@, @microsoft_teams@, @sns@, @ses_account@,
-- @smtp_account@, @email_group@, @email@). The Haskell surface models
-- this as a sum type ('NotificationTransport') and derives the
-- @config_type@ tag from the chosen variant via 'transportConfigType', so
-- a 'NotificationConfig' cannot be constructed with an inconsistent
-- (config_type, transport) pair.
--
-- The create endpoint is asynchronous and synchronous at once: the POST
-- returns as soon as the config is persisted to the
-- @.opendistro-notifications-config@ system index, echoing the new
-- @config_id@ (server-assigned unless the caller supplies one). There is
-- no task to poll.
--
-- Doc ambiguities handled here deliberately:
--
-- * The plugin docs show both @config_id@ and @id@ as the top-level
--   identifier on POST. We read only @config_id@; a body carrying @id@
--   instead parses to a request with @config_id = Nothing@ (aeson
--   ignores unknown fields), so the server will generate one regardless.
-- * The @email.recipient_list@ example is shown both as
--   @[\"a\@b.com\"]\@@ (bare strings) and @[{\"recipient\":\"a\@b.com\"}]\@@
--   (objects); the @email_group@ example is object-shaped. We accept
--   both shapes on decode (see 'EmailRecipient'); 'ToJSON' always emits
--   the object form, so a bare-string input round-trips to the object
--   form.
-- * @smtp_account.method@ values are not fully enumerated in the docs;
--   the field is typed as 'Text' (not a closed enum) so adding a new
--   method (e.g. @none@ vs @ssl@ vs @start_tls@) does not require a
--   library release.

-- | The 9-variant @config_type@ enum documented at
-- <https://docs.opensearch.org/latest/observing-your-data/notifications/api/#create-notification-config>.
-- Serialization is lower-snake to match the wire shape exactly
-- (@ses_account@, @smtp_account@, @email_group@, @microsoft_teams@).
-- Unknown values parse-fail so a future plugin release adding a tenth
-- config type surfaces as a deliberate error rather than a silent drop.
data NotificationConfigType
  = NotificationConfigTypeSlack
  | NotificationConfigTypeChime
  | NotificationConfigTypeWebhook
  | NotificationConfigTypeMicrosoftTeams
  | NotificationConfigTypeSns
  | NotificationConfigTypeSesAccount
  | NotificationConfigTypeSmtpAccount
  | NotificationConfigTypeEmailGroup
  | NotificationConfigTypeEmail
  deriving stock (Eq, Show)

instance ToJSON NotificationConfigType where
  toJSON = \case
    NotificationConfigTypeSlack -> "slack"
    NotificationConfigTypeChime -> "chime"
    NotificationConfigTypeWebhook -> "webhook"
    NotificationConfigTypeMicrosoftTeams -> "microsoft_teams"
    NotificationConfigTypeSns -> "sns"
    NotificationConfigTypeSesAccount -> "ses_account"
    NotificationConfigTypeSmtpAccount -> "smtp_account"
    NotificationConfigTypeEmailGroup -> "email_group"
    NotificationConfigTypeEmail -> "email"

instance FromJSON NotificationConfigType where
  parseJSON = withText "NotificationConfigType" $ \case
    "slack" -> pure NotificationConfigTypeSlack
    "chime" -> pure NotificationConfigTypeChime
    "webhook" -> pure NotificationConfigTypeWebhook
    "microsoft_teams" -> pure NotificationConfigTypeMicrosoftTeams
    "sns" -> pure NotificationConfigTypeSns
    "ses_account" -> pure NotificationConfigTypeSesAccount
    "smtp_account" -> pure NotificationConfigTypeSmtpAccount
    "email_group" -> pure NotificationConfigTypeEmailGroup
    "email" -> pure NotificationConfigTypeEmail
    other -> fail ("Unknown NotificationConfigType: " <> T.unpack other)

-- | The wire string for a 'NotificationConfigType' — the same mapping
-- the 'ToJSON' \/ 'FromJSON' instances use, exposed as a plain 'Text'
-- accessor for callers (e.g. 'notificationListOptionsParams') that
-- need the wire string without going through a 'Data.Aeson.Value'.
notificationConfigTypeText :: NotificationConfigType -> Text
notificationConfigTypeText = \case
  NotificationConfigTypeSlack -> "slack"
  NotificationConfigTypeChime -> "chime"
  NotificationConfigTypeWebhook -> "webhook"
  NotificationConfigTypeMicrosoftTeams -> "microsoft_teams"
  NotificationConfigTypeSns -> "sns"
  NotificationConfigTypeSesAccount -> "ses_account"
  NotificationConfigTypeSmtpAccount -> "smtp_account"
  NotificationConfigTypeEmailGroup -> "email_group"
  NotificationConfigTypeEmail -> "email"

-- | The transport sum type. Each variant corresponds to exactly one
-- 'NotificationConfigType' (see 'transportConfigType') and serializes to
-- a single wire key matching that type. Construct a
-- 'NotificationTransport' first; the surrounding 'NotificationConfig'
-- derives its @config_type@ from the variant.
data NotificationTransport
  = NotificationTransportSlack SlackTransport
  | NotificationTransportChime ChimeTransport
  | NotificationTransportWebhook WebhookTransport
  | NotificationTransportMicrosoftTeams MicrosoftTeamsTransport
  | NotificationTransportSns SnsTransport
  | NotificationTransportSesAccount SesAccountTransport
  | NotificationTransportSmtpAccount SmtpAccountTransport
  | NotificationTransportEmailGroup EmailGroupTransport
  | NotificationTransportEmail EmailTransport
  deriving stock (Eq, Show)

-- | Recover the 'NotificationConfigType' tag from a 'NotificationTransport'.
-- Used by 'NotificationConfig''s 'ToJSON' to emit a @config_type@ field
-- consistent with the chosen variant, and by tests to assert cross-variant
-- invariants.
transportConfigType :: NotificationTransport -> NotificationConfigType
transportConfigType = \case
  NotificationTransportSlack _ -> NotificationConfigTypeSlack
  NotificationTransportChime _ -> NotificationConfigTypeChime
  NotificationTransportWebhook _ -> NotificationConfigTypeWebhook
  NotificationTransportMicrosoftTeams _ -> NotificationConfigTypeMicrosoftTeams
  NotificationTransportSns _ -> NotificationConfigTypeSns
  NotificationTransportSesAccount _ -> NotificationConfigTypeSesAccount
  NotificationTransportSmtpAccount _ -> NotificationConfigTypeSmtpAccount
  NotificationTransportEmailGroup _ -> NotificationConfigTypeEmailGroup
  NotificationTransportEmail _ -> NotificationConfigTypeEmail

-- | Produce the single wire key\/value pair carried by a transport variant.
transportPair :: NotificationTransport -> (Key, Value)
transportPair = \case
  NotificationTransportSlack t -> ("slack", toJSON t)
  NotificationTransportChime t -> ("chime", toJSON t)
  NotificationTransportWebhook t -> ("webhook", toJSON t)
  NotificationTransportMicrosoftTeams t -> ("microsoft_teams", toJSON t)
  NotificationTransportSns t -> ("sns", toJSON t)
  NotificationTransportSesAccount t -> ("ses_account", toJSON t)
  NotificationTransportSmtpAccount t -> ("smtp_account", toJSON t)
  NotificationTransportEmailGroup t -> ("email_group", toJSON t)
  NotificationTransportEmail t -> ("email", toJSON t)

instance ToJSON NotificationTransport where
  toJSON t = object [transportPair t]

instance FromJSON NotificationTransport where
  parseJSON = withObject "NotificationTransport" $ \v -> do
    -- Exactly one transport key may be present; the plugin rejects
    -- multi-transport bodies server-side. We mirror that here by
    -- checking which known keys are present and failing on zero or
    -- multiple. This catches wire bugs (e.g. a body that accidentally
    -- carries both @slack@ and @chime@) at decode time rather than
    -- letting aeson silently pick the first matching variant.
    let known =
          [ ("slack", NotificationTransportSlack <$> v .: "slack"),
            ("chime", NotificationTransportChime <$> v .: "chime"),
            ("webhook", NotificationTransportWebhook <$> v .: "webhook"),
            ("microsoft_teams", NotificationTransportMicrosoftTeams <$> v .: "microsoft_teams"),
            ("sns", NotificationTransportSns <$> v .: "sns"),
            ("ses_account", NotificationTransportSesAccount <$> v .: "ses_account"),
            ("smtp_account", NotificationTransportSmtpAccount <$> v .: "smtp_account"),
            ("email_group", NotificationTransportEmailGroup <$> v .: "email_group"),
            ("email", NotificationTransportEmail <$> v .: "email")
          ]
        present = [parser | (key, parser) <- known, KM.member (K.fromText key) v]
    case present of
      [single] -> single
      [] -> fail "NotificationTransport: no transport key present"
      _ -> fail "NotificationTransport: multiple transport keys present"

-- | Slack incoming-webhook transport. The @url@ field is the
-- @https:\/\/hooks.slack.com\/...@ webhook the plugin POSTs the message
-- payload to.
newtype SlackTransport = SlackTransport
  { slackTransportUrl :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON SlackTransport where
  parseJSON = withObject "SlackTransport" $ \v ->
    SlackTransport <$> v .: "url"

instance ToJSON SlackTransport where
  toJSON SlackTransport {..} =
    object ["url" .= slackTransportUrl]

-- | Amazon Chime incoming-webhook transport.
newtype ChimeTransport = ChimeTransport
  { chimeTransportUrl :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ChimeTransport where
  parseJSON = withObject "ChimeTransport" $ \v ->
    ChimeTransport <$> v .: "url"

instance ToJSON ChimeTransport where
  toJSON ChimeTransport {..} =
    object ["url" .= chimeTransportUrl]

-- | Generic webhook transport (custom HTTP endpoint).
newtype WebhookTransport = WebhookTransport
  { webhookTransportUrl :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON WebhookTransport where
  parseJSON = withObject "WebhookTransport" $ \v ->
    WebhookTransport <$> v .: "url"

instance ToJSON WebhookTransport where
  toJSON WebhookTransport {..} =
    object ["url" .= webhookTransportUrl]

-- | Microsoft Teams incoming-webhook transport.
newtype MicrosoftTeamsTransport = MicrosoftTeamsTransport
  { microsoftTeamsTransportUrl :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON MicrosoftTeamsTransport where
  parseJSON = withObject "MicrosoftTeamsTransport" $ \v ->
    MicrosoftTeamsTransport <$> v .: "url"

instance ToJSON MicrosoftTeamsTransport where
  toJSON MicrosoftTeamsTransport {..} =
    object ["url" .= microsoftTeamsTransportUrl]

-- | Amazon SNS transport. The plugin assumes an IAM role (@role_arn@,
-- optional — the plugin falls back to the cluster's instance role when
-- absent) and publishes to the supplied SNS @topic_arn@.
data SnsTransport = SnsTransport
  { snsTransportTopicArn :: Text,
    snsTransportRoleArn :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SnsTransport where
  parseJSON = withObject "SnsTransport" $ \v -> do
    snsTransportTopicArn <- v .: "topic_arn"
    snsTransportRoleArn <- v .:? "role_arn"
    pure SnsTransport {..}

instance ToJSON SnsTransport where
  toJSON SnsTransport {..} =
    omitNulls
      [ "topic_arn" .= snsTransportTopicArn,
        "role_arn" .= snsTransportRoleArn
      ]

-- | Amazon SES account configuration. Referenced by 'EmailTransport' via
-- its @email_account_id@ field. The plugin assumes the supplied IAM role
-- to send email from @from_address@ in the given AWS region.
data SesAccountTransport = SesAccountTransport
  { sesAccountTransportRegion :: Text,
    sesAccountTransportRoleArn :: Text,
    sesAccountTransportFromAddress :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON SesAccountTransport where
  parseJSON = withObject "SesAccountTransport" $ \v -> do
    sesAccountTransportRegion <- v .: "region"
    sesAccountTransportRoleArn <- v .: "role_arn"
    sesAccountTransportFromAddress <- v .: "from_address"
    pure SesAccountTransport {..}

instance ToJSON SesAccountTransport where
  toJSON SesAccountTransport {..} =
    object
      [ "region" .= sesAccountTransportRegion,
        "role_arn" .= sesAccountTransportRoleArn,
        "from_address" .= sesAccountTransportFromAddress
      ]

-- | The @method@ enum on 'SmtpAccountTransport'. The Notifications
-- plugin documents three values: @none@ (plaintext), @ssl@ (implicit
-- TLS), and @start_tls@ (STARTTLS upgrade).
data SmtpMethod
  = SmtpMethodNone
  | SmtpMethodSsl
  | SmtpMethodStartTls
  deriving stock (Eq, Show)

instance FromJSON SmtpMethod where
  parseJSON = withText "SmtpMethod" $ \case
    "none" -> pure SmtpMethodNone
    "ssl" -> pure SmtpMethodSsl
    "start_tls" -> pure SmtpMethodStartTls
    other -> fail ("unknown SMTP method: " <> T.unpack other)

instance ToJSON SmtpMethod where
  toJSON = \case
    SmtpMethodNone -> "none"
    SmtpMethodSsl -> "ssl"
    SmtpMethodStartTls -> "start_tls"

-- | SMTP account configuration. Referenced by 'EmailTransport' via its
-- @email_account_id@ field.
data SmtpAccountTransport = SmtpAccountTransport
  { smtpAccountTransportHost :: Text,
    smtpAccountTransportPort :: Int,
    smtpAccountTransportMethod :: SmtpMethod,
    smtpAccountTransportFromAddress :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON SmtpAccountTransport where
  parseJSON = withObject "SmtpAccountTransport" $ \v -> do
    smtpAccountTransportHost <- v .: "host"
    smtpAccountTransportPort <- v .: "port"
    smtpAccountTransportMethod <- v .: "method"
    smtpAccountTransportFromAddress <- v .: "from_address"
    pure SmtpAccountTransport {..}

instance ToJSON SmtpAccountTransport where
  toJSON SmtpAccountTransport {..} =
    object
      [ "host" .= smtpAccountTransportHost,
        "port" .= smtpAccountTransportPort,
        "method" .= smtpAccountTransportMethod,
        "from_address" .= smtpAccountTransportFromAddress
      ]

-- | A single email recipient. The plugin serializes this as an object
-- @{"recipient": "..."}@ in both @email.recipient_list@ and
-- @email_group.recipient_list@. The @email.recipient_list@ docs also
-- show a bare-string variant (@"a\@b.com"@); 'FromJSON' accepts both
-- shapes, while 'ToJSON' always emits the object form. As a result a
-- bare-string input round-trips to the object form.
newtype EmailRecipient = EmailRecipient
  { emailRecipientRecipient :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON EmailRecipient where
  parseJSON (String s) = pure (EmailRecipient s)
  parseJSON v =
    withObject "EmailRecipient" (\o -> EmailRecipient <$> o .: "recipient") v

instance ToJSON EmailRecipient where
  toJSON EmailRecipient {..} =
    object ["recipient" .= emailRecipientRecipient]

-- | A reusable email distribution list. Other configs (notably
-- 'EmailTransport') reference an email group by its @config_id@ via the
-- @email_group_id_list@ field.
data EmailGroupTransport = EmailGroupTransport
  { emailGroupTransportRecipientList :: NonEmpty EmailRecipient
  }
  deriving stock (Eq, Show)

instance FromJSON EmailGroupTransport where
  parseJSON = withObject "EmailGroupTransport" $ \v -> do
    recipients <- v .: "recipient_list"
    emailGroupTransportRecipientList <- parseNEJSON recipients
    pure EmailGroupTransport {..}

instance ToJSON EmailGroupTransport where
  toJSON EmailGroupTransport {..} =
    object
      [ "recipient_list" .= emailGroupTransportRecipientList
      ]

-- | An email channel bound to a 'SmtpAccountTransport' or
-- 'SesAccountTransport' config (referenced by @email_account_id@) with
-- its own recipient list and an optional set of 'EmailGroupTransport'
-- references via @email_group_id_list@. Note: because the surrounding
-- 'ToJSON' uses 'omitNulls', @'Just' []@ and @'Nothing'@ are
-- indistinguishable on the wire (both produce an absent
-- @email_group_id_list@ field) — the server treats both as "no email
-- groups referenced". Use 'Nothing' for the absent case.
data EmailTransport = EmailTransport
  { emailTransportEmailAccountId :: Text,
    emailTransportRecipientList :: NonEmpty EmailRecipient,
    emailTransportEmailGroupIdList :: Maybe [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON EmailTransport where
  parseJSON = withObject "EmailTransport" $ \v -> do
    emailTransportEmailAccountId <- v .: "email_account_id"
    recipients <- v .: "recipient_list"
    emailTransportRecipientList <- parseNEJSON recipients
    emailTransportEmailGroupIdList <- v .:? "email_group_id_list"
    pure EmailTransport {..}

instance ToJSON EmailTransport where
  toJSON EmailTransport {..} =
    omitNulls
      [ "email_account_id" .= emailTransportEmailAccountId,
        "recipient_list" .= emailTransportRecipientList,
        "email_group_id_list" .= emailTransportEmailGroupIdList
      ]

-- | The @config@ object embedded in a 'CreateNotificationConfigRequest'
-- and returned inside a config record. The @config_type@ field is
-- /derived/ from 'notificationConfigTransport' via 'transportConfigType'
-- at encode time, so the constructor does not expose a separate
-- @config_type@ field that could disagree with the transport variant.
--
-- The @is_enabled@ field defaults to @true@ server-side when omitted;
-- modelled as 'Maybe' so @Nothing@ produces the default and @Just False@
-- explicitly disables the channel.
data NotificationConfig = NotificationConfig
  { notificationConfigName :: Text,
    notificationConfigDescription :: Maybe Text,
    notificationConfigIsEnabled :: Maybe Bool,
    notificationConfigTransport :: NotificationTransport
  }
  deriving stock (Eq, Show)

instance FromJSON NotificationConfig where
  parseJSON = withObject "NotificationConfig" $ \v -> do
    notificationConfigName <- v .: "name"
    notificationConfigDescription <- v .:? "description"
    notificationConfigIsEnabled <- v .:? "is_enabled"
    -- Parse config_type for cross-check, then look up the matching
    -- transport key. A body whose config_type disagrees with the
    -- embedded transport key parse-fails.
    configType <- v .: "config_type"
    notificationConfigTransport <- case configType of
      NotificationConfigTypeSlack -> NotificationTransportSlack <$> v .: "slack"
      NotificationConfigTypeChime -> NotificationTransportChime <$> v .: "chime"
      NotificationConfigTypeWebhook -> NotificationTransportWebhook <$> v .: "webhook"
      NotificationConfigTypeMicrosoftTeams ->
        NotificationTransportMicrosoftTeams <$> v .: "microsoft_teams"
      NotificationConfigTypeSns -> NotificationTransportSns <$> v .: "sns"
      NotificationConfigTypeSesAccount ->
        NotificationTransportSesAccount <$> v .: "ses_account"
      NotificationConfigTypeSmtpAccount ->
        NotificationTransportSmtpAccount <$> v .: "smtp_account"
      NotificationConfigTypeEmailGroup ->
        NotificationTransportEmailGroup <$> v .: "email_group"
      NotificationConfigTypeEmail ->
        NotificationTransportEmail <$> v .: "email"
    pure NotificationConfig {..}

instance ToJSON NotificationConfig where
  toJSON NotificationConfig {..} =
    omitNulls
      [ "name" .= notificationConfigName,
        "description" .= notificationConfigDescription,
        "is_enabled" .= notificationConfigIsEnabled,
        "config_type" .= transportConfigType notificationConfigTransport,
        transportPair notificationConfigTransport
      ]

-- | Request body for @POST /_plugins/_notifications/configs@. The
-- optional @config_id@ lets the caller supply a stable identifier; when
-- omitted, OpenSearch generates one (and echoes it back in
-- 'CreateNotificationConfigResponse'). Supplying a @config_id@ that
-- already exists results in HTTP 409 Conflict, surfacing as an
-- 'EsError' under 'StatusDependant'.
--
-- Note: the plugin docs inconsistently show the top-level identifier as
-- both @config_id@ (in the field table and most examples) and @id@ (in
-- one example). We serialize and parse only @config_id@; an @id@ field
-- is silently ignored on decode rather than actively rejected (aeson's
-- default), so callers who send @id@ instead of @config_id@ will see
-- the server generate one regardless.
data CreateNotificationConfigRequest = CreateNotificationConfigRequest
  { createNotificationConfigRequestId :: Maybe Text,
    createNotificationConfigRequestConfig :: NotificationConfig
  }
  deriving stock (Eq, Show)

instance FromJSON CreateNotificationConfigRequest where
  parseJSON = withObject "CreateNotificationConfigRequest" $ \v -> do
    createNotificationConfigRequestId <- v .:? "config_id"
    createNotificationConfigRequestConfig <- v .: "config"
    pure CreateNotificationConfigRequest {..}

instance ToJSON CreateNotificationConfigRequest where
  toJSON CreateNotificationConfigRequest {..} =
    omitNulls
      [ "config_id" .= createNotificationConfigRequestId,
        "config" .= createNotificationConfigRequestConfig
      ]

-- | Response of @POST /_plugins/_notifications/configs@. Echoes the
-- resulting @config_id@ — either the caller-supplied value or the
-- server-generated one. The sibling PUT update endpoint
-- ('updateNotificationConfig') returns the same shape.
newtype CreateNotificationConfigResponse = CreateNotificationConfigResponse
  { createNotificationConfigResponseConfigId :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON CreateNotificationConfigResponse where
  parseJSON = withObject "CreateNotificationConfigResponse" $ \v ->
    CreateNotificationConfigResponse <$> v .: "config_id"

instance ToJSON CreateNotificationConfigResponse where
  toJSON CreateNotificationConfigResponse {..} =
    object ["config_id" .= createNotificationConfigResponseConfigId]

-- | Request body for @PUT /_plugins/_notifications/configs/{config_id}@
-- (the update endpoint). Unlike 'CreateNotificationConfigRequest', the
-- update body carries no top-level @config_id@: the identity is the
-- @config_id@ path segment of the PUT URL, and the body is just the
-- wrapped 'NotificationConfig' under the @config@ key. Wiring this as
-- its own type (rather than reusing 'CreateNotificationConfigRequest'
-- with @Nothing@) prevents a caller from accidentally round-tripping
-- a create body through the update endpoint (or vice versa).
newtype UpdateNotificationConfigRequest = UpdateNotificationConfigRequest
  { updateNotificationConfigRequestConfig :: NotificationConfig
  }
  deriving stock (Eq, Show)

instance FromJSON UpdateNotificationConfigRequest where
  parseJSON = withObject "UpdateNotificationConfigRequest" $ \v ->
    UpdateNotificationConfigRequest <$> v .: "config"

instance ToJSON UpdateNotificationConfigRequest where
  toJSON UpdateNotificationConfigRequest {..} =
    object
      [ "config" .= updateNotificationConfigRequestConfig
      ]

-- | Response of @DELETE /_plugins/_notifications/configs/{config_id}@
-- (and of the sibling batch variant
-- @DELETE /_plugins/_notifications/configs/?config_id_list=id1,id2,...@
-- exposed by 'deleteNotificationConfigs'). The plugin returns a map
-- from each requested @config_id@ to its per-id deletion status. The
-- documented success value is @"OK"@; the batch variant can carry
-- per-id failures, so the status values are typed as 'Text' rather
-- than a closed enum — see the module docs for the precedent on not
-- prematurely closing under-documented enums.
newtype DeleteNotificationConfigResponse = DeleteNotificationConfigResponse
  { deleteResponseList :: Map Text Text
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteNotificationConfigResponse where
  parseJSON = withObject "DeleteNotificationConfigResponse" $ \v ->
    DeleteNotificationConfigResponse <$> v .: "delete_response_list"

instance ToJSON DeleteNotificationConfigResponse where
  toJSON DeleteNotificationConfigResponse {..} =
    object ["delete_response_list" .= deleteResponseList]

-- | Look up the deletion status of a specific @config_id@ within a
-- 'DeleteNotificationConfigResponse'. Returns 'Nothing' if the id was
-- not part of the request (e.g. a mismatched id argument).
deleteResponseStatus ::
  Text -> DeleteNotificationConfigResponse -> Maybe Text
deleteResponseStatus configId DeleteNotificationConfigResponse {..} =
  Map.lookup configId deleteResponseList

-- | True iff every per-id status in the response is @"OK"@ (the
-- documented success value). Convenience for the single-id case, where
-- it reduces to "did this delete succeed?", and for the multi-id
-- @config_id_list@ variant ('deleteNotificationConfigs'), where it
-- summarises the whole batch.
deleteResponseAllOK :: DeleteNotificationConfigResponse -> Bool
deleteResponseAllOK DeleteNotificationConfigResponse {..} =
  all (== "OK") deleteResponseList

-- =========================================================================
-- List responses: GET /_plugins/_notifications/configs
-- =========================================================================

-- | A single entry in the @config_list@ returned by
-- @GET /_plugins/_notifications/configs@. Wraps a 'NotificationConfig'
-- with its server-assigned identity and the bookkeeping timestamps the
-- plugin maintains. The @config_id@ is the handle passed to
-- 'deleteNotificationConfig' and to the per-id GET.
data NotificationConfigEntry = NotificationConfigEntry
  { notificationConfigEntryConfigId :: Text,
    notificationConfigEntryCreatedTimeMs :: Integer,
    notificationConfigEntryLastUpdatedTimeMs :: Integer,
    notificationConfigEntryConfig :: NotificationConfig
  }
  deriving stock (Eq, Show)

instance FromJSON NotificationConfigEntry where
  parseJSON = withObject "NotificationConfigEntry" $ \v -> do
    notificationConfigEntryConfigId <- v .: "config_id"
    notificationConfigEntryCreatedTimeMs <- v .: "created_time_ms"
    notificationConfigEntryLastUpdatedTimeMs <- v .: "last_updated_time_ms"
    notificationConfigEntryConfig <- v .: "config"
    pure NotificationConfigEntry {..}

instance ToJSON NotificationConfigEntry where
  toJSON NotificationConfigEntry {..} =
    object
      [ "config_id" .= notificationConfigEntryConfigId,
        "created_time_ms" .= notificationConfigEntryCreatedTimeMs,
        "last_updated_time_ms" .= notificationConfigEntryLastUpdatedTimeMs,
        "config" .= notificationConfigEntryConfig
      ]

-- | The @total_hit_relation@ discriminator on the list-response
-- envelopes. @"eq"@ means @total_hits@ is exact; @"gte"@ means it is a
-- lower bound (e.g. when @max_items@ truncated the result). Unknown
-- values round-trip via 'NotificationTotalRelationOther' for forward
-- compatibility.
data NotificationTotalRelation
  = NotificationTotalRelationEq
  | NotificationTotalRelationGte
  | NotificationTotalRelationOther Text
  deriving stock (Eq, Show)

instance FromJSON NotificationTotalRelation where
  parseJSON = withText "NotificationTotalRelation" $ \t ->
    pure $ case t of
      "eq" -> NotificationTotalRelationEq
      "gte" -> NotificationTotalRelationGte
      other -> NotificationTotalRelationOther other

instance ToJSON NotificationTotalRelation where
  toJSON = \case
    NotificationTotalRelationEq -> "eq"
    NotificationTotalRelationGte -> "gte"
    NotificationTotalRelationOther t -> toJSON t

-- | Envelope returned by @GET /_plugins/_notifications/configs@. The
-- paging fields (@start_index@, @total_hits@, @total_hit_relation@) are
-- decoded for completeness but discarded by the public
-- 'getNotificationConfigs' wrapper, which returns only the
-- @config_list@.
data GetNotificationConfigsResponse = GetNotificationConfigsResponse
  { getNotificationConfigsResponseStartIndex :: Integer,
    getNotificationConfigsResponseTotalHits :: Integer,
    getNotificationConfigsResponseTotalHitRelation :: NotificationTotalRelation,
    getNotificationConfigsResponseConfigList :: [NotificationConfigEntry]
  }
  deriving stock (Eq, Show)

instance FromJSON GetNotificationConfigsResponse where
  parseJSON = withObject "GetNotificationConfigsResponse" $ \v -> do
    getNotificationConfigsResponseStartIndex <- v .: "start_index"
    getNotificationConfigsResponseTotalHits <- v .: "total_hits"
    getNotificationConfigsResponseTotalHitRelation <- v .: "total_hit_relation"
    getNotificationConfigsResponseConfigList <- v .: "config_list"
    pure GetNotificationConfigsResponse {..}

instance ToJSON GetNotificationConfigsResponse where
  toJSON GetNotificationConfigsResponse {..} =
    object
      [ "start_index" .= getNotificationConfigsResponseStartIndex,
        "total_hits" .= getNotificationConfigsResponseTotalHits,
        "total_hit_relation" .= getNotificationConfigsResponseTotalHitRelation,
        "config_list" .= getNotificationConfigsResponseConfigList
      ]

-- =========================================================================
-- List query options (shared by GET configs and GET channels)
-- =========================================================================

-- | Sort direction for the GET @configs@ \/ @channels@ endpoints. The
-- plugin docs only document @"asc"@ and @"desc"@.
data NotificationSortOrder
  = NotificationSortOrderAsc
  | NotificationSortOrderDesc
  deriving stock (Eq, Show)

-- | The wire string for a 'NotificationSortOrder'.
notificationSortOrderText :: NotificationSortOrder -> Text
notificationSortOrderText = \case
  NotificationSortOrderAsc -> "asc"
  NotificationSortOrderDesc -> "desc"

-- | Query-string parameters accepted by both
-- @GET /_plugins/_notifications/configs@ and
-- @GET /_plugins/_notifications/channels@. Every field is optional;
-- 'defaultNotificationListOptions' produces an empty parameter list,
-- reproducing the plain no-arg GET. Per-transport filter fields
-- (e.g. @slack.url@, @email.recipient_list@) are deliberately omitted
-- — they are advanced and rarely used; callers who need them can issue
-- the request via the lower-level builder with a hand-rolled query
-- list.
data NotificationListOptions = NotificationListOptions
  { notificationListOptionsFromIndex :: Maybe Natural,
    notificationListOptionsMaxItems :: Maybe Natural,
    notificationListOptionsSortOrder :: Maybe NotificationSortOrder,
    notificationListOptionsSortField :: Maybe Text,
    notificationListOptionsConfigType :: Maybe NotificationConfigType,
    notificationListOptionsConfigId :: Maybe Text,
    notificationListOptionsConfigIdList :: Maybe [Text],
    notificationListOptionsIsEnabled :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the
-- plain @GET /_plugins/_notifications/configs@ (or @channels@) when
-- passed to 'getNotificationConfigsWith' \/ 'getNotificationChannelsWith'.
defaultNotificationListOptions :: NotificationListOptions
defaultNotificationListOptions =
  NotificationListOptions
    { notificationListOptionsFromIndex = Nothing,
      notificationListOptionsMaxItems = Nothing,
      notificationListOptionsSortOrder = Nothing,
      notificationListOptionsSortField = Nothing,
      notificationListOptionsConfigType = Nothing,
      notificationListOptionsConfigId = Nothing,
      notificationListOptionsConfigIdList = Nothing,
      notificationListOptionsIsEnabled = Nothing
    }

-- | Render a 'NotificationListOptions' to the query-string pairs
-- accepted by the GET endpoints. Fields set to 'Nothing' are omitted
-- (not rendered with an empty value); @config_id_list@ is rendered as
-- a comma-separated list per the plugin docs.
notificationListOptionsParams :: NotificationListOptions -> [(Text, Maybe Text)]
notificationListOptionsParams NotificationListOptions {..} =
  catMaybes
    [ (("from_index",) . Just . tshow) <$> notificationListOptionsFromIndex,
      (("max_items",) . Just . tshow) <$> notificationListOptionsMaxItems,
      (("sort_order",) . Just . notificationSortOrderText) <$> notificationListOptionsSortOrder,
      (("sort_field",) . Just) <$> notificationListOptionsSortField,
      (("config_type",) . Just . notificationConfigTypeText) <$> notificationListOptionsConfigType,
      (("config_id",) . Just) <$> notificationListOptionsConfigId,
      (("config_id_list",) . Just . T.intercalate ",") <$> notificationListOptionsConfigIdList,
      (("is_enabled",) . Just . \case True -> "true"; False -> "false") <$> notificationListOptionsIsEnabled
    ]

-- =========================================================================
-- List responses: GET /_plugins/_notifications/channels
-- =========================================================================

-- | A single entry in the @channel_list@ returned by
-- @GET /_plugins/_notifications/channels@. The channels endpoint is the
-- \"runtime\" view of the configured destinations: it carries the
-- identifying metadata (@config_id@, @name@, @description@,
-- @config_type@, @is_enabled@) but omits the transport-specific details
-- (no @slack.url@, no @email.recipient_list@) that the full
-- 'NotificationConfig' exposes. Use 'getNotificationConfigs' when you
-- need the transport details; use 'getNotificationChannels' for a
-- lightweight listing.
data Channel = Channel
  { channelConfigId :: Text,
    channelName :: Text,
    channelDescription :: Maybe Text,
    channelConfigType :: NotificationConfigType,
    channelIsEnabled :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON Channel where
  parseJSON = withObject "Channel" $ \v -> do
    channelConfigId <- v .: "config_id"
    channelName <- v .: "name"
    channelDescription <- v .:? "description"
    channelConfigType <- v .: "config_type"
    channelIsEnabled <- v .: "is_enabled"
    pure Channel {..}

instance ToJSON Channel where
  toJSON Channel {..} =
    omitNulls
      [ "config_id" .= channelConfigId,
        "name" .= channelName,
        "description" .= channelDescription,
        "config_type" .= channelConfigType,
        "is_enabled" .= channelIsEnabled
      ]

-- | Envelope returned by @GET /_plugins/_notifications/channels@.
-- Structurally identical to 'GetNotificationConfigsResponse' except for
-- the @channel_list@ field. As with the configs envelope, the paging
-- fields are decoded for completeness but discarded by the public
-- 'getNotificationChannels' wrapper.
data GetNotificationChannelsResponse = GetNotificationChannelsResponse
  { getNotificationChannelsResponseStartIndex :: Integer,
    getNotificationChannelsResponseTotalHits :: Integer,
    getNotificationChannelsResponseTotalHitRelation :: NotificationTotalRelation,
    getNotificationChannelsResponseChannelList :: [Channel]
  }
  deriving stock (Eq, Show)

instance FromJSON GetNotificationChannelsResponse where
  parseJSON = withObject "GetNotificationChannelsResponse" $ \v -> do
    getNotificationChannelsResponseStartIndex <- v .: "start_index"
    getNotificationChannelsResponseTotalHits <- v .: "total_hits"
    getNotificationChannelsResponseTotalHitRelation <- v .: "total_hit_relation"
    getNotificationChannelsResponseChannelList <- v .: "channel_list"
    pure GetNotificationChannelsResponse {..}

instance ToJSON GetNotificationChannelsResponse where
  toJSON GetNotificationChannelsResponse {..} =
    object
      [ "start_index" .= getNotificationChannelsResponseStartIndex,
        "total_hits" .= getNotificationChannelsResponseTotalHits,
        "total_hit_relation" .= getNotificationChannelsResponseTotalHitRelation,
        "channel_list" .= getNotificationChannelsResponseChannelList
      ]

-- =========================================================================
-- Features response: GET /_plugins/_notifications/features
-- =========================================================================

-- | Response of @GET /_plugins/_notifications/features@
-- ('getNotificationFeatures'). The @allowed_config_type_list@ field is
-- the set of @config_type@ tags this cluster's Notifications plugin
-- knows how to persist (a subset of 'NotificationConfigType'; the
-- docs example for OS 2.18 lists eight of the nine variants —
-- @microsoft_teams@ is omitted from the example, but the plugin
-- accepts it on real clusters, so the list is typed as
-- @['NotificationConfigType']@ and any unknown tag parse-fails per
-- the 'NotificationConfigType' decoder's fail-loud policy).
--
-- The @plugin_features@ map is a free-form string→string feature
-- flag set (the only documented entry is @tooltip_support@); typed
-- as 'Map' 'Text' 'Text' so a future plugin release adding a new
-- feature flag does not require a library release.
data NotificationFeaturesResponse = NotificationFeaturesResponse
  { notificationFeaturesResponseAllowedConfigTypeList :: [NotificationConfigType],
    notificationFeaturesResponsePluginFeatures :: Map Text Text
  }
  deriving stock (Eq, Show)

instance FromJSON NotificationFeaturesResponse where
  parseJSON = withObject "NotificationFeaturesResponse" $ \v -> do
    notificationFeaturesResponseAllowedConfigTypeList <- v .: "allowed_config_type_list"
    notificationFeaturesResponsePluginFeatures <- v .:? "plugin_features" .!= Map.empty
    pure NotificationFeaturesResponse {..}

instance ToJSON NotificationFeaturesResponse where
  toJSON NotificationFeaturesResponse {..} =
    object
      [ "allowed_config_type_list" .= notificationFeaturesResponseAllowedConfigTypeList,
        "plugin_features" .= notificationFeaturesResponsePluginFeatures
      ]

-- =========================================================================
-- Send test notification response: GET /_plugins/_notifications/feature/test/{config_id}
-- =========================================================================

-- | Response of @GET /_plugins/_notifications/feature/test/{config_id}@
-- ('sendTestNotification'). The plugin constructs an 'EventSource'
-- describing the probe it attempted, then a per-config
-- 'TestNotificationStatus' entry for each channel it tried to deliver
-- to (one entry for the requested @config_id@ in the common case).
--
-- The @status_list@.@delivery_status@.@status_text@ field is the raw
-- upstream response body the transport returned (e.g. the HTML body
-- for a webhook), so it is typed as 'Text' rather than a closed enum.
data TestNotificationResponse = TestNotificationResponse
  { testNotificationResponseEventSource :: TestNotificationEventSource,
    testNotificationResponseStatusList :: [TestNotificationStatus]
  }
  deriving stock (Eq, Show)

instance FromJSON TestNotificationResponse where
  parseJSON = withObject "TestNotificationResponse" $ \v -> do
    testNotificationResponseEventSource <- v .: "event_source"
    testNotificationResponseStatusList <- v .: "status_list"
    pure TestNotificationResponse {..}

instance ToJSON TestNotificationResponse where
  toJSON TestNotificationResponse {..} =
    object
      [ "event_source" .= testNotificationResponseEventSource,
        "status_list" .= testNotificationResponseStatusList
      ]

-- | The @event_source@ object embedded in a 'TestNotificationResponse'.
-- The plugin materialises a synthetic notification with these fields
-- to drive the probe: @title@ and @reference_id@ are derived from the
-- target @config_id@, @severity@ is the documented severity tag
-- (@\"info\"@ in the docs example; the plugin also emits @\"warning\"@
-- and @\"critical\"@, which are not fully enumerated, so the field is
-- typed as 'Text'), and @tags@ is the (possibly empty) set of
-- free-form string labels attached to the probe.
data TestNotificationEventSource = TestNotificationEventSource
  { testNotificationEventSourceTitle :: Text,
    testNotificationEventSourceReferenceId :: Text,
    testNotificationEventSourceSeverity :: Text,
    testNotificationEventSourceTags :: [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON TestNotificationEventSource where
  parseJSON = withObject "TestNotificationEventSource" $ \v -> do
    testNotificationEventSourceTitle <- v .: "title"
    testNotificationEventSourceReferenceId <- v .: "reference_id"
    testNotificationEventSourceSeverity <- v .: "severity"
    testNotificationEventSourceTags <- v .:? "tags" .!= []
    pure TestNotificationEventSource {..}

instance ToJSON TestNotificationEventSource where
  toJSON TestNotificationEventSource {..} =
    omitNulls
      [ "title" .= testNotificationEventSourceTitle,
        "reference_id" .= testNotificationEventSourceReferenceId,
        "severity" .= testNotificationEventSourceSeverity,
        "tags" .= testNotificationEventSourceTags
      ]

-- | A single per-config delivery result inside a
-- 'TestNotificationResponse'. The @config_type@ reuses
-- 'NotificationConfigType' so the closed-enum invariant is preserved;
-- an unknown @config_type@ parse-fails per the fail-loud policy
-- documented for 'NotificationConfigType'.
--
-- The @email_recipient_status@ field is opaque
-- (@['Data.Aeson.Value']@): the docs only show it as the empty list,
-- and the Notifications plugin source does not document the
-- per-recipient status object shape on this API page, so we preserve
-- caller access to the raw JSON rather than commit to a structure we
-- would have to guess. File a feature request if you need a typed
-- projection.
data TestNotificationStatus = TestNotificationStatus
  { testNotificationStatusConfigId :: Text,
    testNotificationStatusConfigType :: NotificationConfigType,
    testNotificationStatusConfigName :: Text,
    testNotificationStatusEmailRecipientStatus :: [Value],
    testNotificationStatusDeliveryStatus :: TestNotificationDeliveryStatus
  }
  deriving stock (Eq, Show)

instance FromJSON TestNotificationStatus where
  parseJSON = withObject "TestNotificationStatus" $ \v -> do
    testNotificationStatusConfigId <- v .: "config_id"
    testNotificationStatusConfigType <- v .: "config_type"
    testNotificationStatusConfigName <- v .: "config_name"
    testNotificationStatusEmailRecipientStatus <- v .:? "email_recipient_status" .!= []
    testNotificationStatusDeliveryStatus <- v .: "delivery_status"
    pure TestNotificationStatus {..}

instance ToJSON TestNotificationStatus where
  toJSON TestNotificationStatus {..} =
    omitNulls
      [ "config_id" .= testNotificationStatusConfigId,
        "config_type" .= testNotificationStatusConfigType,
        "config_name" .= testNotificationStatusConfigName,
        "email_recipient_status" .= testNotificationStatusEmailRecipientStatus,
        "delivery_status" .= testNotificationStatusDeliveryStatus
      ]

-- | The @delivery_status@ object inside a 'TestNotificationStatus'.
-- @status_code@ is the HTTP-style code the upstream transport returned
-- (@\"200\"@ on success — typed as 'Text' because the plugin emits it
-- as a string, not a number) and @status_text@ is the raw upstream
-- response body (free-form: HTML for webhooks, a JSON blob for SNS,
-- an SMTP reply for email, ...).
data TestNotificationDeliveryStatus = TestNotificationDeliveryStatus
  { testNotificationDeliveryStatusCode :: Text,
    testNotificationDeliveryStatusText :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON TestNotificationDeliveryStatus where
  parseJSON = withObject "TestNotificationDeliveryStatus" $ \v -> do
    testNotificationDeliveryStatusCode <- v .: "status_code"
    testNotificationDeliveryStatusText <- v .: "status_text"
    pure TestNotificationDeliveryStatus {..}

instance ToJSON TestNotificationDeliveryStatus where
  toJSON TestNotificationDeliveryStatus {..} =
    object
      [ "status_code" .= testNotificationDeliveryStatusCode,
        "status_text" .= testNotificationDeliveryStatusText
      ]
