{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.NotificationsSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Monad.Catch (bracket_)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.List as L
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Database.Bloodhound.OpenSearch2.Client as OS2Client
import qualified Database.Bloodhound.OpenSearch2.Requests as OS2Requests
import qualified Database.Bloodhound.OpenSearch2.Types as OS2Types
import qualified Database.Bloodhound.OpenSearch3.Client as OS3Client
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import Database.Bloodhound.OpenSearch3.Types
import TestsUtils.Common
import TestsUtils.Import
import Prelude

-- ---------------------------------------------------------------------------
-- Sample bodies, drawn verbatim from the OS Notifications plugin docs
-- (<https://docs.opensearch.org/latest/observing-your-data/notifications/api/>).
-- ---------------------------------------------------------------------------

-- | The canonical POST body for a Slack channel — exactly the shape
-- documented under "Create notification configuration".
sampleSlackConfigJson :: LBS.ByteString
sampleSlackConfigJson =
  "{\
  \  \"name\": \"Sample Slack Channel\",\
  \  \"description\": \"This is a Slack channel\",\
  \  \"config_type\": \"slack\",\
  \  \"is_enabled\": true,\
  \  \"slack\": {\"url\": \"https://hooks.slack.com/services/T00000000/B00000000/XXXXXXXXXXXXXXXXXXXXXXXX\"}\
  \}"

-- | An SNS config with the optional @role_arn@ omitted — exercises the
-- 'Maybe' field on 'SnsTransport'.
sampleSnsConfigNoRoleJson :: LBS.ByteString
sampleSnsConfigNoRoleJson =
  "{\
  \  \"name\": \"SNS no role\",\
  \  \"config_type\": \"sns\",\
  \  \"sns\": {\"topic_arn\": \"arn:aws:sns:us-east-1:123:topic\"}\
  \}"

-- | The POST request body wrapping a Slack config with a caller-supplied
-- @config_id@.
sampleCreateRequestJson :: LBS.ByteString
sampleCreateRequestJson =
  "{\
  \  \"config_id\": \"sample-id\",\
  \  \"config\": {\
  \    \"name\": \"Sample Slack Channel\",\
  \    \"description\": \"This is a Slack channel\",\
  \    \"config_type\": \"slack\",\
  \    \"is_enabled\": true,\
  \    \"slack\": {\"url\": \"https://sample-slack-webhook\"}\
  \  }\
  \}"

-- | The create response body — a single-field object echoing @config_id@.
sampleCreateResponseJson :: LBS.ByteString
sampleCreateResponseJson = "{\"config_id\":\"abc-123\"}"

spec :: Spec
spec = describe "Notifications plugin" $ do
  -- =======================================================================
  -- NotificationConfigType
  -- =======================================================================
  describe "NotificationConfigType JSON" $ do
    let cases =
          [ (NotificationConfigTypeSlack, "slack"),
            (NotificationConfigTypeChime, "chime"),
            (NotificationConfigTypeWebhook, "webhook"),
            (NotificationConfigTypeMicrosoftTeams, "microsoft_teams"),
            (NotificationConfigTypeSns, "sns"),
            (NotificationConfigTypeSesAccount, "ses_account"),
            (NotificationConfigTypeSmtpAccount, "smtp_account"),
            (NotificationConfigTypeEmailGroup, "email_group"),
            (NotificationConfigTypeEmail, "email")
          ]
    forM_ cases $ \(t, wire) -> do
      it ("encodes " <> show wire <> " to the documented wire string") $ do
        encode t `shouldBe` "\"" <> LBS.fromStrict wire <> "\""
      it ("decodes the documented wire string " <> show wire) $ do
        decode ("\"" <> LBS.fromStrict wire <> "\"" :: LBS.ByteString)
          `shouldBe` Just t

    it "rejects an unknown config_type" $ do
      decode "\"slack_v2\"" `shouldBe` (Nothing :: Maybe NotificationConfigType)

    it "rejects a non-string config_type" $ do
      decode "42" `shouldBe` (Nothing :: Maybe NotificationConfigType)

    it "round-trips through ToJSON/FromJSON" $
      property $ \(t :: NotificationConfigType) ->
        (decode . encode) t === Just t

  -- =======================================================================
  -- SlackTransport / ChimeTransport / WebhookTransport / MicrosoftTeams
  -- =======================================================================
  describe "SlackTransport JSON" $ do
    it "round-trips a url" $ do
      let t = SlackTransport "https://hooks.slack.com/abc"
      (decode . encode) t `shouldBe` Just t

    it "encodes to a single-field url object" $
      encode (SlackTransport "https://x")
        `shouldBe` "{\"url\":\"https://x\"}"

    it "requires the url field" $
      decode "{}" `shouldBe` (Nothing :: Maybe SlackTransport)

  describe "ChimeTransport JSON" $ do
    it "round-trips a url" $ do
      let t = ChimeTransport "https://chime.webhook"
      (decode . encode) t `shouldBe` Just t
    it "encodes to a single-field url object" $
      encode (ChimeTransport "https://y")
        `shouldBe` "{\"url\":\"https://y\"}"

  describe "WebhookTransport JSON" $ do
    it "round-trips a url" $ do
      let t = WebhookTransport "https://custom.example/hook"
      (decode . encode) t `shouldBe` Just t

  describe "MicrosoftTeamsTransport JSON" $ do
    it "round-trips a url" $ do
      let t = MicrosoftTeamsTransport "https://teams.webhook"
      (decode . encode) t `shouldBe` Just t
    it "encodes under the microsoft_teams wire key when wrapped" $ do
      let wrapped = NotificationTransportMicrosoftTeams (MicrosoftTeamsTransport "https://teams.webhook")
      encode wrapped `shouldBe` "{\"microsoft_teams\":{\"url\":\"https://teams.webhook\"}}"

  -- =======================================================================
  -- SnsTransport (exercises Maybe field)
  -- =======================================================================
  describe "SnsTransport JSON" $ do
    it "round-trips with role_arn populated" $ do
      let t = SnsTransport "arn:aws:sns:..." (Just "arn:aws:iam::role")
      (decode . encode) t `shouldBe` Just t

    it "round-trips with role_arn omitted" $ do
      let t = SnsTransport "arn:aws:sns:..." Nothing
      (decode . encode) t `shouldBe` Just t

    it "omits role_arn when Nothing (wire shape)" $
      encode (SnsTransport "arn:aws:sns:..." Nothing)
        `shouldBe` "{\"topic_arn\":\"arn:aws:sns:...\"}"

    it "requires topic_arn" $
      decode "{\"role_arn\":\"x\"}" `shouldBe` (Nothing :: Maybe SnsTransport)

  -- =======================================================================
  -- SesAccountTransport / SmtpAccountTransport
  -- =======================================================================
  describe "SesAccountTransport JSON" $ do
    it "round-trips the documented shape" $ do
      let t =
            SesAccountTransport
              { sesAccountTransportRegion = "us-east-1",
                sesAccountTransportRoleArn = "arn:aws:iam::012345678912:role/x",
                sesAccountTransportFromAddress = "test@email.com"
              }
      (decode . encode) t `shouldBe` Just t
    it "requires region, role_arn, from_address" $
      decode "{\"region\":\"us-east-1\"}" `shouldBe` (Nothing :: Maybe SesAccountTransport)

  describe "SmtpAccountTransport JSON" $ do
    it "round-trips the documented shape" $ do
      let t =
            SmtpAccountTransport
              { smtpAccountTransportHost = "smtp.example.com",
                smtpAccountTransportPort = 587,
                smtpAccountTransportMethod = "start_tls",
                smtpAccountTransportFromAddress = "test@email.com"
              }
      (decode . encode) t `shouldBe` Just t

  -- =======================================================================
  -- EmailRecipient / EmailGroupTransport / EmailTransport
  -- =======================================================================
  describe "EmailRecipient JSON" $ do
    it "round-trips an object {recipient: ...}" $ do
      let r = EmailRecipient "alice@example.com"
      (decode . encode) r `shouldBe` Just r
    it "encodes to {\"recipient\":\"...\"}" $
      encode (EmailRecipient "x@y.com") `shouldBe` "{\"recipient\":\"x@y.com\"}"
    it "deliberately rejects a bare-string variant (docs inconsistency)" $
      decode "\"alice@example.com\"" `shouldBe` (Nothing :: Maybe EmailRecipient)

  describe "EmailGroupTransport JSON" $ do
    it "round-trips a non-empty recipient list" $ do
      let t =
            EmailGroupTransport
              { emailGroupTransportRecipientList =
                  EmailRecipient "a@b.com" :| [EmailRecipient "c@d.com"]
              }
      (decode . encode) t `shouldBe` Just t
    it "requires a non-empty recipient_list" $
      decode "{\"recipient_list\":[]}" `shouldBe` (Nothing :: Maybe EmailGroupTransport)

  describe "EmailTransport JSON" $ do
    it "round-trips with email_group_id_list populated" $ do
      let t =
            EmailTransport
              { emailTransportEmailAccountId = "smtp-1",
                emailTransportRecipientList = EmailRecipient "x@y.com" :| [],
                emailTransportEmailGroupIdList = Just ["g1", "g2"]
              }
      (decode . encode) t `shouldBe` Just t
    it "round-trips with email_group_id_list omitted" $ do
      let t =
            EmailTransport
              { emailTransportEmailAccountId = "smtp-1",
                emailTransportRecipientList = EmailRecipient "x@y.com" :| [],
                emailTransportEmailGroupIdList = Nothing
              }
      (decode . encode) t `shouldBe` Just t
    it "omits email_group_id_list when Nothing (wire shape)" $ do
      let bs =
            LBS.toStrict . encode $
              EmailTransport
                { emailTransportEmailAccountId = "smtp-1",
                  emailTransportRecipientList = EmailRecipient "x@y.com" :| [],
                  emailTransportEmailGroupIdList = Nothing
                }
      bs `shouldSatisfy` BS.isInfixOf "\"email_account_id\""
      -- Assert absence: a buggy encoder that emitted `email_group_id_list`
      -- for `Nothing` would silently pass without this negative check.
      bs `shouldSatisfy` not . BS.isInfixOf "email_group_id_list"

  -- =======================================================================
  -- NotificationTransport sum
  -- =======================================================================
  describe "NotificationTransport JSON" $ do
    it "encodes Slack variant under the slack wire key" $ do
      let t = NotificationTransportSlack (SlackTransport "https://x")
      encode t `shouldBe` "{\"slack\":{\"url\":\"https://x\"}}"

    it "encodes Sns variant under the sns wire key" $ do
      let t = NotificationTransportSns (SnsTransport "arn:sns" Nothing)
      encode t `shouldBe` "{\"sns\":{\"topic_arn\":\"arn:sns\"}}"

    it "encodes SmtpAccount variant under the smtp_account wire key" $ do
      let t =
            NotificationTransportSmtpAccount
              ( SmtpAccountTransport
                  { smtpAccountTransportHost = "h",
                    smtpAccountTransportPort = 25,
                    smtpAccountTransportMethod = "start_tls",
                    smtpAccountTransportFromAddress = "f@e.com"
                  }
              )
          bs = LBS.toStrict (encode t)
      -- Aeson 2.x sorts object keys alphabetically on encode; assert each
      -- substring is present rather than the exact byte ordering.
      bs `shouldSatisfy` BS.isInfixOf "\"smtp_account\":"
      bs `shouldSatisfy` BS.isInfixOf "\"host\":\"h\""
      bs `shouldSatisfy` BS.isInfixOf "\"port\":25"
      bs `shouldSatisfy` BS.isInfixOf "\"method\":\"start_tls\""
      bs `shouldSatisfy` BS.isInfixOf "\"from_address\":\"f@e.com\""

    it "encodes EmailGroup variant under the email_group wire key" $ do
      let t =
            NotificationTransportEmailGroup
              ( EmailGroupTransport
                  { emailGroupTransportRecipientList = EmailRecipient "a@b" :| []
                  }
              )
      encode t
        `shouldBe` "{\"email_group\":{\"recipient_list\":[{\"recipient\":\"a@b\"}]}}"

    it "decodes a single-variant transport body" $
      decode "{\"chime\":{\"url\":\"https://c\"}}"
        `shouldBe` Just (NotificationTransportChime (ChimeTransport "https://c"))

    it "rejects an empty transport object" $
      decode "{}" `shouldBe` (Nothing :: Maybe NotificationTransport)

    it "rejects an unknown transport object" $
      decode "{\"unknown_transport\":{\"x\":1}}"
        `shouldBe` (Nothing :: Maybe NotificationTransport)

    it "rejects a multi-transport object (server would reject anyway)" $
      -- Both 'slack' and 'chime' keys are present. The decoder detects
      -- multiple known transport keys and parse-fails rather than
      -- silently picking the first.
      decode "{\"slack\":{\"url\":\"a\"},\"chime\":{\"url\":\"b\"}}"
        `shouldBe` (Nothing :: Maybe NotificationTransport)

  -- =======================================================================
  -- transportConfigType invariant
  -- =======================================================================
  describe "transportConfigType" $ do
    it "recovers NotificationConfigTypeSlack from a Slack transport" $
      transportConfigType (NotificationTransportSlack (SlackTransport "x"))
        `shouldBe` NotificationConfigTypeSlack
    it "recovers NotificationConfigTypeMicrosoftTeams from a Teams transport" $
      transportConfigType
        (NotificationTransportMicrosoftTeams (MicrosoftTeamsTransport "x"))
        `shouldBe` NotificationConfigTypeMicrosoftTeams
    it "recovers NotificationConfigTypeEmailGroup from an EmailGroup transport" $
      transportConfigType
        ( NotificationTransportEmailGroup
            (EmailGroupTransport (EmailRecipient "x" :| []))
        )
        `shouldBe` NotificationConfigTypeEmailGroup

    -- Parametric coverage across all 9 variants: prevents a future
    -- copy-paste error in transportConfigType from going undetected.
    let allTransports :: [(NotificationConfigType, NotificationTransport)]
        allTransports =
          [ (NotificationConfigTypeSlack, NotificationTransportSlack (SlackTransport "u")),
            (NotificationConfigTypeChime, NotificationTransportChime (ChimeTransport "u")),
            ( NotificationConfigTypeWebhook,
              NotificationTransportWebhook (WebhookTransport "u")
            ),
            ( NotificationConfigTypeMicrosoftTeams,
              NotificationTransportMicrosoftTeams (MicrosoftTeamsTransport "u")
            ),
            ( NotificationConfigTypeSns,
              NotificationTransportSns (SnsTransport "arn" Nothing)
            ),
            ( NotificationConfigTypeSesAccount,
              NotificationTransportSesAccount
                (SesAccountTransport "us-east-1" "arn:role" "from@x.com")
            ),
            ( NotificationConfigTypeSmtpAccount,
              NotificationTransportSmtpAccount
                (SmtpAccountTransport "smtp.x" 587 "start_tls" "from@x.com")
            ),
            ( NotificationConfigTypeEmailGroup,
              NotificationTransportEmailGroup
                (EmailGroupTransport (EmailRecipient "a@b" :| []))
            ),
            ( NotificationConfigTypeEmail,
              NotificationTransportEmail
                ( EmailTransport
                    { emailTransportEmailAccountId = "smtp-1",
                      emailTransportRecipientList = EmailRecipient "x@y" :| [],
                      emailTransportEmailGroupIdList = Nothing
                    }
                )
            )
          ]

    forM_ allTransports $ \(expectedType, transport) ->
      it ("transportConfigType returns " <> show expectedType <> " for its variant") $
        transportConfigType transport `shouldBe` expectedType

  -- =======================================================================
  -- NotificationConfig
  -- =======================================================================
  describe "NotificationConfig JSON" $ do
    let slackConfig =
          NotificationConfig
            { notificationConfigName = "Sample Slack Channel",
              notificationConfigDescription = Just "This is a Slack channel",
              notificationConfigIsEnabled = Just True,
              notificationConfigTransport =
                NotificationTransportSlack (SlackTransport "https://sample-slack-webhook")
            }

    it "decodes the documented Slack sample body" $ do
      let Just decoded = decode sampleSlackConfigJson :: Maybe NotificationConfig
      notificationConfigName decoded `shouldBe` "Sample Slack Channel"
      notificationConfigDescription decoded `shouldBe` Just "This is a Slack channel"
      notificationConfigIsEnabled decoded `shouldBe` Just True

    it "round-trips the documented Slack sample body" $ do
      let Just decoded = decode sampleSlackConfigJson :: Maybe NotificationConfig
      (decode . encode) decoded `shouldBe` Just decoded

    it "encodes config_type derived from the transport variant" $ do
      let bs = encode slackConfig
      LBS.toStrict bs `shouldSatisfy` BS.isInfixOf "\"config_type\":\"slack\""

    it "encodes exactly one transport key matching config_type" $ do
      let bs = LBS.toStrict (encode slackConfig)
      BS.isInfixOf "\"slack\":" bs `shouldBe` True
      BS.isInfixOf "\"sns\":" bs `shouldBe` False
      BS.isInfixOf "\"email\":" bs `shouldBe` False

    it "decodes an SNS body without role_arn (optional field)" $ do
      let Just (decoded :: NotificationConfig) = decode sampleSnsConfigNoRoleJson
      case notificationConfigTransport decoded of
        NotificationTransportSns sns -> snsTransportRoleArn sns `shouldBe` Nothing
        _ -> expectationFailure "expected SNS transport"

    it "round-trips with all optional fields as Nothing" $ do
      let cfg =
            NotificationConfig
              { notificationConfigName = "n",
                notificationConfigDescription = Nothing,
                notificationConfigIsEnabled = Nothing,
                notificationConfigTransport =
                  NotificationTransportSlack (SlackTransport "u")
              }
      (decode . encode) cfg `shouldBe` Just cfg

    it "fails when config_type disagrees with the transport key" $ do
      -- Body claims slack but only provides a chime block. The decoder
      -- looks up the slack key on a slack config_type; finding nothing
      -- parse-fails.
      let bad =
            "{\
            \  \"name\": \"x\",\
            \  \"config_type\": \"slack\",\
            \  \"chime\": {\"url\": \"https://c\"}\
            \}"
      decode bad `shouldBe` (Nothing :: Maybe NotificationConfig)

    it "fails when the transport key is absent entirely" $ do
      let bad =
            "{\
            \  \"name\": \"x\",\
            \  \"config_type\": \"slack\"\
            \}"
      decode bad `shouldBe` (Nothing :: Maybe NotificationConfig)

    -- Parametric coverage: round-trip a NotificationConfig built from
    -- each of the 9 transport variants. This exercises both ToJSON
    -- (transport key + derived config_type) and FromJSON (config_type
    -- dispatch + transport-key lookup) for every variant — catches
    -- typos in either direction.
    let mkConfig t =
          NotificationConfig
            { notificationConfigName = "n",
              notificationConfigDescription = Nothing,
              notificationConfigIsEnabled = Nothing,
              notificationConfigTransport = t
            }
        variants =
          [ ( "slack",
              NotificationTransportSlack (SlackTransport "u"),
              "\"config_type\":\"slack\"",
              "\"slack\":{\"url\":\"u\"}"
            ),
            ( "chime",
              NotificationTransportChime (ChimeTransport "u"),
              "\"config_type\":\"chime\"",
              "\"chime\":{\"url\":\"u\"}"
            ),
            ( "webhook",
              NotificationTransportWebhook (WebhookTransport "u"),
              "\"config_type\":\"webhook\"",
              "\"webhook\":{\"url\":\"u\"}"
            ),
            ( "microsoft_teams",
              NotificationTransportMicrosoftTeams (MicrosoftTeamsTransport "u"),
              "\"config_type\":\"microsoft_teams\"",
              "\"microsoft_teams\":{\"url\":\"u\"}"
            ),
            ( "sns",
              NotificationTransportSns (SnsTransport "arn" Nothing),
              "\"config_type\":\"sns\"",
              "\"sns\":{\"topic_arn\":\"arn\"}"
            ),
            ( "ses_account",
              NotificationTransportSesAccount
                (SesAccountTransport "us-east-1" "arn:role" "from@x.com"),
              "\"config_type\":\"ses_account\"",
              "\"ses_account\":"
            ),
            ( "smtp_account",
              NotificationTransportSmtpAccount
                (SmtpAccountTransport "smtp.x" 587 "start_tls" "from@x.com"),
              "\"config_type\":\"smtp_account\"",
              "\"smtp_account\":"
            ),
            ( "email_group",
              NotificationTransportEmailGroup
                (EmailGroupTransport (EmailRecipient "a@b" :| [])),
              "\"config_type\":\"email_group\"",
              "\"email_group\":"
            ),
            ( "email",
              NotificationTransportEmail
                ( EmailTransport
                    { emailTransportEmailAccountId = "smtp-1",
                      emailTransportRecipientList = EmailRecipient "x@y" :| [],
                      emailTransportEmailGroupIdList = Nothing
                    }
                ),
              "\"config_type\":\"email\"",
              "\"email\":"
            )
          ]

    forM_ variants $ \(label, transport, expectedTypeSubstr, expectedTransportSubstr) -> do
      it ("round-trips a NotificationConfig with " <> label <> " transport") $ do
        let cfg = mkConfig transport
        (decode . encode) cfg `shouldBe` Just cfg
      it ("encodes " <> label <> " config_type derived from the transport") $ do
        let bs = LBS.toStrict (encode (mkConfig transport))
        bs `shouldSatisfy` BS.isInfixOf expectedTypeSubstr
      it ("encodes " <> label <> " under the matching transport key") $ do
        let bs = LBS.toStrict (encode (mkConfig transport))
        bs `shouldSatisfy` BS.isInfixOf expectedTransportSubstr

  -- =======================================================================
  -- CreateNotificationConfigRequest
  -- =======================================================================
  describe "CreateNotificationConfigRequest JSON" $ do
    let slackConfig =
          NotificationConfig
            { notificationConfigName = "Sample Slack Channel",
              notificationConfigDescription = Just "desc",
              notificationConfigIsEnabled = Just True,
              notificationConfigTransport =
                NotificationTransportSlack (SlackTransport "https://x")
            }

    it "round-trips with a caller-supplied config_id" $ do
      let req = CreateNotificationConfigRequest (Just "sample-id") slackConfig
      (decode . encode) req `shouldBe` Just req

    it "round-trips without a config_id (server will assign)" $ do
      let req = CreateNotificationConfigRequest Nothing slackConfig
      (decode . encode) req `shouldBe` Just req

    it "encodes both config_id and config when both are present" $ do
      let req = CreateNotificationConfigRequest (Just "abc") slackConfig
          bs = LBS.toStrict (encode req)
      BS.isInfixOf "\"config_id\":\"abc\"" bs `shouldBe` True
      BS.isInfixOf "\"config\":" bs `shouldBe` True

    it "omits config_id when Nothing" $ do
      let req = CreateNotificationConfigRequest Nothing slackConfig
          bs = LBS.toStrict (encode req)
      BS.isInfixOf "config_id" bs `shouldBe` False

    it "decodes the documented sample body" $ do
      let Just (decoded :: CreateNotificationConfigRequest) = decode sampleCreateRequestJson
      createNotificationConfigRequestId decoded `shouldBe` Just "sample-id"

    it "ignores the docs' alternative 'id' field name (config_id is the documented one)" $ do
      -- The plugin docs inconsistently show "id" in one example instead of
      -- the documented "config_id". We read only "config_id" and ignore
      -- the alternative, so the body parses to a request with
      -- config_id=Nothing rather than a wire-shape error. This is the
      -- silent-ignore path; an explicit parse-fail would require extra
      -- work for no real safety gain since the server is the ultimate
      -- authority on what it accepts.
      let body =
            "{\
            \  \"id\": \"sample-id\",\
            \  \"config\": {\
            \    \"name\": \"x\",\
            \    \"config_type\": \"slack\",\
            \    \"slack\": {\"url\": \"https://x\"}\
            \  }\
            \}"
          Just (decoded :: CreateNotificationConfigRequest) = decode body
      createNotificationConfigRequestId decoded `shouldBe` Nothing

  -- =======================================================================
  -- CreateNotificationConfigResponse
  -- =======================================================================
  describe "CreateNotificationConfigResponse JSON" $ do
    it "decodes the documented {config_id:...} body" $ do
      let Just (decoded :: CreateNotificationConfigResponse) = decode sampleCreateResponseJson
      createNotificationConfigResponseConfigId decoded `shouldBe` "abc-123"

    it "round-trips" $ do
      let r = CreateNotificationConfigResponse "xyz"
      (decode . encode) r `shouldBe` Just r

    it "fails when config_id is missing" $
      decode "{}" `shouldBe` (Nothing :: Maybe CreateNotificationConfigResponse)

  -- =======================================================================
  -- Endpoint shape
  -- =======================================================================
  describe "createNotificationConfig endpoint shape (OpenSearch 3)" $ do
    let cfg =
          NotificationConfig
            { notificationConfigName = "n",
              notificationConfigDescription = Nothing,
              notificationConfigIsEnabled = Nothing,
              notificationConfigTransport = NotificationTransportSlack (SlackTransport "u")
            }

    it "POSTs to /_plugins/_notifications/configs" $ do
      let req = OS3Requests.createNotificationConfig cfg
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_notifications", "configs"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the POST method" $ do
      let req = OS3Requests.createNotificationConfig cfg
      bhRequestMethod req `shouldBe` "POST"

    it "attaches a non-empty body" $ do
      let req = OS3Requests.createNotificationConfig cfg
      bhRequestBody req `shouldSatisfy` isJust

    it "forwards the config_id when supplied via With" $ do
      let req = OS3Requests.createNotificationConfigWith (Just "my-id") cfg
          Just body = bhRequestBody req
      LBS.toStrict body `shouldSatisfy` BS.isInfixOf "\"config_id\":\"my-id\""

    it "omits config_id from the body when the plain variant is used" $ do
      let req = OS3Requests.createNotificationConfig cfg
          Just body = bhRequestBody req
      LBS.toStrict body `shouldSatisfy` not . BS.isInfixOf "config_id"

  -- =======================================================================
  -- Cross-backend parity: OS2 and OS3 must agree on path/method/body.
  -- (Notifications plugin does not exist on OS1.)
  -- =======================================================================
  describe "cross-backend parity (OS2 vs OS3)" $ do
    let mkOS2 :: OS2Types.NotificationConfig
        mkOS2 =
          OS2Types.NotificationConfig
            { OS2Types.notificationConfigName = "n",
              OS2Types.notificationConfigDescription = Nothing,
              OS2Types.notificationConfigIsEnabled = Nothing,
              OS2Types.notificationConfigTransport =
                OS2Types.NotificationTransportSlack (OS2Types.SlackTransport "u")
            }
        mkOS3 :: NotificationConfig
        mkOS3 =
          NotificationConfig
            { notificationConfigName = "n",
              notificationConfigDescription = Nothing,
              notificationConfigIsEnabled = Nothing,
              notificationConfigTransport =
                NotificationTransportSlack (SlackTransport "u")
            }

    it "createNotificationConfig emits identical paths across OS2/OS3" $ do
      let p2 = getRawEndpoint (bhRequestEndpoint (OS2Requests.createNotificationConfig mkOS2))
          p3 = getRawEndpoint (bhRequestEndpoint (OS3Requests.createNotificationConfig mkOS3))
      p2 `shouldBe` ["_plugins", "_notifications", "configs"]
      p3 `shouldBe` p2

    it "createNotificationConfig emits identical methods across OS2/OS3" $ do
      let methods =
            [ bhRequestMethod (OS2Requests.createNotificationConfig mkOS2),
              bhRequestMethod (OS3Requests.createNotificationConfig mkOS3)
            ]
      length (L.nub methods) `shouldBe` 1
      head methods `shouldBe` "POST"

    it "createNotificationConfig emits identical bodies across OS2/OS3" $ do
      let bodies =
            catMaybes
              [ bhRequestBody (OS2Requests.createNotificationConfig mkOS2),
                bhRequestBody (OS3Requests.createNotificationConfig mkOS3)
              ]
      length bodies `shouldBe` 2
      length (L.nub (L.map LBS.toStrict bodies)) `shouldBe` 1

    it "createNotificationConfigWith emits identical bodies across OS2/OS3" $ do
      let bodies =
            catMaybes
              [ bhRequestBody (OS2Requests.createNotificationConfigWith (Just "id") mkOS2),
                bhRequestBody (OS3Requests.createNotificationConfigWith (Just "id") mkOS3)
              ]
      length bodies `shouldBe` 2
      length (L.nub (L.map LBS.toStrict bodies)) `shouldBe` 1

  -- =======================================================================
  -- DeleteNotificationConfigResponse (DELETE /_plugins/_notifications/configs/{id})
  -- =======================================================================
  describe "DeleteNotificationConfigResponse JSON" $ do
    it "decodes the documented single-id OK response" $ do
      let decoded =
            decode
              "{\"delete_response_list\":{\"sample-id\":\"OK\"}}" ::
              Maybe DeleteNotificationConfigResponse
      deleteResponseList <$> decoded `shouldBe` Just (Map.singleton "sample-id" "OK")

    it "encodes back to the documented wire shape" $ do
      let resp =
            DeleteNotificationConfigResponse
              { deleteResponseList = Map.singleton "sample-id" "OK"
              }
      encode resp
        `shouldBe` "{\"delete_response_list\":{\"sample-id\":\"OK\"}}"

    it "round-trips through ToJSON/FromJSON" $
      property $ \(resp :: DeleteNotificationConfigResponse) ->
        (decode . encode) resp === Just resp

    it "decodes an empty delete_response_list" $ do
      let decoded = decode "{\"delete_response_list\":{}}" :: Maybe DeleteNotificationConfigResponse
      deleteResponseList <$> decoded `shouldBe` Just Map.empty

  describe "deleteResponseStatus" $ do
    it "returns the status for a present config_id" $ do
      let resp =
            DeleteNotificationConfigResponse
              { deleteResponseList = Map.fromList [("a", "OK"), ("b", "FAIL")]
              }
      deleteResponseStatus "a" resp `shouldBe` Just "OK"
      deleteResponseStatus "b" resp `shouldBe` Just "FAIL"

    it "returns Nothing for an absent config_id" $ do
      let resp = DeleteNotificationConfigResponse {deleteResponseList = Map.singleton "a" "OK"}
      deleteResponseStatus "nope" resp `shouldBe` Nothing

  describe "deleteResponseAllOK" $ do
    it "is True when every entry is OK" $ do
      let resp =
            DeleteNotificationConfigResponse
              { deleteResponseList = Map.fromList [("a", "OK"), ("b", "OK")]
              }
      deleteResponseAllOK resp `shouldBe` True

    it "is False when any entry is not OK" $ do
      let resp =
            DeleteNotificationConfigResponse
              { deleteResponseList = Map.fromList [("a", "OK"), ("b", "FAIL")]
              }
      deleteResponseAllOK resp `shouldBe` False

    it "is True for the empty response" $
      deleteResponseAllOK (DeleteNotificationConfigResponse Map.empty) `shouldBe` True

  -- =======================================================================
  -- deleteNotificationConfig endpoint shape (pure, no live backend).
  -- Mirrors the create-endpoint shape tests above; asserts the DELETE
  -- method, the config_id-bearing path, no body, and OS2/OS3 parity.
  -- =======================================================================
  describe "deleteNotificationConfig endpoint shape (OpenSearch 3)" $ do
    it "DELETEs /_plugins/_notifications/configs/{config_id}" $ do
      let req = OS3Requests.deleteNotificationConfig "abc-123"
      bhRequestMethod req `shouldBe` "DELETE"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_notifications", "configs", "abc-123"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "uses the config_id verbatim as the final path segment" $ do
      let req = OS3Requests.deleteNotificationConfig "weird/id with spaces"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_notifications", "configs", "weird/id with spaces"]

    it "carries no body" $
      bhRequestBody (OS3Requests.deleteNotificationConfig "x") `shouldBe` Nothing

  describe "deleteNotificationConfig endpoint shape (OpenSearch 2)" $ do
    it "DELETEs /_plugins/_notifications/configs/{config_id}" $ do
      let req = OS2Requests.deleteNotificationConfig "abc-123"
      bhRequestMethod req `shouldBe` "DELETE"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_notifications", "configs", "abc-123"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "carries no body" $
      bhRequestBody (OS2Requests.deleteNotificationConfig "x") `shouldBe` Nothing

  describe "deleteNotificationConfig cross-backend parity (OS2 vs OS3)" $ do
    let cfgId = "shared-id"

    it "emits identical paths across OS2/OS3" $ do
      let p2 = getRawEndpoint (bhRequestEndpoint (OS2Requests.deleteNotificationConfig cfgId))
          p3 = getRawEndpoint (bhRequestEndpoint (OS3Requests.deleteNotificationConfig cfgId))
      p2 `shouldBe` ["_plugins", "_notifications", "configs", cfgId]
      p3 `shouldBe` p2

    it "emits identical methods across OS2/OS3" $ do
      let m2 = bhRequestMethod (OS2Requests.deleteNotificationConfig cfgId)
          m3 = bhRequestMethod (OS3Requests.deleteNotificationConfig cfgId)
      m2 `shouldBe` "DELETE"
      m3 `shouldBe` m2

    it "emits identical (absent) bodies across OS2/OS3" $ do
      let b2 = bhRequestBody (OS2Requests.deleteNotificationConfig cfgId)
          b3 = bhRequestBody (OS3Requests.deleteNotificationConfig cfgId)
      b2 `shouldBe` Nothing
      b3 `shouldBe` b2

  -- =======================================================================
  -- getNotificationConfigs / NotificationConfigEntry / GetNotificationConfigsResponse
  -- (GET /_plugins/_notifications/configs)
  -- =======================================================================
  describe "NotificationConfigEntry JSON" $ do
    it "decodes the documented sample entry verbatim" $ do
      let entryJson =
            LBS.pack
              "{\
              \  \"config_id\": \"sample-id\",\
              \  \"last_updated_time_ms\": 1652760532774,\
              \  \"created_time_ms\": 1652760532774,\
              \  \"config\": {\
              \    \"name\": \"Sample Slack Channel\",\
              \    \"description\": \"This is a Slack channel\",\
              \    \"config_type\": \"slack\",\
              \    \"is_enabled\": true,\
              \    \"slack\": {\"url\": \"https://sample-slack-webhook\"}\
              \  }\
              \}"
      let Just decoded = decode entryJson :: Maybe NotificationConfigEntry
      notificationConfigEntryConfigId decoded `shouldBe` "sample-id"
      notificationConfigEntryCreatedTimeMs decoded `shouldBe` 1652760532774
      notificationConfigEntryLastUpdatedTimeMs decoded `shouldBe` 1652760532774
      notificationConfigName (notificationConfigEntryConfig decoded)
        `shouldBe` "Sample Slack Channel"

    it "round-trips through ToJSON/FromJSON" $ do
      let entry =
            NotificationConfigEntry
              { notificationConfigEntryConfigId = "abc",
                notificationConfigEntryCreatedTimeMs = 1700000000000,
                notificationConfigEntryLastUpdatedTimeMs = 1700000000001,
                notificationConfigEntryConfig =
                  NotificationConfig
                    { notificationConfigName = "n",
                      notificationConfigDescription = Nothing,
                      notificationConfigIsEnabled = Nothing,
                      notificationConfigTransport =
                        NotificationTransportSlack (SlackTransport "u")
                    }
              }
      (decode . encode) entry `shouldBe` Just (entry :: NotificationConfigEntry)

  describe "GetNotificationConfigsResponse JSON" $ do
    it "decodes the documented empty-list response" $ do
      let Just decoded = decode "{\"start_index\":0,\"total_hits\":0,\"total_hit_relation\":\"eq\",\"config_list\":[]}" :: Maybe GetNotificationConfigsResponse
      getNotificationConfigsResponseStartIndex decoded `shouldBe` 0
      getNotificationConfigsResponseTotalHits decoded `shouldBe` 0
      getNotificationConfigsResponseTotalHitRelation decoded `shouldBe` "eq"
      getNotificationConfigsResponseConfigList decoded `shouldBe` []

    it "round-trips through ToJSON/FromJSON" $ do
      let resp =
            GetNotificationConfigsResponse
              { getNotificationConfigsResponseStartIndex = 0,
                getNotificationConfigsResponseTotalHits = 1,
                getNotificationConfigsResponseTotalHitRelation = "eq",
                getNotificationConfigsResponseConfigList = []
              }
      (decode . encode) resp `shouldBe` Just (resp :: GetNotificationConfigsResponse)

  describe "notificationListOptionsParams" $ do
    it "defaultNotificationListOptions renders no params" $
      notificationListOptionsParams defaultNotificationListOptions `shouldBe` []

    it "renders from_index and max_items as decimal strings" $ do
      let opts =
            defaultNotificationListOptions
              { notificationListOptionsFromIndex = Just 10,
                notificationListOptionsMaxItems = Just 25
              }
      notificationListOptionsParams opts
        `shouldBe` [("from_index", Just "10"), ("max_items", Just "25")]

    it "renders sort_order via notificationSortOrderText" $ do
      let opts =
            defaultNotificationListOptions
              { notificationListOptionsSortOrder = Just NotificationSortOrderDesc
              }
      notificationListOptionsParams opts
        `shouldBe` [("sort_order", Just "desc")]

    it "renders config_type via notificationConfigTypeText" $ do
      let opts =
            defaultNotificationListOptions
              { notificationListOptionsConfigType = Just NotificationConfigTypeChime
              }
      notificationListOptionsParams opts
        `shouldBe` [("config_type", Just "chime")]

    it "renders config_id verbatim" $ do
      let opts = defaultNotificationListOptions {notificationListOptionsConfigId = Just "abc"}
      notificationListOptionsParams opts `shouldBe` [("config_id", Just "abc")]

    it "renders config_id_list as a comma-separated string" $ do
      let opts =
            defaultNotificationListOptions
              { notificationListOptionsConfigIdList = Just ["a", "b", "c"]
              }
      notificationListOptionsParams opts
        `shouldBe` [("config_id_list", Just "a,b,c")]

    it "renders is_enabled as lowercase true/false" $ do
      let trueOpts = defaultNotificationListOptions {notificationListOptionsIsEnabled = Just True}
          falseOpts = defaultNotificationListOptions {notificationListOptionsIsEnabled = Just False}
      notificationListOptionsParams trueOpts `shouldBe` [("is_enabled", Just "true")]
      notificationListOptionsParams falseOpts `shouldBe` [("is_enabled", Just "false")]

    it "omits Nothing fields rather than rendering empty values" $
      notificationListOptionsParams defaultNotificationListOptions {notificationListOptionsSortField = Just "name"}
        `shouldBe` [("sort_field", Just "name")]

  describe "getNotificationConfigs endpoint shape (OpenSearch 3)" $ do
    it "GETs /_plugins/_notifications/configs with no query by default" $ do
      let req = OS3Requests.getNotificationConfigs
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_notifications", "configs"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "forwards options as query parameters via the With variant" $ do
      let opts = defaultNotificationListOptions {notificationListOptionsMaxItems = Just 5}
          req = OS3Requests.getNotificationConfigsWith opts
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("max_items", Just "5")]

    it "carries no body" $
      bhRequestBody OS3Requests.getNotificationConfigs `shouldBe` Nothing

  describe "getNotificationConfigs endpoint shape (OpenSearch 2)" $ do
    it "GETs /_plugins/_notifications/configs with no query by default" $ do
      let req = OS2Requests.getNotificationConfigs
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_notifications", "configs"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "forwards options as query parameters via the With variant" $ do
      let opts =
            OS2Types.defaultNotificationListOptions
              { OS2Types.notificationListOptionsConfigType = Just OS2Types.NotificationConfigTypeSns
              }
          req = OS2Requests.getNotificationConfigsWith opts
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("config_type", Just "sns")]

  describe "getNotificationConfigs cross-backend parity (OS2 vs OS3)" $ do
    it "emits identical paths and queries for the default options" $ do
      let r2 = OS2Requests.getNotificationConfigs
          r3 = OS3Requests.getNotificationConfigs
      getRawEndpoint (bhRequestEndpoint r2) `shouldBe` getRawEndpoint (bhRequestEndpoint r3)
      getRawEndpointQueries (bhRequestEndpoint r2) `shouldBe` getRawEndpointQueries (bhRequestEndpoint r3)
      bhRequestMethod r2 `shouldBe` bhRequestMethod r3

    it "emits identical queries for a populated options record" $ do
      let opts2 =
            OS2Types.defaultNotificationListOptions
              { OS2Types.notificationListOptionsFromIndex = Just 1,
                OS2Types.notificationListOptionsMaxItems = Just 50,
                OS2Types.notificationListOptionsSortOrder = Just OS2Types.NotificationSortOrderAsc,
                OS2Types.notificationListOptionsConfigType = Just OS2Types.NotificationConfigTypeEmail
              }
          opts3 =
            defaultNotificationListOptions
              { notificationListOptionsFromIndex = Just 1,
                notificationListOptionsMaxItems = Just 50,
                notificationListOptionsSortOrder = Just NotificationSortOrderAsc,
                notificationListOptionsConfigType = Just NotificationConfigTypeEmail
              }
          r2 = OS2Requests.getNotificationConfigsWith opts2
          r3 = OS3Requests.getNotificationConfigsWith opts3
      getRawEndpointQueries (bhRequestEndpoint r2)
        `shouldBe` getRawEndpointQueries (bhRequestEndpoint r3)

  -- =======================================================================
  -- getNotificationChannels / Channel / GetNotificationChannelsResponse
  -- (GET /_plugins/_notifications/channels)
  -- =======================================================================
  describe "Channel JSON" $ do
    it "decodes the documented sample channel verbatim" $ do
      let Just decoded =
            decode
              "{\
              \  \"config_id\": \"sample-id\",\
              \  \"name\": \"Sample Slack Channel\",\
              \  \"description\": \"This is a Slack channel\",\
              \  \"config_type\": \"slack\",\
              \  \"is_enabled\": true\
              \}" ::
              Maybe Channel
      channelConfigId decoded `shouldBe` "sample-id"
      channelName decoded `shouldBe` "Sample Slack Channel"
      channelDescription decoded `shouldBe` Just "This is a Slack channel"
      channelConfigType decoded `shouldBe` NotificationConfigTypeSlack
      channelIsEnabled decoded `shouldBe` True

    it "decodes a channel with an omitted description" $ do
      let Just decoded =
            decode
              "{\
              \  \"config_id\": \"x\",\
              \  \"name\": \"n\",\
              \  \"config_type\": \"chime\",\
              \  \"is_enabled\": false\
              \}" ::
              Maybe Channel
      channelDescription decoded `shouldBe` Nothing
      channelConfigType decoded `shouldBe` NotificationConfigTypeChime
      channelIsEnabled decoded `shouldBe` False

    it "round-trips through ToJSON/FromJSON" $ do
      let ch =
            Channel
              { channelConfigId = "abc",
                channelName = "n",
                channelDescription = Just "d",
                channelConfigType = NotificationConfigTypeWebhook,
                channelIsEnabled = True
              }
      (decode . encode) ch `shouldBe` Just (ch :: Channel)

    it "omits the description field on encode when Nothing" $ do
      let ch =
            Channel
              { channelConfigId = "abc",
                channelName = "n",
                channelDescription = Nothing,
                channelConfigType = NotificationConfigTypeWebhook,
                channelIsEnabled = True
              }
      encode ch `shouldSatisfy` not . BS.isInfixOf "\"description\"" . LBS.toStrict

  describe "GetNotificationChannelsResponse JSON" $ do
    it "decodes the documented empty-list response" $ do
      let Just decoded =
            decode
              "{\"start_index\":0,\"total_hits\":0,\"total_hit_relation\":\"eq\",\"channel_list\":[]}" ::
              Maybe GetNotificationChannelsResponse
      getNotificationChannelsResponseStartIndex decoded `shouldBe` 0
      getNotificationChannelsResponseTotalHits decoded `shouldBe` 0
      getNotificationChannelsResponseTotalHitRelation decoded `shouldBe` "eq"
      getNotificationChannelsResponseChannelList decoded `shouldBe` []

    it "decodes the documented two-channel response" $ do
      let Just decoded =
            decode
              "{\
              \  \"start_index\": 0,\
              \  \"total_hits\": 2,\
              \  \"total_hit_relation\": \"eq\",\
              \  \"channel_list\": [\
              \    {\
              \      \"config_id\": \"sample-id\",\
              \      \"name\": \"Sample Slack Channel\",\
              \      \"description\": \"This is a Slack channel\",\
              \      \"config_type\": \"slack\",\
              \      \"is_enabled\": true\
              \    },\
              \    {\
              \      \"config_id\": \"sample-id2\",\
              \      \"name\": \"Test chime channel\",\
              \      \"description\": \"A test chime channel\",\
              \      \"config_type\": \"chime\",\
              \      \"is_enabled\": true\
              \    }\
              \  ]\
              \}" ::
              Maybe GetNotificationChannelsResponse
      let channels = getNotificationChannelsResponseChannelList decoded
      length channels `shouldBe` 2
      getNotificationChannelsResponseTotalHits decoded `shouldBe` 2
      -- Per-field assertions on each channel so a regression in
      -- individual field parsing surfaces here, not just a count
      -- mismatch.
      let [c1, c2] = channels
      channelConfigId c1 `shouldBe` "sample-id"
      channelName c1 `shouldBe` "Sample Slack Channel"
      channelDescription c1 `shouldBe` Just "This is a Slack channel"
      channelConfigType c1 `shouldBe` NotificationConfigTypeSlack
      channelIsEnabled c1 `shouldBe` True
      channelConfigId c2 `shouldBe` "sample-id2"
      channelName c2 `shouldBe` "Test chime channel"
      channelConfigType c2 `shouldBe` NotificationConfigTypeChime
      channelIsEnabled c2 `shouldBe` True

  describe "getNotificationChannels endpoint shape (OpenSearch 3)" $ do
    it "GETs /_plugins/_notifications/channels with no query by default" $ do
      let req = OS3Requests.getNotificationChannels
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_notifications", "channels"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "forwards options as query parameters via the With variant" $ do
      let opts = defaultNotificationListOptions {notificationListOptionsMaxItems = Just 3}
          req = OS3Requests.getNotificationChannelsWith opts
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("max_items", Just "3")]

    it "carries no body" $
      bhRequestBody OS3Requests.getNotificationChannels `shouldBe` Nothing

  describe "getNotificationChannels endpoint shape (OpenSearch 2)" $ do
    it "GETs /_plugins/_notifications/channels with no query by default" $ do
      let req = OS2Requests.getNotificationChannels
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_notifications", "channels"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "forwards options as query parameters via the With variant" $ do
      let opts =
            OS2Types.defaultNotificationListOptions
              { OS2Types.notificationListOptionsConfigType = Just OS2Types.NotificationConfigTypeSesAccount
              }
          req = OS2Requests.getNotificationChannelsWith opts
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("config_type", Just "ses_account")]

  describe "getNotificationChannels cross-backend parity (OS2 vs OS3)" $ do
    it "emits identical paths and queries for the default options" $ do
      let r2 = OS2Requests.getNotificationChannels
          r3 = OS3Requests.getNotificationChannels
      getRawEndpoint (bhRequestEndpoint r2) `shouldBe` getRawEndpoint (bhRequestEndpoint r3)
      getRawEndpointQueries (bhRequestEndpoint r2) `shouldBe` getRawEndpointQueries (bhRequestEndpoint r3)
      bhRequestMethod r2 `shouldBe` bhRequestMethod r3

    it "emits identical queries for a populated options record" $ do
      let opts2 =
            OS2Types.defaultNotificationListOptions
              { OS2Types.notificationListOptionsSortOrder = Just OS2Types.NotificationSortOrderDesc,
                OS2Types.notificationListOptionsSortField = Just "name"
              }
          opts3 =
            defaultNotificationListOptions
              { notificationListOptionsSortOrder = Just NotificationSortOrderDesc,
                notificationListOptionsSortField = Just "name"
              }
          r2 = OS2Requests.getNotificationChannelsWith opts2
          r3 = OS3Requests.getNotificationChannelsWith opts3
      getRawEndpointQueries (bhRequestEndpoint r2)
        `shouldBe` getRawEndpointQueries (bhRequestEndpoint r3)

  -- =======================================================================
  -- Live integration: create -> list configs -> list channels -> delete
  -- round-trip, gated to OpenSearch 2 and 3 (the Notifications plugin
  -- shipped in OS 2.0; no OS1 twin). Each backend has its own Client
  -- module (twin types), so we write one test per backend, gated via
  -- os2OnlyIT / os3OnlyIT. A timestamp-suffixed config_id avoids
  -- collisions across concurrent or failed runs; bracket_ guarantees
  -- the delete runs even on assertion failure.
  --
  -- The Notifications plugin persists configs to a system index
  -- (@.opendistro-notifications-config@) whose default refresh interval
  -- (~1s on OS2, shorter on OS3) means a freshly-created config is not
  -- visible to GET immediately. 'waitFor' polls the listing until the
  -- new config appears or a bounded timeout (5s) elapses.
  -- =======================================================================
  describe "Notifications plugin live round-trip" $ do
    let webhookConfigOS3 =
          NotificationConfig
            { notificationConfigName = "bloodhound test webhook",
              notificationConfigDescription = Just "live round-trip fixture",
              notificationConfigIsEnabled = Just True,
              notificationConfigTransport =
                NotificationTransportWebhook (WebhookTransport "https://example.invalid/hook")
            }
        webhookConfigOS2 =
          OS2Types.NotificationConfig
            { OS2Types.notificationConfigName = "bloodhound test webhook",
              OS2Types.notificationConfigDescription = Just "live round-trip fixture",
              OS2Types.notificationConfigIsEnabled = Just True,
              OS2Types.notificationConfigTransport =
                OS2Types.NotificationTransportWebhook (OS2Types.WebhookTransport "https://example.invalid/hook")
            }

    os3It <- runIO os3OnlyIT
    os3It "create -> list configs -> list channels -> delete (OpenSearch 3)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let configId = T.pack ("bloodhound_test_notif_os3_" <> suffix)
        bracket_
          ( do
              createResp <- OS3Client.createNotificationConfigWith (Just configId) webhookConfigOS3
              liftIO $
                case createResp of
                  Left e -> expectationFailure ("Setup createNotificationConfigWith failed: " <> show e)
                  Right _ -> pure ()
          )
          (void $ OS3Client.deleteNotificationConfig configId)
          $ do
            configsResult <-
              waitFor $
                do
                  configsResp <- OS3Client.getNotificationConfigs
                  pure $ case configsResp of
                    Right configs ->
                      Right (configId `elem` map notificationConfigEntryConfigId configs)
                    Left e -> Left e
            liftIO $
              case configsResult of
                Right True -> pure ()
                Right False ->
                  expectationFailure ("config_id " <> T.unpack configId <> " not found in getNotificationConfigs after polling")
                Left e ->
                  expectationFailure ("getNotificationConfigs failed during polling: " <> show e)
            channelsResult <-
              waitFor $
                do
                  channelsResp <- OS3Client.getNotificationChannels
                  pure $ case channelsResp of
                    Right channels ->
                      Right (configId `elem` map channelConfigId channels)
                    Left e -> Left e
            liftIO $
              case channelsResult of
                Right True -> pure ()
                Right False ->
                  expectationFailure ("config_id " <> T.unpack configId <> " not found in getNotificationChannels after polling")
                Left e ->
                  expectationFailure ("getNotificationChannels failed during polling: " <> show e)

    os2It <- runIO os2OnlyIT
    os2It "create -> list configs -> list channels -> delete (OpenSearch 2)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let configId = T.pack ("bloodhound_test_notif_os2_" <> suffix)
        bracket_
          ( do
              createResp <- OS2Client.createNotificationConfigWith (Just configId) webhookConfigOS2
              liftIO $
                case createResp of
                  Left e -> expectationFailure ("Setup createNotificationConfigWith failed: " <> show e)
                  Right _ -> pure ()
          )
          (void $ OS2Client.deleteNotificationConfig configId)
          $ do
            configsResult <-
              waitFor $
                do
                  configsResp <- OS2Client.getNotificationConfigs
                  pure $ case configsResp of
                    Right configs ->
                      Right (configId `elem` map OS2Types.notificationConfigEntryConfigId configs)
                    Left e -> Left e
            liftIO $
              case configsResult of
                Right True -> pure ()
                Right False ->
                  expectationFailure ("config_id " <> T.unpack configId <> " not found in getNotificationConfigs after polling")
                Left e ->
                  expectationFailure ("getNotificationConfigs failed during polling: " <> show e)
            channelsResult <-
              waitFor $
                do
                  channelsResp <- OS2Client.getNotificationChannels
                  pure $ case channelsResp of
                    Right channels ->
                      Right (configId `elem` map OS2Types.channelConfigId channels)
                    Left e -> Left e
            liftIO $
              case channelsResult of
                Right True -> pure ()
                Right False ->
                  expectationFailure ("config_id " <> T.unpack configId <> " not found in getNotificationChannels after polling")
                Left e ->
                  expectationFailure ("getNotificationChannels failed during polling: " <> show e)

-- | Poll a query at 0.5s intervals until it returns @'Right' 'True'@ or
-- 10 attempts (5s total) elapse. Returns the last result so the caller
-- can fail with the actual server error rather than a misleading
-- \"not found\": a @'Left' e@ surfaces the 'EsError', a @'Right'
-- 'False'@ means the polling exhausted without the predicate ever
-- holding. Used to absorb the Notifications plugin's ~1-2s system-index
-- refresh delay on OS2.
waitFor :: (MonadIO m) => m (Either EsError Bool) -> m (Either EsError Bool)
waitFor check = go (0 :: Int)
  where
    go n = do
      result <- check
      case result of
        Right True -> pure result
        _
          | n >= 9 -> pure result
          | otherwise -> do
              liftIO $ threadDelay 500000
              go (n + 1)

-- QuickCheck instances for NotificationConfigType roundtrip property.
-- We don't derive Arbitrary generically because the enum is closed; we
-- pick from the explicit list.
instance Arbitrary NotificationConfigType where
  arbitrary =
    elements
      [ NotificationConfigTypeSlack,
        NotificationConfigTypeChime,
        NotificationConfigTypeWebhook,
        NotificationConfigTypeMicrosoftTeams,
        NotificationConfigTypeSns,
        NotificationConfigTypeSesAccount,
        NotificationConfigTypeSmtpAccount,
        NotificationConfigTypeEmailGroup,
        NotificationConfigTypeEmail
      ]
  shrink _ = []

-- Drives the DeleteNotificationConfigResponse round-trip property above.
-- Keys are short ASCII strings to keep the JSON readable on failure; the
-- plugin only documents @"OK"@ as a status value but the wire shape
-- permits any string, so the generator emits arbitrary status text to
-- exercise the parser's openness.
instance Arbitrary DeleteNotificationConfigResponse where
  arbitrary =
    DeleteNotificationConfigResponse . Map.fromList
      <$> listOf
        ( (,)
            <$> (T.pack <$> listOf1 (elements ['a' .. 'z']))
            <*> (T.pack <$> listOf1 (elements ("OKFAILabc" :: String)))
        )
  shrink (DeleteNotificationConfigResponse m) =
    [ DeleteNotificationConfigResponse (Map.fromList smaller)
      | smaller <- shrinkList (const []) (Map.toList m),
        not (null smaller)
    ]
