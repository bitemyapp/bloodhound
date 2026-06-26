{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.License
-- Description : Types for the Elasticsearch X-Pack License API
--
-- Defines the request and response shapes for the ES X-Pack License
-- endpoints (under @\/_license*@ and @\/_xpack@). The License API manages
-- the cluster's commercial license: install, delete, fall back to basic,
-- start a trial, and inspect trial eligibility.
--
-- * @GET /_license@ — 'GetLicenseResponse' (the current license, if any).
-- * @PUT /_license@ — 'PutLicenseBody', returns 'Acknowledged'
--   (with 'PutLicenseOptions' for the @acknowledge@ query param).
-- * @DELETE /_license@ — returns 'Acknowledged' (reverts to basic).
-- * @POST /_license/start_basic@ — 'StartBasicResponse' (with
--   'StartBasicOptions' for the @acknowledge@ query param).
-- * @POST /_license/start_trial@ — 'StartTrialResponse' (with
--   'StartTrialOptions' for the ES 8+ @type@ query param).
-- * @GET /_license/trial_status@ — 'TrialStatusResponse'.
-- * @GET /_xpack@ — 'XpackInfo' (build\/license\/features\/tagline).
--
-- The License API ships in the free (basic) X-Pack tier and is available
-- across ES7\/ES8\/ES9 with the same wire surface, which is why these types
-- live in the Common layer alongside SLM\/ILM\/Enrich. OpenSearch does not
-- implement the License API, so calls against an OpenSearch cluster will
-- fail at runtime — the types are still hosted under @Common@ to match the
-- project's SLM\/DiskUsage precedent.
--
-- Every record carries an @extras@ 'KeyMap' catch-all so unknown sibling
-- fields survive a round-trip through @encode . decode@ even when ES adds
-- new optional fields (the same strategy used by
-- "Database.Bloodhound.Internal.Versions.Common.Types.Enrich"). The
-- @*_date_in_millis@ fields are epoch-millisecond integers carried as
-- 'Integer' (unbounded, so the large epoch values never overflow).
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/licensing-apis.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.License
  ( -- * License enums
    LicenseType (..),
    licenseTypeText,
    LicenseStatus (..),
    licenseStatusText,

    -- * License object (GET value, PUT entry)
    LicenseSpec (..),
    licenseSpecUidLens,
    licenseSpecTypeLens,
    licenseSpecStatusLens,
    licenseSpecExpiryDateInMillisLens,
    licenseSpecIssueDateInMillisLens,
    licenseSpecStartDateInMillisLens,
    licenseSpecMaxNodesLens,
    licenseSpecMaxResourceUnitsLens,
    licenseSpecIssuedToLens,
    licenseSpecIssuerLens,
    licenseSpecExtrasLens,

    -- * GET /_license
    GetLicenseResponse (..),
    getLicenseResponseLicenseLens,
    getLicenseResponseExtrasLens,

    -- * PUT /_license
    PutLicenseBody (..),
    putLicenseBodyLicensesLens,
    PutLicenseOptions (..),
    defaultPutLicenseOptions,
    putLicenseOptionsParams,
    putLicenseOptionsAcknowledgeLens,

    -- * POST /_license/start_basic
    StartBasicOptions (..),
    defaultStartBasicOptions,
    startBasicOptionsParams,
    startBasicOptionsAcknowledgeLens,
    StartBasicResponse (..),
    startBasicResponseBasicWasStartedLens,
    startBasicResponseAcknowledgedLens,
    startBasicResponseExtrasLens,

    -- * POST /_license/start_trial
    StartTrialOptions (..),
    defaultStartTrialOptions,
    startTrialOptionsParams,
    startTrialOptionsTypeLens,
    StartTrialResponse (..),
    startTrialResponseTrialWasStartedLens,
    startTrialResponseAcknowledgedLens,
    startTrialResponseExtrasLens,

    -- * GET /_license/trial_status
    TrialStatusResponse (..),
    trialStatusResponseEligibleToStartTrialLens,
    trialStatusResponseExtrasLens,

    -- * GET /_xpack
    XpackInfo (..),
    xpackInfoBuildLens,
    xpackInfoLicenseLens,
    xpackInfoFeaturesLens,
    xpackInfoTaglineLens,
    xpackInfoExtrasLens,
    XpackBuild (..),
    xpackBuildHashLens,
    xpackBuildDateLens,
    xpackBuildExtrasLens,
    XpackLicense (..),
    xpackLicenseUidLens,
    xpackLicenseTypeLens,
    xpackLicenseModeLens,
    xpackLicenseStatusLens,
    xpackLicenseExtrasLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens, omitNulls)

-- | The commercial license tier. Documented wire spellings: @basic@,
-- @standard@, @gold@ (legacy), @platinum@, @enterprise@, @trial@; the
-- custom branch absorbs anything newer (ES has reshuffled tiers across
-- major versions).
data LicenseType
  = LicenseTypeBasic
  | LicenseTypeStandard
  | LicenseTypeGold
  | LicenseTypePlatinum
  | LicenseTypeEnterprise
  | LicenseTypeTrial
  | LicenseTypeCustom Text
  deriving stock (Eq, Show)

-- | The wire spelling of a 'LicenseType'.
licenseTypeText :: LicenseType -> Text
licenseTypeText = \case
  LicenseTypeBasic -> "basic"
  LicenseTypeStandard -> "standard"
  LicenseTypeGold -> "gold"
  LicenseTypePlatinum -> "platinum"
  LicenseTypeEnterprise -> "enterprise"
  LicenseTypeTrial -> "trial"
  LicenseTypeCustom t -> t

instance ToJSON LicenseType where
  toJSON = toJSON . licenseTypeText

instance FromJSON LicenseType where
  parseJSON = withText "LicenseType" $ \t -> pure $
    case t of
      "basic" -> LicenseTypeBasic
      "standard" -> LicenseTypeStandard
      "gold" -> LicenseTypeGold
      "platinum" -> LicenseTypePlatinum
      "enterprise" -> LicenseTypeEnterprise
      "trial" -> LicenseTypeTrial
      other -> LicenseTypeCustom other

-- | The status of a license as reported by ES. Documented values: @active@,
-- @invalid@, @expired@; the custom branch absorbs anything newer.
data LicenseStatus
  = LicenseStatusActive
  | LicenseStatusInvalid
  | LicenseStatusExpired
  | LicenseStatusCustom Text
  deriving stock (Eq, Show)

licenseStatusText :: LicenseStatus -> Text
licenseStatusText = \case
  LicenseStatusActive -> "active"
  LicenseStatusInvalid -> "invalid"
  LicenseStatusExpired -> "expired"
  LicenseStatusCustom t -> t

instance ToJSON LicenseStatus where
  toJSON = toJSON . licenseStatusText

instance FromJSON LicenseStatus where
  parseJSON = withText "LicenseStatus" $ \t -> pure $
    case t of
      "active" -> LicenseStatusActive
      "invalid" -> LicenseStatusInvalid
      "expired" -> LicenseStatusExpired
      other -> LicenseStatusCustom other

-- | A single license object — the value of @GET /_license@'s @license@ key
-- and an entry of the @PUT /_license@ @licenses@ array. Every field is
-- 'Maybe' so the same type tolerates both the GET shape (which carries
-- @status@, @issue_date_in_millis@, ...) and the PUT shape (which omits
-- @status@ but adds @signature@). The @signature@ and any other PUT-only /
-- undocumented sibling fields are preserved in 'lsExtras'.
data LicenseSpec = LicenseSpec
  { lsUid :: Maybe Text,
    lsType :: Maybe LicenseType,
    lsStatus :: Maybe LicenseStatus,
    -- | Epoch milliseconds.
    lsExpiryDateInMillis :: Maybe Integer,
    -- | Epoch milliseconds.
    lsIssueDateInMillis :: Maybe Integer,
    -- | Epoch milliseconds. Present for non-basic licenses.
    lsStartDateInMillis :: Maybe Integer,
    lsMaxNodes :: Maybe Int,
    -- | Platinum\/enterprise resource cap.
    lsMaxResourceUnits :: Maybe Int,
    lsIssuedTo :: Maybe Text,
    lsIssuer :: Maybe Text,
    -- | Catch-all for every other sibling field (notably the PUT-only
    -- @signature@) so decode is forward-compatible and @encode . decode@
    -- round-trips.
    lsExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

licenseKnownKeys :: [Key]
licenseKnownKeys =
  [ "uid",
    "type",
    "status",
    "expiry_date_in_millis",
    "issue_date_in_millis",
    "start_date_in_millis",
    "max_nodes",
    "max_resource_units",
    "issued_to",
    "issuer"
  ]

instance FromJSON LicenseSpec where
  parseJSON = withObject "LicenseSpec" $ \o -> do
    uid <- o .:? "uid"
    ty <- o .:? "type"
    status <- o .:? "status"
    expiry <- o .:? "expiry_date_in_millis"
    issue <- o .:? "issue_date_in_millis"
    start <- o .:? "start_date_in_millis"
    maxNodes <- o .:? "max_nodes"
    maxResourceUnits <- o .:? "max_resource_units"
    issuedTo <- o .:? "issued_to"
    issuer <- o .:? "issuer"
    let extras =
          KM.fromList $
            filter ((`notElem` licenseKnownKeys) . fst) $
              KM.toList o
    pure
      LicenseSpec
        { lsUid = uid,
          lsType = ty,
          lsStatus = status,
          lsExpiryDateInMillis = expiry,
          lsIssueDateInMillis = issue,
          lsStartDateInMillis = start,
          lsMaxNodes = maxNodes,
          lsMaxResourceUnits = maxResourceUnits,
          lsIssuedTo = issuedTo,
          lsIssuer = issuer,
          lsExtras = extras
        }

instance ToJSON LicenseSpec where
  -- 'object' (not 'omitNulls') so the @lsExtras@ catch-all survives a
  -- round-trip even when it carries a @null@ or empty-array value. The
  -- known fields are pre-filtered by 'catMaybes' (stripping 'Nothing's),
  -- so they never contribute a 'Null' here.
  toJSON LicenseSpec {..} =
    object $
      catMaybes
        [ ("uid" .=) <$> lsUid,
          ("type" .=) <$> lsType,
          ("status" .=) <$> lsStatus,
          ("expiry_date_in_millis" .=) <$> lsExpiryDateInMillis,
          ("issue_date_in_millis" .=) <$> lsIssueDateInMillis,
          ("start_date_in_millis" .=) <$> lsStartDateInMillis,
          ("max_nodes" .=) <$> lsMaxNodes,
          ("max_resource_units" .=) <$> lsMaxResourceUnits,
          ("issued_to" .=) <$> lsIssuedTo,
          ("issuer" .=) <$> lsIssuer
        ]
        <> [toPair kv | kv <- KM.toList lsExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @GET /_license@. The @license@ key holds the current
-- license (or is absent when the cluster runs without one — basic clusters
-- still report a @basic@ license object here). Unknown top-level sibling
-- keys are preserved in 'glrExtras'.
data GetLicenseResponse = GetLicenseResponse
  { glrLicense :: Maybe LicenseSpec,
    glrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

getLicenseResponseKnownKeys :: [Key]
getLicenseResponseKnownKeys = ["license"]

instance FromJSON GetLicenseResponse where
  parseJSON = withObject "GetLicenseResponse" $ \o -> do
    license <- o .:? "license"
    let extras =
          KM.fromList $
            filter ((`notElem` getLicenseResponseKnownKeys) . fst) $
              KM.toList o
    pure
      GetLicenseResponse
        { glrLicense = license,
          glrExtras = extras
        }

instance ToJSON GetLicenseResponse where
  -- 'object' (not 'omitNulls') so the @glrExtras@ catch-all survives a
  -- round-trip even when it carries a @null@.
  toJSON GetLicenseResponse {..} =
    object $
      catMaybes
        [ ("license" .=) <$> glrLicense
        ]
        <> [toPair kv | kv <- KM.toList glrExtras]
    where
      toPair (k, v) = k .= v

-- | Request body of @PUT /_license@: a @licenses@ array of 'LicenseSpec'
-- entries. ES expects exactly one entry carrying the @signature@ field
-- (kept in that entry's 'lsExtras').
newtype PutLicenseBody = PutLicenseBody
  { plbLicenses :: [LicenseSpec]
  }
  deriving stock (Eq, Show)

instance FromJSON PutLicenseBody where
  parseJSON = withObject "PutLicenseBody" $ \o ->
    PutLicenseBody <$> (fromMaybe [] <$> (o .:? "licenses"))

instance ToJSON PutLicenseBody where
  toJSON (PutLicenseBody ls) =
    object ["licenses" .= ls]

-- | URI parameters accepted by @PUT /_license@. The @acknowledge@ flag is
-- required when the new license reduces feature access relative to the
-- current one — without it ES refuses the swap and returns the features
-- to acknowledge.
data PutLicenseOptions = PutLicenseOptions
  { ploAcknowledge :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | An empty options record — encodes to no query string.
defaultPutLicenseOptions :: PutLicenseOptions
defaultPutLicenseOptions =
  PutLicenseOptions
    { ploAcknowledge = Nothing
    }

-- | Render a 'PutLicenseOptions' as a @(key, value)@ list for
-- 'withQueries'. 'Nothing' fields are omitted.
putLicenseOptionsParams :: PutLicenseOptions -> [(Text, Maybe Text)]
putLicenseOptionsParams PutLicenseOptions {..} =
  catMaybes
    [ ("acknowledge",) . Just . licenseBoolText <$> ploAcknowledge
    ]

-- | URI parameters accepted by @POST /_license/start_basic@. The
-- @acknowledge@ flag is required to accept the feature changes that
-- falling back to basic entails.
data StartBasicOptions = StartBasicOptions
  { sboAcknowledge :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultStartBasicOptions :: StartBasicOptions
defaultStartBasicOptions =
  StartBasicOptions
    { sboAcknowledge = Nothing
    }

startBasicOptionsParams :: StartBasicOptions -> [(Text, Maybe Text)]
startBasicOptionsParams StartBasicOptions {..} =
  catMaybes
    [ ("acknowledge",) . Just . licenseBoolText <$> sboAcknowledge
    ]

-- | Response body of @POST /_license/start_basic@: whether the basic
-- license was started and whether the feature changes were acknowledged.
-- On failure ES returns @basic_was_started=false@ with an @error_message@
-- in 'sbrExtras'.
data StartBasicResponse = StartBasicResponse
  { sbrBasicWasStarted :: Maybe Bool,
    sbrAcknowledged :: Maybe Bool,
    sbrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

startBasicResponseKnownKeys :: [Key]
startBasicResponseKnownKeys = ["basic_was_started", "acknowledged"]

instance FromJSON StartBasicResponse where
  parseJSON = withObject "StartBasicResponse" $ \o -> do
    basicWasStarted <- o .:? "basic_was_started"
    acknowledged <- o .:? "acknowledged"
    let extras =
          KM.fromList $
            filter ((`notElem` startBasicResponseKnownKeys) . fst) $
              KM.toList o
    pure
      StartBasicResponse
        { sbrBasicWasStarted = basicWasStarted,
          sbrAcknowledged = acknowledged,
          sbrExtras = extras
        }

instance ToJSON StartBasicResponse where
  toJSON StartBasicResponse {..} =
    object $
      catMaybes
        [ ("basic_was_started" .=) <$> sbrBasicWasStarted,
          ("acknowledged" .=) <$> sbrAcknowledged
        ]
        <> [toPair kv | kv <- KM.toList sbrExtras]
    where
      toPair (k, v) = k .= v

-- | URI parameters accepted by @POST /_license/start_trial@. The @type@
-- query selects the trial flavour (ES 8+); absent, ES defaults to a
-- standard 30-day trial.
data StartTrialOptions = StartTrialOptions
  { stoType :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultStartTrialOptions :: StartTrialOptions
defaultStartTrialOptions =
  StartTrialOptions
    { stoType = Nothing
    }

startTrialOptionsParams :: StartTrialOptions -> [(Text, Maybe Text)]
startTrialOptionsParams StartTrialOptions {..} =
  catMaybes
    [ ("type",) . Just <$> stoType
    ]

-- | Response body of @POST /_license/start_trial@: whether the trial was
-- started and whether it was acknowledged. Error details (when the trial
-- cannot be started) are carried in 'strExtras'.
data StartTrialResponse = StartTrialResponse
  { strTrialWasStarted :: Maybe Bool,
    strAcknowledged :: Maybe Bool,
    strExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

startTrialResponseKnownKeys :: [Key]
startTrialResponseKnownKeys = ["trial_was_started", "acknowledged"]

instance FromJSON StartTrialResponse where
  parseJSON = withObject "StartTrialResponse" $ \o -> do
    trialWasStarted <- o .:? "trial_was_started"
    acknowledged <- o .:? "acknowledged"
    let extras =
          KM.fromList $
            filter ((`notElem` startTrialResponseKnownKeys) . fst) $
              KM.toList o
    pure
      StartTrialResponse
        { strTrialWasStarted = trialWasStarted,
          strAcknowledged = acknowledged,
          strExtras = extras
        }

instance ToJSON StartTrialResponse where
  toJSON StartTrialResponse {..} =
    object $
      catMaybes
        [ ("trial_was_started" .=) <$> strTrialWasStarted,
          ("acknowledged" .=) <$> strAcknowledged
        ]
        <> [toPair kv | kv <- KM.toList strExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @GET /_license/trial_status@: whether the cluster is
-- eligible to start a trial. When ineligible, ES reports the reason via
-- extra keys (preserved in 'tsrExtras').
data TrialStatusResponse = TrialStatusResponse
  { tsrEligibleToStartTrial :: Maybe Bool,
    tsrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

trialStatusResponseKnownKeys :: [Key]
trialStatusResponseKnownKeys = ["eligible_to_start_trial"]

instance FromJSON TrialStatusResponse where
  parseJSON = withObject "TrialStatusResponse" $ \o -> do
    eligible <- o .:? "eligible_to_start_trial"
    let extras =
          KM.fromList $
            filter ((`notElem` trialStatusResponseKnownKeys) . fst) $
              KM.toList o
    pure
      TrialStatusResponse
        { tsrEligibleToStartTrial = eligible,
          tsrExtras = extras
        }

instance ToJSON TrialStatusResponse where
  toJSON TrialStatusResponse {..} =
    object $
      catMaybes
        [ ("eligible_to_start_trial" .=) <$> tsrEligibleToStartTrial
        ]
        <> [toPair kv | kv <- KM.toList tsrExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @GET /_xpack@: X-Pack build\/license\/features info.
-- The @features@ blob is carried as an opaque 'Value' because the set of
-- feature keys varies across ES7\/8\/9 (ES 8 reshuffled the features map).
-- Unknown top-level sibling keys are preserved in 'xiExtras'.
data XpackInfo = XpackInfo
  { xiBuild :: Maybe XpackBuild,
    xiLicense :: Maybe XpackLicense,
    xiFeatures :: Maybe Value,
    xiTagline :: Maybe Text,
    xiExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

xpackInfoKnownKeys :: [Key]
xpackInfoKnownKeys = ["build", "license", "features", "tagline"]

instance FromJSON XpackInfo where
  parseJSON = withObject "XpackInfo" $ \o -> do
    build <- o .:? "build"
    license <- o .:? "license"
    features <- o .:? "features"
    tagline <- o .:? "tagline"
    let extras =
          KM.fromList $
            filter ((`notElem` xpackInfoKnownKeys) . fst) $
              KM.toList o
    pure
      XpackInfo
        { xiBuild = build,
          xiLicense = license,
          xiFeatures = features,
          xiTagline = tagline,
          xiExtras = extras
        }

instance ToJSON XpackInfo where
  toJSON XpackInfo {..} =
    -- 'object' (not 'omitNulls') so the @xiExtras@ catch-all survives a
    -- round-trip even when it carries a @null@ or empty-array value —
    -- 'omitNulls' would drop those. The known fields are pre-filtered by
    -- 'catMaybes' (stripping 'Nothing's), so they never contribute a
    -- 'Null' here.
    object $
      catMaybes
        [ ("build" .=) <$> xiBuild,
          ("license" .=) <$> xiLicense,
          ("features" .=) <$> xiFeatures,
          ("tagline" .=) <$> xiTagline
        ]
        <> [toPair kv | kv <- KM.toList xiExtras]
    where
      toPair (k, v) = k .= v

-- | The @build@ sub-object of 'XpackInfo'.
data XpackBuild = XpackBuild
  { xbHash :: Maybe Text,
    xbDate :: Maybe Text,
    xbExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

xpackBuildKnownKeys :: [Key]
xpackBuildKnownKeys = ["hash", "date"]

instance FromJSON XpackBuild where
  parseJSON = withObject "XpackBuild" $ \o -> do
    hash <- o .:? "hash"
    date <- o .:? "date"
    let extras =
          KM.fromList $
            filter ((`notElem` xpackBuildKnownKeys) . fst) $
              KM.toList o
    pure
      XpackBuild
        { xbHash = hash,
          xbDate = date,
          xbExtras = extras
        }

instance ToJSON XpackBuild where
  toJSON XpackBuild {..} =
    -- 'object' (not 'omitNulls') so the @xbExtras@ catch-all survives a
    -- round-trip even when it carries a @null@ or empty-array value. The
    -- known fields are pre-filtered by 'catMaybes' (stripping 'Nothing's).
    object $
      catMaybes
        [ ("hash" .=) <$> xbHash,
          ("date" .=) <$> xbDate
        ]
        <> [toPair kv | kv <- KM.toList xbExtras]
    where
      toPair (k, v) = k .= v

-- | The @license@ sub-object of 'XpackInfo'. Note this is a different,
-- slimmer shape than 'LicenseSpec': it carries @mode@ (the effective tier,
-- e.g. @basic@) rather than @type@, and no dates. The fields are typed as
-- bare 'Text' here (not 'LicenseType') because @mode@ can carry values
-- like @missing@ that are not license tiers.
data XpackLicense = XpackLicense
  { xlUid :: Maybe Text,
    xlType :: Maybe Text,
    xlMode :: Maybe Text,
    xlStatus :: Maybe Text,
    xlExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

xpackLicenseKnownKeys :: [Key]
xpackLicenseKnownKeys = ["uid", "type", "mode", "status"]

instance FromJSON XpackLicense where
  parseJSON = withObject "XpackLicense" $ \o -> do
    uid <- o .:? "uid"
    ty <- o .:? "type"
    mode <- o .:? "mode"
    status <- o .:? "status"
    let extras =
          KM.fromList $
            filter ((`notElem` xpackLicenseKnownKeys) . fst) $
              KM.toList o
    pure
      XpackLicense
        { xlUid = uid,
          xlType = ty,
          xlMode = mode,
          xlStatus = status,
          xlExtras = extras
        }

instance ToJSON XpackLicense where
  toJSON XpackLicense {..} =
    -- 'object' (not 'omitNulls') so the @xlExtras@ catch-all survives a
    -- round-trip even when it carries a @null@ or empty-array value. The
    -- known fields are pre-filtered by 'catMaybes' (stripping 'Nothing's).
    object $
      catMaybes
        [ ("uid" .=) <$> xlUid,
          ("type" .=) <$> xlType,
          ("mode" .=) <$> xlMode,
          ("status" .=) <$> xlStatus
        ]
        <> [toPair kv | kv <- KM.toList xlExtras]
    where
      toPair (k, v) = k .= v

-- | Render a 'Bool' as the @true@\/@false@ string ES expects in query
-- parameters.
licenseBoolText :: Bool -> Text
licenseBoolText True = "true"
licenseBoolText False = "false"

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

licenseSpecUidLens :: Lens' LicenseSpec (Maybe Text)
licenseSpecUidLens =
  lens lsUid (\x y -> x {lsUid = y})

licenseSpecTypeLens :: Lens' LicenseSpec (Maybe LicenseType)
licenseSpecTypeLens =
  lens lsType (\x y -> x {lsType = y})

licenseSpecStatusLens :: Lens' LicenseSpec (Maybe LicenseStatus)
licenseSpecStatusLens =
  lens lsStatus (\x y -> x {lsStatus = y})

licenseSpecExpiryDateInMillisLens :: Lens' LicenseSpec (Maybe Integer)
licenseSpecExpiryDateInMillisLens =
  lens lsExpiryDateInMillis (\x y -> x {lsExpiryDateInMillis = y})

licenseSpecIssueDateInMillisLens :: Lens' LicenseSpec (Maybe Integer)
licenseSpecIssueDateInMillisLens =
  lens lsIssueDateInMillis (\x y -> x {lsIssueDateInMillis = y})

licenseSpecStartDateInMillisLens :: Lens' LicenseSpec (Maybe Integer)
licenseSpecStartDateInMillisLens =
  lens lsStartDateInMillis (\x y -> x {lsStartDateInMillis = y})

licenseSpecMaxNodesLens :: Lens' LicenseSpec (Maybe Int)
licenseSpecMaxNodesLens =
  lens lsMaxNodes (\x y -> x {lsMaxNodes = y})

licenseSpecMaxResourceUnitsLens :: Lens' LicenseSpec (Maybe Int)
licenseSpecMaxResourceUnitsLens =
  lens lsMaxResourceUnits (\x y -> x {lsMaxResourceUnits = y})

licenseSpecIssuedToLens :: Lens' LicenseSpec (Maybe Text)
licenseSpecIssuedToLens =
  lens lsIssuedTo (\x y -> x {lsIssuedTo = y})

licenseSpecIssuerLens :: Lens' LicenseSpec (Maybe Text)
licenseSpecIssuerLens =
  lens lsIssuer (\x y -> x {lsIssuer = y})

licenseSpecExtrasLens :: Lens' LicenseSpec (KeyMap Value)
licenseSpecExtrasLens =
  lens lsExtras (\x y -> x {lsExtras = y})

getLicenseResponseLicenseLens ::
  Lens' GetLicenseResponse (Maybe LicenseSpec)
getLicenseResponseLicenseLens =
  lens glrLicense (\x y -> x {glrLicense = y})

getLicenseResponseExtrasLens ::
  Lens' GetLicenseResponse (KeyMap Value)
getLicenseResponseExtrasLens =
  lens glrExtras (\x y -> x {glrExtras = y})

putLicenseBodyLicensesLens :: Lens' PutLicenseBody [LicenseSpec]
putLicenseBodyLicensesLens =
  lens plbLicenses (\x y -> x {plbLicenses = y})

putLicenseOptionsAcknowledgeLens ::
  Lens' PutLicenseOptions (Maybe Bool)
putLicenseOptionsAcknowledgeLens =
  lens ploAcknowledge (\x y -> x {ploAcknowledge = y})

startBasicOptionsAcknowledgeLens ::
  Lens' StartBasicOptions (Maybe Bool)
startBasicOptionsAcknowledgeLens =
  lens sboAcknowledge (\x y -> x {sboAcknowledge = y})

startBasicResponseBasicWasStartedLens ::
  Lens' StartBasicResponse (Maybe Bool)
startBasicResponseBasicWasStartedLens =
  lens sbrBasicWasStarted (\x y -> x {sbrBasicWasStarted = y})

startBasicResponseAcknowledgedLens ::
  Lens' StartBasicResponse (Maybe Bool)
startBasicResponseAcknowledgedLens =
  lens sbrAcknowledged (\x y -> x {sbrAcknowledged = y})

startBasicResponseExtrasLens ::
  Lens' StartBasicResponse (KeyMap Value)
startBasicResponseExtrasLens =
  lens sbrExtras (\x y -> x {sbrExtras = y})

startTrialOptionsTypeLens :: Lens' StartTrialOptions (Maybe Text)
startTrialOptionsTypeLens =
  lens stoType (\x y -> x {stoType = y})

startTrialResponseTrialWasStartedLens ::
  Lens' StartTrialResponse (Maybe Bool)
startTrialResponseTrialWasStartedLens =
  lens strTrialWasStarted (\x y -> x {strTrialWasStarted = y})

startTrialResponseAcknowledgedLens ::
  Lens' StartTrialResponse (Maybe Bool)
startTrialResponseAcknowledgedLens =
  lens strAcknowledged (\x y -> x {strAcknowledged = y})

startTrialResponseExtrasLens ::
  Lens' StartTrialResponse (KeyMap Value)
startTrialResponseExtrasLens =
  lens strExtras (\x y -> x {strExtras = y})

trialStatusResponseEligibleToStartTrialLens ::
  Lens' TrialStatusResponse (Maybe Bool)
trialStatusResponseEligibleToStartTrialLens =
  lens tsrEligibleToStartTrial (\x y -> x {tsrEligibleToStartTrial = y})

trialStatusResponseExtrasLens ::
  Lens' TrialStatusResponse (KeyMap Value)
trialStatusResponseExtrasLens =
  lens tsrExtras (\x y -> x {tsrExtras = y})

xpackInfoBuildLens :: Lens' XpackInfo (Maybe XpackBuild)
xpackInfoBuildLens =
  lens xiBuild (\x y -> x {xiBuild = y})

xpackInfoLicenseLens :: Lens' XpackInfo (Maybe XpackLicense)
xpackInfoLicenseLens =
  lens xiLicense (\x y -> x {xiLicense = y})

xpackInfoFeaturesLens :: Lens' XpackInfo (Maybe Value)
xpackInfoFeaturesLens =
  lens xiFeatures (\x y -> x {xiFeatures = y})

xpackInfoTaglineLens :: Lens' XpackInfo (Maybe Text)
xpackInfoTaglineLens =
  lens xiTagline (\x y -> x {xiTagline = y})

xpackInfoExtrasLens :: Lens' XpackInfo (KeyMap Value)
xpackInfoExtrasLens =
  lens xiExtras (\x y -> x {xiExtras = y})

xpackBuildHashLens :: Lens' XpackBuild (Maybe Text)
xpackBuildHashLens =
  lens xbHash (\x y -> x {xbHash = y})

xpackBuildDateLens :: Lens' XpackBuild (Maybe Text)
xpackBuildDateLens =
  lens xbDate (\x y -> x {xbDate = y})

xpackBuildExtrasLens :: Lens' XpackBuild (KeyMap Value)
xpackBuildExtrasLens =
  lens xbExtras (\x y -> x {xbExtras = y})

xpackLicenseUidLens :: Lens' XpackLicense (Maybe Text)
xpackLicenseUidLens =
  lens xlUid (\x y -> x {xlUid = y})

xpackLicenseTypeLens :: Lens' XpackLicense (Maybe Text)
xpackLicenseTypeLens =
  lens xlType (\x y -> x {xlType = y})

xpackLicenseModeLens :: Lens' XpackLicense (Maybe Text)
xpackLicenseModeLens =
  lens xlMode (\x y -> x {xlMode = y})

xpackLicenseStatusLens :: Lens' XpackLicense (Maybe Text)
xpackLicenseStatusLens =
  lens xlStatus (\x y -> x {xlStatus = y})

xpackLicenseExtrasLens :: Lens' XpackLicense (KeyMap Value)
xpackLicenseExtrasLens =
  lens xlExtras (\x y -> x {xlExtras = y})
