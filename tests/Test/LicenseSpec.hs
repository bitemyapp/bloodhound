{-# LANGUAGE OverloadedStrings #-}

module Test.LicenseSpec (spec) where

import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy.Char8 qualified as LBS
import TestsUtils.Import
import Prelude

-- | A fully-populated platinum license object matching the documented ES
-- 7.17 @GET /_license@ shape. The ISO @issue_date@ sibling is deliberately
-- left unknown so the @lsExtras@ catch-all preserves it.
samplePlatinumLicenseBytes :: LBS.ByteString
samplePlatinumLicenseBytes =
  "{\
  \  \"uid\": \"cbff45e7-c553-41f7-ae28-66cccccccccc\",\
  \  \"type\": \"platinum\",\
  \  \"status\": \"active\",\
  \  \"expiry_date_in_millis\": 1570233600000,\
  \  \"issue_date_in_millis\": 1537958400000,\
  \  \"start_date_in_millis\": 1538390400000,\
  \  \"max_nodes\": 100,\
  \  \"max_resource_units\": 100,\
  \  \"issued_to\": \"Test Org\",\
  \  \"issuer\": \"Web Form\",\
  \  \"issue_date\": \"2018-09-26T00:00:00.000Z\"\
  \}"

-- | A minimal basic license object.
sampleBasicLicenseBytes :: LBS.ByteString
sampleBasicLicenseBytes =
  "{\
  \  \"uid\": \"0a1b2c3d-xxxx-xxxx-xxxx-xxxxxxxxxxxx\",\
  \  \"type\": \"basic\",\
  \  \"status\": \"active\"\
  \}"

-- | @GET /_license@ response wrapping a license object.
sampleGetLicenseResponseBytes :: LBS.ByteString
sampleGetLicenseResponseBytes =
  "{\
  \  \"license\": {\
  \    \"uid\": \"0a1b2c3d-xxxx-xxxx-xxxx-xxxxxxxxxxxx\",\
  \    \"type\": \"basic\",\
  \    \"status\": \"active\"\
  \  }\
  \}"

-- | A @POST /_license/start_basic@ success response.
sampleStartBasicOkBytes :: LBS.ByteString
sampleStartBasicOkBytes =
  "{\
  \  \"basic_was_started\": true,\
  \  \"acknowledged\": true\
  \}"

-- | A @POST /_license/start_basic@ failure response carrying an
-- @error_message@ in the extras catch-all.
sampleStartBasicErrBytes :: LBS.ByteString
sampleStartBasicErrBytes =
  "{\
  \  \"acknowledged\": false,\
  \  \"basic_was_started\": false,\
  \  \"error_message\": \"Features are not ready to be downgraded.\"\
  \}"

-- | A @POST /_license/start_trial@ success response.
sampleStartTrialOkBytes :: LBS.ByteString
sampleStartTrialOkBytes =
  "{\
  \  \"trial_was_started\": true,\
  \  \"acknowledged\": true\
  \}"

-- | A @GET /_license/trial_status@ response.
sampleTrialStatusBytes :: LBS.ByteString
sampleTrialStatusBytes =
  "{\
  \  \"eligible_to_start_trial\": true\
  \}"

-- | A @GET /_xpack@ response.
sampleXpackInfoBytes :: LBS.ByteString
sampleXpackInfoBytes =
  "{\
  \  \"build\": {\
  \    \"hash\": \"abcdef0\",\
  \    \"date\": \"2024-01-01T00:00:00.000Z\"\
  \  },\
  \  \"license\": {\
  \    \"uid\": \"0a1b2c3d-xxxx-xxxx-xxxx-xxxxxxxxxxxx\",\
  \    \"type\": \"basic\",\
  \    \"mode\": \"basic\",\
  \    \"status\": \"active\"\
  \  },\
  \  \"features\": {\
  \    \"sql\": {\"available\": true, \"enabled\": true},\
  \    \"security\": {\"available\": true, \"enabled\": true}\
  \  },\
  \  \"tagline\": \"\\\"You know, for X\\\"\"\
  \}"

spec :: Spec
spec = describe "License API" $ do
  describe "LicenseType JSON" $ do
    it "spells the documented tiers via licenseTypeText" $ do
      licenseTypeText LicenseTypeBasic `shouldBe` "basic"
      licenseTypeText LicenseTypeStandard `shouldBe` "standard"
      licenseTypeText LicenseTypeGold `shouldBe` "gold"
      licenseTypeText LicenseTypePlatinum `shouldBe` "platinum"
      licenseTypeText LicenseTypeEnterprise `shouldBe` "enterprise"
      licenseTypeText LicenseTypeTrial `shouldBe` "trial"

    it "round-trips a documented tier" $ do
      encode LicenseTypePlatinum `shouldBe` "\"platinum\""
      decode "\"gold\"" `shouldBe` Just LicenseTypeGold

    it "absorbs an unknown tier into the Custom branch" $ do
      let Just (LicenseTypeCustom t) = decode "\"future-tier\"" :: Maybe LicenseType
      t `shouldBe` "future-tier"

  describe "LicenseStatus JSON" $ do
    it "spells the documented statuses" $ do
      licenseStatusText LicenseStatusActive `shouldBe` "active"
      licenseStatusText LicenseStatusInvalid `shouldBe` "invalid"
      licenseStatusText LicenseStatusExpired `shouldBe` "expired"

    it "round-trips a documented status" $ do
      encode LicenseStatusExpired `shouldBe` "\"expired\""
      decode "\"active\"" `shouldBe` Just LicenseStatusActive

    it "absorbs an unknown status into the Custom branch" $ do
      let Just (LicenseStatusCustom t) = decode "\"pending\"" :: Maybe LicenseStatus
      t `shouldBe` "pending"

  describe "LicenseSpec JSON" $ do
    it "decodes a fully-populated platinum license" $ do
      let Just decoded = decode samplePlatinumLicenseBytes :: Maybe LicenseSpec
      lsUid decoded `shouldBe` Just "cbff45e7-c553-41f7-ae28-66cccccccccc"
      lsType decoded `shouldBe` Just LicenseTypePlatinum
      lsStatus decoded `shouldBe` Just LicenseStatusActive
      lsExpiryDateInMillis decoded `shouldBe` Just 1570233600000
      lsIssueDateInMillis decoded `shouldBe` Just 1537958400000
      lsStartDateInMillis decoded `shouldBe` Just 1538390400000
      lsMaxNodes decoded `shouldBe` Just 100
      lsMaxResourceUnits decoded `shouldBe` Just 100
      lsIssuedTo decoded `shouldBe` Just "Test Org"
      lsIssuer decoded `shouldBe` Just "Web Form"
      -- The unknown @issue_date@ sibling survives in extras.
      KM.lookup "issue_date" (lsExtras decoded) `shouldSatisfy` isJust

    it "decodes a minimal basic license with everything optional as Nothing" $ do
      let Just decoded = decode sampleBasicLicenseBytes :: Maybe LicenseSpec
      lsType decoded `shouldBe` Just LicenseTypeBasic
      lsExpiryDateInMillis decoded `shouldBe` Nothing
      lsMaxNodes decoded `shouldBe` Nothing
      lsExtras decoded `shouldBe` KM.empty

    it "decodes an empty object to all-Nothing fields" $ do
      let Just decoded = decode "{}" :: Maybe LicenseSpec
      lsUid decoded `shouldBe` Nothing
      lsExtras decoded `shouldBe` KM.empty

    it "preserves unknown fields through encode . decode" $ do
      let Just decoded = decode samplePlatinumLicenseBytes :: Maybe LicenseSpec
          Just roundTripped = decode (encode decoded) :: Maybe LicenseSpec
      lsType roundTripped `shouldBe` Just LicenseTypePlatinum
      lsMaxNodes roundTripped `shouldBe` Just 100
      KM.lookup "issue_date" (lsExtras roundTripped) `shouldSatisfy` isJust

  describe "GetLicenseResponse JSON" $ do
    it "decodes a wrapped license object" $ do
      let Just decoded = decode sampleGetLicenseResponseBytes :: Maybe GetLicenseResponse
      glrLicense decoded `shouldSatisfy` isJust
      let Just lic = glrLicense decoded
      lsType lic `shouldBe` Just LicenseTypeBasic
      glrExtras decoded `shouldBe` KM.empty

    it "decodes an empty object (no license) to Nothing" $ do
      let Just decoded = decode "{}" :: Maybe GetLicenseResponse
      glrLicense decoded `shouldBe` Nothing

  describe "StartBasicResponse JSON" $ do
    it "decodes a success body" $ do
      let Just decoded = decode sampleStartBasicOkBytes :: Maybe StartBasicResponse
      sbrBasicWasStarted decoded `shouldBe` Just True
      sbrAcknowledged decoded `shouldBe` Just True

    it "preserves error_message in extras on failure" $ do
      let Just decoded = decode sampleStartBasicErrBytes :: Maybe StartBasicResponse
      sbrBasicWasStarted decoded `shouldBe` Just False
      KM.lookup "error_message" (sbrExtras decoded) `shouldSatisfy` isJust

  describe "StartTrialResponse JSON" $ do
    it "decodes a success body" $ do
      let Just decoded = decode sampleStartTrialOkBytes :: Maybe StartTrialResponse
      strTrialWasStarted decoded `shouldBe` Just True
      strAcknowledged decoded `shouldBe` Just True

  describe "TrialStatusResponse JSON" $ do
    it "decodes eligibility" $ do
      let Just decoded = decode sampleTrialStatusBytes :: Maybe TrialStatusResponse
      tsrEligibleToStartTrial decoded `shouldBe` Just True
      tsrExtras decoded `shouldBe` KM.empty

  describe "XpackInfo JSON" $ do
    it "decodes build/license/features/tagline" $ do
      let Just decoded = decode sampleXpackInfoBytes :: Maybe XpackInfo
      xbHash <$> xiBuild decoded `shouldBe` Just (Just "abcdef0")
      xlMode <$> xiLicense decoded `shouldBe` Just (Just "basic")
      xiTagline decoded `shouldBe` Just "\"You know, for X\""
      -- @features@ is carried as an opaque Value.
      xiFeatures decoded `shouldSatisfy` isJust

    it "preserves unknown top-level fields through encode . decode" $ do
      let Just decoded = decode sampleXpackInfoBytes :: Maybe XpackInfo
          Just roundTripped = decode (encode decoded) :: Maybe XpackInfo
      xlStatus <$> xiLicense roundTripped `shouldBe` Just (Just "active")
      xiTagline roundTripped `shouldBe` Just "\"You know, for X\""

    it "preserves a null/empty-array unknown sibling in extras through encode . decode" $ do
      -- 'omitNulls' would drop these; the @extras@ catch-all must keep
      -- them so @encode . decode@ round-trips verbatim.
      let bytes =
            "{\
            \  \"license\": {\"mode\": \"basic\"},\
            \  \"future_field\": null,\
            \  \"empty_list\": []\
            \}"
          Just decoded = decode bytes :: Maybe XpackInfo
          Just roundTripped = decode (encode decoded) :: Maybe XpackInfo
      KM.lookup "future_field" (xiExtras roundTripped) `shouldBe` Just Null
      KM.lookup "empty_list" (xiExtras roundTripped) `shouldSatisfy` isJust

  describe "PutLicenseBody JSON" $ do
    it "encodes a licenses array and round-trips" $ do
      let Just lic = decode sampleBasicLicenseBytes :: Maybe LicenseSpec
          body = PutLicenseBody [lic]
      let Just decoded = decode (encode body) :: Maybe PutLicenseBody
      length (plbLicenses decoded) `shouldBe` 1

  describe "PutLicenseOptions params" $ do
    it "default options render no query string" $ do
      putLicenseOptionsParams defaultPutLicenseOptions `shouldBe` []

    it "acknowledge=True renders 'true'" $ do
      let opts = defaultPutLicenseOptions {ploAcknowledge = Just True}
      putLicenseOptionsParams opts `shouldBe` [("acknowledge", Just "true")]

  describe "StartBasicOptions params" $ do
    it "default options render no query string" $ do
      startBasicOptionsParams defaultStartBasicOptions `shouldBe` []

    it "acknowledge=False renders 'false'" $ do
      let opts = defaultStartBasicOptions {sboAcknowledge = Just False}
      startBasicOptionsParams opts `shouldBe` [("acknowledge", Just "false")]

  describe "StartTrialOptions params" $ do
    it "default options render no query string" $ do
      startTrialOptionsParams defaultStartTrialOptions `shouldBe` []

    it "type renders verbatim" $ do
      let opts = defaultStartTrialOptions {stoType = Just "trial"}
      startTrialOptionsParams opts `shouldBe` [("type", Just "trial")]

  describe "endpoint shapes" $ do
    it "getLicense is a GET /_license with no body/queries" $ do
      let req = getLicense
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_license"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      bhRequestBody req `shouldBe` Nothing

    it "putLicense is a PUT /_license wrapping the spec in a licenses array" $ do
      let Just lic = decode samplePlatinumLicenseBytes :: Maybe LicenseSpec
          req = putLicense lic
      bhRequestMethod req `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_license"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      bhRequestBody req `shouldBe` Just (encode (PutLicenseBody [lic]))

    it "putLicenseWith forwards the acknowledge query" $ do
      let Just lic = decode samplePlatinumLicenseBytes :: Maybe LicenseSpec
          opts = defaultPutLicenseOptions {ploAcknowledge = Just True}
          req = putLicenseWith (PutLicenseBody [lic]) opts
      bhRequestMethod req `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_license"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("acknowledge", Just "true")]

    it "deleteLicense is a DELETE /_license with no body" $ do
      let req = deleteLicense
      bhRequestMethod req `shouldBe` "DELETE"
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_license"]
      bhRequestBody req `shouldBe` Nothing

    it "startBasic is a POST /_license/start_basic with empty body" $ do
      let req = startBasic
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_license", "start_basic"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      bhRequestBody req `shouldBe` Just ""

    it "startBasicWith forwards the acknowledge query" $ do
      let opts = defaultStartBasicOptions {sboAcknowledge = Just True}
          req = startBasicWith opts
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_license", "start_basic"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("acknowledge", Just "true")]

    it "startTrial is a POST /_license/start_trial with empty body" $ do
      let req = startTrial
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_license", "start_trial"]
      bhRequestBody req `shouldBe` Just ""

    it "startTrialWith forwards the type query" $ do
      let opts = defaultStartTrialOptions {stoType = Just "trial"}
          req = startTrialWith opts
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_license", "start_trial"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("type", Just "trial")]

    it "getTrialStatus is a GET /_license/trial_status" $ do
      let req = getTrialStatus
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_license", "trial_status"]
      bhRequestBody req `shouldBe` Nothing

    it "getXpack is a GET /_xpack" $ do
      let req = getXpack
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_xpack"]
      bhRequestBody req `shouldBe` Nothing
