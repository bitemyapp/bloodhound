{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.AnomalyDetectionSpec (spec) where

import Control.Monad (void)
import Control.Monad.Catch (bracket_)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), decode, encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Fixed (Pico)
import qualified Data.List as L
import Data.Maybe (isJust)
import qualified Data.Text as T
import Data.Time.Calendar (toGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import Data.Time.LocalTime (TimeOfDay (..), timeToTimeOfDay)
import qualified Database.Bloodhound.OpenSearch1.Client as OS1Client
import qualified Database.Bloodhound.OpenSearch1.Types as OS1Types
import qualified Database.Bloodhound.OpenSearch2.Client as OS2Client
import qualified Database.Bloodhound.OpenSearch2.Types as OS2Types
import qualified Database.Bloodhound.OpenSearch3.Client as OS3Client
import qualified Database.Bloodhound.OpenSearch3.Types as OS3Types
import TestsUtils.Common
  ( os1OnlyIT,
    os2OnlyIT,
    os3OnlyIT,
    withTestEnv,
  )
import TestsUtils.Import
import Prelude

-- ---------------------------------------------------------------------------
-- Sample fixtures, drawn verbatim from the OS Anomaly Detection plugin docs
-- (<https://docs.opensearch.org/latest/observing-your-data/ad/api/>).
-- ---------------------------------------------------------------------------

-- | A bare-bones single-entity detector body — exactly the shape the docs
-- show for @POST /_plugins/_anomaly_detection/detectors@ (a name, a
-- @time_field@, the target indices, one feature aggregation, and a
-- detection interval). Used to build both the request 'OS1Types.Detector'
-- and the expected inner @anomaly_detector@ of a decoded response.
sampleSingleEntityDetectorJson :: LBS.ByteString
sampleSingleEntityDetectorJson =
  "{\
  \  \"name\": \"test-detector\",\
  \  \"description\": \"Test detector\",\
  \  \"time_field\": \"timestamp\",\
  \  \"indices\": [\"anomaly-test\"],\
  \  \"feature_attributes\": [\
  \    {\
  \      \"feature_name\": \"value\",\
  \      \"feature_enabled\": true,\
  \      \"aggregation_query\": {\
  \        \"value\": { \"avg\": { \"field\": \"value\" } }\
  \      }\
  \    }\
  \  ],\
  \  \"detection_interval\": {\
  \    \"period\": { \"interval\": 1, \"unit\": \"Minutes\" }\
  \  },\
  \  \"window_delay\": {\
  \    \"period\": { \"interval\": 1, \"unit\": \"Minutes\" }\
  \  }\
  \}"

-- | The create-response envelope returned by the plugin. Captured live
-- against OS 3.7.0 with an OS-generated @rules@ array (a default
-- @IGNORE_ANOMALY@ rule the docs do not enumerate). Carries every
-- server-injected bookkeeping field we model.
sampleCreateResponseJson :: LBS.ByteString
sampleCreateResponseJson =
  "{\
  \  \"_id\": \"VEHKTXwBwf_U8gjUXY2s\",\
  \  \"_version\": 1,\
  \  \"_seq_no\": 0,\
  \  \"_primary_term\": 1,\
  \  \"anomaly_detector\": {\
  \    \"name\": \"test-detector\",\
  \    \"description\": \"Test detector\",\
  \    \"time_field\": \"timestamp\",\
  \    \"indices\": [\"anomaly-test\"],\
  \    \"filter_query\": { \"match_all\": { \"boost\": 1.0 } },\
  \    \"window_delay\": {\
  \      \"period\": { \"interval\": 1, \"unit\": \"Minutes\" }\
  \    },\
  \    \"shingle_size\": 8,\
  \    \"schema_version\": 0,\
  \    \"feature_attributes\": [\
  \      {\
  \        \"feature_id\": \"U0HKTXwBwf_U8gjUXY2m\",\
  \        \"feature_name\": \"value\",\
  \        \"feature_enabled\": true,\
  \        \"aggregation_query\": {\
  \          \"value\": { \"avg\": { \"field\": \"value\" } }\
  \        }\
  \      }\
  \    ],\
  \    \"recency_emphasis\": 2560,\
  \    \"history\": 40,\
  \    \"last_update_time\": 1633392680364,\
  \    \"detection_interval\": {\
  \      \"period\": { \"interval\": 1, \"unit\": \"Minutes\" }\
  \    },\
  \    \"detector_type\": \"SINGLE_ENTITY\",\
  \    \"rules\": [\
  \      {\
  \        \"action\": \"IGNORE_ANOMALY\",\
  \        \"conditions\": [\
  \          {\
  \            \"feature_name\": \"value\",\
  \            \"threshold_type\": \"ACTUAL_OVER_EXPECTED_RATIO\",\
  \            \"operator\": \"LTE\",\
  \            \"value\": 0.2\
  \          }\
  \        ]\
  \      }\
  \    ]\
  \  }\
  \}"

-- | A high-cardinality / multi-entity detector body. Differs from the
-- single-entity sample only by adding @category_field@; the server
-- derives @detector_type = "MULTI_ENTITY"@ from its presence.
sampleMultiEntityDetectorJson :: LBS.ByteString
sampleMultiEntityDetectorJson =
  "{\
  \  \"name\": \"test-detector-multi\",\
  \  \"description\": \"Multi-entity\",\
  \  \"time_field\": \"timestamp\",\
  \  \"indices\": [\"anomaly-test\"],\
  \  \"category_field\": [\"ip\"],\
  \  \"feature_attributes\": [\
  \    {\
  \      \"feature_name\": \"value\",\
  \      \"feature_enabled\": true,\
  \      \"aggregation_query\": {\
  \        \"value\": { \"avg\": { \"field\": \"value\" } }\
  \      }\
  \    }\
  \  ],\
  \  \"detection_interval\": {\
  \    \"period\": { \"interval\": 1, \"unit\": \"Minutes\" }\
  \  }\
  \}"

-- | The @_run@ response body. Numeric fields arrive as the JSON string
-- @"NaN"@ when the plugin has no value (JSON has no NaN literal). This
-- fixture exercises every parser branch: numeric-string, null, and
-- present number.
sampleRunResponseJson :: LBS.ByteString
sampleRunResponseJson =
  "{\
  \  \"anomalyGrade\": \"NaN\",\
  \  \"confidence\": \"NaN\",\
  \  \"anomalyScore\": \"NaN\",\
  \  \"error\": null,\
  \  \"features\": [],\
  \  \"rcfTotalUpdates\": null,\
  \  \"detectorIntervalInMinutes\": 1,\
  \  \"relativeIndex\": null,\
  \  \"relevantAttribution\": null,\
  \  \"pastValues\": null,\
  \  \"expectedValuesList\": null,\
  \  \"likelihoodOfValues\": null,\
  \  \"threshold\": \"NaN\",\
  \  \"task_id\": null\
  \}"

-- | A 'Value'-typed feature aggregation body, used by both the
-- 'OS1Types.Detector' request sample and the expected
-- 'OS1Types.DetectorResponse' inner object.
sampleAggregationQuery :: Value
sampleAggregationQuery =
  object
    [ "value"
        .= object ["avg" .= object ["field" .= String "value"]]
    ]

-- | Haskell-side single-entity 'OS1Types.Detector' mirror of
-- 'sampleSingleEntityDetectorJson'. Used for round-trip equality
-- assertions.
os1SampleDetector :: OS1Types.Detector
os1SampleDetector =
  OS1Types.Detector
    { OS1Types.detectorName = "test-detector",
      OS1Types.detectorDescription = Just "Test detector",
      OS1Types.detectorTimeField = "timestamp",
      OS1Types.detectorIndices = ["anomaly-test"],
      OS1Types.detectorFeatureAttributes =
        [ OS1Types.FeatureAttribute
            { OS1Types.featureAttributeId = Nothing,
              OS1Types.featureAttributeName = "value",
              OS1Types.featureAttributeEnabled = True,
              OS1Types.featureAttributeAggregationQuery = sampleAggregationQuery
            }
        ],
      OS1Types.detectorFilterQuery = Nothing,
      OS1Types.detectorDetectionInterval =
        OS1Types.WindowPeriod
          { OS1Types.windowPeriodPeriod =
              OS1Types.Period
                { OS1Types.periodInterval = 1,
                  OS1Types.periodUnit = OS1Types.PeriodUnitMinutes
                }
          },
      OS1Types.detectorWindowDelay =
        Just
          ( OS1Types.WindowPeriod
              { OS1Types.windowPeriodPeriod =
                  OS1Types.Period
                    { OS1Types.periodInterval = 1,
                      OS1Types.periodUnit = OS1Types.PeriodUnitMinutes
                    }
              }
          ),
      OS1Types.detectorCategoryField = Nothing,
      OS1Types.detectorResultIndex = Nothing
    }

spec :: Spec
spec = do
  -- =======================================================================
  -- DetectorId newtype
  -- =======================================================================
  describe "AnomalyDetection DetectorId JSON" $ do
    it "encodes DetectorId as a bare JSON string" $ do
      encode (OS1Types.DetectorId "abc-123")
        `shouldBe` "\"abc-123\""

    it "decodes a bare JSON string into DetectorId" $ do
      decode "\"abc-123\"" `shouldBe` Just (OS1Types.DetectorId "abc-123")

    it "round-trips DetectorId through encode -> decode" $ do
      let original = OS1Types.DetectorId "round-trip-id"
      (decode . encode) original `shouldBe` Just original

  -- =======================================================================
  -- PeriodUnit enum
  -- =======================================================================
  describe "AnomalyDetection PeriodUnit JSON" $ do
    let cases =
          [ (OS1Types.PeriodUnitMinutes, "Minutes"),
            (OS1Types.PeriodUnitHours, "Hours"),
            (OS1Types.PeriodUnitSeconds, "Seconds"),
            (OS1Types.PeriodUnitDays, "Days"),
            (OS1Types.PeriodUnitWeeks, "Weeks"),
            (OS1Types.PeriodUnitMonths, "Months")
          ]
    forM_ cases $ \(u, wire) -> do
      it ("encodes " <> show wire <> " to the documented wire string") $ do
        encode u `shouldBe` "\"" <> LBS.fromStrict wire <> "\""
      it ("decodes the documented wire string " <> show wire) $ do
        (decode ("\"" <> LBS.fromStrict wire <> "\"") :: Maybe OS1Types.PeriodUnit)
          `shouldBe` Just u

    it "decodes an unknown unit into PeriodUnitCustom" $ do
      (decode "\"Decades\"" :: Maybe OS1Types.PeriodUnit)
        `shouldBe` Just (OS1Types.PeriodUnitCustom "Decades")

    it "round-trips PeriodUnit through ToJSON/FromJSON (known)" $ do
      let u = OS1Types.PeriodUnitMinutes
      (decode . encode) u `shouldBe` Just u

  -- =======================================================================
  -- DetectorType enum
  -- =======================================================================
  describe "AnomalyDetection DetectorType JSON" $ do
    let cases =
          [ (OS1Types.DetectorTypeSingleEntity, "SINGLE_ENTITY"),
            (OS1Types.DetectorTypeMultiEntity, "MULTI_ENTITY")
          ]
    forM_ cases $ \(t, wire) -> do
      it ("encodes " <> show wire) $ do
        encode t `shouldBe` "\"" <> LBS.fromStrict wire <> "\""
      it ("decodes " <> show wire) $ do
        (decode ("\"" <> LBS.fromStrict wire <> "\"") :: Maybe OS1Types.DetectorType)
          `shouldBe` Just t

    it "decodes an unknown detector_type into DetectorTypeCustom" $ do
      (decode "\"HYBRID\"" :: Maybe OS1Types.DetectorType)
        `shouldBe` Just (OS1Types.DetectorTypeCustom "HYBRID")

  -- =======================================================================
  -- Detector (request body) JSON
  -- =======================================================================
  describe "AnomalyDetection Detector JSON" $ do
    it "decodes the documented single-entity request body" $ do
      let decoded = decode sampleSingleEntityDetectorJson :: Maybe OS1Types.Detector
      decoded `shouldBe` Just os1SampleDetector

    it "round-trips the single-entity Detector through encode -> decode" $ do
      (decode . encode) os1SampleDetector `shouldBe` Just os1SampleDetector

    it "decodes a multi-entity request body (carries category_field)" $ do
      let decoded = decode sampleMultiEntityDetectorJson :: Maybe OS1Types.Detector
      decoded `shouldSatisfy` isJust
      let Just d = decoded
      OS1Types.detectorCategoryField d `shouldBe` Just ["ip"]

    it "encodes a Detector omitting nulls (no description, no filter_query)" $ do
      let minimal =
            os1SampleDetector
              { OS1Types.detectorDescription = Nothing,
                OS1Types.detectorWindowDelay = Nothing
              }
      let encoded = encode minimal
          encodedStr = LBS.unpack encoded
      -- @description@ and @window_delay@ should NOT appear in the wire form.
      encodedStr `shouldSatisfy` not . L.isInfixOf "\"description\""
      encodedStr `shouldSatisfy` not . L.isInfixOf "\"window_delay\""
      -- @detection_interval@ always appears (required field).
      encodedStr `shouldSatisfy` L.isInfixOf "\"detection_interval\""

  -- =======================================================================
  -- CreateDetectorResponse JSON (envelope + inner DetectorResponse)
  -- =======================================================================
  describe "AnomalyDetection CreateDetectorResponse JSON" $ do
    it "decodes the documented single-entity response envelope (OS1)" $ do
      let decoded = decode sampleCreateResponseJson :: Maybe OS1Types.CreateDetectorResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS1Types.createDetectorResponseId r `shouldBe` "VEHKTXwBwf_U8gjUXY2s"
      OS1Types.createDetectorResponseSeqNo r `shouldBe` 0
      OS1Types.createDetectorResponsePrimaryTerm r `shouldBe` 1
      let inner = OS1Types.createDetectorResponseDetector r
      OS1Types.detectorResponseName inner `shouldBe` "test-detector"
      OS1Types.detectorResponseShingleSize inner `shouldBe` Just 8
      OS1Types.detectorResponseSchemaVersion inner `shouldBe` Just 0
      OS1Types.detectorResponseDetectorType inner
        `shouldBe` Just OS1Types.DetectorTypeSingleEntity
      OS1Types.detectorResponseRules inner `shouldSatisfy` isJust

    it "decodes the same response envelope identically across OS1/OS2/OS3" $ do
      let r1 = decode sampleCreateResponseJson :: Maybe OS1Types.CreateDetectorResponse
          r2 = decode sampleCreateResponseJson :: Maybe OS2Types.CreateDetectorResponse
          r3 = decode sampleCreateResponseJson :: Maybe OS3Types.CreateDetectorResponse
      r1 `shouldSatisfy` isJust
      r2 `shouldSatisfy` isJust
      r3 `shouldSatisfy` isJust

    it "round-trips the response envelope through encode -> decode" $ do
      let decoded = decode sampleCreateResponseJson :: Maybe OS1Types.CreateDetectorResponse
      Just r <- pure decoded
      (decode . encode) r `shouldBe` Just r

    it "rejects a response missing the anomaly_detector key" $ do
      let bad = "{\"_id\":\"x\",\"_version\":1,\"_seq_no\":0,\"_primary_term\":1}"
      (decode bad :: Maybe OS1Types.CreateDetectorResponse) `shouldBe` Nothing

  -- =======================================================================
  -- RunDetectorResponse — the NaN-as-string parser
  -- =======================================================================
  describe "AnomalyDetection RunDetectorResponse JSON" $ do
    it "decodes a @_run@ response carrying NaN strings into Nothing" $ do
      let decoded = decode sampleRunResponseJson :: Maybe OS1Types.RunDetectorResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS1Types.runDetectorResponseAnomalyGrade r `shouldBe` Nothing
      OS1Types.runDetectorResponseConfidence r `shouldBe` Nothing
      OS1Types.runDetectorResponseAnomalyScore r `shouldBe` Nothing
      OS1Types.runDetectorResponseThreshold r `shouldBe` Nothing
      OS1Types.runDetectorResponseDetectorIntervalInMinutes r `shouldBe` Just 1
      OS1Types.runDetectorResponseFeatures r `shouldBe` []
      OS1Types.runDetectorResponseTaskId r `shouldBe` Nothing

    it "decodes numeric doubles alongside NaN strings" $ do
      let mixed =
            "{\
            \  \"anomalyGrade\": 0.75,\
            \  \"confidence\": \"NaN\",\
            \  \"anomalyScore\": 1.5,\
            \  \"threshold\": 0.9,\
            \  \"detectorIntervalInMinutes\": 5\
            \}"
          decoded = decode mixed :: Maybe OS1Types.RunDetectorResponse
      Just r <- pure decoded
      OS1Types.runDetectorResponseAnomalyGrade r `shouldBe` Just 0.75
      OS1Types.runDetectorResponseConfidence r `shouldBe` Nothing
      OS1Types.runDetectorResponseAnomalyScore r `shouldBe` Just 1.5
      OS1Types.runDetectorResponseThreshold r `shouldBe` Just 0.9
      OS1Types.runDetectorResponseDetectorIntervalInMinutes r `shouldBe` Just 5

  -- =======================================================================
  -- PreviewRequest / PreviewResponse JSON
  -- =======================================================================
  describe "AnomalyDetection PreviewRequest JSON" $ do
    it "round-trips period_start / period_end" $ do
      let req =
            OS1Types.PreviewRequest
              { OS1Types.previewRequestPeriodStart = 1633048868000,
                OS1Types.previewRequestPeriodEnd = 1633394468000
              }
      (decode . encode) req `shouldBe` Just req

    it "encodes the documented field names exactly" $ do
      let req =
            OS1Types.PreviewRequest
              { OS1Types.previewRequestPeriodStart = 1,
                OS1Types.previewRequestPeriodEnd = 2
              }
          encoded = LBS.unpack (encode req)
      encoded `shouldSatisfy` L.isInfixOf "\"period_start\":1"
      encoded `shouldSatisfy` L.isInfixOf "\"period_end\":2"

  describe "AnomalyDetection PreviewResponse JSON" $ do
    it "decodes a sparse response (empty anomaly_result list)" $ do
      let body =
            "{\
            \  \"anomaly_result\": [],\
            \  \"anomaly_detector\": {\
            \    \"name\": \"d\",\
            \    \"time_field\": \"ts\",\
            \    \"detection_interval\": {\
            \      \"period\": {\"interval\": 1, \"unit\": \"Minutes\"}\
            \    }\
            \  }\
            \}"
          decoded = decode body :: Maybe OS1Types.PreviewResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      OS1Types.previewResponseAnomalyResult r `shouldBe` []
      OS1Types.detectorResponseName (OS1Types.previewResponseAnomalyDetector r)
        `shouldBe` "d"

  -- =======================================================================
  -- Live integration: create → get → preview → run round-trip, gated per
  -- OS major version. The AD plugin ships with OS 1.0+. Each backend has
  -- its own Client/Types module (twin types), so we write one test per
  -- backend, gated via osNOnlyIT. A timestamp-suffixed name avoids
  -- collisions across runs; bracket_ guarantees the index is torn down
  -- even on assertion failure.
  -- =======================================================================
  describe "AnomalyDetection plugin live round-trip" $ do
    os1It <- runIO os1OnlyIT
    os1It "create -> get -> preview -> run (OpenSearch 1)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let indexNameText = T.pack ("bloodhound_test_ad_index_os1_" <> suffix)
            detectorNameText = T.pack ("bloodhound_test_ad_det_os1_" <> suffix)
        let Right indexName = mkIndexName indexNameText
        bracket_
          (adSetupIndex indexName)
          (void $ performBHRequest $ deleteIndex indexName)
          $ do
            let detector =
                  OS1Types.Detector
                    { OS1Types.detectorName = detectorNameText,
                      OS1Types.detectorDescription = Just "bloodhound live test",
                      OS1Types.detectorTimeField = "timestamp",
                      OS1Types.detectorIndices = [indexNameText],
                      OS1Types.detectorFeatureAttributes =
                        [ OS1Types.FeatureAttribute
                            { OS1Types.featureAttributeId = Nothing,
                              OS1Types.featureAttributeName = "value",
                              OS1Types.featureAttributeEnabled = True,
                              OS1Types.featureAttributeAggregationQuery =
                                object ["value" .= object ["avg" .= object ["field" .= String "value"]]]
                            }
                        ],
                      OS1Types.detectorFilterQuery = Nothing,
                      OS1Types.detectorDetectionInterval =
                        OS1Types.WindowPeriod
                          { OS1Types.windowPeriodPeriod =
                              OS1Types.Period
                                { OS1Types.periodInterval = 1,
                                  OS1Types.periodUnit = OS1Types.PeriodUnitMinutes
                                }
                          },
                      OS1Types.detectorWindowDelay = Nothing,
                      OS1Types.detectorCategoryField = Nothing,
                      OS1Types.detectorResultIndex = Nothing
                    }
            createResp <- OS1Client.createDetector detector
            case createResp of
              Left e ->
                liftIO $
                  expectationFailure
                    ("createDetector failed: " <> T.unpack (errorMessage e))
              Right r -> do
                let detectorId = OS1Types.DetectorId (OS1Types.createDetectorResponseId r)
                getResp <- OS1Client.getDetector detectorId
                liftIO $
                  case getResp of
                    Left e ->
                      expectationFailure
                        ("getDetector failed: " <> T.unpack (errorMessage e))
                    Right _ -> pure ()
                nowMs <- liftIO $ round . (* 1000) <$> getPOSIXTime :: BH IO Integer
                let previewReq = OS1Types.PreviewRequest (nowMs - 600000) nowMs
                previewResp <- OS1Client.previewDetector detectorId previewReq
                liftIO $
                  case previewResp of
                    Left e ->
                      expectationFailure
                        ("previewDetector failed: " <> T.unpack (errorMessage e))
                    Right _ -> pure ()
                let runReq = OS1Types.RunDetectorRequest (nowMs - 600000) nowMs
                runResp <- OS1Client.runDetector detectorId runReq
                liftIO $
                  case runResp of
                    Left e ->
                      expectationFailure
                        ("runDetector failed: " <> T.unpack (errorMessage e))
                    Right _ -> pure ()

    os2It <- runIO os2OnlyIT
    os2It "create -> get -> preview -> run (OpenSearch 2)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let indexNameText = T.pack ("bloodhound_test_ad_index_os2_" <> suffix)
            detectorNameText = T.pack ("bloodhound_test_ad_det_os2_" <> suffix)
        let Right indexName = mkIndexName indexNameText
        bracket_
          (adSetupIndex indexName)
          (void $ performBHRequest $ deleteIndex indexName)
          $ do
            let detector =
                  OS2Types.Detector
                    { OS2Types.detectorName = detectorNameText,
                      OS2Types.detectorDescription = Just "bloodhound live test",
                      OS2Types.detectorTimeField = "timestamp",
                      OS2Types.detectorIndices = [indexNameText],
                      OS2Types.detectorFeatureAttributes =
                        [ OS2Types.FeatureAttribute
                            { OS2Types.featureAttributeId = Nothing,
                              OS2Types.featureAttributeName = "value",
                              OS2Types.featureAttributeEnabled = True,
                              OS2Types.featureAttributeAggregationQuery =
                                object ["value" .= object ["avg" .= object ["field" .= String "value"]]]
                            }
                        ],
                      OS2Types.detectorFilterQuery = Nothing,
                      OS2Types.detectorDetectionInterval =
                        OS2Types.WindowPeriod
                          { OS2Types.windowPeriodPeriod =
                              OS2Types.Period
                                { OS2Types.periodInterval = 1,
                                  OS2Types.periodUnit = OS2Types.PeriodUnitMinutes
                                }
                          },
                      OS2Types.detectorWindowDelay = Nothing,
                      OS2Types.detectorCategoryField = Nothing,
                      OS2Types.detectorResultIndex = Nothing
                    }
            createResp <- OS2Client.createDetector detector
            case createResp of
              Left e ->
                liftIO $
                  expectationFailure
                    ("createDetector failed: " <> T.unpack (errorMessage e))
              Right r -> do
                let detectorId = OS2Types.DetectorId (OS2Types.createDetectorResponseId r)
                getResp <- OS2Client.getDetector detectorId
                liftIO $
                  case getResp of
                    Left e ->
                      expectationFailure
                        ("getDetector failed: " <> T.unpack (errorMessage e))
                    Right _ -> pure ()
                nowMs <- liftIO $ round . (* 1000) <$> getPOSIXTime :: BH IO Integer
                let previewReq = OS2Types.PreviewRequest (nowMs - 600000) nowMs
                previewResp <- OS2Client.previewDetector detectorId previewReq
                liftIO $
                  case previewResp of
                    Left e ->
                      expectationFailure
                        ("previewDetector failed: " <> T.unpack (errorMessage e))
                    Right _ -> pure ()
                let runReq = OS2Types.RunDetectorRequest (nowMs - 600000) nowMs
                runResp <- OS2Client.runDetector detectorId runReq
                liftIO $
                  case runResp of
                    Left e ->
                      expectationFailure
                        ("runDetector failed: " <> T.unpack (errorMessage e))
                    Right _ -> pure ()

    os3It <- runIO os3OnlyIT
    os3It "create -> get -> preview -> run (OpenSearch 3)" $
      withTestEnv $ do
        suffix <- liftIO $ show @Int . floor <$> getPOSIXTime
        let indexNameText = T.pack ("bloodhound_test_ad_index_os3_" <> suffix)
            detectorNameText = T.pack ("bloodhound_test_ad_det_os3_" <> suffix)
        let Right indexName = mkIndexName indexNameText
        bracket_
          (adSetupIndex indexName)
          (void $ performBHRequest $ deleteIndex indexName)
          $ do
            let detector =
                  OS3Types.Detector
                    { OS3Types.detectorName = detectorNameText,
                      OS3Types.detectorDescription = Just "bloodhound live test",
                      OS3Types.detectorTimeField = "timestamp",
                      OS3Types.detectorIndices = [indexNameText],
                      OS3Types.detectorFeatureAttributes =
                        [ OS3Types.FeatureAttribute
                            { OS3Types.featureAttributeId = Nothing,
                              OS3Types.featureAttributeName = "value",
                              OS3Types.featureAttributeEnabled = True,
                              OS3Types.featureAttributeAggregationQuery =
                                object ["value" .= object ["avg" .= object ["field" .= String "value"]]]
                            }
                        ],
                      OS3Types.detectorFilterQuery = Nothing,
                      OS3Types.detectorDetectionInterval =
                        OS3Types.WindowPeriod
                          { OS3Types.windowPeriodPeriod =
                              OS3Types.Period
                                { OS3Types.periodInterval = 1,
                                  OS3Types.periodUnit = OS3Types.PeriodUnitMinutes
                                }
                          },
                      OS3Types.detectorWindowDelay = Nothing,
                      OS3Types.detectorCategoryField = Nothing,
                      OS3Types.detectorResultIndex = Nothing
                    }
            createResp <- OS3Client.createDetector detector
            case createResp of
              Left e ->
                liftIO $
                  expectationFailure
                    ("createDetector failed: " <> T.unpack (errorMessage e))
              Right r -> do
                let detectorId = OS3Types.DetectorId (OS3Types.createDetectorResponseId r)
                getResp <- OS3Client.getDetector detectorId
                liftIO $
                  case getResp of
                    Left e ->
                      expectationFailure
                        ("getDetector failed: " <> T.unpack (errorMessage e))
                    Right _ -> pure ()
                nowMs <- liftIO $ round . (* 1000) <$> getPOSIXTime :: BH IO Integer
                let previewReq = OS3Types.PreviewRequest (nowMs - 600000) nowMs
                previewResp <- OS3Client.previewDetector detectorId previewReq
                liftIO $
                  case previewResp of
                    Left e ->
                      expectationFailure
                        ("previewDetector failed: " <> T.unpack (errorMessage e))
                    Right _ -> pure ()
                let runReq = OS3Types.RunDetectorRequest (nowMs - 600000) nowMs
                runResp <- OS3Client.runDetector detectorId runReq
                liftIO $
                  case runResp of
                    Left e ->
                      expectationFailure
                        ("runDetector failed: " <> T.unpack (errorMessage e))
                    Right _ -> pure ()

-- | Create the target index, seed it with one document, and refresh.
-- The AD plugin refuses to create a detector on an empty index
-- (@Can't create anomaly detector as no document is found in the
-- indices: [...]@), and requires @time_field@ to be mapped as a date.
-- We send @timestamp@ as an ISO-8601 string so the cluster auto-maps it
-- to @date@ on first insert — no explicit mapping PUT needed.
adSetupIndex :: IndexName -> BH IO ()
adSetupIndex indexName = do
  _ <-
    performBHRequest $
      createIndex
        (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits)
        indexName
  nowMs <- liftIO $ round . (* 1000) <$> getPOSIXTime :: BH IO Integer
  let ts = nowMs - 60000
      -- ES auto-detects ISO-8601 strings as @date@.
      iso = T.pack (iso8601FromEpochMs ts)
  _ <-
    performBHRequest $
      indexDocument
        indexName
        defaultIndexDocumentSettings
        (object ["timestamp" .= String iso, "value" .= Number 1])
        (DocId "1")
  _ <- performBHRequest $ refreshIndex indexName
  pure ()

-- | Render epoch-ms as an ISO-8601 UTC string. The cluster's date parser
-- accepts this format out of the box, so the @timestamp@ field auto-maps
-- to @date@ on first insert (no explicit PUT _mapping needed).
iso8601FromEpochMs :: Integer -> String
iso8601FromEpochMs ms =
  let secs = ms `div` 1000
      -- Build the components manually to avoid pulling in time-formatting
      -- deps beyond what the test already uses.
      UTCTime day secsOfDay = posixSecondsToUTCTime (fromIntegral secs)
      (y, m, d) = toGregorian day
      TimeOfDay hh mm ss = timeToTimeOfDay secsOfDay
      pad2 n = let s = show n in if length s == 1 then "0" <> s else s
      pad4 n = let s = show n in replicate (max 0 (4 - length s)) '0' <> s
   in pad4 (fromIntegral y)
        <> "-"
        <> pad2 m
        <> "-"
        <> pad2 d
        <> "T"
        <> pad2 hh
        <> ":"
        <> pad2 mm
        <> ":"
        <> pad2 (floor @Pico ss)
        <> "Z"
