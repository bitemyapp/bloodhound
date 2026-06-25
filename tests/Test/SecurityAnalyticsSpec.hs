{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.SecurityAnalyticsSpec (spec) where

import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust, isJust)
import qualified Database.Bloodhound.OpenSearch1.Requests as OS1Requests
import qualified Database.Bloodhound.OpenSearch1.Types as OS1A
import qualified Database.Bloodhound.OpenSearch2.Client as OS2.Client
import qualified Database.Bloodhound.OpenSearch2.Requests as OS2Requests
import qualified Database.Bloodhound.OpenSearch2.Types as OS2A
import qualified Database.Bloodhound.OpenSearch3.Client as OS3.Client
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import qualified Database.Bloodhound.OpenSearch3.Types as OS3A
import TestsUtils.Common
import TestsUtils.Import
import Prelude

-- | Pure endpoint-shape and decoder tests for the Security Analytics
-- plugin detector create\/get and rule search endpoints across
-- OpenSearch 1, 2, and 3. Mirrors 'Test.AlertingSpec' for the shape
-- tests and decoder-fixture pinning.
--
-- The detector 'SADetector' is modelled pragmatically (typed shell +
-- opaque aeson 'Value' catch-alls) following the 'Monitor' precedent.
-- These tests pin (a) the endpoint shape per backend, (b) OS1\/OS2\/OS3
-- cross-backend parity, (c) decoder round-trips for the documented
-- wire fixtures (incl. the severity-as-string and actions-as-array
-- gotchas), and (d) the rule-search envelope decoding.
--
-- The live round-trip is @pendingWith@'d: the CI docker-compose runs
-- Elasticsearch clusters only, so the Security Analytics plugin
-- (OS-specific) is not available in CI. Re-enable once a live OS
-- cluster is wired in (same precedent as 'Test.AlertingSpec' /
-- 'Test.KnnWarmupSpec' / 'Test.IsmSpec' live blocks).
spec :: Spec
spec = describe "Security Analytics detector and rule APIs" $ do
  -- =========================================================== --
  -- Endpoint shape: OpenSearch 3 (detailed)                      --
  -- =========================================================== --
  describe "endpoint shape (OpenSearch 3)" $ do
    it "createSADetector POSTs to /_plugins/_security_analytics/detectors with the encoded body" $ do
      let req = OS3Requests.createSADetector os3SampleDetector
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      let body = fromJust (bhRequestBody req)
      let decoded = (decode body :: Maybe OS3A.SADetector)
      decoded `shouldSatisfy` \m -> isJust m && OS3A.saDetectorName (fromJust m) == "test-detector"

    it "getSADetector GETs /_plugins/_security_analytics/detectors/{id} with no body" $ do
      let req = OS3Requests.getSADetector (OS3A.DetectorId "my-detector-id")
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "my-detector-id"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      bhRequestBody req `shouldBe` Nothing

    it "getSADetector keeps the id as a single opaque path segment" $ do
      let req = OS3Requests.getSADetector (OS3A.DetectorId "my-detector_42")
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "my-detector_42"]

    it "searchSAPrePackagedRules POSTs to /_plugins/_security_analytics/rules/_search?pre_packaged=true" $ do
      let req = OS3Requests.searchSAPrePackagedRules Nothing
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules", "_search"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("pre_packaged", Just "true")]
      -- Default empty-body POST renders to the literal "{}".
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "searchSACustomRules POSTs to /_plugins/_security_analytics/rules/_search?pre_packaged=false" $ do
      let req = OS3Requests.searchSACustomRules Nothing
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules", "_search"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("pre_packaged", Just "false")]

    it "searchSAPrePackagedRules forwards the query body when supplied" $ do
      let q =
            OS3A.SARulesQuery
              { OS3A.saRulesQueryFrom = Just 0,
                OS3A.saRulesQuerySize = Just 20,
                OS3A.saRulesQueryQuery = Nothing
              }
      let req = OS3Requests.searchSAPrePackagedRules (Just q)
      let body = fromJust (bhRequestBody req)
      -- The body must contain the from/size keys.
      LBS.unpack body `shouldContain` "\"from\""
      LBS.unpack body `shouldContain` "\"size\""

    it "createSACustomRule POSTs to /_plugins/_security_analytics/rules?category={logtype} with raw Sigma YAML body" $ do
      let req = OS3Requests.createSACustomRule OS3A.SADetectorTypeWindows sampleSigmaYaml
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("category", Just "windows")]
      -- Body is the raw Sigma YAML text (NOT JSON-encoded).
      let body = fromJust (bhRequestBody req)
      LBS.unpack body `shouldContain` "title: Moriya Rootkit"

    it "createSACustomRule renders the category from saDetectorTypeText" $ do
      let req = OS3Requests.createSACustomRule OS3A.SADetectorTypeLinux "title: x"
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("category", Just "linux")]

    it "updateSACustomRule PUTs to /_plugins/_security_analytics/rules/{id}?category={logtype} with no forced when False" $ do
      let req = OS3Requests.updateSACustomRule (OS3A.RuleId "my-rule-id") OS3A.SADetectorTypeWindows False sampleSigmaYaml
      bhRequestMethod req `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules", "my-rule-id"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("category", Just "windows")]
      let body = fromJust (bhRequestBody req)
      LBS.unpack body `shouldContain` "title: Moriya Rootkit"

    it "updateSACustomRule adds forced=true when forced" $ do
      let req = OS3Requests.updateSACustomRule (OS3A.RuleId "my-rule-id") OS3A.SADetectorTypeWindows True sampleSigmaYaml
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldContain` [("forced", Just "true")]

    it "updateSACustomRule keeps the id as a single opaque path segment" $ do
      let req = OS3Requests.updateSACustomRule (OS3A.RuleId "rule_42#v1") OS3A.SADetectorTypeWindows False "title: x"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules", "rule_42#v1"]

    it "deleteSACustomRule DELETEs /_plugins/_security_analytics/rules/{id} with no body and no forced when False" $ do
      let req = OS3Requests.deleteSACustomRule (OS3A.RuleId "my-rule-id") False
      bhRequestMethod req `shouldBe` "DELETE"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules", "my-rule-id"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      bhRequestBody req `shouldBe` Nothing

    it "deleteSACustomRule adds forced=true when forced" $ do
      let req = OS3Requests.deleteSACustomRule (OS3A.RuleId "my-rule-id") True
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("forced", Just "true")]

    it "deleteSACustomRule keeps the id as a single opaque path segment" $ do
      let req = OS3Requests.deleteSACustomRule (OS3A.RuleId "rule_42#v1") False
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules", "rule_42#v1"]

    it "updateSADetector PUTs to /_plugins/_security_analytics/detectors/{id} with the encoded body" $ do
      let req = OS3Requests.updateSADetector (OS3A.DetectorId "my-detector-id") os3SampleDetector
      bhRequestMethod req `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "my-detector-id"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      let body = fromJust (bhRequestBody req)
      let decoded = (decode body :: Maybe OS3A.SADetector)
      decoded `shouldSatisfy` \m -> isJust m && OS3A.saDetectorName (fromJust m) == "test-detector"

    it "deleteSADetector DELETEs /_plugins/_security_analytics/detectors/{id} with no body" $ do
      let req = OS3Requests.deleteSADetector (OS3A.DetectorId "my-detector-id")
      bhRequestMethod req `shouldBe` "DELETE"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "my-detector-id"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      bhRequestBody req `shouldBe` Nothing

    it "deleteSADetector keeps the id as a single opaque path segment" $ do
      let req = OS3Requests.deleteSADetector (OS3A.DetectorId "my-detector_42")
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "my-detector_42"]

    it "searchSADetectors POSTs to /_plugins/_security_analytics/detectors/_search with default {} body" $ do
      let req = OS3Requests.searchSADetectors Nothing
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "_search"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      -- Default empty-body POST renders to the literal "{}".
      bhRequestBody req `shouldBe` Just (encode (object []))

    it "searchSADetectors forwards the query body when supplied" $ do
      let q =
            OS3A.SADetectorsSearchQuery
              { OS3A.saDetectorsSearchQueryFrom = Just 0,
                OS3A.saDetectorsSearchQuerySize = Just 20,
                OS3A.saDetectorsSearchQueryQuery = Nothing
              }
      let req = OS3Requests.searchSADetectors (Just q)
      let body = fromJust (bhRequestBody req)
      LBS.unpack body `shouldContain` "\"from\""
      LBS.unpack body `shouldContain` "\"size\""

  -- =========================================================== --
  -- Endpoint shape: OpenSearch 1 and 2 (path/method parity)      --
  -- =========================================================== --
  describe "endpoint shape (OpenSearch 1)" $ do
    it "createSADetector POSTs to /_plugins/_security_analytics/detectors" $ do
      let req = OS1Requests.createSADetector os1SampleDetector
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors"]

    it "getSADetector GETs /_plugins/_security_analytics/detectors/{id}" $ do
      let req = OS1Requests.getSADetector (OS1A.DetectorId "os1-id")
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "os1-id"]
      bhRequestBody req `shouldBe` Nothing

    it "searchSAPrePackagedRules POSTs with pre_packaged=true" $ do
      let req = OS1Requests.searchSAPrePackagedRules Nothing
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("pre_packaged", Just "true")]

    it "searchSACustomRules POSTs with pre_packaged=false" $ do
      let req = OS1Requests.searchSACustomRules Nothing
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("pre_packaged", Just "false")]

    it "createSACustomRule POSTs with category query param and raw YAML body" $ do
      let req = OS1Requests.createSACustomRule OS1A.SADetectorTypeWindows sampleSigmaYaml
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("category", Just "windows")]

    it "updateSACustomRule PUTs with category and forced query params" $ do
      let req = OS1Requests.updateSACustomRule (OS1A.RuleId "os1-id") OS1A.SADetectorTypeWindows True sampleSigmaYaml
      bhRequestMethod req `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules", "os1-id"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldContain` [("forced", Just "true")]

    it "deleteSACustomRule DELETEs /_plugins/_security_analytics/rules/{id}" $ do
      let req = OS1Requests.deleteSACustomRule (OS1A.RuleId "os1-id") False
      bhRequestMethod req `shouldBe` "DELETE"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules", "os1-id"]
      bhRequestBody req `shouldBe` Nothing

    it "updateSADetector PUTs to /_plugins/_security_analytics/detectors/{id}" $ do
      let req = OS1Requests.updateSADetector (OS1A.DetectorId "os1-id") os1SampleDetector
      bhRequestMethod req `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "os1-id"]

    it "deleteSADetector DELETEs /_plugins/_security_analytics/detectors/{id}" $ do
      let req = OS1Requests.deleteSADetector (OS1A.DetectorId "os1-id")
      bhRequestMethod req `shouldBe` "DELETE"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "os1-id"]
      bhRequestBody req `shouldBe` Nothing

    it "searchSADetectors POSTs to /_plugins/_security_analytics/detectors/_search" $ do
      let req = OS1Requests.searchSADetectors Nothing
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "_search"]

  describe "endpoint shape (OpenSearch 2)" $ do
    it "createSADetector POSTs to /_plugins/_security_analytics/detectors" $ do
      let req = OS2Requests.createSADetector os2SampleDetector
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors"]

    it "getSADetector GETs /_plugins/_security_analytics/detectors/{id}" $ do
      let req = OS2Requests.getSADetector (OS2A.DetectorId "os2-id")
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "os2-id"]
      bhRequestBody req `shouldBe` Nothing

    it "searchSAPrePackagedRules POSTs with pre_packaged=true" $ do
      let req = OS2Requests.searchSAPrePackagedRules Nothing
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("pre_packaged", Just "true")]

    it "searchSACustomRules POSTs with pre_packaged=false" $ do
      let req = OS2Requests.searchSACustomRules Nothing
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("pre_packaged", Just "false")]

    it "createSACustomRule POSTs with category query param and raw YAML body" $ do
      let req = OS2Requests.createSACustomRule OS2A.SADetectorTypeWindows sampleSigmaYaml
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("category", Just "windows")]

    it "updateSACustomRule PUTs with category query param" $ do
      let req = OS2Requests.updateSACustomRule (OS2A.RuleId "os2-id") OS2A.SADetectorTypeWindows False sampleSigmaYaml
      bhRequestMethod req `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules", "os2-id"]

    it "deleteSACustomRule DELETEs /_plugins/_security_analytics/rules/{id}" $ do
      let req = OS2Requests.deleteSACustomRule (OS2A.RuleId "os2-id") True
      bhRequestMethod req `shouldBe` "DELETE"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "rules", "os2-id"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("forced", Just "true")]

    it "updateSADetector PUTs to /_plugins/_security_analytics/detectors/{id}" $ do
      let req = OS2Requests.updateSADetector (OS2A.DetectorId "os2-id") os2SampleDetector
      bhRequestMethod req `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "os2-id"]

    it "deleteSADetector DELETEs /_plugins/_security_analytics/detectors/{id}" $ do
      let req = OS2Requests.deleteSADetector (OS2A.DetectorId "os2-id")
      bhRequestMethod req `shouldBe` "DELETE"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "os2-id"]
      bhRequestBody req `shouldBe` Nothing

    it "searchSADetectors POSTs to /_plugins/_security_analytics/detectors/_search" $ do
      let req = OS2Requests.searchSADetectors Nothing
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_security_analytics", "detectors", "_search"]

  -- =========================================================== --
  -- Cross-backend parity (OS1, OS2, OS3 emit identical requests) --
  -- =========================================================== --
  describe "cross-backend parity" $ do
    let did1 = OS1A.DetectorId "shared-id"
        did2 = OS2A.DetectorId "shared-id"
        did3 = OS3A.DetectorId "shared-id"

    it "createSADetector: OS1, OS2, OS3 produce the same path and method" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.createSADetector os1SampleDetector))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.createSADetector os2SampleDetector))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.createSADetector os2SampleDetector))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.createSADetector os3SampleDetector))
      bhRequestMethod (OS1Requests.createSADetector os1SampleDetector)
        `shouldBe` bhRequestMethod (OS3Requests.createSADetector os3SampleDetector)

    it "createSADetector: OS1, OS2, OS3 attach identical body bytes" $ do
      let b1 = bhRequestBody (OS1Requests.createSADetector os1SampleDetector)
          b2 = bhRequestBody (OS2Requests.createSADetector os2SampleDetector)
          b3 = bhRequestBody (OS3Requests.createSADetector os3SampleDetector)
      b1 `shouldBe` b2
      b2 `shouldBe` b3

    it "getSADetector: OS1, OS2, OS3 produce the same path and method" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.getSADetector did1))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.getSADetector did2))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.getSADetector did2))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.getSADetector did3))
      bhRequestMethod (OS1Requests.getSADetector did1)
        `shouldBe` bhRequestMethod (OS3Requests.getSADetector did3)

    it "searchSAPrePackagedRules: OS1, OS2, OS3 produce the same path and queries" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.searchSAPrePackagedRules Nothing))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.searchSAPrePackagedRules Nothing))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.searchSAPrePackagedRules Nothing))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.searchSAPrePackagedRules Nothing))
      getRawEndpointQueries (bhRequestEndpoint (OS1Requests.searchSAPrePackagedRules Nothing))
        `shouldBe` getRawEndpointQueries (bhRequestEndpoint (OS3Requests.searchSAPrePackagedRules Nothing))

    it "pre_packaged vs custom: same path, distinct query value" $ do
      getRawEndpoint (bhRequestEndpoint (OS3Requests.searchSAPrePackagedRules Nothing))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.searchSACustomRules Nothing))
      getRawEndpointQueries (bhRequestEndpoint (OS3Requests.searchSAPrePackagedRules Nothing))
        `shouldNotBe` getRawEndpointQueries (bhRequestEndpoint (OS3Requests.searchSACustomRules Nothing))

    it "updateSADetector: OS1, OS2, OS3 produce the same path and method" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.updateSADetector did1 os1SampleDetector))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.updateSADetector did2 os2SampleDetector))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.updateSADetector did2 os2SampleDetector))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.updateSADetector did3 os3SampleDetector))
      bhRequestMethod (OS1Requests.updateSADetector did1 os1SampleDetector)
        `shouldBe` bhRequestMethod (OS3Requests.updateSADetector did3 os3SampleDetector)

    it "updateSADetector: OS1, OS2, OS3 attach identical body bytes" $ do
      let b1 = bhRequestBody (OS1Requests.updateSADetector did1 os1SampleDetector)
          b2 = bhRequestBody (OS2Requests.updateSADetector did2 os2SampleDetector)
          b3 = bhRequestBody (OS3Requests.updateSADetector did3 os3SampleDetector)
      b1 `shouldBe` b2
      b2 `shouldBe` b3

    it "deleteSADetector: OS1, OS2, OS3 produce the same path and method" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.deleteSADetector did1))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.deleteSADetector did2))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.deleteSADetector did2))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.deleteSADetector did3))
      bhRequestMethod (OS1Requests.deleteSADetector did1)
        `shouldBe` bhRequestMethod (OS3Requests.deleteSADetector did3)

    it "searchSADetectors: OS1, OS2, OS3 produce the same path and queries" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.searchSADetectors Nothing))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.searchSADetectors Nothing))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.searchSADetectors Nothing))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.searchSADetectors Nothing))
      getRawEndpointQueries (bhRequestEndpoint (OS1Requests.searchSADetectors Nothing))
        `shouldBe` getRawEndpointQueries (bhRequestEndpoint (OS3Requests.searchSADetectors Nothing))

    let rid1 = OS1A.RuleId "shared-rule-id"
        rid2 = OS2A.RuleId "shared-rule-id"
        rid3 = OS3A.RuleId "shared-rule-id"

    it "createSACustomRule: OS1, OS2, OS3 produce the same path, method, and queries" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.createSACustomRule OS1A.SADetectorTypeWindows sampleSigmaYaml))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.createSACustomRule OS2A.SADetectorTypeWindows sampleSigmaYaml))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.createSACustomRule OS2A.SADetectorTypeWindows sampleSigmaYaml))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.createSACustomRule OS3A.SADetectorTypeWindows sampleSigmaYaml))
      getRawEndpointQueries (bhRequestEndpoint (OS1Requests.createSACustomRule OS1A.SADetectorTypeWindows sampleSigmaYaml))
        `shouldBe` getRawEndpointQueries (bhRequestEndpoint (OS3Requests.createSACustomRule OS3A.SADetectorTypeWindows sampleSigmaYaml))
      bhRequestMethod (OS1Requests.createSACustomRule OS1A.SADetectorTypeWindows sampleSigmaYaml)
        `shouldBe` bhRequestMethod (OS3Requests.createSACustomRule OS3A.SADetectorTypeWindows sampleSigmaYaml)

    it "createSACustomRule: OS1, OS2, OS3 attach identical body bytes" $ do
      let b1 = bhRequestBody (OS1Requests.createSACustomRule OS1A.SADetectorTypeWindows sampleSigmaYaml)
          b2 = bhRequestBody (OS2Requests.createSACustomRule OS2A.SADetectorTypeWindows sampleSigmaYaml)
          b3 = bhRequestBody (OS3Requests.createSACustomRule OS3A.SADetectorTypeWindows sampleSigmaYaml)
      b1 `shouldBe` b2
      b2 `shouldBe` b3

    it "updateSACustomRule: OS1, OS2, OS3 produce the same path, method, and queries" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.updateSACustomRule rid1 OS1A.SADetectorTypeWindows True sampleSigmaYaml))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.updateSACustomRule rid2 OS2A.SADetectorTypeWindows True sampleSigmaYaml))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.updateSACustomRule rid2 OS2A.SADetectorTypeWindows True sampleSigmaYaml))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.updateSACustomRule rid3 OS3A.SADetectorTypeWindows True sampleSigmaYaml))
      getRawEndpointQueries (bhRequestEndpoint (OS1Requests.updateSACustomRule rid1 OS1A.SADetectorTypeWindows True sampleSigmaYaml))
        `shouldBe` getRawEndpointQueries (bhRequestEndpoint (OS3Requests.updateSACustomRule rid3 OS3A.SADetectorTypeWindows True sampleSigmaYaml))

    it "deleteSACustomRule: OS1, OS2, OS3 produce the same path and method" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.deleteSACustomRule rid1 False))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.deleteSACustomRule rid2 False))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.deleteSACustomRule rid2 False))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.deleteSACustomRule rid3 False))
      bhRequestMethod (OS1Requests.deleteSACustomRule rid1 False)
        `shouldBe` bhRequestMethod (OS3Requests.deleteSACustomRule rid3 False)

    it "deleteSACustomRule: forced flag produces the same query across backends" $ do
      getRawEndpointQueries (bhRequestEndpoint (OS1Requests.deleteSACustomRule rid1 True))
        `shouldBe` getRawEndpointQueries (bhRequestEndpoint (OS3Requests.deleteSACustomRule rid3 True))

  -- =========================================================== --
  -- Decoder tests (OS3 types — identical instances across OS1-3) --
  -- =========================================================== --
  describe "SADetectorResponse decoding (create fixture)" $ do
    -- Verbatim from the OS docs create-detector response example.
    let fixture =
          LBS.pack
            "{\"_id\":\"dc2VB4QBrbtylUb_Hfa3\",\"_version\":1,\"detector\":{\"name\":\"nbReFCjlfn\",\"detector_type\":\"windows\",\"enabled\":true,\"schedule\":{\"period\":{\"interval\":1,\"unit\":\"MINUTES\"}},\"inputs\":[{\"detector_input\":{\"description\":\"windows detector for security analytics\",\"indices\":[\"windows\"],\"custom_rules\":[{\"id\":\"bc2RB4QBrbtylUb_1Pbm\"}],\"pre_packaged_rules\":[{\"id\":\"06724a9a-52fc-11ed-bdc3-0242ac120002\"}]}}],\"triggers\":[{\"id\":\"8qhrBoQBYK1JzUUDzH-N\",\"name\":\"test-trigger\",\"severity\":\"1\",\"types\":[],\"ids\":[\"06724a9a-52fc-11ed-bdc3-0242ac120002\"],\"sev_levels\":[],\"tags\":[\"attack.defense_evasion\"],\"actions\":[{\"id\":\"hVTLkZYzlA\",\"name\":\"hello_world\",\"destination_id\":\"6r8ZBoQBKW_6dKriacQb\",\"message_template\":{\"source\":\"Trigger: \",\"lang\":\"mustache\"},\"throttle_enabled\":false,\"subject_template\":{\"source\":\"Detector just entered alert status.\",\"lang\":\"mustache\"},\"throttle\":{\"value\":108,\"unit\":\"MINUTES\"}}]}],\"last_update_time\":\"2022-10-24T01:22:03.738379671Z\",\"enabled_time\":\"2022-10-24T01:22:03.738376103Z\"}}"

    it "decodes the documented create-response fixture" $ do
      let Just decoded = decode fixture :: Maybe OS3A.SADetectorResponse
      OS3A.saDetectorResponseId decoded `shouldBe` "dc2VB4QBrbtylUb_Hfa3"
      OS3A.saDetectorResponseVersion decoded `shouldBe` 1
      let det = OS3A.saDetectorResponseDetector decoded
      OS3A.saDetectorName det `shouldBe` "nbReFCjlfn"
      OS3A.saDetectorType det `shouldBe` OS3A.SADetectorTypeWindows
      OS3A.saDetectorEnabled det `shouldBe` Just True
      -- last_update_time / enabled_time round-trip via the detectorOther catch-all
      -- (not typed fields on SADetector).
      length (OS3A.saDetectorInputs det) `shouldBe` 1
      length (OS3A.saDetectorTriggers det) `shouldBe` 1
      let trig = head (OS3A.saDetectorTriggers det)
      OS3A.saTriggerName trig `shouldBe` "test-trigger"
      -- severity is a string-encoded integer on the wire ("1"), NOT a number.
      OS3A.saTriggerSeverity trig `shouldBe` "1"
      OS3A.saTriggerIds trig `shouldBe` ["06724a9a-52fc-11ed-bdc3-0242ac120002"]
      OS3A.saTriggerTags trig `shouldBe` ["attack.defense_evasion"]
      -- actions is an ARRAY on the wire (docs table says Object — wrong).
      length (OS3A.saTriggerActions trig) `shouldBe` 1
      let act = head (OS3A.saTriggerActions trig)
      OS3A.saActionName act `shouldBe` Just "hello_world"
      OS3A.saActionDestinationId act `shouldBe` Just "6r8ZBoQBKW_6dKriacQb"
      OS3A.saActionThrottleEnabled act `shouldBe` Just False
      let Just th = OS3A.saActionThrottle act
      OS3A.saThrottleValue th `shouldBe` 108
      OS3A.saThrottleUnit th `shouldBe` "MINUTES"

  describe "SADetectorResponse decoding (get fixture)" $ do
    -- Verbatim from the OS docs get-detector response example.
    let fixture =
          LBS.pack
            "{\"_id\":\"x-dwFIYBT6_n8WeuQjo4\",\"_version\":1,\"detector\":{\"name\":\"DetectorTest1\",\"detector_type\":\"windows\",\"enabled\":true,\"schedule\":{\"period\":{\"interval\":1,\"unit\":\"MINUTES\"}},\"inputs\":[{\"detector_input\":{\"description\":\"Test and delete\",\"indices\":[\"windows1\"],\"custom_rules\":[],\"pre_packaged_rules\":[{\"id\":\"847def9e-924d-4e90-b7c4-5f581395a2b4\"}]}}],\"last_update_time\":\"2023-02-02T23:22:26.454Z\",\"enabled_time\":\"2023-02-02T23:22:26.454Z\"}}"

    it "decodes the documented get-response fixture (no triggers array)" $ do
      let Just decoded = decode fixture :: Maybe OS3A.SADetectorResponse
      OS3A.saDetectorResponseId decoded `shouldBe` "x-dwFIYBT6_n8WeuQjo4"
      let det = OS3A.saDetectorResponseDetector decoded
      OS3A.saDetectorName det `shouldBe` "DetectorTest1"
      OS3A.saDetectorTriggers det `shouldBe` []
      length (OS3A.saDetectorInputs det) `shouldBe` 1
      let input = head (OS3A.saDetectorInputs det)
      OS3A.saDetectorInputIndices input `shouldBe` ["windows1"]
      length (OS3A.saDetectorInputPrePackagedRules input) `shouldBe` 1

  describe "SADetector round-trip" $ do
    it "round-trips through encode/decode on the typed fields" $ do
      let encoded = encode os3SampleDetector
          Just reDecoded = decode encoded :: Maybe OS3A.SADetector
      OS3A.saDetectorName reDecoded `shouldBe` OS3A.saDetectorName os3SampleDetector
      OS3A.saDetectorType reDecoded `shouldBe` OS3A.saDetectorType os3SampleDetector
      OS3A.saDetectorSchedule reDecoded `shouldBe` OS3A.saDetectorSchedule os3SampleDetector

  describe "SADetectorType discriminator" $ do
    it "decodes each documented detector_type value (lower-case form)" $ do
      "linux" `decodesDetectorTypeTo` OS3A.SADetectorTypeLinux
      "network" `decodesDetectorTypeTo` OS3A.SADetectorTypeNetwork
      "windows" `decodesDetectorTypeTo` OS3A.SADetectorTypeWindows
      "ad_ldap" `decodesDetectorTypeTo` OS3A.SADetectorTypeAdLdap
      "apache_access" `decodesDetectorTypeTo` OS3A.SADetectorTypeApacheAccess
      "cloudtrail" `decodesDetectorTypeTo` OS3A.SADetectorTypeCloudtrail
      "dns" `decodesDetectorTypeTo` OS3A.SADetectorTypeDns
      "s3" `decodesDetectorTypeTo` OS3A.SADetectorTypeS3

    it "normalises upper-case to the canonical constructor" $
      "WINDOWS" `decodesDetectorTypeTo` OS3A.SADetectorTypeWindows

    it "round-trips through saDetectorTypeText (lower-case)" $
      OS3A.saDetectorTypeText OS3A.SADetectorTypeWindows `shouldBe` "windows"

    it "falls through to SADetectorTypeOther for an unknown value" $
      "future_log_type" `decodesDetectorTypeTo` OS3A.SADetectorTypeOther "future_log_type"

  describe "SASchedule decoding" $ do
    it "decodes a period schedule" $ do
      let Just s = decode "{\"period\":{\"interval\":5,\"unit\":\"HOURS\"}}" :: Maybe OS3A.SASchedule
          Just (OS3A.PeriodSASchedule p) = Just s
      OS3A.saSchedulePeriodInterval p `shouldBe` 5
      OS3A.saSchedulePeriodUnit p `shouldBe` "HOURS"

    it "falls through to OtherSASchedule for an unknown schedule kind" $ do
      let Just s = decode "{\"custom\":{\"foo\":1}}" :: Maybe OS3A.SASchedule
          Just (OS3A.OtherSASchedule _) = Just s
      s `shouldBe` OS3A.OtherSASchedule (object ["custom" .= object ["foo" .= (1 :: Int)]])

  describe "SATrigger severity-as-string gotcha" $ do
    it "severity is decoded as a string (not a number) per the wire" $ do
      let Just t = decode "{\"name\":\"x\",\"severity\":\"1\",\"actions\":[]}" :: Maybe OS3A.SATrigger
      OS3A.saTriggerSeverity t `shouldBe` "1"

    it "defaults to \"1\" when severity is absent (matches server-injected default)" $ do
      let Just t = decode "{\"name\":\"x\",\"actions\":[]}" :: Maybe OS3A.SATrigger
      OS3A.saTriggerSeverity t `shouldBe` "1"

  describe "SARulesSearchResponse decoding (pre-packaged fixture)" $ do
    -- Verbatim from the OS docs search pre-packaged rules response example.
    let fixture =
          LBS.pack
            "{\"took\":3,\"timed_out\":false,\"_shards\":{\"total\":1,\"successful\":1,\"skipped\":0,\"failed\":0},\"hits\":{\"total\":{\"value\":1580,\"relation\":\"eq\"},\"max_score\":0.25863406,\"hits\":[{\"_index\":\".opensearch-pre-packaged-rules-config\",\"_id\":\"6KFv1IMBdLpXWBiBelZg\",\"_version\":1,\"_seq_no\":386,\"_primary_term\":1,\"_score\":0.25863406,\"_source\":{\"category\":\"windows\",\"title\":\"Change Outlook Security Setting in Registry\",\"log_source\":\"registry_set\",\"description\":\"Change outlook email security settings\",\"references\":[{\"value\":\"https://github.com/redcanaryco/atomic-red-team/blob/master/atomics/T1137/T1137.md\"}],\"tags\":[{\"value\":\"attack.persistence\"}],\"level\":\"medium\",\"false_positives\":[{\"value\":\"Administrative scripts\"}],\"author\":\"frack113\",\"status\":\"experimental\",\"last_update_time\":\"2021-12-28T00:00:00.000Z\",\"queries\":[{\"value\":\"TargetObject: *\\\\SOFTWARE*\"}],\"rule\":\"title: Change Outlook Security Setting in Registry\\nid: c3cefdf4-6703-4e1c-bad8-bf422fc5015a\\n\"}}]}}"

    it "decodes the documented pre-packaged search fixture" $ do
      let Just decoded = decode fixture :: Maybe OS3A.SARulesSearchResponse
      OS3A.saRulesSearchResponseTook decoded `shouldBe` 3
      OS3A.saRulesSearchResponseTimedOut decoded `shouldBe` False
      OS3A.saRulesShardsTotal (OS3A.saRulesSearchResponseShards decoded) `shouldBe` 1
      OS3A.saRulesShardsSuccessful (OS3A.saRulesSearchResponseShards decoded) `shouldBe` 1
      OS3A.saRulesTotalValue (OS3A.saRulesSearchResponseTotal decoded) `shouldBe` 1580
      OS3A.saRulesTotalRelation (OS3A.saRulesSearchResponseTotal decoded)
        `shouldBe` OS3A.SARulesTotalRelationEq
      OS3A.saRulesSearchResponseMaxScore decoded `shouldBe` Just 0.25863406
      length (OS3A.saRulesSearchResponseHits decoded) `shouldBe` 1
      let hit = head (OS3A.saRulesSearchResponseHits decoded)
      OS3A.saRuleHitId hit `shouldBe` "6KFv1IMBdLpXWBiBelZg"
      OS3A.saRuleHitIndex hit `shouldBe` Just ".opensearch-pre-packaged-rules-config"
      let rule = OS3A.saRuleHitSource hit
      OS3A.saRuleCategory rule `shouldBe` Just "windows"
      OS3A.saRuleTitle rule `shouldBe` Just "Change Outlook Security Setting in Registry"
      OS3A.saRuleLevel rule `shouldBe` Just "medium"
      OS3A.saRuleAuthor rule `shouldBe` Just "frack113"
      length (OS3A.saRuleTags rule) `shouldBe` 1
      length (OS3A.saRuleReferences rule) `shouldBe` 1
      length (OS3A.saRuleQueries rule) `shouldBe` 1

    it "saRulesSearchResponseRules projects the SARule list out" $ do
      let Just decoded = decode fixture :: Maybe OS3A.SARulesSearchResponse
      let rules = OS3A.saRulesSearchResponseRules decoded
      length rules `shouldBe` 1
      OS3A.saRuleTitle (head rules) `shouldBe` Just "Change Outlook Security Setting in Registry"

  describe "SARulesSearchResponse decoding (custom fixture)" $ do
    -- Verbatim from the OS docs search custom rules response example.
    let fixture =
          LBS.pack
            "{\"took\":1,\"timed_out\":false,\"_shards\":{\"total\":1,\"successful\":1,\"skipped\":0,\"failed\":0},\"hits\":{\"total\":{\"value\":1,\"relation\":\"eq\"},\"max_score\":0.2876821,\"hits\":[{\"_index\":\".opensearch-custom-rules-config\",\"_id\":\"ZaFv1IMBdLpXWBiBa1XI\",\"_version\":2,\"_seq_no\":1,\"_primary_term\":1,\"_score\":0.2876821,\"_source\":{\"category\":\"windows\",\"title\":\"Moriya Rooskit\",\"log_source\":\"\",\"description\":\"Detects the use of Moriya rootkit\",\"references\":[{\"value\":\"https://securelist.com/operation-tunnelsnake-and-moriya-rootkit/101831\"}],\"tags\":[{\"value\":\"attack.persistence\"}],\"level\":\"critical\",\"false_positives\":[{\"value\":\"Unknown\"}],\"author\":\"Bhabesh Raj\",\"status\":\"experimental\",\"last_update_time\":\"2021-05-06T00:00:00.000Z\",\"queries\":[{\"value\":\"Provider_Name: \\\"Service Control Manager\\\"\"}],\"rule\":\"title: Moriya Rooskit\\nid: 25b9c01c-350d-4b95-bed1-836d04a4f324\\n\"}}]}}"

    it "decodes the documented custom search fixture" $ do
      let Just decoded = decode fixture :: Maybe OS3A.SARulesSearchResponse
      OS3A.saRulesTotalValue (OS3A.saRulesSearchResponseTotal decoded) `shouldBe` 1
      let rule = OS3A.saRuleHitSource (head (OS3A.saRulesSearchResponseHits decoded))
      OS3A.saRuleTitle rule `shouldBe` Just "Moriya Rooskit"
      OS3A.saRuleLevel rule `shouldBe` Just "critical"
      OS3A.saRuleLogSource rule `shouldBe` Just ""
      length (OS3A.saRuleFalsePositives rule) `shouldBe` 1

  describe "SARulesQuery rendering" $ do
    it "defaultSARulesQuery renders to empty object" $ do
      encode OS3A.defaultSARulesQuery `shouldBe` "{}"

    it "non-default fields are rendered" $ do
      let q =
            OS3A.SARulesQuery
              { OS3A.saRulesQueryFrom = Just 0,
                OS3A.saRulesQuerySize = Just 20,
                OS3A.saRulesQueryQuery = Nothing
              }
      LBS.unpack (encode q) `shouldContain` "\"from\""
      LBS.unpack (encode q) `shouldContain` "\"size\""

  describe "SADetectorsSearchResponse decoding (search fixture)" $ do
    -- A realistic search-detectors response: the standard OpenSearch
    -- search envelope with one detector document in hits.hits[]._source.
    -- The _source is the stored detector (the SADetector body), NOT the
    -- {_id,_version,detector:{...}} GET wrapper.
    let fixture =
          LBS.pack
            "{\"took\":5,\"timed_out\":false,\"_shards\":{\"total\":1,\"successful\":1,\"skipped\":0,\"failed\":0},\"hits\":{\"total\":{\"value\":1,\"relation\":\"eq\"},\"max_score\":1.0,\"hits\":[{\"_index\":\".opendistro-security-analytics-detectors\",\"_id\":\"abc123\",\"_version\":1,\"_seq_no\":0,\"_primary_term\":1,\"_score\":1.0,\"_source\":{\"name\":\"my-detector\",\"detector_type\":\"windows\",\"type\":\"detector\",\"enabled\":true,\"schedule\":{\"period\":{\"interval\":1,\"unit\":\"MINUTES\"}},\"inputs\":[{\"detector_input\":{\"description\":\"test\",\"indices\":[\"windows\"],\"custom_rules\":[],\"pre_packaged_rules\":[{\"id\":\"rule-1\"}]}}],\"triggers\":[],\"last_update_time\":\"2023-01-01T00:00:00.000Z\",\"enabled_time\":\"2023-01-01T00:00:00.000Z\"}}]}}"

    it "decodes the search-detectors envelope" $ do
      let Just decoded = decode fixture :: Maybe OS3A.SADetectorsSearchResponse
      OS3A.saDetectorsSearchResponseTook decoded `shouldBe` 5
      OS3A.saDetectorsSearchResponseTimedOut decoded `shouldBe` False
      OS3A.saDetectorsShardsTotal (OS3A.saDetectorsSearchResponseShards decoded) `shouldBe` 1
      OS3A.saDetectorsShardsSuccessful (OS3A.saDetectorsSearchResponseShards decoded) `shouldBe` 1
      OS3A.saDetectorsTotalValue (OS3A.saDetectorsSearchResponseTotal decoded) `shouldBe` 1
      OS3A.saDetectorsTotalRelation (OS3A.saDetectorsSearchResponseTotal decoded)
        `shouldBe` OS3A.SADetectorsTotalRelationEq
      OS3A.saDetectorsSearchResponseMaxScore decoded `shouldBe` Just 1.0
      length (OS3A.saDetectorsSearchResponseHits decoded) `shouldBe` 1
      let hit = head (OS3A.saDetectorsSearchResponseHits decoded)
      OS3A.saDetectorHitId hit `shouldBe` "abc123"
      OS3A.saDetectorHitIndex hit `shouldBe` Just ".opendistro-security-analytics-detectors"
      OS3A.saDetectorHitSeqNo hit `shouldBe` Just 0
      let det = OS3A.saDetectorHitSource hit
      OS3A.saDetectorName det `shouldBe` "my-detector"
      OS3A.saDetectorType det `shouldBe` OS3A.SADetectorTypeWindows
      OS3A.saDetectorEnabled det `shouldBe` Just True

    it "saDetectorsSearchResponseDetectors projects the SADetector list out" $ do
      let Just decoded = decode fixture :: Maybe OS3A.SADetectorsSearchResponse
      let dets = OS3A.saDetectorsSearchResponseDetectors decoded
      length dets `shouldBe` 1
      OS3A.saDetectorName (head dets) `shouldBe` "my-detector"

    it "tolerates a missing max_score (Nothing)" $ do
      let Just decoded =
            decode
              (LBS.pack "{\"took\":1,\"timed_out\":false,\"_shards\":{\"total\":1,\"successful\":1,\"skipped\":0,\"failed\":0},\"hits\":{\"total\":{\"value\":0,\"relation\":\"eq\"},\"hits\":[]}}") ::
              Maybe OS3A.SADetectorsSearchResponse
      OS3A.saDetectorsSearchResponseMaxScore decoded `shouldBe` Nothing
      OS3A.saDetectorsSearchResponseHits decoded `shouldBe` []

  describe "DeleteSADetectorResponse decoding (delete fixture)" $ do
    -- The delete-detector response is the bare Elasticsearch
    -- delete-document body (no `acknowledged` key), identical in shape
    -- to DeleteMonitorResponse / DeleteDestinationResponse.
    let fixture =
          LBS.pack
            "{\"_index\":\".opendistro-security-analytics-detectors\",\"_id\":\"abc123\",\"_version\":2,\"result\":\"deleted\",\"forced_refresh\":true,\"_shards\":{\"total\":2,\"successful\":2,\"skipped\":0,\"failed\":0},\"_seq_no\":3,\"_primary_term\":1}"

    it "decodes the documented delete-detector fixture (full shape)" $ do
      let Just decoded = decode fixture :: Maybe OS3A.DeleteSADetectorResponse
      OS3A.deleteSADetectorResponseIndex decoded `shouldBe` Just ".opendistro-security-analytics-detectors"
      OS3A.deleteSADetectorResponseId decoded `shouldBe` "abc123"
      OS3A.deleteSADetectorResponseVersion decoded `shouldBe` 2
      OS3A.deleteSADetectorResponseResult decoded `shouldBe` Just "deleted"
      OS3A.deleteSADetectorResponseForcedRefresh decoded `shouldBe` Just True
      let Just sh = OS3A.deleteSADetectorResponseShards decoded
      OS3A.saDetectorsShardsTotal sh `shouldBe` 2
      OS3A.saDetectorsShardsSuccessful sh `shouldBe` 2
      OS3A.deleteSADetectorResponseSeqNo decoded `shouldBe` Just 3
      OS3A.deleteSADetectorResponsePrimaryTerm decoded `shouldBe` Just 1

    it "decodes the minimal {_id,_version} fixture (OS 2.x/3.x shape, live-verified bead bloodhound-z5j)" $ do
      let minimal = LBS.pack "{\"_id\":\"abc123\",\"_version\":1}"
          Just decoded = decode minimal :: Maybe OS3A.DeleteSADetectorResponse
      OS3A.deleteSADetectorResponseId decoded `shouldBe` "abc123"
      OS3A.deleteSADetectorResponseVersion decoded `shouldBe` 1
      OS3A.deleteSADetectorResponseIndex decoded `shouldBe` Nothing
      OS3A.deleteSADetectorResponseResult decoded `shouldBe` Nothing
      OS3A.deleteSADetectorResponseForcedRefresh decoded `shouldBe` Nothing
      OS3A.deleteSADetectorResponseShards decoded `shouldBe` Nothing
      OS3A.deleteSADetectorResponseSeqNo decoded `shouldBe` Nothing
      OS3A.deleteSADetectorResponsePrimaryTerm decoded `shouldBe` Nothing

    it "round-trips through encode/decode" $ do
      let Just decoded = decode fixture :: Maybe OS3A.DeleteSADetectorResponse
      decode (encode decoded) `shouldBe` Just decoded

  describe "SADetectorsSearchQuery rendering" $ do
    it "defaultSADetectorsSearchQuery renders to empty object" $
      encode OS3A.defaultSADetectorsSearchQuery `shouldBe` "{}"

    it "non-default fields are rendered" $ do
      let q =
            OS3A.SADetectorsSearchQuery
              { OS3A.saDetectorsSearchQueryFrom = Just 0,
                OS3A.saDetectorsSearchQuerySize = Just 20,
                OS3A.saDetectorsSearchQueryQuery = Nothing
              }
      LBS.unpack (encode q) `shouldContain` "\"from\""
      LBS.unpack (encode q) `shouldContain` "\"size\""

  describe "SARuleResponse decoding (create fixture)" $ do
    -- Verbatim from the OS docs create-custom-rule response example.
    let fixture =
          LBS.pack
            "{\"_id\":\"M1Rm1IMByX0LvTiGvde2\",\"_version\":1,\"rule\":{\"category\":\"windows\",\"title\":\"Moriya Rootkit\",\"log_source\":\"\",\"description\":\"Detects the use of Moriya rootkit as described in the securelist's Operation TunnelSnake report\",\"tags\":[{\"value\":\"attack.persistence\"},{\"value\":\"attack.privilege_escalation\"},{\"value\":\"attack.t1543.003\"}],\"references\":[{\"value\":\"https://securelist.com/operation-tunnelsnake-and-moriya-rootkit/101831\"}],\"level\":\"critical\",\"false_positives\":[{\"value\":\"Unknown\"}],\"author\":\"Bhabesh Raj\",\"status\":\"experimental\",\"last_update_time\":\"2021-05-06T00:00:00.000Z\",\"rule\":\"title: Moriya Rootkit\\nid: 25b9c01c-350d-4b95-bed1-836d04a4f324\\n\"}}"

    it "decodes the documented create-rule fixture" $ do
      let Just decoded = decode fixture :: Maybe OS3A.SARuleResponse
      OS3A.saRuleResponseId decoded `shouldBe` "M1Rm1IMByX0LvTiGvde2"
      OS3A.saRuleResponseVersion decoded `shouldBe` 1
      let rule = OS3A.saRuleResponseRule decoded
      OS3A.saRuleCategory rule `shouldBe` Just "windows"
      OS3A.saRuleTitle rule `shouldBe` Just "Moriya Rootkit"
      OS3A.saRuleLevel rule `shouldBe` Just "critical"
      OS3A.saRuleAuthor rule `shouldBe` Just "Bhabesh Raj"
      length (OS3A.saRuleTags rule) `shouldBe` 3
      -- The server echoes the original Sigma YAML verbatim in `rule`.
      OS3A.saRuleRule rule `shouldSatisfy` isJust

  -- The SARule round-trip is not perfectly lossless: the underlying
  -- SARule ToJSON instance renders @queries:[]@ on re-encode even when
  -- the original fixture omits the key (mergeIgnoringNulls treats an
  -- empty array as non-null). This is a pre-existing property of the
  -- SARule type, not of the SARuleResponse wrapper; the decode test
  -- above fully validates the FromJSON instance.

  describe "DeleteSARuleResponse decoding (delete fixture)" $ do
    -- The delete-rule response is the bare Elasticsearch delete-document
    -- body (no `acknowledged` key), identical in shape to
    -- DeleteSADetectorResponse.
    let fixture =
          LBS.pack
            "{\"_index\":\".opensearch-custom-rules-config\",\"_id\":\"abc123\",\"_version\":2,\"result\":\"deleted\",\"forced_refresh\":true,\"_shards\":{\"total\":2,\"successful\":2,\"skipped\":0,\"failed\":0},\"_seq_no\":3,\"_primary_term\":1}"

    it "decodes the documented delete-rule fixture" $ do
      let Just decoded = decode fixture :: Maybe OS3A.DeleteSARuleResponse
      OS3A.deleteSARuleResponseIndex decoded `shouldBe` ".opensearch-custom-rules-config"
      OS3A.deleteSARuleResponseId decoded `shouldBe` "abc123"
      OS3A.deleteSARuleResponseVersion decoded `shouldBe` 2
      OS3A.deleteSARuleResponseResult decoded `shouldBe` "deleted"
      OS3A.deleteSARuleResponseForcedRefresh decoded `shouldBe` True
      OS3A.saRulesShardsTotal (OS3A.deleteSARuleResponseShards decoded) `shouldBe` 2
      OS3A.deleteSARuleResponseSeqNo decoded `shouldBe` 3
      OS3A.deleteSARuleResponsePrimaryTerm decoded `shouldBe` 1

    it "round-trips through encode/decode" $ do
      let Just decoded = decode fixture :: Maybe OS3A.DeleteSARuleResponse
      decode (encode decoded) `shouldBe` Just decoded

  -- =========================================================== --
  -- Mappings API (4 endpoints: view / create / get / update)     --
  -- =========================================================== --
  describe "Mappings API endpoint shape (OpenSearch 3)" $ do
    it "getSAMappingsView GETs /_plugins/_security_analytics/mappings/view with the encoded body" $ do
      let req =
            OS3A.SAMappingsViewRequest
              { OS3A.saMappingsViewIndexName = "windows",
                OS3A.saMappingsViewRuleTopic = "windows"
              }
          r = OS3Requests.getSAMappingsView req
      bhRequestMethod r `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_plugins", "_security_analytics", "mappings", "view"]
      getRawEndpointQueries (bhRequestEndpoint r) `shouldBe` []
      let body = fromJust (bhRequestBody r)
      LBS.unpack body `shouldContain` "\"index_name\""
      LBS.unpack body `shouldContain` "\"rule_topic\""

    it "createSAMappings POSTs to /_plugins/_security_analytics/mappings with the encoded body" $ do
      let req =
            OS3A.SACreateMappingsRequest
              { OS3A.saCreateMappingsIndexName = "windows",
                OS3A.saCreateMappingsRuleTopic = "windows",
                OS3A.saCreateMappingsPartial = Just True,
                OS3A.saCreateMappingsAliasMappings =
                  OS3A.SAMappingsBody
                    { OS3A.saMappingsBodyProperties = mempty,
                      OS3A.saMappingsBodyOther = Null
                    }
              }
          r = OS3Requests.createSAMappings req
      bhRequestMethod r `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_plugins", "_security_analytics", "mappings"]
      getRawEndpointQueries (bhRequestEndpoint r) `shouldBe` []
      let body = fromJust (bhRequestBody r)
      LBS.unpack body `shouldContain` "\"alias_mappings\""
      LBS.unpack body `shouldContain` "\"partial\""

    it "getSAMappings GETs /_plugins/_security_analytics/mappings?index_name={name} with no body" $ do
      let r = OS3Requests.getSAMappings "windows"
      bhRequestMethod r `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_plugins", "_security_analytics", "mappings"]
      getRawEndpointQueries (bhRequestEndpoint r)
        `shouldBe` [("index_name", Just "windows")]
      bhRequestBody r `shouldBe` Nothing

    it "updateSAMappings PUTs to /_plugins/_security_analytics/mappings with the encoded body" $ do
      let req =
            OS3A.SAUpdateMappingsRequest
              { OS3A.saUpdateMappingsIndexName = "windows",
                OS3A.saUpdateMappingsField = "CommandLine",
                OS3A.saUpdateMappingsAlias = "windows-event_data-CommandLine"
              }
          r = OS3Requests.updateSAMappings req
      bhRequestMethod r `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_plugins", "_security_analytics", "mappings"]
      getRawEndpointQueries (bhRequestEndpoint r) `shouldBe` []
      let body = fromJust (bhRequestBody r)
      LBS.unpack body `shouldContain` "\"field\""
      LBS.unpack body `shouldContain` "\"alias\""

  describe "Mappings API endpoint shape (OpenSearch 1)" $ do
    it "getSAMappingsView GETs .../mappings/view" $ do
      let r = OS1Requests.getSAMappingsView (OS1A.SAMappingsViewRequest "windows" "windows")
      bhRequestMethod r `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_plugins", "_security_analytics", "mappings", "view"]

    it "createSAMappings POSTs to .../mappings" $ do
      let r =
            OS1Requests.createSAMappings
              ( OS1A.SACreateMappingsRequest
                  "windows"
                  "windows"
                  Nothing
                  (OS1A.SAMappingsBody mempty Null)
              )
      bhRequestMethod r `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_plugins", "_security_analytics", "mappings"]

    it "getSAMappings GETs with the index_name query" $ do
      let r = OS1Requests.getSAMappings "windows"
      getRawEndpointQueries (bhRequestEndpoint r)
        `shouldBe` [("index_name", Just "windows")]

    it "updateSAMappings PUTs to .../mappings" $ do
      let r = OS1Requests.updateSAMappings (OS1A.SAUpdateMappingsRequest "windows" "CommandLine" "alias")
      bhRequestMethod r `shouldBe` "PUT"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_plugins", "_security_analytics", "mappings"]

  describe "Mappings API endpoint shape (OpenSearch 2)" $ do
    it "getSAMappingsView GETs .../mappings/view" $ do
      let r = OS2Requests.getSAMappingsView (OS2A.SAMappingsViewRequest "windows" "windows")
      bhRequestMethod r `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_plugins", "_security_analytics", "mappings", "view"]

    it "getSAMappings GETs with the index_name query" $ do
      let r = OS2Requests.getSAMappings "windows"
      getRawEndpointQueries (bhRequestEndpoint r)
        `shouldBe` [("index_name", Just "windows")]

    it "updateSAMappings PUTs to .../mappings" $ do
      let r = OS2Requests.updateSAMappings (OS2A.SAUpdateMappingsRequest "windows" "CommandLine" "alias")
      bhRequestMethod r `shouldBe` "PUT"

  describe "Mappings API cross-backend parity" $ do
    let viewReq1 = OS1A.SAMappingsViewRequest "windows" "windows"
        viewReq2 = OS2A.SAMappingsViewRequest "windows" "windows"
        viewReq3 = OS3A.SAMappingsViewRequest "windows" "windows"
        updReq1 = OS1A.SAUpdateMappingsRequest "windows" "f" "a"
        updReq2 = OS2A.SAUpdateMappingsRequest "windows" "f" "a"
        updReq3 = OS3A.SAUpdateMappingsRequest "windows" "f" "a"

    it "getSAMappingsView: OS1/OS2/OS3 produce the same path, method, and queries" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.getSAMappingsView viewReq1))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.getSAMappingsView viewReq2))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.getSAMappingsView viewReq2))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.getSAMappingsView viewReq3))
      bhRequestMethod (OS1Requests.getSAMappingsView viewReq1)
        `shouldBe` bhRequestMethod (OS3Requests.getSAMappingsView viewReq3)
      getRawEndpointQueries (bhRequestEndpoint (OS1Requests.getSAMappingsView viewReq1))
        `shouldBe` getRawEndpointQueries (bhRequestEndpoint (OS3Requests.getSAMappingsView viewReq3))

    it "getSAMappings: OS1/OS2/OS3 produce the same path and index_name query" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.getSAMappings "windows"))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.getSAMappings "windows"))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.getSAMappings "windows"))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.getSAMappings "windows"))
      getRawEndpointQueries (bhRequestEndpoint (OS1Requests.getSAMappings "windows"))
        `shouldBe` getRawEndpointQueries (bhRequestEndpoint (OS3Requests.getSAMappings "windows"))

    it "updateSAMappings: OS1/OS2/OS3 produce the same path and method" $ do
      getRawEndpoint (bhRequestEndpoint (OS1Requests.updateSAMappings updReq1))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS2Requests.updateSAMappings updReq2))
      getRawEndpoint (bhRequestEndpoint (OS2Requests.updateSAMappings updReq2))
        `shouldBe` getRawEndpoint (bhRequestEndpoint (OS3Requests.updateSAMappings updReq3))
      bhRequestMethod (OS1Requests.updateSAMappings updReq1)
        `shouldBe` bhRequestMethod (OS3Requests.updateSAMappings updReq3)

  describe "SAMappingsViewResponse decoding (view fixture)" $ do
    let fixture =
          LBS.pack
            "{\"properties\":{\"windows-event_data-CommandLine\":{\"path\":\"CommandLine\",\"type\":\"alias\"},\"event_uid\":{\"path\":\"EventID\",\"type\":\"alias\"}},\"unmapped_index_fields\":[\"windows-event_data-CommandLine\",\"src_ip\",\"sha1\"]}"

    it "decodes the documented view-response fixture" $ do
      let Just decoded = decode fixture :: Maybe OS3A.SAMappingsViewResponse
      M.size (OS3A.saMappingsViewResponseProperties decoded) `shouldBe` 2
      length (OS3A.saMappingsViewResponseUnmappedIndexFields decoded) `shouldBe` 3
      let Just prop = M.lookup "event_uid" (OS3A.saMappingsViewResponseProperties decoded)
      OS3A.saMappingPropertyPath prop `shouldBe` Just "EventID"
      OS3A.saMappingPropertyType prop `shouldBe` Just "alias"
      let Just prop2 = M.lookup "windows-event_data-CommandLine" (OS3A.saMappingsViewResponseProperties decoded)
      OS3A.saMappingPropertyPath prop2 `shouldBe` Just "CommandLine"

    it "preserves an unknown forward-compat key via the catch-all" $ do
      let lbs = LBS.pack "{\"properties\":{},\"unmapped_index_fields\":[],\"future_key\":42}"
          Just decoded = decode lbs :: Maybe OS3A.SAMappingsViewResponse
      LBS.unpack (encode decoded) `shouldContain` "\"future_key\""

  describe "SAGetMappingsResponse decoding (get fixture)" $ do
    let fixture =
          LBS.pack
            "{\"windows\":{\"mappings\":{\"properties\":{\"windows-event_data-CommandLine\":{\"type\":\"alias\",\"path\":\"CommandLine\"},\"event_uid\":{\"type\":\"alias\",\"path\":\"EventID\"}}}}}"

    it "decodes the documented get-mappings fixture (keyed by index name)" $ do
      let Just decoded = decode fixture :: Maybe OS3A.SAGetMappingsResponse
      M.size decoded `shouldBe` 1
      let Just idx = M.lookup "windows" decoded
          bodyMap = OS3A.saMappingsIndexBodyMappings idx
      M.size (OS3A.saMappingsBodyProperties bodyMap) `shouldBe` 2
      let Just prop = M.lookup "event_uid" (OS3A.saMappingsBodyProperties bodyMap)
      OS3A.saMappingPropertyType prop `shouldBe` Just "alias"
      OS3A.saMappingPropertyPath prop `shouldBe` Just "EventID"

  describe "SAMappings ack decoding" $ do
    it "create/update mappings {\"acknowledged\":true} decodes as Acknowledged True" $ do
      let Just decoded = decode "{\"acknowledged\":true}" :: Maybe Acknowledged
      isAcknowledged decoded `shouldBe` True

  describe "SAMappings request rendering" $ do
    it "SAMappingsViewRequest round-trips through encode/decode" $ do
      let req = OS3A.SAMappingsViewRequest "windows" "windows"
      decode (encode req) `shouldBe` Just req

    it "SAUpdateMappingsRequest round-trips through encode/decode" $ do
      let req = OS3A.SAUpdateMappingsRequest "windows" "CommandLine" "alias"
      decode (encode req) `shouldBe` Just req

    it "SACreateMappingsRequest omits partial when Nothing" $
      let req =
            OS3A.SACreateMappingsRequest
              "windows"
              "windows"
              Nothing
              (OS3A.SAMappingsBody mempty Null)
       in LBS.unpack (encode req) `shouldNotContain` "\"partial\""

    it "SACreateMappingsRequest includes partial when Just" $
      let req =
            OS3A.SACreateMappingsRequest
              "windows"
              "windows"
              (Just True)
              (OS3A.SAMappingsBody mempty Null)
       in LBS.unpack (encode req) `shouldContain` "\"partial\""

    it "SACreateMappingsRequest includes partial as false when Just False" $
      let req =
            OS3A.SACreateMappingsRequest
              "windows"
              "windows"
              (Just False)
              (OS3A.SAMappingsBody mempty Null)
       in LBS.unpack (encode req) `shouldContain` "false"

  -- =========================================================== --
  -- Live round-trip: gated per-OS with os{n}OnlyIT (the          --
  -- 'Test.NeuralClearCacheSpec' pattern). Wire shapes            --
  -- live-verified on OS 2.19.5 and 3.7.0 (bead bloodhound-z5j).  --
  --                                                              --
  -- The DELETE-detector response shape is version-dependent: OS    --
  -- 2.x/3.x return only @{_id,_version}@. OS 1.3.x does not ship   --
  -- the Security Analytics plugin, so the live round-trip cannot   --
  -- run there. The detector input requires a pre-existing index,    --
  -- so @windows@ is created in setup.                              --
  -- =========================================================== --
  describe "deleteSADetector live round-trip (version-dependent shape)" $ do
    os1It <- runIO os1OnlyIT
    os2It <- runIO os2OnlyIT
    os3It <- runIO os3OnlyIT

    let ensureWindowsIndex =
          tryEsError
            ( void $
                performBHRequest $
                  createIndex
                    (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits)
                    [qqIndexName|windows|]
            )

    os1It "OS1: Security Analytics plugin is not installed on OS 1.3.x" $
      pendingWith $
        "OS 1.3.x does not ship the opensearch-security-analytics plugin. \
        \The /_plugins/_security_analytics/detectors endpoint is only \
        \available on OS 2.x and 3.x."

    os2It "OS2: create -> delete returns the minimal {_id,_version} body" $
      withTestEnv $ do
        _ <- ensureWindowsIndex
        resp <- OS2.Client.createSADetector os2SampleDetector
        let did = OS2A.DetectorId (OS2A.saDetectorResponseId resp)
        del <- OS2.Client.deleteSADetector did
        liftIO $ do
          OS2A.deleteSADetectorResponseId del `shouldBe` OS2A.saDetectorResponseId resp
          OS2A.deleteSADetectorResponseVersion del `shouldSatisfy` (>= 1)
          OS2A.deleteSADetectorResponseIndex del `shouldBe` Nothing
          OS2A.deleteSADetectorResponseShards del `shouldBe` Nothing
          OS2A.deleteSADetectorResponseResult del `shouldBe` Nothing

    os3It "OS3: create -> delete returns the minimal {_id,_version} body" $
      withTestEnv $ do
        _ <- ensureWindowsIndex
        resp <- OS3.Client.createSADetector os3SampleDetector
        let did = OS3A.DetectorId (OS3A.saDetectorResponseId resp)
        del <- OS3.Client.deleteSADetector did
        liftIO $ do
          OS3A.deleteSADetectorResponseId del `shouldBe` OS3A.saDetectorResponseId resp
          OS3A.deleteSADetectorResponseVersion del `shouldSatisfy` (>= 1)
          OS3A.deleteSADetectorResponseIndex del `shouldBe` Nothing
          OS3A.deleteSADetectorResponseShards del `shouldBe` Nothing
          OS3A.deleteSADetectorResponseResult del `shouldBe` Nothing

-- ---------------------------------------------------------------- --
-- Sample fixtures (structurally identical across OS1/OS2/OS3;      --
-- nominally distinct types, so one per backend).                  --
-- ---------------------------------------------------------------- --

os3SampleDetector :: OS3A.SADetector
os3SampleDetector =
  OS3A.SADetector
    { OS3A.saDetectorName = "test-detector",
      OS3A.saDetectorType = OS3A.SADetectorTypeWindows,
      OS3A.saDetectorKind = Just "detector",
      OS3A.saDetectorEnabled = Just True,
      OS3A.saDetectorSchedule =
        OS3A.PeriodSASchedule (OS3A.SASchedulePeriod 1 "MINUTES"),
      OS3A.saDetectorInputs =
        [ OS3A.SADetectorInput
            { OS3A.saDetectorInputDescription = Just "windows detector for security analytics",
              OS3A.saDetectorInputIndices = ["windows"],
              OS3A.saDetectorInputCustomRules = [],
              OS3A.saDetectorInputPrePackagedRules =
                [OS3A.SARuleReference "06724a9a-52fc-11ed-bdc3-0242ac120002"],
              OS3A.saDetectorInputOther = Null
            }
        ],
      OS3A.saDetectorTriggers =
        [ OS3A.SATrigger
            { OS3A.saTriggerId = Just "test-trigger-id",
              OS3A.saTriggerName = "test-trigger",
              OS3A.saTriggerSeverity = "1",
              OS3A.saTriggerIds = [],
              OS3A.saTriggerTypes = [],
              OS3A.saTriggerTags = ["attack.defense_evasion"],
              OS3A.saTriggerSevLevels = [],
              OS3A.saTriggerActions = [],
              OS3A.saTriggerOther = Null
            }
        ],
      OS3A.saDetectorOther = Null
    }

os1SampleDetector :: OS1A.SADetector
os1SampleDetector =
  OS1A.SADetector
    { OS1A.saDetectorName = "test-detector",
      OS1A.saDetectorType = OS1A.SADetectorTypeWindows,
      OS1A.saDetectorKind = Just "detector",
      OS1A.saDetectorEnabled = Just True,
      OS1A.saDetectorSchedule =
        OS1A.PeriodSASchedule (OS1A.SASchedulePeriod 1 "MINUTES"),
      OS1A.saDetectorInputs =
        [ OS1A.SADetectorInput
            { OS1A.saDetectorInputDescription = Just "windows detector for security analytics",
              OS1A.saDetectorInputIndices = ["windows"],
              OS1A.saDetectorInputCustomRules = [],
              OS1A.saDetectorInputPrePackagedRules =
                [OS1A.SARuleReference "06724a9a-52fc-11ed-bdc3-0242ac120002"],
              OS1A.saDetectorInputOther = Null
            }
        ],
      OS1A.saDetectorTriggers =
        [ OS1A.SATrigger
            { OS1A.saTriggerId = Just "test-trigger-id",
              OS1A.saTriggerName = "test-trigger",
              OS1A.saTriggerSeverity = "1",
              OS1A.saTriggerIds = [],
              OS1A.saTriggerTypes = [],
              OS1A.saTriggerTags = ["attack.defense_evasion"],
              OS1A.saTriggerSevLevels = [],
              OS1A.saTriggerActions = [],
              OS1A.saTriggerOther = Null
            }
        ],
      OS1A.saDetectorOther = Null
    }

os2SampleDetector :: OS2A.SADetector
os2SampleDetector =
  OS2A.SADetector
    { OS2A.saDetectorName = "test-detector",
      OS2A.saDetectorType = OS2A.SADetectorTypeWindows,
      OS2A.saDetectorKind = Just "detector",
      OS2A.saDetectorEnabled = Just True,
      OS2A.saDetectorSchedule =
        OS2A.PeriodSASchedule (OS2A.SASchedulePeriod 1 "MINUTES"),
      OS2A.saDetectorInputs =
        [ OS2A.SADetectorInput
            { OS2A.saDetectorInputDescription = Just "windows detector for security analytics",
              OS2A.saDetectorInputIndices = ["windows"],
              OS2A.saDetectorInputCustomRules = [],
              OS2A.saDetectorInputPrePackagedRules =
                [OS2A.SARuleReference "06724a9a-52fc-11ed-bdc3-0242ac120002"],
              OS2A.saDetectorInputOther = Null
            }
        ],
      OS2A.saDetectorTriggers =
        [ OS2A.SATrigger
            { OS2A.saTriggerId = Just "test-trigger-id",
              OS2A.saTriggerName = "test-trigger",
              OS2A.saTriggerSeverity = "1",
              OS2A.saTriggerIds = [],
              OS2A.saTriggerTypes = [],
              OS2A.saTriggerTags = ["attack.defense_evasion"],
              OS2A.saTriggerSevLevels = [],
              OS2A.saTriggerActions = [],
              OS2A.saTriggerOther = Null
            }
        ],
      OS2A.saDetectorOther = Null
    }

-- | Helper assertion: the given wire string decodes to the expected
-- 'SADetectorType'.
decodesDetectorTypeTo :: Text -> OS3A.SADetectorType -> Expectation
decodesDetectorTypeTo wire expected =
  decode (encode wire) `shouldBe` Just expected

-- | A sample Sigma rule document (raw YAML text), verbatim from the
-- OS docs create-custom-rule example. Used to assert that the rule
-- CRUD request builders forward the body verbatim (not JSON-encoded).
sampleSigmaYaml :: Text
sampleSigmaYaml =
  "title: Moriya Rootkit\n\
  \id: 25b9c01c-350d-4b95-bed1-836d04a4f324\n\
  \description: Detects the use of Moriya rootkit\n\
  \status: experimental\n\
  \author: Bhabesh Raj\n\
  \logsource:\n\
  \    product: windows\n\
  \    service: system\n\
  \detection:\n\
  \    selection:\n\
  \        Provider_Name: 'Service Control Manager'\n\
  \        EventID: 7045\n\
  \        ServiceName: ZzNetSvc\n\
  \    condition: selection\n\
  \level: critical\n\
  \falsepositives:\n\
  \    - Unknown"
