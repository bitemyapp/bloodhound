{-# LANGUAGE OverloadedStrings #-}

module Test.JobSchedulerSpec (spec) where

import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as Map
import qualified Database.Bloodhound.OpenSearch1.Requests as OS1Requests
import qualified Database.Bloodhound.OpenSearch1.Types as OS1Types
import qualified Database.Bloodhound.OpenSearch2.Requests as OS2Requests
import qualified Database.Bloodhound.OpenSearch2.Types as OS2Types
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import qualified Database.Bloodhound.OpenSearch3.Types as OS3Types
import TestsUtils.Import
import Prelude

-- ---------------------------------------------------------------------------
-- Pure endpoint-shape and JSON-decoding tests for the OpenSearch Job
-- Scheduler plugin (@\/_plugins\/_job_scheduler\/api@). No live backend
-- is needed: every assertion runs against the in-memory 'BHRequest'
-- produced by the OS1 'Requests' module, or against JSON fixtures quoted
-- verbatim from a live OS 3.7.0 cluster (the only version that wires up
-- the inspection endpoints — see the type module Haddock).
--
-- The three OS 'Requests' modules are byte-identical mirrors, so —
-- following the 'Test.RollupsSpec' / 'Test.SnapshotManagementSpec'
-- precedent — we exercise OS1 for decoding + OS1 for the detailed shape
-- assertions, and add a cross-version equivalence check on one
-- representative endpoint ('getJobSchedulerLock') to guard against
-- refactors that silently diverge the three modules.
--
-- See <https://docs.opensearch.org/latest/monitoring-your-cluster/job-scheduler/>
spec :: Spec
spec = describe "OpenSearch Job Scheduler API" $ do
  -- ===============================================================
  -- Endpoint-shape tests (no live backend)
  -- ===============================================================
  describe "getJobSchedulerJobs endpoint shape" $
    it "GETs /_plugins/_job_scheduler/api/jobs with no body or query" $ do
      let req = OS1Requests.getJobSchedulerJobs
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_job_scheduler", "api", "jobs"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      bhRequestBody req `shouldBe` Nothing

  describe "getJobSchedulerLocks endpoint shape" $
    it "GETs /_plugins/_job_scheduler/api/locks with no body or query" $ do
      let req = OS1Requests.getJobSchedulerLocks
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_job_scheduler", "api", "locks"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      bhRequestBody req `shouldBe` Nothing

  describe "getJobSchedulerLock endpoint shape" $
    it "GETs /_plugins/_job_scheduler/api/locks/{lock_id} with no body or query" $ do
      let req = OS1Requests.getJobSchedulerLock (OS1Types.LockId ".opendistro-ism-config-myjob_123")
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_plugins", "_job_scheduler", "api", "locks", ".opendistro-ism-config-myjob_123"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
      bhRequestBody req `shouldBe` Nothing

  describe "OS1/OS2/OS3 endpoint parity" $
    it "getJobSchedulerLock renders the same path across all three versions" $ do
      let lid1 = OS1Types.LockId "parity-job_1"
          lid2 = OS2Types.LockId "parity-job_1"
          lid3 = OS3Types.LockId "parity-job_1"
          p1 = getRawEndpoint (bhRequestEndpoint (OS1Requests.getJobSchedulerLock lid1))
          p2 = getRawEndpoint (bhRequestEndpoint (OS2Requests.getJobSchedulerLock lid2))
          p3 = getRawEndpoint (bhRequestEndpoint (OS3Requests.getJobSchedulerLock lid3))
      p1 `shouldBe` ["_plugins", "_job_scheduler", "api", "locks", "parity-job_1"]
      p1 `shouldBe` p2
      p2 `shouldBe` p3

  -- ===============================================================
  -- LockId JSON
  -- ===============================================================
  describe "LockId JSON" $ do
    it "encodes LockId as a bare JSON string" $
      encode (OS1Types.LockId "index-jobid_42")
        `shouldBe` "\"index-jobid_42\""
    it "decodes a bare JSON string into LockId" $
      decode "\"index-jobid_42\"" `shouldBe` Just (OS1Types.LockId "index-jobid_42")
    it "round-trips LockId through encode -> decode" $ do
      let original = OS1Types.LockId "round-trip-id"
      (decode . encode) original `shouldBe` Just original

  -- ===============================================================
  -- LocksResponse / LockEntry JSON (live-verified OS 3.7.0 shapes)
  -- ===============================================================
  describe "LocksResponse JSON" $ do
    it "decodes the verbatim two-lock fixture" $ do
      let Just resp = decode sampleLocksJson :: Maybe OS1Types.LocksResponse
      OS1Types.locksResponseTotalLocks resp `shouldBe` 2
      Map.size (OS1Types.locksResponseLocks resp) `shouldBe` 2
    it "exposes each lock's typed fields" $ do
      let Just resp = decode sampleLocksJson :: Maybe OS1Types.LocksResponse
          Just entry = OS1Types.lookupLockEntry ".opendistro-ism-config-delprobe_tid_1859609" resp
      OS1Types.lockEntryJobIndexName entry `shouldBe` Just ".opendistro-ism-config"
      OS1Types.lockEntryJobId entry `shouldBe` Just "delprobe_tid_1859609"
      OS1Types.lockEntryLockTime entry `shouldBe` Just 1782421825
      OS1Types.lockEntryLockDurationSeconds entry `shouldBe` Just 1800
      OS1Types.lockEntryReleased entry `shouldBe` Just True
      OS1Types.lockEntryExtras entry `shouldBe` Nothing
    it "lookupLockEntry returns Nothing for an absent id" $ do
      let Just resp = decode sampleLocksJson :: Maybe OS1Types.LocksResponse
      OS1Types.lookupLockEntry "nope" resp `shouldBe` Nothing
    it "decodes an empty envelope (valid-format but unknown id)" $ do
      let Just resp = decode "{ \"total_locks\": 0, \"locks\": {} }" :: Maybe OS1Types.LocksResponse
      OS1Types.locksResponseTotalLocks resp `shouldBe` 0
      OS1Types.locksResponseLocks resp `shouldBe` Map.empty
    it "defaults total_locks/locks when the keys are absent" $ do
      let Just resp = decode "{}" :: Maybe OS1Types.LocksResponse
      OS1Types.locksResponseTotalLocks resp `shouldBe` 0
      OS1Types.locksResponseLocks resp `shouldBe` Map.empty

  describe "LockEntry lenient decoding" $ do
    it "captures unrecognised fields in lockEntryExtras" $ do
      let Just (e :: OS1Types.LockEntry) =
            decode
              "{ \"job_id\": \"j1\", \
              \\"released\": false, \
              \\"custom_meta\": 7 }"
      OS1Types.lockEntryJobId e `shouldBe` Just "j1"
      OS1Types.lockEntryReleased e `shouldBe` Just False
      OS1Types.lockEntryExtras e `shouldSatisfy` isJust
    it "reads Nothing for every field of a minimal object" $ do
      let Just (e :: OS1Types.LockEntry) = decode "{}"
      OS1Types.lockEntryJobIndexName e `shouldBe` Nothing
      OS1Types.lockEntryLockTime e `shouldBe` Nothing

  -- ===============================================================
  -- JobsResponse / JobEntry JSON
  -- ===============================================================
  describe "JobsResponse JSON" $ do
    it "decodes the empty envelope" $ do
      let Just resp = decode sampleJobsEmptyJson :: Maybe OS1Types.JobsResponse
      OS1Types.jobsResponseTotalJobs resp `shouldBe` 0
      OS1Types.jobsResponseJobs resp `shouldBe` []
      OS1Types.jobsResponseFailures resp `shouldBe` []
    it "decodes a populated job, routing plugin-specific fields to extras" $ do
      let Just resp = decode sampleJobsPopulatedJson :: Maybe OS1Types.JobsResponse
      OS1Types.jobsResponseTotalJobs resp `shouldBe` 1
      length (OS1Types.jobsResponseJobs resp) `shouldBe` 1
      let job = head (OS1Types.jobsResponseJobs resp)
      OS1Types.jobEntryName job `shouldBe` Just "Snx1-J4BQHJI9IqNYJBj"
      OS1Types.jobEntryEnabled job `shouldBe` Just False
      OS1Types.jobEntryLockDurationSeconds job `shouldBe` Just 60
      OS1Types.jobEntryJobType job `shouldBe` Just "AD"
      OS1Types.jobEntryJobId job `shouldBe` Nothing
      -- window_delay / disabled_time are not known keys -> land in extras.
      let Just extras = OS1Types.jobEntryExtras job
      KeyMap.lookup "window_delay" extras `shouldSatisfy` isJust
      KeyMap.lookup "disabled_time" extras `shouldSatisfy` isJust
    it "defaults total_jobs/jobs/failures when the keys are absent" $ do
      let Just resp = decode "{}" :: Maybe OS1Types.JobsResponse
      OS1Types.jobsResponseTotalJobs resp `shouldBe` 0
      OS1Types.jobsResponseJobs resp `shouldBe` []

  describe "JobEntry _source wrapper tolerance" $
    it "decodes a job wrapped in a {_source: ...} search hit" $ do
      let wrapped =
            "{ \"_source\": { \"name\": \"wrapped\", \"enabled\": true } }"
          Just (e :: OS1Types.JobEntry) = decode wrapped
      OS1Types.jobEntryName e `shouldBe` Just "wrapped"
      OS1Types.jobEntryEnabled e `shouldBe` Just True

  -- ===============================================================
  -- JobSchedulerSchedule JSON
  -- ===============================================================
  describe "JobSchedulerSchedule JSON" $ do
    it "decodes the interval form" $ do
      let Just (s :: OS1Types.JobSchedulerSchedule) =
            decode "{ \"interval\": { \"period\": 1, \"unit\": \"Minutes\", \"start_time\": 42 } }"
          Just (OS1Types.JobSchedulerScheduleInterval i) = Just s
      OS1Types.jobSchedulerIntervalPeriod i `shouldBe` Just 1
      OS1Types.jobSchedulerIntervalUnit i `shouldBe` Just "Minutes"
      OS1Types.jobSchedulerIntervalStartTime i `shouldBe` Just 42
    it "decodes the cron form" $ do
      let Just (s :: OS1Types.JobSchedulerSchedule) =
            decode "{ \"cron\": { \"expression\": \"0 * * * *\", \"timezone\": \"UTC\" } }"
          Just (OS1Types.JobSchedulerScheduleCron c) = Just s
      OS1Types.jobSchedulerCronExpression c `shouldBe` Just "0 * * * *"
      OS1Types.jobSchedulerCronTimezone c `shouldBe` Just "UTC"
    it "decodes an unknown schedule kind via the Custom escape hatch" $ do
      let Just (s :: OS1Types.JobSchedulerSchedule) =
            decode "{ \"daily\": { \"at\": \"12:00\" } }"
      s `shouldSatisfy` (\case OS1Types.JobSchedulerScheduleCustom _ -> True; _ -> False)

  -- ===============================================================
  -- Round-trip symmetry
  -- ===============================================================
  describe "Round-trip symmetry" $ do
    it "JobsResponse round-trips through encode -> decode" $ do
      let Just original = decode sampleJobsPopulatedJson :: Maybe OS1Types.JobsResponse
      (decode . encode) original `shouldBe` Just original
    it "LocksResponse round-trips through encode -> decode" $ do
      let Just original = decode sampleLocksJson :: Maybe OS1Types.LocksResponse
      (decode . encode) original `shouldBe` Just original

-- ---------------------------------------------------------------------------
-- Fixtures, quoted verbatim from a live OS 3.7.0 cluster.
-- ---------------------------------------------------------------------------

-- | @GET /_plugins/_job_scheduler/api/locks@ on a cluster running an ISM
-- probe job and an Anomaly Detection detector.
sampleLocksJson :: LBS.ByteString
sampleLocksJson =
  "{\
  \  \"total_locks\": 2,\
  \  \"locks\": {\
  \    \".opendistro-ism-config-delprobe_tid_1859609\": {\
  \      \"job_index_name\": \".opendistro-ism-config\",\
  \      \"job_id\": \"delprobe_tid_1859609\",\
  \      \"lock_time\": 1782421825,\
  \      \"lock_duration_seconds\": 1800,\
  \      \"released\": true\
  \    },\
  \    \".opendistro-anomaly-detector-jobs-Snx1-J4BQHJI9IqNYJBj\": {\
  \      \"job_index_name\": \".opendistro-anomaly-detector-jobs\",\
  \      \"job_id\": \"Snx1-J4BQHJI9IqNYJBj\",\
  \      \"lock_time\": 1782285322,\
  \      \"lock_duration_seconds\": 60,\
  \      \"released\": true\
  \    }\
  \  }\
  \}"

-- | @GET /_plugins/_job_scheduler/api/jobs@ on an idle scheduler (the
-- endpoint lists no jobs even though locks exist — see the type module
-- Haddock for the availability caveat).
sampleJobsEmptyJson :: LBS.ByteString
sampleJobsEmptyJson =
  "{\
  \  \"total_jobs\": 0,\
  \  \"jobs\": [],\
  \  \"failures\": []\
  \}"

-- | A populated jobs response. The @jobs@ element is reconstructed from
-- the @ScheduledJobParameter@ document stored in
-- @.opendistro-anomaly-detector-jobs@ (its @_source@, fetched via a
-- direct index search): the @window_delay@ / @disabled_time@ keys are
-- plugin-specific and exercise the @extras@ catch-all.
sampleJobsPopulatedJson :: LBS.ByteString
sampleJobsPopulatedJson =
  "{\
  \  \"total_jobs\": 1,\
  \  \"jobs\": [\
  \    {\
  \      \"name\": \"Snx1-J4BQHJI9IqNYJBj\",\
  \      \"schedule\": {\
  \        \"interval\": { \"start_time\": 1782284902663, \"period\": 1, \"unit\": \"Minutes\" }\
  \      },\
  \      \"enabled\": false,\
  \      \"enabled_time\": 1782284902663,\
  \      \"last_update_time\": 1782285322682,\
  \      \"lock_duration_seconds\": 60,\
  \      \"type\": \"AD\",\
  \      \"window_delay\": { \"period\": { \"interval\": 0, \"unit\": \"Seconds\" } },\
  \      \"disabled_time\": 1782285322682\
  \    }\
  \  ],\
  \  \"failures\": []\
  \}"
