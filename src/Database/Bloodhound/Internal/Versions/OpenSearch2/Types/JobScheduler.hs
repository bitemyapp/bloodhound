{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.JobScheduler
  ( LockId (..),
    JobsResponse (..),
    JobEntry (..),
    JobSchedulerSchedule (..),
    JobSchedulerCron (..),
    JobSchedulerInterval (..),
    LocksResponse (..),
    LockEntry (..),
    lookupLockEntry,
  )
where

import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import Database.Bloodhound.Internal.Utils.Imports

-- $overview
--
-- The OpenSearch Job Scheduler plugin
-- (<https://docs.opensearch.org/2.18/monitoring-your-cluster/job-scheduler/>)
-- is a backing plugin: it does not run on its own but provides the
-- scheduling + distributed-locking primitives that ISM, Snapshot
-- Management, Index Rollups, Index Transforms, Anomaly Detection and
-- Alerting build on top of. Its own REST surface is intentionally tiny
-- and read-only, exposing two resources under
-- @\/_plugins\/_job_scheduler\/api@:
--
-- * @GET ...\/api\/jobs@ — list every scheduled job the scheduler is
--   tracking, returning a 'JobsResponse'
--   (@{total_jobs, jobs, failures}@).
-- * @GET ...\/api\/locks@ and @GET ...\/api\/locks\/{lock_id}@ — list
--   or look up the distributed locks the scheduler holds, returning a
--   'LocksResponse' (@{total_locks, locks}@). The @locks@ object is a
--   'Map' keyed by the lock's document id; each value is a 'LockEntry'
--   (@job_index_name@, @job_id@, @lock_time@, @lock_duration_seconds@,
--   @released@).
--
-- /Availability caveat:/ the @\/api\/jobs@ and @\/api\/locks@ REST
-- handlers are only registered on OpenSearch 3.x. A 1.x or 2.x cluster
-- answers @404 no handler found@ even when the @opensearch-job-scheduler@
-- plugin is installed (the plugin is present — it backs ISM/Alerting —
-- but the inspection endpoints were not wired up until OS 3). Bloodhound
-- ships the surface on OS1, OS2 and OS3 for API uniformity; on an older
-- cluster the request surfaces as a 'StatusDependant' 'EsError' rather
-- than throwing.
--
-- /Shape caveat:/ the official docs do not publish field tables for this
-- backing plugin (unlike Rollups / Snapshot Management). The shapes below
-- were live-verified against an OS 3.7.0 cluster. Every field is
-- 'Maybe' and every record carries an @extras@ catch-all, so a decode
-- never fails on an unknown or missing key — the typed accessors simply
-- read 'Nothing' and the raw key lands in @extras@. This is the same
-- lenient stance the @SMSnapshotConfig@ type takes for its
-- passthrough block.
--
-- This module is triplicated byte-for-byte across OS1, OS2 and OS3 (only
-- the module name and the doc URL above differ), mirroring the ISM /
-- Alerting / Rollups / SnapshotManagement convention.

-- | Identifies a lock in the
-- @\/_plugins\/_job_scheduler\/api\/locks\/{lock_id}@ URL path. Wraps
-- 'Text' so it round-trips through JSON as a bare string but is distinct
-- at the Haskell type level.
--
-- The scheduler requires the id to be in the @index-jobid@ format
-- (e.g. @.opendistro-ism-config-myjob_123@); any other shape is rejected
-- by the server with @400 illegal_argument_exception@. We do not enforce
-- the format client-side — the caller is responsible for supplying a
-- well-formed id, and a malformed one surfaces as an 'EsError' via
-- 'StatusDependant'.
newtype LockId = LockId {unLockId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- =========================================================================
-- Jobs
-- =========================================================================

-- | Response body of @GET \/_plugins\/_job_scheduler\/api\/jobs@. The
-- @jobs@ array carries one 'JobEntry' per scheduled job; @failures@ lists
-- indices that could not be queried (shape undocumented, kept opaque as
-- 'Value'); @total_jobs@ is the count of @jobs@.
--
-- See 'JobEntry' for the per-job field caveats.
data JobsResponse = JobsResponse
  { jobsResponseTotalJobs :: Int,
    jobsResponseJobs :: [JobEntry],
    jobsResponseFailures :: [Value]
  }
  deriving stock (Eq, Show)

instance FromJSON JobsResponse where
  parseJSON = withObject "JobsResponse" $ \o -> do
    jobsResponseTotalJobs <- o .:? "total_jobs" .!= 0
    jobsResponseJobs <- o .:? "jobs" .!= []
    jobsResponseFailures <- o .:? "failures" .!= []
    pure JobsResponse {..}

instance ToJSON JobsResponse where
  toJSON JobsResponse {..} =
    object
      [ "total_jobs" .= jobsResponseTotalJobs,
        "jobs" .= jobsResponseJobs,
        "failures" .= jobsResponseFailures
      ]

-- | One scheduled job as returned by the Jobs API. The Job Scheduler
-- plugin persists jobs as @ScheduledJobParameter@ documents in a config
-- index (@.opendistro-ism-config@, @.opendistro-anomaly-detector-jobs@,
-- ...); the API serialises those documents with the fields modelled
-- here. The official docs do not publish a field table for this shape, so
-- every field is 'Maybe' and anything unrecognised lands in
-- 'jobEntryExtras' — the decode therefore never fails on a newer /
-- plugin-specific job document.
--
-- The decoder also accepts a search-hit wrapper (@{_source: {...}}@), so
-- it is robust if the server ever wraps the job in a hit envelope.
data JobEntry = JobEntry
  { jobEntryJobId :: Maybe Text,
    jobEntryName :: Maybe Text,
    jobEntryEnabled :: Maybe Bool,
    jobEntryEnabledTime :: Maybe Integer,
    jobEntryLastUpdateTime :: Maybe Integer,
    jobEntryLockDurationSeconds :: Maybe Int,
    jobEntryJobType :: Maybe Text,
    jobEntrySchedule :: Maybe JobSchedulerSchedule,
    jobEntryExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

jobEntryKnownKeys :: [Key]
jobEntryKnownKeys =
  [ "job_id",
    "name",
    "enabled",
    "enabled_time",
    "last_update_time",
    "lock_duration_seconds",
    "type",
    "schedule"
  ]

instance FromJSON JobEntry where
  parseJSON = withObject "JobEntry" $ \o0 -> do
    let o = case KeyMap.lookup "_source" o0 of
          Just (Object s) -> s
          _ -> o0
    jobEntryJobId <- o .:? "job_id"
    jobEntryName <- o .:? "name"
    jobEntryEnabled <- o .:? "enabled"
    jobEntryEnabledTime <- o .:? "enabled_time"
    jobEntryLastUpdateTime <- o .:? "last_update_time"
    jobEntryLockDurationSeconds <- o .:? "lock_duration_seconds"
    jobEntryJobType <- o .:? "type"
    jobEntrySchedule <- o .:? "schedule"
    let extras = deleteSeveral jobEntryKnownKeys o
    jobEntryExtras <-
      if null extras then pure Nothing else pure (Just extras)
    pure JobEntry {..}

instance ToJSON JobEntry where
  toJSON JobEntry {..} =
    omitNulls
      ( [ "job_id" .= jobEntryJobId,
          "name" .= jobEntryName,
          "enabled" .= jobEntryEnabled,
          "enabled_time" .= jobEntryEnabledTime,
          "last_update_time" .= jobEntryLastUpdateTime,
          "lock_duration_seconds" .= jobEntryLockDurationSeconds,
          "type" .= jobEntryJobType,
          "schedule" .= jobEntrySchedule
        ]
          ++ maybe [] KeyMap.toList jobEntryExtras
      )

-- | The @schedule@ object of a 'JobEntry'. The Job Scheduler SPI supports
-- an @interval@ form and a @cron@ form (the same two shapes the Snapshot
-- Management plugin reuses via @SMJobSchedulerInterval@ / @SMCron@); any
-- other schedule kind (e.g. plugin-provided) is preserved verbatim as
-- 'JobSchedulerScheduleCustom'.
--
-- /Disambiguation:/ the two forms are mutually exclusive on the wire; the
-- decoder tests @interval@ first, then @cron@, then falls back to
-- 'JobSchedulerScheduleCustom'. So in the (impossible-on-real-data) case
-- where both @interval@ and @cron@ are present, @interval@ wins.
data JobSchedulerSchedule
  = JobSchedulerScheduleInterval JobSchedulerInterval
  | JobSchedulerScheduleCron JobSchedulerCron
  | JobSchedulerScheduleCustom Value
  deriving stock (Eq, Show)

instance FromJSON JobSchedulerSchedule where
  parseJSON = withObject "JobSchedulerSchedule" $ \o ->
    case (KeyMap.lookup "interval" o, KeyMap.lookup "cron" o) of
      (Just v, _) -> JobSchedulerScheduleInterval <$> parseJSON v
      (_, Just v) -> JobSchedulerScheduleCron <$> parseJSON v
      _ -> pure (JobSchedulerScheduleCustom (Object o))

instance ToJSON JobSchedulerSchedule where
  toJSON = \case
    JobSchedulerScheduleInterval i -> object ["interval" .= i]
    JobSchedulerScheduleCron c -> object ["cron" .= c]
    JobSchedulerScheduleCustom v -> v

-- | The @schedule.interval@ object (@start_time@, @period@, @unit@). The
-- @unit@ is a Java time-unit enum string (@"Minutes"@, @"Hours"@,
-- @"Days"@, ...). Unknown keys land in 'jobSchedulerIntervalExtras'.
data JobSchedulerInterval = JobSchedulerInterval
  { jobSchedulerIntervalStartTime :: Maybe Integer,
    jobSchedulerIntervalPeriod :: Maybe Int,
    jobSchedulerIntervalUnit :: Maybe Text,
    jobSchedulerIntervalExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

jobSchedulerIntervalKnownKeys :: [Key]
jobSchedulerIntervalKnownKeys = ["start_time", "period", "unit"]

instance FromJSON JobSchedulerInterval where
  parseJSON = withObject "JobSchedulerInterval" $ \o -> do
    jobSchedulerIntervalStartTime <- o .:? "start_time"
    jobSchedulerIntervalPeriod <- o .:? "period"
    jobSchedulerIntervalUnit <- o .:? "unit"
    let extras = deleteSeveral jobSchedulerIntervalKnownKeys o
    jobSchedulerIntervalExtras <-
      if null extras then pure Nothing else pure (Just extras)
    pure JobSchedulerInterval {..}

instance ToJSON JobSchedulerInterval where
  toJSON JobSchedulerInterval {..} =
    omitNulls
      ( [ "start_time" .= jobSchedulerIntervalStartTime,
          "period" .= jobSchedulerIntervalPeriod,
          "unit" .= jobSchedulerIntervalUnit
        ]
          ++ maybe [] KeyMap.toList jobSchedulerIntervalExtras
      )

-- | The @schedule.cron@ object (@expression@, @timezone@). Unknown keys
-- land in 'jobSchedulerCronExtras'.
data JobSchedulerCron = JobSchedulerCron
  { jobSchedulerCronExpression :: Maybe Text,
    jobSchedulerCronTimezone :: Maybe Text,
    jobSchedulerCronExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

jobSchedulerCronKnownKeys :: [Key]
jobSchedulerCronKnownKeys = ["expression", "timezone"]

instance FromJSON JobSchedulerCron where
  parseJSON = withObject "JobSchedulerCron" $ \o -> do
    jobSchedulerCronExpression <- o .:? "expression"
    jobSchedulerCronTimezone <- o .:? "timezone"
    let extras = deleteSeveral jobSchedulerCronKnownKeys o
    jobSchedulerCronExtras <-
      if null extras then pure Nothing else pure (Just extras)
    pure JobSchedulerCron {..}

instance ToJSON JobSchedulerCron where
  toJSON JobSchedulerCron {..} =
    omitNulls
      ( [ "expression" .= jobSchedulerCronExpression,
          "timezone" .= jobSchedulerCronTimezone
        ]
          ++ maybe [] KeyMap.toList jobSchedulerCronExtras
      )

-- =========================================================================
-- Locks
-- =========================================================================

-- | Response body of @GET \/_plugins\/_job_scheduler\/api\/locks@ and
-- @GET \/_plugins\/_job_scheduler\/api\/locks\/{lock_id}@. Both endpoints
-- answer with the same envelope: a @total_locks@ count and a @locks@ map
-- keyed by the lock's document id. Use 'lookupLockEntry' to fetch the
-- entry for a specific id from the by-id response.
data LocksResponse = LocksResponse
  { locksResponseTotalLocks :: Int,
    locksResponseLocks :: Map.Map Text LockEntry
  }
  deriving stock (Eq, Show)

instance FromJSON LocksResponse where
  parseJSON = withObject "LocksResponse" $ \o -> do
    locksResponseTotalLocks <- o .:? "total_locks" .!= 0
    locksResponseLocks <- o .:? "locks" .!= Map.empty
    pure LocksResponse {..}

instance ToJSON LocksResponse where
  toJSON LocksResponse {..} =
    object
      [ "total_locks" .= locksResponseTotalLocks,
        "locks" .= locksResponseLocks
      ]

-- | Look up the 'LockEntry' for a lock document id within a
-- 'LocksResponse'. Returns 'Nothing' when the id is absent (the by-id
-- endpoint yields @{"total_locks":0,"locks":{}}@ for a valid-format but
-- unknown id).
lookupLockEntry :: Text -> LocksResponse -> Maybe LockEntry
lookupLockEntry lockId = Map.lookup lockId . locksResponseLocks

-- | One distributed lock as returned in the @locks@ map of a
-- 'LocksResponse'. The official docs do not publish a field table for
-- this shape, so every field is 'Maybe' and anything unrecognised lands
-- in 'lockEntryExtras' — the decode never fails. The live-verified
-- fields are @job_index_name@, @job_id@, @lock_time@ (epoch /seconds/),
-- @lock_duration_seconds@ and @released@.
data LockEntry = LockEntry
  { lockEntryJobIndexName :: Maybe Text,
    lockEntryJobId :: Maybe Text,
    lockEntryLockTime :: Maybe Integer,
    lockEntryLockDurationSeconds :: Maybe Int,
    lockEntryReleased :: Maybe Bool,
    lockEntryExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

lockEntryKnownKeys :: [Key]
lockEntryKnownKeys =
  [ "job_index_name",
    "job_id",
    "lock_time",
    "lock_duration_seconds",
    "released"
  ]

instance FromJSON LockEntry where
  parseJSON = withObject "LockEntry" $ \o -> do
    lockEntryJobIndexName <- o .:? "job_index_name"
    lockEntryJobId <- o .:? "job_id"
    lockEntryLockTime <- o .:? "lock_time"
    lockEntryLockDurationSeconds <- o .:? "lock_duration_seconds"
    lockEntryReleased <- o .:? "released"
    let extras = deleteSeveral lockEntryKnownKeys o
    lockEntryExtras <-
      if null extras then pure Nothing else pure (Just extras)
    pure LockEntry {..}

instance ToJSON LockEntry where
  toJSON LockEntry {..} =
    omitNulls
      ( [ "job_index_name" .= lockEntryJobIndexName,
          "job_id" .= lockEntryJobId,
          "lock_time" .= lockEntryLockTime,
          "lock_duration_seconds" .= lockEntryLockDurationSeconds,
          "released" .= lockEntryReleased
        ]
          ++ maybe [] KeyMap.toList lockEntryExtras
      )
