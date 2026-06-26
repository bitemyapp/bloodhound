{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Rollup
-- Description : Types for the Elasticsearch X-Pack Rollup API
--
-- Defines the request and response shapes for the ES X-Pack Rollup
-- endpoints (under @\/_rollup\/*@). A rollup job periodically reduces a
-- high-granularity source index pattern into a coarser @rollup_index@ by
-- aggregating documents along configurable @groups@ (@date_histogram@,
-- @terms@, @histogram@) and computing @metrics@ (@avg@, @sum@, @max@,
-- @min@, @value_count@) per field.
--
-- * @PUT /_rollup/job/{job_id}@ — create or update ('RollupJobConfig').
-- * @DELETE /_rollup/job/{job_id}@ — returns 'Acknowledged'.
-- * @GET /_rollup/job[/{job_id}|_all]@ — 'GetRollupJobsResponse'.
-- * @POST /_rollup/job/{job_id}/_start@ — 'RollupJobStarted'.
-- * @POST /_rollup/job/{job_id}/_stop@ — 'RollupJobStopped'
--   (with 'StopRollupJobOptions' for @wait_for_completion@ \/ @timeout@).
-- * @GET /_rollup/job[/{job_id}|_all]/_stats@ — 'GetRollupJobStatsResponse'.
-- * @GET /_rollup/data/{index}@ — 'RollupCapabilitiesResponse' (job caps).
-- * @GET /{target}/_rollup/data@ — 'RollupCapabilitiesResponse' (index caps).
-- * @GET /{index}/_rollup_search@ — standard 'SearchResult' (body-bearing GET).
--
-- Rollup ships in Elasticsearch 7.x\/8.x\/9.x (it was deprecated in 8.x
-- and is marked technical-preview throughout, but the wire surface is
-- stable across the three), so these types live in the Common layer
-- alongside SLM\/ILM\/Enrich. OpenSearch does not implement the X-Pack
-- rollup API — it has its own Index Rollups plugin covered by the
-- @OpenSearchN.Types.Rollups@ modules — so calls against an OpenSearch
-- cluster will fail at runtime; the types are still hosted under
-- @Common@ to match the project's SLM\/DiskUsage precedent.
--
-- The @date_histogram@ group is mandatory and accepts exactly one of
-- @calendar_interval@ \/ @fixed_interval@; both are carried as 'Maybe'
-- 'Text' (time-value strings such as @1h@, @60m@, @1d@) so the
-- caller — and the round-trip from a GET response — can carry whichever
-- the server used without forcing a lossy conversion. Unknown sibling
-- fields survive a round-trip via a per-record @extras :: KeyMap Value@
-- catch-all, the same strategy used by
-- "Database.Bloodhound.Internal.Versions.Common.Types.Enrich".
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/rollup-apis.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Rollup
  ( -- * Identity
    RollupJobId (..),

    -- * Job config (PUT body / GET @config@)
    RollupJobConfig (..),
    defaultRollupJobConfig,
    rollupJobConfigIdLens,
    rollupJobConfigIndexPatternLens,
    rollupJobConfigRollupIndexLens,
    rollupJobConfigCronLens,
    rollupJobConfigPageSizeLens,
    rollupJobConfigGroupsLens,
    rollupJobConfigMetricsLens,
    rollupJobConfigTimeoutLens,
    rollupJobConfigHeadersLens,
    rollupJobConfigExtrasLens,

    -- * Groups
    RollupGroups (..),
    defaultRollupGroups,
    rollupGroupsDateHistogramLens,
    rollupGroupsTermsLens,
    rollupGroupsHistogramLens,
    rollupGroupsExtrasLens,
    RollupDateHistogramGroup (..),
    defaultRollupDateHistogramGroup,
    rollupDateHistogramGroupFieldLens,
    rollupDateHistogramGroupCalendarIntervalLens,
    rollupDateHistogramGroupFixedIntervalLens,
    rollupDateHistogramGroupDelayLens,
    rollupDateHistogramGroupTimeZoneLens,
    rollupDateHistogramGroupExtrasLens,
    RollupTermsGroup (..),
    rollupTermsGroupFieldsLens,
    rollupTermsGroupExtrasLens,
    RollupHistogramGroup (..),
    rollupHistogramGroupFieldsLens,
    rollupHistogramGroupIntervalLens,
    rollupHistogramGroupExtrasLens,

    -- * Metrics
    RollupJobMetric (..),
    RollupJobMetricAgg (..),
    rollupJobMetricAggText,
    rollupJobMetricFieldLens,
    rollupJobMetricMetricsLens,
    rollupJobMetricExtrasLens,

    -- * GET job response
    GetRollupJobsResponse (..),
    getRollupJobsResponseListLens,
    RollupJob (..),
    rollupJobConfigLens,
    rollupJobStatusLens,
    rollupJobStatsLens,
    RollupJobStatus (..),
    rollupJobStatusJobStateLens,
    rollupJobStatusUpgradedDocIdLens,
    rollupJobStatusExtrasLens,
    RollupJobState (..),
    rollupJobStateText,
    RollupJobStats (..),
    rollupJobStatsPagesProcessedLens,
    rollupJobStatsDocumentsProcessedLens,
    rollupJobStatsRollupsIndexedLens,
    rollupJobStatsTriggerCountLens,
    rollupJobStatsIndexFailuresLens,
    rollupJobStatsIndexTimeInMsLens,
    rollupJobStatsIndexTotalLens,
    rollupJobStatsSearchFailuresLens,
    rollupJobStatsSearchTimeInMsLens,
    rollupJobStatsSearchTotalLens,
    rollupJobStatsProcessingTimeInMsLens,
    rollupJobStatsProcessingTotalLens,
    rollupJobStatsExtrasLens,

    -- * Stats endpoint response
    GetRollupJobStatsResponse (..),
    getRollupJobStatsResponseListLens,
    RollupJobStatsEntry (..),
    rollupJobStatsEntryJobIdLens,
    rollupJobStatsEntryStateLens,
    rollupJobStatsEntryStatsLens,
    rollupJobStatsEntryExtrasLens,

    -- * Capabilities (shared by both caps endpoints)
    RollupCapabilitiesResponse (..),
    rollupCapabilitiesResponseToList,
    lookupRollupCapabilities,
    RollupIndexCapabilities (..),
    rollupIndexCapabilitiesJobsLens,
    RollupJobCapability (..),
    rollupJobCapabilityJobIdLens,
    rollupJobCapabilityRollupIndexLens,
    rollupJobCapabilityIndexPatternLens,
    rollupJobCapabilityFieldsLens,
    RollupFieldCapability (..),
    rollupFieldCapabilityAggLens,
    rollupFieldCapabilityTimeZoneLens,
    rollupFieldCapabilityCalendarIntervalLens,
    rollupFieldCapabilityFixedIntervalLens,
    rollupFieldCapabilityDelayLens,
    rollupFieldCapabilityExtrasLens,
    RollupCapabilityAgg (..),
    rollupCapabilityAggText,

    -- * Stop options
    StopRollupJobOptions (..),
    defaultStopRollupJobOptions,
    stopRollupJobOptionsParams,
    stopRollupJobOptionsTimeoutLens,
    stopRollupJobOptionsWaitForCompletionLens,

    -- * Start / Stop acknowledgements
    RollupJobStarted (..),
    rollupJobStartedLens,
    RollupJobStopped (..),
    rollupJobStoppedLens,
  )
where

import Data.Aeson
import Data.Aeson.Key (Key, fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports
  ( Lens',
    Parser,
    lens,
    omitNulls,
    showText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Indices
  ( IndexPattern (..),
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( FieldName (..),
    IndexName (..),
  )

-- | Identifies a rollup job in the @\/_rollup\/job\/{job_id}@ URL path.
-- Wraps 'Text' so it round-trips through JSON as a bare string but is
-- distinct at the Haskell type level from Enrich\/SLM policy ids.
newtype RollupJobId = RollupJobId {unRollupJobId :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

------------------------------------------------------------------------------
-- Job config
------------------------------------------------------------------------------

-- | The PUT request body for @PUT /_rollup/job/{job_id}@ and the @config@
-- value returned by @GET /_rollup/job[/{id}]@. The GET response embeds an
-- additional @id@ field inside the config object (server-injected); it is
-- carried here as 'Maybe' 'RollupJobId' and dropped on encode via
-- 'omitNulls', so a PUT body never emits it while a GET response
-- round-trips cleanly.
data RollupJobConfig = RollupJobConfig
  { -- | @id@ — only present in the GET @config@ response; 'Nothing' on
    -- PUT (omitted from the body by 'omitNulls').
    rjcId :: Maybe RollupJobId,
    -- | @index_pattern@ — source index pattern to roll up (e.g.
    -- @sensor-*@). Must not match @rjcRollupIndex@.
    rjcIndexPattern :: IndexPattern,
    -- | @rollup_index@ — destination index storing the rolled-up docs.
    rjcRollupIndex :: IndexName,
    -- | @cron@ — schedule ( Quartz-style cron string, e.g.
    -- @*/30 * * * * ?@).
    rjcCron :: Text,
    -- | @page_size@ — bucket results processed per indexer iteration.
    rjcPageSize :: Int,
    -- | @groups@ — the grouping aggregations; @date_histogram@ is
    -- mandatory, @terms@ \/ @histogram@ optional.
    rjcGroups :: RollupGroups,
    -- | @metrics@ — optional per-field metrics; absent means only
    -- doc_counts are collected.
    rjcMetrics :: Maybe (NonEmpty RollupJobMetric),
    -- | @timeout@ — time value (e.g. @20s@). Server defaults to @20s@.
    rjcTimeout :: Maybe Text,
    -- | @headers@ — optional headers propagated with outgoing requests.
    rjcHeaders :: Maybe (KeyMap Value),
    -- | Catch-all for every other sibling field ES adds in future so
    -- decode is forward-compatible and @encode . decode@ round-trips.
    rjcExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

configKnownKeys :: [Key]
configKnownKeys =
  [ "id",
    "index_pattern",
    "rollup_index",
    "cron",
    "page_size",
    "groups",
    "metrics",
    "timeout",
    "headers"
  ]

-- | A minimal config: one @date_histogram@ group, no metrics, no
-- timeout\/headers\/extras. Intended as a starting point callers then
-- overwrite with the record lenses.
defaultRollupJobConfig ::
  IndexPattern ->
  IndexName ->
  Text ->
  Int ->
  RollupDateHistogramGroup ->
  RollupJobConfig
defaultRollupJobConfig indexPattern rollupIndex cron pageSize dateHistogram =
  RollupJobConfig
    { rjcId = Nothing,
      rjcIndexPattern = indexPattern,
      rjcRollupIndex = rollupIndex,
      rjcCron = cron,
      rjcPageSize = pageSize,
      rjcGroups = defaultRollupGroups dateHistogram,
      rjcMetrics = Nothing,
      rjcTimeout = Nothing,
      rjcHeaders = Nothing,
      rjcExtras = KM.empty
    }

instance FromJSON RollupJobConfig where
  parseJSON = withObject "RollupJobConfig" $ \o -> do
    jobId <- o .:? "id"
    indexPattern <- o .: "index_pattern"
    rollupIndex <- o .: "rollup_index"
    cron <- o .: "cron"
    pageSize <- o .: "page_size"
    groups <- o .: "groups"
    metrics <- o .:? "metrics"
    timeout <- o .:? "timeout"
    headers <- o .:? "headers"
    let extras =
          KM.fromList $
            filter ((`notElem` configKnownKeys) . fst) $
              KM.toList o
    pure
      RollupJobConfig
        { rjcId = jobId,
          rjcIndexPattern = indexPattern,
          rjcRollupIndex = rollupIndex,
          rjcCron = cron,
          rjcPageSize = pageSize,
          rjcGroups = groups,
          rjcMetrics = metrics,
          rjcTimeout = timeout,
          rjcHeaders = headers,
          rjcExtras = extras
        }

instance ToJSON RollupJobConfig where
  toJSON RollupJobConfig {..} =
    omitNulls $
      catMaybes
        [ ("id" .=) <$> rjcId,
          Just ("index_pattern" .= rjcIndexPattern),
          Just ("rollup_index" .= rjcRollupIndex),
          Just ("cron" .= rjcCron),
          Just ("page_size" .= rjcPageSize),
          Just ("groups" .= rjcGroups),
          ("metrics" .=) . NE.toList <$> rjcMetrics,
          ("timeout" .=) <$> rjcTimeout,
          ("headers" .=) <$> rjcHeaders
        ]
        <> [toPair kv | kv <- KM.toList rjcExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Groups
------------------------------------------------------------------------------

-- | The @groups@ object. @date_histogram@ is mandatory; @terms@ and
-- @histogram@ are optional and may be combined freely. Unknown sibling
-- fields survive a round-trip via @rgExtras@.
data RollupGroups = RollupGroups
  { rgDateHistogram :: RollupDateHistogramGroup,
    rgTerms :: Maybe RollupTermsGroup,
    rgHistogram :: Maybe RollupHistogramGroup,
    rgExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

groupsKnownKeys :: [Key]
groupsKnownKeys = ["date_histogram", "terms", "histogram"]

defaultRollupGroups :: RollupDateHistogramGroup -> RollupGroups
defaultRollupGroups dateHistogram =
  RollupGroups
    { rgDateHistogram = dateHistogram,
      rgTerms = Nothing,
      rgHistogram = Nothing,
      rgExtras = KM.empty
    }

instance FromJSON RollupGroups where
  parseJSON = withObject "RollupGroups" $ \o -> do
    dh <- o .: "date_histogram"
    terms <- o .:? "terms"
    histogram <- o .:? "histogram"
    let extras =
          KM.fromList $
            filter ((`notElem` groupsKnownKeys) . fst) $
              KM.toList o
    pure
      RollupGroups
        { rgDateHistogram = dh,
          rgTerms = terms,
          rgHistogram = histogram,
          rgExtras = extras
        }

instance ToJSON RollupGroups where
  toJSON RollupGroups {..} =
    omitNulls $
      catMaybes
        [ Just ("date_histogram" .= rgDateHistogram),
          ("terms" .=) <$> rgTerms,
          ("histogram" .=) <$> rgHistogram
        ]
        <> [toPair kv | kv <- KM.toList rgExtras]
    where
      toPair (k, v) = k .= v

-- | The mandatory @date_histogram@ group. Exactly one of
-- @calendar_interval@ \/ @fixed_interval@ must be present; both are
-- carried as 'Maybe' 'Text' so the caller picks the spelling the server
-- expects (@1d@-style calendar vs @60m@-style fixed).
data RollupDateHistogramGroup = RollupDateHistogramGroup
  { -- | @field@ — the date field to roll up.
    rdhgField :: FieldName,
    -- | @calendar_interval@ — calendar time unit (@1d@, @1M@, ...).
    rdhgCalendarInterval :: Maybe Text,
    -- | @fixed_interval@ — fixed time unit (@60m@, @1h@, ...).
    rdhgFixedInterval :: Maybe Text,
    -- | @delay@ — how long to wait before rolling up new documents.
    rdhgDelay :: Maybe Text,
    -- | @time_zone@ — timezone the rollup docs are stored as (default
    -- @UTC@ on the server).
    rdhgTimeZone :: Maybe Text,
    rdhgExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

dateHistogramKnownKeys :: [Key]
dateHistogramKnownKeys =
  ["field", "calendar_interval", "fixed_interval", "delay", "time_zone", "interval"]

defaultRollupDateHistogramGroup :: FieldName -> Text -> RollupDateHistogramGroup
defaultRollupDateHistogramGroup field fixedInterval =
  RollupDateHistogramGroup
    { rdhgField = field,
      rdhgCalendarInterval = Nothing,
      rdhgFixedInterval = Just fixedInterval,
      rdhgDelay = Nothing,
      rdhgTimeZone = Nothing,
      rdhgExtras = KM.empty
    }

instance FromJSON RollupDateHistogramGroup where
  parseJSON = withObject "RollupDateHistogramGroup" $ \o -> do
    field' <- o .: "field"
    calInterval <- o .:? "calendar_interval"
    fixedInterval <- o .:? "fixed_interval"
    delay <- o .:? "delay"
    timeZone <- o .:? "time_zone"
    let extras =
          KM.fromList $
            filter ((`notElem` dateHistogramKnownKeys) . fst) $
              KM.toList o
    pure
      RollupDateHistogramGroup
        { rdhgField = field',
          rdhgCalendarInterval = calInterval,
          rdhgFixedInterval = fixedInterval,
          rdhgDelay = delay,
          rdhgTimeZone = timeZone,
          rdhgExtras = extras
        }

instance ToJSON RollupDateHistogramGroup where
  toJSON RollupDateHistogramGroup {..} =
    omitNulls $
      catMaybes
        [ Just ("field" .= rdhgField),
          ("calendar_interval" .=) <$> rdhgCalendarInterval,
          ("fixed_interval" .=) <$> rdhgFixedInterval,
          ("delay" .=) <$> rdhgDelay,
          ("time_zone" .=) <$> rdhgTimeZone
        ]
        <> [toPair kv | kv <- KM.toList rdhgExtras]
    where
      toPair (k, v) = k .= v

-- | The optional @terms@ group: the set of @keyword@ or numeric fields
-- whose values are enumerated and stored per bucket.
data RollupTermsGroup = RollupTermsGroup
  { rtgFields :: NonEmpty FieldName,
    rtgExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

termsKnownKeys :: [Key]
termsKnownKeys = ["fields"]

instance FromJSON RollupTermsGroup where
  parseJSON = withObject "RollupTermsGroup" $ \o -> do
    fields <- parseFieldList =<< o .: "fields"
    let extras =
          KM.fromList $
            filter ((`notElem` termsKnownKeys) . fst) $
              KM.toList o
    pure RollupTermsGroup {rtgFields = fields, rtgExtras = extras}
    where
      parseFieldList :: Value -> Parser (NonEmpty FieldName)
      parseFieldList (Array xs)
        | null xs = fail "rollup terms 'fields' array must be non-empty"
        | otherwise = toNonEmptyM (toList xs)
      parseFieldList v@(String _) = (:| []) <$> parseJSON v
      parseFieldList _ = fail "rollup terms 'fields' must be a string or array of strings"

      toNonEmptyM [] = fail "rollup terms 'fields': unexpected empty array"
      toNonEmptyM (h : rest) = (:|) <$> parseJSON h <*> traverse parseJSON rest

instance ToJSON RollupTermsGroup where
  toJSON RollupTermsGroup {..} =
    object $
      ("fields" .= NE.toList rtgFields)
        : [toPair kv | kv <- KM.toList rtgExtras]
    where
      toPair (k, v) = k .= v

-- | The optional @histogram@ group: numeric fields bucketed at a fixed
-- numeric @interval@.
data RollupHistogramGroup = RollupHistogramGroup
  { rhgFields :: NonEmpty FieldName,
    -- | @interval@ — bucket width (integer).
    rhgInterval :: Int,
    rhgExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

histogramKnownKeys :: [Key]
histogramKnownKeys = ["fields", "interval"]

instance FromJSON RollupHistogramGroup where
  parseJSON = withObject "RollupHistogramGroup" $ \o -> do
    fields <- parseFieldList =<< o .: "fields"
    interval <- o .: "interval"
    let extras =
          KM.fromList $
            filter ((`notElem` histogramKnownKeys) . fst) $
              KM.toList o
    pure
      RollupHistogramGroup
        { rhgFields = fields,
          rhgInterval = interval,
          rhgExtras = extras
        }
    where
      parseFieldList :: Value -> Parser (NonEmpty FieldName)
      parseFieldList (Array xs)
        | null xs = fail "rollup histogram 'fields' array must be non-empty"
        | otherwise = toNonEmptyM (toList xs)
      parseFieldList v@(String _) = (:| []) <$> parseJSON v
      parseFieldList _ = fail "rollup histogram 'fields' must be a string or array of strings"

      toNonEmptyM [] = fail "rollup histogram 'fields': unexpected empty array"
      toNonEmptyM (h : rest) = (:|) <$> parseJSON h <*> traverse parseJSON rest

instance ToJSON RollupHistogramGroup where
  toJSON RollupHistogramGroup {..} =
    object $
      [ "fields" .= NE.toList rhgFields,
        "interval" .= rhgInterval
      ]
        <> [toPair kv | kv <- KM.toList rhgExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Metrics
------------------------------------------------------------------------------

-- | One entry of the @metrics@ array: a target field plus the metric
-- aggregations to collect for it.
data RollupJobMetric = RollupJobMetric
  { rmField :: FieldName,
    rmMetrics :: NonEmpty RollupJobMetricAgg,
    rmExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

metricKnownKeys :: [Key]
metricKnownKeys = ["field", "metrics"]

instance FromJSON RollupJobMetric where
  parseJSON = withObject "RollupJobMetric" $ \o -> do
    field' <- o .: "field"
    metrics <- parseMetricList =<< o .: "metrics"
    let extras =
          KM.fromList $
            filter ((`notElem` metricKnownKeys) . fst) $
              KM.toList o
    pure
      RollupJobMetric
        { rmField = field',
          rmMetrics = metrics,
          rmExtras = extras
        }
    where
      parseMetricList :: Value -> Parser (NonEmpty RollupJobMetricAgg)
      parseMetricList (Array xs)
        | null xs = fail "rollup metric 'metrics' array must be non-empty"
        | otherwise = toNonEmptyM (toList xs)
      parseMetricList v@(String _) = (:| []) <$> parseJSON v
      parseMetricList _ = fail "rollup metric 'metrics' must be a string or array of strings"

      toNonEmptyM [] = fail "rollup metric 'metrics': unexpected empty array"
      toNonEmptyM (h : rest) = (:|) <$> parseJSON h <*> traverse parseJSON rest

instance ToJSON RollupJobMetric where
  toJSON RollupJobMetric {..} =
    object $
      [ "field" .= rmField,
        "metrics" .= NE.toList rmMetrics
      ]
        <> [toPair kv | kv <- KM.toList rmExtras]
    where
      toPair (k, v) = k .= v

-- | The metric aggregations rollup can collect per field. Documented
-- values: @avg@, @max@, @min@, @sum@, @value_count@; the custom branch
-- absorbs anything newer.
data RollupJobMetricAgg
  = RollupJobMetricAggAvg
  | RollupJobMetricAggMax
  | RollupJobMetricAggMin
  | RollupJobMetricAggSum
  | RollupJobMetricAggValueCount
  | RollupJobMetricAggCustom Text
  deriving stock (Eq, Show)

rollupJobMetricAggText :: RollupJobMetricAgg -> Text
rollupJobMetricAggText = \case
  RollupJobMetricAggAvg -> "avg"
  RollupJobMetricAggMax -> "max"
  RollupJobMetricAggMin -> "min"
  RollupJobMetricAggSum -> "sum"
  RollupJobMetricAggValueCount -> "value_count"
  RollupJobMetricAggCustom t -> t

instance ToJSON RollupJobMetricAgg where
  toJSON = toJSON . rollupJobMetricAggText

instance FromJSON RollupJobMetricAgg where
  parseJSON = withText "RollupJobMetricAgg" $ \t -> pure $
    case t of
      "avg" -> RollupJobMetricAggAvg
      "max" -> RollupJobMetricAggMax
      "min" -> RollupJobMetricAggMin
      "sum" -> RollupJobMetricAggSum
      "value_count" -> RollupJobMetricAggValueCount
      other -> RollupJobMetricAggCustom other

------------------------------------------------------------------------------
-- GET job response
------------------------------------------------------------------------------

-- | Response body of @GET /_rollup/job[/{id}|_all]@: a @jobs@ array of
-- 'RollupJob' entries.
newtype GetRollupJobsResponse = GetRollupJobsResponse
  { unGetRollupJobsResponse :: [RollupJob]
  }
  deriving stock (Eq, Show)

instance FromJSON GetRollupJobsResponse where
  parseJSON = withObject "GetRollupJobsResponse" $ \o ->
    GetRollupJobsResponse . fromMaybe [] <$> (o .:? "jobs")

instance ToJSON GetRollupJobsResponse where
  toJSON (GetRollupJobsResponse js) = object ["jobs" .= js]

-- | A single rollup job as returned by the GET jobs endpoint: the full
-- 'RollupJobConfig' plus transient 'RollupJobStatus' and 'RollupJobStats'.
data RollupJob = RollupJob
  { rjConfig :: RollupJobConfig,
    rjStatus :: RollupJobStatus,
    rjStats :: RollupJobStats
  }
  deriving stock (Eq, Show)

instance FromJSON RollupJob where
  parseJSON = withObject "RollupJob" $ \o -> do
    config <- o .: "config"
    status <- o .: "status"
    stats <- o .: "stats"
    pure RollupJob {rjConfig = config, rjStatus = status, rjStats = stats}

instance ToJSON RollupJob where
  toJSON RollupJob {..} =
    object
      [ "config" .= rjConfig,
        "status" .= rjStatus,
        "stats" .= rjStats
      ]

-- | The @status@ object: the indexer's current 'RollupJobState' plus the
-- bookkeeping @upgraded_doc_id@ flag. Unknown sibling fields survive a
-- round-trip via @rjsExtras@.
data RollupJobStatus = RollupJobStatus
  { rjsJobState :: RollupJobState,
    rjsUpgradedDocId :: Maybe Bool,
    rjsExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

statusKnownKeys :: [Key]
statusKnownKeys = ["job_state", "upgraded_doc_id"]

instance FromJSON RollupJobStatus where
  parseJSON = withObject "RollupJobStatus" $ \o -> do
    jobState <- o .: "job_state"
    upgraded <- o .:? "upgraded_doc_id"
    let extras =
          KM.fromList $
            filter ((`notElem` statusKnownKeys) . fst) $
              KM.toList o
    pure
      RollupJobStatus
        { rjsJobState = jobState,
          rjsUpgradedDocId = upgraded,
          rjsExtras = extras
        }

instance ToJSON RollupJobStatus where
  toJSON RollupJobStatus {..} =
    omitNulls $
      catMaybes
        [ Just ("job_state" .= rjsJobState),
          ("upgraded_doc_id" .=) <$> rjsUpgradedDocId
        ]
        <> [toPair kv | kv <- KM.toList rjsExtras]
    where
      toPair (k, v) = k .= v

-- | The current state of a rollup job's indexer. Documented values:
-- @stopped@, @started@, @indexing@, @abort@; the custom branch absorbs
-- anything newer.
data RollupJobState
  = RollupJobStateStopped
  | RollupJobStateStarted
  | RollupJobStateIndexing
  | RollupJobStateAbort
  | RollupJobStateCustom Text
  deriving stock (Eq, Show)

rollupJobStateText :: RollupJobState -> Text
rollupJobStateText = \case
  RollupJobStateStopped -> "stopped"
  RollupJobStateStarted -> "started"
  RollupJobStateIndexing -> "indexing"
  RollupJobStateAbort -> "abort"
  RollupJobStateCustom t -> t

instance ToJSON RollupJobState where
  toJSON = toJSON . rollupJobStateText

instance FromJSON RollupJobState where
  parseJSON = withText "RollupJobState" $ \t -> pure $
    case t of
      "stopped" -> RollupJobStateStopped
      "started" -> RollupJobStateStarted
      "indexing" -> RollupJobStateIndexing
      "abort" -> RollupJobStateAbort
      other -> RollupJobStateCustom other

-- | The transient per-job statistics. The server resets these on node
-- restart; all numeric fields default to @0@ when absent. Unknown sibling
-- fields survive a round-trip via @rstatExtras@.
data RollupJobStats = RollupJobStats
  { rstatPagesProcessed :: Integer,
    rstatDocumentsProcessed :: Integer,
    rstatRollupsIndexed :: Integer,
    rstatTriggerCount :: Integer,
    rstatIndexFailures :: Integer,
    rstatIndexTimeInMs :: Integer,
    rstatIndexTotal :: Integer,
    rstatSearchFailures :: Integer,
    rstatSearchTimeInMs :: Integer,
    rstatSearchTotal :: Integer,
    rstatProcessingTimeInMs :: Integer,
    rstatProcessingTotal :: Integer,
    rstatExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

statsKnownKeys :: [Key]
statsKnownKeys =
  [ "pages_processed",
    "documents_processed",
    "rollups_indexed",
    "trigger_count",
    "index_failures",
    "index_time_in_ms",
    "index_total",
    "search_failures",
    "search_time_in_ms",
    "search_total",
    "processing_time_in_ms",
    "processing_total"
  ]

instance FromJSON RollupJobStats where
  parseJSON = withObject "RollupJobStats" $ \o -> do
    let extras =
          KM.fromList $
            filter ((`notElem` statsKnownKeys) . fst) $
              KM.toList o
    pagesProcessed <- o .:? "pages_processed" .!= 0
    documentsProcessed <- o .:? "documents_processed" .!= 0
    rollupsIndexed <- o .:? "rollups_indexed" .!= 0
    triggerCount <- o .:? "trigger_count" .!= 0
    indexFailures <- o .:? "index_failures" .!= 0
    indexTimeInMs <- o .:? "index_time_in_ms" .!= 0
    indexTotal <- o .:? "index_total" .!= 0
    searchFailures <- o .:? "search_failures" .!= 0
    searchTimeInMs <- o .:? "search_time_in_ms" .!= 0
    searchTotal <- o .:? "search_total" .!= 0
    processingTimeInMs <- o .:? "processing_time_in_ms" .!= 0
    processingTotal <- o .:? "processing_total" .!= 0
    pure
      RollupJobStats
        { rstatPagesProcessed = pagesProcessed,
          rstatDocumentsProcessed = documentsProcessed,
          rstatRollupsIndexed = rollupsIndexed,
          rstatTriggerCount = triggerCount,
          rstatIndexFailures = indexFailures,
          rstatIndexTimeInMs = indexTimeInMs,
          rstatIndexTotal = indexTotal,
          rstatSearchFailures = searchFailures,
          rstatSearchTimeInMs = searchTimeInMs,
          rstatSearchTotal = searchTotal,
          rstatProcessingTimeInMs = processingTimeInMs,
          rstatProcessingTotal = processingTotal,
          rstatExtras = extras
        }

instance ToJSON RollupJobStats where
  toJSON RollupJobStats {..} =
    object $
      [ "pages_processed" .= rstatPagesProcessed,
        "documents_processed" .= rstatDocumentsProcessed,
        "rollups_indexed" .= rstatRollupsIndexed,
        "trigger_count" .= rstatTriggerCount,
        "index_failures" .= rstatIndexFailures,
        "index_time_in_ms" .= rstatIndexTimeInMs,
        "index_total" .= rstatIndexTotal,
        "search_failures" .= rstatSearchFailures,
        "search_time_in_ms" .= rstatSearchTimeInMs,
        "search_total" .= rstatSearchTotal,
        "processing_time_in_ms" .= rstatProcessingTimeInMs,
        "processing_total" .= rstatProcessingTotal
      ]
        <> [toPair kv | kv <- KM.toList rstatExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Stats endpoint response
------------------------------------------------------------------------------

-- | Response body of @GET /_rollup/job[/{id}|_all]/_stats@: a @job_stats@
-- array of 'RollupJobStatsEntry' entries. Each entry carries the job id,
-- its current state, and the transient stats — a flatter shape than the
-- @status@\/@stats@ pair embedded in the GET-jobs response.
newtype GetRollupJobStatsResponse = GetRollupJobStatsResponse
  { unGetRollupJobStatsResponse :: [RollupJobStatsEntry]
  }
  deriving stock (Eq, Show)

instance FromJSON GetRollupJobStatsResponse where
  parseJSON = withObject "GetRollupJobStatsResponse" $ \o ->
    GetRollupJobStatsResponse . fromMaybe [] <$> (o .:? "job_stats")

instance ToJSON GetRollupJobStatsResponse where
  toJSON (GetRollupJobStatsResponse es) = object ["job_stats" .= es]

-- | One entry of the @job_stats@ array. @state@ uses the same shape as
-- the embedded @status@ object from the GET-jobs response, so it reuses
-- 'RollupJobStatus'.
data RollupJobStatsEntry = RollupJobStatsEntry
  { rjseJobId :: RollupJobId,
    rjseState :: RollupJobStatus,
    rjseStats :: RollupJobStats,
    rjseExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

statsEntryKnownKeys :: [Key]
statsEntryKnownKeys = ["job_id", "state", "stats"]

instance FromJSON RollupJobStatsEntry where
  parseJSON = withObject "RollupJobStatsEntry" $ \o -> do
    jobId <- o .: "job_id"
    state <- o .: "state"
    stats <- o .: "stats"
    let extras =
          KM.fromList $
            filter ((`notElem` statsEntryKnownKeys) . fst) $
              KM.toList o
    pure
      RollupJobStatsEntry
        { rjseJobId = jobId,
          rjseState = state,
          rjseStats = stats,
          rjseExtras = extras
        }

instance ToJSON RollupJobStatsEntry where
  toJSON RollupJobStatsEntry {..} =
    omitNulls $
      catMaybes
        [ Just ("job_id" .= rjseJobId),
          Just ("state" .= rjseState),
          Just ("stats" .= rjseStats)
        ]
        <> [toPair kv | kv <- KM.toList rjseExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Capabilities
------------------------------------------------------------------------------

-- | Response body of both @GET /_rollup/data/{index}@ and
-- @GET /{target}/_rollup/data@: a 'Map' keyed by the index (pattern) the
-- capabilities pertain to. The two endpoints share the same response
-- shape, differing only in whether the keys are source patterns (job caps)
-- or concrete rollup indices (index caps).
newtype RollupCapabilitiesResponse = RollupCapabilitiesResponse
  { unRollupCapabilitiesResponse :: Map Text RollupIndexCapabilities
  }
  deriving stock (Eq, Show)

instance FromJSON RollupCapabilitiesResponse where
  parseJSON = withObject "RollupCapabilitiesResponse" $ \o -> do
    pairs <-
      traverse
        (\(k, v) -> (toText k,) <$> parseJSON v)
        (KM.toList o)
    pure $ RollupCapabilitiesResponse (Map.fromList pairs)

instance ToJSON RollupCapabilitiesResponse where
  toJSON (RollupCapabilitiesResponse m) =
    object [fromText k .= v | (k, v) <- Map.toList m]

-- | The per-index capabilities object: a @rollup_jobs@ array of
-- 'RollupJobCapability'.
newtype RollupIndexCapabilities = RollupIndexCapabilities
  { ricJobs :: [RollupJobCapability]
  }
  deriving stock (Eq, Show)

instance FromJSON RollupIndexCapabilities where
  parseJSON = withObject "RollupIndexCapabilities" $ \o -> do
    jobs <- fromMaybe [] <$> (o .:? "rollup_jobs")
    pure RollupIndexCapabilities {ricJobs = jobs}

instance ToJSON RollupIndexCapabilities where
  toJSON RollupIndexCapabilities {..} =
    object ["rollup_jobs" .= ricJobs]

-- | Helper: flatten the response into a list of @(index, caps)@ pairs.
rollupCapabilitiesResponseToList ::
  RollupCapabilitiesResponse -> [(Text, RollupIndexCapabilities)]
rollupCapabilitiesResponseToList (RollupCapabilitiesResponse m) =
  Map.toList m

-- | Helper: look up the capabilities for a single index (pattern).
lookupRollupCapabilities ::
  Text -> RollupCapabilitiesResponse -> Maybe RollupIndexCapabilities
lookupRollupCapabilities k (RollupCapabilitiesResponse m) =
  Map.lookup k m

-- | The capabilities of a single rollup job: its id, target rollup index,
-- source index pattern, and the per-field aggregation capabilities. The
-- @fields@ object is keyed by field name as a bare 'Text' (rather than a
-- typed 'FieldName') because 'FieldName' does not carry an 'Ord' instance
-- and so cannot serve as a 'Map' key without a shared-type change.
data RollupJobCapability = RollupJobCapability
  { rjcJobId :: RollupJobId,
    rjcRollupIndexCap :: IndexName,
    rjcIndexPatternCap :: IndexPattern,
    rjcFields :: Map Text [RollupFieldCapability]
  }
  deriving stock (Eq, Show)

instance FromJSON RollupJobCapability where
  parseJSON = withObject "RollupJobCapability" $ \o -> do
    jobId <- o .: "job_id"
    rollupIndex <- o .: "rollup_index"
    indexPattern <- o .: "index_pattern"
    fields <- o .:? "fields" .!= Map.empty
    pure
      RollupJobCapability
        { rjcJobId = jobId,
          rjcRollupIndexCap = rollupIndex,
          rjcIndexPatternCap = indexPattern,
          rjcFields = fields
        }

instance ToJSON RollupJobCapability where
  toJSON RollupJobCapability {..} =
    omitNulls
      [ "job_id" .= rjcJobId,
        "rollup_index" .= rjcRollupIndexCap,
        "index_pattern" .= rjcIndexPatternCap,
        "fields" .= rjcFields
      ]

-- | The capability of a single field under a single job: which aggregation
-- can be performed, plus (for @date_histogram@) the timezone and interval
-- the job was configured with. Unknown sibling fields survive a
-- round-trip via @rfcExtras@.
data RollupFieldCapability = RollupFieldCapability
  { rfcAgg :: RollupCapabilityAgg,
    rfcTimeZone :: Maybe Text,
    rfcCalendarInterval :: Maybe Text,
    rfcFixedInterval :: Maybe Text,
    rfcDelay :: Maybe Text,
    rfcExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

fieldCapabilityKnownKeys :: [Key]
fieldCapabilityKnownKeys =
  ["agg", "time_zone", "calendar_interval", "fixed_interval", "delay"]

instance FromJSON RollupFieldCapability where
  parseJSON = withObject "RollupFieldCapability" $ \o -> do
    agg <- o .: "agg"
    timeZone <- o .:? "time_zone"
    calendarInterval <- o .:? "calendar_interval"
    fixedInterval <- o .:? "fixed_interval"
    delay <- o .:? "delay"
    let extras =
          KM.fromList $
            filter ((`notElem` fieldCapabilityKnownKeys) . fst) $
              KM.toList o
    pure
      RollupFieldCapability
        { rfcAgg = agg,
          rfcTimeZone = timeZone,
          rfcCalendarInterval = calendarInterval,
          rfcFixedInterval = fixedInterval,
          rfcDelay = delay,
          rfcExtras = extras
        }

instance ToJSON RollupFieldCapability where
  toJSON RollupFieldCapability {..} =
    omitNulls $
      catMaybes
        [ Just ("agg" .= rfcAgg),
          ("time_zone" .=) <$> rfcTimeZone,
          ("calendar_interval" .=) <$> rfcCalendarInterval,
          ("fixed_interval" .=) <$> rfcFixedInterval,
          ("delay" .=) <$> rfcDelay
        ]
        <> [toPair kv | kv <- KM.toList rfcExtras]
    where
      toPair (k, v) = k .= v

-- | The aggregation a rollup job makes available on a field. Documented
-- values: @avg@, @max@, @min@, @sum@, @value_count@, @terms@,
-- @histogram@, @date_histogram@; the custom branch absorbs anything newer.
data RollupCapabilityAgg
  = RollupCapabilityAggAvg
  | RollupCapabilityAggMax
  | RollupCapabilityAggMin
  | RollupCapabilityAggSum
  | RollupCapabilityAggValueCount
  | RollupCapabilityAggTerms
  | RollupCapabilityAggHistogram
  | RollupCapabilityAggDateHistogram
  | RollupCapabilityAggCustom Text
  deriving stock (Eq, Show)

rollupCapabilityAggText :: RollupCapabilityAgg -> Text
rollupCapabilityAggText = \case
  RollupCapabilityAggAvg -> "avg"
  RollupCapabilityAggMax -> "max"
  RollupCapabilityAggMin -> "min"
  RollupCapabilityAggSum -> "sum"
  RollupCapabilityAggValueCount -> "value_count"
  RollupCapabilityAggTerms -> "terms"
  RollupCapabilityAggHistogram -> "histogram"
  RollupCapabilityAggDateHistogram -> "date_histogram"
  RollupCapabilityAggCustom t -> t

instance ToJSON RollupCapabilityAgg where
  toJSON = toJSON . rollupCapabilityAggText

instance FromJSON RollupCapabilityAgg where
  parseJSON = withText "RollupCapabilityAgg" $ \t -> pure $
    case t of
      "avg" -> RollupCapabilityAggAvg
      "max" -> RollupCapabilityAggMax
      "min" -> RollupCapabilityAggMin
      "sum" -> RollupCapabilityAggSum
      "value_count" -> RollupCapabilityAggValueCount
      "terms" -> RollupCapabilityAggTerms
      "histogram" -> RollupCapabilityAggHistogram
      "date_histogram" -> RollupCapabilityAggDateHistogram
      other -> RollupCapabilityAggCustom other

------------------------------------------------------------------------------
-- Stop options
------------------------------------------------------------------------------

-- | URI parameters accepted by @POST /_rollup/job/{job_id}/_stop@:
-- @wait_for_completion@ (defaults to @false@ on the server) and
-- @timeout@ (a time value, defaults to @30s@).
data StopRollupJobOptions = StopRollupJobOptions
  { srjoWaitForCompletion :: Maybe Bool,
    srjoTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | An empty options record — encodes to no query string, reproducing the
-- parameterless 'stopRollupJob'.
defaultStopRollupJobOptions :: StopRollupJobOptions
defaultStopRollupJobOptions =
  StopRollupJobOptions
    { srjoWaitForCompletion = Nothing,
      srjoTimeout = Nothing
    }

-- | Render a 'StopRollupJobOptions' as a @(key, value)@ list for
-- 'withQueries'. 'Nothing' fields are omitted.
stopRollupJobOptionsParams :: StopRollupJobOptions -> [(Text, Maybe Text)]
stopRollupJobOptionsParams StopRollupJobOptions {..} =
  catMaybes
    [ ("wait_for_completion",) . Just . boolText <$> srjoWaitForCompletion,
      ("timeout",) . Just <$> srjoTimeout
    ]
  where
    boolText True = "true"
    boolText False = "false"

------------------------------------------------------------------------------
-- Start / Stop acknowledgements
------------------------------------------------------------------------------

-- | Response of @POST /_rollup/job/{job_id}/_start@: @{"started": true}@.
newtype RollupJobStarted = RollupJobStarted
  { unRollupJobStarted :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON RollupJobStarted where
  parseJSON = withObject "RollupJobStarted" $ \o ->
    RollupJobStarted <$> o .:? "started" .!= True

instance ToJSON RollupJobStarted where
  toJSON (RollupJobStarted b) = object ["started" .= b]

-- | Response of @POST /_rollup/job/{job_id}/_stop@: @{"stopped": true}@.
-- The @stopped@ flag defaults to 'True' on a missing field so an empty
-- body still parses as a successful stop (ES emits the body in practice).
newtype RollupJobStopped = RollupJobStopped
  { unRollupJobStopped :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON RollupJobStopped where
  parseJSON = withObject "RollupJobStopped" $ \o ->
    RollupJobStopped <$> o .:? "stopped" .!= True

instance ToJSON RollupJobStopped where
  toJSON (RollupJobStopped b) = object ["stopped" .= b]

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

rollupJobConfigIdLens :: Lens' RollupJobConfig (Maybe RollupJobId)
rollupJobConfigIdLens = lens rjcId (\x y -> x {rjcId = y})

rollupJobConfigIndexPatternLens ::
  Lens' RollupJobConfig IndexPattern
rollupJobConfigIndexPatternLens =
  lens rjcIndexPattern (\x y -> x {rjcIndexPattern = y})

rollupJobConfigRollupIndexLens ::
  Lens' RollupJobConfig IndexName
rollupJobConfigRollupIndexLens =
  lens rjcRollupIndex (\x y -> x {rjcRollupIndex = y})

rollupJobConfigCronLens :: Lens' RollupJobConfig Text
rollupJobConfigCronLens =
  lens rjcCron (\x y -> x {rjcCron = y})

rollupJobConfigPageSizeLens :: Lens' RollupJobConfig Int
rollupJobConfigPageSizeLens =
  lens rjcPageSize (\x y -> x {rjcPageSize = y})

rollupJobConfigGroupsLens ::
  Lens' RollupJobConfig RollupGroups
rollupJobConfigGroupsLens =
  lens rjcGroups (\x y -> x {rjcGroups = y})

rollupJobConfigMetricsLens ::
  Lens' RollupJobConfig (Maybe (NonEmpty RollupJobMetric))
rollupJobConfigMetricsLens =
  lens rjcMetrics (\x y -> x {rjcMetrics = y})

rollupJobConfigTimeoutLens ::
  Lens' RollupJobConfig (Maybe Text)
rollupJobConfigTimeoutLens =
  lens rjcTimeout (\x y -> x {rjcTimeout = y})

rollupJobConfigHeadersLens ::
  Lens' RollupJobConfig (Maybe (KeyMap Value))
rollupJobConfigHeadersLens =
  lens rjcHeaders (\x y -> x {rjcHeaders = y})

rollupJobConfigExtrasLens ::
  Lens' RollupJobConfig (KeyMap Value)
rollupJobConfigExtrasLens =
  lens rjcExtras (\x y -> x {rjcExtras = y})

rollupGroupsDateHistogramLens ::
  Lens' RollupGroups RollupDateHistogramGroup
rollupGroupsDateHistogramLens =
  lens rgDateHistogram (\x y -> x {rgDateHistogram = y})

rollupGroupsTermsLens ::
  Lens' RollupGroups (Maybe RollupTermsGroup)
rollupGroupsTermsLens =
  lens rgTerms (\x y -> x {rgTerms = y})

rollupGroupsHistogramLens ::
  Lens' RollupGroups (Maybe RollupHistogramGroup)
rollupGroupsHistogramLens =
  lens rgHistogram (\x y -> x {rgHistogram = y})

rollupGroupsExtrasLens :: Lens' RollupGroups (KeyMap Value)
rollupGroupsExtrasLens =
  lens rgExtras (\x y -> x {rgExtras = y})

rollupDateHistogramGroupFieldLens ::
  Lens' RollupDateHistogramGroup FieldName
rollupDateHistogramGroupFieldLens =
  lens rdhgField (\x y -> x {rdhgField = y})

rollupDateHistogramGroupCalendarIntervalLens ::
  Lens' RollupDateHistogramGroup (Maybe Text)
rollupDateHistogramGroupCalendarIntervalLens =
  lens rdhgCalendarInterval (\x y -> x {rdhgCalendarInterval = y})

rollupDateHistogramGroupFixedIntervalLens ::
  Lens' RollupDateHistogramGroup (Maybe Text)
rollupDateHistogramGroupFixedIntervalLens =
  lens rdhgFixedInterval (\x y -> x {rdhgFixedInterval = y})

rollupDateHistogramGroupDelayLens ::
  Lens' RollupDateHistogramGroup (Maybe Text)
rollupDateHistogramGroupDelayLens =
  lens rdhgDelay (\x y -> x {rdhgDelay = y})

rollupDateHistogramGroupTimeZoneLens ::
  Lens' RollupDateHistogramGroup (Maybe Text)
rollupDateHistogramGroupTimeZoneLens =
  lens rdhgTimeZone (\x y -> x {rdhgTimeZone = y})

rollupDateHistogramGroupExtrasLens ::
  Lens' RollupDateHistogramGroup (KeyMap Value)
rollupDateHistogramGroupExtrasLens =
  lens rdhgExtras (\x y -> x {rdhgExtras = y})

rollupTermsGroupFieldsLens ::
  Lens' RollupTermsGroup (NonEmpty FieldName)
rollupTermsGroupFieldsLens =
  lens rtgFields (\x y -> x {rtgFields = y})

rollupTermsGroupExtrasLens ::
  Lens' RollupTermsGroup (KeyMap Value)
rollupTermsGroupExtrasLens =
  lens rtgExtras (\x y -> x {rtgExtras = y})

rollupHistogramGroupFieldsLens ::
  Lens' RollupHistogramGroup (NonEmpty FieldName)
rollupHistogramGroupFieldsLens =
  lens rhgFields (\x y -> x {rhgFields = y})

rollupHistogramGroupIntervalLens ::
  Lens' RollupHistogramGroup Int
rollupHistogramGroupIntervalLens =
  lens rhgInterval (\x y -> x {rhgInterval = y})

rollupHistogramGroupExtrasLens ::
  Lens' RollupHistogramGroup (KeyMap Value)
rollupHistogramGroupExtrasLens =
  lens rhgExtras (\x y -> x {rhgExtras = y})

rollupJobMetricFieldLens :: Lens' RollupJobMetric FieldName
rollupJobMetricFieldLens =
  lens rmField (\x y -> x {rmField = y})

rollupJobMetricMetricsLens ::
  Lens' RollupJobMetric (NonEmpty RollupJobMetricAgg)
rollupJobMetricMetricsLens =
  lens rmMetrics (\x y -> x {rmMetrics = y})

rollupJobMetricExtrasLens :: Lens' RollupJobMetric (KeyMap Value)
rollupJobMetricExtrasLens =
  lens rmExtras (\x y -> x {rmExtras = y})

getRollupJobsResponseListLens ::
  Lens' GetRollupJobsResponse [RollupJob]
getRollupJobsResponseListLens =
  lens
    unGetRollupJobsResponse
    (\_ y -> GetRollupJobsResponse y)

rollupJobConfigLens :: Lens' RollupJob RollupJobConfig
rollupJobConfigLens =
  lens rjConfig (\x y -> x {rjConfig = y})

rollupJobStatusLens :: Lens' RollupJob RollupJobStatus
rollupJobStatusLens =
  lens rjStatus (\x y -> x {rjStatus = y})

rollupJobStatsLens :: Lens' RollupJob RollupJobStats
rollupJobStatsLens =
  lens rjStats (\x y -> x {rjStats = y})

rollupJobStatusJobStateLens ::
  Lens' RollupJobStatus RollupJobState
rollupJobStatusJobStateLens =
  lens rjsJobState (\x y -> x {rjsJobState = y})

rollupJobStatusUpgradedDocIdLens ::
  Lens' RollupJobStatus (Maybe Bool)
rollupJobStatusUpgradedDocIdLens =
  lens rjsUpgradedDocId (\x y -> x {rjsUpgradedDocId = y})

rollupJobStatusExtrasLens ::
  Lens' RollupJobStatus (KeyMap Value)
rollupJobStatusExtrasLens =
  lens rjsExtras (\x y -> x {rjsExtras = y})

rollupJobStatsPagesProcessedLens ::
  Lens' RollupJobStats Integer
rollupJobStatsPagesProcessedLens =
  lens rstatPagesProcessed (\x y -> x {rstatPagesProcessed = y})

rollupJobStatsDocumentsProcessedLens ::
  Lens' RollupJobStats Integer
rollupJobStatsDocumentsProcessedLens =
  lens rstatDocumentsProcessed (\x y -> x {rstatDocumentsProcessed = y})

rollupJobStatsRollupsIndexedLens ::
  Lens' RollupJobStats Integer
rollupJobStatsRollupsIndexedLens =
  lens rstatRollupsIndexed (\x y -> x {rstatRollupsIndexed = y})

rollupJobStatsTriggerCountLens ::
  Lens' RollupJobStats Integer
rollupJobStatsTriggerCountLens =
  lens rstatTriggerCount (\x y -> x {rstatTriggerCount = y})

rollupJobStatsIndexFailuresLens ::
  Lens' RollupJobStats Integer
rollupJobStatsIndexFailuresLens =
  lens rstatIndexFailures (\x y -> x {rstatIndexFailures = y})

rollupJobStatsIndexTimeInMsLens ::
  Lens' RollupJobStats Integer
rollupJobStatsIndexTimeInMsLens =
  lens rstatIndexTimeInMs (\x y -> x {rstatIndexTimeInMs = y})

rollupJobStatsIndexTotalLens ::
  Lens' RollupJobStats Integer
rollupJobStatsIndexTotalLens =
  lens rstatIndexTotal (\x y -> x {rstatIndexTotal = y})

rollupJobStatsSearchFailuresLens ::
  Lens' RollupJobStats Integer
rollupJobStatsSearchFailuresLens =
  lens rstatSearchFailures (\x y -> x {rstatSearchFailures = y})

rollupJobStatsSearchTimeInMsLens ::
  Lens' RollupJobStats Integer
rollupJobStatsSearchTimeInMsLens =
  lens rstatSearchTimeInMs (\x y -> x {rstatSearchTimeInMs = y})

rollupJobStatsSearchTotalLens ::
  Lens' RollupJobStats Integer
rollupJobStatsSearchTotalLens =
  lens rstatSearchTotal (\x y -> x {rstatSearchTotal = y})

rollupJobStatsProcessingTimeInMsLens ::
  Lens' RollupJobStats Integer
rollupJobStatsProcessingTimeInMsLens =
  lens rstatProcessingTimeInMs (\x y -> x {rstatProcessingTimeInMs = y})

rollupJobStatsProcessingTotalLens ::
  Lens' RollupJobStats Integer
rollupJobStatsProcessingTotalLens =
  lens rstatProcessingTotal (\x y -> x {rstatProcessingTotal = y})

rollupJobStatsExtrasLens ::
  Lens' RollupJobStats (KeyMap Value)
rollupJobStatsExtrasLens =
  lens rstatExtras (\x y -> x {rstatExtras = y})

getRollupJobStatsResponseListLens ::
  Lens' GetRollupJobStatsResponse [RollupJobStatsEntry]
getRollupJobStatsResponseListLens =
  lens
    unGetRollupJobStatsResponse
    (\_ y -> GetRollupJobStatsResponse y)

rollupJobStatsEntryJobIdLens ::
  Lens' RollupJobStatsEntry RollupJobId
rollupJobStatsEntryJobIdLens =
  lens rjseJobId (\x y -> x {rjseJobId = y})

rollupJobStatsEntryStateLens ::
  Lens' RollupJobStatsEntry RollupJobStatus
rollupJobStatsEntryStateLens =
  lens rjseState (\x y -> x {rjseState = y})

rollupJobStatsEntryStatsLens ::
  Lens' RollupJobStatsEntry RollupJobStats
rollupJobStatsEntryStatsLens =
  lens rjseStats (\x y -> x {rjseStats = y})

rollupJobStatsEntryExtrasLens ::
  Lens' RollupJobStatsEntry (KeyMap Value)
rollupJobStatsEntryExtrasLens =
  lens rjseExtras (\x y -> x {rjseExtras = y})

rollupIndexCapabilitiesJobsLens ::
  Lens' RollupIndexCapabilities [RollupJobCapability]
rollupIndexCapabilitiesJobsLens =
  lens ricJobs (\x y -> x {ricJobs = y})

rollupJobCapabilityJobIdLens ::
  Lens' RollupJobCapability RollupJobId
rollupJobCapabilityJobIdLens =
  lens rjcJobId (\x y -> x {rjcJobId = y})

rollupJobCapabilityRollupIndexLens ::
  Lens' RollupJobCapability IndexName
rollupJobCapabilityRollupIndexLens =
  lens rjcRollupIndexCap (\x y -> x {rjcRollupIndexCap = y})

rollupJobCapabilityIndexPatternLens ::
  Lens' RollupJobCapability IndexPattern
rollupJobCapabilityIndexPatternLens =
  lens rjcIndexPatternCap (\x y -> x {rjcIndexPatternCap = y})

rollupJobCapabilityFieldsLens ::
  Lens' RollupJobCapability (Map Text [RollupFieldCapability])
rollupJobCapabilityFieldsLens =
  lens rjcFields (\x y -> x {rjcFields = y})

rollupFieldCapabilityAggLens ::
  Lens' RollupFieldCapability RollupCapabilityAgg
rollupFieldCapabilityAggLens =
  lens rfcAgg (\x y -> x {rfcAgg = y})

rollupFieldCapabilityTimeZoneLens ::
  Lens' RollupFieldCapability (Maybe Text)
rollupFieldCapabilityTimeZoneLens =
  lens rfcTimeZone (\x y -> x {rfcTimeZone = y})

rollupFieldCapabilityCalendarIntervalLens ::
  Lens' RollupFieldCapability (Maybe Text)
rollupFieldCapabilityCalendarIntervalLens =
  lens rfcCalendarInterval (\x y -> x {rfcCalendarInterval = y})

rollupFieldCapabilityFixedIntervalLens ::
  Lens' RollupFieldCapability (Maybe Text)
rollupFieldCapabilityFixedIntervalLens =
  lens rfcFixedInterval (\x y -> x {rfcFixedInterval = y})

rollupFieldCapabilityDelayLens ::
  Lens' RollupFieldCapability (Maybe Text)
rollupFieldCapabilityDelayLens =
  lens rfcDelay (\x y -> x {rfcDelay = y})

rollupFieldCapabilityExtrasLens ::
  Lens' RollupFieldCapability (KeyMap Value)
rollupFieldCapabilityExtrasLens =
  lens rfcExtras (\x y -> x {rfcExtras = y})

stopRollupJobOptionsTimeoutLens ::
  Lens' StopRollupJobOptions (Maybe Text)
stopRollupJobOptionsTimeoutLens =
  lens srjoTimeout (\x y -> x {srjoTimeout = y})

stopRollupJobOptionsWaitForCompletionLens ::
  Lens' StopRollupJobOptions (Maybe Bool)
stopRollupJobOptionsWaitForCompletionLens =
  lens srjoWaitForCompletion (\x y -> x {srjoWaitForCompletion = y})

rollupJobStartedLens :: Lens' RollupJobStarted Bool
rollupJobStartedLens =
  lens unRollupJobStarted (\_ y -> RollupJobStarted y)

rollupJobStoppedLens :: Lens' RollupJobStopped Bool
rollupJobStoppedLens =
  lens unRollupJobStopped (\_ y -> RollupJobStopped y)
