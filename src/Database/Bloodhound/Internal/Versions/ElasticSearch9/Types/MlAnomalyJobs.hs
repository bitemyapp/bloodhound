{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlAnomalyJobs
-- Description : Types for the Elasticsearch ML anomaly detector job APIs
--
-- Defines the request and response shapes for the Elasticsearch X-Pack ML
-- anomaly detector job endpoints (under @\/_ml\/anomaly_detectors/*@). An
-- anomaly detection job consumes a data feed and scores records for
-- abnormality.
--
-- * @PUT /_ml/anomaly_detectors/{job_id}@ — create ('MlAnomalyJob').
-- * @GET /_ml/anomaly_detectors[/{job_id}]@ — 'MlAnomalyJobsResponse'.
-- * @POST /_ml/anomaly_detectors/{job_id}/_update@ — update ('MlAnomalyJobUpdate').
-- * @DELETE /_ml/anomaly_detectors/{job_id}@ — returns 'Acknowledged'.
-- * @POST /_ml/anomaly_detectors/{job_id}/_open@ — returns 'Acknowledged'.
-- * @POST /_ml/anomaly_detectors/{job_id}/_close@ — returns 'Acknowledged'.
-- * @POST /_ml/anomaly_detectors/{job_id}/_forecast@ — 'MlForecastResponse'.
-- * @POST /_ml/anomaly_detectors/{job_id}/_flush@ — 'MlFlushResponse'.
-- * @POST /_ml/anomaly_detectors/{job_id}/_validate@ — 'MlValidateResponse'.
-- * @GET /_ml/anomaly_detectors/{job_id}/_stats@ — 'MlAnomalyJobStatsResponse'.
-- * @GET /_ml/anomaly_detectors/{job_id}/_results/{buckets,records,categories,influencers,overall_buckets}@ — 'MlAnomalyJobResults'.
-- * @GET /_ml/anomaly_detectors/{job_id}/_model_snapshots[/{snapshot_id}]@ — 'MlModelSnapshotsResponse'.
-- * @PUT /_ml/anomaly_detectors/{job_id}/_model_snapshots/{snapshot_id}@ — 'Acknowledged'.
-- * @DELETE /_ml/anomaly_detectors/{job_id}/_model_snapshots/{snapshot_id}@ — 'Acknowledged'.
-- * @POST /_ml/anomaly_detectors/{job_id}/_model_snapshots/{snapshot_id}/_revert@ — 'MlRevertSnapshotResponse'.
--
-- The analysis configuration (@analysis_config@, @data_description@,
-- @analysis_limits@, @model_plot_config@, @custom_settings@) and the
-- read-only results bodies are large and fast-moving; they are carried as
-- opaque 'Value's. Only the stable envelope and the response arrays are
-- typed, with unknown sibling fields preserved in the @*Extras@
-- 'KeyMap' catch-alls.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/group/endpoint-ml-anomaly>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlAnomalyJobs
  ( -- * Identity
    MlJobId (..),
    unMlJobId,
    MlModelSnapshotId (..),
    unMlModelSnapshotId,

    -- * Enums
    MlJobState (..),
    mlJobStateText,
    MlAnomalyResultType (..),
    mlAnomalyResultTypeSegment,

    -- * Request bodies
    MlAnomalyJob (..),
    defaultMlAnomalyJob,
    mlAnomalyJobAnalysisConfigLens,
    mlAnomalyJobDataDescriptionLens,
    mlAnomalyJobAnalysisLimitsLens,
    mlAnomalyJobBackgroundPersistenceLens,
    mlAnomalyJobDescriptionLens,
    mlAnomalyJobGroupsLens,
    mlAnomalyJobModelPlotConfigLens,
    mlAnomalyJobResultsIndexNameLens,
    mlAnomalyJobCustomSettingsLens,
    MlAnomalyJobUpdate (..),
    defaultMlAnomalyJobUpdate,
    mlAnomalyJobUpdateDescriptionLens,
    mlAnomalyJobUpdateAnalysisLimitsLens,
    mlAnomalyJobUpdateAnalysisConfigLens,
    mlAnomalyJobUpdateGroupsLens,
    mlAnomalyJobUpdateModelPlotConfigLens,
    mlAnomalyJobUpdateCustomSettingsLens,
    MlForecastOptions (..),
    defaultMlForecastOptions,
    MlFlushOptions (..),
    defaultMlFlushOptions,

    -- * Query options
    MlAnomalyJobOptions (..),
    defaultMlAnomalyJobOptions,
    mlAnomalyJobOptionsParams,

    -- * Responses
    MlAnomalyJobDocument (..),
    mlAnomalyJobDocumentIdLens,
    mlAnomalyJobDocumentStateLens,
    mlAnomalyJobDocumentJobTypeLens,
    mlAnomalyJobDocumentCreateTimeLens,
    mlAnomalyJobDocumentExtrasLens,
    MlAnomalyJobsResponse (..),
    mlAnomalyJobsResponseCountLens,
    mlAnomalyJobsResponseJobsLens,
    MlAnomalyJobStats (..),
    mlAnomalyJobStatsJobIdLens,
    mlAnomalyJobStatsStateLens,
    mlAnomalyJobStatsExtrasLens,
    MlAnomalyJobStatsResponse (..),
    mlAnomalyJobStatsResponseCountLens,
    mlAnomalyJobStatsResponseStatsLens,
    MlForecastResponse (..),
    mlForecastResponseAcknowledgedLens,
    mlForecastResponseForecastIdLens,
    MlFlushResponse (..),
    mlFlushResponseAcknowledgedLens,
    mlFlushResponseLastFinalizedBucketEndLens,
    MlValidateResponse (..),
    mlValidateResponseBodyLens,
    MlAnomalyJobResults (..),
    mlAnomalyJobResultsCountLens,
    mlAnomalyJobResultsBodyLens,
    MlModelSnapshotDocument (..),
    mlModelSnapshotDocumentIdLens,
    mlModelSnapshotDocumentExtrasLens,
    MlModelSnapshotsResponse (..),
    mlModelSnapshotsResponseCountLens,
    mlModelSnapshotsResponseSnapshotsLens,
    MlRevertSnapshotResponse (..),
    mlRevertSnapshotResponseModelLens,
    mlRevertSnapshotResponseModelSnapshotIdLens,
    mlRevertSnapshotResponseExtrasLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (catMaybes)
import Data.Scientific (Scientific)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- | The @<job_id>@ path segment of
-- @\/_ml\/anomaly_detectors\/<job_id>@. Forwarded verbatim.
newtype MlJobId = MlJobId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unMlJobId :: MlJobId -> Text
unMlJobId (MlJobId x) = x

-- | The @<snapshot_id>@ path segment of the model-snapshot endpoints.
newtype MlModelSnapshotId = MlModelSnapshotId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unMlModelSnapshotId :: MlModelSnapshotId -> Text
unMlModelSnapshotId (MlModelSnapshotId x) = x

-- | The @state@ of an anomaly job. Documented values: @opening@, @open@,
-- @closing@, @closed@, @deleting@, @deleted@, @failed@; the custom branch
-- absorbs anything newer.
data MlJobState
  = MlJobStateOpening
  | MlJobStateOpened
  | MlJobStateClosing
  | MlJobStateClosed
  | MlJobStateDeleting
  | MlJobStateDeleted
  | MlJobStateFailed
  | MlJobStateCustom Text
  deriving stock (Eq, Show)

mlJobStateText :: MlJobState -> Text
mlJobStateText = \case
  MlJobStateOpening -> "opening"
  MlJobStateOpened -> "open"
  MlJobStateClosing -> "closing"
  MlJobStateClosed -> "closed"
  MlJobStateDeleting -> "deleting"
  MlJobStateDeleted -> "deleted"
  MlJobStateFailed -> "failed"
  MlJobStateCustom t -> t

instance ToJSON MlJobState where
  toJSON = toJSON . mlJobStateText

instance FromJSON MlJobState where
  parseJSON = withText "MlJobState" $ \t ->
    pure $ case t of
      "opening" -> MlJobStateOpening
      "open" -> MlJobStateOpened
      "closing" -> MlJobStateClosing
      "closed" -> MlJobStateClosed
      "deleting" -> MlJobStateDeleting
      "deleted" -> MlJobStateDeleted
      "failed" -> MlJobStateFailed
      other -> MlJobStateCustom other

-- | Selects the results sub-resource of
-- @\/_ml\/anomaly_detectors\/{job_id}/_results\/<kind>@. Maps to the
-- documented path segment via 'mlAnomalyResultTypeSegment'.
data MlAnomalyResultType
  = MlAnomalyResultBuckets
  | MlAnomalyResultRecords
  | MlAnomalyResultCategories
  | MlAnomalyResultInfluencers
  | MlAnomalyResultOverallBuckets
  deriving stock (Eq, Show)

-- | The path segment for each 'MlAnomalyResultType'.
mlAnomalyResultTypeSegment :: MlAnomalyResultType -> Text
mlAnomalyResultTypeSegment = \case
  MlAnomalyResultBuckets -> "buckets"
  MlAnomalyResultRecords -> "records"
  MlAnomalyResultCategories -> "categories"
  MlAnomalyResultInfluencers -> "influencers"
  MlAnomalyResultOverallBuckets -> "overall_buckets"

-- | The PUT request body for
-- @PUT \/_ml\/anomaly_detectors\/{job_id}@ (ml-put-job). The
-- @analysis_config@ and @data_description@ are required; both are carried
-- as opaque 'Value's because their nested shape (detectors, influencers,
-- categorization, summary_count_field_name, time_field, …) is large and
-- evolves across releases.
data MlAnomalyJob = MlAnomalyJob
  { mlajAnalysisConfig :: Value,
    mlajDataDescription :: Value,
    mlajAnalysisLimits :: Maybe Value,
    mlajBackgroundPersistence :: Maybe Bool,
    mlajDescription :: Maybe Text,
    mlajGroups :: Maybe [Text],
    mlajModelPlotConfig :: Maybe Value,
    mlajResultsIndexName :: Maybe Text,
    mlajCustomSettings :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | A job body with empty @analysis_config@ \/ @data_description@ and
-- every optional field 'Nothing'.
defaultMlAnomalyJob :: MlAnomalyJob
defaultMlAnomalyJob =
  MlAnomalyJob
    { mlajAnalysisConfig = object [],
      mlajDataDescription = object [],
      mlajAnalysisLimits = Nothing,
      mlajBackgroundPersistence = Nothing,
      mlajDescription = Nothing,
      mlajGroups = Nothing,
      mlajModelPlotConfig = Nothing,
      mlajResultsIndexName = Nothing,
      mlajCustomSettings = Nothing
    }

instance ToJSON MlAnomalyJob where
  toJSON MlAnomalyJob {..} =
    omitNulls
      [ "analysis_config" .= mlajAnalysisConfig,
        "data_description" .= mlajDataDescription,
        "analysis_limits" .= mlajAnalysisLimits,
        "background_persistence" .= mlajBackgroundPersistence,
        "description" .= mlajDescription,
        "groups" .= mlajGroups,
        "model_plot_config" .= mlajModelPlotConfig,
        "results_index_name" .= mlajResultsIndexName,
        "custom_settings" .= mlajCustomSettings
      ]

instance FromJSON MlAnomalyJob where
  parseJSON = withObject "MlAnomalyJob" $ \o -> do
    analysisConfig <- o .:? "analysis_config"
    dataDescription <- o .:? "data_description"
    let mlajAnalysisConfig = maybe (object []) id analysisConfig
        mlajDataDescription = maybe (object []) id dataDescription
    mlajAnalysisLimits <- o .:? "analysis_limits"
    mlajBackgroundPersistence <- o .:? "background_persistence"
    mlajDescription <- o .:? "description"
    mlajGroups <- o .:? "groups"
    mlajModelPlotConfig <- o .:? "model_plot_config"
    mlajResultsIndexName <- o .:? "results_index_name"
    mlajCustomSettings <- o .:? "custom_settings"
    pure MlAnomalyJob {..}

mlAnomalyJobAnalysisConfigLens :: Lens' MlAnomalyJob Value
mlAnomalyJobAnalysisConfigLens =
  lens mlajAnalysisConfig (\x y -> x {mlajAnalysisConfig = y})

mlAnomalyJobDataDescriptionLens :: Lens' MlAnomalyJob Value
mlAnomalyJobDataDescriptionLens =
  lens mlajDataDescription (\x y -> x {mlajDataDescription = y})

mlAnomalyJobAnalysisLimitsLens :: Lens' MlAnomalyJob (Maybe Value)
mlAnomalyJobAnalysisLimitsLens =
  lens mlajAnalysisLimits (\x y -> x {mlajAnalysisLimits = y})

mlAnomalyJobBackgroundPersistenceLens :: Lens' MlAnomalyJob (Maybe Bool)
mlAnomalyJobBackgroundPersistenceLens =
  lens mlajBackgroundPersistence (\x y -> x {mlajBackgroundPersistence = y})

mlAnomalyJobDescriptionLens :: Lens' MlAnomalyJob (Maybe Text)
mlAnomalyJobDescriptionLens =
  lens mlajDescription (\x y -> x {mlajDescription = y})

mlAnomalyJobGroupsLens :: Lens' MlAnomalyJob (Maybe [Text])
mlAnomalyJobGroupsLens =
  lens mlajGroups (\x y -> x {mlajGroups = y})

mlAnomalyJobModelPlotConfigLens :: Lens' MlAnomalyJob (Maybe Value)
mlAnomalyJobModelPlotConfigLens =
  lens mlajModelPlotConfig (\x y -> x {mlajModelPlotConfig = y})

mlAnomalyJobResultsIndexNameLens :: Lens' MlAnomalyJob (Maybe Text)
mlAnomalyJobResultsIndexNameLens =
  lens mlajResultsIndexName (\x y -> x {mlajResultsIndexName = y})

mlAnomalyJobCustomSettingsLens :: Lens' MlAnomalyJob (Maybe Value)
mlAnomalyJobCustomSettingsLens =
  lens mlajCustomSettings (\x y -> x {mlajCustomSettings = y})

-- | The POST body for
-- @POST \/_ml\/anomaly_detectors\/{job_id}/_update@ (ml-update-job). Every
-- field is optional.
data MlAnomalyJobUpdate = MlAnomalyJobUpdate
  { mlajuDescription :: Maybe Text,
    mlajuAnalysisLimits :: Maybe Value,
    mlajuAnalysisConfig :: Maybe Value,
    mlajuGroups :: Maybe [Text],
    mlajuModelPlotConfig :: Maybe Value,
    mlajuCustomSettings :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | An empty update body — encodes to @{}@.
defaultMlAnomalyJobUpdate :: MlAnomalyJobUpdate
defaultMlAnomalyJobUpdate =
  MlAnomalyJobUpdate
    { mlajuDescription = Nothing,
      mlajuAnalysisLimits = Nothing,
      mlajuAnalysisConfig = Nothing,
      mlajuGroups = Nothing,
      mlajuModelPlotConfig = Nothing,
      mlajuCustomSettings = Nothing
    }

instance ToJSON MlAnomalyJobUpdate where
  toJSON MlAnomalyJobUpdate {..} =
    omitNulls
      [ "description" .= mlajuDescription,
        "analysis_limits" .= mlajuAnalysisLimits,
        "analysis_config" .= mlajuAnalysisConfig,
        "groups" .= mlajuGroups,
        "model_plot_config" .= mlajuModelPlotConfig,
        "custom_settings" .= mlajuCustomSettings
      ]

instance FromJSON MlAnomalyJobUpdate where
  parseJSON = withObject "MlAnomalyJobUpdate" $ \o ->
    MlAnomalyJobUpdate
      <$> o .:? "description"
      <*> o .:? "analysis_limits"
      <*> o .:? "analysis_config"
      <*> o .:? "groups"
      <*> o .:? "model_plot_config"
      <*> o .:? "custom_settings"

mlAnomalyJobUpdateDescriptionLens :: Lens' MlAnomalyJobUpdate (Maybe Text)
mlAnomalyJobUpdateDescriptionLens =
  lens mlajuDescription (\x y -> x {mlajuDescription = y})

mlAnomalyJobUpdateAnalysisLimitsLens :: Lens' MlAnomalyJobUpdate (Maybe Value)
mlAnomalyJobUpdateAnalysisLimitsLens =
  lens mlajuAnalysisLimits (\x y -> x {mlajuAnalysisLimits = y})

mlAnomalyJobUpdateAnalysisConfigLens :: Lens' MlAnomalyJobUpdate (Maybe Value)
mlAnomalyJobUpdateAnalysisConfigLens =
  lens mlajuAnalysisConfig (\x y -> x {mlajuAnalysisConfig = y})

mlAnomalyJobUpdateGroupsLens :: Lens' MlAnomalyJobUpdate (Maybe [Text])
mlAnomalyJobUpdateGroupsLens =
  lens mlajuGroups (\x y -> x {mlajuGroups = y})

mlAnomalyJobUpdateModelPlotConfigLens :: Lens' MlAnomalyJobUpdate (Maybe Value)
mlAnomalyJobUpdateModelPlotConfigLens =
  lens mlajuModelPlotConfig (\x y -> x {mlajuModelPlotConfig = y})

mlAnomalyJobUpdateCustomSettingsLens :: Lens' MlAnomalyJobUpdate (Maybe Value)
mlAnomalyJobUpdateCustomSettingsLens =
  lens mlajuCustomSettings (\x y -> x {mlajuCustomSettings = y})

-- | Optional URI query parameters and POST body for the forecast endpoint.
-- Documented fields: @max_active_notifications@, @duration@, @expires_in@.
-- All optional; 'defaultMlForecastOptions' encodes @{}@.
data MlForecastOptions = MlForecastOptions
  { mlfoMaxActiveNotifications :: Maybe Int,
    mlfoDuration :: Maybe Text,
    mlfoExpiresIn :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultMlForecastOptions :: MlForecastOptions
defaultMlForecastOptions =
  MlForecastOptions
    { mlfoMaxActiveNotifications = Nothing,
      mlfoDuration = Nothing,
      mlfoExpiresIn = Nothing
    }

instance ToJSON MlForecastOptions where
  toJSON MlForecastOptions {..} =
    omitNulls
      [ "max_active_notifications" .= mlfoMaxActiveNotifications,
        "duration" .= mlfoDuration,
        "expires_in" .= mlfoExpiresIn
      ]

instance FromJSON MlForecastOptions where
  parseJSON = withObject "MlForecastOptions" $ \o ->
    MlForecastOptions
      <$> o .:? "max_active_notifications"
      <*> o .:? "duration"
      <*> o .:? "expires_in"

-- | Optional POST body for the flush endpoint. Documented fields:
-- @calc_interim@, @start@, @end@, @advance_time@, @skip_time@. All
-- optional; 'defaultMlFlushOptions' encodes @{}@.
data MlFlushOptions = MlFlushOptions
  { mlfloCalcInterim :: Maybe Bool,
    mlfloStart :: Maybe Text,
    mlfloEnd :: Maybe Text,
    mlfloAdvanceTime :: Maybe Text,
    mlfloSkipTime :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultMlFlushOptions :: MlFlushOptions
defaultMlFlushOptions =
  MlFlushOptions
    { mlfloCalcInterim = Nothing,
      mlfloStart = Nothing,
      mlfloEnd = Nothing,
      mlfloAdvanceTime = Nothing,
      mlfloSkipTime = Nothing
    }

instance ToJSON MlFlushOptions where
  toJSON MlFlushOptions {..} =
    omitNulls
      [ "calc_interim" .= mlfloCalcInterim,
        "start" .= mlfloStart,
        "end" .= mlfloEnd,
        "advance_time" .= mlfloAdvanceTime,
        "skip_time" .= mlfloSkipTime
      ]

instance FromJSON MlFlushOptions where
  parseJSON = withObject "MlFlushOptions" $ \o ->
    MlFlushOptions
      <$> o .:? "calc_interim"
      <*> o .:? "start"
      <*> o .:? "end"
      <*> o .:? "advance_time"
      <*> o .:? "skip_time"

-- | Optional URI query parameters shared across the anomaly job endpoints:
-- @from@ \/ @size@ (list pagination), @exclude_generated@ (GET),
-- @advanced_stats@ (stats), @force@ (delete\/close),
-- @timeout@ (open\/close), @delete_intervening_results@ (revert). All
-- optional; 'defaultMlAnomalyJobOptions' renders no query string.
data MlAnomalyJobOptions = MlAnomalyJobOptions
  { mlajoFrom :: Maybe Int,
    mlajoSize :: Maybe Int,
    mlajoExcludeGenerated :: Maybe Bool,
    mlajoAdvancedStats :: Maybe Bool,
    mlajoForce :: Maybe Bool,
    mlajoTimeout :: Maybe Text,
    mlajoDeleteInterveningResults :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultMlAnomalyJobOptions :: MlAnomalyJobOptions
defaultMlAnomalyJobOptions =
  MlAnomalyJobOptions
    { mlajoFrom = Nothing,
      mlajoSize = Nothing,
      mlajoExcludeGenerated = Nothing,
      mlajoAdvancedStats = Nothing,
      mlajoForce = Nothing,
      mlajoTimeout = Nothing,
      mlajoDeleteInterveningResults = Nothing
    }

-- | Render 'MlAnomalyJobOptions' as a list of @(key, value)@ query
-- parameters suitable for 'withQueries'. 'Nothing' fields are omitted.
mlAnomalyJobOptionsParams :: MlAnomalyJobOptions -> [(Text, Maybe Text)]
mlAnomalyJobOptionsParams MlAnomalyJobOptions {..} =
  catMaybes
    [ (("from",) . Just . intText) <$> mlajoFrom,
      (("size",) . Just . intText) <$> mlajoSize,
      (("exclude_generated",) . Just . boolText) <$> mlajoExcludeGenerated,
      (("advanced_stats",) . Just . boolText) <$> mlajoAdvancedStats,
      (("force",) . Just . boolText) <$> mlajoForce,
      (("timeout",) . Just) <$> mlajoTimeout,
      (("delete_intervening_results",) . Just . boolText) <$> mlajoDeleteInterveningResults
    ]
  where
    boolText b = if b then "true" else "false"
    intText = T.pack . show

-- | The stored configuration of a single anomaly job, as returned by
-- @GET \/_ml\/anomaly_detectors[\/{job_id}]@ (the @jobs@ array entry). The
-- envelope is typed; everything else (@analysis_config@,
-- @data_description@, @create_time@, @model_snapshot_id@, ...) is folded
-- into 'mlajdExtras'.
data MlAnomalyJobDocument = MlAnomalyJobDocument
  { mlajdId :: Maybe Text,
    mlajdState :: Maybe MlJobState,
    mlajdJobType :: Maybe Text,
    mlajdCreateTime :: Maybe Scientific,
    mlajdExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownJobDocumentKeys :: [Key]
knownJobDocumentKeys = ["job_id", "state", "job_type", "create_time"]

instance ToJSON MlAnomalyJobDocument where
  toJSON MlAnomalyJobDocument {..} =
    omitNulls $
      [ "job_id" .= mlajdId,
        "state" .= mlajdState,
        "job_type" .= mlajdJobType,
        "create_time" .= mlajdCreateTime
      ]
        ++ maybe [] KeyMap.toList mlajdExtras

instance FromJSON MlAnomalyJobDocument where
  parseJSON = withObject "MlAnomalyJobDocument" $ \o -> do
    mlajdId <- o .:? "job_id"
    mlajdState <- o .:? "state"
    mlajdJobType <- o .:? "job_type"
    mlajdCreateTime <- o .:? "create_time"
    let extras = deleteSeveral knownJobDocumentKeys o
        mlajdExtras = if null extras then Nothing else Just extras
    pure MlAnomalyJobDocument {..}

mlAnomalyJobDocumentIdLens :: Lens' MlAnomalyJobDocument (Maybe Text)
mlAnomalyJobDocumentIdLens =
  lens mlajdId (\x y -> x {mlajdId = y})

mlAnomalyJobDocumentStateLens :: Lens' MlAnomalyJobDocument (Maybe MlJobState)
mlAnomalyJobDocumentStateLens =
  lens mlajdState (\x y -> x {mlajdState = y})

mlAnomalyJobDocumentJobTypeLens :: Lens' MlAnomalyJobDocument (Maybe Text)
mlAnomalyJobDocumentJobTypeLens =
  lens mlajdJobType (\x y -> x {mlajdJobType = y})

mlAnomalyJobDocumentCreateTimeLens :: Lens' MlAnomalyJobDocument (Maybe Scientific)
mlAnomalyJobDocumentCreateTimeLens =
  lens mlajdCreateTime (\x y -> x {mlajdCreateTime = y})

mlAnomalyJobDocumentExtrasLens :: Lens' MlAnomalyJobDocument (Maybe (KeyMap.KeyMap Value))
mlAnomalyJobDocumentExtrasLens =
  lens mlajdExtras (\x y -> x {mlajdExtras = y})

-- | Response body of @GET \/_ml\/anomaly_detectors[\/{job_id}]@. The
-- @count@ defaults to the length of @jobs@ when the server omits it; the
-- array defaults to @[]@.
data MlAnomalyJobsResponse = MlAnomalyJobsResponse
  { mlajsrCount :: Maybe Int,
    mlajsrJobs :: [MlAnomalyJobDocument]
  }
  deriving stock (Eq, Show)

instance ToJSON MlAnomalyJobsResponse where
  toJSON MlAnomalyJobsResponse {..} =
    omitNulls
      [ "count" .= mlajsrCount,
        "jobs" .= mlajsrJobs
      ]

instance FromJSON MlAnomalyJobsResponse where
  parseJSON = withObject "MlAnomalyJobsResponse" $ \o -> do
    mlajsrJobs <- o .:? "jobs" .!= []
    mCount <- o .:? "count"
    let mlajsrCount = mCount <|> Just (length mlajsrJobs)
    pure MlAnomalyJobsResponse {..}

mlAnomalyJobsResponseCountLens :: Lens' MlAnomalyJobsResponse (Maybe Int)
mlAnomalyJobsResponseCountLens =
  lens mlajsrCount (\x y -> x {mlajsrCount = y})

mlAnomalyJobsResponseJobsLens :: Lens' MlAnomalyJobsResponse [MlAnomalyJobDocument]
mlAnomalyJobsResponseJobsLens =
  lens mlajsrJobs (\x y -> x {mlajsrJobs = y})

-- | The per-job entry in the @jobs@ array of a stats response. Only
-- @job_id@ and @state@ are typed; the large, volatile statistics
-- (@data_counts@, @model_size_stats@, @forecasts_stats@, @node@, ...) are
-- folded into 'mlajssExtras'.
data MlAnomalyJobStats = MlAnomalyJobStats
  { mlajssJobId :: Maybe Text,
    mlajssState :: Maybe MlJobState,
    mlajssExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownJobStatsKeys :: [Key]
knownJobStatsKeys = ["job_id", "state"]

instance ToJSON MlAnomalyJobStats where
  toJSON MlAnomalyJobStats {..} =
    omitNulls $
      [ "job_id" .= mlajssJobId,
        "state" .= mlajssState
      ]
        ++ maybe [] KeyMap.toList mlajssExtras

instance FromJSON MlAnomalyJobStats where
  parseJSON = withObject "MlAnomalyJobStats" $ \o -> do
    mlajssJobId <- o .:? "job_id"
    mlajssState <- o .:? "state"
    let extras = deleteSeveral knownJobStatsKeys o
        mlajssExtras = if null extras then Nothing else Just extras
    pure MlAnomalyJobStats {..}

mlAnomalyJobStatsJobIdLens :: Lens' MlAnomalyJobStats (Maybe Text)
mlAnomalyJobStatsJobIdLens =
  lens mlajssJobId (\x y -> x {mlajssJobId = y})

mlAnomalyJobStatsStateLens :: Lens' MlAnomalyJobStats (Maybe MlJobState)
mlAnomalyJobStatsStateLens =
  lens mlajssState (\x y -> x {mlajssState = y})

mlAnomalyJobStatsExtrasLens :: Lens' MlAnomalyJobStats (Maybe (KeyMap.KeyMap Value))
mlAnomalyJobStatsExtrasLens =
  lens mlajssExtras (\x y -> x {mlajssExtras = y})

-- | Response body of @GET \/_ml\/anomaly_detectors\/{job_id}/_stats@. The
-- @count@ defaults to the length of @jobs@ when absent.
data MlAnomalyJobStatsResponse = MlAnomalyJobStatsResponse
  { mlajsrrCount :: Maybe Int,
    mlajsrrStats :: [MlAnomalyJobStats]
  }
  deriving stock (Eq, Show)

instance ToJSON MlAnomalyJobStatsResponse where
  toJSON MlAnomalyJobStatsResponse {..} =
    omitNulls
      [ "count" .= mlajsrrCount,
        "jobs" .= mlajsrrStats
      ]

instance FromJSON MlAnomalyJobStatsResponse where
  parseJSON = withObject "MlAnomalyJobStatsResponse" $ \o -> do
    mlajsrrStats <- o .:? "jobs" .!= []
    mCount <- o .:? "count"
    let mlajsrrCount = mCount <|> Just (length mlajsrrStats)
    pure MlAnomalyJobStatsResponse {..}

mlAnomalyJobStatsResponseCountLens :: Lens' MlAnomalyJobStatsResponse (Maybe Int)
mlAnomalyJobStatsResponseCountLens =
  lens mlajsrrCount (\x y -> x {mlajsrrCount = y})

mlAnomalyJobStatsResponseStatsLens :: Lens' MlAnomalyJobStatsResponse [MlAnomalyJobStats]
mlAnomalyJobStatsResponseStatsLens =
  lens mlajsrrStats (\x y -> x {mlajsrrStats = y})

-- | Response body of @POST \/_ml\/anomaly_detectors\/{job_id}/_forecast@.
-- @acknowledged@ defaults to @True@ when the server omits it.
data MlForecastResponse = MlForecastResponse
  { mlfrAcknowledged :: Maybe Bool,
    mlfrForecastId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON MlForecastResponse where
  toJSON MlForecastResponse {..} =
    omitNulls
      [ "acknowledged" .= mlfrAcknowledged,
        "forecast_id" .= mlfrForecastId
      ]

instance FromJSON MlForecastResponse where
  parseJSON = withObject "MlForecastResponse" $ \o -> do
    mAck <- o .:? "acknowledged"
    let mlfrAcknowledged = mAck <|> Just True
    mlfrForecastId <- o .:? "forecast_id"
    pure MlForecastResponse {..}

mlForecastResponseAcknowledgedLens :: Lens' MlForecastResponse (Maybe Bool)
mlForecastResponseAcknowledgedLens =
  lens mlfrAcknowledged (\x y -> x {mlfrAcknowledged = y})

mlForecastResponseForecastIdLens :: Lens' MlForecastResponse (Maybe Text)
mlForecastResponseForecastIdLens =
  lens mlfrForecastId (\x y -> x {mlfrForecastId = y})

-- | Response body of @POST \/_ml\/anomaly_detectors\/{job_id}/_flush@.
-- Both fields are optional.
data MlFlushResponse = MlFlushResponse
  { mlflrAcknowledged :: Maybe Bool,
    mlflrLastFinalizedBucketEnd :: Maybe Scientific
  }
  deriving stock (Eq, Show)

instance ToJSON MlFlushResponse where
  toJSON MlFlushResponse {..} =
    omitNulls
      [ "acknowledged" .= mlflrAcknowledged,
        "last_finalized_bucket_end" .= mlflrLastFinalizedBucketEnd
      ]

instance FromJSON MlFlushResponse where
  parseJSON = withObject "MlFlushResponse" $ \o ->
    MlFlushResponse
      <$> o .:? "acknowledged"
      <*> o .:? "last_finalized_bucket_end"

mlFlushResponseAcknowledgedLens :: Lens' MlFlushResponse (Maybe Bool)
mlFlushResponseAcknowledgedLens =
  lens mlflrAcknowledged (\x y -> x {mlflrAcknowledged = y})

mlFlushResponseLastFinalizedBucketEndLens :: Lens' MlFlushResponse (Maybe Scientific)
mlFlushResponseLastFinalizedBucketEndLens =
  lens mlflrLastFinalizedBucketEnd (\x y -> x {mlflrLastFinalizedBucketEnd = y})

-- | Response body of @POST \/_ml\/anomaly_detectors\/{job_id}/_validate@,
-- carried verbatim as an opaque 'Value' (the validation report shape
-- varies by analyzer kind).
data MlValidateResponse = MlValidateResponse
  { mlvrBody :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON MlValidateResponse where
  toJSON MlValidateResponse {..} = mlvrBody

instance FromJSON MlValidateResponse where
  parseJSON v = pure $ MlValidateResponse v

mlValidateResponseBodyLens :: Lens' MlValidateResponse Value
mlValidateResponseBodyLens =
  lens mlvrBody (\x y -> x {mlvrBody = y})

-- | Response body of the read-only results endpoints
-- (@\/_ml\/anomaly_detectors\/{job_id}/_results\/*@). The @count@ is typed
-- when present; the whole results array (buckets, records, categories or
-- influencers) is carried verbatim as an opaque 'Value'.
data MlAnomalyJobResults = MlAnomalyJobResults
  { mlrCount :: Maybe Int,
    mlrBody :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON MlAnomalyJobResults where
  toJSON MlAnomalyJobResults {..} =
    case mlrBody of
      Object o ->
        Object (maybe o (\n -> KeyMap.insert "count" (toJSON n) o) mlrCount)
      other -> other

instance FromJSON MlAnomalyJobResults where
  parseJSON = withObject "MlAnomalyJobResults" $ \o -> do
    mlrCount <- o .:? "count"
    pure MlAnomalyJobResults {mlrBody = Object o, mlrCount = mlrCount}

mlAnomalyJobResultsCountLens :: Lens' MlAnomalyJobResults (Maybe Int)
mlAnomalyJobResultsCountLens =
  lens mlrCount (\x y -> x {mlrCount = y})

mlAnomalyJobResultsBodyLens :: Lens' MlAnomalyJobResults Value
mlAnomalyJobResultsBodyLens =
  lens mlrBody (\x y -> x {mlrBody = y})

-- | The stored configuration of a single model snapshot, as returned by
-- @GET \/_ml\/anomaly_detectors\/{job_id}/_model_snapshots[/{snapshot_id}]@.
-- Only @id@ is typed; everything else is folded into 'mlmsdExtras'.
data MlModelSnapshotDocument = MlModelSnapshotDocument
  { mlmsdId :: Maybe Text,
    mlmsdExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownSnapshotKeys :: [Key]
knownSnapshotKeys = ["id"]

instance ToJSON MlModelSnapshotDocument where
  toJSON MlModelSnapshotDocument {..} =
    omitNulls $
      [ "id" .= mlmsdId
      ]
        ++ maybe [] KeyMap.toList mlmsdExtras

instance FromJSON MlModelSnapshotDocument where
  parseJSON = withObject "MlModelSnapshotDocument" $ \o -> do
    mlmsdId <- o .:? "id"
    let extras = deleteSeveral knownSnapshotKeys o
        mlmsdExtras = if null extras then Nothing else Just extras
    pure MlModelSnapshotDocument {..}

mlModelSnapshotDocumentIdLens :: Lens' MlModelSnapshotDocument (Maybe Text)
mlModelSnapshotDocumentIdLens =
  lens mlmsdId (\x y -> x {mlmsdId = y})

mlModelSnapshotDocumentExtrasLens :: Lens' MlModelSnapshotDocument (Maybe (KeyMap.KeyMap Value))
mlModelSnapshotDocumentExtrasLens =
  lens mlmsdExtras (\x y -> x {mlmsdExtras = y})

-- | Response body of
-- @GET \/_ml\/anomaly_detectors\/{job_id}/_model_snapshots[/{snapshot_id}]@.
-- The @count@ defaults to the length of @model_snapshots@ when absent.
data MlModelSnapshotsResponse = MlModelSnapshotsResponse
  { mlmsrCount :: Maybe Int,
    mlmsrSnapshots :: [MlModelSnapshotDocument]
  }
  deriving stock (Eq, Show)

instance ToJSON MlModelSnapshotsResponse where
  toJSON MlModelSnapshotsResponse {..} =
    omitNulls
      [ "count" .= mlmsrCount,
        "model_snapshots" .= mlmsrSnapshots
      ]

instance FromJSON MlModelSnapshotsResponse where
  parseJSON = withObject "MlModelSnapshotsResponse" $ \o -> do
    mlmsrSnapshots <- o .:? "model_snapshots" .!= []
    mCount <- o .:? "count"
    let mlmsrCount = mCount <|> Just (length mlmsrSnapshots)
    pure MlModelSnapshotsResponse {..}

mlModelSnapshotsResponseCountLens :: Lens' MlModelSnapshotsResponse (Maybe Int)
mlModelSnapshotsResponseCountLens =
  lens mlmsrCount (\x y -> x {mlmsrCount = y})

mlModelSnapshotsResponseSnapshotsLens :: Lens' MlModelSnapshotsResponse [MlModelSnapshotDocument]
mlModelSnapshotsResponseSnapshotsLens =
  lens mlmsrSnapshots (\x y -> x {mlmsrSnapshots = y})

-- | Response body of
-- @POST \/_ml\/anomaly_detectors\/{job_id}/_model_snapshots/{snapshot_id}/_revert@.
-- @model@ and @model_snapshot_id@ are typed when present; the rest of the
-- report (e.g. @records_deleted@) is folded into 'mlrsrExtras'.
data MlRevertSnapshotResponse = MlRevertSnapshotResponse
  { mlrsrModel :: Maybe Value,
    mlrsrModelSnapshotId :: Maybe Text,
    mlrsrExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownRevertKeys :: [Key]
knownRevertKeys = ["model", "model_snapshot_id"]

instance ToJSON MlRevertSnapshotResponse where
  toJSON MlRevertSnapshotResponse {..} =
    omitNulls $
      [ "model" .= mlrsrModel,
        "model_snapshot_id" .= mlrsrModelSnapshotId
      ]
        ++ maybe [] KeyMap.toList mlrsrExtras

instance FromJSON MlRevertSnapshotResponse where
  parseJSON = withObject "MlRevertSnapshotResponse" $ \o -> do
    mlrsrModel <- o .:? "model"
    mlrsrModelSnapshotId <- o .:? "model_snapshot_id"
    let extras = deleteSeveral knownRevertKeys o
        mlrsrExtras = if null extras then Nothing else Just extras
    pure MlRevertSnapshotResponse {..}

mlRevertSnapshotResponseModelLens :: Lens' MlRevertSnapshotResponse (Maybe Value)
mlRevertSnapshotResponseModelLens =
  lens mlrsrModel (\x y -> x {mlrsrModel = y})

mlRevertSnapshotResponseModelSnapshotIdLens :: Lens' MlRevertSnapshotResponse (Maybe Text)
mlRevertSnapshotResponseModelSnapshotIdLens =
  lens mlrsrModelSnapshotId (\x y -> x {mlrsrModelSnapshotId = y})

mlRevertSnapshotResponseExtrasLens :: Lens' MlRevertSnapshotResponse (Maybe (KeyMap.KeyMap Value))
mlRevertSnapshotResponseExtrasLens =
  lens mlrsrExtras (\x y -> x {mlrsrExtras = y})
