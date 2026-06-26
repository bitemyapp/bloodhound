{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Transform
-- Description : Types for the Elasticsearch X-Pack Transform API
--
-- Defines the request and response shapes for the ES X-Pack Transform
-- endpoints (under @\/_transform\/*@). A transform continuously or on
-- schedule materialises a destination index from a pivot (aggregation)
-- or a latest-selection over one or more source indices.
--
-- * @PUT /_transform/{transform_id}@ — create ('TransformConfig'),
--   returns 'PutTransformResponse' (with 'PutTransformOptions').
-- * @POST /_transform/{transform_id}/_update@ — update, returns
--   'Acknowledged' (with 'UpdateTransformOptions').
-- * @GET /_transform[/{transform_id}]@ — 'TransformsResponse'.
-- * @DELETE /_transform/{transform_id}@ — 'DeleteTransformResponse'
--   (with 'DeleteTransformOptions').
-- * @POST /_transform/{transform_id}/_start@ — returns 'Acknowledged'
--   (with 'StartTransformOptions').
-- * @POST /_transform/{transform_id}/_stop@ — 'StopTransformResponse'
--   (with 'StopTransformOptions').
-- * @POST /_transform/_preview@ — 'PreviewTransformResponse' (body is a
--   'TransformConfig'; with 'PreviewTransformOptions').
-- * @GET /_transform/_stats[/{transform_id}]@ — 'TransformStatsResponse'
--   (with 'GetTransformStatsOptions').
-- * @GET /_transform/{transform_id}/_explain@ — 'TransformExplainResponse'.
--
-- The Transform API ships in the free (basic) X-Pack tier and is
-- available across ES7\/ES8\/ES9 with the same wire surface, which is why
-- these types live in the Common layer alongside SLM\/ILM\/Enrich.
-- OpenSearch implements a /different/ transform plugin under
-- @_plugins\/_transform\/*@ with a distinct wire shape; the types in this
-- module are ES-only.
--
-- The config body uses the same forward-compatible strategy as
-- "Database.Bloodhound.Internal.Versions.Common.Types.Enrich": the stable
-- category-specific fields are typed, the large generic query\/aggregation
-- DSL bodies (the @pivot@, the @source.query@) are carried as opaque
-- 'Value's, and every record carries an @extras@ 'KeyMap' catch-all so
-- unknown sibling fields survive a round-trip through @encode . decode@.
-- The @pivot@ body is kept opaque for the same reason
-- "Database.Bloodhound.Internal.Versions.Common.Types.Watcher" keeps the
-- watch body opaque: a typed pivot\/group_by\/aggregations codec would be
-- large and brittle and would duplicate the query\/aggregation DSL. The
-- smaller, stable @latest@ transform config is fully typed.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/transform-apis.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Transform
  ( -- * Identity
    TransformId (..),

    -- * Enums
    TransformState (..),
    transformStateText,
    TransformHealth (..),
    transformHealthText,

    -- * Config components
    TransformSource (..),
    defaultTransformSource,
    transformSourceIndexLens,
    transformSourceQueryLens,
    transformSourceRuntimeMappingsLens,
    transformSourceExtrasLens,
    TransformDestination (..),
    defaultTransformDestination,
    transformDestinationIndexLens,
    transformDestinationPipelineLens,
    transformDestinationExtrasLens,
    TransformLatest (..),
    defaultTransformLatest,
    transformLatestUniqueKeyLens,
    transformLatestSortLens,
    transformLatestExtrasLens,
    TransformSync (..),
    defaultTransformSync,
    transformSyncTimeLens,
    transformSyncExtrasLens,
    TransformSyncTime (..),
    defaultTransformSyncTime,
    transformSyncTimeFieldLens,
    transformSyncTimeDelayLens,
    transformSyncTimeScheduleLens,
    transformSyncTimeExtrasLens,
    TransformSettings (..),
    defaultTransformSettings,
    transformSettingsMaxPageSearchSizeLens,
    transformSettingsDocsPerSecondLens,
    transformSettingsAlignCheckpointsLens,
    transformSettingsDatesAsEpochMillisLens,
    transformSettingsExtrasLens,

    -- * Transform config (PUT body / GET value)
    TransformConfig (..),
    defaultTransformConfig,
    transformConfigSourceLens,
    transformConfigDestLens,
    transformConfigPivotLens,
    transformConfigLatestLens,
    transformConfigDescriptionLens,
    transformConfigFrequencyLens,
    transformConfigSyncLens,
    transformConfigSettingsLens,
    transformConfigIdLens,
    transformConfigVersionLens,
    transformConfigCreateTimeLens,
    transformConfigExtrasLens,

    -- * PUT response
    PutTransformResponse (..),
    putTransformResponseIdLens,
    putTransformResponseAcknowledgedLens,
    putTransformResponseExtrasLens,

    -- * GET response
    TransformsResponse (..),
    transformsResponseCountLens,
    transformsResponseTransformsLens,
    transformsResponseExtrasLens,

    -- * DELETE response
    DeleteTransformResponse (..),
    deleteTransformResponseAcknowledgedLens,
    deleteTransformResponseDeletedTasksCountLens,
    deleteTransformResponseExtrasLens,

    -- * STOP response
    StopTransformResponse (..),
    stopTransformResponseAcknowledgedLens,
    stopTransformResponseStoppedLens,
    stopTransformResponseExtrasLens,

    -- * PREVIEW response
    PreviewTransformResponse (..),
    previewTransformResponsePreviewLens,
    previewTransformResponseGeneratedDestIndexLens,
    previewTransformResponseExtrasLens,

    -- * Stats response
    TransformStatsResponse (..),
    transformStatsResponseCountLens,
    transformStatsResponseStatsLens,
    transformStatsResponseExtrasLens,
    TransformStats (..),
    transformStatsIdLens,
    transformStatsStateLens,
    transformStatsHealthLens,
    transformStatsCheckpointingLens,
    transformStatsDocumentsIndexedLens,
    transformStatsDocumentsProcessedLens,
    transformStatsDocumentsDeletedLens,
    transformStatsDocumentsFailedLens,
    transformStatsExtrasLens,

    -- * Explain response
    TransformExplainResponse (..),
    transformExplainResponseTransformsLens,
    transformExplainResponseExtrasLens,
    TransformExplainEntry (..),
    transformExplainEntryIdLens,
    transformExplainEntryExtrasLens,

    -- * URI options
    PutTransformOptions (..),
    defaultPutTransformOptions,
    putTransformOptionsParams,
    putTransformOptionsDeferValidationLens,
    putTransformOptionsTimeoutLens,
    UpdateTransformOptions (..),
    defaultUpdateTransformOptions,
    updateTransformOptionsParams,
    updateTransformOptionsDeferValidationLens,
    GetTransformsOptions (..),
    defaultGetTransformsOptions,
    getTransformsOptionsParams,
    getTransformsOptionsFromLens,
    getTransformsOptionsSizeLens,
    getTransformsOptionsAllowNoMatchLens,
    getTransformsOptionsExcludeGeneratedLens,
    DeleteTransformOptions (..),
    defaultDeleteTransformOptions,
    deleteTransformOptionsParams,
    deleteTransformOptionsForceLens,
    deleteTransformOptionsDeleteDestIndexLens,
    StartTransformOptions (..),
    defaultStartTransformOptions,
    startTransformOptionsParams,
    startTransformOptionsDeferValidationLens,
    startTransformOptionsTimeoutLens,
    StopTransformOptions (..),
    defaultStopTransformOptions,
    stopTransformOptionsParams,
    stopTransformOptionsWaitForCheckpointLens,
    stopTransformOptionsWaitForCompletionLens,
    stopTransformOptionsAllowNoMatchLens,
    stopTransformOptionsTimeoutLens,
    PreviewTransformOptions (..),
    defaultPreviewTransformOptions,
    previewTransformOptionsParams,
    previewTransformOptionsTimeoutLens,
    GetTransformStatsOptions (..),
    defaultGetTransformStatsOptions,
    getTransformStatsOptionsParams,
    getTransformStatsOptionsFromLens,
    getTransformStatsOptionsSizeLens,
    getTransformStatsOptionsAllowNoMatchLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Data.Vector qualified as V
import Database.Bloodhound.Internal.Utils.Imports (Lens', Parser, lens, showText)
import Database.Bloodhound.Internal.Versions.Common.Types.Indices
  ( IndexPattern (..),
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( FieldName (..),
    IndexName (..),
  )

-- | Identifies a transform in the @\/_transform\/{transform_id}@ URL path.
-- Wraps 'Text' so it round-trips through JSON as a bare string but is
-- distinct at the Haskell type level from Enrich\/SLM policy ids.
newtype TransformId = TransformId {unTransformId :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | The running state of a transform task as reported by
-- @GET /_transform\/_stats@. Documented values: @stopped@, @started@,
-- @indexing@, @failed@, @idle@; the custom branch absorbs anything newer.
data TransformState
  = TransformStateStopped
  | TransformStateStarted
  | TransformStateIndexing
  | TransformStateFailed
  | TransformStateIdle
  | TransformStateCustom Text
  deriving stock (Eq, Show)

-- | The wire spelling of each 'TransformState'.
transformStateText :: TransformState -> Text
transformStateText = \case
  TransformStateStopped -> "stopped"
  TransformStateStarted -> "started"
  TransformStateIndexing -> "indexing"
  TransformStateFailed -> "failed"
  TransformStateIdle -> "idle"
  TransformStateCustom t -> t

instance ToJSON TransformState where
  toJSON = toJSON . transformStateText

instance FromJSON TransformState where
  parseJSON = withText "TransformState" $ \t -> pure $
    case t of
      "stopped" -> TransformStateStopped
      "started" -> TransformStateStarted
      "indexing" -> TransformStateIndexing
      "failed" -> TransformStateFailed
      "idle" -> TransformStateIdle
      other -> TransformStateCustom other

-- | The health indicator of a transform as reported by stats. Documented
-- values: @green@, @yellow@, @red@; the custom branch absorbs anything
-- newer.
data TransformHealth
  = TransformHealthGreen
  | TransformHealthYellow
  | TransformHealthRed
  | TransformHealthCustom Text
  deriving stock (Eq, Show)

transformHealthText :: TransformHealth -> Text
transformHealthText = \case
  TransformHealthGreen -> "green"
  TransformHealthYellow -> "yellow"
  TransformHealthRed -> "red"
  TransformHealthCustom t -> t

instance ToJSON TransformHealth where
  toJSON = toJSON . transformHealthText

instance FromJSON TransformHealth where
  parseJSON = withText "TransformHealth" $ \t -> pure $
    case t of
      "green" -> TransformHealthGreen
      "yellow" -> TransformHealthYellow
      "red" -> TransformHealthRed
      other -> TransformHealthCustom other

-- | The @source@ of a transform: one or more source indices (or wildcard
-- patterns), an optional filter @query@, and optional @runtime_mappings@.
-- Both @query@ and @runtime_mappings@ are arbitrary query\/runtime DSL
-- bodies, so they are carried as opaque 'Value's (the same approach
-- Enrich takes for its @query@). Unknown sibling fields are preserved in
-- 'tsocExtras'.
data TransformSource = TransformSource
  { -- | @index@ — one or more source indices (or wildcard patterns).
    -- Accepted on decode either as a JSON array of strings or as a single
    -- bare string; always emitted as an array on encode.
    tsocIndex :: NonEmpty IndexPattern,
    -- | @query@ — optional filter restricting which source documents are
    -- eligible. Opaque query DSL body.
    tsocQuery :: Maybe Value,
    -- | @runtime_mappings@ — optional runtime fields evaluated per query.
    -- Opaque because it is a free-form mapping object.
    tsocRuntimeMappings :: Maybe Value,
    tsocExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | A minimal source: a single 'IndexPattern', no query, no runtime
-- mappings, no extras. Intended as a starting point callers then overwrite
-- with the record lenses.
defaultTransformSource ::
  IndexPattern ->
  TransformSource
defaultTransformSource index =
  TransformSource
    { tsocIndex = index :| [],
      tsocQuery = Nothing,
      tsocRuntimeMappings = Nothing,
      tsocExtras = KM.empty
    }

sourceKnownKeys :: [Key]
sourceKnownKeys = ["index", "query", "runtime_mappings"]

instance FromJSON TransformSource where
  parseJSON = withObject "TransformSource" $ \o -> do
    index <- parseIndexList =<< o .: "index"
    query <- o .:? "query"
    runtime <- o .:? "runtime_mappings"
    let extras =
          KM.fromList . filter ((`notElem` sourceKnownKeys) . fst) $ KM.toList o
    pure
      TransformSource
        { tsocIndex = index,
          tsocQuery = query,
          tsocRuntimeMappings = runtime,
          tsocExtras = extras
        }
    where
      -- ES accepts @index@ as either a JSON array or a single string; a
      -- single string is normalised to a one-element 'NonEmpty' list.
      parseIndexList :: Value -> Parser (NonEmpty IndexPattern)
      parseIndexList (Array xs)
        | V.null xs = fail "transform source 'index' array must be non-empty"
        | otherwise = toNonEmptyM (V.toList xs)
      parseIndexList v@(String _) = (:| []) <$> parseJSON v
      parseIndexList _ = fail "transform source 'index' must be a string or array of strings"

      toNonEmptyM :: (FromJSON a) => [Value] -> Parser (NonEmpty a)
      toNonEmptyM [] = fail "transform source 'index': unexpected empty array"
      toNonEmptyM (h : rest) = (:|) <$> parseJSON h <*> traverse parseJSON rest

instance ToJSON TransformSource where
  toJSON TransformSource {..} =
    object $
      catMaybes
        [ Just ("index" .= NE.toList tsocIndex),
          ("query" .=) <$> tsocQuery,
          ("runtime_mappings" .=) <$> tsocRuntimeMappings
        ]
        <> [toPair kv | kv <- KM.toList tsocExtras]
    where
      toPair (k, v) = k .= v

-- | The @dest@ination of a transform: the target 'IndexName' plus an
-- optional ingest @pipeline@ name. Unknown sibling fields are preserved
-- in 'tdestExtras'.
data TransformDestination = TransformDestination
  { tdestIndex :: IndexName,
    tdestPipeline :: Maybe Text,
    tdestExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

defaultTransformDestination ::
  IndexName ->
  TransformDestination
defaultTransformDestination index =
  TransformDestination
    { tdestIndex = index,
      tdestPipeline = Nothing,
      tdestExtras = KM.empty
    }

destKnownKeys :: [Key]
destKnownKeys = ["index", "pipeline"]

instance FromJSON TransformDestination where
  parseJSON = withObject "TransformDestination" $ \o -> do
    index <- o .: "index"
    pipeline <- o .:? "pipeline"
    let extras =
          KM.fromList . filter ((`notElem` destKnownKeys) . fst) $ KM.toList o
    pure
      TransformDestination
        { tdestIndex = index,
          tdestPipeline = pipeline,
          tdestExtras = extras
        }

instance ToJSON TransformDestination where
  toJSON TransformDestination {..} =
    object $
      catMaybes
        [ Just ("index" .= tdestIndex),
          ("pipeline" .=) <$> tdestPipeline
        ]
        <> [toPair kv | kv <- KM.toList tdestExtras]
    where
      toPair (k, v) = k .= v

-- | The @latest@ config: selects the most-recent document per
-- @unique_key@ window, ordered by @sort@. Both are stable category-specific
-- fields so they are typed; the @unique_key@ array tolerates a bare-string
-- on decode (normalised to a singleton 'NonEmpty'). Unknown sibling fields
-- are preserved in 'tlExtras'.
data TransformLatest = TransformLatest
  { tlUniqueKey :: NonEmpty FieldName,
    tlSort :: FieldName,
    tlExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

defaultTransformLatest ::
  NonEmpty FieldName ->
  FieldName ->
  TransformLatest
defaultTransformLatest uniqueKey sort =
  TransformLatest
    { tlUniqueKey = uniqueKey,
      tlSort = sort,
      tlExtras = KM.empty
    }

latestKnownKeys :: [Key]
latestKnownKeys = ["unique_key", "sort"]

instance FromJSON TransformLatest where
  parseJSON = withObject "TransformLatest" $ \o -> do
    uniqueKey <- parseUniqueKey =<< o .: "unique_key"
    sort <- o .: "sort"
    let extras =
          KM.fromList . filter ((`notElem` latestKnownKeys) . fst) $ KM.toList o
    pure
      TransformLatest
        { tlUniqueKey = uniqueKey,
          tlSort = sort,
          tlExtras = extras
        }
    where
      parseUniqueKey :: Value -> Parser (NonEmpty FieldName)
      parseUniqueKey (Array xs)
        | V.null xs = fail "transform latest 'unique_key' array must be non-empty"
        | otherwise = toNonEmptyM (V.toList xs)
      parseUniqueKey v@(String _) = (:| []) <$> parseJSON v
      parseUniqueKey _ = fail "transform latest 'unique_key' must be a string or array of strings"

      toNonEmptyM :: (FromJSON a) => [Value] -> Parser (NonEmpty a)
      toNonEmptyM [] = fail "transform latest 'unique_key': unexpected empty array"
      toNonEmptyM (h : rest) = (:|) <$> parseJSON h <*> traverse parseJSON rest

instance ToJSON TransformLatest where
  toJSON TransformLatest {..} =
    object $
      [ "unique_key" .= NE.toList tlUniqueKey,
        "sort" .= tlSort
      ]
        <> [toPair kv | kv <- KM.toList tlExtras]
    where
      toPair (k, v) = k .= v

-- | The @sync@ config of a continuous transform. Carries a 'TransformSyncTime'
-- under the @time@ key plus an extras catch-all.
data TransformSync = TransformSync
  { tsyTime :: Maybe TransformSyncTime,
    tsyExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

defaultTransformSync :: TransformSync
defaultTransformSync =
  TransformSync
    { tsyTime = Nothing,
      tsyExtras = KM.empty
    }

syncKnownKeys :: [Key]
syncKnownKeys = ["time"]

instance FromJSON TransformSync where
  parseJSON = withObject "TransformSync" $ \o -> do
    time <- o .:? "time"
    let extras =
          KM.fromList . filter ((`notElem` syncKnownKeys) . fst) $ KM.toList o
    pure
      TransformSync
        { tsyTime = time,
          tsyExtras = extras
        }

instance ToJSON TransformSync where
  toJSON TransformSync {..} =
    object $
      catMaybes
        [ ("time" .=) <$> tsyTime
        ]
        <> [toPair kv | kv <- KM.toList tsyExtras]
    where
      toPair (k, v) = k .= v

-- | The @time@ sub-object of 'TransformSync': the @field@ used to
-- determine new documents, an optional @delay@, and an optional
-- @schedule@ (cron-style, opaque 'Value' because the shape is large and
-- version-dependent). Unknown sibling fields are preserved in 'tstExtras'.
data TransformSyncTime = TransformSyncTime
  { tstField :: FieldName,
    tstDelay :: Maybe Text,
    tstSchedule :: Maybe Value,
    tstExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

defaultTransformSyncTime ::
  FieldName ->
  TransformSyncTime
defaultTransformSyncTime field =
  TransformSyncTime
    { tstField = field,
      tstDelay = Nothing,
      tstSchedule = Nothing,
      tstExtras = KM.empty
    }

syncTimeKnownKeys :: [Key]
syncTimeKnownKeys = ["field", "delay", "schedule"]

instance FromJSON TransformSyncTime where
  parseJSON = withObject "TransformSyncTime" $ \o -> do
    field <- o .: "field"
    delay <- o .:? "delay"
    schedule <- o .:? "schedule"
    let extras =
          KM.fromList . filter ((`notElem` syncTimeKnownKeys) . fst) $ KM.toList o
    pure
      TransformSyncTime
        { tstField = field,
          tstDelay = delay,
          tstSchedule = schedule,
          tstExtras = extras
        }

instance ToJSON TransformSyncTime where
  toJSON TransformSyncTime {..} =
    object $
      catMaybes
        [ Just ("field" .= tstField),
          ("delay" .=) <$> tstDelay,
          ("schedule" .=) <$> tstSchedule
        ]
        <> [toPair kv | kv <- KM.toList tstExtras]
    where
      toPair (k, v) = k .= v

-- | The @settings@ sub-object of a 'TransformConfig'. Only the stable,
-- documented scalars are typed; everything else rides in 'tsExtras'.
data TransformSettings = TransformSettings
  { tsMaxPageSearchSize :: Maybe Int,
    tsDocsPerSecond :: Maybe Int,
    tsAlignCheckpoints :: Maybe Bool,
    tsDatesAsEpochMillis :: Maybe Bool,
    tsExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

defaultTransformSettings :: TransformSettings
defaultTransformSettings =
  TransformSettings
    { tsMaxPageSearchSize = Nothing,
      tsDocsPerSecond = Nothing,
      tsAlignCheckpoints = Nothing,
      tsDatesAsEpochMillis = Nothing,
      tsExtras = KM.empty
    }

settingsKnownKeys :: [Key]
settingsKnownKeys =
  ["max_page_search_size", "docs_per_second", "align_checkpoints", "dates_as_epoch_millis"]

instance FromJSON TransformSettings where
  parseJSON = withObject "TransformSettings" $ \o -> do
    maxPageSearchSize <- o .:? "max_page_search_size"
    docsPerSecond <- o .:? "docs_per_second"
    alignCheckpoints <- o .:? "align_checkpoints"
    datesAsEpochMillis <- o .:? "dates_as_epoch_millis"
    let extras =
          KM.fromList . filter ((`notElem` settingsKnownKeys) . fst) $ KM.toList o
    pure
      TransformSettings
        { tsMaxPageSearchSize = maxPageSearchSize,
          tsDocsPerSecond = docsPerSecond,
          tsAlignCheckpoints = alignCheckpoints,
          tsDatesAsEpochMillis = datesAsEpochMillis,
          tsExtras = extras
        }

instance ToJSON TransformSettings where
  toJSON TransformSettings {..} =
    object $
      catMaybes
        [ ("max_page_search_size" .=) <$> tsMaxPageSearchSize,
          ("docs_per_second" .=) <$> tsDocsPerSecond,
          ("align_checkpoints" .=) <$> tsAlignCheckpoints,
          ("dates_as_epoch_millis" .=) <$> tsDatesAsEpochMillis
        ]
        <> [toPair kv | kv <- KM.toList tsExtras]
    where
      toPair (k, v) = k .= v

-- | The transform configuration — the PUT body for
-- @PUT /_transform/{transform_id}@, the POST body for
-- @POST /_transform/_preview@, and the per-entry value in the GET
-- @transforms@ array. The @source@ and @dest@ are required (the
-- definitional core of a transform). Exactly one of @pivot@ or @latest@
-- is present: the @pivot@ body is an opaque 'Value' (the
-- group_by\/aggregations DSL is large and already typed elsewhere — the
-- same rationale Enrich uses for @query@ and Watcher for the watch body),
-- while the smaller @latest@ config is fully typed ('TransformLatest').
-- The GET-only fields (@id@, @version@, @create_time@) are 'Maybe' and
-- omitted on encode when absent, so the same type serves both PUT and GET.
-- @create_time@ is carried as an opaque 'Value' because ES 7.x emits it
-- as epoch-millis while 8.x\/9.x emit an ISO-8601 string. Unknown sibling
-- fields are preserved in 'tcExtras'.
data TransformConfig = TransformConfig
  { tcSource :: TransformSource,
    tcDest :: TransformDestination,
    -- | @pivot@ — the aggregation\/group_by body. Opaque 'Value'; at most
    -- one of 'tcPivot' \/ 'tcLatest'.
    tcPivot :: Maybe Value,
    -- | @latest@ — the latest-selection config. Typed; at most one of
    -- 'tcPivot' \/ 'tcLatest'.
    tcLatest :: Maybe TransformLatest,
    tcDescription :: Maybe Text,
    -- | @frequency@ — the execution interval (e.g. @"1m"@).
    tcFrequency :: Maybe Text,
    tcSync :: Maybe TransformSync,
    tcSettings :: Maybe TransformSettings,
    -- | @id@ — GET-only; absent from the PUT body (the id rides in the
    -- URL path).
    tcId :: Maybe TransformId,
    -- | @version@ — GET-only server-reported version.
    tcVersion :: Maybe Text,
    -- | @create_time@ — GET-only. Epoch-millis (ES 7.x) or ISO-8601 (ES
    -- 8.x\/9.x); carried as 'Value' to tolerate both.
    tcCreateTime :: Maybe Value,
    tcExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | A minimal config: the supplied source and destination, no pivot\/latest,
-- no description\/frequency\/sync\/settings, no GET-only fields. Intended as
-- a starting point callers then overwrite with the record lenses; callers
-- must set exactly one of 'tcPivot' or 'tcLatest' before sending the PUT.
defaultTransformConfig ::
  TransformSource ->
  TransformDestination ->
  TransformConfig
defaultTransformConfig source dest =
  TransformConfig
    { tcSource = source,
      tcDest = dest,
      tcPivot = Nothing,
      tcLatest = Nothing,
      tcDescription = Nothing,
      tcFrequency = Nothing,
      tcSync = Nothing,
      tcSettings = Nothing,
      tcId = Nothing,
      tcVersion = Nothing,
      tcCreateTime = Nothing,
      tcExtras = KM.empty
    }

configKnownKeys :: [Key]
configKnownKeys =
  [ "source",
    "dest",
    "pivot",
    "latest",
    "description",
    "frequency",
    "sync",
    "settings",
    "id",
    "version",
    "create_time"
  ]

instance FromJSON TransformConfig where
  parseJSON = withObject "TransformConfig" $ \o -> do
    source <- o .: "source"
    dest <- o .: "dest"
    pivot <- o .:? "pivot"
    latest <- o .:? "latest"
    description <- o .:? "description"
    frequency <- o .:? "frequency"
    sync <- o .:? "sync"
    settings <- o .:? "settings"
    identity <- o .:? "id"
    version <- o .:? "version"
    createTime <- o .:? "create_time"
    let extras =
          KM.fromList . filter ((`notElem` configKnownKeys) . fst) $ KM.toList o
    pure
      TransformConfig
        { tcSource = source,
          tcDest = dest,
          tcPivot = pivot,
          tcLatest = latest,
          tcDescription = description,
          tcFrequency = frequency,
          tcSync = sync,
          tcSettings = settings,
          tcId = identity,
          tcVersion = version,
          tcCreateTime = createTime,
          tcExtras = extras
        }

instance ToJSON TransformConfig where
  -- 'object' (not 'omitNulls') so the @tcExtras@ catch-all survives a
  -- round-trip even when it carries a @null@ or empty-array value — the
  -- documented forward-compat guarantee. The known fields are pre-filtered
  -- by 'catMaybes' (stripping 'Nothing's), so they never contribute a
  -- 'Null' here, and the extras have already had the known keys stripped
  -- on decode.
  toJSON TransformConfig {..} =
    object $
      catMaybes
        [ Just ("source" .= tcSource),
          Just ("dest" .= tcDest),
          ("pivot" .=) <$> tcPivot,
          ("latest" .=) <$> tcLatest,
          ("description" .=) <$> tcDescription,
          ("frequency" .=) <$> tcFrequency,
          ("sync" .=) <$> tcSync,
          ("settings" .=) <$> tcSettings,
          ("id" .=) <$> tcId,
          ("version" .=) <$> tcVersion,
          ("create_time" .=) <$> tcCreateTime
        ]
        <> [toPair kv | kv <- KM.toList tcExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @PUT /_transform/{transform_id}@: the id of the
-- created transform and an @acknowledged@ flag. Unknown sibling fields
-- are preserved in 'ptrExtras'.
data PutTransformResponse = PutTransformResponse
  { ptrId :: Maybe TransformId,
    ptrAcknowledged :: Maybe Bool,
    ptrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

putTransformResponseKnownKeys :: [Key]
putTransformResponseKnownKeys = ["id", "acknowledged"]

instance FromJSON PutTransformResponse where
  parseJSON = withObject "PutTransformResponse" $ \o -> do
    identity <- o .:? "id"
    acknowledged <- o .:? "acknowledged"
    let extras =
          KM.fromList . filter ((`notElem` putTransformResponseKnownKeys) . fst) $ KM.toList o
    pure
      PutTransformResponse
        { ptrId = identity,
          ptrAcknowledged = acknowledged,
          ptrExtras = extras
        }

instance ToJSON PutTransformResponse where
  toJSON PutTransformResponse {..} =
    object $
      catMaybes
        [ ("id" .=) <$> ptrId,
          ("acknowledged" .=) <$> ptrAcknowledged
        ]
        <> [toPair kv | kv <- KM.toList ptrExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @GET /_transform[/{transform_id}]@: a @count@ and the
-- @transforms@ array of 'TransformConfig' entries. Unknown sibling fields
-- are preserved in 'trExtras'.
data TransformsResponse = TransformsResponse
  { trCount :: Maybe Int,
    trTransforms :: [TransformConfig],
    trExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

transformsResponseKnownKeys :: [Key]
transformsResponseKnownKeys = ["count", "transforms"]

instance FromJSON TransformsResponse where
  parseJSON = withObject "TransformsResponse" $ \o -> do
    count <- o .:? "count"
    transforms <- fromMaybe [] <$> (o .:? "transforms")
    let extras =
          KM.fromList . filter ((`notElem` transformsResponseKnownKeys) . fst) $ KM.toList o
    pure
      TransformsResponse
        { trCount = count,
          trTransforms = transforms,
          trExtras = extras
        }

instance ToJSON TransformsResponse where
  toJSON TransformsResponse {..} =
    object $
      catMaybes
        [ ("count" .=) <$> trCount,
          Just ("transforms" .= trTransforms)
        ]
        <> [toPair kv | kv <- KM.toList trExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @DELETE /_transform/{transform_id}@: an
-- @acknowledged@ flag plus, on ES 8+, the @deleted_tasks_count@. Unknown
-- sibling fields are preserved in 'dtrExtras'.
data DeleteTransformResponse = DeleteTransformResponse
  { dtrAcknowledged :: Maybe Bool,
    dtrDeletedTasksCount :: Maybe Int,
    dtrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

deleteTransformResponseKnownKeys :: [Key]
deleteTransformResponseKnownKeys = ["acknowledged", "deleted_tasks_count"]

instance FromJSON DeleteTransformResponse where
  parseJSON = withObject "DeleteTransformResponse" $ \o -> do
    acknowledged <- o .:? "acknowledged"
    deletedTasksCount <- o .:? "deleted_tasks_count"
    let extras =
          KM.fromList . filter ((`notElem` deleteTransformResponseKnownKeys) . fst) $ KM.toList o
    pure
      DeleteTransformResponse
        { dtrAcknowledged = acknowledged,
          dtrDeletedTasksCount = deletedTasksCount,
          dtrExtras = extras
        }

instance ToJSON DeleteTransformResponse where
  toJSON DeleteTransformResponse {..} =
    object $
      catMaybes
        [ ("acknowledged" .=) <$> dtrAcknowledged,
          ("deleted_tasks_count" .=) <$> dtrDeletedTasksCount
        ]
        <> [toPair kv | kv <- KM.toList dtrExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @POST /_transform/{transform_id}/_stop@: an
-- @acknowledged@ flag plus, on ES 8+, a @stopped@ flag. Unknown sibling
-- fields are preserved in 'stopTExtras'.
data StopTransformResponse = StopTransformResponse
  { stopTAcknowledged :: Maybe Bool,
    stopTStopped :: Maybe Bool,
    stopTExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

stopTransformResponseKnownKeys :: [Key]
stopTransformResponseKnownKeys = ["acknowledged", "stopped"]

instance FromJSON StopTransformResponse where
  parseJSON = withObject "StopTransformResponse" $ \o -> do
    acknowledged <- o .:? "acknowledged"
    stopped <- o .:? "stopped"
    let extras =
          KM.fromList . filter ((`notElem` stopTransformResponseKnownKeys) . fst) $ KM.toList o
    pure
      StopTransformResponse
        { stopTAcknowledged = acknowledged,
          stopTStopped = stopped,
          stopTExtras = extras
        }

instance ToJSON StopTransformResponse where
  toJSON StopTransformResponse {..} =
    object $
      catMaybes
        [ ("acknowledged" .=) <$> stopTAcknowledged,
          ("stopped" .=) <$> stopTStopped
        ]
        <> [toPair kv | kv <- KM.toList stopTExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @POST /_transform/_preview@: a @preview@ array of
-- sample destination documents and an optional @generated_dest_index@
-- mapping object. Both are carried as opaque 'Value's because their shape
-- is caller-defined (the preview documents mirror the destination
-- mapping). Unknown sibling fields are preserved in 'prtvExtras'.
data PreviewTransformResponse = PreviewTransformResponse
  { prtvPreview :: Maybe [Value],
    prtvGeneratedDestIndex :: Maybe Value,
    prtvExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

previewTransformResponseKnownKeys :: [Key]
previewTransformResponseKnownKeys = ["preview", "generated_dest_index"]

instance FromJSON PreviewTransformResponse where
  parseJSON = withObject "PreviewTransformResponse" $ \o -> do
    preview <- o .:? "preview"
    generatedDestIndex <- o .:? "generated_dest_index"
    let extras =
          KM.fromList . filter ((`notElem` previewTransformResponseKnownKeys) . fst) $ KM.toList o
    pure
      PreviewTransformResponse
        { prtvPreview = preview,
          prtvGeneratedDestIndex = generatedDestIndex,
          prtvExtras = extras
        }

instance ToJSON PreviewTransformResponse where
  toJSON PreviewTransformResponse {..} =
    object $
      catMaybes
        [ ("preview" .=) <$> prtvPreview,
          ("generated_dest_index" .=) <$> prtvGeneratedDestIndex
        ]
        <> [toPair kv | kv <- KM.toList prtvExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @GET /_transform/_stats[/{transform_id}]@: a @count@
-- and the @transforms@ array of per-transform 'TransformStats'. Unknown
-- sibling fields are preserved in 'tstrExtras'.
data TransformStatsResponse = TransformStatsResponse
  { tstrCount :: Maybe Int,
    tstrStats :: [TransformStats],
    tstrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

transformStatsResponseKnownKeys :: [Key]
transformStatsResponseKnownKeys = ["count", "transforms"]

instance FromJSON TransformStatsResponse where
  parseJSON = withObject "TransformStatsResponse" $ \o -> do
    count <- o .:? "count"
    stats <- fromMaybe [] <$> (o .:? "transforms")
    let extras =
          KM.fromList . filter ((`notElem` transformStatsResponseKnownKeys) . fst) $ KM.toList o
    pure
      TransformStatsResponse
        { tstrCount = count,
          tstrStats = stats,
          tstrExtras = extras
        }

instance ToJSON TransformStatsResponse where
  toJSON TransformStatsResponse {..} =
    object $
      catMaybes
        [ ("count" .=) <$> tstrCount,
          Just ("transforms" .= tstrStats)
        ]
        <> [toPair kv | kv <- KM.toList tstrExtras]
    where
      toPair (k, v) = k .= v

-- | One entry of the @GET /_transform/_stats@ @transforms@ array. The
-- stable scalar counters are typed; the nested @checkpointing@ object is
-- carried as an opaque 'Value' because its shape (checkpoint progress,
-- changes_last_detected_at, etc.) is large and version-dependent. Unknown
-- sibling fields are preserved in 'tstatExtras'.
data TransformStats = TransformStats
  { tstatId :: Maybe TransformId,
    tstatState :: Maybe TransformState,
    tstatHealth :: Maybe TransformHealth,
    tstatCheckpointing :: Maybe Value,
    tstatDocumentsIndexed :: Maybe Integer,
    tstatDocumentsProcessed :: Maybe Integer,
    tstatDocumentsDeleted :: Maybe Integer,
    tstatDocumentsFailed :: Maybe Integer,
    tstatExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

transformStatsKnownKeys :: [Key]
transformStatsKnownKeys =
  [ "id",
    "state",
    "health",
    "checkpointing",
    "documents_indexed",
    "documents_processed",
    "documents_deleted",
    "documents_failed"
  ]

instance FromJSON TransformStats where
  parseJSON = withObject "TransformStats" $ \o -> do
    identity <- o .:? "id"
    state <- o .:? "state"
    health <- o .:? "health"
    checkpointing <- o .:? "checkpointing"
    documentsIndexed <- o .:? "documents_indexed"
    documentsProcessed <- o .:? "documents_processed"
    documentsDeleted <- o .:? "documents_deleted"
    documentsFailed <- o .:? "documents_failed"
    let extras =
          KM.fromList . filter ((`notElem` transformStatsKnownKeys) . fst) $ KM.toList o
    pure
      TransformStats
        { tstatId = identity,
          tstatState = state,
          tstatHealth = health,
          tstatCheckpointing = checkpointing,
          tstatDocumentsIndexed = documentsIndexed,
          tstatDocumentsProcessed = documentsProcessed,
          tstatDocumentsDeleted = documentsDeleted,
          tstatDocumentsFailed = documentsFailed,
          tstatExtras = extras
        }

instance ToJSON TransformStats where
  toJSON TransformStats {..} =
    object $
      catMaybes
        [ ("id" .=) <$> tstatId,
          ("state" .=) <$> tstatState,
          ("health" .=) <$> tstatHealth,
          ("checkpointing" .=) <$> tstatCheckpointing,
          ("documents_indexed" .=) <$> tstatDocumentsIndexed,
          ("documents_processed" .=) <$> tstatDocumentsProcessed,
          ("documents_deleted" .=) <$> tstatDocumentsDeleted,
          ("documents_failed" .=) <$> tstatDocumentsFailed
        ]
        <> [toPair kv | kv <- KM.toList tstatExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @GET /_transform/{transform_id}/_explain@: a
-- @transforms@ array of 'TransformExplainEntry'. The explain payload is
-- highly version-dependent (the per-transform @state@ object reshuffled
-- across ES7\/8\/9), so each entry carries only the stable @id@ plus an
-- extras catch-all. Unknown top-level fields are preserved in 'texrExtras'.
data TransformExplainResponse = TransformExplainResponse
  { texrTransforms :: [TransformExplainEntry],
    texrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

transformExplainResponseKnownKeys :: [Key]
transformExplainResponseKnownKeys = ["transforms"]

instance FromJSON TransformExplainResponse where
  parseJSON = withObject "TransformExplainResponse" $ \o -> do
    transforms <- fromMaybe [] <$> (o .:? "transforms")
    let extras =
          KM.fromList . filter ((`notElem` transformExplainResponseKnownKeys) . fst) $ KM.toList o
    pure
      TransformExplainResponse
        { texrTransforms = transforms,
          texrExtras = extras
        }

instance ToJSON TransformExplainResponse where
  toJSON TransformExplainResponse {..} =
    object $
      [ "transforms" .= texrTransforms
      ]
        <> [toPair kv | kv <- KM.toList texrExtras]
    where
      toPair (k, v) = k .= v

-- | One entry of the @GET /_transform/{id}/_explain@ @transforms@ array.
-- Carries the transform @id@ plus an extras catch-all for the
-- version-dependent @state@\/@checkpointing@\/@reasons@ sub-objects.
data TransformExplainEntry = TransformExplainEntry
  { teeId :: Maybe TransformId,
    teeExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

transformExplainEntryKnownKeys :: [Key]
transformExplainEntryKnownKeys = ["id"]

instance FromJSON TransformExplainEntry where
  parseJSON = withObject "TransformExplainEntry" $ \o -> do
    identity <- o .:? "id"
    let extras =
          KM.fromList . filter ((`notElem` transformExplainEntryKnownKeys) . fst) $ KM.toList o
    pure
      TransformExplainEntry
        { teeId = identity,
          teeExtras = extras
        }

instance ToJSON TransformExplainEntry where
  toJSON TransformExplainEntry {..} =
    object $
      catMaybes
        [ ("id" .=) <$> teeId
        ]
        <> [toPair kv | kv <- KM.toList teeExtras]
    where
      toPair (k, v) = k .= v

-- | URI parameters accepted by @PUT /_transform/{transform_id}@. The
-- @defer_validation@ flag skips source\/dest validation; @timeout@ bounds
-- the validation waits.
data PutTransformOptions = PutTransformOptions
  { ptoDeferValidation :: Maybe Bool,
    ptoTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultPutTransformOptions :: PutTransformOptions
defaultPutTransformOptions =
  PutTransformOptions
    { ptoDeferValidation = Nothing,
      ptoTimeout = Nothing
    }

putTransformOptionsParams :: PutTransformOptions -> [(Text, Maybe Text)]
putTransformOptionsParams PutTransformOptions {..} =
  catMaybes
    [ ("defer_validation",) . Just . boolText <$> ptoDeferValidation,
      ("timeout",) . Just <$> ptoTimeout
    ]

-- | URI parameters accepted by @POST /_transform/{transform_id}/_update@.
data UpdateTransformOptions = UpdateTransformOptions
  { utoDeferValidation :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultUpdateTransformOptions :: UpdateTransformOptions
defaultUpdateTransformOptions =
  UpdateTransformOptions
    { utoDeferValidation = Nothing
    }

updateTransformOptionsParams :: UpdateTransformOptions -> [(Text, Maybe Text)]
updateTransformOptionsParams UpdateTransformOptions {..} =
  catMaybes
    [ ("defer_validation",) . Just . boolText <$> utoDeferValidation
    ]

-- | URI parameters accepted by @GET /_transform[/{transform_id}]@.
data GetTransformsOptions = GetTransformsOptions
  { gtoFrom :: Maybe Int,
    gtoSize :: Maybe Int,
    gtoAllowNoMatch :: Maybe Bool,
    gtoExcludeGenerated :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultGetTransformsOptions :: GetTransformsOptions
defaultGetTransformsOptions =
  GetTransformsOptions
    { gtoFrom = Nothing,
      gtoSize = Nothing,
      gtoAllowNoMatch = Nothing,
      gtoExcludeGenerated = Nothing
    }

getTransformsOptionsParams :: GetTransformsOptions -> [(Text, Maybe Text)]
getTransformsOptionsParams GetTransformsOptions {..} =
  catMaybes
    [ ("from",) . Just . showText <$> gtoFrom,
      ("size",) . Just . showText <$> gtoSize,
      ("allow_no_match",) . Just . boolText <$> gtoAllowNoMatch,
      ("exclude_generated",) . Just . boolText <$> gtoExcludeGenerated
    ]

-- | URI parameters accepted by @DELETE /_transform/{transform_id}@. The
-- @force@ flag deletes a transform regardless of its state; the ES 8+
-- @delete_dest_index@ flag also removes the destination index.
data DeleteTransformOptions = DeleteTransformOptions
  { dtoForce :: Maybe Bool,
    dtoDeleteDestIndex :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultDeleteTransformOptions :: DeleteTransformOptions
defaultDeleteTransformOptions =
  DeleteTransformOptions
    { dtoForce = Nothing,
      dtoDeleteDestIndex = Nothing
    }

deleteTransformOptionsParams :: DeleteTransformOptions -> [(Text, Maybe Text)]
deleteTransformOptionsParams DeleteTransformOptions {..} =
  catMaybes
    [ ("force",) . Just . boolText <$> dtoForce,
      ("delete_dest_index",) . Just . boolText <$> dtoDeleteDestIndex
    ]

-- | URI parameters accepted by @POST /_transform/{transform_id}/_start@.
data StartTransformOptions = StartTransformOptions
  { stoDeferValidation :: Maybe Bool,
    stoTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultStartTransformOptions :: StartTransformOptions
defaultStartTransformOptions =
  StartTransformOptions
    { stoDeferValidation = Nothing,
      stoTimeout = Nothing
    }

startTransformOptionsParams :: StartTransformOptions -> [(Text, Maybe Text)]
startTransformOptionsParams StartTransformOptions {..} =
  catMaybes
    [ ("defer_validation",) . Just . boolText <$> stoDeferValidation,
      ("timeout",) . Just <$> stoTimeout
    ]

-- | URI parameters accepted by @POST /_transform/{transform_id}/_stop@.
-- The @wait_for_checkpoint@ flag blocks until the active checkpoint
-- finishes; @wait_for_completion@ bounds that wait with a timeout.
data StopTransformOptions = StopTransformOptions
  { sopoWaitForCheckpoint :: Maybe Bool,
    sopoWaitForCompletion :: Maybe Text,
    sopoTimeout :: Maybe Text,
    sopoAllowNoMatch :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultStopTransformOptions :: StopTransformOptions
defaultStopTransformOptions =
  StopTransformOptions
    { sopoWaitForCheckpoint = Nothing,
      sopoWaitForCompletion = Nothing,
      sopoTimeout = Nothing,
      sopoAllowNoMatch = Nothing
    }

stopTransformOptionsParams :: StopTransformOptions -> [(Text, Maybe Text)]
stopTransformOptionsParams StopTransformOptions {..} =
  catMaybes
    [ ("wait_for_checkpoint",) . Just . boolText <$> sopoWaitForCheckpoint,
      ("wait_for_completion",) . Just <$> sopoWaitForCompletion,
      ("timeout",) . Just <$> sopoTimeout,
      ("allow_no_match",) . Just . boolText <$> sopoAllowNoMatch
    ]

-- | URI parameters accepted by @POST /_transform/_preview@.
data PreviewTransformOptions = PreviewTransformOptions
  { protoTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultPreviewTransformOptions :: PreviewTransformOptions
defaultPreviewTransformOptions =
  PreviewTransformOptions
    { protoTimeout = Nothing
    }

previewTransformOptionsParams :: PreviewTransformOptions -> [(Text, Maybe Text)]
previewTransformOptionsParams PreviewTransformOptions {..} =
  catMaybes
    [ ("timeout",) . Just <$> protoTimeout
    ]

-- | URI parameters accepted by @GET /_transform/_stats[/{transform_id}]@.
data GetTransformStatsOptions = GetTransformStatsOptions
  { gtsoFrom :: Maybe Int,
    gtsoSize :: Maybe Int,
    gtsoAllowNoMatch :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultGetTransformStatsOptions :: GetTransformStatsOptions
defaultGetTransformStatsOptions =
  GetTransformStatsOptions
    { gtsoFrom = Nothing,
      gtsoSize = Nothing,
      gtsoAllowNoMatch = Nothing
    }

getTransformStatsOptionsParams :: GetTransformStatsOptions -> [(Text, Maybe Text)]
getTransformStatsOptionsParams GetTransformStatsOptions {..} =
  catMaybes
    [ ("from",) . Just . showText <$> gtsoFrom,
      ("size",) . Just . showText <$> gtsoSize,
      ("allow_no_match",) . Just . boolText <$> gtsoAllowNoMatch
    ]

-- | Render a 'Bool' as the @true@\/@false@ string ES expects in query
-- parameters.
boolText :: Bool -> Text
boolText True = "true"
boolText False = "false"

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

transformSourceIndexLens ::
  Lens' TransformSource (NonEmpty IndexPattern)
transformSourceIndexLens =
  lens tsocIndex (\x y -> x {tsocIndex = y})

transformSourceQueryLens ::
  Lens' TransformSource (Maybe Value)
transformSourceQueryLens =
  lens tsocQuery (\x y -> x {tsocQuery = y})

transformSourceRuntimeMappingsLens ::
  Lens' TransformSource (Maybe Value)
transformSourceRuntimeMappingsLens =
  lens tsocRuntimeMappings (\x y -> x {tsocRuntimeMappings = y})

transformSourceExtrasLens ::
  Lens' TransformSource (KeyMap Value)
transformSourceExtrasLens =
  lens tsocExtras (\x y -> x {tsocExtras = y})

transformDestinationIndexLens ::
  Lens' TransformDestination IndexName
transformDestinationIndexLens =
  lens tdestIndex (\x y -> x {tdestIndex = y})

transformDestinationPipelineLens ::
  Lens' TransformDestination (Maybe Text)
transformDestinationPipelineLens =
  lens tdestPipeline (\x y -> x {tdestPipeline = y})

transformDestinationExtrasLens ::
  Lens' TransformDestination (KeyMap Value)
transformDestinationExtrasLens =
  lens tdestExtras (\x y -> x {tdestExtras = y})

transformLatestUniqueKeyLens ::
  Lens' TransformLatest (NonEmpty FieldName)
transformLatestUniqueKeyLens =
  lens tlUniqueKey (\x y -> x {tlUniqueKey = y})

transformLatestSortLens :: Lens' TransformLatest FieldName
transformLatestSortLens =
  lens tlSort (\x y -> x {tlSort = y})

transformLatestExtrasLens ::
  Lens' TransformLatest (KeyMap Value)
transformLatestExtrasLens =
  lens tlExtras (\x y -> x {tlExtras = y})

transformSyncTimeLens ::
  Lens' TransformSync (Maybe TransformSyncTime)
transformSyncTimeLens =
  lens tsyTime (\x y -> x {tsyTime = y})

transformSyncExtrasLens ::
  Lens' TransformSync (KeyMap Value)
transformSyncExtrasLens =
  lens tsyExtras (\x y -> x {tsyExtras = y})

transformSyncTimeFieldLens ::
  Lens' TransformSyncTime FieldName
transformSyncTimeFieldLens =
  lens tstField (\x y -> x {tstField = y})

transformSyncTimeDelayLens ::
  Lens' TransformSyncTime (Maybe Text)
transformSyncTimeDelayLens =
  lens tstDelay (\x y -> x {tstDelay = y})

transformSyncTimeScheduleLens ::
  Lens' TransformSyncTime (Maybe Value)
transformSyncTimeScheduleLens =
  lens tstSchedule (\x y -> x {tstSchedule = y})

transformSyncTimeExtrasLens ::
  Lens' TransformSyncTime (KeyMap Value)
transformSyncTimeExtrasLens =
  lens tstExtras (\x y -> x {tstExtras = y})

transformSettingsMaxPageSearchSizeLens ::
  Lens' TransformSettings (Maybe Int)
transformSettingsMaxPageSearchSizeLens =
  lens tsMaxPageSearchSize (\x y -> x {tsMaxPageSearchSize = y})

transformSettingsDocsPerSecondLens ::
  Lens' TransformSettings (Maybe Int)
transformSettingsDocsPerSecondLens =
  lens tsDocsPerSecond (\x y -> x {tsDocsPerSecond = y})

transformSettingsAlignCheckpointsLens ::
  Lens' TransformSettings (Maybe Bool)
transformSettingsAlignCheckpointsLens =
  lens tsAlignCheckpoints (\x y -> x {tsAlignCheckpoints = y})

transformSettingsDatesAsEpochMillisLens ::
  Lens' TransformSettings (Maybe Bool)
transformSettingsDatesAsEpochMillisLens =
  lens tsDatesAsEpochMillis (\x y -> x {tsDatesAsEpochMillis = y})

transformSettingsExtrasLens ::
  Lens' TransformSettings (KeyMap Value)
transformSettingsExtrasLens =
  lens tsExtras (\x y -> x {tsExtras = y})

transformConfigSourceLens ::
  Lens' TransformConfig TransformSource
transformConfigSourceLens =
  lens tcSource (\x y -> x {tcSource = y})

transformConfigDestLens ::
  Lens' TransformConfig TransformDestination
transformConfigDestLens =
  lens tcDest (\x y -> x {tcDest = y})

transformConfigPivotLens ::
  Lens' TransformConfig (Maybe Value)
transformConfigPivotLens =
  lens tcPivot (\x y -> x {tcPivot = y})

transformConfigLatestLens ::
  Lens' TransformConfig (Maybe TransformLatest)
transformConfigLatestLens =
  lens tcLatest (\x y -> x {tcLatest = y})

transformConfigDescriptionLens ::
  Lens' TransformConfig (Maybe Text)
transformConfigDescriptionLens =
  lens tcDescription (\x y -> x {tcDescription = y})

transformConfigFrequencyLens ::
  Lens' TransformConfig (Maybe Text)
transformConfigFrequencyLens =
  lens tcFrequency (\x y -> x {tcFrequency = y})

transformConfigSyncLens ::
  Lens' TransformConfig (Maybe TransformSync)
transformConfigSyncLens =
  lens tcSync (\x y -> x {tcSync = y})

transformConfigSettingsLens ::
  Lens' TransformConfig (Maybe TransformSettings)
transformConfigSettingsLens =
  lens tcSettings (\x y -> x {tcSettings = y})

transformConfigIdLens ::
  Lens' TransformConfig (Maybe TransformId)
transformConfigIdLens =
  lens tcId (\x y -> x {tcId = y})

transformConfigVersionLens ::
  Lens' TransformConfig (Maybe Text)
transformConfigVersionLens =
  lens tcVersion (\x y -> x {tcVersion = y})

transformConfigCreateTimeLens ::
  Lens' TransformConfig (Maybe Value)
transformConfigCreateTimeLens =
  lens tcCreateTime (\x y -> x {tcCreateTime = y})

transformConfigExtrasLens ::
  Lens' TransformConfig (KeyMap Value)
transformConfigExtrasLens =
  lens tcExtras (\x y -> x {tcExtras = y})

putTransformResponseIdLens ::
  Lens' PutTransformResponse (Maybe TransformId)
putTransformResponseIdLens =
  lens ptrId (\x y -> x {ptrId = y})

putTransformResponseAcknowledgedLens ::
  Lens' PutTransformResponse (Maybe Bool)
putTransformResponseAcknowledgedLens =
  lens ptrAcknowledged (\x y -> x {ptrAcknowledged = y})

putTransformResponseExtrasLens ::
  Lens' PutTransformResponse (KeyMap Value)
putTransformResponseExtrasLens =
  lens ptrExtras (\x y -> x {ptrExtras = y})

transformsResponseCountLens ::
  Lens' TransformsResponse (Maybe Int)
transformsResponseCountLens =
  lens trCount (\x y -> x {trCount = y})

transformsResponseTransformsLens ::
  Lens' TransformsResponse [TransformConfig]
transformsResponseTransformsLens =
  lens trTransforms (\x y -> x {trTransforms = y})

transformsResponseExtrasLens ::
  Lens' TransformsResponse (KeyMap Value)
transformsResponseExtrasLens =
  lens trExtras (\x y -> x {trExtras = y})

deleteTransformResponseAcknowledgedLens ::
  Lens' DeleteTransformResponse (Maybe Bool)
deleteTransformResponseAcknowledgedLens =
  lens dtrAcknowledged (\x y -> x {dtrAcknowledged = y})

deleteTransformResponseDeletedTasksCountLens ::
  Lens' DeleteTransformResponse (Maybe Int)
deleteTransformResponseDeletedTasksCountLens =
  lens dtrDeletedTasksCount (\x y -> x {dtrDeletedTasksCount = y})

deleteTransformResponseExtrasLens ::
  Lens' DeleteTransformResponse (KeyMap Value)
deleteTransformResponseExtrasLens =
  lens dtrExtras (\x y -> x {dtrExtras = y})

stopTransformResponseAcknowledgedLens ::
  Lens' StopTransformResponse (Maybe Bool)
stopTransformResponseAcknowledgedLens =
  lens stopTAcknowledged (\x y -> x {stopTAcknowledged = y})

stopTransformResponseStoppedLens ::
  Lens' StopTransformResponse (Maybe Bool)
stopTransformResponseStoppedLens =
  lens stopTStopped (\x y -> x {stopTStopped = y})

stopTransformResponseExtrasLens ::
  Lens' StopTransformResponse (KeyMap Value)
stopTransformResponseExtrasLens =
  lens stopTExtras (\x y -> x {stopTExtras = y})

previewTransformResponsePreviewLens ::
  Lens' PreviewTransformResponse (Maybe [Value])
previewTransformResponsePreviewLens =
  lens prtvPreview (\x y -> x {prtvPreview = y})

previewTransformResponseGeneratedDestIndexLens ::
  Lens' PreviewTransformResponse (Maybe Value)
previewTransformResponseGeneratedDestIndexLens =
  lens prtvGeneratedDestIndex (\x y -> x {prtvGeneratedDestIndex = y})

previewTransformResponseExtrasLens ::
  Lens' PreviewTransformResponse (KeyMap Value)
previewTransformResponseExtrasLens =
  lens prtvExtras (\x y -> x {prtvExtras = y})

transformStatsResponseCountLens ::
  Lens' TransformStatsResponse (Maybe Int)
transformStatsResponseCountLens =
  lens tstrCount (\x y -> x {tstrCount = y})

transformStatsResponseStatsLens ::
  Lens' TransformStatsResponse [TransformStats]
transformStatsResponseStatsLens =
  lens tstrStats (\x y -> x {tstrStats = y})

transformStatsResponseExtrasLens ::
  Lens' TransformStatsResponse (KeyMap Value)
transformStatsResponseExtrasLens =
  lens tstrExtras (\x y -> x {tstrExtras = y})

transformStatsIdLens ::
  Lens' TransformStats (Maybe TransformId)
transformStatsIdLens =
  lens tstatId (\x y -> x {tstatId = y})

transformStatsStateLens ::
  Lens' TransformStats (Maybe TransformState)
transformStatsStateLens =
  lens tstatState (\x y -> x {tstatState = y})

transformStatsHealthLens ::
  Lens' TransformStats (Maybe TransformHealth)
transformStatsHealthLens =
  lens tstatHealth (\x y -> x {tstatHealth = y})

transformStatsCheckpointingLens ::
  Lens' TransformStats (Maybe Value)
transformStatsCheckpointingLens =
  lens tstatCheckpointing (\x y -> x {tstatCheckpointing = y})

transformStatsDocumentsIndexedLens ::
  Lens' TransformStats (Maybe Integer)
transformStatsDocumentsIndexedLens =
  lens tstatDocumentsIndexed (\x y -> x {tstatDocumentsIndexed = y})

transformStatsDocumentsProcessedLens ::
  Lens' TransformStats (Maybe Integer)
transformStatsDocumentsProcessedLens =
  lens tstatDocumentsProcessed (\x y -> x {tstatDocumentsProcessed = y})

transformStatsDocumentsDeletedLens ::
  Lens' TransformStats (Maybe Integer)
transformStatsDocumentsDeletedLens =
  lens tstatDocumentsDeleted (\x y -> x {tstatDocumentsDeleted = y})

transformStatsDocumentsFailedLens ::
  Lens' TransformStats (Maybe Integer)
transformStatsDocumentsFailedLens =
  lens tstatDocumentsFailed (\x y -> x {tstatDocumentsFailed = y})

transformStatsExtrasLens ::
  Lens' TransformStats (KeyMap Value)
transformStatsExtrasLens =
  lens tstatExtras (\x y -> x {tstatExtras = y})

transformExplainResponseTransformsLens ::
  Lens' TransformExplainResponse [TransformExplainEntry]
transformExplainResponseTransformsLens =
  lens texrTransforms (\x y -> x {texrTransforms = y})

transformExplainResponseExtrasLens ::
  Lens' TransformExplainResponse (KeyMap Value)
transformExplainResponseExtrasLens =
  lens texrExtras (\x y -> x {texrExtras = y})

transformExplainEntryIdLens ::
  Lens' TransformExplainEntry (Maybe TransformId)
transformExplainEntryIdLens =
  lens teeId (\x y -> x {teeId = y})

transformExplainEntryExtrasLens ::
  Lens' TransformExplainEntry (KeyMap Value)
transformExplainEntryExtrasLens =
  lens teeExtras (\x y -> x {teeExtras = y})

putTransformOptionsDeferValidationLens ::
  Lens' PutTransformOptions (Maybe Bool)
putTransformOptionsDeferValidationLens =
  lens ptoDeferValidation (\x y -> x {ptoDeferValidation = y})

updateTransformOptionsDeferValidationLens ::
  Lens' UpdateTransformOptions (Maybe Bool)
updateTransformOptionsDeferValidationLens =
  lens utoDeferValidation (\x y -> x {utoDeferValidation = y})

getTransformsOptionsFromLens ::
  Lens' GetTransformsOptions (Maybe Int)
getTransformsOptionsFromLens =
  lens gtoFrom (\x y -> x {gtoFrom = y})

getTransformsOptionsSizeLens ::
  Lens' GetTransformsOptions (Maybe Int)
getTransformsOptionsSizeLens =
  lens gtoSize (\x y -> x {gtoSize = y})

getTransformsOptionsAllowNoMatchLens ::
  Lens' GetTransformsOptions (Maybe Bool)
getTransformsOptionsAllowNoMatchLens =
  lens gtoAllowNoMatch (\x y -> x {gtoAllowNoMatch = y})

getTransformsOptionsExcludeGeneratedLens ::
  Lens' GetTransformsOptions (Maybe Bool)
getTransformsOptionsExcludeGeneratedLens =
  lens gtoExcludeGenerated (\x y -> x {gtoExcludeGenerated = y})

deleteTransformOptionsForceLens ::
  Lens' DeleteTransformOptions (Maybe Bool)
deleteTransformOptionsForceLens =
  lens dtoForce (\x y -> x {dtoForce = y})

deleteTransformOptionsDeleteDestIndexLens ::
  Lens' DeleteTransformOptions (Maybe Bool)
deleteTransformOptionsDeleteDestIndexLens =
  lens dtoDeleteDestIndex (\x y -> x {dtoDeleteDestIndex = y})

startTransformOptionsDeferValidationLens ::
  Lens' StartTransformOptions (Maybe Bool)
startTransformOptionsDeferValidationLens =
  lens stoDeferValidation (\x y -> x {stoDeferValidation = y})

stopTransformOptionsWaitForCheckpointLens ::
  Lens' StopTransformOptions (Maybe Bool)
stopTransformOptionsWaitForCheckpointLens =
  lens sopoWaitForCheckpoint (\x y -> x {sopoWaitForCheckpoint = y})

stopTransformOptionsWaitForCompletionLens ::
  Lens' StopTransformOptions (Maybe Text)
stopTransformOptionsWaitForCompletionLens =
  lens sopoWaitForCompletion (\x y -> x {sopoWaitForCompletion = y})

stopTransformOptionsAllowNoMatchLens ::
  Lens' StopTransformOptions (Maybe Bool)
stopTransformOptionsAllowNoMatchLens =
  lens sopoAllowNoMatch (\x y -> x {sopoAllowNoMatch = y})

getTransformStatsOptionsFromLens ::
  Lens' GetTransformStatsOptions (Maybe Int)
getTransformStatsOptionsFromLens =
  lens gtsoFrom (\x y -> x {gtsoFrom = y})

getTransformStatsOptionsSizeLens ::
  Lens' GetTransformStatsOptions (Maybe Int)
getTransformStatsOptionsSizeLens =
  lens gtsoSize (\x y -> x {gtsoSize = y})

getTransformStatsOptionsAllowNoMatchLens ::
  Lens' GetTransformStatsOptions (Maybe Bool)
getTransformStatsOptionsAllowNoMatchLens =
  lens gtsoAllowNoMatch (\x y -> x {gtsoAllowNoMatch = y})

putTransformOptionsTimeoutLens ::
  Lens' PutTransformOptions (Maybe Text)
putTransformOptionsTimeoutLens =
  lens ptoTimeout (\x y -> x {ptoTimeout = y})

startTransformOptionsTimeoutLens ::
  Lens' StartTransformOptions (Maybe Text)
startTransformOptionsTimeoutLens =
  lens stoTimeout (\x y -> x {stoTimeout = y})

stopTransformOptionsTimeoutLens ::
  Lens' StopTransformOptions (Maybe Text)
stopTransformOptionsTimeoutLens =
  lens sopoTimeout (\x y -> x {sopoTimeout = y})

previewTransformOptionsTimeoutLens ::
  Lens' PreviewTransformOptions (Maybe Text)
previewTransformOptionsTimeoutLens =
  lens protoTimeout (\x y -> x {protoTimeout = y})
