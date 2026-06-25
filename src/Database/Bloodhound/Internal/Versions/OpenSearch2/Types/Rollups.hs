{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.Rollups
  ( RollupId (..),
    Rollup (..),
    RollupWrapper (..),
    RollupSchedule (..),
    RollupInterval (..),
    RollupIntervalUnit (..),
    rollupIntervalUnitText,
    RollupCron (..),
    RollupDimension (..),
    RollupDateHistogram (..),
    RollupTerms (..),
    RollupHistogram (..),
    RollupMetric (..),
    RollupMetricAgg (..),
    rollupMetricAggText,
    RollupResponse (..),
    RollupResponseInner (..),
    ExplainRollupResponse (..),
    explainRollupResponseLookup,
    explainRollupResponseToList,
    ExplainRollupEntry (..),
    RollupMetadata (..),
    RollupStatus (..),
    rollupStatusText,
    RollupStats (..),
  )
where

import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The OpenSearch Index Rollups plugin
-- (<https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/>)
-- periodically reduces a high-granularity source index into a coarser
-- target index by aggregating documents along configurable dimensions
-- (date_histogram / terms / histogram) and computing metrics
-- (avg / sum / max / min / value_count) per bucket. A 'Rollup' binds a
-- 'rollupSourceIndex', a 'rollupTargetIndex', a 'RollupSchedule', the
-- 'rollupDimensions' to group by and the 'rollupMetrics' to compute; the
-- server persists it under @.opendistro-ism-config@ (the ISM config
-- index) and returns a 'RollupResponse' wrapping the persisted
-- 'RollupResponseInner' with server-injected bookkeeping fields
-- (@_id@, @_version@, @_seq_no@, @_primary_term@, @rollup_id@,
-- @last_updated_time@, @enabled_time@, @schema_version@, @metadata_id@).
--
-- We split the request shape ('Rollup') from the response inner shape
-- ('RollupResponseInner') so the request cannot accidentally carry
-- server-only fields, while the response still round-trips the full
-- server payload. This mirrors the 'Detector' / 'DetectorResponse'
-- split used for the Anomaly Detection plugin.
--
-- The plugin is shipped with OpenSearch 1.0+; it is present (and
-- wire-compatible) on OS1, OS2 and OS3, hence this module is duplicated
-- across all three versions. The @routing_field@ option is documented as
-- OS 3.7+ only, but is modelled as 'Maybe' 'Text' here on every version:
-- older clusters simply never receive it (it is omitted under
-- 'omitNulls'), so a single code path serves all three.
--
-- Doc ambiguities handled here deliberately:
--
-- * The @_seq_no@ / @_primary_term@ fields are emitted in snake_case on
--   the PUT response but camelCase (@_seqNo@ / @_primaryTerm@) on the GET
--   response. The 'RollupResponse' parser accepts both spellings (see
--   'rollupKey').
-- * The @schedule.interval.period@ field is documented with type String
--   but every documented example emits it as a bare number (@1@). We
--   type it as 'Int', matching the wire format the server actually sends.
-- * The @metadata_id@ field is JSON @null@ (not absent) when the rollup
--   has not yet executed, so it is parsed with '.:?' (tolerating both
--   @null@ and omission).
-- * The @GET /_plugins/_rollup/jobs@ (list-all) endpoint is undocumented
--   in the field tables; its response is decoded as an opaque 'Value' at
--   the 'Requests' layer rather than typed here.
-- * Each 'RollupDimension' / 'RollupMetricAgg' is encoded as a
--   single-key JSON object (e.g. @{"avg":{}}@) following the
--   aggregation-DSL convention the plugin reuses.

-- | Identifies a rollup job in the
-- @\/_plugins\/_rollup\/jobs\/{rollup_id}@ URL path. Wraps 'Text' so it
-- round-trips through JSON as a bare string but is distinct at the
-- Haskell type level.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/>
newtype RollupId = RollupId {unRollupId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | The request body for @PUT /_plugins/_rollup/jobs/{rollup_id}@,
-- unwrapped. Required fields: @source_index@, @target_index@,
-- @schedule@, @page_size@, @dimensions@. Everything else is optional and
-- omitted on the wire when 'Nothing'. Server-only bookkeeping fields
-- (@rollup_id@, @last_updated_time@, @enabled_time@, @schema_version@,
-- @metadata_id@) are deliberately absent — they appear on the
-- 'RollupResponseInner' round-trip shape.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data Rollup = Rollup
  { rollupSourceIndex :: Text,
    rollupTargetIndex :: Text,
    rollupTargetIndexSettings :: Maybe Value,
    rollupSchedule :: RollupSchedule,
    rollupDescription :: Maybe Text,
    rollupEnabled :: Maybe Bool,
    rollupContinuous :: Maybe Bool,
    rollupPageSize :: Int,
    rollupDelay :: Maybe Integer,
    rollupRoles :: Maybe [Text],
    rollupRoutingField :: Maybe Text,
    rollupDimensions :: [RollupDimension],
    rollupMetrics :: Maybe [RollupMetric],
    rollupErrorNotification :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON Rollup where
  parseJSON = withObject "Rollup" $ \v -> do
    rollupSourceIndex <- v .: "source_index"
    rollupTargetIndex <- v .: "target_index"
    rollupTargetIndexSettings <- v .:? "target_index_settings"
    rollupSchedule <- v .: "schedule"
    rollupDescription <- v .:? "description"
    rollupEnabled <- v .:? "enabled"
    rollupContinuous <- v .:? "continuous"
    rollupPageSize <- v .: "page_size"
    rollupDelay <- v .:? "delay"
    rollupRoles <- v .:? "roles"
    rollupRoutingField <- v .:? "routing_field"
    rollupDimensions <- v .:? "dimensions" .!= []
    rollupMetrics <- v .:? "metrics"
    rollupErrorNotification <- v .:? "error_notification"
    pure Rollup {..}

instance ToJSON Rollup where
  toJSON Rollup {..} =
    omitNulls
      [ "source_index" .= rollupSourceIndex,
        "target_index" .= rollupTargetIndex,
        "target_index_settings" .= rollupTargetIndexSettings,
        "schedule" .= rollupSchedule,
        "description" .= rollupDescription,
        "enabled" .= rollupEnabled,
        "continuous" .= rollupContinuous,
        "page_size" .= rollupPageSize,
        "delay" .= rollupDelay,
        "roles" .= rollupRoles,
        "routing_field" .= rollupRoutingField,
        "dimensions" .= rollupDimensions,
        "metrics" .= rollupMetrics,
        "error_notification" .= rollupErrorNotification
      ]

-- | The @{"rollup": <Rollup>}@ envelope the PUT endpoint expects around
-- the 'Rollup' body.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
newtype RollupWrapper = RollupWrapper {rollupWrapperRollup :: Rollup}
  deriving stock (Eq, Show)

instance ToJSON RollupWrapper where
  toJSON (RollupWrapper r) = object ["rollup" .= r]

instance FromJSON RollupWrapper where
  parseJSON = withObject "RollupWrapper" $ \v ->
    RollupWrapper <$> v .: "rollup"

-- | The @schedule@ object. Currently only the @interval@ form is
-- documented; @cron@ lives one level deeper inside 'RollupInterval'.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
newtype RollupSchedule = RollupSchedule {rollupScheduleInterval :: RollupInterval}
  deriving stock (Eq, Show)

instance FromJSON RollupSchedule where
  parseJSON = withObject "RollupSchedule" $ \v ->
    RollupSchedule <$> v .: "interval"

instance ToJSON RollupSchedule where
  toJSON (RollupSchedule interval) = object ["interval" .= interval]

-- | The @schedule.interval@ object. Either the @period@\/@unit@ pair or a
-- @cron@ list governs execution frequency; @start_time@ and
-- @schedule_delay@ are server-populated on the response.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupInterval = RollupInterval
  { rollupIntervalPeriod :: Maybe Int,
    rollupIntervalUnit :: Maybe RollupIntervalUnit,
    rollupIntervalStartTime :: Maybe Integer,
    rollupIntervalScheduleDelay :: Maybe Integer,
    rollupIntervalCron :: Maybe [RollupCron]
  }
  deriving stock (Eq, Show)

instance FromJSON RollupInterval where
  parseJSON = withObject "RollupInterval" $ \v -> do
    rollupIntervalPeriod <- v .:? "period"
    rollupIntervalUnit <- v .:? "unit"
    rollupIntervalStartTime <- v .:? "start_time"
    rollupIntervalScheduleDelay <- v .:? "schedule_delay"
    rollupIntervalCron <- v .:? "cron"
    pure RollupInterval {..}

instance ToJSON RollupInterval where
  toJSON RollupInterval {..} =
    omitNulls
      [ "period" .= rollupIntervalPeriod,
        "unit" .= rollupIntervalUnit,
        "start_time" .= rollupIntervalStartTime,
        "schedule_delay" .= rollupIntervalScheduleDelay,
        "cron" .= rollupIntervalCron
      ]

-- | The @schedule.interval.unit@ enum. The docs only show @"Days"@ in
-- examples; the plugin source accepts the standard time units
-- enumerated here. Unknown values surface as 'RollupIntervalUnitCustom'
-- rather than failing the decode.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupIntervalUnit
  = RollupIntervalUnitMinutes
  | RollupIntervalUnitHours
  | RollupIntervalUnitDays
  | RollupIntervalUnitWeeks
  | RollupIntervalUnitMonths
  | RollupIntervalUnitCustom Text
  deriving stock (Eq, Show)

rollupIntervalUnitText :: RollupIntervalUnit -> Text
rollupIntervalUnitText = \case
  RollupIntervalUnitMinutes -> "Minutes"
  RollupIntervalUnitHours -> "Hours"
  RollupIntervalUnitDays -> "Days"
  RollupIntervalUnitWeeks -> "Weeks"
  RollupIntervalUnitMonths -> "Months"
  RollupIntervalUnitCustom t -> t

instance ToJSON RollupIntervalUnit where
  toJSON = toJSON . rollupIntervalUnitText

instance FromJSON RollupIntervalUnit where
  parseJSON = withText "RollupIntervalUnit" $ \case
    "Minutes" -> pure RollupIntervalUnitMinutes
    "Hours" -> pure RollupIntervalUnitHours
    "Days" -> pure RollupIntervalUnitDays
    "Weeks" -> pure RollupIntervalUnitWeeks
    "Months" -> pure RollupIntervalUnitMonths
    other -> pure (RollupIntervalUnitCustom other)

-- | A cron expression entry inside @schedule.interval.cron@.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupCron = RollupCron
  { rollupCronExpression :: Text,
    rollupCronTimezone :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON RollupCron where
  parseJSON = withObject "RollupCron" $ \v -> do
    rollupCronExpression <- v .: "expression"
    rollupCronTimezone <- v .:? "timezone"
    pure RollupCron {..}

instance ToJSON RollupCron where
  toJSON RollupCron {..} =
    omitNulls
      [ "expression" .= rollupCronExpression,
        "timezone" .= rollupCronTimezone
      ]

-- | A single dimension (bucket aggregation) the rollup groups by. The
-- plugin models each as a single-key object whose key selects the
-- aggregation kind; we keep that shape on the wire.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupDimension
  = RollupDimensionDateHistogram RollupDateHistogram
  | RollupDimensionTerms RollupTerms
  | RollupDimensionHistogram RollupHistogram
  deriving stock (Eq, Show)

instance ToJSON RollupDimension where
  toJSON = \case
    RollupDimensionDateHistogram dh -> object ["date_histogram" .= dh]
    RollupDimensionTerms t -> object ["terms" .= t]
    RollupDimensionHistogram h -> object ["histogram" .= h]

instance FromJSON RollupDimension where
  parseJSON = withObject "RollupDimension" $ \v -> case KeyMap.toList v of
    [("date_histogram", o)] -> RollupDimensionDateHistogram <$> parseJSON o
    [("terms", o)] -> RollupDimensionTerms <$> parseJSON o
    [("histogram", o)] -> RollupDimensionHistogram <$> parseJSON o
    _ ->
      fail
        ( "RollupDimension: expected a single-key object with one of \
          \date_histogram / terms / histogram, got keys: "
            <> T.unpack (T.intercalate ", " (fmap (T.pack . show) (KeyMap.keys v)))
        )

-- | The @date_histogram@ dimension. @fixed_interval@ is the documented
-- form (e.g. @"1h"@); @calendar_interval@ is also accepted by the plugin.
-- @target_field@ is server-populated on the response (mirroring
-- @source_field@ by default) and omitted on the request.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupDateHistogram = RollupDateHistogram
  { rollupDateHistogramSourceField :: Text,
    rollupDateHistogramFixedInterval :: Maybe Text,
    rollupDateHistogramCalendarInterval :: Maybe Text,
    rollupDateHistogramTimezone :: Maybe Text,
    rollupDateHistogramTargetField :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON RollupDateHistogram where
  parseJSON = withObject "RollupDateHistogram" $ \v -> do
    rollupDateHistogramSourceField <- v .: "source_field"
    rollupDateHistogramFixedInterval <- v .:? "fixed_interval"
    rollupDateHistogramCalendarInterval <- v .:? "calendar_interval"
    rollupDateHistogramTimezone <- v .:? "timezone"
    rollupDateHistogramTargetField <- v .:? "target_field"
    pure RollupDateHistogram {..}

instance ToJSON RollupDateHistogram where
  toJSON RollupDateHistogram {..} =
    omitNulls
      [ "source_field" .= rollupDateHistogramSourceField,
        "fixed_interval" .= rollupDateHistogramFixedInterval,
        "calendar_interval" .= rollupDateHistogramCalendarInterval,
        "timezone" .= rollupDateHistogramTimezone,
        "target_field" .= rollupDateHistogramTargetField
      ]

-- | The @terms@ dimension. @target_field@ is server-populated on the
-- response and omitted on the request.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupTerms = RollupTerms
  { rollupTermsSourceField :: Text,
    rollupTermsTargetField :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON RollupTerms where
  parseJSON = withObject "RollupTerms" $ \v -> do
    rollupTermsSourceField <- v .: "source_field"
    rollupTermsTargetField <- v .:? "target_field"
    pure RollupTerms {..}

instance ToJSON RollupTerms where
  toJSON RollupTerms {..} =
    omitNulls
      [ "source_field" .= rollupTermsSourceField,
        "target_field" .= rollupTermsTargetField
      ]

-- | The @histogram@ dimension (numeric). @target_field@ is
-- server-populated on the response and omitted on the request.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupHistogram = RollupHistogram
  { rollupHistogramSourceField :: Text,
    rollupHistogramInterval :: Scientific,
    rollupHistogramTargetField :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON RollupHistogram where
  parseJSON = withObject "RollupHistogram" $ \v -> do
    rollupHistogramSourceField <- v .: "source_field"
    rollupHistogramInterval <- v .: "interval"
    rollupHistogramTargetField <- v .:? "target_field"
    pure RollupHistogram {..}

instance ToJSON RollupHistogram where
  toJSON RollupHistogram {..} =
    omitNulls
      [ "source_field" .= rollupHistogramSourceField,
        "interval" .= rollupHistogramInterval,
        "target_field" .= rollupHistogramTargetField
      ]

-- | A field + the metrics to compute over it. Each 'RollupMetricAgg'
-- encodes as a single-key object (e.g. @{"avg":{}}@).
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupMetric = RollupMetric
  { rollupMetricSourceField :: Text,
    rollupMetricMetrics :: [RollupMetricAgg]
  }
  deriving stock (Eq, Show)

instance FromJSON RollupMetric where
  parseJSON = withObject "RollupMetric" $ \v -> do
    rollupMetricSourceField <- v .: "source_field"
    rollupMetricMetrics <- v .:? "metrics" .!= []
    pure RollupMetric {..}

instance ToJSON RollupMetric where
  toJSON RollupMetric {..} =
    omitNulls
      [ "source_field" .= rollupMetricSourceField,
        "metrics" .= rollupMetricMetrics
      ]

-- | The supported per-field metric aggregations. Each encodes to a
-- single-key object whose value is an empty object (@{"avg":{}}@).
-- Unknown keys surface as 'RollupMetricAggCustom' rather than failing.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupMetricAgg
  = RollupMetricAvg
  | RollupMetricSum
  | RollupMetricMax
  | RollupMetricMin
  | RollupMetricValueCount
  | RollupMetricAggCustom Text
  deriving stock (Eq, Show)

rollupMetricAggText :: RollupMetricAgg -> Text
rollupMetricAggText = \case
  RollupMetricAvg -> "avg"
  RollupMetricSum -> "sum"
  RollupMetricMax -> "max"
  RollupMetricMin -> "min"
  RollupMetricValueCount -> "value_count"
  RollupMetricAggCustom t -> t

instance ToJSON RollupMetricAgg where
  toJSON agg = object [fromText (rollupMetricAggText agg) .= object []]

instance FromJSON RollupMetricAgg where
  parseJSON = withObject "RollupMetricAgg" $ \v -> case KeyMap.toList v of
    [(k, _)] -> pure (rollupMetricAggFromKey (toText k))
    _ ->
      fail
        ( "RollupMetricAgg: expected a single-key object (e.g. {\"avg\":{}}), \
          \got keys: "
            <> T.unpack (T.intercalate ", " (fmap (T.pack . show) (KeyMap.keys v)))
        )

rollupMetricAggFromKey :: Text -> RollupMetricAgg
rollupMetricAggFromKey = \case
  "avg" -> RollupMetricAvg
  "sum" -> RollupMetricSum
  "max" -> RollupMetricMax
  "min" -> RollupMetricMin
  "value_count" -> RollupMetricValueCount
  other -> RollupMetricAggCustom other

-- | Parse a 'Maybe' field that may appear under either of two JSON keys.
-- Used for @_seq_no@\/@_seqNo@ and @_primary_term@\/@_primaryTerm@, which
-- the rollup plugin emits in snake_case on PUT responses and camelCase
-- on GET responses.
rollupKey :: (FromJSON a) => Object -> Key -> Key -> Parser (Maybe a)
rollupKey o snake camel = do
  m <- o .:? snake
  case m of
    Just x -> pure (Just x)
    Nothing -> o .:? camel

-- | Response body of @PUT \/_plugins\/_rollup\/jobs\/{rollup_id}@ and
-- @GET \/_plugins\/_rollup\/jobs\/{rollup_id}@. Wraps the persisted
-- 'RollupResponseInner' in a document-write envelope (@_id@, @_version@,
-- @_seq_no@, @_primary_term@). The PUT response uses snake_case
-- (@_seq_no@\/@_primary_term@); the GET response uses camelCase
-- (@_seqNo@\/@_primaryTerm@); both are accepted via 'rollupKey'.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupResponse = RollupResponse
  { rollupResponseId :: Text,
    rollupResponseVersion :: Maybe Int,
    rollupResponseSeqNo :: Maybe Int,
    rollupResponsePrimaryTerm :: Maybe Int,
    rollupResponseRollup :: RollupResponseInner
  }
  deriving stock (Eq, Show)

instance FromJSON RollupResponse where
  parseJSON = withObject "RollupResponse" $ \v -> do
    rollupResponseId <- v .: "_id"
    rollupResponseVersion <- v .:? "_version"
    rollupResponseSeqNo <- rollupKey v "_seq_no" "_seqNo"
    rollupResponsePrimaryTerm <- rollupKey v "_primary_term" "_primaryTerm"
    rollupResponseRollup <- v .: "rollup"
    pure RollupResponse {..}

instance ToJSON RollupResponse where
  toJSON RollupResponse {..} =
    omitNulls
      [ "_id" .= rollupResponseId,
        "_version" .= rollupResponseVersion,
        "_seq_no" .= rollupResponseSeqNo,
        "_primary_term" .= rollupResponsePrimaryTerm,
        "rollup" .= rollupResponseRollup
      ]

-- | The persisted @rollup@ object returned in responses. Carries the
-- full 'Rollup' body alongside server-injected bookkeeping fields
-- (@rollup_id@, @last_updated_time@, @enabled_time@, @schema_version@,
-- @metadata_id@). The round-trip preserves everything the server sent,
-- so a Get -> Update cycle does not lose data the caller never set.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#create-or-update-an-index-rollup-job>
data RollupResponseInner = RollupResponseInner
  { rollupResponseInnerSourceIndex :: Text,
    rollupResponseInnerTargetIndex :: Text,
    rollupResponseInnerTargetIndexSettings :: Maybe Value,
    rollupResponseInnerSchedule :: RollupSchedule,
    rollupResponseInnerDescription :: Maybe Text,
    rollupResponseInnerEnabled :: Maybe Bool,
    rollupResponseInnerContinuous :: Maybe Bool,
    rollupResponseInnerPageSize :: Maybe Int,
    rollupResponseInnerDelay :: Maybe Integer,
    rollupResponseInnerRoles :: Maybe [Text],
    rollupResponseInnerRoutingField :: Maybe Text,
    rollupResponseInnerDimensions :: [RollupDimension],
    rollupResponseInnerMetrics :: Maybe [RollupMetric],
    rollupResponseInnerErrorNotification :: Maybe Value,
    rollupResponseInnerRollupId :: Maybe Text,
    rollupResponseInnerLastUpdatedTime :: Maybe Integer,
    rollupResponseInnerEnabledTime :: Maybe Integer,
    rollupResponseInnerSchemaVersion :: Maybe Int,
    rollupResponseInnerMetadataId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON RollupResponseInner where
  parseJSON = withObject "RollupResponseInner" $ \v -> do
    rollupResponseInnerSourceIndex <- v .: "source_index"
    rollupResponseInnerTargetIndex <- v .: "target_index"
    rollupResponseInnerTargetIndexSettings <- v .:? "target_index_settings"
    rollupResponseInnerSchedule <- v .: "schedule"
    rollupResponseInnerDescription <- v .:? "description"
    rollupResponseInnerEnabled <- v .:? "enabled"
    rollupResponseInnerContinuous <- v .:? "continuous"
    rollupResponseInnerPageSize <- v .:? "page_size"
    rollupResponseInnerDelay <- v .:? "delay"
    rollupResponseInnerRoles <- v .:? "roles"
    rollupResponseInnerRoutingField <- v .:? "routing_field"
    rollupResponseInnerDimensions <- v .:? "dimensions" .!= []
    rollupResponseInnerMetrics <- v .:? "metrics"
    rollupResponseInnerErrorNotification <- v .:? "error_notification"
    rollupResponseInnerRollupId <- v .:? "rollup_id"
    rollupResponseInnerLastUpdatedTime <- v .:? "last_updated_time"
    rollupResponseInnerEnabledTime <- v .:? "enabled_time"
    rollupResponseInnerSchemaVersion <- v .:? "schema_version"
    rollupResponseInnerMetadataId <- v .:? "metadata_id"
    pure RollupResponseInner {..}

instance ToJSON RollupResponseInner where
  toJSON RollupResponseInner {..} =
    omitNulls
      [ "source_index" .= rollupResponseInnerSourceIndex,
        "target_index" .= rollupResponseInnerTargetIndex,
        "target_index_settings" .= rollupResponseInnerTargetIndexSettings,
        "schedule" .= rollupResponseInnerSchedule,
        "description" .= rollupResponseInnerDescription,
        "enabled" .= rollupResponseInnerEnabled,
        "continuous" .= rollupResponseInnerContinuous,
        "page_size" .= rollupResponseInnerPageSize,
        "delay" .= rollupResponseInnerDelay,
        "roles" .= rollupResponseInnerRoles,
        "routing_field" .= rollupResponseInnerRoutingField,
        "dimensions" .= rollupResponseInnerDimensions,
        "metrics" .= rollupResponseInnerMetrics,
        "error_notification" .= rollupResponseInnerErrorNotification,
        "rollup_id" .= rollupResponseInnerRollupId,
        "last_updated_time" .= rollupResponseInnerLastUpdatedTime,
        "enabled_time" .= rollupResponseInnerEnabledTime,
        "schema_version" .= rollupResponseInnerSchemaVersion,
        "metadata_id" .= rollupResponseInnerMetadataId
      ]

-- | Response body of @GET \/_plugins\/_rollup\/jobs\/{rollup_id}\/_explain@.
-- The plugin keys the response by the rollup job id at the top level, so
-- the body is decoded into a 'Map' from rollup id to 'ExplainRollupEntry'.
-- The caller looks up the entry for the id it requested via
-- 'explainRollupResponseLookup'.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#explain-an-index-rollup-job>
newtype ExplainRollupResponse = ExplainRollupResponse
  { explainRollupResponseMap :: Map.Map Text ExplainRollupEntry
  }
  deriving stock (Eq, Show)

instance FromJSON ExplainRollupResponse where
  parseJSON v = ExplainRollupResponse <$> parseJSON v

-- | Lookup the entry for a rollup id. Returns 'Nothing' if the id is
-- absent from the response.
explainRollupResponseLookup :: Text -> ExplainRollupResponse -> Maybe ExplainRollupEntry
explainRollupResponseLookup rid = Map.lookup rid . explainRollupResponseMap

-- | The entries of an 'ExplainRollupResponse', as an association list.
explainRollupResponseToList :: ExplainRollupResponse -> [(Text, ExplainRollupEntry)]
explainRollupResponseToList = Map.toList . explainRollupResponseMap

-- | One entry under the explain-response top-level map. Both fields are
-- JSON @null@ (not absent) when the rollup job has not yet executed.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#explain-an-index-rollup-job>
data ExplainRollupEntry = ExplainRollupEntry
  { explainRollupEntryMetadataId :: Maybe Text,
    explainRollupEntryRollupMetadata :: Maybe RollupMetadata
  }
  deriving stock (Eq, Show)

instance FromJSON ExplainRollupEntry where
  parseJSON = withObject "ExplainRollupEntry" $ \v -> do
    explainRollupEntryMetadataId <- v .:? "metadata_id"
    explainRollupEntryRollupMetadata <- v .:? "rollup_metadata"
    pure ExplainRollupEntry {..}

-- | The @rollup_metadata@ object inside an explain entry. Carries the
-- job execution status, failure reason and run statistics. @status@ is
-- a closed enum with a forward-compat escape hatch.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#explain-an-index-rollup-job>
data RollupMetadata = RollupMetadata
  { rollupMetadataRollupId :: Text,
    rollupMetadataLastUpdatedTime :: Integer,
    rollupMetadataStatus :: RollupStatus,
    rollupMetadataFailureReason :: Maybe Text,
    rollupMetadataStats :: Maybe RollupStats,
    rollupMetadataNextWindowStartTime :: Maybe Integer,
    rollupMetadataNextWindowEndTime :: Maybe Integer
  }
  deriving stock (Eq, Show)

instance FromJSON RollupMetadata where
  parseJSON = withObject "RollupMetadata" $ \v -> do
    rollupMetadataRollupId <- v .: "rollup_id"
    rollupMetadataLastUpdatedTime <- v .: "last_updated_time"
    rollupMetadataStatus <- v .: "status"
    rollupMetadataFailureReason <- v .:? "failure_reason"
    rollupMetadataStats <- v .:? "stats"
    rollupMetadataNextWindowStartTime <- v .:? "next_window_start_time"
    rollupMetadataNextWindowEndTime <- v .:? "next_window_end_time"
    pure RollupMetadata {..}

instance ToJSON RollupMetadata where
  toJSON RollupMetadata {..} =
    omitNulls
      [ "rollup_id" .= rollupMetadataRollupId,
        "last_updated_time" .= rollupMetadataLastUpdatedTime,
        "status" .= rollupMetadataStatus,
        "failure_reason" .= rollupMetadataFailureReason,
        "stats" .= rollupMetadataStats,
        "next_window_start_time" .= rollupMetadataNextWindowStartTime,
        "next_window_end_time" .= rollupMetadataNextWindowEndTime
      ]

-- | The @rollup_metadata.status@ enum.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#explain-an-index-rollup-job>
data RollupStatus
  = RollupStatusInit
  | RollupStatusStarted
  | RollupStatusFinished
  | RollupStatusFailed
  | RollupStatusStopped
  | RollupStatusRetry
  | RollupStatusCustom Text
  deriving stock (Eq, Show)

rollupStatusText :: RollupStatus -> Text
rollupStatusText = \case
  RollupStatusInit -> "init"
  RollupStatusStarted -> "started"
  RollupStatusFinished -> "finished"
  RollupStatusFailed -> "failed"
  RollupStatusStopped -> "stopped"
  RollupStatusRetry -> "retry"
  RollupStatusCustom t -> t

instance ToJSON RollupStatus where
  toJSON = toJSON . rollupStatusText

instance FromJSON RollupStatus where
  parseJSON = withText "RollupStatus" $ \case
    "init" -> pure RollupStatusInit
    "started" -> pure RollupStatusStarted
    "finished" -> pure RollupStatusFinished
    "failed" -> pure RollupStatusFailed
    "stopped" -> pure RollupStatusStopped
    "retry" -> pure RollupStatusRetry
    other -> pure (RollupStatusCustom other)

-- | The @rollup_metadata.stats@ object.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-rollups/rollup-api/#explain-an-index-rollup-job>
data RollupStats = RollupStats
  { rollupStatsPagesProcessed :: Int,
    rollupStatsDocumentsProcessed :: Int,
    rollupStatsRollupsIndexed :: Int,
    rollupStatsIndexTimeInMillis :: Integer,
    rollupStatsSearchTimeInMillis :: Integer
  }
  deriving stock (Eq, Show)

instance FromJSON RollupStats where
  parseJSON = withObject "RollupStats" $ \v -> do
    rollupStatsPagesProcessed <- v .: "pages_processed"
    rollupStatsDocumentsProcessed <- v .: "documents_processed"
    rollupStatsRollupsIndexed <- v .: "rollups_indexed"
    rollupStatsIndexTimeInMillis <- v .: "index_time_in_millis"
    rollupStatsSearchTimeInMillis <- v .: "search_time_in_millis"
    pure RollupStats {..}

instance ToJSON RollupStats where
  toJSON RollupStats {..} =
    object
      [ "pages_processed" .= rollupStatsPagesProcessed,
        "documents_processed" .= rollupStatsDocumentsProcessed,
        "rollups_indexed" .= rollupStatsRollupsIndexed,
        "index_time_in_millis" .= rollupStatsIndexTimeInMillis,
        "search_time_in_millis" .= rollupStatsSearchTimeInMillis
      ]
