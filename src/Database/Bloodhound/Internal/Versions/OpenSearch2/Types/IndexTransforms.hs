{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.IndexTransforms
  ( TransformId (..),
    TransformPeriodUnit (..),
    transformPeriodUnitText,
    TransformInterval (..),
    TransformSchedule (..),
    TransformGroup (..),
    TermsGroup (..),
    HistogramGroup (..),
    DateHistogramGroup (..),
    Transform (..),
    TransformResponse (..),
    TransformRequest (..),
    TransformDocumentResponse (..),
    TransformSortDirection (..),
    transformSortDirectionText,
    TransformsListOptions (..),
    defaultTransformsListOptions,
    transformsListOptionsParams,
    GetTransformsResponse (..),
    GetTransformsListEntry (..),
    TransformExplain (..),
    TransformMetadata (..),
    TransformStats (..),
    TransformContinuousStats (..),
    PreviewTransformResponse (..),
  )
where

import qualified Data.Aeson.KeyMap as KM
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Vector as V
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The OpenSearch Index Transforms plugin
-- (<https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>)
-- materialises a target index from aggregations over a source index on a
-- schedule. A 'Transform' binds a 'transformSourceIndex' to a
-- 'transformTargetIndex' via either 'transformGroups' (terms \/ histogram
-- \/ date_histogram buckets) or 'transformAggregations' (sum \/ avg \/
-- \/ max \/ min \/ value_count \/ scripted_metric \/ percentiles),
-- evaluated under 'transformDataSelectionQuery' (a query DSL filter on
-- the source). The plugin persists the transform under the
-- @.opensearch-ism-config@ system index (transforms are stored alongside
-- ISM policies) and returns the document-write envelope
-- (@_id@, @_version@, @_seq_no@, @_primary_term@) wrapping the
-- 'TransformResponse' under the @transform@ key.
--
-- We split the request shape ('Transform') from the response shape
-- ('TransformResponse') so the request cannot accidentally carry
-- server-only fields, while the response still round-trips the full
-- server payload. This mirrors the 'ISMPolicyRequest' /
-- 'ISMPolicyResponse' split used for the ISM plugin and the
-- 'Detector' / 'DetectorResponse' split used by Anomaly Detection.
--
-- The plugin is shipped with OpenSearch 1.0+; it is present (and
-- wire-compatible) on OS1, OS2 and OS3, hence this module is duplicated
-- across all three versions.
--
-- Doc ambiguities handled here deliberately:
--
-- * The @schedule.interval.unit@ field is documented with only
--   @"Minutes"@, @"Hours"@, and @"Days"@ in the examples. The plugin
--   source (the underlying job-scheduler) accepts more (e.g. @Seconds@,
--   @Weeks@, @Months@); we type 'TransformPeriodUnit' as a closed enum
--   with a 'TransformPeriodUnitCustom' escape hatch so future additions
--   surface as a parsed value rather than a decode failure.
-- * Only the @interval@ schedule variant is documented on the Transforms
--   page; the job-scheduler plugin also supports @cron@ and other
--   variants. 'TransformSchedule' is a sum type with a
--   'TransformScheduleOther' escape hatch so unknown schedule variants
--   round-trip losslessly instead of failing decode.
-- * The @groups@ array entries are wrapped under a per-type key
--   (@terms@ \/ @histogram@ \/ @date_histogram@); we model this as a
--   'TransformGroup' sum type so an entry cannot be constructed with an
--   inconsistent (wrapper, body) pair. The wrapped objects are
--   intentionally light (the documented fields plus an opaque 'Value'
--   catch-all) — future bucket options surface as the catch-all rather
--   than a parse failure.
-- * The @data_selection_query@ and @aggregations@ fields are arbitrary
--   OpenSearch query \/ aggregation DSL bodies, so both are carried as
--   opaque 'Value's (the same approach Anomaly Detection's
--   'featureAttributeAggregationQuery' takes).
-- * The @_explain@ response is keyed by transform_id at the top level;
--   we decode it as @'Map' 'Text' 'TransformExplain'@. The whole
--   @transform_metadata@ sub-object is 'Maybe' because the plugin omits
--   it on a freshly-created transform that has not yet run. The
--   @continuous_stats@ sub-object only appears on continuous transforms,
--   so it is itself 'Maybe' inside 'TransformMetadata'.
-- * The @delete@ endpoint returns a bulk-response envelope (the
--   transform is stored as a doc in @.opensearch-ism-config@, so DELETE
--   surfaces through the bulk handler). The shared
--   'Database.Bloodhound.Internal.Versions.Common.Types.Bulk.BulkResponse'
--   matches that envelope byte-for-byte, so the request builder reuses
--   it rather than introducing a per-plugin wrapper.

-- | Identifies a transform job in the
-- @\/_plugins\/_transform\/{transform_id}@ URL path. Wraps 'Text' so it
-- round-trips through JSON as a bare string but is distinct at the
-- Haskell type level.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
newtype TransformId = TransformId {unTransformId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | The @schedule.interval.unit@ enum documented at
-- <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>.
-- The Transforms docs enumerate @"Minutes"@, @"Hours"@, and @"Days"@ in
-- the examples; the underlying job-scheduler plugin accepts more values
-- (a 'TransformPeriodUnitCustom' escape hatch preserves them).
data TransformPeriodUnit
  = TransformPeriodUnitMinutes
  | TransformPeriodUnitHours
  | TransformPeriodUnitDays
  | TransformPeriodUnitSeconds
  | TransformPeriodUnitWeeks
  | TransformPeriodUnitMonths
  | TransformPeriodUnitCustom Text
  deriving stock (Eq, Show)

-- | The wire string for a 'TransformPeriodUnit' — the same mapping the
-- 'ToJSON' \/ 'FromJSON' instances use, exposed as plain 'Text' for
-- callers that need the wire string without going through a
-- 'Data.Aeson.Value'.
transformPeriodUnitText :: TransformPeriodUnit -> Text
transformPeriodUnitText = \case
  TransformPeriodUnitMinutes -> "Minutes"
  TransformPeriodUnitHours -> "Hours"
  TransformPeriodUnitDays -> "Days"
  TransformPeriodUnitSeconds -> "Seconds"
  TransformPeriodUnitWeeks -> "Weeks"
  TransformPeriodUnitMonths -> "Months"
  TransformPeriodUnitCustom t -> t

instance ToJSON TransformPeriodUnit where
  toJSON = toJSON . transformPeriodUnitText

instance FromJSON TransformPeriodUnit where
  parseJSON = withText "TransformPeriodUnit" $ \case
    "Minutes" -> pure TransformPeriodUnitMinutes
    "Hours" -> pure TransformPeriodUnitHours
    "Days" -> pure TransformPeriodUnitDays
    "Seconds" -> pure TransformPeriodUnitSeconds
    "Weeks" -> pure TransformPeriodUnitWeeks
    "Months" -> pure TransformPeriodUnitMonths
    other -> pure (TransformPeriodUnitCustom other)

-- | The inner @{period, unit, start_time}@ object carried inside a
-- 'TransformSchedule'. @start_time@ is documented as a Unix epoch
-- (seconds); the docs page puts it under @interval.start_time@, which
-- is the only placement the encoder emits.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformInterval = TransformInterval
  { transformIntervalPeriod :: Int,
    transformIntervalUnit :: TransformPeriodUnit,
    transformIntervalStartTime :: Maybe Integer
  }
  deriving stock (Eq, Show)

instance FromJSON TransformInterval where
  parseJSON = withObject "TransformInterval" $ \v -> do
    transformIntervalPeriod <- v .: "period"
    transformIntervalUnit <- v .: "unit"
    transformIntervalStartTime <- v .:? "start_time"
    pure TransformInterval {..}

instance ToJSON TransformInterval where
  toJSON TransformInterval {..} =
    omitNulls
      [ "period" .= transformIntervalPeriod,
        "unit" .= transformIntervalUnit,
        "start_time" .= transformIntervalStartTime
      ]

-- | The @schedule@ object. The Transforms docs only document the
-- @interval@ variant; the underlying job-scheduler plugin also supports
-- @cron@ and others, so unknown schedule shapes parse as
-- 'TransformScheduleOther' and round-trip losslessly.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformSchedule
  = TransformScheduleInterval TransformInterval
  | TransformScheduleOther Value
  deriving stock (Eq, Show)

instance FromJSON TransformSchedule where
  parseJSON = withObject "TransformSchedule" $ \v ->
    case KM.lookup "interval" v of
      Just _ -> TransformScheduleInterval <$> v .: "interval"
      Nothing -> pure (TransformScheduleOther (Object v))

instance ToJSON TransformSchedule where
  toJSON = \case
    TransformScheduleInterval i -> object ["interval" .= i]
    TransformScheduleOther val -> val

-- | A @terms@ group entry of the @groups@ array.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TermsGroup = TermsGroup
  { termsGroupSourceField :: Text,
    termsGroupTargetField :: Maybe Text,
    termsGroupOther :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON TermsGroup where
  parseJSON = withObject "TermsGroup" $ \v -> do
    termsGroupSourceField <- v .: "source_field"
    termsGroupTargetField <- v .:? "target_field"
    let deleted = deleteSeveral ["source_field", "target_field"] v
        termsGroupOther =
          if null deleted
            then Nothing
            else Just (Object deleted)
    pure TermsGroup {..}

instance ToJSON TermsGroup where
  toJSON TermsGroup {..} =
    mergeOther
      termsGroupOther
      [ "source_field" .= termsGroupSourceField,
        "target_field" .= termsGroupTargetField
      ]

-- | A @histogram@ group entry of the @groups@ array.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data HistogramGroup = HistogramGroup
  { histogramGroupSourceField :: Text,
    histogramGroupTargetField :: Maybe Text,
    histogramGroupInterval :: Maybe Scientific,
    histogramGroupOther :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON HistogramGroup where
  parseJSON = withObject "HistogramGroup" $ \v -> do
    histogramGroupSourceField <- v .: "source_field"
    histogramGroupTargetField <- v .:? "target_field"
    histogramGroupInterval <- v .:? "interval"
    let deleted = deleteSeveral ["source_field", "target_field", "interval"] v
        histogramGroupOther =
          if null deleted
            then Nothing
            else Just (Object deleted)
    pure HistogramGroup {..}

instance ToJSON HistogramGroup where
  toJSON HistogramGroup {..} =
    mergeOther
      histogramGroupOther
      [ "source_field" .= histogramGroupSourceField,
        "target_field" .= histogramGroupTargetField,
        "interval" .= histogramGroupInterval
      ]

-- | A @date_histogram@ group entry of the @groups@ array.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data DateHistogramGroup = DateHistogramGroup
  { dateHistogramGroupSourceField :: Text,
    dateHistogramGroupTargetField :: Maybe Text,
    dateHistogramGroupInterval :: Maybe Text,
    dateHistogramGroupFormat :: Maybe Text,
    dateHistogramGroupTimeZone :: Maybe Text,
    dateHistogramGroupOther :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON DateHistogramGroup where
  parseJSON = withObject "DateHistogramGroup" $ \v -> do
    dateHistogramGroupSourceField <- v .: "source_field"
    dateHistogramGroupTargetField <- v .:? "target_field"
    dateHistogramGroupInterval <- v .:? "interval"
    dateHistogramGroupFormat <- v .:? "format"
    dateHistogramGroupTimeZone <- v .:? "time_zone"
    let deleted =
          deleteSeveral
            ["source_field", "target_field", "interval", "format", "time_zone"]
            v
        dateHistogramGroupOther =
          if null deleted
            then Nothing
            else Just (Object deleted)
    pure DateHistogramGroup {..}

instance ToJSON DateHistogramGroup where
  toJSON DateHistogramGroup {..} =
    mergeOther
      dateHistogramGroupOther
      [ "source_field" .= dateHistogramGroupSourceField,
        "target_field" .= dateHistogramGroupTargetField,
        "interval" .= dateHistogramGroupInterval,
        "format" .= dateHistogramGroupFormat,
        "time_zone" .= dateHistogramGroupTimeZone
      ]

-- | One entry of the @groups@ array. The docs enumerate three wrapped
-- shapes — @{"terms": {...}}@, @{"histogram": {...}}@,
-- @{"date_histogram": {...}}@ — so the Haskell surface models this as
-- a sum type whose constructor determines the wrapper key. An unknown
-- future variant parses as 'TransformGroupOther' and round-trips
-- losslessly.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformGroup
  = TransformGroupTerms TermsGroup
  | TransformGroupHistogram HistogramGroup
  | TransformGroupDateHistogram DateHistogramGroup
  | TransformGroupOther Value
  deriving stock (Eq, Show)

instance FromJSON TransformGroup where
  parseJSON = withObject "TransformGroup" $ \v ->
    case (KM.lookup "terms" v, KM.lookup "histogram" v, KM.lookup "date_histogram" v) of
      (Just termsVal, Nothing, Nothing) ->
        TransformGroupTerms <$> parseJSON termsVal
      (Nothing, Just histogramVal, Nothing) ->
        TransformGroupHistogram <$> parseJSON histogramVal
      (Nothing, Nothing, Just dhVal) ->
        TransformGroupDateHistogram <$> parseJSON dhVal
      _ -> pure (TransformGroupOther (Object v))

instance ToJSON TransformGroup where
  toJSON = \case
    TransformGroupTerms g -> object ["terms" .= g]
    TransformGroupHistogram g -> object ["histogram" .= g]
    TransformGroupDateHistogram g -> object ["date_histogram" .= g]
    TransformGroupOther val -> val

-- $transformSchema
--
-- The 'Transform' request body carries the user-supplied fields the
-- server needs to create or update a transform job. Server-only fields
-- (@schema_version@, @updated_at@, @enabled_at@, @roles@,
-- @transform_id@) are deliberately absent — including them would invite
-- callers to send values the server ignores or rejects. They appear on
-- the 'TransformResponse' round-trip shape.

-- | The request body for @PUT /_plugins/_transform/{transform_id}@.
-- Required fields: @source_index@, @target_index@,
-- @data_selection_query@, @page_size@, and exactly one of @groups@ or
-- @aggregations@. Everything else is optional and omitted on the wire
-- when 'Nothing'.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data Transform = Transform
  { transformEnabled :: Maybe Bool,
    transformContinuous :: Maybe Bool,
    transformSchedule :: TransformSchedule,
    transformDescription :: Maybe Text,
    transformMetadataId :: Maybe Text,
    transformSourceIndex :: Text,
    transformTargetIndex :: Text,
    transformDataSelectionQuery :: Value,
    transformPageSize :: Int,
    transformGroups :: Maybe [TransformGroup],
    transformAggregations :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON Transform where
  parseJSON = withObject "Transform" $ \v -> do
    transformEnabled <- v .:? "enabled"
    transformContinuous <- v .:? "continuous"
    transformSchedule <- v .: "schedule"
    transformDescription <- v .:? "description"
    transformMetadataId <- v .:? "metadata_id"
    transformSourceIndex <- v .: "source_index"
    transformTargetIndex <- v .: "target_index"
    transformDataSelectionQuery <- v .: "data_selection_query"
    transformPageSize <- v .: "page_size"
    transformGroups <- v .:? "groups"
    transformAggregations <- v .:? "aggregations"
    pure Transform {..}

instance ToJSON Transform where
  toJSON Transform {..} =
    omitNulls
      [ "enabled" .= transformEnabled,
        "continuous" .= transformContinuous,
        "schedule" .= transformSchedule,
        "description" .= transformDescription,
        "metadata_id" .= transformMetadataId,
        "source_index" .= transformSourceIndex,
        "target_index" .= transformTargetIndex,
        "data_selection_query" .= transformDataSelectionQuery,
        "page_size" .= transformPageSize,
        "groups" .= transformGroups,
        "aggregations" .= transformAggregations
      ]

-- | The persisted transform shape returned in responses (the inner
-- @transform@ object of a 'TransformDocumentResponse'). Carries the
-- full 'Transform' body alongside server-injected bookkeeping fields.
-- The round-trip preserves everything the server sent, so a Get →
-- Update cycle does not lose data the caller never set.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformResponse = TransformResponse
  { transformResponseTransformId :: Maybe Text,
    transformResponseSchemaVersion :: Maybe Int,
    transformResponseContinuous :: Maybe Bool,
    transformResponseSchedule :: TransformSchedule,
    transformResponseMetadataId :: Maybe Text,
    transformResponseUpdatedAt :: Maybe Integer,
    transformResponseEnabled :: Maybe Bool,
    transformResponseEnabledAt :: Maybe Integer,
    transformResponseDescription :: Maybe Text,
    transformResponseSourceIndex :: Text,
    transformResponseDataSelectionQuery :: Value,
    transformResponseTargetIndex :: Text,
    transformResponseRoles :: Maybe [Text],
    transformResponsePageSize :: Int,
    transformResponseGroups :: Maybe [TransformGroup],
    transformResponseAggregations :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON TransformResponse where
  parseJSON = withObject "TransformResponse" $ \v -> do
    transformResponseTransformId <- v .:? "transform_id"
    transformResponseSchemaVersion <- v .:? "schema_version"
    transformResponseContinuous <- v .:? "continuous"
    transformResponseSchedule <- v .: "schedule"
    transformResponseMetadataId <- v .:? "metadata_id"
    transformResponseUpdatedAt <- v .:? "updated_at"
    transformResponseEnabled <- v .:? "enabled"
    transformResponseEnabledAt <- v .:? "enabled_at"
    transformResponseDescription <- v .:? "description"
    transformResponseSourceIndex <- v .: "source_index"
    transformResponseDataSelectionQuery <- v .: "data_selection_query"
    transformResponseTargetIndex <- v .: "target_index"
    transformResponseRoles <- v .:? "roles"
    transformResponsePageSize <- v .: "page_size"
    transformResponseGroups <- v .:? "groups"
    transformResponseAggregations <- v .:? "aggregations"
    pure TransformResponse {..}

instance ToJSON TransformResponse where
  toJSON TransformResponse {..} =
    -- We use 'object' (not 'omitNulls') here because @roles@ is
    -- documented as a server-injected @[]@ (empty array) and must
    -- round-trip as @[]@ — but 'omitNulls' drops empty arrays.
    -- 'Nothing' fields serialise as JSON @null@, which round-trips
    -- through 'FromJSON' cleanly.
    object
      [ "transform_id" .= transformResponseTransformId,
        "schema_version" .= transformResponseSchemaVersion,
        "continuous" .= transformResponseContinuous,
        "schedule" .= transformResponseSchedule,
        "metadata_id" .= transformResponseMetadataId,
        "updated_at" .= transformResponseUpdatedAt,
        "enabled" .= transformResponseEnabled,
        "enabled_at" .= transformResponseEnabledAt,
        "description" .= transformResponseDescription,
        "source_index" .= transformResponseSourceIndex,
        "data_selection_query" .= transformResponseDataSelectionQuery,
        "target_index" .= transformResponseTargetIndex,
        "roles" .= transformResponseRoles,
        "page_size" .= transformResponsePageSize,
        "groups" .= transformResponseGroups,
        "aggregations" .= transformResponseAggregations
      ]

-- | Request-body wrapper for @PUT /_plugins/_transform/{transform_id}@
-- (Create \/ Update) and @POST /_plugins/_transform/_preview@. The
-- server requires the 'Transform' to be nested under the top-level
-- @transform@ key, so this newtype encodes \/ decodes that envelope
-- rather than asking the caller to remember the wrapper at every
-- call site.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
newtype TransformRequest = TransformRequest {transformRequestTransform :: Transform}
  deriving stock (Eq, Show)

instance FromJSON TransformRequest where
  parseJSON = withObject "TransformRequest" $ \v ->
    TransformRequest <$> v .: "transform"

instance ToJSON TransformRequest where
  toJSON TransformRequest {..} =
    object ["transform" .= transformRequestTransform]

-- | Response body of @PUT /_plugins/_transform/{transform_id}@
-- (Create \/ Update) and @GET /_plugins/_transform/{transform_id}@
-- (Get). The server wraps the persisted 'TransformResponse' in a
-- document-write envelope (@_id@, @_version@, @_seq_no@,
-- @_primary_term@) — the same shape OpenSearch uses for any persisted
-- document, and the same shape Anomaly Detection's
-- 'CreateDetectorResponse' uses.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformDocumentResponse = TransformDocumentResponse
  { transformDocumentResponseId :: Text,
    transformDocumentResponseVersion :: Int,
    transformDocumentResponseSeqNo :: Int,
    transformDocumentResponsePrimaryTerm :: Int,
    transformDocumentResponseTransform :: TransformResponse
  }
  deriving stock (Eq, Show)

instance FromJSON TransformDocumentResponse where
  parseJSON = withObject "TransformDocumentResponse" $ \v -> do
    transformDocumentResponseId <- v .: "_id"
    transformDocumentResponseVersion <- v .: "_version"
    transformDocumentResponseSeqNo <- v .: "_seq_no"
    transformDocumentResponsePrimaryTerm <- v .: "_primary_term"
    transformDocumentResponseTransform <- v .: "transform"
    pure TransformDocumentResponse {..}

instance ToJSON TransformDocumentResponse where
  toJSON TransformDocumentResponse {..} =
    object
      [ "_id" .= transformDocumentResponseId,
        "_version" .= transformDocumentResponseVersion,
        "_seq_no" .= transformDocumentResponseSeqNo,
        "_primary_term" .= transformDocumentResponsePrimaryTerm,
        "transform" .= transformDocumentResponseTransform
      ]

-- =========================================================================
-- List query options: GET /_plugins/_transform
-- =========================================================================

-- | Sort direction for the list endpoint
-- (@GET /_plugins/_transform\/@). The plugin docs only document
-- @"ASC"@ and @"DESC"@ (uppercase, unlike most OpenSearch APIs which
-- use lowercase). Unknown values parse as
-- 'TransformSortDirectionCustom' so a future plugin release surfaces
-- as a parsed value rather than a decode failure.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformSortDirection
  = TransformSortDirectionAsc
  | TransformSortDirectionDesc
  | TransformSortDirectionCustom Text
  deriving stock (Eq, Show)

-- | The wire string for a 'TransformSortDirection'.
transformSortDirectionText :: TransformSortDirection -> Text
transformSortDirectionText = \case
  TransformSortDirectionAsc -> "ASC"
  TransformSortDirectionDesc -> "DESC"
  TransformSortDirectionCustom t -> t

instance ToJSON TransformSortDirection where
  toJSON = toJSON . transformSortDirectionText

instance FromJSON TransformSortDirection where
  parseJSON = withText "TransformSortDirection" $ \case
    "ASC" -> pure TransformSortDirectionAsc
    "DESC" -> pure TransformSortDirectionDesc
    other -> pure (TransformSortDirectionCustom other)

-- | Query-string parameters accepted by @GET /_plugins/_transform\/@
-- (list all transforms). Every field is optional;
-- 'defaultTransformsListOptions' produces an empty parameter list,
-- reproducing the plain no-arg GET.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformsListOptions = TransformsListOptions
  { transformsListOptionsFrom :: Maybe Int,
    transformsListOptionsSize :: Maybe Int,
    transformsListOptionsSearch :: Maybe Text,
    transformsListOptionsSortField :: Maybe Text,
    transformsListOptionsSortDirection :: Maybe TransformSortDirection
  }
  deriving stock (Eq, Show)

-- | The empty options record — no query parameters. Reproduces the
-- plain @GET /_plugins/_transform\/@ when passed to 'getTransforms'.
defaultTransformsListOptions :: TransformsListOptions
defaultTransformsListOptions =
  TransformsListOptions
    { transformsListOptionsFrom = Nothing,
      transformsListOptionsSize = Nothing,
      transformsListOptionsSearch = Nothing,
      transformsListOptionsSortField = Nothing,
      transformsListOptionsSortDirection = Nothing
    }

-- | Render a 'TransformsListOptions' to the query-string pairs accepted
-- by the list endpoint. Fields set to 'Nothing' are omitted (not
-- rendered with an empty value).
transformsListOptionsParams :: TransformsListOptions -> [(Text, Maybe Text)]
transformsListOptionsParams TransformsListOptions {..} =
  catMaybes
    [ ("from",) . Just . tshow <$> transformsListOptionsFrom,
      ("size",) . Just . tshow <$> transformsListOptionsSize,
      ("search",) . Just <$> transformsListOptionsSearch,
      ("sortField",) . Just <$> transformsListOptionsSortField,
      ("sortDirection",) . Just . transformSortDirectionText <$> transformsListOptionsSortDirection
    ]

-- =========================================================================
-- List response: GET /_plugins/_transform
-- =========================================================================

-- | One entry in the @transforms@ array returned by
-- @GET /_plugins/_transform\/@. Structurally a subset of
-- 'TransformDocumentResponse': the same @transform@ payload under the
-- same document-write envelope, but the docs samples omit @_version@ on
-- list entries (the field is therefore 'Maybe' here).
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data GetTransformsListEntry = GetTransformsListEntry
  { getTransformsListEntryId :: Text,
    getTransformsListEntryVersion :: Maybe Int,
    getTransformsListEntrySeqNo :: Maybe Int,
    getTransformsListEntryPrimaryTerm :: Maybe Int,
    getTransformsListEntryTransform :: TransformResponse
  }
  deriving stock (Eq, Show)

instance FromJSON GetTransformsListEntry where
  parseJSON = withObject "GetTransformsListEntry" $ \v -> do
    getTransformsListEntryId <- v .: "_id"
    getTransformsListEntryVersion <- v .:? "_version"
    getTransformsListEntrySeqNo <- v .:? "_seq_no"
    getTransformsListEntryPrimaryTerm <- v .:? "_primary_term"
    getTransformsListEntryTransform <- v .: "transform"
    pure GetTransformsListEntry {..}

instance ToJSON GetTransformsListEntry where
  toJSON GetTransformsListEntry {..} =
    omitNulls
      [ "_id" .= getTransformsListEntryId,
        "_version" .= getTransformsListEntryVersion,
        "_seq_no" .= getTransformsListEntrySeqNo,
        "_primary_term" .= getTransformsListEntryPrimaryTerm,
        "transform" .= getTransformsListEntryTransform
      ]

-- | Envelope returned by @GET /_plugins/_transform\/@. The plugin
-- returns @total_transforms@ (the count of all transforms the caller
-- can see, independent of pagination) alongside the per-page
-- @transforms@ array — distinct from the standard search @hits@
-- envelope.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data GetTransformsResponse = GetTransformsResponse
  { getTransformsResponseTotalTransforms :: Int,
    getTransformsResponseTransforms :: [GetTransformsListEntry]
  }
  deriving stock (Eq, Show)

instance FromJSON GetTransformsResponse where
  parseJSON = withObject "GetTransformsResponse" $ \v -> do
    getTransformsResponseTotalTransforms <- v .: "total_transforms"
    getTransformsResponseTransforms <- v .:? "transforms" .!= []
    pure GetTransformsResponse {..}

instance ToJSON GetTransformsResponse where
  toJSON GetTransformsResponse {..} =
    object
      [ "total_transforms" .= getTransformsResponseTotalTransforms,
        "transforms" .= getTransformsResponseTransforms
      ]

-- =========================================================================
-- Explain response: GET /_plugins/_transform/{id}/_explain
-- =========================================================================

-- | Per-transform statistics returned inside 'TransformMetadata'.
-- All fields are integers (counts or durations in milliseconds).
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformStats = TransformStats
  { transformStatsPagesProcessed :: Maybe Int,
    transformStatsDocumentsProcessed :: Maybe Int,
    transformStatsDocumentsIndexed :: Maybe Int,
    transformStatsIndexTimeInMillis :: Maybe Int,
    transformStatsSearchTimeInMillis :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON TransformStats where
  parseJSON = withObject "TransformStats" $ \v -> do
    transformStatsPagesProcessed <- v .:? "pages_processed"
    transformStatsDocumentsProcessed <- v .:? "documents_processed"
    transformStatsDocumentsIndexed <- v .:? "documents_indexed"
    transformStatsIndexTimeInMillis <- v .:? "index_time_in_millis"
    transformStatsSearchTimeInMillis <- v .:? "search_time_in_millis"
    pure TransformStats {..}

instance ToJSON TransformStats where
  toJSON TransformStats {..} =
    omitNulls
      [ "pages_processed" .= transformStatsPagesProcessed,
        "documents_processed" .= transformStatsDocumentsProcessed,
        "documents_indexed" .= transformStatsDocumentsIndexed,
        "index_time_in_millis" .= transformStatsIndexTimeInMillis,
        "search_time_in_millis" .= transformStatsSearchTimeInMillis
      ]

-- | Continuous-transform runtime state, only present on transforms
-- where 'transformContinuous' is 'True'. @last_timestamp@ is the
-- epoch-ms of the most recently processed source document;
-- @documents_behind@ maps source index names to the count of source
-- documents not yet reflected in the target.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformContinuousStats = TransformContinuousStats
  { transformContinuousStatsLastTimestamp :: Maybe Integer,
    transformContinuousStatsDocumentsBehind :: Maybe (Map Text Int)
  }
  deriving stock (Eq, Show)

instance FromJSON TransformContinuousStats where
  parseJSON = withObject "TransformContinuousStats" $ \v -> do
    transformContinuousStatsLastTimestamp <- v .:? "last_timestamp"
    transformContinuousStatsDocumentsBehind <- v .:? "documents_behind"
    pure TransformContinuousStats {..}

instance ToJSON TransformContinuousStats where
  toJSON TransformContinuousStats {..} =
    omitNulls
      [ "last_timestamp" .= transformContinuousStatsLastTimestamp,
        "documents_behind" .= transformContinuousStatsDocumentsBehind
      ]

-- | The @transform_metadata@ sub-object of an 'TransformExplain'.
-- @status@ is a free-form 'Text' (the docs example shows @"finished"@;
-- other states like @"failed"@, @"started"@ surface without a parse
-- failure). @failure_reason@ is @null@ on success — the docs literally
-- show the JSON string @"null"@, so we keep it as 'Maybe' 'Text' and
-- rely on aeson to decode a real @null@ as 'Nothing'.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformMetadata = TransformMetadata
  { transformMetadataContinuousStats :: Maybe TransformContinuousStats,
    transformMetadataTransformId :: Maybe Text,
    transformMetadataLastUpdatedAt :: Maybe Integer,
    transformMetadataStatus :: Maybe Text,
    transformMetadataFailureReason :: Maybe Text,
    transformMetadataStats :: Maybe TransformStats
  }
  deriving stock (Eq, Show)

instance FromJSON TransformMetadata where
  parseJSON = withObject "TransformMetadata" $ \v -> do
    transformMetadataContinuousStats <- v .:? "continuous_stats"
    transformMetadataTransformId <- v .:? "transform_id"
    transformMetadataLastUpdatedAt <- v .:? "last_updated_at"
    transformMetadataStatus <- v .:? "status"
    transformMetadataFailureReason <- v .:? "failure_reason"
    transformMetadataStats <- v .:? "stats"
    pure TransformMetadata {..}

instance ToJSON TransformMetadata where
  toJSON TransformMetadata {..} =
    omitNulls
      [ "continuous_stats" .= transformMetadataContinuousStats,
        "transform_id" .= transformMetadataTransformId,
        "last_updated_at" .= transformMetadataLastUpdatedAt,
        "status" .= transformMetadataStatus,
        "failure_reason" .= transformMetadataFailureReason,
        "stats" .= transformMetadataStats
      ]

-- | One value of the @_explain@ response. The plugin returns a top-level
-- object keyed by transform_id whose value combines the @metadata_id@ of
-- the transform's metadata document with the @transform_metadata@
-- sub-object. The metadata sub-object is 'Maybe' because the plugin
-- omits it on a freshly-created transform that has not yet run.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
data TransformExplain = TransformExplain
  { transformExplainMetadataId :: Maybe Text,
    transformExplainTransformMetadata :: Maybe TransformMetadata
  }
  deriving stock (Eq, Show)

instance FromJSON TransformExplain where
  parseJSON = withObject "TransformExplain" $ \v -> do
    transformExplainMetadataId <- v .:? "metadata_id"
    transformExplainTransformMetadata <- v .:? "transform_metadata"
    pure TransformExplain {..}

instance ToJSON TransformExplain where
  toJSON TransformExplain {..} =
    omitNulls
      [ "metadata_id" .= transformExplainMetadataId,
        "transform_metadata" .= transformExplainTransformMetadata
      ]

-- =========================================================================
-- Preview: POST /_plugins/_transform/_preview
-- =========================================================================

-- | Response body of @POST /_plugins/_transform/_preview@. Each entry
-- of @documents@ is a transformed row whose keys are derived from the
-- caller's @groups[].target_field@ names plus @aggregations@ keys. The
-- shape is wholly caller-driven, so the entries are carried as opaque
-- 'Value's.
-- See <https://docs.opensearch.org/2.18/im-plugin/index-transforms/transforms-apis/>
newtype PreviewTransformResponse = PreviewTransformResponse
  { previewTransformResponseDocuments :: [Value]
  }
  deriving stock (Eq, Show)

instance FromJSON PreviewTransformResponse where
  parseJSON = withObject "PreviewTransformResponse" $ \v -> do
    previewTransformResponseDocuments <- v .:? "documents" .!= []
    pure PreviewTransformResponse {..}

instance ToJSON PreviewTransformResponse where
  toJSON PreviewTransformResponse {..} =
    object ["documents" .= previewTransformResponseDocuments]

-- =========================================================================
-- Helpers
-- =========================================================================

-- | Render the known @(Key, Value)@ pairs of a group entry (omitting
-- 'Nothing' fields), then merge any surviving keys from the
-- per-group 'other' catch-all back in so an unknown forward-compat
-- field round-trips at its original key rather than under a
-- synthesised @other@ wrapper. Known fields take precedence over the
-- catch-all on key collision (a caller hand-building both sides
-- should not be able to end up with two values for one wire key).
-- 'Nothing' known fields are filtered out before the merge so they
-- don't leak as explicit @null@s alongside the catch-all payload
-- (mirroring 'omitNulls' semantics).
mergeOther :: Maybe Value -> [(Key, Value)] -> Value
mergeOther mOther knownPairs =
  case mOther of
    Nothing -> omitNulls knownPairs
    Just (Object otherKm) ->
      let knownKm = KM.fromList (filter (not . isNullValue . snd) knownPairs)
       in Object (KM.union knownKm otherKm)
    Just _otherVal ->
      -- An 'other' catch-all that is not an Object is unusual (the
      -- decoder only ever produces @Object v@). Emit the known fields
      -- (with nulls dropped) and drop the exotic 'other' value
      -- rather than guessing how to merge them.
      omitNulls knownPairs

-- | Predicate matching 'omitNulls''s @notNull@: 'Null' and the empty
-- array are filtered; everything else survives.
isNullValue :: Value -> Bool
isNullValue Null = True
isNullValue (Array a) = V.null a
isNullValue _ = False
