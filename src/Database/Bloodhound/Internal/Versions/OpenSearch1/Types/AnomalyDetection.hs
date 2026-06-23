{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch1.Types.AnomalyDetection
  ( DetectorId (..),
    PeriodUnit (..),
    periodUnitText,
    Period (..),
    WindowPeriod (..),
    FeatureAttribute (..),
    DetectorType (..),
    detectorTypeText,
    User (..),
    Detector (..),
    DetectorResponse (..),
    CreateDetectorResponse (..),
    GetDetectorResponse,
    PreviewRequest (..),
    FeatureData (..),
    Entity (..),
    AnomalyResult (..),
    PreviewResponse (..),
    RunDetectorRequest (..),
    RunDetectorResponse (..),
    -- | Update / Delete detector
    AnomalyShards (..),
    DeleteDetectorResponse (..),
    -- | Start / Stop detector job
    DetectorJobResponse (..),
    StartHistoricalJobRequest (..),
    -- | Validate detector
    ValidateDetectorMode (..),
    validateDetectorModeSegments,
    ValidateDetectorResponse (..),
    -- | Search envelope (detectors / results / tasks)
    AnomalySearchTotalRelation (..),
    AnomalySearchTotal (..),
    AnomalySearchHit (..),
    AnomalySearchResponse (..),
    anomalySearchResponseSources,
    SearchDetectorsResponse,
    SearchDetectorResultsResponse,
    SearchDetectorTasksResponse,
    -- | Profile / Stats
    DetectorProfileResponse (..),
    DetectorStatsResponse (..),
    -- | Top anomalies
    TopAnomaliesOrder (..),
    topAnomaliesOrderText,
    TopAnomaliesRequest (..),
    defaultTopAnomaliesRequest,
    TopAnomalyBucket (..),
    TopAnomaliesResponse (..),
  )
where

import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import Database.Bloodhound.Internal.Client.Doc (DocVersion)
import Database.Bloodhound.Internal.Utils.Imports

-- $schema
--
-- The OpenSearch Anomaly Detection (AD) plugin
-- (<https://docs.opensearch.org/latest/observing-your-data/ad/api/>)
-- detects anomalies in time-series data using Random Cut Forest (RCF). A
-- 'Detector' binds a name and a target index to one or more
-- 'FeatureAttribute's (aggregations the plugin evaluates each
-- 'detectionInterval'); the server persists it under
-- @.opendistro-anomaly-detection-state@ and returns a
-- 'CreateDetectorResponse' wrapping the persisted 'DetectorResponse' with
-- server-injected bookkeeping fields (@_id@, @_version@, @_seq_no@,
-- @_primary_term@, @shingle_size@, @schema_version@, @last_update_time@,
-- @user@, @detector_type@, @rules@, @recency_emphasis@, @history@).
--
-- We split the request shape ('Detector') from the response shape
-- ('DetectorResponse') so the request cannot accidentally carry
-- server-only fields, while the response still round-trips the full
-- server payload. This mirrors the 'ISMPolicyRequest' /
-- 'ISMPolicyResponse' split used for the ISM plugin.
--
-- The plugin is shipped with OpenSearch 1.0+; it is present (and
-- wire-compatible) on OS1, OS2 and OS3, hence this module is duplicated
-- across all three versions.
--
-- Doc ambiguities handled here deliberately:
--
-- * The @period.unit@ field is documented with only @"Minutes"@ in
--   examples. The plugin source also accepts @Hours@, @Seconds@, @Days@,
--   @Weeks@ and @Months@; we type 'PeriodUnit' as a closed enum with a
--   'PeriodUnitCustom' escape hatch so future additions surface as a
--   parsed value rather than a decode failure.
-- * The @detector_type@ field is server-derived from the presence of
--   @category_field@. The docs enumerate @"SINGLE_ENTITY"@ and
--   @"MULTI_ENTITY"@; we add 'DetectorTypeCustom' for forward
--   compatibility.
-- * The @rules@ array is server-injected as a default
--   @IGNORE_ANOMALY@ rule (observed in live responses) but is not
--   documented in the field table. We carry it as an opaque 'Value'
--   until the typed schema lands (tracked separately).
-- * The @_run@ endpoint (legacy, present since 1.0; the current docs
--   describe only @_start@) returns numeric fields encoded as the JSON
--   string @"NaN"@ when no anomaly has been classified yet. JSON has no
--   @NaN@ literal, so the plugin serializes it as a string; the
--   'parseRunResultDouble' decoder accepts both shapes and maps @NaN@ /
--   @Infinity@ to 'Nothing' (no meaningful value).

-- | Identifies an anomaly detector in the
-- @\/_plugins\/_anomaly_detection\/detectors\/{id}@ URL path. Wraps
-- 'Text' so it round-trips through JSON as a bare string but is distinct
-- at the Haskell type level.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/>
newtype DetectorId = DetectorId {unDetectorId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | The @period.unit@ enum documented at
-- <https://docs.opensearch.org/latest/observing-your-data/ad/api/#create-anomaly-detector>.
-- The docs only show @"Minutes"@ in examples; the plugin source accepts
-- a handful of additional values, all enumerated here. Unknown values
-- (forward compatibility) parse as 'PeriodUnitCustom'.
data PeriodUnit
  = PeriodUnitMinutes
  | PeriodUnitHours
  | PeriodUnitSeconds
  | PeriodUnitDays
  | PeriodUnitWeeks
  | PeriodUnitMonths
  | PeriodUnitCustom Text
  deriving stock (Eq, Show)

-- | The wire string for a 'PeriodUnit' — the same mapping the 'ToJSON'
-- \/ 'FromJSON' instances use, exposed as plain 'Text' for callers that
-- need the wire string without going through a 'Data.Aeson.Value'.
periodUnitText :: PeriodUnit -> Text
periodUnitText = \case
  PeriodUnitMinutes -> "Minutes"
  PeriodUnitHours -> "Hours"
  PeriodUnitSeconds -> "Seconds"
  PeriodUnitDays -> "Days"
  PeriodUnitWeeks -> "Weeks"
  PeriodUnitMonths -> "Months"
  PeriodUnitCustom t -> t

instance ToJSON PeriodUnit where
  toJSON = toJSON . periodUnitText

instance FromJSON PeriodUnit where
  parseJSON = withText "PeriodUnit" $ \case
    "Minutes" -> pure PeriodUnitMinutes
    "Hours" -> pure PeriodUnitHours
    "Seconds" -> pure PeriodUnitSeconds
    "Days" -> pure PeriodUnitDays
    "Weeks" -> pure PeriodUnitWeeks
    "Months" -> pure PeriodUnitMonths
    other -> pure (PeriodUnitCustom other)

-- | The inner @{interval, unit}@ object shared by 'WindowPeriod'. The
-- @interval@ is a positive integer; @unit@ names the time unit.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#create-anomaly-detector>
data Period = Period
  { periodInterval :: Int,
    periodUnit :: PeriodUnit
  }
  deriving stock (Eq, Show)

instance FromJSON Period where
  parseJSON = withObject "Period" $ \v -> do
    periodInterval <- v .: "interval"
    periodUnit <- v .: "unit"
    pure Period {..}

instance ToJSON Period where
  toJSON Period {..} =
    object
      [ "interval" .= periodInterval,
        "unit" .= periodUnit
      ]

-- | The wrapper @{period: {interval, unit}}@ used by both
-- @detection_interval@ and @window_delay@. Distinct from 'Period' so the
-- two levels cannot be confused at the call site.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#create-anomaly-detector>
newtype WindowPeriod = WindowPeriod {windowPeriodPeriod :: Period}
  deriving stock (Eq, Show)

instance FromJSON WindowPeriod where
  parseJSON = withObject "WindowPeriod" $ \v ->
    WindowPeriod <$> v .: "period"

instance ToJSON WindowPeriod where
  toJSON WindowPeriod {..} =
    object ["period" .= windowPeriodPeriod]

-- | A feature attribute: a named aggregation the plugin evaluates each
-- detection interval. The request shape omits @feature_id@ (the server
-- generates one); the response shape fills it in via 'featureAttributeId'.
-- @aggregation_query@ is an arbitrary OpenSearch aggregations DSL body,
-- so it is carried as an opaque 'Value' (the same approach the ISM
-- module takes for untyped DSL fragments).
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#create-anomaly-detector>
data FeatureAttribute = FeatureAttribute
  { featureAttributeId :: Maybe Text,
    featureAttributeName :: Text,
    featureAttributeEnabled :: Bool,
    featureAttributeAggregationQuery :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON FeatureAttribute where
  parseJSON = withObject "FeatureAttribute" $ \v -> do
    featureAttributeId <- v .:? "feature_id"
    featureAttributeName <- v .: "feature_name"
    featureAttributeEnabled <- v .:? "feature_enabled" .!= True
    featureAttributeAggregationQuery <- v .: "aggregation_query"
    pure FeatureAttribute {..}

instance ToJSON FeatureAttribute where
  toJSON FeatureAttribute {..} =
    omitNulls
      [ "feature_id" .= featureAttributeId,
        "feature_name" .= featureAttributeName,
        "feature_enabled" .= featureAttributeEnabled,
        "aggregation_query" .= featureAttributeAggregationQuery
      ]

-- | The @detector_type@ enum. The docs enumerate @"SINGLE_ENTITY"@ (no
-- @category_field@ set) and @"MULTI_ENTITY"@ (@category_field@ set);
-- unknown values parse as 'DetectorTypeCustom' so future plugin
-- releases surface as a parsed value rather than a decode failure.
-- The field is server-derived; callers never need to construct it.
data DetectorType
  = DetectorTypeSingleEntity
  | DetectorTypeMultiEntity
  | DetectorTypeCustom Text
  deriving stock (Eq, Show)

-- | The wire string for a 'DetectorType' — the same mapping the
-- 'ToJSON' \/ 'FromJSON' instances use.
detectorTypeText :: DetectorType -> Text
detectorTypeText = \case
  DetectorTypeSingleEntity -> "SINGLE_ENTITY"
  DetectorTypeMultiEntity -> "MULTI_ENTITY"
  DetectorTypeCustom t -> t

instance ToJSON DetectorType where
  toJSON = toJSON . detectorTypeText

instance FromJSON DetectorType where
  parseJSON = withText "DetectorType" $ \case
    "SINGLE_ENTITY" -> pure DetectorTypeSingleEntity
    "MULTI_ENTITY" -> pure DetectorTypeMultiEntity
    other -> pure (DetectorTypeCustom other)

-- | The server-injected @user@ object carried on every detector
-- response. The plugin populates it from the authenticated caller; the
-- request never supplies it. All fields are 'Maybe' because the plugin
-- docs do not enumerate which subsets may be absent for non-admin
-- callers or internal users.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#get-detector>
data User = User
  { userName :: Maybe Text,
    userBackendRoles :: Maybe [Text],
    userRoles :: Maybe [Text],
    userCustomAttributeNames :: Maybe [Value],
    userUserRequestedTenant :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON User where
  parseJSON = withObject "User" $ \v -> do
    userName <- v .:? "name"
    userBackendRoles <- v .:? "backend_roles"
    userRoles <- v .:? "roles"
    userCustomAttributeNames <- v .:? "custom_attribute_names"
    userUserRequestedTenant <- v .:? "user_requested_tenant"
    pure User {..}

instance ToJSON User where
  toJSON User {..} =
    omitNulls
      [ "name" .= userName,
        "backend_roles" .= userBackendRoles,
        "roles" .= userRoles,
        "custom_attribute_names" .= userCustomAttributeNames,
        "user_requested_tenant" .= userUserRequestedTenant
      ]

-- $detectorSchema
--
-- The 'Detector' request body carries the user-supplied fields the
-- server needs to create or update an anomaly detector. Server-only
-- fields (@shingle_size@, @schema_version@, @last_update_time@, @user@,
-- @detector_type@, @rules@, @recency_emphasis@, @history@) are
-- deliberately absent — including them would invite callers to send
-- values the server ignores or rejects. They appear on the
-- 'DetectorResponse' round-trip shape.

-- | The request body for @POST /_plugins/_anomaly_detection/detectors@.
-- Required fields: @name@, @time_field@, @indices@,
-- @feature_attributes@, @detection_interval@. Everything else is
-- optional and omitted on the wire when 'Nothing'.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#create-anomaly-detector>
data Detector = Detector
  { detectorName :: Text,
    detectorDescription :: Maybe Text,
    detectorTimeField :: Text,
    detectorIndices :: [Text],
    detectorFeatureAttributes :: [FeatureAttribute],
    detectorFilterQuery :: Maybe Value,
    detectorDetectionInterval :: WindowPeriod,
    detectorWindowDelay :: Maybe WindowPeriod,
    detectorCategoryField :: Maybe [Text],
    detectorResultIndex :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON Detector where
  parseJSON = withObject "Detector" $ \v -> do
    detectorName <- v .: "name"
    detectorDescription <- v .:? "description"
    detectorTimeField <- v .: "time_field"
    detectorIndices <- v .:? "indices" .!= []
    detectorFeatureAttributes <- v .:? "feature_attributes" .!= []
    detectorFilterQuery <- v .:? "filter_query"
    detectorDetectionInterval <- v .: "detection_interval"
    detectorWindowDelay <- v .:? "window_delay"
    detectorCategoryField <- v .:? "category_field"
    detectorResultIndex <- v .:? "result_index"
    pure Detector {..}

instance ToJSON Detector where
  toJSON Detector {..} =
    omitNulls
      [ "name" .= detectorName,
        "description" .= detectorDescription,
        "time_field" .= detectorTimeField,
        "indices" .= detectorIndices,
        "feature_attributes" .= detectorFeatureAttributes,
        "filter_query" .= detectorFilterQuery,
        "detection_interval" .= detectorDetectionInterval,
        "window_delay" .= detectorWindowDelay,
        "category_field" .= detectorCategoryField,
        "result_index" .= detectorResultIndex
      ]

-- | The persisted detector shape returned in responses (the inner
-- @anomaly_detector@ object of a 'CreateDetectorResponse' /
-- 'GetDetectorResponse' / 'PreviewResponse'). Carries the full
-- 'Detector' body alongside server-injected bookkeeping fields. The
-- round-trip preserves everything the server sent, so a Get → Update
-- cycle does not lose data the caller never set.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#create-anomaly-detector>
data DetectorResponse = DetectorResponse
  { detectorResponseName :: Text,
    detectorResponseDescription :: Maybe Text,
    detectorResponseTimeField :: Text,
    detectorResponseIndices :: [Text],
    detectorResponseFilterQuery :: Maybe Value,
    detectorResponseDetectionInterval :: WindowPeriod,
    detectorResponseWindowDelay :: Maybe WindowPeriod,
    detectorResponseShingleSize :: Maybe Int,
    detectorResponseSchemaVersion :: Maybe Int,
    detectorResponseFeatureAttributes :: [FeatureAttribute],
    detectorResponseLastUpdateTime :: Maybe Integer,
    detectorResponseUser :: Maybe User,
    detectorResponseDetectorType :: Maybe DetectorType,
    detectorResponseCategoryField :: Maybe [Text],
    detectorResponseResultIndex :: Maybe Text,
    -- Server-injected bookkeeping the docs do not enumerate but live
    -- responses carry. Typed as 'Value' / 'Int' until a follow-up
    -- promotes them (see module docs).
    detectorResponseRecencyEmphasis :: Maybe Int,
    detectorResponseHistory :: Maybe Int,
    detectorResponseRules :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON DetectorResponse where
  parseJSON = withObject "DetectorResponse" $ \v -> do
    detectorResponseName <- v .: "name"
    detectorResponseDescription <- v .:? "description"
    detectorResponseTimeField <- v .: "time_field"
    detectorResponseIndices <- v .:? "indices" .!= []
    detectorResponseFilterQuery <- v .:? "filter_query"
    detectorResponseDetectionInterval <- v .: "detection_interval"
    detectorResponseWindowDelay <- v .:? "window_delay"
    detectorResponseShingleSize <- v .:? "shingle_size"
    detectorResponseSchemaVersion <- v .:? "schema_version"
    detectorResponseFeatureAttributes <- v .:? "feature_attributes" .!= []
    detectorResponseLastUpdateTime <- v .:? "last_update_time"
    detectorResponseUser <- v .:? "user"
    detectorResponseDetectorType <- v .:? "detector_type"
    detectorResponseCategoryField <- v .:? "category_field"
    detectorResponseResultIndex <- v .:? "result_index"
    detectorResponseRecencyEmphasis <- v .:? "recency_emphasis"
    detectorResponseHistory <- v .:? "history"
    detectorResponseRules <- v .:? "rules"
    pure DetectorResponse {..}

instance ToJSON DetectorResponse where
  toJSON DetectorResponse {..} =
    omitNulls
      [ "name" .= detectorResponseName,
        "description" .= detectorResponseDescription,
        "time_field" .= detectorResponseTimeField,
        "indices" .= detectorResponseIndices,
        "filter_query" .= detectorResponseFilterQuery,
        "detection_interval" .= detectorResponseDetectionInterval,
        "window_delay" .= detectorResponseWindowDelay,
        "shingle_size" .= detectorResponseShingleSize,
        "schema_version" .= detectorResponseSchemaVersion,
        "feature_attributes" .= detectorResponseFeatureAttributes,
        "last_update_time" .= detectorResponseLastUpdateTime,
        "user" .= detectorResponseUser,
        "detector_type" .= detectorResponseDetectorType,
        "category_field" .= detectorResponseCategoryField,
        "result_index" .= detectorResponseResultIndex,
        "recency_emphasis" .= detectorResponseRecencyEmphasis,
        "history" .= detectorResponseHistory,
        "rules" .= detectorResponseRules
      ]

-- | Response body of @POST /_plugins/_anomaly_detection/detectors@. The
-- server wraps the persisted 'DetectorResponse' in a document-write
-- envelope (@_id@, @_version@, @_primary_term@, @_seq_no@) — the same
-- shape OpenSearch uses for any persisted document.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#create-anomaly-detector>
data CreateDetectorResponse = CreateDetectorResponse
  { createDetectorResponseId :: Text,
    createDetectorResponseVersion :: DocVersion,
    createDetectorResponsePrimaryTerm :: Int,
    createDetectorResponseSeqNo :: Int,
    createDetectorResponseDetector :: DetectorResponse
  }
  deriving stock (Eq, Show)

instance FromJSON CreateDetectorResponse where
  parseJSON = withObject "CreateDetectorResponse" $ \v -> do
    createDetectorResponseId <- v .: "_id"
    createDetectorResponseVersion <- v .: "_version"
    createDetectorResponsePrimaryTerm <- v .: "_primary_term"
    createDetectorResponseSeqNo <- v .: "_seq_no"
    createDetectorResponseDetector <- v .: "anomaly_detector"
    pure CreateDetectorResponse {..}

instance ToJSON CreateDetectorResponse where
  toJSON CreateDetectorResponse {..} =
    object
      [ "_id" .= createDetectorResponseId,
        "_version" .= createDetectorResponseVersion,
        "_primary_term" .= createDetectorResponsePrimaryTerm,
        "_seq_no" .= createDetectorResponseSeqNo,
        "anomaly_detector" .= createDetectorResponseDetector
      ]

-- | Response body of @GET /_plugins/_anomaly_detection/detectors/{id}@.
-- Structurally identical to 'CreateDetectorResponse' (same envelope
-- around the same inner 'DetectorResponse'); kept as a type alias
-- rather than a duplicate so the two cannot drift apart.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#get-detector>
type GetDetectorResponse = CreateDetectorResponse

-- =========================================================================
-- Preview endpoint: POST /_plugins/_anomaly_detection/detectors/{id}/_preview
-- =========================================================================

-- | Request body for @POST /_plugins/_anomaly_detection/detectors/{id}/_preview@.
-- The two fields @period_start@ and @period_end@ are epoch-ms
-- timestamps bracketing the historical window the plugin should
-- re-analyze. The plugin requires both (a missing value yields HTTP 400
-- with @Must set both period start and end date with epoch of
-- milliseconds@).
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#preview-detector>
data PreviewRequest = PreviewRequest
  { previewRequestPeriodStart :: Integer,
    previewRequestPeriodEnd :: Integer
  }
  deriving stock (Eq, Show)

instance FromJSON PreviewRequest where
  parseJSON = withObject "PreviewRequest" $ \v -> do
    previewRequestPeriodStart <- v .: "period_start"
    previewRequestPeriodEnd <- v .: "period_end"
    pure PreviewRequest {..}

instance ToJSON PreviewRequest where
  toJSON PreviewRequest {..} =
    object
      [ "period_start" .= previewRequestPeriodStart,
        "period_end" .= previewRequestPeriodEnd
      ]

-- | One entry in the @feature_data@ array of an 'AnomalyResult'. The
-- @feature_id@ echoes the corresponding 'FeatureAttribute' identifier;
-- @data@ is the observed feature value for the window. Both come back
-- as @0@ in fresh / sparse fixtures, so they are 'Maybe' for safety.
data FeatureData = FeatureData
  { featureDataFeatureId :: Maybe Text,
    featureDataFeatureName :: Text,
    featureDataData :: Maybe Double
  }
  deriving stock (Eq, Show)

instance FromJSON FeatureData where
  parseJSON = withObject "FeatureData" $ \v -> do
    featureDataFeatureId <- v .:? "feature_id"
    featureDataFeatureName <- v .: "feature_name"
    featureDataData <- v .:? "data"
    pure FeatureData {..}

instance ToJSON FeatureData where
  toJSON FeatureData {..} =
    omitNulls
      [ "feature_id" .= featureDataFeatureId,
        "feature_name" .= featureDataFeatureName,
        "data" .= featureDataData
      ]

-- | One entry in the @entity@ array of a multi-entity 'AnomalyResult'.
-- The plugin emits @entity@ only when the detector was created with a
-- @category_field@; each entry names the categorical dimension
-- (@name@) and the value the anomaly was graded against (@value@).
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#preview-detector>
data Entity = Entity
  { entityName :: Text,
    entityValue :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON Entity where
  parseJSON = withObject "Entity" $ \v -> do
    entityName <- v .: "name"
    entityValue <- v .: "value"
    pure Entity {..}

instance ToJSON Entity where
  toJSON Entity {..} =
    object
      [ "name" .= entityName,
        "value" .= entityValue
      ]

-- | One entry in the @anomaly_result@ array of a 'PreviewResponse'.
-- Every field is 'Maybe' or has a sensible empty default because the
-- plugin emits a sparse shape early in training (zero @anomaly_grade@,
-- zero @confidence@, empty @feature_data@) and a fuller shape once the
-- model has converged.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#preview-detector>
data AnomalyResult = AnomalyResult
  { anomalyResultDetectorId :: Maybe Text,
    anomalyResultDataStartTime :: Integer,
    anomalyResultDataEndTime :: Integer,
    anomalyResultSchemaVersion :: Maybe Int,
    anomalyResultFeatureData :: [FeatureData],
    anomalyResultAnomalyGrade :: Maybe Double,
    anomalyResultConfidence :: Maybe Double,
    anomalyResultEntity :: Maybe [Entity],
    anomalyResultUser :: Maybe User
  }
  deriving stock (Eq, Show)

instance FromJSON AnomalyResult where
  parseJSON = withObject "AnomalyResult" $ \v -> do
    anomalyResultDetectorId <- v .:? "detector_id"
    anomalyResultDataStartTime <- v .: "data_start_time"
    anomalyResultDataEndTime <- v .: "data_end_time"
    anomalyResultSchemaVersion <- v .:? "schema_version"
    anomalyResultFeatureData <- v .:? "feature_data" .!= []
    anomalyResultAnomalyGrade <- v .:? "anomaly_grade"
    anomalyResultConfidence <- v .:? "confidence"
    anomalyResultEntity <- v .:? "entity"
    anomalyResultUser <- v .:? "user"
    pure AnomalyResult {..}

instance ToJSON AnomalyResult where
  toJSON AnomalyResult {..} =
    omitNulls
      [ "detector_id" .= anomalyResultDetectorId,
        "data_start_time" .= anomalyResultDataStartTime,
        "data_end_time" .= anomalyResultDataEndTime,
        "schema_version" .= anomalyResultSchemaVersion,
        "feature_data" .= anomalyResultFeatureData,
        "anomaly_grade" .= anomalyResultAnomalyGrade,
        "confidence" .= anomalyResultConfidence,
        "entity" .= anomalyResultEntity,
        "user" .= anomalyResultUser
      ]

-- | Response body of @_preview@: an @anomaly_result@ array plus the
-- detector snapshot the plugin graded against (the same
-- 'DetectorResponse' shape returned by create / get).
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#preview-detector>
data PreviewResponse = PreviewResponse
  { previewResponseAnomalyResult :: [AnomalyResult],
    previewResponseAnomalyDetector :: DetectorResponse
  }
  deriving stock (Eq, Show)

instance FromJSON PreviewResponse where
  parseJSON = withObject "PreviewResponse" $ \v -> do
    previewResponseAnomalyResult <- v .:? "anomaly_result" .!= []
    previewResponseAnomalyDetector <- v .: "anomaly_detector"
    pure PreviewResponse {..}

instance ToJSON PreviewResponse where
  toJSON PreviewResponse {..} =
    object
      [ "anomaly_result" .= previewResponseAnomalyResult,
        "anomaly_detector" .= previewResponseAnomalyDetector
      ]

-- =========================================================================
-- Run endpoint: POST /_plugins/_anomaly_detection/detectors/{id}/_run
-- =========================================================================

-- | Request body for @POST /_plugins/_anomaly_detection/detectors/{id}/_run@.
-- Like 'PreviewRequest', both @period_start@ and @period_end@ are
-- required epoch-ms timestamps; the server rejects a missing pair with
-- HTTP 400.
data RunDetectorRequest = RunDetectorRequest
  { runDetectorRequestPeriodStart :: Integer,
    runDetectorRequestPeriodEnd :: Integer
  }
  deriving stock (Eq, Show)

instance FromJSON RunDetectorRequest where
  parseJSON = withObject "RunDetectorRequest" $ \v -> do
    runDetectorRequestPeriodStart <- v .: "period_start"
    runDetectorRequestPeriodEnd <- v .: "period_end"
    pure RunDetectorRequest {..}

instance ToJSON RunDetectorRequest where
  toJSON RunDetectorRequest {..} =
    object
      [ "period_start" .= runDetectorRequestPeriodStart,
        "period_end" .= runDetectorRequestPeriodEnd
      ]

-- | Response body of @_run@. The legacy @_run@ endpoint (present since
-- OS 1.0; the current docs describe only the sibling @_start@) returns
-- the most-recent grade for the requested window. Numeric fields
-- (@anomalyGrade@, @confidence@, @anomalyScore@, @threshold@) are sent
-- as JSON numbers when the plugin has a value and as the JSON string
-- @"NaN"@ otherwise — JSON has no NaN literal, so the plugin emits the
-- string. The parser used here accepts both shapes and maps @NaN@ to
-- 'Nothing', so the Haskell surface stays total. The remaining fields
-- are opaque ('Value') or 'Maybe' because the docs do not enumerate
-- them; we round-trip them losslessly.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/>
data RunDetectorResponse = RunDetectorResponse
  { runDetectorResponseAnomalyGrade :: Maybe Double,
    runDetectorResponseConfidence :: Maybe Double,
    runDetectorResponseAnomalyScore :: Maybe Double,
    runDetectorResponseError :: Maybe Text,
    runDetectorResponseFeatures :: [Value],
    runDetectorResponseRcfTotalUpdates :: Maybe Int,
    runDetectorResponseDetectorIntervalInMinutes :: Maybe Int,
    runDetectorResponseRelativeIndex :: Maybe Int,
    runDetectorResponseRelevantAttribution :: Maybe Value,
    runDetectorResponsePastValues :: Maybe Value,
    runDetectorResponseExpectedValuesList :: Maybe Value,
    runDetectorResponseLikelihoodOfValues :: Maybe Value,
    runDetectorResponseThreshold :: Maybe Double,
    runDetectorResponseTaskId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON RunDetectorResponse where
  parseJSON = withObject "RunDetectorResponse" $ \v -> do
    runDetectorResponseAnomalyGrade <- parseRunResultDouble v "anomalyGrade"
    runDetectorResponseConfidence <- parseRunResultDouble v "confidence"
    runDetectorResponseAnomalyScore <- parseRunResultDouble v "anomalyScore"
    runDetectorResponseError <- v .:? "error"
    runDetectorResponseFeatures <- v .:? "features" .!= []
    runDetectorResponseRcfTotalUpdates <- parseRunResultInt v "rcfTotalUpdates"
    runDetectorResponseDetectorIntervalInMinutes <- v .:? "detectorIntervalInMinutes"
    runDetectorResponseRelativeIndex <- parseRunResultInt v "relativeIndex"
    runDetectorResponseRelevantAttribution <- v .:? "relevantAttribution"
    runDetectorResponsePastValues <- v .:? "pastValues"
    runDetectorResponseExpectedValuesList <- v .:? "expectedValuesList"
    runDetectorResponseLikelihoodOfValues <- v .:? "likelihoodOfValues"
    runDetectorResponseThreshold <- parseRunResultDouble v "threshold"
    runDetectorResponseTaskId <- v .:? "task_id"
    pure RunDetectorResponse {..}

instance ToJSON RunDetectorResponse where
  toJSON RunDetectorResponse {..} =
    omitNulls
      [ "anomalyGrade" .= runDetectorResponseAnomalyGrade,
        "confidence" .= runDetectorResponseConfidence,
        "anomalyScore" .= runDetectorResponseAnomalyScore,
        "error" .= runDetectorResponseError,
        "features" .= runDetectorResponseFeatures,
        "rcfTotalUpdates" .= runDetectorResponseRcfTotalUpdates,
        "detectorIntervalInMinutes" .= runDetectorResponseDetectorIntervalInMinutes,
        "relativeIndex" .= runDetectorResponseRelativeIndex,
        "relevantAttribution" .= runDetectorResponseRelevantAttribution,
        "pastValues" .= runDetectorResponsePastValues,
        "expectedValuesList" .= runDetectorResponseExpectedValuesList,
        "likelihoodOfValues" .= runDetectorResponseLikelihoodOfValues,
        "threshold" .= runDetectorResponseThreshold,
        "task_id" .= runDetectorResponseTaskId
      ]

-- $runResultHelpers
--
-- The @_run@ endpoint serializes doubles as JSON numbers when the plugin
-- has a value, and as the JSON string @"NaN"@ when it does not (JSON has
-- no @NaN@ literal, so the plugin emits the string). 'parseRunResultDouble'
-- accepts both shapes; a numeric value parses to 'Just' that value, a
-- @NaN@ \/ @Infinity@ \/ @-Infinity@ string parses to 'Nothing' (no
-- meaningful value), and any other string fails the parse — keeping the
-- surface total without hiding decode errors behind a silent default.

-- | Decode a 'Maybe Double' from a JSON value that may be either a
-- number or one of the strings @NaN@, @Infinity@, @-Infinity@. Missing
-- keys and @null@ both parse to 'Nothing'. Used by 'RunDetectorResponse'.
parseRunResultDouble :: Object -> Key -> Parser (Maybe Double)
parseRunResultDouble o k = case KM.lookup k o of
  Nothing -> pure Nothing
  Just Null -> pure Nothing
  Just (String s)
    | s == "NaN" -> pure Nothing
    | s == "Infinity" -> pure Nothing
    | s == "-Infinity" -> pure Nothing
    | otherwise -> case readMay (T.unpack s) of
        Just d -> pure (Just d)
        Nothing -> fail ("parseRunResultDouble: unexpected string " <> T.unpack s)
  Just v -> Just <$> parseJSON v

-- | Decode a 'Maybe Int' from a JSON value that may be a number, @null@,
-- or one of the strings @NaN@ \/ @Infinity@ \/ @-Infinity@ (the plugin
-- sometimes emits these for integer fields too).
parseRunResultInt :: Object -> Key -> Parser (Maybe Int)
parseRunResultInt o k = case KM.lookup k o of
  Nothing -> pure Nothing
  Just Null -> pure Nothing
  Just (String "NaN") -> pure Nothing
  Just (String "Infinity") -> pure Nothing
  Just (String "-Infinity") -> pure Nothing
  Just v -> Just <$> parseJSON v

-- =========================================================================
-- Update / Delete detector
-- =========================================================================

-- | The standard @{total, successful, skipped, failed}@ shard-report
-- sub-object carried by AD delete and search responses. Defined locally
-- (mirroring the 'AlertingShards' pattern) rather than borrowing a
-- Common type, to keep the AD module self-contained.
data AnomalyShards = AnomalyShards
  { anomalyShardsTotal :: Int,
    anomalyShardsSuccessful :: Int,
    anomalyShardsSkipped :: Int,
    anomalyShardsFailed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON AnomalyShards where
  parseJSON = withObject "AnomalyShards" $ \v ->
    AnomalyShards
      <$> v .:? "total" .!= 0
      <*> v .:? "successful" .!= 0
      <*> v .:? "skipped" .!= 0
      <*> v .:? "failed" .!= 0

instance ToJSON AnomalyShards where
  toJSON AnomalyShards {..} =
    object
      [ "total" .= anomalyShardsTotal,
        "successful" .= anomalyShardsSuccessful,
        "skipped" .= anomalyShardsSkipped,
        "failed" .= anomalyShardsFailed
      ]

-- | Response body of @DELETE /_plugins/_anomaly_detection/detectors/{id}@.
-- The AD delete endpoint returns the bare Elasticsearch delete-document
-- envelope (@_index@, @_id@, @_version@, @result@, @forced_refresh@,
-- @_shards@, @_seq_no@, @_primary_term@) — NOT an @{acknowledged: true}@
-- ack, so an 'Acknowledged' decoder would raise 'EsProtocolException' at
-- runtime. Modelled verbatim, mirroring the Alerting 'DeleteMonitorResponse'
-- and Security Analytics 'DeleteSADetectorResponse' precedent.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#delete-detector>
data DeleteDetectorResponse = DeleteDetectorResponse
  { deleteDetectorResponseIndex :: Text,
    deleteDetectorResponseId :: Text,
    deleteDetectorResponseVersion :: Int,
    deleteDetectorResponseResult :: Text,
    deleteDetectorResponseForcedRefresh :: Bool,
    deleteDetectorResponseShards :: AnomalyShards,
    deleteDetectorResponseSeqNo :: Int,
    deleteDetectorResponsePrimaryTerm :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON DeleteDetectorResponse where
  parseJSON = withObject "DeleteDetectorResponse" $ \v ->
    DeleteDetectorResponse
      <$> v .: "_index"
      <*> v .: "_id"
      <*> v .: "_version"
      <*> v .: "result"
      <*> v .:? "forced_refresh" .!= False
      <*> v .: "_shards"
      <*> v .: "_seq_no"
      <*> v .: "_primary_term"

instance ToJSON DeleteDetectorResponse where
  toJSON DeleteDetectorResponse {..} =
    object
      [ "_index" .= deleteDetectorResponseIndex,
        "_id" .= deleteDetectorResponseId,
        "_version" .= deleteDetectorResponseVersion,
        "result" .= deleteDetectorResponseResult,
        "forced_refresh" .= deleteDetectorResponseForcedRefresh,
        "_shards" .= deleteDetectorResponseShards,
        "_seq_no" .= deleteDetectorResponseSeqNo,
        "_primary_term" .= deleteDetectorResponsePrimaryTerm
      ]

-- =========================================================================
-- Start / Stop detector job
-- =========================================================================

-- | Response body of the Start / Stop detector-job endpoints
-- (@POST .../{id}/_start@ and @POST .../{id}/_stop@). A tiny document-write
-- envelope carrying @_id@ (the detector id for real-time jobs, a random
-- task UUID for historical jobs), @_version@, @_seq_no@, @_primary_term@.
-- The Stop endpoint returns all-zeros for the three numeric fields.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/>
data DetectorJobResponse = DetectorJobResponse
  { detectorJobResponseId :: Text,
    detectorJobResponseVersion :: Int,
    detectorJobResponseSeqNo :: Int,
    detectorJobResponsePrimaryTerm :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON DetectorJobResponse where
  parseJSON = withObject "DetectorJobResponse" $ \v ->
    DetectorJobResponse
      <$> v .: "_id"
      <*> v .: "_version"
      <*> v .: "_seq_no"
      <*> v .: "_primary_term"

instance ToJSON DetectorJobResponse where
  toJSON DetectorJobResponse {..} =
    object
      [ "_id" .= detectorJobResponseId,
        "_version" .= detectorJobResponseVersion,
        "_seq_no" .= detectorJobResponseSeqNo,
        "_primary_term" .= detectorJobResponsePrimaryTerm
      ]

-- | Optional request body for 'startDetectorJob' in historical mode. Both
-- @start_time@ and @end_time@ are epoch-ms timestamps bracketing the
-- historical window; the server rejects a missing pair with HTTP 400. For
-- real-time start, pass 'Nothing' (empty body).
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#start-detector-jobs>
data StartHistoricalJobRequest = StartHistoricalJobRequest
  { startHistoricalJobRequestStartTime :: Integer,
    startHistoricalJobRequestEndTime :: Integer
  }
  deriving stock (Eq, Show)

instance ToJSON StartHistoricalJobRequest where
  toJSON StartHistoricalJobRequest {..} =
    object
      [ "start_time" .= startHistoricalJobRequestStartTime,
        "end_time" .= startHistoricalJobRequestEndTime
      ]

instance FromJSON StartHistoricalJobRequest where
  parseJSON = withObject "StartHistoricalJobRequest" $ \v ->
    StartHistoricalJobRequest
      <$> v .: "start_time"
      <*> v .: "end_time"

-- =========================================================================
-- Validate detector: POST /_plugins/_anomaly_detection/detectors/_validate[/mode]
-- =========================================================================

-- | Selects the validation mode (the trailing path segment). The bare
-- @\/_validate@ form is a server-side alias for @\/_validate\/detector@;
-- 'ValidateDetector' covers both. @\/_validate\/model@ validates against
-- source data and is advisory only.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#validate-detector>
data ValidateDetectorMode = ValidateDetector | ValidateModel
  deriving stock (Eq, Show)

-- | The trailing path segment(s) for 'ValidateDetectorMode' — empty for
-- the detector default (bare @\/_validate@), @["model"]@ for the model
-- advisory check.
validateDetectorModeSegments :: ValidateDetectorMode -> [Text]
validateDetectorModeSegments = \case
  ValidateDetector -> []
  ValidateModel -> ["model"]

-- | Response body of the validate endpoint. Variable by outcome: an empty
-- object @{}@ when no issues are found; @{"detector": {...}}@ for blocking
-- issues from @\/_validate\/detector@; @{"model": {...}}@ for advisory
-- issues from @\/_validate\/model@. Carried as an opaque aeson 'Value' so
-- every shape round-trips losslessly (the pragmatic-typing precedent used
-- for ML Commons @predict@).
newtype ValidateDetectorResponse = ValidateDetectorResponse
  { getValidateDetectorResponse :: Value
  }
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)

-- =========================================================================
-- Search envelope: detectors / results / tasks
-- =========================================================================

-- | The @hits.total.relation@ discriminator on an AD search response.
data AnomalySearchTotalRelation
  = AnomalySearchTotalRelationEq
  | AnomalySearchTotalRelationGe
  | AnomalySearchTotalRelationOther Text
  deriving stock (Eq, Show)

instance FromJSON AnomalySearchTotalRelation where
  parseJSON = withText "AnomalySearchTotalRelation" $ \case
    "eq" -> pure AnomalySearchTotalRelationEq
    "ge" -> pure AnomalySearchTotalRelationGe
    other -> pure (AnomalySearchTotalRelationOther other)

instance ToJSON AnomalySearchTotalRelation where
  toJSON = \case
    AnomalySearchTotalRelationEq -> "eq"
    AnomalySearchTotalRelationGe -> "ge"
    AnomalySearchTotalRelationOther t -> toJSON t

-- | The @hits.total@ sub-object on an AD search response
-- (@{value, relation}@).
data AnomalySearchTotal = AnomalySearchTotal
  { anomalySearchTotalValue :: Int,
    anomalySearchTotalRelation :: AnomalySearchTotalRelation
  }
  deriving stock (Eq, Show)

instance FromJSON AnomalySearchTotal where
  parseJSON = withObject "AnomalySearchTotal" $ \v ->
    AnomalySearchTotal
      <$> v .: "value"
      <*> v .: "relation"

instance ToJSON AnomalySearchTotal where
  toJSON AnomalySearchTotal {..} =
    object
      [ "value" .= anomalySearchTotalValue,
        "relation" .= anomalySearchTotalRelation
      ]

-- | A single hit in @hits.hits[]@ on an AD search response. The @_source@
-- is decoded as the @source@ type parameter: 'DetectorResponse' for the
-- detector-config index, 'Value' for the variable anomaly-result and task
-- records (pragmatic typing — the full schema lives in the separate AD
-- result-mapping doc page).
data AnomalySearchHit source = AnomalySearchHit
  { anomalySearchHitIndex :: Maybe Text,
    anomalySearchHitId :: Text,
    anomalySearchHitVersion :: Maybe Int,
    anomalySearchHitSeqNo :: Maybe Int,
    anomalySearchHitPrimaryTerm :: Maybe Int,
    anomalySearchHitScore :: Maybe Double,
    anomalySearchHitSource :: source
  }
  deriving stock (Eq, Show)

instance (FromJSON source) => FromJSON (AnomalySearchHit source) where
  parseJSON = withObject "AnomalySearchHit" $ \v ->
    AnomalySearchHit
      <$> v .:? "_index"
      <*> v .: "_id"
      <*> v .:? "_version"
      <*> v .:? "_seq_no"
      <*> v .:? "_primary_term"
      <*> v .:? "_score"
      <*> v .: "_source"

instance (ToJSON source) => ToJSON (AnomalySearchHit source) where
  toJSON AnomalySearchHit {..} =
    omitNulls
      [ "_index" .= anomalySearchHitIndex,
        "_id" .= anomalySearchHitId,
        "_version" .= anomalySearchHitVersion,
        "_seq_no" .= anomalySearchHitSeqNo,
        "_primary_term" .= anomalySearchHitPrimaryTerm,
        "_score" .= anomalySearchHitScore,
        "_source" .= anomalySearchHitSource
      ]

-- | The standard OpenSearch search-response envelope
-- (@took@, @timed_out@, @_shards@, @hits.total@, @hits.max_score@,
-- @hits.hits@) parametrised by the @_source@ type. Specialised by the AD
-- search endpoints:
--
-- * 'SearchDetectorsResponse' — @_source@ is a typed 'DetectorResponse'.
-- * 'SearchDetectorResultsResponse' / 'SearchDetectorTasksResponse' —
--   @_source@ is an opaque 'Value' (the anomaly-result and task records
--   carry many optional fields; the full mapping lives in a separate doc
--   page).
data AnomalySearchResponse source = AnomalySearchResponse
  { anomalySearchResponseTook :: Int,
    anomalySearchResponseTimedOut :: Bool,
    anomalySearchResponseShards :: AnomalyShards,
    anomalySearchResponseTotal :: AnomalySearchTotal,
    anomalySearchResponseMaxScore :: Maybe Double,
    anomalySearchResponseHits :: [AnomalySearchHit source]
  }
  deriving stock (Eq, Show)

instance (FromJSON source) => FromJSON (AnomalySearchResponse source) where
  parseJSON = withObject "AnomalySearchResponse" $ \v -> do
    hits <- v .: "hits"
    AnomalySearchResponse
      <$> v .: "took"
      <*> v .: "timed_out"
      <*> v .: "_shards"
      <*> hits .: "total"
      <*> hits .:? "max_score"
      <*> hits .:? "hits" .!= []

instance (ToJSON source) => ToJSON (AnomalySearchResponse source) where
  toJSON AnomalySearchResponse {..} =
    object
      [ "took" .= anomalySearchResponseTook,
        "timed_out" .= anomalySearchResponseTimedOut,
        "_shards" .= anomalySearchResponseShards,
        "hits"
          .= object
            [ "total" .= anomalySearchResponseTotal,
              "max_score" .= anomalySearchResponseMaxScore,
              "hits" .= anomalySearchResponseHits
            ]
      ]

-- | Project the @source@ values out of an 'AnomalySearchResponse'
-- (convenience for callers who only want the hits).
anomalySearchResponseSources :: AnomalySearchResponse source -> [source]
anomalySearchResponseSources = map anomalySearchHitSource . anomalySearchResponseHits

-- | Response of @POST /_plugins/_anomaly_detection/detectors/_search@ —
-- a search over the detector-config index. @_source@ is a typed
-- 'DetectorResponse'.
type SearchDetectorsResponse = AnomalySearchResponse DetectorResponse

-- | Response of @POST /_plugins/_anomaly_detection/detectors/results/_search@.
-- @_source@ is an opaque 'Value' (the anomaly-result record).
type SearchDetectorResultsResponse = AnomalySearchResponse Value

-- | Response of @POST /_plugins/_anomaly_detection/detectors/tasks/_search@.
-- @_source@ is an opaque 'Value' (the task record).
type SearchDetectorTasksResponse = AnomalySearchResponse Value

-- =========================================================================
-- Profile detector: GET /_plugins/_anomaly_detection/detectors/{id}/_profile[/types|?_all=true]
-- =========================================================================

-- | Response body of the profile endpoint. The shape varies widely by
-- requested profile kind (@_profile@, @_profile\/{type}@, @?_all=true@,
-- entity-filtered) and by detector kind (single-entity vs
-- high-cardinality); the docs enumerate many distinct sub-shapes.
-- Carried as an opaque aeson 'Value' so every variant round-trips
-- losslessly (pragmatic-typing precedent).
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#profile-detector>
newtype DetectorProfileResponse = DetectorProfileResponse
  { getDetectorProfileResponse :: Value
  }
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)

-- =========================================================================
-- Detector stats: GET /_plugins/_anomaly_detection/stats[/{stat}] etc.
-- =========================================================================

-- | Response body of the stats endpoint. The full form returns several
-- top-level index-status keys plus a @nodes@ map; the filtered forms
-- (@\/stats\/{stat}@, @\/{node_id}\/stats@) return only a subset.
-- Carried as an opaque aeson 'Value' (pragmatic-typing precedent) so the
-- variable top-level surface round-trips losslessly.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#get-stats>
newtype DetectorStatsResponse = DetectorStatsResponse
  { getDetectorStatsResponse :: Value
  }
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)

-- =========================================================================
-- Top anomalies: GET /_plugins/_anomaly_detection/detectors/{id}/results/_topAnomalies
-- =========================================================================

-- | The @order@ enum for 'TopAnomaliesRequest' — @severity@ (default) or
-- @occurrence@.
data TopAnomaliesOrder
  = TopAnomaliesOrderSeverity
  | TopAnomaliesOrderOccurrence
  deriving stock (Eq, Show)

-- | Wire string for a 'TopAnomaliesOrder'.
topAnomaliesOrderText :: TopAnomaliesOrder -> Text
topAnomaliesOrderText = \case
  TopAnomaliesOrderSeverity -> "severity"
  TopAnomaliesOrderOccurrence -> "occurrence"

instance ToJSON TopAnomaliesOrder where
  toJSON = toJSON . topAnomaliesOrderText

instance FromJSON TopAnomaliesOrder where
  parseJSON = withText "TopAnomaliesOrder" $ \case
    "severity" -> pure TopAnomaliesOrderSeverity
    "occurrence" -> pure TopAnomaliesOrderOccurrence
    other ->
      fail ("unknown TopAnomaliesOrder: " <> T.unpack other)

-- | Request body for the top-anomalies endpoint (sent with the GET).
-- @start_time_ms@ and @end_time_ms@ are required epoch-ms; the rest are
-- optional. 'Nothing' for @size@ leaves the server default (10, max
-- 10000); 'Nothing' for @category_field@ defaults to all detector
-- category fields; 'Nothing' for @task_id@ is only meaningful when the
-- request is historical (ignored otherwise).
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#get-top-anomaly-results>
data TopAnomaliesRequest = TopAnomaliesRequest
  { topAnomaliesRequestSize :: Maybe Int,
    topAnomaliesRequestCategoryField :: Maybe [Text],
    topAnomaliesRequestOrder :: Maybe TopAnomaliesOrder,
    topAnomaliesRequestTaskId :: Maybe Text,
    topAnomaliesRequestStartTimeMs :: Integer,
    topAnomaliesRequestEndTimeMs :: Integer
  }
  deriving stock (Eq, Show)

-- | The minimal 'TopAnomaliesRequest' carrying only the two required
-- epoch-ms timestamps; every optional field is 'Nothing' (server
-- defaults).
defaultTopAnomaliesRequest :: Integer -> Integer -> TopAnomaliesRequest
defaultTopAnomaliesRequest start end =
  TopAnomaliesRequest
    { topAnomaliesRequestSize = Nothing,
      topAnomaliesRequestCategoryField = Nothing,
      topAnomaliesRequestOrder = Nothing,
      topAnomaliesRequestTaskId = Nothing,
      topAnomaliesRequestStartTimeMs = start,
      topAnomaliesRequestEndTimeMs = end
    }

instance ToJSON TopAnomaliesRequest where
  toJSON TopAnomaliesRequest {..} =
    omitNulls
      [ "size" .= topAnomaliesRequestSize,
        "category_field" .= topAnomaliesRequestCategoryField,
        "order" .= topAnomaliesRequestOrder,
        "task_id" .= topAnomaliesRequestTaskId,
        "start_time_ms" .= topAnomaliesRequestStartTimeMs,
        "end_time_ms" .= topAnomaliesRequestEndTimeMs
      ]

instance FromJSON TopAnomaliesRequest where
  parseJSON = withObject "TopAnomaliesRequest" $ \v ->
    TopAnomaliesRequest
      <$> v .:? "size"
      <*> v .:? "category_field"
      <*> v .:? "order"
      <*> v .:? "task_id"
      <*> v .: "start_time_ms"
      <*> v .: "end_time_ms"

-- | One bucket in the top-anomalies response: a categorical @key@ (a map
-- from category-field name to value), the @doc_count@ of anomalies in
-- that bucket, and the @max_anomaly_grade@ observed.
data TopAnomalyBucket = TopAnomalyBucket
  { topAnomalyBucketKey :: Value,
    topAnomalyBucketDocCount :: Int,
    topAnomalyBucketMaxAnomalyGrade :: Double
  }
  deriving stock (Eq, Show)

instance FromJSON TopAnomalyBucket where
  parseJSON = withObject "TopAnomalyBucket" $ \v ->
    TopAnomalyBucket
      <$> v .: "key"
      <*> v .: "doc_count"
      <*> v .: "max_anomaly_grade"

instance ToJSON TopAnomalyBucket where
  toJSON TopAnomalyBucket {..} =
    object
      [ "key" .= topAnomalyBucketKey,
        "doc_count" .= topAnomalyBucketDocCount,
        "max_anomaly_grade" .= topAnomalyBucketMaxAnomalyGrade
      ]

-- | Response body of the top-anomalies endpoint: a @buckets@ array of
-- 'TopAnomalyBucket'.
-- See <https://docs.opensearch.org/latest/observing-your-data/ad/api/#get-top-anomaly-results>
data TopAnomaliesResponse = TopAnomaliesResponse
  { topAnomaliesResponseBuckets :: [TopAnomalyBucket]
  }
  deriving stock (Eq, Show)

instance FromJSON TopAnomaliesResponse where
  parseJSON = withObject "TopAnomaliesResponse" $ \v ->
    TopAnomaliesResponse
      <$> v .:? "buckets" .!= []

instance ToJSON TopAnomaliesResponse where
  toJSON TopAnomaliesResponse {..} =
    object ["buckets" .= topAnomaliesResponseBuckets]
