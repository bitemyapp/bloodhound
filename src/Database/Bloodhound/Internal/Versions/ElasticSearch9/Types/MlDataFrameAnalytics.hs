{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlDataFrameAnalytics
-- Description : Types for the Elasticsearch ML data frame analytics APIs
--
-- Defines the request and response shapes for the Elasticsearch X-Pack ML
-- data frame analytics endpoints (under @\/_ml\/data_frame\/analytics/*@),
-- which run supervised (classification, regression) and unsupervised
-- (outlier detection) analysis on a data frame (index) and persist the
-- results to a destination index.
--
-- * @PUT /_ml/data_frame/analytics/{id}@ — create ('MlDataFrameAnalyticsPutBody').
-- * @GET /_ml/data_frame/analytics[/{id}]@ — 'MlDataFrameAnalyticsGetResponse' (list or one).
-- * @POST /_ml/data_frame/analytics/{id}/_update@ — update ('MlDataFrameAnalyticsUpdateBody').
-- * @DELETE /_ml/data_frame/analytics/{id}@ — returns 'Acknowledged'.
-- * @POST /_ml/data_frame/analytics/{id}/_start@ — returns 'Acknowledged'.
-- * @POST /_ml/data_frame/analytics/{id}/_stop@ — returns 'Acknowledged'.
-- * @GET /_ml/data_frame/analytics/{id}/_stats@ — 'MlDataFrameAnalyticsStatsResponse'.
-- * @POST /_ml/data_frame/analytics/_preview@ — 'MlDataFrameAnalyticsPreviewResponse'.
--
-- The large, fast-moving analysis configuration objects
-- (@classification@, @regression@, @outlier_detection@, @dependent_variable@,
-- training percent, randomize_seed, etc.) are carried as an opaque
-- 'Value' via 'MlDataFrameAnalyticsAnalysis'; only the stable envelope
-- (source\/dest\/analyzed_fields\/model_memory_limit\/description) is typed.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/group/endpoint-ml-data-frame>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlDataFrameAnalytics
  ( -- * Identity
    MlDataFrameAnalyticsId (..),
    unMlDataFrameAnalyticsId,

    -- * Enums
    MlDataFrameAnalysisType (..),
    mlDataFrameAnalysisTypeText,
    MlDataFrameAnalyticsState (..),
    mlDataFrameAnalyticsStateText,

    -- * Shared sub-objects
    MlDataFrameAnalyticsSource (..),
    defaultMlDataFrameAnalyticsSource,
    mlDataFrameAnalyticsSourceIndexLens,
    mlDataFrameAnalyticsSourceQueryLens,
    mlDataFrameAnalyticsSourceSourceLens,
    MlDataFrameAnalyticsDest (..),
    defaultMlDataFrameAnalyticsDest,
    mlDataFrameAnalyticsDestIndexLens,
    mlDataFrameAnalyticsDestResultsFieldLens,
    MlDataFrameAnalyticsAnalyzedFields (..),
    mlDataFrameAnalyticsAnalyzedFieldsIncludesLens,
    mlDataFrameAnalyticsAnalyzedFieldsExcludesLens,
    MlDataFrameAnalyticsAnalysis (..),
    mlDataFrameAnalyticsAnalysisConfigLens,

    -- * Request bodies
    MlDataFrameAnalyticsPutBody (..),
    defaultMlDataFrameAnalyticsPutBody,
    mlDataFrameAnalyticsPutBodySourceLens,
    mlDataFrameAnalyticsPutBodyDestLens,
    mlDataFrameAnalyticsPutBodyAnalysisLens,
    mlDataFrameAnalyticsPutBodyAnalyzedFieldsLens,
    mlDataFrameAnalyticsPutBodyDescriptionLens,
    mlDataFrameAnalyticsPutBodyModelMemoryLimitLens,
    mlDataFrameAnalyticsPutBodyAllowLazyStartLens,
    mlDataFrameAnalyticsPutBodyFrequencyLens,
    MlDataFrameAnalyticsUpdateBody (..),
    defaultMlDataFrameAnalyticsUpdateBody,
    mlDataFrameAnalyticsUpdateBodyDescriptionLens,
    mlDataFrameAnalyticsUpdateBodyModelMemoryLimitLens,
    mlDataFrameAnalyticsUpdateBodyAnalysisLens,
    mlDataFrameAnalyticsUpdateBodySourceLens,
    mlDataFrameAnalyticsUpdateBodyDestLens,
    mlDataFrameAnalyticsUpdateBodyAnalyzedFieldsLens,
    MlDataFrameAnalyticsPreviewRequest (..),
    mlDataFrameAnalyticsPreviewRequestConfigLens,

    -- * Query options
    MlDataFrameAnalyticsOptions (..),
    defaultMlDataFrameAnalyticsOptions,
    mlDataFrameAnalyticsOptionsParams,
    mlDataFrameAnalyticsOptionsForceLens,
    mlDataFrameAnalyticsOptionsFromLens,
    mlDataFrameAnalyticsOptionsSizeLens,
    mlDataFrameAnalyticsOptionsAllowLazyStartLens,
    mlDataFrameAnalyticsOptionsVerboseLens,
    mlDataFrameAnalyticsOptionsTimeoutLens,

    -- * Responses
    MlDataFrameAnalyticsDocument (..),
    mlDataFrameAnalyticsDocumentIdLens,
    mlDataFrameAnalyticsDocumentStateLens,
    mlDataFrameAnalyticsDocumentAnalysisTypeLens,
    mlDataFrameAnalyticsDocumentCreateTimeLens,
    mlDataFrameAnalyticsDocumentVersionLens,
    mlDataFrameAnalyticsDocumentSourceLens,
    mlDataFrameAnalyticsDocumentDestLens,
    mlDataFrameAnalyticsDocumentAnalysisLens,
    mlDataFrameAnalyticsDocumentExtrasLens,
    MlDataFrameAnalyticsGetResponse (..),
    mlDataFrameAnalyticsGetResponseCountLens,
    mlDataFrameAnalyticsGetResponseAnalyticsLens,
    MlDataFrameAnalyticsStats (..),
    mlDataFrameAnalyticsStatsIdLens,
    mlDataFrameAnalyticsStatsStateLens,
    mlDataFrameAnalyticsStatsAnalysisTypeLens,
    mlDataFrameAnalyticsStatsExtrasLens,
    MlDataFrameAnalyticsStatsResponse (..),
    mlDataFrameAnalyticsStatsResponseCountLens,
    mlDataFrameAnalyticsStatsResponseStatsLens,
    MlDataFrameAnalyticsPreviewRow (..),
    MlDataFrameAnalyticsPreviewResponse (..),
    mlDataFrameAnalyticsPreviewResponseRowsLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (catMaybes)
import Data.Scientific (Scientific)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Database.Bloodhound.Internal.Utils.Imports

-- | The @<id>@ path segment of
-- @\/_ml\/data_frame\/analytics\/<id>@. Accepts a single id, a
-- comma-separated list, or a wildcard @"*"@; the value is forwarded
-- verbatim as the final URL component.
newtype MlDataFrameAnalyticsId = MlDataFrameAnalyticsId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unMlDataFrameAnalyticsId :: MlDataFrameAnalyticsId -> Text
unMlDataFrameAnalyticsId (MlDataFrameAnalyticsId x) = x

-- | The @analysis_type@ discriminator reported by the server. The
-- documented values are @classification@, @regression@ and
-- @outlier_detection@; 'MlDataFrameAnalysisTypeCustom' is the
-- forward-compat escape hatch for anything newer.
data MlDataFrameAnalysisType
  = MlDataFrameAnalysisTypeClassification
  | MlDataFrameAnalysisTypeRegression
  | MlDataFrameAnalysisTypeOutlierDetection
  | MlDataFrameAnalysisTypeCustom Text
  deriving stock (Eq, Show)

mlDataFrameAnalysisTypeText :: MlDataFrameAnalysisType -> Text
mlDataFrameAnalysisTypeText = \case
  MlDataFrameAnalysisTypeClassification -> "classification"
  MlDataFrameAnalysisTypeRegression -> "regression"
  MlDataFrameAnalysisTypeOutlierDetection -> "outlier_detection"
  MlDataFrameAnalysisTypeCustom t -> t

instance ToJSON MlDataFrameAnalysisType where
  toJSON = toJSON . mlDataFrameAnalysisTypeText

instance FromJSON MlDataFrameAnalysisType where
  parseJSON = withText "MlDataFrameAnalysisType" $ \t ->
    pure $ case t of
      "classification" -> MlDataFrameAnalysisTypeClassification
      "regression" -> MlDataFrameAnalysisTypeRegression
      "outlier_detection" -> MlDataFrameAnalysisTypeOutlierDetection
      other -> MlDataFrameAnalysisTypeCustom other

-- | The @state@ of an analytics job. Documented values: @stopped@,
-- @starting@, @started@, @stopping@, @reverting@, @failed@; the custom
-- branch absorbs anything the server adds later.
data MlDataFrameAnalyticsState
  = MlDataFrameAnalyticsStateStopped
  | MlDataFrameAnalyticsStateStarting
  | MlDataFrameAnalyticsStateStarted
  | MlDataFrameAnalyticsStateStopping
  | MlDataFrameAnalyticsStateReverting
  | MlDataFrameAnalyticsStateFailed
  | MlDataFrameAnalyticsStateCustom Text
  deriving stock (Eq, Show)

mlDataFrameAnalyticsStateText :: MlDataFrameAnalyticsState -> Text
mlDataFrameAnalyticsStateText = \case
  MlDataFrameAnalyticsStateStopped -> "stopped"
  MlDataFrameAnalyticsStateStarting -> "starting"
  MlDataFrameAnalyticsStateStarted -> "started"
  MlDataFrameAnalyticsStateStopping -> "stopping"
  MlDataFrameAnalyticsStateReverting -> "reverting"
  MlDataFrameAnalyticsStateFailed -> "failed"
  MlDataFrameAnalyticsStateCustom t -> t

instance ToJSON MlDataFrameAnalyticsState where
  toJSON = toJSON . mlDataFrameAnalyticsStateText

instance FromJSON MlDataFrameAnalyticsState where
  parseJSON = withText "MlDataFrameAnalyticsState" $ \t ->
    pure $ case t of
      "stopped" -> MlDataFrameAnalyticsStateStopped
      "starting" -> MlDataFrameAnalyticsStateStarting
      "started" -> MlDataFrameAnalyticsStateStarted
      "stopping" -> MlDataFrameAnalyticsStateStopping
      "reverting" -> MlDataFrameAnalyticsStateReverting
      "failed" -> MlDataFrameAnalyticsStateFailed
      other -> MlDataFrameAnalyticsStateCustom other

-- | The @source@ sub-object: which indices to read, an optional query
-- and the list of fields to include from @_source@. The @query@ field is
-- an opaque 'Value' so any analysis query can be round-tripped without
-- modelling the full search DSL here.
data MlDataFrameAnalyticsSource = MlDataFrameAnalyticsSource
  { mldasIndex :: [Text],
    mldasQuery :: Maybe Value,
    mldasSource :: Maybe [Text]
  }
  deriving stock (Eq, Show)

-- | A 'MlDataFrameAnalyticsSource' with @index = []@ and every optional
-- field 'Nothing'.
defaultMlDataFrameAnalyticsSource :: MlDataFrameAnalyticsSource
defaultMlDataFrameAnalyticsSource =
  MlDataFrameAnalyticsSource
    { mldasIndex = [],
      mldasQuery = Nothing,
      mldasSource = Nothing
    }

instance ToJSON MlDataFrameAnalyticsSource where
  toJSON MlDataFrameAnalyticsSource {..} =
    omitNulls
      [ "index" .= mldasIndex,
        "query" .= mldasQuery,
        "_source" .= mldasSource
      ]

instance FromJSON MlDataFrameAnalyticsSource where
  parseJSON = withObject "MlDataFrameAnalyticsSource" $ \o ->
    MlDataFrameAnalyticsSource
      <$> o .:? "index" .!= []
      <*> o .:? "query"
      <*> o .:? "_source"

mlDataFrameAnalyticsSourceIndexLens :: Lens' MlDataFrameAnalyticsSource [Text]
mlDataFrameAnalyticsSourceIndexLens =
  lens mldasIndex (\x y -> x {mldasIndex = y})

mlDataFrameAnalyticsSourceQueryLens :: Lens' MlDataFrameAnalyticsSource (Maybe Value)
mlDataFrameAnalyticsSourceQueryLens =
  lens mldasQuery (\x y -> x {mldasQuery = y})

mlDataFrameAnalyticsSourceSourceLens :: Lens' MlDataFrameAnalyticsSource (Maybe [Text])
mlDataFrameAnalyticsSourceSourceLens =
  lens mldasSource (\x y -> x {mldasSource = y})

-- | The @dest@ sub-object: the destination index name and the field
-- under which results are written (defaults to @ml@ server-side).
data MlDataFrameAnalyticsDest = MlDataFrameAnalyticsDest
  { mldadIndex :: Maybe Text,
    mldadResultsField :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | A 'MlDataFrameAnalyticsDest' with both fields 'Nothing' — the server
-- fills sensible defaults.
defaultMlDataFrameAnalyticsDest :: MlDataFrameAnalyticsDest
defaultMlDataFrameAnalyticsDest =
  MlDataFrameAnalyticsDest
    { mldadIndex = Nothing,
      mldadResultsField = Nothing
    }

instance ToJSON MlDataFrameAnalyticsDest where
  toJSON MlDataFrameAnalyticsDest {..} =
    omitNulls
      [ "index" .= mldadIndex,
        "results_field" .= mldadResultsField
      ]

instance FromJSON MlDataFrameAnalyticsDest where
  parseJSON = withObject "MlDataFrameAnalyticsDest" $ \o ->
    MlDataFrameAnalyticsDest
      <$> o .:? "index"
      <*> o .:? "results_field"

mlDataFrameAnalyticsDestIndexLens :: Lens' MlDataFrameAnalyticsDest (Maybe Text)
mlDataFrameAnalyticsDestIndexLens =
  lens mldadIndex (\x y -> x {mldadIndex = y})

mlDataFrameAnalyticsDestResultsFieldLens :: Lens' MlDataFrameAnalyticsDest (Maybe Text)
mlDataFrameAnalyticsDestResultsFieldLens =
  lens mldadResultsField (\x y -> x {mldadResultsField = y})

-- | The @analyzed_fields@ selector: explicit includes\/excludes. Both
-- default to @[]@ when the server omits them.
data MlDataFrameAnalyticsAnalyzedFields = MlDataFrameAnalyticsAnalyzedFields
  { mldaaIncludes :: [Text],
    mldaaExcludes :: [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON MlDataFrameAnalyticsAnalyzedFields where
  toJSON MlDataFrameAnalyticsAnalyzedFields {..} =
    omitNulls
      [ "includes" .= mldaaIncludes,
        "excludes" .= mldaaExcludes
      ]

instance FromJSON MlDataFrameAnalyticsAnalyzedFields where
  parseJSON = withObject "MlDataFrameAnalyticsAnalyzedFields" $ \o ->
    MlDataFrameAnalyticsAnalyzedFields
      <$> o .:? "includes" .!= []
      <*> o .:? "excludes" .!= []

mlDataFrameAnalyticsAnalyzedFieldsIncludesLens :: Lens' MlDataFrameAnalyticsAnalyzedFields [Text]
mlDataFrameAnalyticsAnalyzedFieldsIncludesLens =
  lens mldaaIncludes (\x y -> x {mldaaIncludes = y})

mlDataFrameAnalyticsAnalyzedFieldsExcludesLens :: Lens' MlDataFrameAnalyticsAnalyzedFields [Text]
mlDataFrameAnalyticsAnalyzedFieldsExcludesLens =
  lens mldaaExcludes (\x y -> x {mldaaExcludes = y})

-- | The @analysis@ sub-object. Exactly one of @classification@,
-- @regression@ or @outlier_detection@ should be present; the whole
-- nested config is carried as an opaque 'Value' because it is large and
-- evolves across releases.
data MlDataFrameAnalyticsAnalysis = MlDataFrameAnalyticsAnalysis
  { mldaanConfig :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON MlDataFrameAnalyticsAnalysis where
  toJSON MlDataFrameAnalyticsAnalysis {..} = mldaanConfig

instance FromJSON MlDataFrameAnalyticsAnalysis where
  parseJSON v = pure $ MlDataFrameAnalyticsAnalysis v

mlDataFrameAnalyticsAnalysisConfigLens :: Lens' MlDataFrameAnalyticsAnalysis Value
mlDataFrameAnalyticsAnalysisConfigLens =
  lens mldaanConfig (\x y -> x {mldaanConfig = y})

-- | The PUT request body for
-- @PUT \/_ml\/data_frame\/analytics\/{id}@. Only @source@, @dest@ and
-- @analysis@ are required by the server; the rest are optional and
-- omitted from the wire when 'Nothing'.
data MlDataFrameAnalyticsPutBody = MlDataFrameAnalyticsPutBody
  { mldapbSource :: MlDataFrameAnalyticsSource,
    mldapbDest :: MlDataFrameAnalyticsDest,
    mldapbAnalysis :: Maybe MlDataFrameAnalyticsAnalysis,
    mldapbAnalyzedFields :: Maybe MlDataFrameAnalyticsAnalyzedFields,
    mldapbDescription :: Maybe Text,
    mldapbModelMemoryLimit :: Maybe Text,
    mldapbAllowLazyStart :: Maybe Bool,
    mldapbFrequency :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | A PUT body with empty 'defaultMlDataFrameAnalyticsSource' and
-- 'defaultMlDataFrameAnalyticsDest' and every optional field 'Nothing'.
defaultMlDataFrameAnalyticsPutBody :: MlDataFrameAnalyticsPutBody
defaultMlDataFrameAnalyticsPutBody =
  MlDataFrameAnalyticsPutBody
    { mldapbSource = defaultMlDataFrameAnalyticsSource,
      mldapbDest = defaultMlDataFrameAnalyticsDest,
      mldapbAnalysis = Nothing,
      mldapbAnalyzedFields = Nothing,
      mldapbDescription = Nothing,
      mldapbModelMemoryLimit = Nothing,
      mldapbAllowLazyStart = Nothing,
      mldapbFrequency = Nothing
    }

instance ToJSON MlDataFrameAnalyticsPutBody where
  toJSON MlDataFrameAnalyticsPutBody {..} =
    omitNulls
      [ "source" .= mldapbSource,
        "dest" .= mldapbDest,
        "analysis" .= mldapbAnalysis,
        "analyzed_fields" .= mldapbAnalyzedFields,
        "description" .= mldapbDescription,
        "model_memory_limit" .= mldapbModelMemoryLimit,
        "allow_lazy_start" .= mldapbAllowLazyStart,
        "frequency" .= mldapbFrequency
      ]

instance FromJSON MlDataFrameAnalyticsPutBody where
  parseJSON = withObject "MlDataFrameAnalyticsPutBody" $ \o ->
    MlDataFrameAnalyticsPutBody
      <$> o .:? "source" .!= defaultMlDataFrameAnalyticsSource
      <*> o .:? "dest" .!= defaultMlDataFrameAnalyticsDest
      <*> o .:? "analysis"
      <*> o .:? "analyzed_fields"
      <*> o .:? "description"
      <*> o .:? "model_memory_limit"
      <*> o .:? "allow_lazy_start"
      <*> o .:? "frequency"

mlDataFrameAnalyticsPutBodySourceLens :: Lens' MlDataFrameAnalyticsPutBody MlDataFrameAnalyticsSource
mlDataFrameAnalyticsPutBodySourceLens =
  lens mldapbSource (\x y -> x {mldapbSource = y})

mlDataFrameAnalyticsPutBodyDestLens :: Lens' MlDataFrameAnalyticsPutBody MlDataFrameAnalyticsDest
mlDataFrameAnalyticsPutBodyDestLens =
  lens mldapbDest (\x y -> x {mldapbDest = y})

mlDataFrameAnalyticsPutBodyAnalysisLens :: Lens' MlDataFrameAnalyticsPutBody (Maybe MlDataFrameAnalyticsAnalysis)
mlDataFrameAnalyticsPutBodyAnalysisLens =
  lens mldapbAnalysis (\x y -> x {mldapbAnalysis = y})

mlDataFrameAnalyticsPutBodyAnalyzedFieldsLens :: Lens' MlDataFrameAnalyticsPutBody (Maybe MlDataFrameAnalyticsAnalyzedFields)
mlDataFrameAnalyticsPutBodyAnalyzedFieldsLens =
  lens mldapbAnalyzedFields (\x y -> x {mldapbAnalyzedFields = y})

mlDataFrameAnalyticsPutBodyDescriptionLens :: Lens' MlDataFrameAnalyticsPutBody (Maybe Text)
mlDataFrameAnalyticsPutBodyDescriptionLens =
  lens mldapbDescription (\x y -> x {mldapbDescription = y})

mlDataFrameAnalyticsPutBodyModelMemoryLimitLens :: Lens' MlDataFrameAnalyticsPutBody (Maybe Text)
mlDataFrameAnalyticsPutBodyModelMemoryLimitLens =
  lens mldapbModelMemoryLimit (\x y -> x {mldapbModelMemoryLimit = y})

mlDataFrameAnalyticsPutBodyAllowLazyStartLens :: Lens' MlDataFrameAnalyticsPutBody (Maybe Bool)
mlDataFrameAnalyticsPutBodyAllowLazyStartLens =
  lens mldapbAllowLazyStart (\x y -> x {mldapbAllowLazyStart = y})

mlDataFrameAnalyticsPutBodyFrequencyLens :: Lens' MlDataFrameAnalyticsPutBody (Maybe Text)
mlDataFrameAnalyticsPutBodyFrequencyLens =
  lens mldapbFrequency (\x y -> x {mldapbFrequency = y})

-- | The POST body for
-- @POST \/_ml\/data_frame\/analytics\/{id}/_update@. Every field is
-- optional; an empty body is valid.
data MlDataFrameAnalyticsUpdateBody = MlDataFrameAnalyticsUpdateBody
  { mldaubDescription :: Maybe Text,
    mldaubModelMemoryLimit :: Maybe Text,
    mldaubAnalysis :: Maybe MlDataFrameAnalyticsAnalysis,
    mldaubSource :: Maybe MlDataFrameAnalyticsSource,
    mldaubDest :: Maybe MlDataFrameAnalyticsDest,
    mldaubAnalyzedFields :: Maybe MlDataFrameAnalyticsAnalyzedFields
  }
  deriving stock (Eq, Show)

-- | An empty update body — encodes to @{}@.
defaultMlDataFrameAnalyticsUpdateBody :: MlDataFrameAnalyticsUpdateBody
defaultMlDataFrameAnalyticsUpdateBody =
  MlDataFrameAnalyticsUpdateBody
    { mldaubDescription = Nothing,
      mldaubModelMemoryLimit = Nothing,
      mldaubAnalysis = Nothing,
      mldaubSource = Nothing,
      mldaubDest = Nothing,
      mldaubAnalyzedFields = Nothing
    }

instance ToJSON MlDataFrameAnalyticsUpdateBody where
  toJSON MlDataFrameAnalyticsUpdateBody {..} =
    omitNulls
      [ "description" .= mldaubDescription,
        "model_memory_limit" .= mldaubModelMemoryLimit,
        "analysis" .= mldaubAnalysis,
        "source" .= mldaubSource,
        "dest" .= mldaubDest,
        "analyzed_fields" .= mldaubAnalyzedFields
      ]

instance FromJSON MlDataFrameAnalyticsUpdateBody where
  parseJSON = withObject "MlDataFrameAnalyticsUpdateBody" $ \o ->
    MlDataFrameAnalyticsUpdateBody
      <$> o .:? "description"
      <*> o .:? "model_memory_limit"
      <*> o .:? "analysis"
      <*> o .:? "source"
      <*> o .:? "dest"
      <*> o .:? "analyzed_fields"

mlDataFrameAnalyticsUpdateBodyDescriptionLens :: Lens' MlDataFrameAnalyticsUpdateBody (Maybe Text)
mlDataFrameAnalyticsUpdateBodyDescriptionLens =
  lens mldaubDescription (\x y -> x {mldaubDescription = y})

mlDataFrameAnalyticsUpdateBodyModelMemoryLimitLens :: Lens' MlDataFrameAnalyticsUpdateBody (Maybe Text)
mlDataFrameAnalyticsUpdateBodyModelMemoryLimitLens =
  lens mldaubModelMemoryLimit (\x y -> x {mldaubModelMemoryLimit = y})

mlDataFrameAnalyticsUpdateBodyAnalysisLens :: Lens' MlDataFrameAnalyticsUpdateBody (Maybe MlDataFrameAnalyticsAnalysis)
mlDataFrameAnalyticsUpdateBodyAnalysisLens =
  lens mldaubAnalysis (\x y -> x {mldaubAnalysis = y})

mlDataFrameAnalyticsUpdateBodySourceLens :: Lens' MlDataFrameAnalyticsUpdateBody (Maybe MlDataFrameAnalyticsSource)
mlDataFrameAnalyticsUpdateBodySourceLens =
  lens mldaubSource (\x y -> x {mldaubSource = y})

mlDataFrameAnalyticsUpdateBodyDestLens :: Lens' MlDataFrameAnalyticsUpdateBody (Maybe MlDataFrameAnalyticsDest)
mlDataFrameAnalyticsUpdateBodyDestLens =
  lens mldaubDest (\x y -> x {mldaubDest = y})

mlDataFrameAnalyticsUpdateBodyAnalyzedFieldsLens :: Lens' MlDataFrameAnalyticsUpdateBody (Maybe MlDataFrameAnalyticsAnalyzedFields)
mlDataFrameAnalyticsUpdateBodyAnalyzedFieldsLens =
  lens mldaubAnalyzedFields (\x y -> x {mldaubAnalyzedFields = y})

-- | The POST body for @POST \/_ml\/data_frame\/analytics\/_preview@.
-- The server accepts either a full config object (with @source@,
-- @dest@, @analysis@) or a reference to an existing analytics id; both
-- shapes are forwarded verbatim via the opaque 'Value'.
data MlDataFrameAnalyticsPreviewRequest = MlDataFrameAnalyticsPreviewRequest
  { mldaprConfig :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON MlDataFrameAnalyticsPreviewRequest where
  toJSON MlDataFrameAnalyticsPreviewRequest {..} = mldaprConfig

instance FromJSON MlDataFrameAnalyticsPreviewRequest where
  parseJSON v = pure $ MlDataFrameAnalyticsPreviewRequest v

mlDataFrameAnalyticsPreviewRequestConfigLens :: Lens' MlDataFrameAnalyticsPreviewRequest Value
mlDataFrameAnalyticsPreviewRequestConfigLens =
  lens mldaprConfig (\x y -> x {mldaprConfig = y})

-- | Optional URI query parameters shared across the data frame analytics
-- endpoints: @force@ (delete\/stop a non-stopped job), @from@ \/ @size@
-- (pagination of the list), @allow_lazy_start@, @verbose@ (stats) and
-- @timeout@. 'defaultMlDataFrameAnalyticsOptions' renders no query
-- string; endpoints silently ignore parameters that do not apply to
-- them.
data MlDataFrameAnalyticsOptions = MlDataFrameAnalyticsOptions
  { mldaoForce :: Maybe Bool,
    mldaoFrom :: Maybe Int,
    mldaoSize :: Maybe Int,
    mldaoAllowLazyStart :: Maybe Bool,
    mldaoVerbose :: Maybe Bool,
    mldaoTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultMlDataFrameAnalyticsOptions :: MlDataFrameAnalyticsOptions
defaultMlDataFrameAnalyticsOptions =
  MlDataFrameAnalyticsOptions
    { mldaoForce = Nothing,
      mldaoFrom = Nothing,
      mldaoSize = Nothing,
      mldaoAllowLazyStart = Nothing,
      mldaoVerbose = Nothing,
      mldaoTimeout = Nothing
    }

mlDataFrameAnalyticsOptionsForceLens :: Lens' MlDataFrameAnalyticsOptions (Maybe Bool)
mlDataFrameAnalyticsOptionsForceLens =
  lens mldaoForce (\x y -> x {mldaoForce = y})

mlDataFrameAnalyticsOptionsFromLens :: Lens' MlDataFrameAnalyticsOptions (Maybe Int)
mlDataFrameAnalyticsOptionsFromLens =
  lens mldaoFrom (\x y -> x {mldaoFrom = y})

mlDataFrameAnalyticsOptionsSizeLens :: Lens' MlDataFrameAnalyticsOptions (Maybe Int)
mlDataFrameAnalyticsOptionsSizeLens =
  lens mldaoSize (\x y -> x {mldaoSize = y})

mlDataFrameAnalyticsOptionsAllowLazyStartLens :: Lens' MlDataFrameAnalyticsOptions (Maybe Bool)
mlDataFrameAnalyticsOptionsAllowLazyStartLens =
  lens mldaoAllowLazyStart (\x y -> x {mldaoAllowLazyStart = y})

mlDataFrameAnalyticsOptionsVerboseLens :: Lens' MlDataFrameAnalyticsOptions (Maybe Bool)
mlDataFrameAnalyticsOptionsVerboseLens =
  lens mldaoVerbose (\x y -> x {mldaoVerbose = y})

mlDataFrameAnalyticsOptionsTimeoutLens :: Lens' MlDataFrameAnalyticsOptions (Maybe Text)
mlDataFrameAnalyticsOptionsTimeoutLens =
  lens mldaoTimeout (\x y -> x {mldaoTimeout = y})

-- | Render 'MlDataFrameAnalyticsOptions' as a list of @(key, value)@
-- query parameters suitable for 'withQueries'. 'Nothing' fields are
-- omitted, so 'defaultMlDataFrameAnalyticsOptions' produces @[]@.
mlDataFrameAnalyticsOptionsParams :: MlDataFrameAnalyticsOptions -> [(Text, Maybe Text)]
mlDataFrameAnalyticsOptionsParams MlDataFrameAnalyticsOptions {..} =
  catMaybes
    [ (("force",) . Just . boolText) <$> mldaoForce,
      (("from",) . Just . intText) <$> mldaoFrom,
      (("size",) . Just . intText) <$> mldaoSize,
      (("allow_lazy_start",) . Just . boolText) <$> mldaoAllowLazyStart,
      (("verbose",) . Just . boolText) <$> mldaoVerbose,
      (("timeout",) . Just) <$> mldaoTimeout
    ]
  where
    boolText b = if b then "true" else "false"
    intText = T.pack . show

-- | The stored configuration of a single analytics job, as returned by
-- @GET \/_ml\/data_frame\/analytics[\/{id}]@. The envelope is typed
-- (@id@, @state@, @analysis_type@, @create_time@, @version@, @source@,
-- @dest@, @analysis@); everything else the server reports is folded into
-- the opaque 'mldadExtras' map so unknown forward-compat fields survive
-- a round trip.
data MlDataFrameAnalyticsDocument = MlDataFrameAnalyticsDocument
  { mldadId :: Maybe Text,
    mldadState :: Maybe MlDataFrameAnalyticsState,
    mldadAnalysisType :: Maybe MlDataFrameAnalysisType,
    mldadCreateTime :: Maybe Scientific,
    mldadVersion :: Maybe Text,
    mldadSource :: Maybe MlDataFrameAnalyticsSource,
    mldadDest :: Maybe MlDataFrameAnalyticsDest,
    mldadAnalysis :: Maybe MlDataFrameAnalyticsAnalysis,
    mldadExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownDocumentKeys :: [Key]
knownDocumentKeys =
  [ "id",
    "state",
    "analysis_type",
    "create_time",
    "version",
    "source",
    "dest",
    "analysis"
  ]

instance ToJSON MlDataFrameAnalyticsDocument where
  toJSON MlDataFrameAnalyticsDocument {..} =
    omitNulls $
      [ "id" .= mldadId,
        "state" .= mldadState,
        "analysis_type" .= mldadAnalysisType,
        "create_time" .= mldadCreateTime,
        "version" .= mldadVersion,
        "source" .= mldadSource,
        "dest" .= mldadDest,
        "analysis" .= mldadAnalysis
      ]
        ++ maybe [] KeyMap.toList mldadExtras

instance FromJSON MlDataFrameAnalyticsDocument where
  parseJSON = withObject "MlDataFrameAnalyticsDocument" $ \o -> do
    mldadId <- o .:? "id"
    mldadState <- o .:? "state"
    mldadAnalysisType <- o .:? "analysis_type"
    mldadCreateTime <- o .:? "create_time"
    mldadVersion <- o .:? "version"
    mldadSource <- o .:? "source"
    mldadDest <- o .:? "dest"
    mldadAnalysis <- o .:? "analysis"
    let extras = deleteSeveral knownDocumentKeys o
        mldadExtras = if null extras then Nothing else Just extras
    pure MlDataFrameAnalyticsDocument {..}

mlDataFrameAnalyticsDocumentIdLens :: Lens' MlDataFrameAnalyticsDocument (Maybe Text)
mlDataFrameAnalyticsDocumentIdLens =
  lens mldadId (\x y -> x {mldadId = y})

mlDataFrameAnalyticsDocumentStateLens :: Lens' MlDataFrameAnalyticsDocument (Maybe MlDataFrameAnalyticsState)
mlDataFrameAnalyticsDocumentStateLens =
  lens mldadState (\x y -> x {mldadState = y})

mlDataFrameAnalyticsDocumentAnalysisTypeLens :: Lens' MlDataFrameAnalyticsDocument (Maybe MlDataFrameAnalysisType)
mlDataFrameAnalyticsDocumentAnalysisTypeLens =
  lens mldadAnalysisType (\x y -> x {mldadAnalysisType = y})

mlDataFrameAnalyticsDocumentCreateTimeLens :: Lens' MlDataFrameAnalyticsDocument (Maybe Scientific)
mlDataFrameAnalyticsDocumentCreateTimeLens =
  lens mldadCreateTime (\x y -> x {mldadCreateTime = y})

mlDataFrameAnalyticsDocumentVersionLens :: Lens' MlDataFrameAnalyticsDocument (Maybe Text)
mlDataFrameAnalyticsDocumentVersionLens =
  lens mldadVersion (\x y -> x {mldadVersion = y})

mlDataFrameAnalyticsDocumentSourceLens :: Lens' MlDataFrameAnalyticsDocument (Maybe MlDataFrameAnalyticsSource)
mlDataFrameAnalyticsDocumentSourceLens =
  lens mldadSource (\x y -> x {mldadSource = y})

mlDataFrameAnalyticsDocumentDestLens :: Lens' MlDataFrameAnalyticsDocument (Maybe MlDataFrameAnalyticsDest)
mlDataFrameAnalyticsDocumentDestLens =
  lens mldadDest (\x y -> x {mldadDest = y})

mlDataFrameAnalyticsDocumentAnalysisLens :: Lens' MlDataFrameAnalyticsDocument (Maybe MlDataFrameAnalyticsAnalysis)
mlDataFrameAnalyticsDocumentAnalysisLens =
  lens mldadAnalysis (\x y -> x {mldadAnalysis = y})

mlDataFrameAnalyticsDocumentExtrasLens :: Lens' MlDataFrameAnalyticsDocument (Maybe (KeyMap.KeyMap Value))
mlDataFrameAnalyticsDocumentExtrasLens =
  lens mldadExtras (\x y -> x {mldadExtras = y})

-- | Response body of @GET \/_ml\/data_frame\/analytics[\/{id}]@. The
-- @count@ defaults to the length of @analytics@ when the server omits
-- it; @analytics@ defaults to @[]@.
data MlDataFrameAnalyticsGetResponse = MlDataFrameAnalyticsGetResponse
  { mldagrCount :: Maybe Int,
    mldagrAnalytics :: [MlDataFrameAnalyticsDocument]
  }
  deriving stock (Eq, Show)

instance ToJSON MlDataFrameAnalyticsGetResponse where
  toJSON MlDataFrameAnalyticsGetResponse {..} =
    omitNulls
      [ "count" .= mldagrCount,
        "data_frame_analytics" .= mldagrAnalytics
      ]

instance FromJSON MlDataFrameAnalyticsGetResponse where
  parseJSON = withObject "MlDataFrameAnalyticsGetResponse" $ \o -> do
    mldagrAnalytics <- o .:? "data_frame_analytics" .!= []
    mCount <- o .:? "count"
    let mldagrCount = mCount <|> Just (length mldagrAnalytics)
    pure MlDataFrameAnalyticsGetResponse {..}

mlDataFrameAnalyticsGetResponseCountLens :: Lens' MlDataFrameAnalyticsGetResponse (Maybe Int)
mlDataFrameAnalyticsGetResponseCountLens =
  lens mldagrCount (\x y -> x {mldagrCount = y})

mlDataFrameAnalyticsGetResponseAnalyticsLens :: Lens' MlDataFrameAnalyticsGetResponse [MlDataFrameAnalyticsDocument]
mlDataFrameAnalyticsGetResponseAnalyticsLens =
  lens mldagrAnalytics (\x y -> x {mldagrAnalytics = y})

-- | The per-job entry in the @data_frame_analytics@ array of a stats
-- response. The stable fields (@id@, @state@, @analysis_type@) are
-- typed; the large, volatile sub-objects (@data_counts@,
-- @memory_usage@, @progress@, @node@, @assignment@, ...) are folded
-- into 'mldasExtras' so the response survives forward-compat growth.
data MlDataFrameAnalyticsStats = MlDataFrameAnalyticsStats
  { mldasId :: Maybe Text,
    mldasState :: Maybe MlDataFrameAnalyticsState,
    mldasAnalysisType :: Maybe MlDataFrameAnalysisType,
    mldasExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownStatsKeys :: [Key]
knownStatsKeys = ["id", "state", "analysis_type"]

instance ToJSON MlDataFrameAnalyticsStats where
  toJSON MlDataFrameAnalyticsStats {..} =
    omitNulls $
      [ "id" .= mldasId,
        "state" .= mldasState,
        "analysis_type" .= mldasAnalysisType
      ]
        ++ maybe [] KeyMap.toList mldasExtras

instance FromJSON MlDataFrameAnalyticsStats where
  parseJSON = withObject "MlDataFrameAnalyticsStats" $ \o -> do
    mldasId <- o .:? "id"
    mldasState <- o .:? "state"
    mldasAnalysisType <- o .:? "analysis_type"
    let extras = deleteSeveral knownStatsKeys o
        mldasExtras = if null extras then Nothing else Just extras
    pure MlDataFrameAnalyticsStats {..}

mlDataFrameAnalyticsStatsIdLens :: Lens' MlDataFrameAnalyticsStats (Maybe Text)
mlDataFrameAnalyticsStatsIdLens =
  lens mldasId (\x y -> x {mldasId = y})

mlDataFrameAnalyticsStatsStateLens :: Lens' MlDataFrameAnalyticsStats (Maybe MlDataFrameAnalyticsState)
mlDataFrameAnalyticsStatsStateLens =
  lens mldasState (\x y -> x {mldasState = y})

mlDataFrameAnalyticsStatsAnalysisTypeLens :: Lens' MlDataFrameAnalyticsStats (Maybe MlDataFrameAnalysisType)
mlDataFrameAnalyticsStatsAnalysisTypeLens =
  lens mldasAnalysisType (\x y -> x {mldasAnalysisType = y})

mlDataFrameAnalyticsStatsExtrasLens :: Lens' MlDataFrameAnalyticsStats (Maybe (KeyMap.KeyMap Value))
mlDataFrameAnalyticsStatsExtrasLens =
  lens mldasExtras (\x y -> x {mldasExtras = y})

-- | Response body of @GET \/_ml\/data_frame\/analytics\/{id}\/_stats@.
-- The @count@ defaults to the length of @stats@ when absent.
data MlDataFrameAnalyticsStatsResponse = MlDataFrameAnalyticsStatsResponse
  { mldasrCount :: Maybe Int,
    mldasrStats :: [MlDataFrameAnalyticsStats]
  }
  deriving stock (Eq, Show)

instance ToJSON MlDataFrameAnalyticsStatsResponse where
  toJSON MlDataFrameAnalyticsStatsResponse {..} =
    omitNulls
      [ "count" .= mldasrCount,
        "data_frame_analytics" .= mldasrStats
      ]

instance FromJSON MlDataFrameAnalyticsStatsResponse where
  parseJSON = withObject "MlDataFrameAnalyticsStatsResponse" $ \o -> do
    mldasrStats <- o .:? "data_frame_analytics" .!= []
    mCount <- o .:? "count"
    let mldasrCount = mCount <|> Just (length mldasrStats)
    pure MlDataFrameAnalyticsStatsResponse {..}

mlDataFrameAnalyticsStatsResponseCountLens :: Lens' MlDataFrameAnalyticsStatsResponse (Maybe Int)
mlDataFrameAnalyticsStatsResponseCountLens =
  lens mldasrCount (\x y -> x {mldasrCount = y})

mlDataFrameAnalyticsStatsResponseStatsLens :: Lens' MlDataFrameAnalyticsStatsResponse [MlDataFrameAnalyticsStats]
mlDataFrameAnalyticsStatsResponseStatsLens =
  lens mldasrStats (\x y -> x {mldasrStats = y})

-- | A single previewed row. The server emits one JSON object per input
-- row; the contents are analysis-dependent, so the row carries the raw
-- JSON object verbatim.
newtype MlDataFrameAnalyticsPreviewRow = MlDataFrameAnalyticsPreviewRow
  { mldaprFields :: KeyMap.KeyMap Value
  }
  deriving stock (Eq, Show)

instance ToJSON MlDataFrameAnalyticsPreviewRow where
  toJSON MlDataFrameAnalyticsPreviewRow {..} = Object mldaprFields

instance FromJSON MlDataFrameAnalyticsPreviewRow where
  parseJSON = withObject "MlDataFrameAnalyticsPreviewRow" $ \o ->
    pure $ MlDataFrameAnalyticsPreviewRow o

-- | Response body of @POST \/_ml\/data_frame\/analytics\/_preview@ — a
-- JSON array of previewed rows. Missing or non-array bodies decode to
-- @[]@.
newtype MlDataFrameAnalyticsPreviewResponse = MlDataFrameAnalyticsPreviewResponse
  { mldaprrRows :: [MlDataFrameAnalyticsPreviewRow]
  }
  deriving stock (Eq, Show)
  deriving newtype (Semigroup, Monoid)

instance ToJSON MlDataFrameAnalyticsPreviewResponse where
  toJSON MlDataFrameAnalyticsPreviewResponse {..} = toJSON mldaprrRows

instance FromJSON MlDataFrameAnalyticsPreviewResponse where
  parseJSON v =
    pure $
      MlDataFrameAnalyticsPreviewResponse $
        case v of
          Array a -> [MlDataFrameAnalyticsPreviewRow (asObject x) | x <- V.toList a]
          _ -> []
    where
      asObject (Object o) = o
      asObject _ = KeyMap.empty

mlDataFrameAnalyticsPreviewResponseRowsLens :: Lens' MlDataFrameAnalyticsPreviewResponse [MlDataFrameAnalyticsPreviewRow]
mlDataFrameAnalyticsPreviewResponseRowsLens =
  lens mldaprrRows (\x y -> x {mldaprrRows = y})
