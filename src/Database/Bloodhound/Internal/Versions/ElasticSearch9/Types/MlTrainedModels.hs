{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlTrainedModels
-- Description : Types for the Elasticsearch ML trained model APIs
--
-- Defines the request and response shapes for the Elasticsearch X-Pack ML
-- trained model endpoints (under @\/_ml\/trained_models/*@), which manage
-- pre-trained language models and their inference / deployment lifecycle.
--
-- * @PUT /_ml/trained_models/{model_id}@ — create ('MlTrainedModelPutBody').
-- * @GET /_ml/trained_models[/{model_id}]@ — 'MlTrainedModelsResponse'.
-- * @GET /_ml/trained_models/{model_id}/definition@ — 'MlTrainedModelDefinition'.
-- * @POST /_ml/trained_models/{model_id}/_update@ — update ('MlTrainedModelUpdateBody').
-- * @DELETE /_ml/trained_models/{model_id}@ — returns 'Acknowledged'.
-- * @POST /_ml/trained_models/{model_id}/deployment/_deploy@ — returns 'Acknowledged'.
-- * @POST /_ml/trained_models/{model_id}/deployment/_undeploy@ — returns 'Acknowledged'.
-- * @POST /_ml/trained_models/{model_id}/deployment/_start@ — returns 'Acknowledged'.
-- * @POST /_ml/trained_models/{model_id}/deployment/_stop@ — returns 'Acknowledged'.
-- * @GET /_ml/trained_models/{model_id}/_stats@ — 'MlTrainedModelStatsResponse'.
-- * @POST /_ml/trained_models/{model_id}/_infer@ — 'MlTrainedModelInferResponse'.
--
-- The model definition and inference config are large and fast-moving; they
-- are carried as opaque 'Value's. Only the stable envelope and the response
-- arrays are typed, with unknown sibling fields preserved in the
-- @*Extras@ 'KeyMap' catch-alls.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/group/endpoint-ml-trained-model>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlTrainedModels
  ( -- * Identity
    MlTrainedModelId (..),
    unMlTrainedModelId,

    -- * Request bodies
    MlTrainedModelPutBody (..),
    defaultMlTrainedModelPutBody,
    mlTrainedModelPutBodyInferenceConfigLens,
    mlTrainedModelPutBodyCompressedDefinitionLens,
    mlTrainedModelPutBodyDefinitionLens,
    mlTrainedModelPutBodyDescriptionLens,
    mlTrainedModelPutBodyTagsLens,
    mlTrainedModelPutBodyMetadataLens,
    MlTrainedModelUpdateBody (..),
    defaultMlTrainedModelUpdateBody,
    mlTrainedModelUpdateBodyDescriptionLens,
    mlTrainedModelUpdateBodyDeprecatedLens,
    mlTrainedModelUpdateBodyMetadataLens,
    MlTrainedModelInferRequest (..),
    mlTrainedModelInferRequestDocsLens,

    -- * Query options
    MlTrainedModelOptions (..),
    defaultMlTrainedModelOptions,
    mlTrainedModelOptionsParams,
    mlTrainedModelOptionsFromLens,
    mlTrainedModelOptionsSizeLens,
    mlTrainedModelOptionsDecompressDefinitionLens,
    mlTrainedModelOptionsIncludeDefinitionLens,
    mlTrainedModelOptionsWaitForCompletionLens,
    mlTrainedModelOptionsPriorityLens,
    mlTrainedModelOptionsTimeoutLens,
    mlTrainedModelOptionsForceLens,
    mlTrainedModelOptionsThreadsLens,

    -- * Responses
    MlTrainedModelConfig (..),
    mlTrainedModelConfigModelIdLens,
    mlTrainedModelConfigCreatedByLens,
    mlTrainedModelConfigVersionLens,
    mlTrainedModelConfigDescriptionLens,
    mlTrainedModelConfigDeprecatedLens,
    mlTrainedModelConfigInferenceConfigLens,
    mlTrainedModelConfigExtrasLens,
    MlTrainedModelsResponse (..),
    mlTrainedModelsResponseCountLens,
    mlTrainedModelsResponseConfigsLens,
    MlTrainedModelStats (..),
    mlTrainedModelStatsModelIdLens,
    mlTrainedModelStatsExtrasLens,
    MlTrainedModelStatsResponse (..),
    mlTrainedModelStatsResponseCountLens,
    mlTrainedModelStatsResponseStatsLens,
    MlTrainedModelDefinition (..),
    mlTrainedModelDefinitionModelIdLens,
    mlTrainedModelDefinitionTotalDefinitionLengthLens,
    mlTrainedModelDefinitionDefinitionLens,
    mlTrainedModelDefinitionExtrasLens,
    MlTrainedModelInferResponse (..),
    mlTrainedModelInferResponseBodyLens,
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

-- | The @<model_id>@ path segment of
-- @\/_ml\/trained_models\/<model_id>@. Accepts a single id, a
-- comma-separated list, or a wildcard @"*"@; forwarded verbatim.
newtype MlTrainedModelId = MlTrainedModelId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unMlTrainedModelId :: MlTrainedModelId -> Text
unMlTrainedModelId (MlTrainedModelId x) = x

-- | The PUT request body for
-- @PUT \/_ml\/trained_models\/{model_id}@ (ml-put-trained-model). Exactly
-- one model source is required: @compressed_definition@ (a deflated,
-- base64-encoded string) or @definition@ (the full structured
-- @model_definition@). @inference_config@ is always required and carried
-- as an opaque 'Value'.
data MlTrainedModelPutBody = MlTrainedModelPutBody
  { mltmpInferenceConfig :: Value,
    mltmpCompressedDefinition :: Maybe Text,
    mltmpDefinition :: Maybe Value,
    mltmpDescription :: Maybe Text,
    mltmpTags :: Maybe [Text],
    mltmpMetadata :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | A PUT body carrying only the mandatory @inference_config@ and every
-- optional field 'Nothing'.
defaultMlTrainedModelPutBody :: MlTrainedModelPutBody
defaultMlTrainedModelPutBody =
  MlTrainedModelPutBody
    { mltmpInferenceConfig = object [],
      mltmpCompressedDefinition = Nothing,
      mltmpDefinition = Nothing,
      mltmpDescription = Nothing,
      mltmpTags = Nothing,
      mltmpMetadata = Nothing
    }

instance ToJSON MlTrainedModelPutBody where
  toJSON MlTrainedModelPutBody {..} =
    omitNulls
      [ "inference_config" .= mltmpInferenceConfig,
        "compressed_definition" .= mltmpCompressedDefinition,
        "definition" .= mltmpDefinition,
        "description" .= mltmpDescription,
        "tags" .= mltmpTags,
        "metadata" .= mltmpMetadata
      ]

instance FromJSON MlTrainedModelPutBody where
  parseJSON = withObject "MlTrainedModelPutBody" $ \o -> do
    cfg <- o .:? "inference_config"
    let mltmpInferenceConfig = maybe (object []) id cfg
    mltmpCompressedDefinition <- o .:? "compressed_definition"
    mltmpDefinition <- o .:? "definition"
    mltmpDescription <- o .:? "description"
    mltmpTags <- o .:? "tags"
    mltmpMetadata <- o .:? "metadata"
    pure MlTrainedModelPutBody {..}

mlTrainedModelPutBodyInferenceConfigLens :: Lens' MlTrainedModelPutBody Value
mlTrainedModelPutBodyInferenceConfigLens =
  lens mltmpInferenceConfig (\x y -> x {mltmpInferenceConfig = y})

mlTrainedModelPutBodyCompressedDefinitionLens :: Lens' MlTrainedModelPutBody (Maybe Text)
mlTrainedModelPutBodyCompressedDefinitionLens =
  lens mltmpCompressedDefinition (\x y -> x {mltmpCompressedDefinition = y})

mlTrainedModelPutBodyDefinitionLens :: Lens' MlTrainedModelPutBody (Maybe Value)
mlTrainedModelPutBodyDefinitionLens =
  lens mltmpDefinition (\x y -> x {mltmpDefinition = y})

mlTrainedModelPutBodyDescriptionLens :: Lens' MlTrainedModelPutBody (Maybe Text)
mlTrainedModelPutBodyDescriptionLens =
  lens mltmpDescription (\x y -> x {mltmpDescription = y})

mlTrainedModelPutBodyTagsLens :: Lens' MlTrainedModelPutBody (Maybe [Text])
mlTrainedModelPutBodyTagsLens =
  lens mltmpTags (\x y -> x {mltmpTags = y})

mlTrainedModelPutBodyMetadataLens :: Lens' MlTrainedModelPutBody (Maybe Value)
mlTrainedModelPutBodyMetadataLens =
  lens mltmpMetadata (\x y -> x {mltmpMetadata = y})

-- | The POST body for
-- @POST \/_ml\/trained_models\/{model_id}/_update@ (ml-update-trained-model).
-- Every field is optional.
data MlTrainedModelUpdateBody = MlTrainedModelUpdateBody
  { mltmubDescription :: Maybe Text,
    mltmubDeprecated :: Maybe Bool,
    mltmubMetadata :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | An empty update body — encodes to @{}@.
defaultMlTrainedModelUpdateBody :: MlTrainedModelUpdateBody
defaultMlTrainedModelUpdateBody =
  MlTrainedModelUpdateBody
    { mltmubDescription = Nothing,
      mltmubDeprecated = Nothing,
      mltmubMetadata = Nothing
    }

instance ToJSON MlTrainedModelUpdateBody where
  toJSON MlTrainedModelUpdateBody {..} =
    omitNulls
      [ "description" .= mltmubDescription,
        "deprecated" .= mltmubDeprecated,
        "metadata" .= mltmubMetadata
      ]

instance FromJSON MlTrainedModelUpdateBody where
  parseJSON = withObject "MlTrainedModelUpdateBody" $ \o ->
    MlTrainedModelUpdateBody
      <$> o .:? "description"
      <*> o .:? "deprecated"
      <*> o .:? "metadata"

mlTrainedModelUpdateBodyDescriptionLens :: Lens' MlTrainedModelUpdateBody (Maybe Text)
mlTrainedModelUpdateBodyDescriptionLens =
  lens mltmubDescription (\x y -> x {mltmubDescription = y})

mlTrainedModelUpdateBodyDeprecatedLens :: Lens' MlTrainedModelUpdateBody (Maybe Bool)
mlTrainedModelUpdateBodyDeprecatedLens =
  lens mltmubDeprecated (\x y -> x {mltmubDeprecated = y})

mlTrainedModelUpdateBodyMetadataLens :: Lens' MlTrainedModelUpdateBody (Maybe Value)
mlTrainedModelUpdateBodyMetadataLens =
  lens mltmubMetadata (\x y -> x {mltmubMetadata = y})

-- | The POST body for
-- @POST \/_ml\/trained_models\/{model_id}/_infer@ (ml-infer-trained-model).
-- The server accepts either a @docs@ array of objects or, for text
-- expansion models, a @text@ string; both are forwarded verbatim via the
-- opaque 'Value'.
data MlTrainedModelInferRequest = MlTrainedModelInferRequest
  { mltmirDocs :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON MlTrainedModelInferRequest where
  toJSON MlTrainedModelInferRequest {..} = mltmirDocs

instance FromJSON MlTrainedModelInferRequest where
  parseJSON v = pure $ MlTrainedModelInferRequest v

mlTrainedModelInferRequestDocsLens :: Lens' MlTrainedModelInferRequest Value
mlTrainedModelInferRequestDocsLens =
  lens mltmirDocs (\x y -> x {mltmirDocs = y})

-- | Optional URI query parameters shared across the trained model
-- endpoints: @from@ \/ @size@ (list pagination),
-- @decompress_definition@ \/ @include_definition@ (GET),
-- @wait_for_completion@ \/ @priority@ \/ @timeout@ (deploy\/start),
-- @force@ (undeploy\/stop) and @threads@ (deploy). Endpoints silently
-- ignore parameters that do not apply to them;
-- 'defaultMlTrainedModelOptions' renders no query string.
data MlTrainedModelOptions = MlTrainedModelOptions
  { mltooFrom :: Maybe Int,
    mltooSize :: Maybe Int,
    mltooDecompressDefinition :: Maybe Bool,
    mltooIncludeDefinition :: Maybe Bool,
    mltooWaitForCompletion :: Maybe Bool,
    mltooPriority :: Maybe Text,
    mltooTimeout :: Maybe Text,
    mltooForce :: Maybe Bool,
    mltooThreads :: Maybe Int
  }
  deriving stock (Eq, Show)

defaultMlTrainedModelOptions :: MlTrainedModelOptions
defaultMlTrainedModelOptions =
  MlTrainedModelOptions
    { mltooFrom = Nothing,
      mltooSize = Nothing,
      mltooDecompressDefinition = Nothing,
      mltooIncludeDefinition = Nothing,
      mltooWaitForCompletion = Nothing,
      mltooPriority = Nothing,
      mltooTimeout = Nothing,
      mltooForce = Nothing,
      mltooThreads = Nothing
    }

mlTrainedModelOptionsFromLens :: Lens' MlTrainedModelOptions (Maybe Int)
mlTrainedModelOptionsFromLens =
  lens mltooFrom (\x y -> x {mltooFrom = y})

mlTrainedModelOptionsSizeLens :: Lens' MlTrainedModelOptions (Maybe Int)
mlTrainedModelOptionsSizeLens =
  lens mltooSize (\x y -> x {mltooSize = y})

mlTrainedModelOptionsDecompressDefinitionLens :: Lens' MlTrainedModelOptions (Maybe Bool)
mlTrainedModelOptionsDecompressDefinitionLens =
  lens mltooDecompressDefinition (\x y -> x {mltooDecompressDefinition = y})

mlTrainedModelOptionsIncludeDefinitionLens :: Lens' MlTrainedModelOptions (Maybe Bool)
mlTrainedModelOptionsIncludeDefinitionLens =
  lens mltooIncludeDefinition (\x y -> x {mltooIncludeDefinition = y})

mlTrainedModelOptionsWaitForCompletionLens :: Lens' MlTrainedModelOptions (Maybe Bool)
mlTrainedModelOptionsWaitForCompletionLens =
  lens mltooWaitForCompletion (\x y -> x {mltooWaitForCompletion = y})

mlTrainedModelOptionsPriorityLens :: Lens' MlTrainedModelOptions (Maybe Text)
mlTrainedModelOptionsPriorityLens =
  lens mltooPriority (\x y -> x {mltooPriority = y})

mlTrainedModelOptionsTimeoutLens :: Lens' MlTrainedModelOptions (Maybe Text)
mlTrainedModelOptionsTimeoutLens =
  lens mltooTimeout (\x y -> x {mltooTimeout = y})

mlTrainedModelOptionsForceLens :: Lens' MlTrainedModelOptions (Maybe Bool)
mlTrainedModelOptionsForceLens =
  lens mltooForce (\x y -> x {mltooForce = y})

mlTrainedModelOptionsThreadsLens :: Lens' MlTrainedModelOptions (Maybe Int)
mlTrainedModelOptionsThreadsLens =
  lens mltooThreads (\x y -> x {mltooThreads = y})

-- | Render 'MlTrainedModelOptions' as a list of @(key, value)@ query
-- parameters suitable for 'withQueries'. 'Nothing' fields are omitted.
mlTrainedModelOptionsParams :: MlTrainedModelOptions -> [(Text, Maybe Text)]
mlTrainedModelOptionsParams MlTrainedModelOptions {..} =
  catMaybes
    [ (("from",) . Just . intText) <$> mltooFrom,
      (("size",) . Just . intText) <$> mltooSize,
      (("decompress_definition",) . Just . boolText) <$> mltooDecompressDefinition,
      (("include_definition",) . Just . boolText) <$> mltooIncludeDefinition,
      (("wait_for_completion",) . Just . boolText) <$> mltooWaitForCompletion,
      (("priority",) . Just) <$> mltooPriority,
      (("timeout",) . Just) <$> mltooTimeout,
      (("force",) . Just . boolText) <$> mltooForce,
      (("threads",) . Just . intText) <$> mltooThreads
    ]
  where
    boolText b = if b then "true" else "false"
    intText = T.pack . show

-- | The stored configuration of a single trained model, as returned by
-- @GET \/_ml\/trained_models[\/{model_id}]@ (the @trained_model_configs@
-- array entry). The envelope is typed; @inference_config@ is the opaque
-- 'Value' (its shape varies by model kind — regression, classification,
-- text_expansion, …) and everything else lands in 'mltmcExtras'.
data MlTrainedModelConfig = MlTrainedModelConfig
  { mltmcModelId :: Maybe Text,
    mltmcCreatedBy :: Maybe Text,
    mltmcVersion :: Maybe Text,
    mltmcDescription :: Maybe Text,
    mltmcDeprecated :: Maybe Bool,
    mltmcInferenceConfig :: Maybe Value,
    mltmcExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownConfigKeys :: [Key]
knownConfigKeys =
  [ "model_id",
    "created_by",
    "version",
    "description",
    "deprecated",
    "inference_config"
  ]

instance ToJSON MlTrainedModelConfig where
  toJSON MlTrainedModelConfig {..} =
    omitNulls $
      [ "model_id" .= mltmcModelId,
        "created_by" .= mltmcCreatedBy,
        "version" .= mltmcVersion,
        "description" .= mltmcDescription,
        "deprecated" .= mltmcDeprecated,
        "inference_config" .= mltmcInferenceConfig
      ]
        ++ maybe [] KeyMap.toList mltmcExtras

instance FromJSON MlTrainedModelConfig where
  parseJSON = withObject "MlTrainedModelConfig" $ \o -> do
    mltmcModelId <- o .:? "model_id"
    mltmcCreatedBy <- o .:? "created_by"
    mltmcVersion <- o .:? "version"
    mltmcDescription <- o .:? "description"
    mltmcDeprecated <- o .:? "deprecated"
    mltmcInferenceConfig <- o .:? "inference_config"
    let extras = deleteSeveral knownConfigKeys o
        mltmcExtras = if null extras then Nothing else Just extras
    pure MlTrainedModelConfig {..}

mlTrainedModelConfigModelIdLens :: Lens' MlTrainedModelConfig (Maybe Text)
mlTrainedModelConfigModelIdLens =
  lens mltmcModelId (\x y -> x {mltmcModelId = y})

mlTrainedModelConfigCreatedByLens :: Lens' MlTrainedModelConfig (Maybe Text)
mlTrainedModelConfigCreatedByLens =
  lens mltmcCreatedBy (\x y -> x {mltmcCreatedBy = y})

mlTrainedModelConfigVersionLens :: Lens' MlTrainedModelConfig (Maybe Text)
mlTrainedModelConfigVersionLens =
  lens mltmcVersion (\x y -> x {mltmcVersion = y})

mlTrainedModelConfigDescriptionLens :: Lens' MlTrainedModelConfig (Maybe Text)
mlTrainedModelConfigDescriptionLens =
  lens mltmcDescription (\x y -> x {mltmcDescription = y})

mlTrainedModelConfigDeprecatedLens :: Lens' MlTrainedModelConfig (Maybe Bool)
mlTrainedModelConfigDeprecatedLens =
  lens mltmcDeprecated (\x y -> x {mltmcDeprecated = y})

mlTrainedModelConfigInferenceConfigLens :: Lens' MlTrainedModelConfig (Maybe Value)
mlTrainedModelConfigInferenceConfigLens =
  lens mltmcInferenceConfig (\x y -> x {mltmcInferenceConfig = y})

mlTrainedModelConfigExtrasLens :: Lens' MlTrainedModelConfig (Maybe (KeyMap.KeyMap Value))
mlTrainedModelConfigExtrasLens =
  lens mltmcExtras (\x y -> x {mltmcExtras = y})

-- | Response body of @GET \/_ml\/trained_models[\/{model_id}]@. The
-- @count@ defaults to the length of @trained_model_configs@ when the
-- server omits it; the array defaults to @[]@.
data MlTrainedModelsResponse = MlTrainedModelsResponse
  { mltrCount :: Maybe Int,
    mltrConfigs :: [MlTrainedModelConfig]
  }
  deriving stock (Eq, Show)

instance ToJSON MlTrainedModelsResponse where
  toJSON MlTrainedModelsResponse {..} =
    omitNulls
      [ "count" .= mltrCount,
        "trained_model_configs" .= mltrConfigs
      ]

instance FromJSON MlTrainedModelsResponse where
  parseJSON = withObject "MlTrainedModelsResponse" $ \o -> do
    mltrConfigs <- o .:? "trained_model_configs" .!= []
    mCount <- o .:? "count"
    let mltrCount = mCount <|> Just (length mltrConfigs)
    pure MlTrainedModelsResponse {..}

mlTrainedModelsResponseCountLens :: Lens' MlTrainedModelsResponse (Maybe Int)
mlTrainedModelsResponseCountLens =
  lens mltrCount (\x y -> x {mltrCount = y})

mlTrainedModelsResponseConfigsLens :: Lens' MlTrainedModelsResponse [MlTrainedModelConfig]
mlTrainedModelsResponseConfigsLens =
  lens mltrConfigs (\x y -> x {mltrConfigs = y})

-- | The per-model entry in the @trained_model_stats@ array of a stats
-- response. Only @model_id@ is typed; the large, volatile deployment
-- statistics (@deployment_stats@, @model_size_bytes@, @node_count@, ...)
-- are folded into 'mltmsExtras'.
data MlTrainedModelStats = MlTrainedModelStats
  { mltmsModelId :: Maybe Text,
    mltmsExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownStatsKeys :: [Key]
knownStatsKeys = ["model_id"]

instance ToJSON MlTrainedModelStats where
  toJSON MlTrainedModelStats {..} =
    omitNulls $
      [ "model_id" .= mltmsModelId
      ]
        ++ maybe [] KeyMap.toList mltmsExtras

instance FromJSON MlTrainedModelStats where
  parseJSON = withObject "MlTrainedModelStats" $ \o -> do
    mltmsModelId <- o .:? "model_id"
    let extras = deleteSeveral knownStatsKeys o
        mltmsExtras = if null extras then Nothing else Just extras
    pure MlTrainedModelStats {..}

mlTrainedModelStatsModelIdLens :: Lens' MlTrainedModelStats (Maybe Text)
mlTrainedModelStatsModelIdLens =
  lens mltmsModelId (\x y -> x {mltmsModelId = y})

mlTrainedModelStatsExtrasLens :: Lens' MlTrainedModelStats (Maybe (KeyMap.KeyMap Value))
mlTrainedModelStatsExtrasLens =
  lens mltmsExtras (\x y -> x {mltmsExtras = y})

-- | Response body of @GET \/_ml\/trained_models\/{model_id}/_stats@. The
-- @count@ defaults to the length of @trained_model_stats@ when absent.
data MlTrainedModelStatsResponse = MlTrainedModelStatsResponse
  { mltsrCount :: Maybe Int,
    mltsrStats :: [MlTrainedModelStats]
  }
  deriving stock (Eq, Show)

instance ToJSON MlTrainedModelStatsResponse where
  toJSON MlTrainedModelStatsResponse {..} =
    omitNulls
      [ "count" .= mltsrCount,
        "trained_model_stats" .= mltsrStats
      ]

instance FromJSON MlTrainedModelStatsResponse where
  parseJSON = withObject "MlTrainedModelStatsResponse" $ \o -> do
    mltsrStats <- o .:? "trained_model_stats" .!= []
    mCount <- o .:? "count"
    let mltsrCount = mCount <|> Just (length mltsrStats)
    pure MlTrainedModelStatsResponse {..}

mlTrainedModelStatsResponseCountLens :: Lens' MlTrainedModelStatsResponse (Maybe Int)
mlTrainedModelStatsResponseCountLens =
  lens mltsrCount (\x y -> x {mltsrCount = y})

mlTrainedModelStatsResponseStatsLens :: Lens' MlTrainedModelStatsResponse [MlTrainedModelStats]
mlTrainedModelStatsResponseStatsLens =
  lens mltsrStats (\x y -> x {mltsrStats = y})

-- | Response body of @GET \/_ml\/trained_models\/{model_id}/definition@
-- (ml-get-trained-model-definition). The @model_definition@ payload is
-- large and streamed in parts; it is carried here as an opaque 'Value'.
data MlTrainedModelDefinition = MlTrainedModelDefinition
  { mltmdModelId :: Maybe Text,
    mltmdTotalDefinitionLength :: Maybe Scientific,
    mltmdDefinition :: Maybe Value,
    mltmdExtras :: Maybe (KeyMap.KeyMap Value)
  }
  deriving stock (Eq, Show)

knownDefinitionKeys :: [Key]
knownDefinitionKeys =
  [ "model_id",
    "total_definition_length",
    "model_definition"
  ]

instance ToJSON MlTrainedModelDefinition where
  toJSON MlTrainedModelDefinition {..} =
    omitNulls $
      [ "model_id" .= mltmdModelId,
        "total_definition_length" .= mltmdTotalDefinitionLength,
        "model_definition" .= mltmdDefinition
      ]
        ++ maybe [] KeyMap.toList mltmdExtras

instance FromJSON MlTrainedModelDefinition where
  parseJSON = withObject "MlTrainedModelDefinition" $ \o -> do
    mltmdModelId <- o .:? "model_id"
    mltmdTotalDefinitionLength <- o .:? "total_definition_length"
    mltmdDefinition <- o .:? "model_definition"
    let extras = deleteSeveral knownDefinitionKeys o
        mltmdExtras = if null extras then Nothing else Just extras
    pure MlTrainedModelDefinition {..}

mlTrainedModelDefinitionModelIdLens :: Lens' MlTrainedModelDefinition (Maybe Text)
mlTrainedModelDefinitionModelIdLens =
  lens mltmdModelId (\x y -> x {mltmdModelId = y})

mlTrainedModelDefinitionTotalDefinitionLengthLens :: Lens' MlTrainedModelDefinition (Maybe Scientific)
mlTrainedModelDefinitionTotalDefinitionLengthLens =
  lens mltmdTotalDefinitionLength (\x y -> x {mltmdTotalDefinitionLength = y})

mlTrainedModelDefinitionDefinitionLens :: Lens' MlTrainedModelDefinition (Maybe Value)
mlTrainedModelDefinitionDefinitionLens =
  lens mltmdDefinition (\x y -> x {mltmdDefinition = y})

mlTrainedModelDefinitionExtrasLens :: Lens' MlTrainedModelDefinition (Maybe (KeyMap.KeyMap Value))
mlTrainedModelDefinitionExtrasLens =
  lens mltmdExtras (\x y -> x {mltmdExtras = y})

-- | Response body of @POST \/_ml\/trained_models\/{model_id}/_infer@. The
-- predicted payload is model-kind-dependent (a @predicted_value@ number
-- for regression, a @results@ array for classification, a
-- @predicted_value@ token-weight map for text expansion, …), so the whole
-- response body is carried verbatim as an opaque 'Value'.
data MlTrainedModelInferResponse = MlTrainedModelInferResponse
  { mltmirBody :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON MlTrainedModelInferResponse where
  toJSON MlTrainedModelInferResponse {..} = mltmirBody

instance FromJSON MlTrainedModelInferResponse where
  parseJSON v = pure $ MlTrainedModelInferResponse v

mlTrainedModelInferResponseBodyLens :: Lens' MlTrainedModelInferResponse Value
mlTrainedModelInferResponseBodyLens =
  lens mltmirBody (\x y -> x {mltmirBody = y})
