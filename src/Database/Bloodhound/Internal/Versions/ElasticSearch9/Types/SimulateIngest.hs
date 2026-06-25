{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.SimulateIngest
-- Description : Types for the Elasticsearch simulate-ingest v2 API
--
-- Defines the request and response shapes for the simulate-ingest v2
-- endpoint (experimental since 8.12), distinct from the older
-- @POST /_ingest/pipeline/{id}/_simulate@ pipeline-simulation API:
--
-- * @POST /_ingest/_simulate@
-- * @POST /_ingest/{index}/_simulate@  (query params: @pipeline@,
--   @merge_type=index|template@)
--
-- Unlike the pipeline simulate API, simulate-ingest v2 resolves index
-- templates, component templates and mappings against the supplied
-- documents, returning the @executed_pipelines@ and the
-- @effective_mapping@ for each document.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/operation/operation-simulate-ingest>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.SimulateIngest
  ( -- * Query options
    SimulateIngestMergeType (..),
    simulateIngestMergeTypeToText,
    simulateIngestMergeTypeFromText,
    SimulateIngestOptions (..),
    defaultSimulateIngestOptions,
    simulateIngestOptionsParams,
    simulateIngestOptionsPipelineLens,
    simulateIngestOptionsMergeTypeLens,

    -- * Request body
    SimulateIngestDoc (..),
    simulateIngestDocIdLens,
    simulateIngestDocIndexLens,
    simulateIngestDocSourceLens,
    SimulateIngestRequest (..),
    simulateIngestRequestDocsLens,
    simulateIngestRequestComponentTemplateSubstitutionsLens,
    simulateIngestRequestIndexTemplateSubstitutionsLens,
    simulateIngestRequestMappingAdditionLens,

    -- * Response body
    SimulateIngestResponseInner (..),
    simulateIngestResponseInnerIdLens,
    simulateIngestResponseInnerIndexLens,
    simulateIngestResponseInnerSourceLens,
    simulateIngestResponseInnerExecutedPipelinesLens,
    simulateIngestResponseInnerIgnoredFieldsLens,
    simulateIngestResponseInnerErrorLens,
    simulateIngestResponseInnerEffectiveMappingLens,
    SimulateIngestResponseDoc (..),
    simulateIngestResponseDocDocLens,
    SimulateIngestResponse (..),
    simulateIngestResponseDocsLens,
  )
where

import Data.Aeson
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports

-- | The @merge_type@ query parameter of the simulate-ingest endpoints,
-- controlling how the supplied and existing templates are merged.
data SimulateIngestMergeType
  = SimulateIngestMergeIndex
  | SimulateIngestMergeTemplate
  deriving stock (Eq, Show, Bounded, Enum)

simulateIngestMergeTypeToText :: SimulateIngestMergeType -> Text
simulateIngestMergeTypeToText SimulateIngestMergeIndex = "index"
simulateIngestMergeTypeToText SimulateIngestMergeTemplate = "template"

simulateIngestMergeTypeFromText :: Text -> Maybe SimulateIngestMergeType
simulateIngestMergeTypeFromText "index" = Just SimulateIngestMergeIndex
simulateIngestMergeTypeFromText "template" = Just SimulateIngestMergeTemplate
simulateIngestMergeTypeFromText _ = Nothing

-- | Optional URI query parameters for the simulate-ingest endpoints:
-- @pipeline@ (an explicit pipeline id to run) and @merge_type@.
data SimulateIngestOptions = SimulateIngestOptions
  { sioPipeline :: Maybe Text,
    sioMergeType :: Maybe SimulateIngestMergeType
  }
  deriving stock (Eq, Show)

-- | 'SimulateIngestOptions' with both fields set to 'Nothing'. Renders no
-- query parameters.
defaultSimulateIngestOptions :: SimulateIngestOptions
defaultSimulateIngestOptions =
  SimulateIngestOptions
    { sioPipeline = Nothing,
      sioMergeType = Nothing
    }

simulateIngestOptionsPipelineLens :: Lens' SimulateIngestOptions (Maybe Text)
simulateIngestOptionsPipelineLens =
  lens sioPipeline (\x y -> x {sioPipeline = y})

simulateIngestOptionsMergeTypeLens :: Lens' SimulateIngestOptions (Maybe SimulateIngestMergeType)
simulateIngestOptionsMergeTypeLens =
  lens sioMergeType (\x y -> x {sioMergeType = y})

-- | Render 'SimulateIngestOptions' as a list of @(key, value)@ query
-- parameters suitable for 'withQueries'. 'Nothing' fields are omitted,
-- so 'defaultSimulateIngestOptions' produces @[]@.
simulateIngestOptionsParams :: SimulateIngestOptions -> [(Text, Maybe Text)]
simulateIngestOptionsParams SimulateIngestOptions {..} =
  catMaybes
    [ ("pipeline",) . Just <$> sioPipeline,
      ("merge_type",) . Just . simulateIngestMergeTypeToText <$> sioMergeType
    ]

-- | A single input document in the simulate-ingest request body. The
-- wire shape is @{"_id": "...", "_index": "...", "_source": {...}}@;
-- only @_source@ is required, @_id@ and @_index@ are optional.
data SimulateIngestDoc = SimulateIngestDoc
  { sidId :: Maybe Text,
    sidIndex :: Maybe Text,
    sidSource :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SimulateIngestDoc where
  toJSON SimulateIngestDoc {..} =
    omitNulls
      [ "_id" .= sidId,
        "_index" .= sidIndex,
        "_source" .= sidSource
      ]

instance FromJSON SimulateIngestDoc where
  parseJSON = withObject "SimulateIngestDoc" $ \o ->
    SimulateIngestDoc
      <$> o .:? "_id"
      <*> o .:? "_index"
      <*> o .: "_source"

simulateIngestDocIdLens :: Lens' SimulateIngestDoc (Maybe Text)
simulateIngestDocIdLens =
  lens sidId (\x y -> x {sidId = y})

simulateIngestDocIndexLens :: Lens' SimulateIngestDoc (Maybe Text)
simulateIngestDocIndexLens =
  lens sidIndex (\x y -> x {sidIndex = y})

simulateIngestDocSourceLens :: Lens' SimulateIngestDoc Value
simulateIngestDocSourceLens =
  lens sidSource (\x y -> x {sidSource = y})

-- | The top-level simulate-ingest request body. @docs@ is the mandatory
-- list of 'SimulateIngestDoc's; the three substitution\/addition objects
-- are optional template/mapping overrides carried as opaque 'Value's.
data SimulateIngestRequest = SimulateIngestRequest
  { sirDocs :: [SimulateIngestDoc],
    sirComponentTemplateSubstitutions :: Maybe Value,
    sirIndexTemplateSubstitutions :: Maybe Value,
    sirMappingAddition :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON SimulateIngestRequest where
  toJSON SimulateIngestRequest {..} =
    object $
      "docs" .= sirDocs
        : [ pair
            | pair <-
                [ "component_template_substitutions" .= sirComponentTemplateSubstitutions,
                  "index_template_substitutions" .= sirIndexTemplateSubstitutions,
                  "mapping_addition" .= sirMappingAddition
                ],
              keep pair
          ]
    where
      -- The @docs@ array is a required key, so it is emitted unconditionally
      -- (even when empty); only the optional substitution objects are dropped
      -- when 'Nothing'. Note that 'omitNulls' cannot be used here because it
      -- also strips empty arrays, which would silently drop an empty @docs@.
      keep (_, Null) = False
      keep _ = True

instance FromJSON SimulateIngestRequest where
  parseJSON = withObject "SimulateIngestRequest" $ \o ->
    SimulateIngestRequest
      <$> o .:? "docs" .!= []
      <*> o .:? "component_template_substitutions"
      <*> o .:? "index_template_substitutions"
      <*> o .:? "mapping_addition"

simulateIngestRequestDocsLens :: Lens' SimulateIngestRequest [SimulateIngestDoc]
simulateIngestRequestDocsLens =
  lens sirDocs (\x y -> x {sirDocs = y})

simulateIngestRequestComponentTemplateSubstitutionsLens :: Lens' SimulateIngestRequest (Maybe Value)
simulateIngestRequestComponentTemplateSubstitutionsLens =
  lens sirComponentTemplateSubstitutions (\x y -> x {sirComponentTemplateSubstitutions = y})

simulateIngestRequestIndexTemplateSubstitutionsLens :: Lens' SimulateIngestRequest (Maybe Value)
simulateIngestRequestIndexTemplateSubstitutionsLens =
  lens sirIndexTemplateSubstitutions (\x y -> x {sirIndexTemplateSubstitutions = y})

simulateIngestRequestMappingAdditionLens :: Lens' SimulateIngestRequest (Maybe Value)
simulateIngestRequestMappingAdditionLens =
  lens sirMappingAddition (\x y -> x {sirMappingAddition = y})

-- | The inner @doc@ object of a simulate-ingest response entry. The
-- server typically emits @_id@, @_index@, @_source@ and
-- @executed_pipelines@; @ignored_fields@, @error@ and
-- @effective_mapping@ are optional. All fields are decoded leniently
-- (the identity fields are 'Maybe' to tolerate entries that omit them),
-- and the optional objects are carried as opaque 'Value's.
data SimulateIngestResponseInner = SimulateIngestResponseInner
  { siriId :: Maybe Text,
    siriIndex :: Maybe Text,
    siriSource :: Maybe Value,
    siriExecutedPipelines :: [Text],
    siriIgnoredFields :: Maybe Value,
    siriError :: Maybe Value,
    siriEffectiveMapping :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON SimulateIngestResponseInner where
  toJSON SimulateIngestResponseInner {..} =
    object $
      "executed_pipelines" .= siriExecutedPipelines
        : [ pair
            | pair <-
                [ "_id" .= siriId,
                  "_index" .= siriIndex,
                  "_source" .= siriSource,
                  "ignored_fields" .= siriIgnoredFields,
                  "error" .= siriError,
                  "effective_mapping" .= siriEffectiveMapping
                ],
              keep pair
          ]
    where
      -- @executed_pipelines@ is emitted unconditionally (even when empty)
      -- because 'omitNulls' would otherwise strip an empty array. The
      -- identity fields ('Maybe') and optional objects are dropped when
      -- 'Nothing'.
      keep (_, Null) = False
      keep _ = True

instance FromJSON SimulateIngestResponseInner where
  parseJSON = withObject "SimulateIngestResponseInner" $ \o ->
    SimulateIngestResponseInner
      <$> o .:? "_id"
      <*> o .:? "_index"
      <*> o .:? "_source"
      <*> o .:? "executed_pipelines" .!= []
      <*> o .:? "ignored_fields"
      <*> o .:? "error"
      <*> o .:? "effective_mapping"

simulateIngestResponseInnerIdLens :: Lens' SimulateIngestResponseInner (Maybe Text)
simulateIngestResponseInnerIdLens =
  lens siriId (\x y -> x {siriId = y})

simulateIngestResponseInnerIndexLens :: Lens' SimulateIngestResponseInner (Maybe Text)
simulateIngestResponseInnerIndexLens =
  lens siriIndex (\x y -> x {siriIndex = y})

simulateIngestResponseInnerSourceLens :: Lens' SimulateIngestResponseInner (Maybe Value)
simulateIngestResponseInnerSourceLens =
  lens siriSource (\x y -> x {siriSource = y})

simulateIngestResponseInnerExecutedPipelinesLens :: Lens' SimulateIngestResponseInner [Text]
simulateIngestResponseInnerExecutedPipelinesLens =
  lens siriExecutedPipelines (\x y -> x {siriExecutedPipelines = y})

simulateIngestResponseInnerIgnoredFieldsLens :: Lens' SimulateIngestResponseInner (Maybe Value)
simulateIngestResponseInnerIgnoredFieldsLens =
  lens siriIgnoredFields (\x y -> x {siriIgnoredFields = y})

simulateIngestResponseInnerErrorLens :: Lens' SimulateIngestResponseInner (Maybe Value)
simulateIngestResponseInnerErrorLens =
  lens siriError (\x y -> x {siriError = y})

simulateIngestResponseInnerEffectiveMappingLens :: Lens' SimulateIngestResponseInner (Maybe Value)
simulateIngestResponseInnerEffectiveMappingLens =
  lens siriEffectiveMapping (\x y -> x {siriEffectiveMapping = y})

-- | A single entry of the simulate-ingest @docs@ response array; the
-- server wraps each result in a @doc@ key.
newtype SimulateIngestResponseDoc = SimulateIngestResponseDoc
  { srdDoc :: SimulateIngestResponseInner
  }
  deriving stock (Eq, Show)

instance ToJSON SimulateIngestResponseDoc where
  toJSON SimulateIngestResponseDoc {..} =
    object ["doc" .= srdDoc]

instance FromJSON SimulateIngestResponseDoc where
  parseJSON = withObject "SimulateIngestResponseDoc" $ \o ->
    SimulateIngestResponseDoc <$> o .: "doc"

simulateIngestResponseDocDocLens :: Lens' SimulateIngestResponseDoc SimulateIngestResponseInner
simulateIngestResponseDocDocLens =
  lens srdDoc (\x y -> x {srdDoc = y})

-- | Response body of the simulate-ingest endpoints: a @docs@ array of
-- 'SimulateIngestResponseDoc'. An empty or missing array decodes to @[]@.
newtype SimulateIngestResponse = SimulateIngestResponse
  { sirResponseDocs :: [SimulateIngestResponseDoc]
  }
  deriving stock (Eq, Show)
  deriving newtype (Semigroup, Monoid)

instance ToJSON SimulateIngestResponse where
  toJSON SimulateIngestResponse {..} =
    object ["docs" .= sirResponseDocs]

instance FromJSON SimulateIngestResponse where
  parseJSON = withObject "SimulateIngestResponse" $ \o ->
    SimulateIngestResponse <$> o .:? "docs" .!= []

simulateIngestResponseDocsLens :: Lens' SimulateIngestResponse [SimulateIngestResponseDoc]
simulateIngestResponseDocsLens =
  lens sirResponseDocs (\x y -> x {sirResponseDocs = y})
