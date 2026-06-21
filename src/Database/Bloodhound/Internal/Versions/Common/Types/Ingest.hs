{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Ingest
-- Description : Types for the Elasticsearch Ingest Pipeline API
--
-- Defines the request and response shapes for the ES ingest pipeline
-- @PUT \/_ingest\/pipeline\/{id}@, @GET /_ingest/pipeline[\/{id}]@,
-- @DELETE /_ingest/pipeline/{id}@ and
-- @POST /_ingest/pipeline[\/{id}]\/_simulate@ endpoints. Ingest pipelines
-- ship in Elasticsearch 5.0 and later (ES7\/ES8\/ES9 share the same
-- surface, and OpenSearch 1.x\/2.x\/3.x also support them), which is why
-- these types live in the Common layer alongside the ILM\/SLM types.
--
-- Like 'Database.Bloodhound.Internal.Versions.Common.Types.SLM.SLMPolicy',
-- an 'IngestPipeline' body is sent at the top level of the request — ES
-- does @not@ wrap the pipeline under a @pipeline@ key in the PUT body
-- (the @pipeline@ key only appears inside the simulate request body,
-- where it represents an inline pipeline definition). The pipeline body
-- is carried as an opaque 'Value' until a typed schema lands (the same
-- treatment already used for 'ILMPolicy').
--
-- The ES ingest @GET /_ingest/pipeline[\/{id}]@ response is keyed by
-- pipeline id: the JSON object's /keys/ are the pipeline ids and its
-- /values/ are the pipeline bodies. 'IngestPipelineInfo''s 'FromJSON'
-- therefore fills 'ingestPipelineInfoId' with a placeholder (@""@) that
-- the list-decoding wrapper in
-- "Database.Bloodhound.Common.Requests" overrides with the actual key.
-- This mirrors 'Database.Bloodhound.Internal.Versions.Common.Types.ILM.ILMPolicyInfo'.
module Database.Bloodhound.Internal.Versions.Common.Types.Ingest
  ( PipelineId (..),
    IngestPipeline (..),
    IngestPipelineInfo (..),
    IngestPipelines (..),
    SimulateIngestPipelineRequest (..),
    SimulateResult (..),
    GrokPatterns (..),

    -- * Optics
    ingestPipelineBodyLens,
    ingestPipelineInfoIdLens,
    ingestPipelineInfoVersionLens,
    ingestPipelineInfoDescriptionLens,
    ingestPipelineInfoLastModifiedLens,
    ingestPipelineInfoProcessorsLens,
    ingestPipelinesListLens,
    simulateIngestPipelineRequestPipelineLens,
    simulateIngestPipelineRequestDocsLens,
    simulateResultBodyLens,
    grokPatternsMapLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Database.Bloodhound.Internal.Utils.Imports

-- | Identifies an ingest pipeline in the @\/_ingest\/pipeline\/{id}@ URL
-- path. Wraps 'Text' so it round-trips through JSON as a bare string but
-- is distinct at the Haskell type level from
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ILM.ILMPolicyId'
-- (index lifecycle policies) and
-- 'Database.Bloodhound.Internal.Versions.Common.Types.SLM.SLMPolicyId'
-- (snapshot lifecycle policies).
newtype PipelineId = PipelineId {unPipelineId :: Text}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Request body of @PUT /_ingest/pipeline\/{id}@. ES accepts the pipeline
-- fields (@description@, @processors@, optional @version@, @on_failure@,
-- ...) at the top level of the body — there is @no@ @pipeline@ wrapper
-- like ILM has. The body is therefore carried as an opaque 'Value' that
-- 'ToJSON' emits verbatim; a typed ingest pipeline schema (modeling the
-- ~30 processor types) is tracked as a follow-up. 'FromJSON' rejects
-- non-objects so that @decode "[1,2,3]" :: Maybe IngestPipeline@ yields
-- 'Nothing', protecting callers from trivially malformed input. This
-- follows the 'SLMPolicy' precedent.
newtype IngestPipeline = IngestPipeline {unIngestPipeline :: Value}
  deriving stock (Eq, Show)

instance ToJSON IngestPipeline where
  toJSON (IngestPipeline body) = body

instance FromJSON IngestPipeline where
  parseJSON = withObject "IngestPipeline" (pure . IngestPipeline . Object)

-- | A single pipeline entry as returned by @GET /_ingest/pipeline[\/{id}]@.
-- The @processors@ array is the meat of a pipeline (each processor is one
-- of ~30 types — @set@, @uppercase@, @grok@, @script@, ...). It is
-- carried as an opaque 'Value' pending a typed schema, matching the ILM
-- precedent for policy bodies.
data IngestPipelineInfo = IngestPipelineInfo
  { -- | Filled with @""@ by 'FromJSON'; the real id is the JSON object key
    -- in the outer response and is stamped in by 'IngestPolicies''
    -- 'FromJSON' wrapper.
    ingestPipelineInfoId :: PipelineId,
    ingestPipelineInfoVersion :: Maybe Int,
    ingestPipelineInfoDescription :: Maybe Text,
    -- | ISO-8601 timestamp of the last modifying PUT. ES emits this as a
    -- 'String'; absent on never-modified pipelines.
    ingestPipelineInfoLastModified :: Maybe Text,
    ingestPipelineInfoProcessors :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | The id is the JSON object key in the outer response, not a field inside
-- the value; 'ingestPipelineInfoId' is therefore filled with @""@ here and
-- the list-decoding wrapper in "Database.Bloodhound.Common.Requests"
-- overwrites it with the real key — exactly the ILM placeholder trick.
instance FromJSON IngestPipelineInfo where
  parseJSON = withObject "IngestPipelineInfo" $ \o -> do
    ingestPipelineInfoVersion <- o .:? "version"
    ingestPipelineInfoDescription <- o .:? "description"
    ingestPipelineInfoLastModified <- o .:? "last_modified"
    ingestPipelineInfoProcessors <- o .:? "processors"
    return IngestPipelineInfo {ingestPipelineInfoId = PipelineId "", ..}

instance ToJSON IngestPipelineInfo where
  toJSON IngestPipelineInfo {..} =
    omitNulls $
      catMaybes
        [ fmap ("version" .=) ingestPipelineInfoVersion,
          fmap ("description" .=) ingestPipelineInfoDescription,
          fmap ("last_modified" .=) ingestPipelineInfoLastModified,
          fmap ("processors" .=) ingestPipelineInfoProcessors
        ]

-- | The response body of @GET /_ingest/pipeline[\/{id}]@. ES keys the
-- response by pipeline id, so the JSON is an object whose keys are ids
-- and whose values are the pipeline bodies. The 'FromJSON' walks the
-- keys and folds each one into the corresponding 'IngestPipelineInfo'
-- (overriding the placeholder id set by 'IngestPipelineInfo''s own
-- decoder). Round-trip the whole 'IngestPipelines' through
-- @encode . decode@ to preserve ids.
newtype IngestPipelines = IngestPipelines {unIngestPipelines :: [IngestPipelineInfo]}
  deriving stock (Eq, Show)

instance FromJSON IngestPipelines where
  parseJSON = withObject "Collection of IngestPipelineInfo" parse
    where
      parse = fmap IngestPipelines . mapM stamp . KM.toList
      stamp (rawId, v) = do
        p <- parseJSON v
        return p {ingestPipelineInfoId = PipelineId (toText rawId)}

instance ToJSON IngestPipelines where
  toJSON (IngestPipelines ps) =
    Object . KM.fromList $
      [ (fromText (unPipelineId (ingestPipelineInfoId p)), toJSON p)
        | p <- ps
      ]

-- | Request body of @POST /_ingest/pipeline[\/{id}]\/_simulate@. The
-- @pipeline@ field carries an inline pipeline definition and is @optional@
-- when a 'PipelineId' is in the request path (the stored pipeline is used
-- as a default); it is @required@ when the request path omits the id.
-- The 'simulateIngestPipeline' request builder always serializes the
-- carried pipeline (the public API forces an 'IngestPipeline' argument),
-- which is a slight simplification over the real ES API and tracked as a
-- follow-up. The @docs@ array is required; each entry is a free-form
-- object that ES enriches with @_index@\/@_id@\/@_source@ fields.
data SimulateIngestPipelineRequest = SimulateIngestPipelineRequest
  { simulateIngestPipelineRequestPipeline :: Maybe IngestPipeline,
    simulateIngestPipelineRequestDocs :: [Value]
  }
  deriving stock (Eq, Show)

instance ToJSON SimulateIngestPipelineRequest where
  toJSON SimulateIngestPipelineRequest {..} =
    object $
      catMaybes
        [ fmap ("pipeline" .=) simulateIngestPipelineRequestPipeline,
          Just ("docs" .= simulateIngestPipelineRequestDocs)
        ]

instance FromJSON SimulateIngestPipelineRequest where
  parseJSON = withObject "SimulateIngestPipelineRequest" $ \o -> do
    simulateIngestPipelineRequestPipeline <- o .:? "pipeline"
    simulateIngestPipelineRequestDocs <- o .:? "docs" .!= []
    return SimulateIngestPipelineRequest {..}

-- | Response body of @POST /_ingest/pipeline[\/{id}]\/_simulate@. In the
-- default non-verbose shape ES returns a @docs@ array of per-document
-- results, each carrying the transformed @_source@ under a @doc@ key; in
-- the @?verbose=true@ shape each entry nests a @processor_results@ array
-- with one entry per processor. Both shapes (and the per-processor error
-- reporting) are kept as an opaque 'Value' pending a typed schema — the
-- same approach used for 'ILMPolicy'.
newtype SimulateResult = SimulateResult {unSimulateResult :: Value}
  deriving stock (Eq, Show)

instance ToJSON SimulateResult where
  toJSON (SimulateResult body) = body

instance FromJSON SimulateResult where
  parseJSON = withObject "SimulateResult" (pure . SimulateResult . Object)

-- | Response body of @GET /_ingest/processor/grok@. ES wraps the built-in
-- grok patterns under a top-level @patterns@ key; the values are a flat
-- map from pattern name (e.g. @PATH@, @IP@, @BACULA_CAPACITY@) to its
-- grok definition (e.g. @"(?:%{UNIXPATH}|%{WINPATH})"@). The wrapper
-- newtype therefore carries a 'M.Map' keyed by pattern name.
--
-- The endpoint also accepts the optional @ecs_compatibility@ and @s@
-- (sort) query parameters that select ECS-compatible patterns and sort
-- the response by key respectively; those are not yet exposed by the
-- 'Database.Bloodhound.Common.Requests.getGrokPatterns' builder and are
-- tracked as a follow-up.
newtype GrokPatterns = GrokPatterns {unGrokPatterns :: M.Map Text Text}
  deriving stock (Eq, Show)

instance FromJSON GrokPatterns where
  parseJSON = withObject "GrokPatterns" $ \o -> do
    pats <- o .: "patterns"
    fmap GrokPatterns . parseJSON $ pats

instance ToJSON GrokPatterns where
  toJSON (GrokPatterns m) = object ["patterns" .= m]

-- Lenses

ingestPipelineBodyLens :: Lens' IngestPipeline Value
ingestPipelineBodyLens = lens unIngestPipeline (\x y -> x {unIngestPipeline = y})

ingestPipelineInfoIdLens :: Lens' IngestPipelineInfo PipelineId
ingestPipelineInfoIdLens = lens ingestPipelineInfoId (\x y -> x {ingestPipelineInfoId = y})

ingestPipelineInfoVersionLens :: Lens' IngestPipelineInfo (Maybe Int)
ingestPipelineInfoVersionLens =
  lens ingestPipelineInfoVersion (\x y -> x {ingestPipelineInfoVersion = y})

ingestPipelineInfoDescriptionLens :: Lens' IngestPipelineInfo (Maybe Text)
ingestPipelineInfoDescriptionLens =
  lens ingestPipelineInfoDescription (\x y -> x {ingestPipelineInfoDescription = y})

ingestPipelineInfoLastModifiedLens :: Lens' IngestPipelineInfo (Maybe Text)
ingestPipelineInfoLastModifiedLens =
  lens ingestPipelineInfoLastModified (\x y -> x {ingestPipelineInfoLastModified = y})

ingestPipelineInfoProcessorsLens :: Lens' IngestPipelineInfo (Maybe Value)
ingestPipelineInfoProcessorsLens =
  lens ingestPipelineInfoProcessors (\x y -> x {ingestPipelineInfoProcessors = y})

ingestPipelinesListLens :: Lens' IngestPipelines [IngestPipelineInfo]
ingestPipelinesListLens = lens unIngestPipelines (\(IngestPipelines _) y -> IngestPipelines y)

simulateIngestPipelineRequestPipelineLens ::
  Lens' SimulateIngestPipelineRequest (Maybe IngestPipeline)
simulateIngestPipelineRequestPipelineLens =
  lens
    simulateIngestPipelineRequestPipeline
    (\x y -> x {simulateIngestPipelineRequestPipeline = y})

simulateIngestPipelineRequestDocsLens ::
  Lens' SimulateIngestPipelineRequest [Value]
simulateIngestPipelineRequestDocsLens =
  lens
    simulateIngestPipelineRequestDocs
    (\x y -> x {simulateIngestPipelineRequestDocs = y})

simulateResultBodyLens :: Lens' SimulateResult Value
simulateResultBodyLens = lens unSimulateResult (\x y -> x {unSimulateResult = y})

grokPatternsMapLens :: Lens' GrokPatterns (M.Map Text Text)
grokPatternsMapLens =
  lens unGrokPatterns (\x y -> x {unGrokPatterns = y})
