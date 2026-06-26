{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Logstash
-- Description : Types for the Elasticsearch X-Pack Logstash pipeline API
--
-- Defines the request and response shapes for the ES X-Pack Logstash
-- centralized pipeline-management endpoints (under @\/_logstash\/pipeline*@).
-- A Logstash pipeline stored centrally in the cluster can be fetched by
-- Logstash nodes via @pipeline.id@ configuration, letting pipeline
-- definitions live with the cluster rather than in per-node config files.
--
-- * @GET /_logstash/pipeline@ — 'LogstashPipelinesResponse' (all pipelines).
-- * @GET /_logstash/pipeline/{pipeline_id}@ — same response shape, filtered
--   to one entry (ES still returns a map keyed by the id).
-- * @PUT /_logstash/pipeline/{pipeline_id}@ — 'LogstashPipelineConfig'
--   body; returns 'Acknowledged' (handled by the requests layer).
-- * @DELETE /_logstash/pipeline/{pipeline_id}@ — returns 'Acknowledged'.
--
-- Unlike the Enrich API, the @GET@ response is a /bare JSON object/ keyed by
-- pipeline id (there is no @{\"policies\":[...]}@ envelope), so
-- 'LogstashPipelinesResponse' wraps a 'Map' directly.
--
-- Logstash centralized management ships in Elasticsearch 7.x and later and
-- requires a platinum or enterprise X-Pack license; ES7\/ES8\/ES9 share the
-- same wire surface, which is why these types live in the Common layer
-- alongside SLM\/ILM\/Enrich. OpenSearch does not implement this API, so
-- calls against an OpenSearch cluster will fail at runtime — the types are
-- still hosted under @Common@ to match the project's SLM\/DiskUsage\/Enrich
-- precedent.
--
-- The pipeline body carries an @lpcExtras@ 'KeyMap' catch-all so unknown
-- sibling fields survive a round-trip (the same strategy used by
-- "Database.Bloodhound.Internal.Versions.Common.Types.Enrich"). The
-- nested @pipeline_metadata@, @pipeline_settings@ and @last_modified@
-- bodies are carried as opaque 'Value's: their shapes are non-essential for
-- a @PUT@ and vary across ES7 (epoch-millis for @last_modified@) vs ES8\/9
-- (ISO-8601), so an opaque value avoids a lossy conversion.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/logstash-api-pipeline.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Logstash
  ( -- * Identity
    LogstashPipelineId (..),

    -- * Pipeline config (PUT body / GET value)
    LogstashPipelineConfig (..),
    defaultLogstashPipelineConfig,
    logstashPipelineConfigDescriptionLens,
    logstashPipelineConfigPipelineLens,
    logstashPipelineConfigPipelineMetadataLens,
    logstashPipelineConfigPipelineSettingsLens,
    logstashPipelineConfigUsernameLens,
    logstashPipelineConfigLastModifiedLens,
    logstashPipelineConfigExtrasLens,

    -- * GET response
    LogstashPipelinesResponse (..),
    logstashPipelinesResponseMapLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)

-- | Identifies a centrally-managed Logstash pipeline in the
-- @\/_logstash\/pipeline\/{pipeline_id}@ URL path. Wraps 'Text' so it
-- round-trips through JSON as a bare string but is distinct at the Haskell
-- type level from other ids. The @Key@ instances let it be used directly as
-- a 'Map' key in 'LogstashPipelinesResponse'.
newtype LogstashPipelineId = LogstashPipelineId {unLogstashPipelineId :: Text}
  deriving newtype
    (Eq, Show, Ord, IsString, ToJSON, FromJSON, FromJSONKey, ToJSONKey)

-- | A single Logstash pipeline configuration — the @PUT@ request body and
-- the value associated with each pipeline id in the @GET@ response. The
-- documented fields are typed; any unknown sibling fields are preserved in
-- 'lpcExtras' so the structure round-trips through @encode . decode@ even
-- when ES adds new optional fields.
data LogstashPipelineConfig = LogstashPipelineConfig
  { -- | @description@ — human-readable description of the pipeline.
    lpcDescription :: Maybe Text,
    -- | @pipeline@ — the pipeline configuration as a Logstash DSL string
    -- (e.g. @input { stdin { } } output { stdout { } }@).
    lpcPipeline :: Maybe Text,
    -- | @pipeline_metadata@ — opaque metadata about the pipeline
    -- (@{\"type\":\"logstash_pipeline\",\"version\":1}@). Carried as a raw
    -- 'Value' because the shape is non-essential for a @PUT@ and may gain
    -- fields across ES versions.
    lpcPipelineMetadata :: Maybe Value,
    -- | @pipeline_settings@ — opaque map of dotted-key pipeline settings
    -- (e.g. @pipeline.batch.size@). Carried as a raw 'Value'.
    lpcPipelineSettings :: Maybe Value,
    -- | @username@ — the user that last modified the pipeline (server-set).
    lpcUsername :: Maybe Text,
    -- | @last_modified@ — timestamp of the last modification. Carried as a
    -- raw 'Value' because ES 7.x emits epoch-millis while 8.x\/9.x emit an
    -- ISO-8601 string; absent on a fresh @PUT@ before any @GET@.
    lpcLastModified :: Maybe Value,
    -- | Catch-all for every other sibling field ES adds in future so decode
    -- is forward-compatible and @encode . decode@ round-trips.
    lpcExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | An empty config: every documented field is 'Nothing' and there are no
-- extras. Intended as a starting point callers then overwrite with the
-- record lenses (at minimum @lpcPipeline@).
defaultLogstashPipelineConfig :: LogstashPipelineConfig
defaultLogstashPipelineConfig =
  LogstashPipelineConfig
    { lpcDescription = Nothing,
      lpcPipeline = Nothing,
      lpcPipelineMetadata = Nothing,
      lpcPipelineSettings = Nothing,
      lpcUsername = Nothing,
      lpcLastModified = Nothing,
      lpcExtras = KM.empty
    }

-- Known keys inside the config object — used to split the decoded 'Object'
-- into the typed fields and the @lpcExtras@ catch-all.
configKnownKeys :: [Key]
configKnownKeys =
  [ "description",
    "pipeline",
    "pipeline_metadata",
    "pipeline_settings",
    "username",
    "last_modified"
  ]

instance FromJSON LogstashPipelineConfig where
  parseJSON = withObject "LogstashPipelineConfig" $ \o -> do
    description <- o .:? "description"
    pipeline <- o .:? "pipeline"
    pipelineMetadata <- o .:? "pipeline_metadata"
    pipelineSettings <- o .:? "pipeline_settings"
    username <- o .:? "username"
    lastModified <- o .:? "last_modified"
    let extras =
          KM.fromList $
            filter ((`notElem` configKnownKeys) . fst) $
              KM.toList o
    pure
      LogstashPipelineConfig
        { lpcDescription = description,
          lpcPipeline = pipeline,
          lpcPipelineMetadata = pipelineMetadata,
          lpcPipelineSettings = pipelineSettings,
          lpcUsername = username,
          lpcLastModified = lastModified,
          lpcExtras = extras
        }

instance ToJSON LogstashPipelineConfig where
  toJSON LogstashPipelineConfig {..} =
    -- 'object' (not 'omitNulls') so the @lpcExtras@ catch-all survives a
    -- round-trip even when it carries a @null@ or empty-array value — the
    -- documented forward-compat guarantee. The known fields are pre-filtered
    -- by 'catMaybes' (stripping 'Nothing's), so they never contribute a
    -- 'Null' here, and the extras have already had the known keys stripped
    -- on decode.
    object $
      catMaybes
        [ ("description" .=) <$> lpcDescription,
          ("pipeline" .=) <$> lpcPipeline,
          ("pipeline_metadata" .=) <$> lpcPipelineMetadata,
          ("pipeline_settings" .=) <$> lpcPipelineSettings,
          ("username" .=) <$> lpcUsername,
          ("last_modified" .=) <$> lpcLastModified
        ]
        <> [toPair kv | kv <- KM.toList lpcExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @GET /_logstash/pipeline[/{id}]@: a bare JSON object
-- whose keys are pipeline ids and whose values are the corresponding
-- 'LogstashPipelineConfig'. The map is empty when no pipelines are stored;
-- note a @GET /{id}@ for a /missing/ id returns an HTTP 404 rather than an
-- empty object (the decoder still tolerates an empty object defensively).
newtype LogstashPipelinesResponse = LogstashPipelinesResponse
  { unLogstashPipelinesResponse :: Map LogstashPipelineId LogstashPipelineConfig
  }
  deriving stock (Eq, Show)

instance FromJSON LogstashPipelinesResponse where
  parseJSON v =
    LogstashPipelinesResponse <$> parseJSON v

instance ToJSON LogstashPipelinesResponse where
  toJSON (LogstashPipelinesResponse m) = toJSON m

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

logstashPipelineConfigDescriptionLens ::
  Lens' LogstashPipelineConfig (Maybe Text)
logstashPipelineConfigDescriptionLens =
  lens lpcDescription (\x y -> x {lpcDescription = y})

logstashPipelineConfigPipelineLens ::
  Lens' LogstashPipelineConfig (Maybe Text)
logstashPipelineConfigPipelineLens =
  lens lpcPipeline (\x y -> x {lpcPipeline = y})

logstashPipelineConfigPipelineMetadataLens ::
  Lens' LogstashPipelineConfig (Maybe Value)
logstashPipelineConfigPipelineMetadataLens =
  lens lpcPipelineMetadata (\x y -> x {lpcPipelineMetadata = y})

logstashPipelineConfigPipelineSettingsLens ::
  Lens' LogstashPipelineConfig (Maybe Value)
logstashPipelineConfigPipelineSettingsLens =
  lens lpcPipelineSettings (\x y -> x {lpcPipelineSettings = y})

logstashPipelineConfigUsernameLens ::
  Lens' LogstashPipelineConfig (Maybe Text)
logstashPipelineConfigUsernameLens =
  lens lpcUsername (\x y -> x {lpcUsername = y})

logstashPipelineConfigLastModifiedLens ::
  Lens' LogstashPipelineConfig (Maybe Value)
logstashPipelineConfigLastModifiedLens =
  lens lpcLastModified (\x y -> x {lpcLastModified = y})

logstashPipelineConfigExtrasLens ::
  Lens' LogstashPipelineConfig (KeyMap Value)
logstashPipelineConfigExtrasLens =
  lens lpcExtras (\x y -> x {lpcExtras = y})

logstashPipelinesResponseMapLens ::
  Lens'
    LogstashPipelinesResponse
    (Map LogstashPipelineId LogstashPipelineConfig)
logstashPipelinesResponseMapLens =
  lens
    unLogstashPipelinesResponse
    (\_ y -> LogstashPipelinesResponse y)
