{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.Downsample
-- Description : Types for the Elasticsearch 9 downsample index API
--
-- Defines the request and response shapes for the Elasticsearch 9
-- downsample index endpoint
-- (@POST \/{index}\\/_downsample\\/\\{target_index\\}@, operation-indices-downsample),
-- which rolls up an existing time-series index into a new, coarser-grained
-- target index:
--
-- * Request body @{"fixed_interval": ..., "sampling_method": ...?}@ —
--   'DownsampleRequest'.
-- * Response @{"acknowledged": <bool>, "shards_acknowledged": <bool>}@ —
--   'DownsampleResponse'.
--
-- The @fixed_interval@ is modelled with the shared 'FixedInterval' type
-- (rendered as e.g. @\"1h\"@). The optional @sampling_method@ selects
-- the rollup strategy via the shared 'SamplingMethod' enum (@aggregate@
-- is the documented default; when 'Nothing' the field is omitted so the
-- server applies its default). The optional @wait_for_active_shards@,
-- @master_timeout@ and @timeout@ parameters are documented query-string
-- parameters and live in 'DownsampleOptions', not the body.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/operation/operation-indices-downsample>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.Downsample
  ( -- * Request
    DownsampleRequest (..),
    downsampleRequestFixedIntervalLens,
    downsampleRequestSamplingMethodLens,

    -- * Rollup strategy (shared enum)
    SamplingMethod (..),

    -- * Response
    DownsampleResponse (..),
    downsampleResponseAcknowledgedLens,
    downsampleResponseShardsAcknowledgedLens,

    -- * URI options
    DownsampleOptions (..),
    defaultDownsampleOptions,
    downsampleOptionsParams,
    downsampleOptionsWaitForActiveShardsLens,
    downsampleOptionsMasterTimeoutLens,
    downsampleOptionsTimeoutLens,
  )
where

import Data.Aeson
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Indices
  ( ActiveShardCount,
    SamplingMethod,
    renderActiveShardCount,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( FixedInterval,
  )

-- | Request body of @POST \/\<index\>\/_downsample\/\<target_index\>@. The @fixed_interval@
-- is the rollup granularity (a 'FixedInterval', e.g. one hour). The
-- optional @sampling_method@ selects the rollup strategy via the shared
-- 'SamplingMethod' enum; when 'Nothing' the field is omitted and the
-- server applies its documented default of @aggregate@.
data DownsampleRequest = DownsampleRequest
  { downsampleRequestFixedInterval :: FixedInterval,
    downsampleRequestSamplingMethod :: Maybe SamplingMethod
  }
  deriving stock (Eq, Show)

instance ToJSON DownsampleRequest where
  toJSON DownsampleRequest {..} =
    omitNulls
      [ "fixed_interval" .= downsampleRequestFixedInterval,
        "sampling_method" .= downsampleRequestSamplingMethod
      ]

instance FromJSON DownsampleRequest where
  parseJSON = withObject "DownsampleRequest" $ \o ->
    DownsampleRequest
      <$> o .: "fixed_interval"
      <*> o .:? "sampling_method"

downsampleRequestFixedIntervalLens :: Lens' DownsampleRequest FixedInterval
downsampleRequestFixedIntervalLens =
  lens downsampleRequestFixedInterval (\x y -> x {downsampleRequestFixedInterval = y})

downsampleRequestSamplingMethodLens :: Lens' DownsampleRequest (Maybe SamplingMethod)
downsampleRequestSamplingMethodLens =
  lens downsampleRequestSamplingMethod (\x y -> x {downsampleRequestSamplingMethod = y})

-- | Response body of @POST \/\<index\>\/_downsample\/\<target_index\>@, mirroring the shape
-- returned by other index-mutating endpoints (e.g. create-index,
-- rollover): @acknowledged@ reports that the request was received by the
-- cluster, @shards_acknowledged@ that the requisite shard copies were
-- active before the timeout. Both default to @False@ when the server
-- omits them, matching the lenient 'RolloverResponse' parser.
data DownsampleResponse = DownsampleResponse
  { downsampleResponseAcknowledged :: Bool,
    downsampleResponseShardsAcknowledged :: Bool
  }
  deriving stock (Eq, Show)

instance ToJSON DownsampleResponse where
  toJSON DownsampleResponse {..} =
    omitNulls
      [ "acknowledged" .= downsampleResponseAcknowledged,
        "shards_acknowledged" .= downsampleResponseShardsAcknowledged
      ]

instance FromJSON DownsampleResponse where
  parseJSON = withObject "DownsampleResponse" $ \v -> do
    downsampleResponseAcknowledged <- v .:? "acknowledged" .!= False
    downsampleResponseShardsAcknowledged <- v .:? "shards_acknowledged" .!= False
    return DownsampleResponse {..}

downsampleResponseAcknowledgedLens :: Lens' DownsampleResponse Bool
downsampleResponseAcknowledgedLens =
  lens downsampleResponseAcknowledged (\x y -> x {downsampleResponseAcknowledged = y})

downsampleResponseShardsAcknowledgedLens :: Lens' DownsampleResponse Bool
downsampleResponseShardsAcknowledgedLens =
  lens downsampleResponseShardsAcknowledged (\x y -> x {downsampleResponseShardsAcknowledged = y})

-- | Optional URI query parameters for @POST \/\<index\>\/_downsample\/\<target_index\>@:
-- @wait_for_active_shards@ (the number of shard copies that must be
-- active before the operation returns, rendered via
-- 'renderActiveShardCount'), plus @master_timeout@ and @timeout@ (both
-- time-value strings, e.g. @30s@). All are optional and modelled as
-- 'Maybe'; 'defaultDownsampleOptions' renders no query string.
data DownsampleOptions = DownsampleOptions
  { downsampleOptionsWaitForActiveShards :: Maybe ActiveShardCount,
    downsampleOptionsMasterTimeout :: Maybe Text,
    downsampleOptionsTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'DownsampleOptions' with all fields set to 'Nothing'. Renders no
-- query parameters.
defaultDownsampleOptions :: DownsampleOptions
defaultDownsampleOptions =
  DownsampleOptions
    { downsampleOptionsWaitForActiveShards = Nothing,
      downsampleOptionsMasterTimeout = Nothing,
      downsampleOptionsTimeout = Nothing
    }

downsampleOptionsWaitForActiveShardsLens :: Lens' DownsampleOptions (Maybe ActiveShardCount)
downsampleOptionsWaitForActiveShardsLens =
  lens downsampleOptionsWaitForActiveShards (\x y -> x {downsampleOptionsWaitForActiveShards = y})

downsampleOptionsMasterTimeoutLens :: Lens' DownsampleOptions (Maybe Text)
downsampleOptionsMasterTimeoutLens =
  lens downsampleOptionsMasterTimeout (\x y -> x {downsampleOptionsMasterTimeout = y})

downsampleOptionsTimeoutLens :: Lens' DownsampleOptions (Maybe Text)
downsampleOptionsTimeoutLens =
  lens downsampleOptionsTimeout (\x y -> x {downsampleOptionsTimeout = y})

-- | Render 'DownsampleOptions' as a list of @(key, value)@ query
-- parameters suitable for 'withQueries'. 'Nothing' fields are omitted,
-- so 'defaultDownsampleOptions' produces @[]@. @wait_for_active_shards@
-- is rendered via 'renderActiveShardCount' (@\"all\"@ or a bare number).
downsampleOptionsParams :: DownsampleOptions -> [(Text, Maybe Text)]
downsampleOptionsParams DownsampleOptions {..} =
  catMaybes
    [ ("wait_for_active_shards",) . Just . renderActiveShardCount <$> downsampleOptionsWaitForActiveShards,
      ("master_timeout",) . Just <$> downsampleOptionsMasterTimeout,
      ("timeout",) . Just <$> downsampleOptionsTimeout
    ]
