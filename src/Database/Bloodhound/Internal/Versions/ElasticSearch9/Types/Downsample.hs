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
-- * Request body @{"fixed_interval": ..., "wait_for_active_shards": ...?}@ —
--   'DownsampleRequest'.
-- * Response @{"acknowledged": <bool>, "shards_acknowledged": <bool>}@ —
--   'DownsampleResponse'.
--
-- The @fixed_interval@ is modelled with the shared 'FixedInterval' type
-- (rendered as e.g. @\"1h\"@), and the optional @wait_for_active_shards@
-- with the shared 'ActiveShardCount' (rendered as @"all"@ or a bare
-- number via its 'ToJSON' instance).
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/operation/operation-indices-downsample>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.Downsample
  ( -- * Request
    DownsampleRequest (..),
    downsampleRequestFixedIntervalLens,
    downsampleRequestWaitForActiveShardsLens,

    -- * Response
    DownsampleResponse (..),
    downsampleResponseAcknowledgedLens,
    downsampleResponseShardsAcknowledgedLens,

    -- * URI options
    DownsampleOptions (..),
    defaultDownsampleOptions,
    downsampleOptionsParams,
    downsampleOptionsMasterTimeoutLens,
    downsampleOptionsTimeoutLens,
  )
where

import Data.Aeson
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Indices
  ( ActiveShardCount,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( FixedInterval,
  )

-- | Request body of @POST \/\<index\>\/_downsample\/\<target_index\>@. The @fixed_interval@
-- is the rollup granularity (a 'FixedInterval', e.g. one hour); the
-- @wait_for_active_shards@ is the optional number of shard copies that
-- must be active before the operation returns ('ActiveShardCount').
data DownsampleRequest = DownsampleRequest
  { downsampleRequestFixedInterval :: FixedInterval,
    downsampleRequestWaitForActiveShards :: Maybe ActiveShardCount
  }
  deriving stock (Eq, Show)

instance ToJSON DownsampleRequest where
  toJSON DownsampleRequest {..} =
    omitNulls
      [ "fixed_interval" .= downsampleRequestFixedInterval,
        "wait_for_active_shards" .= downsampleRequestWaitForActiveShards
      ]

instance FromJSON DownsampleRequest where
  parseJSON = withObject "DownsampleRequest" $ \o ->
    DownsampleRequest
      <$> o .: "fixed_interval"
      <*> o .:? "wait_for_active_shards"

downsampleRequestFixedIntervalLens :: Lens' DownsampleRequest FixedInterval
downsampleRequestFixedIntervalLens =
  lens downsampleRequestFixedInterval (\x y -> x {downsampleRequestFixedInterval = y})

downsampleRequestWaitForActiveShardsLens :: Lens' DownsampleRequest (Maybe ActiveShardCount)
downsampleRequestWaitForActiveShardsLens =
  lens downsampleRequestWaitForActiveShards (\x y -> x {downsampleRequestWaitForActiveShards = y})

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
-- @master_timeout@ and @timeout@ (both time-value strings, e.g. @30s@).
-- Both are optional and modelled as 'Maybe' 'Text';
-- 'defaultDownsampleOptions' renders no query string.
data DownsampleOptions = DownsampleOptions
  { downsampleOptionsMasterTimeout :: Maybe Text,
    downsampleOptionsTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'DownsampleOptions' with both fields set to 'Nothing'. Renders no
-- query parameters.
defaultDownsampleOptions :: DownsampleOptions
defaultDownsampleOptions =
  DownsampleOptions
    { downsampleOptionsMasterTimeout = Nothing,
      downsampleOptionsTimeout = Nothing
    }

downsampleOptionsMasterTimeoutLens :: Lens' DownsampleOptions (Maybe Text)
downsampleOptionsMasterTimeoutLens =
  lens downsampleOptionsMasterTimeout (\x y -> x {downsampleOptionsMasterTimeout = y})

downsampleOptionsTimeoutLens :: Lens' DownsampleOptions (Maybe Text)
downsampleOptionsTimeoutLens =
  lens downsampleOptionsTimeout (\x y -> x {downsampleOptionsTimeout = y})

-- | Render 'DownsampleOptions' as a list of @(key, value)@ query
-- parameters suitable for 'withQueries'. 'Nothing' fields are omitted,
-- so 'defaultDownsampleOptions' produces @[]@.
downsampleOptionsParams :: DownsampleOptions -> [(Text, Maybe Text)]
downsampleOptionsParams DownsampleOptions {..} =
  catMaybes
    [ ("master_timeout",) . Just <$> downsampleOptionsMasterTimeout,
      ("timeout",) . Just <$> downsampleOptionsTimeout
    ]
