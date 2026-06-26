{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.SyncedFlush
-- License : BSD-style (see the file LICENSE)
--
-- Types for the deprecated @POST \/{index}/_flush/synced@ endpoint
-- (synced flush), Elasticsearch 7.x only. Synced flush was deprecated in
-- 7.6 and removed in 8.0; a regular flush has the same effect on 7.6+
-- (see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-synced-flush-api.html>).
-- Consumers should prefer 'Database.Bloodhound.Common.Requests.flushIndex'.
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.SyncedFlush
  ( -- * Response types
    SyncedFlushResult (..),
    SyncedFlushShardGroup (..),
    SyncedFlushFailure (..),

    -- * URI parameters
    SyncedFlushOptions (..),
    defaultSyncedFlushOptions,
    syncedFlushOptionsParams,

    -- * Optics
    sfrShardsLens,
    sfrIndicesLens,
    sfsgTotalLens,
    sfsgSuccessfulLens,
    sfsgFailedLens,
    sfsgFailuresLens,
    sffShardLens,
    sffReasonLens,
    sffRoutingLens,
    sfoIgnoreUnavailableLens,
    sfoAllowNoIndicesLens,
    sfoExpandWildcardsLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
  ( ShardResult,
  )

-- | Top-level response of the deprecated @POST \/{index}/_flush/synced@
-- endpoint. The wire shape is a @_shards@ summary plus one top-level key
-- per concrete index, reporting how many of that index's shards were
-- successfully sync-flushed. Because index names are not statically
-- known, the per-index payload is collected into a 'KeyMap' — exactly
-- the strategy used by 'DiskUsageResponse'.
data SyncedFlushResult = SyncedFlushResult
  { -- | Top-level shard execution summary (the canonical @_shards@
    -- envelope).
    sfrShards :: ShardResult,
    -- | One entry per targeted index, keyed by index name. Built by
    -- collecting every top-level key other than @_shards@.
    sfrIndices :: KeyMap SyncedFlushShardGroup
  }
  deriving stock (Eq, Show)

instance FromJSON SyncedFlushResult where
  parseJSON = withObject "SyncedFlushResult" $ \o -> do
    shards <- o .: "_shards"
    indices <- traverse parseJSON (KM.delete "_shards" o)
    pure $ SyncedFlushResult shards indices

instance ToJSON SyncedFlushResult where
  toJSON SyncedFlushResult {..} =
    Object $ KM.insert "_shards" (toJSON sfrShards) (toJSON <$> sfrIndices)

-- | Per-index shard-group outcome of a synced flush. Mirrors the wire
-- shape @{total, successful, failed, failures}@ documented for the
-- synced-flush response (note: the counts sit at the top level of the
-- per-index object, not nested under a @_shards@ key).
data SyncedFlushShardGroup = SyncedFlushShardGroup
  { sfsgTotal :: Int,
    sfsgSuccessful :: Int,
    sfsgFailed :: Int,
    -- | Per-shard failure explanations; absent (empty) when every shard
    -- sync-flushed cleanly.
    sfsgFailures :: [SyncedFlushFailure]
  }
  deriving stock (Eq, Show)

instance FromJSON SyncedFlushShardGroup where
  parseJSON = withObject "SyncedFlushShardGroup" $ \o ->
    SyncedFlushShardGroup
      <$> o .:? "total" .!= 0
      <*> o .:? "successful" .!= 0
      <*> o .:? "failed" .!= 0
      <*> o .:? "failures" .!= []

instance ToJSON SyncedFlushShardGroup where
  toJSON SyncedFlushShardGroup {..} =
    object
      [ "total" .= sfsgTotal,
        "successful" .= sfsgSuccessful,
        "failed" .= sfsgFailed,
        "failures" .= sfsgFailures
      ]

-- | A single shard-level failure reported by a synced flush. The
-- @routing@ object carries the shard placement that failed; its full
-- shape (@state@, @primary@, @node@, @relocating_node@, @shard@,
-- @index@) is not statically modelled here because the endpoint is
-- deprecated, so it is preserved verbatim as a JSON 'Value' for
-- round-tripping and inspection.
data SyncedFlushFailure = SyncedFlushFailure
  { sffShard :: Int,
    sffReason :: Text,
    sffRouting :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON SyncedFlushFailure where
  parseJSON = withObject "SyncedFlushFailure" $ \o ->
    SyncedFlushFailure
      <$> o .:? "shard" .!= 0
      <*> o .:? "reason" .!= ""
      <*> o .:? "routing"

instance ToJSON SyncedFlushFailure where
  toJSON SyncedFlushFailure {..} =
    object $
      catMaybes
        [ Just ("shard" .= sffShard),
          Just ("reason" .= sffReason),
          ("routing" .=) <$> sffRouting
        ]

-- Lenses for SyncedFlushResult

sfrShardsLens :: Lens' SyncedFlushResult ShardResult
sfrShardsLens = lens sfrShards (\x y -> x {sfrShards = y})

sfrIndicesLens :: Lens' SyncedFlushResult (KeyMap SyncedFlushShardGroup)
sfrIndicesLens = lens sfrIndices (\x y -> x {sfrIndices = y})

-- Lenses for SyncedFlushShardGroup

sfsgTotalLens :: Lens' SyncedFlushShardGroup Int
sfsgTotalLens = lens sfsgTotal (\x y -> x {sfsgTotal = y})

sfsgSuccessfulLens :: Lens' SyncedFlushShardGroup Int
sfsgSuccessfulLens = lens sfsgSuccessful (\x y -> x {sfsgSuccessful = y})

sfsgFailedLens :: Lens' SyncedFlushShardGroup Int
sfsgFailedLens = lens sfsgFailed (\x y -> x {sfsgFailed = y})

sfsgFailuresLens :: Lens' SyncedFlushShardGroup [SyncedFlushFailure]
sfsgFailuresLens = lens sfsgFailures (\x y -> x {sfsgFailures = y})

-- Lenses for SyncedFlushFailure

sffShardLens :: Lens' SyncedFlushFailure Int
sffShardLens = lens sffShard (\x y -> x {sffShard = y})

sffReasonLens :: Lens' SyncedFlushFailure Text
sffReasonLens = lens sffReason (\x y -> x {sffReason = y})

sffRoutingLens :: Lens' SyncedFlushFailure (Maybe Value)
sffRoutingLens = lens sffRouting (\x y -> x {sffRouting = y})

-- | URI parameters accepted by @POST \/{index}/_flush/synced@. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-synced-flush-api.html>.
-- Every field is 'Maybe'; 'defaultSyncedFlushOptions' leaves them all
-- @Nothing@, which emits no query string.
data SyncedFlushOptions = SyncedFlushOptions
  { -- | @ignore_unavailable@ — error on missing\/closed indices.
    sfoIgnoreUnavailable :: Maybe Bool,
    -- | @allow_no_indices@ — short-circuit if no concrete index matches.
    sfoAllowNoIndices :: Maybe Bool,
    -- | @expand_wildcards@ — wildcard-pattern expansion policy. Reuses
    -- the 'ExpandWildcards' sum type shared across the index APIs.
    sfoExpandWildcards :: Maybe (NonEmpty ExpandWildcards)
  }
  deriving stock (Eq, Show)

-- | 'SyncedFlushOptions' with every field @Nothing@. Emits an empty
-- query string, preserving the wire behaviour of the parameterless
-- @POST \/{index}/_flush/synced@.
defaultSyncedFlushOptions :: SyncedFlushOptions
defaultSyncedFlushOptions =
  SyncedFlushOptions
    { sfoIgnoreUnavailable = Nothing,
      sfoAllowNoIndices = Nothing,
      sfoExpandWildcards = Nothing
    }

-- | Render a 'SyncedFlushOptions' record as a @(key, value)@ list
-- suitable for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'. 'Nothing'
-- fields are omitted, so 'defaultSyncedFlushOptions' produces an empty
-- list (and therefore no query string).
syncedFlushOptionsParams :: SyncedFlushOptions -> [(Text, Maybe Text)]
syncedFlushOptionsParams SyncedFlushOptions {..} =
  catMaybes
    [ ("ignore_unavailable",) . Just . boolText <$> sfoIgnoreUnavailable,
      ("allow_no_indices",) . Just . boolText <$> sfoAllowNoIndices,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> sfoExpandWildcards
    ]
  where
    boolText True = "true"
    boolText False = "false"
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList

-- Lenses for SyncedFlushOptions

sfoIgnoreUnavailableLens :: Lens' SyncedFlushOptions (Maybe Bool)
sfoIgnoreUnavailableLens =
  lens sfoIgnoreUnavailable (\x y -> x {sfoIgnoreUnavailable = y})

sfoAllowNoIndicesLens :: Lens' SyncedFlushOptions (Maybe Bool)
sfoAllowNoIndicesLens =
  lens sfoAllowNoIndices (\x y -> x {sfoAllowNoIndices = y})

sfoExpandWildcardsLens ::
  Lens' SyncedFlushOptions (Maybe (NonEmpty ExpandWildcards))
sfoExpandWildcardsLens =
  lens sfoExpandWildcards (\x y -> x {sfoExpandWildcards = y})
