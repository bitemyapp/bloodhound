{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.SearchableSnapshots
-- Description : Types for the Elasticsearch X-Pack Searchable Snapshots API
--
-- Defines the request and response shapes for the ES X-Pack Searchable
-- Snapshots endpoints (under @\/_searchable_snapshots\/*@ and the
-- @\/_snapshot\/{repo}\/{snapshot}\/_mount@ mount point). A searchable
-- snapshot exposes a backed-up snapshot as a searchable, lazily-fetched
-- index, letting cold data live on cheap object storage while remaining
-- queryable. A shared cache (the @shared_cache@ storage mode) lets many
-- searchable-snapshot indices share a node-local cache.
--
-- * @POST /_snapshot\/{repository}\/{snapshot}/_mount@ —
--   'mountSearchableSnapshot' ('SearchableSnapshotMount' body,
--   'SearchableSnapshotMountOptions' query params,
--   'SearchableSnapshotMountResponse' response).
-- * @GET /_searchable_snapshots/stats@ — 'getSearchableSnapshotsStats'
--   ('SearchableSnapshotsStatsResponse').
-- * @POST /_searchable_snapshots/{index}/_cache_stats@ —
--   'getSearchableSnapshotsCacheStats'
--   ('SearchableSnapshotsCacheStatsResponse').
-- * @POST /_searchable_snapshots/{index}/_clear_cache@ —
--   'clearSearchableSnapshotsCache' (returns 'Acknowledged').
--
-- Searchable snapshots ship in Elasticsearch 7.x\/8.x\/9.x (the free,
-- basic X-Pack tier for @shared_partial_cache@; @shared_cache@ is
-- enterprise-only since 7.13). ES7\/ES8\/ES9 share the same wire
-- surface, which is why these types live in the Common layer alongside
-- SLM\/ILM\/RepositoriesMetering. OpenSearch does not implement this
-- API, so calls against an OpenSearch cluster will fail at runtime —
-- the types are still hosted under @Common@ to match the project's
-- SLM\/DiskUsage precedent.
--
-- The mount request body is modelled with the documented typed fields
-- plus an @ssmExtras@ 'KeyMap' catch-all so unknown sibling fields
-- survive a @encode . decode@ round-trip (the same strategy used by
-- "Database.Bloodhound.Internal.Versions.Common.Types.Enrich" and the
-- RepositoriesMetering precedent). The stats responses are highly
-- variable across ES versions, so the stable top-level envelope is
-- typed (@total@, @indices@\/@nodes@ as a 'KeyMap') while the leaf
-- stat objects are carried as opaque 'Value's — forward-compatible by
-- design.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/searchable-snapshots-api.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.SearchableSnapshots
  ( -- * Mount request body
    SearchableSnapshotMount (..),
    defaultSearchableSnapshotMount,
    searchableSnapshotMountIndexLens,
    searchableSnapshotMountRenamedIndexLens,
    searchableSnapshotMountIndexSettingsLens,
    searchableSnapshotMountIgnoreIndexSettingsLens,
    searchableSnapshotMountExtrasLens,

    -- * Mount options
    SearchableSnapshotStorage (..),
    searchableSnapshotStorageText,
    SearchableSnapshotMountOptions (..),
    defaultSearchableSnapshotMountOptions,
    searchableSnapshotMountOptionsParams,
    searchableSnapshotMountOptionsMasterTimeoutLens,
    searchableSnapshotMountOptionsWaitForCompletionLens,
    searchableSnapshotMountOptionsStorageLens,

    -- * Mount response
    SearchableSnapshotMountResponse (..),
    searchableSnapshotMountResponseSnapshotLens,
    searchableSnapshotMountResponseExtrasLens,

    -- * Stats response
    SearchableSnapshotsStatsResponse (..),
    searchableSnapshotsStatsResponseTotalLens,
    searchableSnapshotsStatsResponseIndicesLens,
    searchableSnapshotsStatsResponseNodesLens,
    searchableSnapshotsStatsResponseExtrasLens,

    -- * Cache stats response
    SearchableSnapshotsCacheStatsResponse (..),
    searchableSnapshotsCacheStatsResponseIndicesLens,
    searchableSnapshotsCacheStatsResponseExtrasLens,
  )
where

import Data.Aeson
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName (..),
  )

-- | The request body for
-- @POST /_snapshot\/{repository}\/{snapshot}/_mount@. Only @index@ is
-- required (the mounted index name); the rest override how ES
-- materialises the searchable-snapshot index. Unknown sibling fields
-- are preserved in 'ssmExtras' so the structure round-trips through
-- @encode . decode@ even when ES adds new optional fields.
data SearchableSnapshotMount = SearchableSnapshotMount
  { -- | @index@ — the name of the searchable-snapshot index ES will
    -- create. This is the mounted index name, distinct from the source
    -- index inside the snapshot.
    ssmIndex :: IndexName,
    -- | @renamed_index@ — an alternate name for the mounted index when
    -- the source snapshot's index name must not collide with an
    -- existing one.
    ssmRenamedIndex :: Maybe Text,
    -- | @index_settings@ — overrides applied to the mounted index's
    -- settings. Carried as an opaque 'Value' because it is an
    -- open-ended settings body (callers build it with the typed
    -- settings and 'toJSON' it in). Mirrors the SLM\/Enrich precedent
    -- for non-category-specific nested bodies.
    ssmIndexSettings :: Maybe Value,
    -- | @ignore_index_settings@ — settings stripped from the mounted
    -- index (e.g. @[\"index.refresh_interval\"]@).
    ssmIgnoreIndexSettings :: Maybe [Text],
    -- | Catch-all for every other sibling field ES adds in future
    -- (@storage@ on older variants, ...) so decode is forward-compatible
    -- and @encode . decode@ round-trips.
    ssmExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | A minimal mount body: just the required @index@, no overrides, no
-- extras. Intended as a starting point callers then overwrite with the
-- record lenses.
defaultSearchableSnapshotMount :: IndexName -> SearchableSnapshotMount
defaultSearchableSnapshotMount indexName =
  SearchableSnapshotMount
    { ssmIndex = indexName,
      ssmRenamedIndex = Nothing,
      ssmIndexSettings = Nothing,
      ssmIgnoreIndexSettings = Nothing,
      ssmExtras = KM.empty
    }

-- Known keys inside the mount body — used to split the decoded 'Object'
-- into the typed fields and the @ssmExtras@ catch-all.
mountKnownKeys :: [Key]
mountKnownKeys = ["index", "renamed_index", "index_settings", "ignore_index_settings"]

instance FromJSON SearchableSnapshotMount where
  parseJSON = withObject "SearchableSnapshotMount" $ \o -> do
    index <- o .: "index"
    renamedIndex <- o .:? "renamed_index"
    indexSettings <- o .:? "index_settings"
    ignoreIndexSettings <- o .:? "ignore_index_settings"
    let extras =
          KM.fromList $
            filter ((`notElem` mountKnownKeys) . fst) $
              KM.toList o
    pure
      SearchableSnapshotMount
        { ssmIndex = index,
          ssmRenamedIndex = renamedIndex,
          ssmIndexSettings = indexSettings,
          ssmIgnoreIndexSettings = ignoreIndexSettings,
          ssmExtras = extras
        }

instance ToJSON SearchableSnapshotMount where
  -- 'object' (not 'omitNulls') so the @ssmExtras@ catch-all survives a
  -- round-trip even when it carries a @null@ or empty-array value — the
  -- documented forward-compat guarantee. The known fields are
  -- pre-filtered by 'catMaybes' (stripping 'Nothing's), so they never
  -- contribute a 'Null' here, and the extras have already had the known
  -- keys stripped on decode.
  toJSON SearchableSnapshotMount {..} =
    object $
      catMaybes
        [ Just ("index" .= ssmIndex),
          ("renamed_index" .=) <$> ssmRenamedIndex,
          ("index_settings" .=) <$> ssmIndexSettings,
          ("ignore_index_settings" .=) <$> ssmIgnoreIndexSettings
        ]
        <> [toPair kv | kv <- KM.toList ssmExtras]
    where
      toPair (k, v) = k .= v

-- | The @storage@ query parameter for the mount endpoint, selecting the
-- cache strategy for the mounted index. Documented values:
-- @shared_partial_cache@ (the default since ES 7.12) and @shared_cache@
-- (the full-copy shared cache, enterprise-only since 7.13). The custom
-- branch absorbs anything newer.
data SearchableSnapshotStorage
  = SearchableSnapshotStorageSharedPartialCache
  | SearchableSnapshotStorageSharedCache
  | SearchableSnapshotStorageCustom Text
  deriving stock (Eq, Show)

-- | The wire spelling of each 'SearchableSnapshotStorage'.
searchableSnapshotStorageText :: SearchableSnapshotStorage -> Text
searchableSnapshotStorageText = \case
  SearchableSnapshotStorageSharedPartialCache -> "shared_partial_cache"
  SearchableSnapshotStorageSharedCache -> "shared_cache"
  SearchableSnapshotStorageCustom t -> t

instance ToJSON SearchableSnapshotStorage where
  toJSON = toJSON . searchableSnapshotStorageText

instance FromJSON SearchableSnapshotStorage where
  parseJSON = withText "SearchableSnapshotStorage" $ \t -> pure $
    case t of
      "shared_partial_cache" -> SearchableSnapshotStorageSharedPartialCache
      "shared_cache" -> SearchableSnapshotStorageSharedCache
      other -> SearchableSnapshotStorageCustom other

-- | URI parameters accepted by
-- @POST /_snapshot\/{repository}\/{snapshot}/_mount@. All optional.
data SearchableSnapshotMountOptions = SearchableSnapshotMountOptions
  { ssmoMasterTimeout :: Maybe Text,
    -- | @wait_for_completion@ — when @false@ ES returns immediately
    -- with an ack shape instead of the full snapshot-restore object;
    -- defaults to @true@ on the server.
    ssmoWaitForCompletion :: Maybe Bool,
    ssmoStorage :: Maybe SearchableSnapshotStorage
  }
  deriving stock (Eq, Show)

-- | An empty options record — encodes to no query string, reproducing
-- a parameterless mount.
defaultSearchableSnapshotMountOptions :: SearchableSnapshotMountOptions
defaultSearchableSnapshotMountOptions =
  SearchableSnapshotMountOptions
    { ssmoMasterTimeout = Nothing,
      ssmoWaitForCompletion = Nothing,
      ssmoStorage = Nothing
    }

-- | Render a 'SearchableSnapshotMountOptions' as a @(key, value)@ list
-- for 'withQueries'. 'Nothing' fields are omitted; booleans render as
-- @"true"@\/@"false"@.
searchableSnapshotMountOptionsParams ::
  SearchableSnapshotMountOptions ->
  [(Text, Maybe Text)]
searchableSnapshotMountOptionsParams SearchableSnapshotMountOptions {..} =
  catMaybes
    [ ("master_timeout",) . Just <$> ssmoMasterTimeout,
      ("wait_for_completion",) . Just . boolText <$> ssmoWaitForCompletion,
      ("storage",) . Just . searchableSnapshotStorageText <$> ssmoStorage
    ]
  where
    boolText True = "true"
    boolText False = "false"

-- | Response body of @POST /_snapshot\/{repository}\/{snapshot}/_mount@.
-- When @wait_for_completion@ is @true@ (the default) ES returns a full
-- snapshot-restore object under the @snapshot@ key (carried as an
-- opaque 'Value' because its inner shape mirrors the variable restore
-- response); when @false@ ES returns an
-- @{"acknowledged": true, "shards_acknowledged": true}@ shape, whose
-- fields land in 'ssmrExtras'. Unknown sibling fields always survive a
-- round-trip via 'ssmrExtras'.
data SearchableSnapshotMountResponse = SearchableSnapshotMountResponse
  { ssmrSnapshot :: Maybe Value,
    ssmrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

mountResponseKnownKeys :: [Key]
mountResponseKnownKeys = ["snapshot"]

instance FromJSON SearchableSnapshotMountResponse where
  parseJSON = withObject "SearchableSnapshotMountResponse" $ \o -> do
    snapshot <- o .:? "snapshot"
    let extras =
          KM.fromList $
            filter ((`notElem` mountResponseKnownKeys) . fst) $
              KM.toList o
    pure
      SearchableSnapshotMountResponse
        { ssmrSnapshot = snapshot,
          ssmrExtras = extras
        }

instance ToJSON SearchableSnapshotMountResponse where
  -- 'object' (not 'omitNulls') so @ssmrExtras@ round-trips verbatim.
  toJSON SearchableSnapshotMountResponse {..} =
    object $
      catMaybes
        [ ("snapshot" .=) <$> ssmrSnapshot
        ]
        <> [toPair kv | kv <- KM.toList ssmrExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @GET /_searchable_snapshots/stats@. ES nests the
-- cluster-wide totals under @total@ and per-index (and per-node)
-- statistics under @indices@\/@nodes@. The envelope is typed; the leaf
-- stat objects are carried as opaque 'Value's because their shape
-- (@file_cache_size@, @physical_size@, cache hit rates, ...) is not
-- stable across ES versions. Unknown top-level fields survive a
-- round-trip via 'sssreExtras'.
data SearchableSnapshotsStatsResponse = SearchableSnapshotsStatsResponse
  { -- | @total@ — cluster-wide aggregate stats (opaque).
    sssrTotal :: Maybe Value,
    -- | @indices@ — per-index stats, keyed by index name.
    sssrIndices :: Maybe (KeyMap Value),
    -- | @nodes@ — per-node stats, keyed by node id (present in newer
    -- ES versions).
    sssrNodes :: Maybe (KeyMap Value),
    sssrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

statsResponseKnownKeys :: [Key]
statsResponseKnownKeys = ["total", "indices", "nodes"]

instance FromJSON SearchableSnapshotsStatsResponse where
  parseJSON = withObject "SearchableSnapshotsStatsResponse" $ \o -> do
    total <- o .:? "total"
    indices <- o .:? "indices"
    nodes <- o .:? "nodes"
    let extras =
          KM.fromList $
            filter ((`notElem` statsResponseKnownKeys) . fst) $
              KM.toList o
    pure
      SearchableSnapshotsStatsResponse
        { sssrTotal = total,
          sssrIndices = indices,
          sssrNodes = nodes,
          sssrExtras = extras
        }

instance ToJSON SearchableSnapshotsStatsResponse where
  -- 'object' (not 'omitNulls') so @sssrExtras@ round-trips verbatim even
  -- when it carries a @null@ or empty-array value — the documented
  -- forward-compat guarantee. The known fields are pre-filtered by
  -- 'catMaybes' (stripping 'Nothing's), so they never contribute a 'Null'.
  toJSON SearchableSnapshotsStatsResponse {..} =
    object $
      catMaybes
        [ ("total" .=) <$> sssrTotal,
          ("indices" .=) <$> sssrIndices,
          ("nodes" .=) <$> sssrNodes
        ]
        <> [toPair kv | kv <- KM.toList sssrExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of
-- @POST /_searchable_snapshots/{index}/_cache_stats@. The cache stats
-- are keyed by index name under @indices@; the leaf objects (cache
-- size, usage, per-node breakdown) are opaque 'Value's. Unknown
-- top-level fields survive a round-trip via 'sscsrExtras'.
data SearchableSnapshotsCacheStatsResponse = SearchableSnapshotsCacheStatsResponse
  { sscsrIndices :: Maybe (KeyMap Value),
    sscsrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

cacheStatsResponseKnownKeys :: [Key]
cacheStatsResponseKnownKeys = ["indices"]

instance FromJSON SearchableSnapshotsCacheStatsResponse where
  parseJSON = withObject "SearchableSnapshotsCacheStatsResponse" $ \o -> do
    indices <- o .:? "indices"
    let extras =
          KM.fromList $
            filter ((`notElem` cacheStatsResponseKnownKeys) . fst) $
              KM.toList o
    pure
      SearchableSnapshotsCacheStatsResponse
        { sscsrIndices = indices,
          sscsrExtras = extras
        }

instance ToJSON SearchableSnapshotsCacheStatsResponse where
  -- 'object' (not 'omitNulls') so @sscsrExtras@ round-trips verbatim.
  toJSON SearchableSnapshotsCacheStatsResponse {..} =
    object $
      catMaybes
        [ ("indices" .=) <$> sscsrIndices
        ]
        <> [toPair kv | kv <- KM.toList sscsrExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

searchableSnapshotMountIndexLens ::
  Lens' SearchableSnapshotMount IndexName
searchableSnapshotMountIndexLens =
  lens ssmIndex (\x y -> x {ssmIndex = y})

searchableSnapshotMountRenamedIndexLens ::
  Lens' SearchableSnapshotMount (Maybe Text)
searchableSnapshotMountRenamedIndexLens =
  lens ssmRenamedIndex (\x y -> x {ssmRenamedIndex = y})

searchableSnapshotMountIndexSettingsLens ::
  Lens' SearchableSnapshotMount (Maybe Value)
searchableSnapshotMountIndexSettingsLens =
  lens ssmIndexSettings (\x y -> x {ssmIndexSettings = y})

searchableSnapshotMountIgnoreIndexSettingsLens ::
  Lens' SearchableSnapshotMount (Maybe [Text])
searchableSnapshotMountIgnoreIndexSettingsLens =
  lens ssmIgnoreIndexSettings (\x y -> x {ssmIgnoreIndexSettings = y})

searchableSnapshotMountExtrasLens ::
  Lens' SearchableSnapshotMount (KeyMap Value)
searchableSnapshotMountExtrasLens =
  lens ssmExtras (\x y -> x {ssmExtras = y})

searchableSnapshotMountOptionsMasterTimeoutLens ::
  Lens' SearchableSnapshotMountOptions (Maybe Text)
searchableSnapshotMountOptionsMasterTimeoutLens =
  lens ssmoMasterTimeout (\x y -> x {ssmoMasterTimeout = y})

searchableSnapshotMountOptionsWaitForCompletionLens ::
  Lens' SearchableSnapshotMountOptions (Maybe Bool)
searchableSnapshotMountOptionsWaitForCompletionLens =
  lens ssmoWaitForCompletion (\x y -> x {ssmoWaitForCompletion = y})

searchableSnapshotMountOptionsStorageLens ::
  Lens' SearchableSnapshotMountOptions (Maybe SearchableSnapshotStorage)
searchableSnapshotMountOptionsStorageLens =
  lens ssmoStorage (\x y -> x {ssmoStorage = y})

searchableSnapshotMountResponseSnapshotLens ::
  Lens' SearchableSnapshotMountResponse (Maybe Value)
searchableSnapshotMountResponseSnapshotLens =
  lens ssmrSnapshot (\x y -> x {ssmrSnapshot = y})

searchableSnapshotMountResponseExtrasLens ::
  Lens' SearchableSnapshotMountResponse (KeyMap Value)
searchableSnapshotMountResponseExtrasLens =
  lens ssmrExtras (\x y -> x {ssmrExtras = y})

searchableSnapshotsStatsResponseTotalLens ::
  Lens' SearchableSnapshotsStatsResponse (Maybe Value)
searchableSnapshotsStatsResponseTotalLens =
  lens sssrTotal (\x y -> x {sssrTotal = y})

searchableSnapshotsStatsResponseIndicesLens ::
  Lens' SearchableSnapshotsStatsResponse (Maybe (KeyMap Value))
searchableSnapshotsStatsResponseIndicesLens =
  lens sssrIndices (\x y -> x {sssrIndices = y})

searchableSnapshotsStatsResponseNodesLens ::
  Lens' SearchableSnapshotsStatsResponse (Maybe (KeyMap Value))
searchableSnapshotsStatsResponseNodesLens =
  lens sssrNodes (\x y -> x {sssrNodes = y})

searchableSnapshotsStatsResponseExtrasLens ::
  Lens' SearchableSnapshotsStatsResponse (KeyMap Value)
searchableSnapshotsStatsResponseExtrasLens =
  lens sssrExtras (\x y -> x {sssrExtras = y})

searchableSnapshotsCacheStatsResponseIndicesLens ::
  Lens' SearchableSnapshotsCacheStatsResponse (Maybe (KeyMap Value))
searchableSnapshotsCacheStatsResponseIndicesLens =
  lens sscsrIndices (\x y -> x {sscsrIndices = y})

searchableSnapshotsCacheStatsResponseExtrasLens ::
  Lens' SearchableSnapshotsCacheStatsResponse (KeyMap Value)
searchableSnapshotsCacheStatsResponseExtrasLens =
  lens sscsrExtras (\x y -> x {sscsrExtras = y})
