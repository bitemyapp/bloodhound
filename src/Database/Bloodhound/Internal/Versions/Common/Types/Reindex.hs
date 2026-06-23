{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Reindex
  ( -- * Request body
    ReindexRequest (..),
    mkReindexRequest,

    -- * Request options (URI params)
    ReindexOptions (..),
    defaultReindexOptions,
    reindexOptionsParams,

    -- * Request and response sub-types
    ReindexConflicts (..),
    ReindexSource (..),
    ReindexSlice (..),
    ReindexDest (..),
    ReindexScript (..),
    ReindexResponse (..),
    ReindexRetries (..),

    -- * Rethrottle
    RethrottleRate (..),
    renderRethrottleRate,

    -- * Deprecated aliases
    ReindexOpType,

    -- * Optics
    reindexRequestConflictsLens,
    reindexRequestSourceLens,
    reindexRequestDestLens,
    reindexRequestScriptLens,
    reindexRequestMaxDocsLens,
    reindexSourceIndexLens,
    reindexSourceMaxDocsLens,
    reindexSourceQueryLens,
    reindexSourceSizeLens,
    reindexSourceSliceLens,
    reindexSliceIdLens,
    reindexSliceMaxLens,
    reindexDestIndexLens,
    reindexDestVersionTypeLens,
    reindexDestOpTypeLens,
    reindexScriptLanguageLens,
    reindexScriptSourceLens,
    reindexResponseTookLens,
    reindexResponseUpdatedLens,
    reindexResponseCreatedLens,
    reindexResponseBatchesLens,
    reindexResponseVersionConflictsLens,
    reindexResponseThrottledMillisLens,
    reindexResponseTotalLens,
    reindexResponseDeletedLens,
    reindexResponseNoopsLens,
    reindexResponseTimedOutLens,
    reindexResponseRetriesLens,
    reindexResponseThrottledUntilMillisLens,
    reindexRetriesBulkLens,
    reindexRetriesSearchLens,
    rioConflictsLens,
    rioRefreshLens,
    rioTimeoutLens,
    rioScrollLens,
    rioWaitForActiveShardsLens,
    rioRequestsPerSecondLens,
    rioSlicesLens,
    rioPipelineLens,
    rioRequireAliasLens,
    rioMaxDocsLens,
  )
where

import Data.Aeson
import Data.List.NonEmpty
import Data.Maybe (catMaybes)
import Data.Scientific (floatingOrInteger)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Scientific, omitNulls, showText)
import Database.Bloodhound.Internal.Versions.Common.Types.Document
  ( ConflictsPolicy (..),
    Slices (..),
    renderConflictsPolicy,
    renderSlices,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Indices
  ( ActiveShardCount,
    renderActiveShardCount,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes (IndexName)
import Database.Bloodhound.Internal.Versions.Common.Types.OpType (OpType (..))
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Query)
import Database.Bloodhound.Internal.Versions.Common.Types.Refresh
  ( RefreshPolicy,
    renderRefreshPolicy,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Script (ScriptLanguage)
import Database.Bloodhound.Internal.Versions.Common.Types.VersionType
  ( VersionType (..),
  )
import GHC.Generics
import Numeric.Natural (Natural)
import Optics.Lens

data ReindexRequest = ReindexRequest
  { reindexConflicts :: Maybe ReindexConflicts,
    reindexSource :: ReindexSource,
    reindexDest :: ReindexDest,
    reindexScript :: Maybe ReindexScript,
    -- | Top-level @max_docs@ cap on the number of documents processed.
    -- Available since ES 7.9; the older 'reindexSourceMaxDocs' form is
    -- kept for backwards compatibility but new code should prefer this
    -- field. See
    -- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-reindex.html#docs-reindex-api-request-body>.
    reindexMaxDocs :: Maybe Natural
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ReindexRequest where
  toJSON ReindexRequest {..} =
    omitNulls
      [ "conflicts" .= reindexConflicts,
        "source" .= reindexSource,
        "dest" .= reindexDest,
        "script" .= reindexScript,
        "max_docs" .= reindexMaxDocs
      ]

instance FromJSON ReindexRequest where
  parseJSON = withObject "ReindexRequest" $ \v ->
    ReindexRequest
      <$> v .:? "conflicts"
      <*> v .: "source"
      <*> v .: "dest"
      <*> v .:? "script"
      <*> v .:? "max_docs"

reindexRequestConflictsLens :: Lens' ReindexRequest (Maybe ReindexConflicts)
reindexRequestConflictsLens = lens reindexConflicts (\x y -> x {reindexConflicts = y})

reindexRequestSourceLens :: Lens' ReindexRequest ReindexSource
reindexRequestSourceLens = lens reindexSource (\x y -> x {reindexSource = y})

reindexRequestDestLens :: Lens' ReindexRequest ReindexDest
reindexRequestDestLens = lens reindexDest (\x y -> x {reindexDest = y})

reindexRequestScriptLens :: Lens' ReindexRequest (Maybe ReindexScript)
reindexRequestScriptLens = lens reindexScript (\x y -> x {reindexScript = y})

reindexRequestMaxDocsLens :: Lens' ReindexRequest (Maybe Natural)
reindexRequestMaxDocsLens = lens reindexMaxDocs (\x y -> x {reindexMaxDocs = y})

data ReindexConflicts
  = ReindexAbortOnConflicts
  | ReindexProceedOnConflicts
  deriving stock (Eq, Show, Generic)

instance FromJSON ReindexConflicts where
  parseJSON = withText "ReindexConflicts" $ \case
    "abort" -> pure ReindexAbortOnConflicts
    "proceed" -> pure ReindexProceedOnConflicts
    s -> fail $ "Expected one of [abort, proceed], found: " <> show s

instance ToJSON ReindexConflicts where
  toJSON =
    String . \case
      ReindexAbortOnConflicts -> "abort"
      ReindexProceedOnConflicts -> "proceed"

-- | Elasticsearch also supports reindex from remote, it could be added here if required
data ReindexSource = ReindexSource
  { reindexSourceIndex :: NonEmpty IndexName,
    reindexSourceMaxDocs :: Maybe Int,
    reindexSourceQuery :: Maybe Query,
    reindexSourceSize :: Maybe Int,
    reindexSourceSlice :: Maybe ReindexSlice
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ReindexSource where
  toJSON ReindexSource {..} =
    omitNulls
      [ "index" .= reindexSourceIndex,
        "max_docs" .= reindexSourceMaxDocs,
        "query" .= reindexSourceQuery,
        "size" .= reindexSourceSize,
        "slice" .= reindexSourceSlice
      ]

instance FromJSON ReindexSource where
  parseJSON = withObject "ReindexSource" $ \v ->
    ReindexSource
      <$> v .: "index"
      <*> v .:? "max_docs"
      <*> v .:? "query"
      <*> v .:? "size"
      <*> v .:? "slice"

reindexSourceIndexLens :: Lens' ReindexSource (NonEmpty IndexName)
reindexSourceIndexLens = lens reindexSourceIndex (\x y -> x {reindexSourceIndex = y})

reindexSourceMaxDocsLens :: Lens' ReindexSource (Maybe Int)
reindexSourceMaxDocsLens = lens reindexSourceMaxDocs (\x y -> x {reindexSourceMaxDocs = y})

reindexSourceQueryLens :: Lens' ReindexSource (Maybe Query)
reindexSourceQueryLens = lens reindexSourceQuery (\x y -> x {reindexSourceQuery = y})

reindexSourceSizeLens :: Lens' ReindexSource (Maybe Int)
reindexSourceSizeLens = lens reindexSourceSize (\x y -> x {reindexSourceSize = y})

reindexSourceSliceLens :: Lens' ReindexSource (Maybe ReindexSlice)
reindexSourceSliceLens = lens reindexSourceSlice (\x y -> x {reindexSourceSlice = y})

data ReindexSlice = ReindexSlice
  { reindexSliceId :: Maybe Int,
    reindexSliceMax :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ReindexSlice where
  toJSON ReindexSlice {..} =
    omitNulls ["id" .= reindexSliceId, "max" .= reindexSliceMax]

instance FromJSON ReindexSlice where
  parseJSON = withObject "ReindexSlice" $ \v ->
    ReindexSlice <$> v .:? "id" <*> v .:? "max"

reindexSliceIdLens :: Lens' ReindexSlice (Maybe Int)
reindexSliceIdLens = lens reindexSliceId (\x y -> x {reindexSliceId = y})

reindexSliceMaxLens :: Lens' ReindexSlice (Maybe Int)
reindexSliceMaxLens = lens reindexSliceMax (\x y -> x {reindexSliceMax = y})

data ReindexDest = ReindexDest
  { reindexDestIndex :: IndexName,
    reindexDestVersionType :: Maybe VersionType,
    reindexDestOpType :: Maybe OpType
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ReindexDest where
  toJSON ReindexDest {..} =
    omitNulls
      [ "index" .= reindexDestIndex,
        "version_type" .= reindexDestVersionType,
        "op_type" .= reindexDestOpType
      ]

instance FromJSON ReindexDest where
  parseJSON = withObject "ReindexDest" $ \v ->
    ReindexDest
      <$> v .: "index"
      <*> v .:? "version_type"
      <*> v .:? "op_type"

reindexDestIndexLens :: Lens' ReindexDest IndexName
reindexDestIndexLens = lens reindexDestIndex (\x y -> x {reindexDestIndex = y})

reindexDestVersionTypeLens :: Lens' ReindexDest (Maybe VersionType)
reindexDestVersionTypeLens = lens reindexDestVersionType (\x y -> x {reindexDestVersionType = y})

reindexDestOpTypeLens :: Lens' ReindexDest (Maybe OpType)
reindexDestOpTypeLens = lens reindexDestOpType (\x y -> x {reindexDestOpType = y})

-- | Deprecated backwards-compatibility alias for the now-shared 'OpType'.
-- Kept until the next major version so that existing imports
-- (@Database.Bloodhound.Common.Types.Reindex.ReindexOpType@) keep
-- compiling. New code should use 'OpType' directly.
{-# DEPRECATED ReindexOpType "Use Database.Bloodhound.Common.Types.OpType instead." #-}

type ReindexOpType = OpType

data ReindexScript = ReindexScript
  { reindexScriptLanguage :: ScriptLanguage,
    reindexScriptSource :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ReindexScript where
  toJSON ReindexScript {..} =
    object
      [ "language" .= reindexScriptLanguage,
        "source" .= reindexScriptSource
      ]

instance FromJSON ReindexScript where
  parseJSON = withObject "ReindexScript" $ \v ->
    ReindexScript
      <$> v .: "language"
      <*> v .: "source"

reindexScriptLanguageLens :: Lens' ReindexScript ScriptLanguage
reindexScriptLanguageLens = lens reindexScriptLanguage (\x y -> x {reindexScriptLanguage = y})

reindexScriptSourceLens :: Lens' ReindexScript Text
reindexScriptSourceLens = lens reindexScriptSource (\x y -> x {reindexScriptSource = y})

mkReindexRequest :: IndexName -> IndexName -> ReindexRequest
mkReindexRequest src dst =
  ReindexRequest
    { reindexSource =
        ReindexSource
          { reindexSourceIndex = src :| [],
            reindexSourceMaxDocs = Nothing,
            reindexSourceQuery = Nothing,
            reindexSourceSize = Nothing,
            reindexSourceSlice = Nothing
          },
      reindexDest =
        ReindexDest
          { reindexDestIndex = dst,
            reindexDestVersionType = Nothing,
            reindexDestOpType = Nothing
          },
      reindexConflicts = Nothing,
      reindexScript = Nothing,
      reindexMaxDocs = Nothing
    }

data ReindexResponse = ReindexResponse
  { -- | Total elapsed milliseconds. The ES docs mark no top-level
    -- response field as Required, so every field is decoded with
    -- '.:?' and exposed as 'Maybe'; callers that previously read
    -- these as 'Int' must now handle 'Maybe Int'.
    reindexResponseTook :: Maybe Int,
    reindexResponseUpdated :: Maybe Int,
    reindexResponseCreated :: Maybe Int,
    reindexResponseBatches :: Maybe Int,
    reindexResponseVersionConflicts :: Maybe Int,
    reindexResponseThrottledMillis :: Maybe Int,
    -- | The fields below were silently discarded by the previous
    -- decoder. They are documented on the reindex response body
    -- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-reindex.html#docs-reindex-api-response-body>);
    -- see <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-reindex>
    -- for the canonical field list.
    reindexResponseTotal :: Maybe Int,
    reindexResponseDeleted :: Maybe Int,
    reindexResponseNoops :: Maybe Int,
    reindexResponseTimedOut :: Maybe Bool,
    reindexResponseRetries :: Maybe ReindexRetries,
    reindexResponseThrottledUntilMillis :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ReindexResponse where
  toJSON ReindexResponse {..} =
    omitNulls
      [ "took" .= reindexResponseTook,
        "updated" .= reindexResponseUpdated,
        "created" .= reindexResponseCreated,
        "batches" .= reindexResponseBatches,
        "version_conflicts" .= reindexResponseVersionConflicts,
        "throttled_millis" .= reindexResponseThrottledMillis,
        "total" .= reindexResponseTotal,
        "deleted" .= reindexResponseDeleted,
        "noops" .= reindexResponseNoops,
        "timed_out" .= reindexResponseTimedOut,
        "retries" .= reindexResponseRetries,
        "throttled_until_millis" .= reindexResponseThrottledUntilMillis
      ]

instance FromJSON ReindexResponse where
  parseJSON = withObject "ReindexResponse" $ \v ->
    ReindexResponse
      <$> v .:? "took"
      <*> v .:? "updated"
      <*> v .:? "created"
      <*> v .:? "batches"
      <*> v .:? "version_conflicts"
      <*> v .:? "throttled_millis"
      <*> v .:? "total"
      <*> v .:? "deleted"
      <*> v .:? "noops"
      <*> v .:? "timed_out"
      <*> v .:? "retries"
      <*> v .:? "throttled_until_millis"

reindexResponseTookLens :: Lens' ReindexResponse (Maybe Int)
reindexResponseTookLens = lens reindexResponseTook (\x y -> x {reindexResponseTook = y})

reindexResponseUpdatedLens :: Lens' ReindexResponse (Maybe Int)
reindexResponseUpdatedLens = lens reindexResponseUpdated (\x y -> x {reindexResponseUpdated = y})

reindexResponseCreatedLens :: Lens' ReindexResponse (Maybe Int)
reindexResponseCreatedLens = lens reindexResponseCreated (\x y -> x {reindexResponseCreated = y})

reindexResponseBatchesLens :: Lens' ReindexResponse (Maybe Int)
reindexResponseBatchesLens = lens reindexResponseBatches (\x y -> x {reindexResponseBatches = y})

reindexResponseVersionConflictsLens :: Lens' ReindexResponse (Maybe Int)
reindexResponseVersionConflictsLens = lens reindexResponseVersionConflicts (\x y -> x {reindexResponseVersionConflicts = y})

reindexResponseThrottledMillisLens :: Lens' ReindexResponse (Maybe Int)
reindexResponseThrottledMillisLens = lens reindexResponseThrottledMillis (\x y -> x {reindexResponseThrottledMillis = y})

reindexResponseTotalLens :: Lens' ReindexResponse (Maybe Int)
reindexResponseTotalLens = lens reindexResponseTotal (\x y -> x {reindexResponseTotal = y})

reindexResponseDeletedLens :: Lens' ReindexResponse (Maybe Int)
reindexResponseDeletedLens = lens reindexResponseDeleted (\x y -> x {reindexResponseDeleted = y})

reindexResponseNoopsLens :: Lens' ReindexResponse (Maybe Int)
reindexResponseNoopsLens = lens reindexResponseNoops (\x y -> x {reindexResponseNoops = y})

reindexResponseTimedOutLens :: Lens' ReindexResponse (Maybe Bool)
reindexResponseTimedOutLens = lens reindexResponseTimedOut (\x y -> x {reindexResponseTimedOut = y})

reindexResponseRetriesLens :: Lens' ReindexResponse (Maybe ReindexRetries)
reindexResponseRetriesLens = lens reindexResponseRetries (\x y -> x {reindexResponseRetries = y})

reindexResponseThrottledUntilMillisLens :: Lens' ReindexResponse (Maybe Int)
reindexResponseThrottledUntilMillisLens = lens reindexResponseThrottledUntilMillis (\x y -> x {reindexResponseThrottledUntilMillis = y})

-- | Nested @retries@ object returned in a 'ReindexResponse' (and per
-- slice in 'ReindexSliceStatus'). Both fields are documented as
-- Required inside the object, but are decoded leniently so partial
-- payloads from any backend still round-trip. See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-reindex>.
data ReindexRetries = ReindexRetries
  { reindexRetriesBulk :: Maybe Int,
    reindexRetriesSearch :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ReindexRetries where
  toJSON ReindexRetries {..} =
    omitNulls
      [ "bulk" .= reindexRetriesBulk,
        "search" .= reindexRetriesSearch
      ]

instance FromJSON ReindexRetries where
  parseJSON = withObject "ReindexRetries" $ \v ->
    ReindexRetries
      <$> v .:? "bulk"
      <*> v .:? "search"

reindexRetriesBulkLens :: Lens' ReindexRetries (Maybe Int)
reindexRetriesBulkLens = lens reindexRetriesBulk (\x y -> x {reindexRetriesBulk = y})

reindexRetriesSearchLens :: Lens' ReindexRetries (Maybe Int)
reindexRetriesSearchLens = lens reindexRetriesSearch (\x y -> x {reindexRetriesSearch = y})

-- | URI query parameters accepted by @POST /_reindex@. Mirrors the
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Document.ByQueryOptions'
-- pattern: every field is 'Maybe', the @default…@ value leaves every
-- field @Nothing@ so the legacy parameterless entry points
-- ('Database.Bloodhound.Common.Requests.reindex' and
-- 'Database.Bloodhound.Common.Requests.reindexAsync') remain
-- byte-for-byte identical on the wire, and the renderer drops @Nothing@
-- fields via 'Data.Maybe.catMaybes'. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-reindex.html#docs-reindex-api-query-params docs-reindex-api-query-params>.
--
-- @wait_for_completion@ is deliberately omitted: the synchronous
-- 'Database.Bloodhound.Common.Requests.reindexWith' returns a
-- 'ReindexResponse', while the asynchronous
-- 'Database.Bloodhound.Common.Requests.reindexAsyncWith' forces
-- @wait_for_completion=false@ and returns a 'TaskNodeId' instead.
data ReindexOptions = ReindexOptions
  { -- | @conflicts@ — what to do on version conflict. The body-level
    -- 'reindexConflicts' sets the same internal flag; ES does not
    -- document a precedence when both are sent, so callers should use
    -- one or the other. The URI form is the one documented on the
    -- reindex API reference page.
    rioConflicts :: Maybe ConflictsPolicy,
    -- | @refresh@ — refresh all shards involved after the reindex
    -- completes.
    rioRefresh :: Maybe RefreshPolicy,
    -- | @timeout@ — per-request wall-clock timeout, e.g. @"5s"@.
    rioTimeout :: Maybe Text,
    -- | @scroll@ — how long to keep the search context alive when
    -- paging through the reindex, e.g. @"1m"@.
    rioScroll :: Maybe Text,
    -- | @wait_for_active_shards@ — number of active shard copies required
    -- before the reindex starts.
    rioWaitForActiveShards :: Maybe ActiveShardCount,
    -- | @requests_per_second@ — throttle, in sub-requests per second.
    -- @Just 0@ disables throttling. The JSON encoding is intentionally
    -- 'ToJSON' so callers can pass any integer (ES accepts floats, but
    -- whole numbers cover the common case).
    rioRequestsPerSecond :: Maybe Natural,
    -- | @slices@ — parallelism.
    rioSlices :: Maybe Slices,
    -- | @pipeline@ — ingest pipeline to apply to each destination document.
    rioPipeline :: Maybe Text,
    -- | @require_alias@ — when @Just True@ require the destination to be
    -- an alias.
    rioRequireAlias :: Maybe Bool,
    -- | @max_docs@ URI parameter. Distinct from the body-level
    -- 'reindexMaxDocs' / 'reindexSourceMaxDocs'; ES accepts any of the
    -- three, but the URI form is the one exposed on the docs page.
    rioMaxDocs :: Maybe Natural
  }
  deriving stock (Eq, Show)

-- | 'ReindexOptions' with every field @Nothing@. Emits an empty query
-- string, preserving the wire behaviour of the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.reindex' and
-- 'Database.Bloodhound.Common.Requests.reindexAsync'.
--
-- Note on @wait_for_completion@: unlike
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Document.ByQueryOptions',
-- 'ReindexOptions' deliberately does /not/ expose @wait_for_completion@.
-- The synchronous entry point returns a 'ReindexResponse' while the
-- asynchronous one returns a 'TaskNodeId'; the two response shapes are
-- incompatible, so they get separate entry points
-- ('Database.Bloodhound.Common.Requests.reindexWith' vs
-- 'Database.Bloodhound.Common.Requests.reindexAsyncWith') rather than
-- a single polymorphic function. This is an intentional divergence
-- from the @updateByQuery@ pattern.
defaultReindexOptions :: ReindexOptions
defaultReindexOptions =
  ReindexOptions
    { rioConflicts = Nothing,
      rioRefresh = Nothing,
      rioTimeout = Nothing,
      rioScroll = Nothing,
      rioWaitForActiveShards = Nothing,
      rioRequestsPerSecond = Nothing,
      rioSlices = Nothing,
      rioPipeline = Nothing,
      rioRequireAlias = Nothing,
      rioMaxDocs = Nothing
    }

-- | Render a 'ReindexOptions' record as a @key=value@ list for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'. @Nothing@
-- fields are omitted.
reindexOptionsParams :: ReindexOptions -> [(Text, Maybe Text)]
reindexOptionsParams ReindexOptions {..} =
  catMaybes
    [ ("conflicts",) . Just . renderConflictsPolicy <$> rioConflicts,
      ("refresh",) . Just . renderRefreshPolicy <$> rioRefresh,
      ("timeout",) . Just <$> rioTimeout,
      ("scroll",) . Just <$> rioScroll,
      ("wait_for_active_shards",) . Just . renderActiveShardCount <$> rioWaitForActiveShards,
      ("requests_per_second",) . Just . showText <$> rioRequestsPerSecond,
      ("slices",) . Just . renderSlices <$> rioSlices,
      ("pipeline",) . Just <$> rioPipeline,
      ("require_alias",) . Just . boolText <$> rioRequireAlias,
      ("max_docs",) . Just . showText <$> rioMaxDocs
    ]
  where
    boolText :: Bool -> Text
    boolText True = "true"
    boolText False = "false"

rioConflictsLens :: Lens' ReindexOptions (Maybe ConflictsPolicy)
rioConflictsLens = lens rioConflicts (\x y -> x {rioConflicts = y})

rioRefreshLens :: Lens' ReindexOptions (Maybe RefreshPolicy)
rioRefreshLens = lens rioRefresh (\x y -> x {rioRefresh = y})

rioTimeoutLens :: Lens' ReindexOptions (Maybe Text)
rioTimeoutLens = lens rioTimeout (\x y -> x {rioTimeout = y})

rioScrollLens :: Lens' ReindexOptions (Maybe Text)
rioScrollLens = lens rioScroll (\x y -> x {rioScroll = y})

rioWaitForActiveShardsLens :: Lens' ReindexOptions (Maybe ActiveShardCount)
rioWaitForActiveShardsLens = lens rioWaitForActiveShards (\x y -> x {rioWaitForActiveShards = y})

rioRequestsPerSecondLens :: Lens' ReindexOptions (Maybe Natural)
rioRequestsPerSecondLens = lens rioRequestsPerSecond (\x y -> x {rioRequestsPerSecond = y})

rioSlicesLens :: Lens' ReindexOptions (Maybe Slices)
rioSlicesLens = lens rioSlices (\x y -> x {rioSlices = y})

rioPipelineLens :: Lens' ReindexOptions (Maybe Text)
rioPipelineLens = lens rioPipeline (\x y -> x {rioPipeline = y})

rioRequireAliasLens :: Lens' ReindexOptions (Maybe Bool)
rioRequireAliasLens = lens rioRequireAlias (\x y -> x {rioRequireAlias = y})

rioMaxDocsLens :: Lens' ReindexOptions (Maybe Natural)
rioMaxDocsLens = lens rioMaxDocs (\x y -> x {rioMaxDocs = y})

-- | Throttle rate for @POST /_reindex/{task_id}/_rethrottle@. ES accepts
-- either @-1@ (disable throttling entirely) or any non-negative decimal
-- such as @1.7@ or @12@. 'RethrottleUnlimited' makes the @-1@ case
-- explicit at the type level rather than relying on a sentinel; callers
-- who want a numeric rate should use 'RethrottlePerSecond' with a
-- non-negative 'Scientific'. Passing a negative value to
-- 'RethrottlePerSecond' is not validated — it will render as @-N@ on the
-- wire and ES will treat it as unlimited.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-reindex.html#docs-reindex-rethrottle-api docs-reindex-rethrottle-api>.
data RethrottleRate
  = -- | @requests_per_second=-1@ — disable throttling.
    RethrottleUnlimited
  | -- | @requests_per_second=<n>@ — throttle to @n@ documents per
    -- second, where @n@ is any non-negative decimal.
    RethrottlePerSecond Scientific
  deriving stock (Eq, Show)

-- | Render a 'RethrottleRate' as the value of the @requests_per_second@
-- URI parameter. Integer-valued rates are printed without a trailing
-- @.0@ (so @12@ renders as @\"12\"@, not @\"12.0\"@), matching the
-- examples in the ES docs; genuinely fractional rates keep their
-- fractional form.
renderRethrottleRate :: RethrottleRate -> Text
renderRethrottleRate RethrottleUnlimited = "-1"
renderRethrottleRate (RethrottlePerSecond n) =
  case floatingOrInteger n :: Either Double Integer of
    Right i -> showText i
    Left d -> showText d
