{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- | URI-level option records and the request-body type for the
-- document-oriented endpoints that previously only supported a single
-- hard-coded wire shape:
--
--   * 'GetDocumentOptions' — the @GET \/{index}\/_doc\/{id}@ (and mget)
--     URI parameters (@_source@, @_source_includes@\/@_source_excludes@,
--     @stored_fields@, @preference@, @realtime@, @refresh@, @routing@,
--     @version@, @version_type@).
--   * 'GetDocumentSourceOptions' — the @GET \/{index}\/_doc\/{id}\/_source@
--     URI parameters (a subset of 'GetDocumentOptions' that drops
--     @stored_fields@ and the @_source@ toggle).
--   * 'DeleteDocumentOptions' — the @DELETE \/{index}\/_doc\/{id}@
--     URI parameters (@wait_for_active_shards@, @refresh@, @routing@,
--     @timeout@, @version@, @version_type@, @if_seq_no@,
--     @if_primary_term@).
--   * 'DocumentExistsOptions' — the @HEAD \/{index}\/_doc\/{id}@
--     existence-check URI parameters (@stored_fields@, @preference@,
--     @realtime@, @refresh@, @routing@, @version@, @version_type@).
--   * 'DocumentSourceExistsOptions' — the
--     @HEAD \/{index}\/_doc\/{id}\/_source@ existence-check URI
--     parameters (a subset of 'DocumentExistsOptions' that drops
--     @stored_fields@).
--   * 'ByQueryOptions' — the shared URI parameters of
--     @POST \/{index}\/_update_by_query@ and
--     @POST \/{index}\/_delete_by_query@ (@conflicts@,
--     @wait_for_completion@, @slices@, @max_docs@, @routing@,
--     @scroll_size@, @refresh@, @timeout@, @scroll@, @request_cache@,
--     @pipeline@).
--   * 'UpdateBody' — the @POST \/{index}\/_update\/{id}@ request body,
--     which is a discriminated union: a partial-document update
--     (@{\"doc\": …}@) or a script-driven update
--     (@{\"script\": …, \"upsert\": …, \"scripted_upsert\": …}@).
--
-- All six options records follow the same convention established by
-- "Database.Bloodhound.Internal.Versions.Common.Types.Bulk" and
-- "Database.Bloodhound.Internal.Versions.Common.Types.Search": every
-- field is 'Maybe', the @default…@ value leaves every field @Nothing@
-- so that the legacy parameterless entry points remain byte-for-byte
-- identical on the wire, and the @…OptionsParams@ renderers drop
-- @Nothing@ fields via 'Data.Maybe.catMaybes'.
module Database.Bloodhound.Internal.Versions.Common.Types.Document
  ( -- * GetDocument options
    GetDocumentOptions (..),
    defaultGetDocumentOptions,
    getDocumentOptionsParams,

    -- * GetDocumentSource options
    GetDocumentSourceOptions (..),
    defaultGetDocumentSourceOptions,
    getDocumentSourceOptionsParams,

    -- * DeleteDocument options
    DeleteDocumentOptions (..),
    defaultDeleteDocumentOptions,
    deleteDocumentOptionsParams,

    -- * DocumentExists options
    DocumentExistsOptions (..),
    defaultDocumentExistsOptions,
    documentExistsOptionsParams,

    -- * DocumentSourceExists options
    DocumentSourceExistsOptions (..),
    defaultDocumentSourceExistsOptions,
    documentSourceExistsParams,

    -- * ByQuery options
    ByQueryOptions (..),
    ConflictsPolicy (..),
    Slices (..),
    defaultByQueryOptions,
    byQueryOptionsParams,
    renderConflictsPolicy,
    renderSlices,

    -- * UpdateBody
    UpdateBody (..),
    mkUpdateDoc,
    mkUpdateScript,

    -- * Optics
    gdoSourceLens,
    gdoSourceIncludesLens,
    gdoSourceExcludesLens,
    gdoStoredFieldsLens,
    gdoPreferenceLens,
    gdoRealtimeLens,
    gdoRefreshLens,
    gdoRoutingLens,
    gdoVersionLens,
    gdoVersionTypeLens,
    gdsoSourceIncludesLens,
    gdsoSourceExcludesLens,
    gdsoPreferenceLens,
    gdsoRealtimeLens,
    gdsoRefreshLens,
    gdsoRoutingLens,
    gdsoVersionLens,
    gdsoVersionTypeLens,
    ddoWaitForActiveShardsLens,
    ddoRefreshLens,
    ddoRoutingLens,
    ddoTimeoutLens,
    ddoVersionLens,
    ddoVersionTypeLens,
    ddoIfSeqNoLens,
    ddoIfPrimaryTermLens,
    deoStoredFieldsLens,
    deoPreferenceLens,
    deoRealtimeLens,
    deoRefreshLens,
    deoRoutingLens,
    deoVersionLens,
    deoVersionTypeLens,
    dseoPreferenceLens,
    dseoRealtimeLens,
    dseoRefreshLens,
    dseoRoutingLens,
    dseoVersionLens,
    dseoVersionTypeLens,
    bqoConflictsLens,
    bqoWaitForCompletionLens,
    bqoRefreshLens,
    bqoTimeoutLens,
    bqoScrollLens,
    bqoScrollSizeLens,
    bqoSlicesLens,
    bqoRoutingLens,
    bqoMaxDocsLens,
    bqoRequestCacheLens,
    bqoPipelineLens,
  )
where

import Data.Aeson (ToJSON (..), Value, (.=))
import Data.Word (Word64)
import Database.Bloodhound.Internal.Utils.Imports
  ( Lens',
    Text,
    catMaybes,
    lens,
    omitNulls,
    showText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Indices
  ( ActiveShardCount,
    renderActiveShardCount,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Refresh
  ( RefreshPolicy,
    renderRefreshPolicy,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Script
  ( Script,
    scriptInnerValue,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.VersionType
  ( VersionType,
    renderVersionType,
  )
import Numeric.Natural (Natural)

-- | URI parameters of the @GET \/{index}\/_doc\/{id}@ endpoint and its
-- multi-get siblings. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-get.html#docs-get-api-query-params docs-get>
-- and
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-multi-get.html docs-multi-get>.
data GetDocumentOptions = GetDocumentOptions
  { -- | @_source@ — when @Just False@ the source is omitted from the
    -- response entirely. @Just True@ emits @_source=true@ explicitly
    -- (the server treats it the same as @Nothing@, which omits the
    -- parameter and relies on the default of returning the source).
    gdoSource :: Maybe Bool,
    -- | @_source_includes@ — comma-separated field globs to include.
    gdoSourceIncludes :: Maybe Text,
    -- | @_source_excludes@ — comma-separated field globs to exclude.
    gdoSourceExcludes :: Maybe Text,
    -- | @stored_fields@ — comma-separated list of stored fields to
    -- return. Note this is the deprecated 7.x field-selection mechanism;
    -- new code should prefer the @fields@ body field of @\_search@. It is
    -- still honoured by the GET API.
    gdoStoredFields :: Maybe Text,
    -- | @preference@ — shard/route preference, e.g. @"_local"@.
    gdoPreference :: Maybe Text,
    -- | @realtime@ — when @Just False@, fetch the document from the
    -- index rather than the translog (realtime). Defaults to @true@.
    gdoRealtime :: Maybe Bool,
    -- | @refresh@ — when @Just True@, refresh the relevant shard before
    -- fetching so the GET sees the effect of the most recent indexed
    -- document.
    gdoRefresh :: Maybe Bool,
    -- | @routing@ — target shard routing value. Must match the value
    -- used at index time for routed documents.
    gdoRouting :: Maybe Text,
    -- | @version@ — return the document only if its current version
    -- matches. Typically combined with 'gdoVersionType' = external.
    gdoVersion :: Maybe Word64,
    -- | @version_type@ — how to interpret 'gdoVersion'. See the
    -- 'VersionType' renderer for the accepted values.
    gdoVersionType :: Maybe VersionType
  }
  deriving stock (Eq, Show)

-- | 'GetDocumentOptions' with every field @Nothing@. Emits an empty
-- query string, preserving the wire behaviour of the legacy
-- parameterless 'Database.Bloodhound.Common.Requests.getDocument'.
defaultGetDocumentOptions :: GetDocumentOptions
defaultGetDocumentOptions =
  GetDocumentOptions
    { gdoSource = Nothing,
      gdoSourceIncludes = Nothing,
      gdoSourceExcludes = Nothing,
      gdoStoredFields = Nothing,
      gdoPreference = Nothing,
      gdoRealtime = Nothing,
      gdoRefresh = Nothing,
      gdoRouting = Nothing,
      gdoVersion = Nothing,
      gdoVersionType = Nothing
    }

-- | Render a 'GetDocumentOptions' record as a @key=value@ list for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'. @Nothing@
-- fields are omitted; the order of the list is stable but unspecified.
getDocumentOptionsParams :: GetDocumentOptions -> [(Text, Maybe Text)]
getDocumentOptionsParams GetDocumentOptions {..} =
  catMaybes
    [ ("_source",) . Just . boolText <$> gdoSource,
      ("_source_includes",) . Just <$> gdoSourceIncludes,
      ("_source_excludes",) . Just <$> gdoSourceExcludes,
      ("stored_fields",) . Just <$> gdoStoredFields,
      ("preference",) . Just <$> gdoPreference,
      ("realtime",) . Just . boolText <$> gdoRealtime,
      ("refresh",) . Just . boolText <$> gdoRefresh,
      ("routing",) . Just <$> gdoRouting,
      ("version",) . Just . showText <$> gdoVersion,
      ("version_type",) . Just . renderVersionType <$> gdoVersionType
    ]

-- | URI parameters of the
-- @GET \/{index}\/_doc\/{id}\/_source@ endpoint. This is a subset of
-- 'GetDocumentOptions': the @_source=true@\/@_source=false@ toggle is
-- meaningless for a source-only endpoint (the whole response is the
-- @_source@ object), and @stored_fields@ is not honoured by the
-- source API (it belongs to the full GET envelope). See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-get.html#get-source-api docs-get-source-api>.
data GetDocumentSourceOptions = GetDocumentSourceOptions
  { -- | @_source_includes@ — comma-separated field globs to include.
    gdsoSourceIncludes :: Maybe Text,
    -- | @_source_excludes@ — comma-separated field globs to exclude.
    gdsoSourceExcludes :: Maybe Text,
    -- | @preference@ — shard/route preference, e.g. @"_local"@.
    gdsoPreference :: Maybe Text,
    -- | @realtime@ — when @Just False@, fetch the document from the
    -- index rather than the translog (realtime). Defaults to @true@.
    gdsoRealtime :: Maybe Bool,
    -- | @refresh@ — when @Just True@, refresh the relevant shard
    -- before fetching so the source GET sees the effect of the most
    -- recent indexed document.
    gdsoRefresh :: Maybe Bool,
    -- | @routing@ — target shard routing value. Must match the value
    -- used at index time for routed documents.
    gdsoRouting :: Maybe Text,
    -- | @version@ — return the document only if its current version
    -- matches. Typically combined with 'gdsoVersionType' = external.
    gdsoVersion :: Maybe Word64,
    -- | @version_type@ — how to interpret 'gdsoVersion'. See the
    -- 'VersionType' renderer for the accepted values.
    gdsoVersionType :: Maybe VersionType
  }
  deriving stock (Eq, Show)

-- | 'GetDocumentSourceOptions' with every field @Nothing@. Emits an
-- empty query string, preserving the wire behaviour of the
-- parameterless
-- 'Database.Bloodhound.Common.Requests.getDocumentSource'.
defaultGetDocumentSourceOptions :: GetDocumentSourceOptions
defaultGetDocumentSourceOptions =
  GetDocumentSourceOptions
    { gdsoSourceIncludes = Nothing,
      gdsoSourceExcludes = Nothing,
      gdsoPreference = Nothing,
      gdsoRealtime = Nothing,
      gdsoRefresh = Nothing,
      gdsoRouting = Nothing,
      gdsoVersion = Nothing,
      gdsoVersionType = Nothing
    }

-- | Render a 'GetDocumentSourceOptions' record as a @key=value@ list
-- for 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'.
-- @Nothing@ fields are omitted; the order of the list is stable but
-- unspecified.
getDocumentSourceOptionsParams :: GetDocumentSourceOptions -> [(Text, Maybe Text)]
getDocumentSourceOptionsParams GetDocumentSourceOptions {..} =
  catMaybes
    [ ("_source_includes",) . Just <$> gdsoSourceIncludes,
      ("_source_excludes",) . Just <$> gdsoSourceExcludes,
      ("preference",) . Just <$> gdsoPreference,
      ("realtime",) . Just . boolText <$> gdsoRealtime,
      ("refresh",) . Just . boolText <$> gdsoRefresh,
      ("routing",) . Just <$> gdsoRouting,
      ("version",) . Just . showText <$> gdsoVersion,
      ("version_type",) . Just . renderVersionType <$> gdsoVersionType
    ]

-- | URI parameters of the @DELETE \/{index}\/_doc\/{id}@ endpoint. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-delete.html#docs-delete-api-query-params docs-delete>.
--
-- This is a hybrid of 'GetDocumentOptions' (for the read-side
-- @version@\/@version_type@\/@routing@ parameters, which use the
-- simple 'Word64' + 'VersionType' form rather than the write-side
-- 'VersionControl' ADT — delete has no \"force\" or \"external_gte\"
-- semantics) and 'IndexDocumentSettings' (for the write-side
-- @refresh@, @wait_for_active_shards@, @if_seq_no@\/@if_primary_term@
-- parameters, which share their types with the Index API).
--
-- @timeout@ has no dedicated newtype in this library yet and is
-- passed through as 'Text' (e.g. @"5s"@), matching
-- 'ByQueryOptions'\'s 'bqoTimeout'.
data DeleteDocumentOptions = DeleteDocumentOptions
  { -- | @wait_for_active_shards@ — number of active shard copies
    -- required before the delete returns. Uses the shared
    -- 'ActiveShardCount' type so @"all"@ and numeric counts are both
    -- representable. Same semantics as
    -- 'IndexDocumentSettings'\'s 'idsWaitForActiveShards'.
    ddoWaitForActiveShards :: Maybe ActiveShardCount,
    -- | @refresh@ — controls shard refresh behaviour after the delete.
    -- Uses 'RefreshPolicy' (=@false@/=@true@/=@wait_for@) like
    -- 'IndexDocumentSettings'\'s 'idsRefresh', not the bare 'Bool'
    -- used by 'GetDocumentOptions' (which is pre-GET, not post-write).
    ddoRefresh :: Maybe RefreshPolicy,
    -- | @routing@ — target shard routing value. Must match the value
    -- used at index time for routed documents.
    ddoRouting :: Maybe Text,
    -- | @timeout@ — per-request wall-clock timeout, e.g. @"5s"@.
    ddoTimeout :: Maybe Text,
    -- | @version@ — perform the delete only if the document's current
    -- version matches. Typically combined with
    -- 'ddoVersionType' = external.
    ddoVersion :: Maybe Word64,
    -- | @version_type@ — how to interpret 'ddoVersion'. See the
    -- 'VersionType' renderer for the accepted values.
    ddoVersionType :: Maybe VersionType,
    -- | @if_seq_no@ — perform the delete only if the document's
    -- current sequence number matches. Should be set together with
    -- 'ddoIfPrimaryTerm' for optimistic concurrency control. If only
    -- one of the two is set, the partial pair is sent verbatim and
    -- Elasticsearch responds with HTTP 400 — by design, so caller
    -- mistakes are not silently swallowed (same behaviour as
    -- 'IndexDocumentSettings'\'s 'idsIfSeqNo').
    ddoIfSeqNo :: Maybe Word64,
    -- | @if_primary_term@ — companion to 'ddoIfSeqNo'. See its
    -- documentation for the half-set behaviour.
    ddoIfPrimaryTerm :: Maybe Word64
  }
  deriving stock (Eq, Show)

-- | 'DeleteDocumentOptions' with every field @Nothing@. Emits an
-- empty query string, preserving the wire behaviour of the legacy
-- parameterless
-- 'Database.Bloodhound.Common.Requests.deleteDocument'.
defaultDeleteDocumentOptions :: DeleteDocumentOptions
defaultDeleteDocumentOptions =
  DeleteDocumentOptions
    { ddoWaitForActiveShards = Nothing,
      ddoRefresh = Nothing,
      ddoRouting = Nothing,
      ddoTimeout = Nothing,
      ddoVersion = Nothing,
      ddoVersionType = Nothing,
      ddoIfSeqNo = Nothing,
      ddoIfPrimaryTerm = Nothing
    }

-- | Render a 'DeleteDocumentOptions' record as a @key=value@ list for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'.
-- @Nothing@ fields are omitted; the order of the list is stable but
-- unspecified. The @if_seq_no@\/@if_primary_term@ pair is emitted
-- independently — only the fields that are set appear in the query
-- string (so a half-set pair is passed through to Elasticsearch's
-- HTTP 400 rather than being silently dropped).
deleteDocumentOptionsParams :: DeleteDocumentOptions -> [(Text, Maybe Text)]
deleteDocumentOptionsParams DeleteDocumentOptions {..} =
  catMaybes
    [ ("wait_for_active_shards",) . Just . renderActiveShardCount <$> ddoWaitForActiveShards,
      ("refresh",) . Just . renderRefreshPolicy <$> ddoRefresh,
      ("routing",) . Just <$> ddoRouting,
      ("timeout",) . Just <$> ddoTimeout,
      ("version",) . Just . showText <$> ddoVersion,
      ("version_type",) . Just . renderVersionType <$> ddoVersionType,
      ("if_seq_no",) . Just . showText <$> ddoIfSeqNo,
      ("if_primary_term",) . Just . showText <$> ddoIfPrimaryTerm
    ]

-- | URI parameters of the @HEAD \/{index}\/_doc\/{id}@ existence
-- check. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-get.html#docs-get-api-query-params docs-get-api-query-params>.
--
-- This is the HEAD counterpart of 'GetDocumentOptions' restricted to
-- the parameters that influence shard selection / freshness / OCC on
-- a request that carries no body: the @_source@\/@_source_includes@\/
-- @_source_excludes@ toggles are meaningless (a HEAD returns no body),
-- but @stored_fields@ is still a documented parameter and is kept
-- here for API-surface completeness. @refresh@ uses the read-side
-- 'Bool' form (pre-check, like 'GetDocumentOptions'\'s 'gdoRefresh')
-- rather than the write-side 'RefreshPolicy'.
data DocumentExistsOptions = DocumentExistsOptions
  { -- | @stored_fields@ — documented for the HEAD API though it has
    -- no body to populate; kept for completeness. Comma-separated list
    -- of stored fields.
    deoStoredFields :: Maybe Text,
    -- | @preference@ — shard/route preference, e.g. @"_local"@.
    deoPreference :: Maybe Text,
    -- | @realtime@ — when @Just False@, perform the existence check
    -- against the index rather than the translog (realtime). Defaults
    -- to @true@.
    deoRealtime :: Maybe Bool,
    -- | @refresh@ — when @Just True@, refresh the relevant shard
    -- before the check so the HEAD sees the effect of the most recent
    -- indexed document.
    deoRefresh :: Maybe Bool,
    -- | @routing@ — target shard routing value. Must match the value
    -- used at index time for routed documents.
    deoRouting :: Maybe Text,
    -- | @version@ — report existence only if the document's current
    -- version matches. Typically combined with
    -- 'deoVersionType' = external.
    deoVersion :: Maybe Word64,
    -- | @version_type@ — how to interpret 'deoVersion'. See the
    -- 'VersionType' renderer for the accepted values.
    deoVersionType :: Maybe VersionType
  }
  deriving stock (Eq, Show)

-- | 'DocumentExistsOptions' with every field @Nothing@. Emits an
-- empty query string, preserving the wire behaviour of the legacy
-- parameterless
-- 'Database.Bloodhound.Common.Requests.documentExists'.
defaultDocumentExistsOptions :: DocumentExistsOptions
defaultDocumentExistsOptions =
  DocumentExistsOptions
    { deoStoredFields = Nothing,
      deoPreference = Nothing,
      deoRealtime = Nothing,
      deoRefresh = Nothing,
      deoRouting = Nothing,
      deoVersion = Nothing,
      deoVersionType = Nothing
    }

-- | Render a 'DocumentExistsOptions' record as a @key=value@ list for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'.
-- @Nothing@ fields are omitted; the order of the list is stable but
-- unspecified.
documentExistsOptionsParams :: DocumentExistsOptions -> [(Text, Maybe Text)]
documentExistsOptionsParams DocumentExistsOptions {..} =
  catMaybes
    [ ("stored_fields",) . Just <$> deoStoredFields,
      ("preference",) . Just <$> deoPreference,
      ("realtime",) . Just . boolText <$> deoRealtime,
      ("refresh",) . Just . boolText <$> deoRefresh,
      ("routing",) . Just <$> deoRouting,
      ("version",) . Just . showText <$> deoVersion,
      ("version_type",) . Just . renderVersionType <$> deoVersionType
    ]

-- | URI parameters of the @HEAD \/{index}\/_doc\/{id}\/_source@
-- existence check. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-get.html#get-source-api docs-get-source-api>.
--
-- This is the HEAD counterpart of 'GetDocumentSourceOptions': a
-- strict subset of 'DocumentExistsOptions' that drops @stored_fields@
-- (the source API does not honour it). The @_source@ toggle is
-- meaningless for a source-only endpoint and is also absent.
data DocumentSourceExistsOptions = DocumentSourceExistsOptions
  { -- | @preference@ — shard/route preference, e.g. @"_local"@.
    dseoPreference :: Maybe Text,
    -- | @realtime@ — when @Just False@, perform the existence check
    -- against the index rather than the translog (realtime). Defaults
    -- to @true@.
    dseoRealtime :: Maybe Bool,
    -- | @refresh@ — when @Just True@, refresh the relevant shard
    -- before the check so the HEAD sees the effect of the most recent
    -- indexed document.
    dseoRefresh :: Maybe Bool,
    -- | @routing@ — target shard routing value. Must match the value
    -- used at index time for routed documents.
    dseoRouting :: Maybe Text,
    -- | @version@ — report existence only if the document's current
    -- version matches. Typically combined with
    -- 'dseoVersionType' = external.
    dseoVersion :: Maybe Word64,
    -- | @version_type@ — how to interpret 'dseoVersion'. See the
    -- 'VersionType' renderer for the accepted values.
    dseoVersionType :: Maybe VersionType
  }
  deriving stock (Eq, Show)

-- | 'DocumentSourceExistsOptions' with every field @Nothing@. Emits
-- an empty query string, preserving the wire behaviour of the legacy
-- parameterless
-- 'Database.Bloodhound.Common.Requests.documentSourceExists'.
defaultDocumentSourceExistsOptions :: DocumentSourceExistsOptions
defaultDocumentSourceExistsOptions =
  DocumentSourceExistsOptions
    { dseoPreference = Nothing,
      dseoRealtime = Nothing,
      dseoRefresh = Nothing,
      dseoRouting = Nothing,
      dseoVersion = Nothing,
      dseoVersionType = Nothing
    }

-- | Render a 'DocumentSourceExistsOptions' record as a @key=value@
-- list for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'.
-- @Nothing@ fields are omitted; the order of the list is stable but
-- unspecified.
documentSourceExistsParams :: DocumentSourceExistsOptions -> [(Text, Maybe Text)]
documentSourceExistsParams DocumentSourceExistsOptions {..} =
  catMaybes
    [ ("preference",) . Just <$> dseoPreference,
      ("realtime",) . Just . boolText <$> dseoRealtime,
      ("refresh",) . Just . boolText <$> dseoRefresh,
      ("routing",) . Just <$> dseoRouting,
      ("version",) . Just . showText <$> dseoVersion,
      ("version_type",) . Just . renderVersionType <$> dseoVersionType
    ]

-- | How the @update_by_query@ \/ @delete_by_query@ @conflicts@ URI
-- parameter should behave when a version conflict occurs. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-update-by-query.html#docs-update-by-query-api-query-params>.
data ConflictsPolicy
  = -- | @conflicts=proceed@ — continue processing the remaining
    -- documents when a version conflict is encountered.
    ConflictsProceed
  | -- | @conflicts=abort@ — abort the request on the first conflict.
    -- This is the server-side default.
    ConflictsAbort
  deriving stock (Eq, Show)

renderConflictsPolicy :: ConflictsPolicy -> Text
renderConflictsPolicy = \case
  ConflictsProceed -> "proceed"
  ConflictsAbort -> "abort"

-- | The @slices@ parameter — the number of sub-tasks to parallelise the
-- by-query work across. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-update-by-query.html#docs-update-by-query-api-slices>.
data Slices
  = -- | @slices=auto@ — let the server pick (typically one per shard).
    -- Recommended in the docs.
    SlicesAuto
  | -- | @slices=<n>@ — explicit slice count.
    SlicesCount Natural
  deriving stock (Eq, Show)

renderSlices :: Slices -> Text
renderSlices = \case
  SlicesAuto -> "auto"
  SlicesCount n -> showText n

-- | Shared URI parameters of @POST \/{index}\/_update_by_query@ and
-- @POST \/{index}\/_delete_by_query@. The two endpoints accept the same
-- parameter set (see the ES docs); a single record therefore covers
-- both. The body is not affected — only the URI.
data ByQueryOptions = ByQueryOptions
  { -- | @conflicts@ — what to do on version conflict.
    bqoConflicts :: Maybe ConflictsPolicy,
    -- | @wait_for_completion@ — when @Just False@ the request returns
    -- immediately with a task id and runs asynchronously. Defaults to
    -- @true@.
    bqoWaitForCompletion :: Maybe Bool,
    -- | @refresh@ — refresh all shards involved in the by-query after
    -- it completes.
    bqoRefresh :: Maybe RefreshPolicy,
    -- | @timeout@ — per-request wall-clock timeout, e.g. @"5s"@.
    bqoTimeout :: Maybe Text,
    -- | @scroll@ — how long to keep the search context alive when
    -- paging through the by-query, e.g. @"1m"@.
    bqoScroll :: Maybe Text,
    -- | @scroll_size@ — batch size for the internal scroll.
    bqoScrollSize :: Maybe Natural,
    -- | @slices@ — parallelism.
    bqoSlices :: Maybe Slices,
    -- | @routing@ — restrict the by-query to a shard-routing value.
    bqoRouting :: Maybe Text,
    -- | @max_docs@ — cap on the number of documents processed.
    bqoMaxDocs :: Maybe Natural,
    -- | @request_cache@ — override the index's @request_cache@ setting
    -- for this by-query.
    bqoRequestCache :: Maybe Bool,
    -- | @pipeline@ — ingest pipeline to apply to each updated document
    -- (update_by_query only; delete_by_query silently ignores it).
    bqoPipeline :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'ByQueryOptions' with every field @Nothing@. Emits an empty query
-- string, preserving the wire behaviour of the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.updateByQuery' and
-- 'deleteByQuery'.
defaultByQueryOptions :: ByQueryOptions
defaultByQueryOptions =
  ByQueryOptions
    { bqoConflicts = Nothing,
      bqoWaitForCompletion = Nothing,
      bqoRefresh = Nothing,
      bqoTimeout = Nothing,
      bqoScroll = Nothing,
      bqoScrollSize = Nothing,
      bqoSlices = Nothing,
      bqoRouting = Nothing,
      bqoMaxDocs = Nothing,
      bqoRequestCache = Nothing,
      bqoPipeline = Nothing
    }

-- | Render a 'ByQueryOptions' record as a @key=value@ list for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'. @Nothing@
-- fields are omitted.
byQueryOptionsParams :: ByQueryOptions -> [(Text, Maybe Text)]
byQueryOptionsParams ByQueryOptions {..} =
  catMaybes
    [ ("conflicts",) . Just . renderConflictsPolicy <$> bqoConflicts,
      ("wait_for_completion",) . Just . boolText <$> bqoWaitForCompletion,
      ("refresh",) . Just . renderRefreshPolicy <$> bqoRefresh,
      ("timeout",) . Just <$> bqoTimeout,
      ("scroll",) . Just <$> bqoScroll,
      ("scroll_size",) . Just . showText <$> bqoScrollSize,
      ("slices",) . Just . renderSlices <$> bqoSlices,
      ("routing",) . Just <$> bqoRouting,
      ("max_docs",) . Just . showText <$> bqoMaxDocs,
      ("request_cache",) . Just . boolText <$> bqoRequestCache,
      ("pipeline",) . Just <$> bqoPipeline
    ]

-- | Body of @POST \/{index}\/_update\/{id}@. The Elasticsearch Update
-- API takes either a partial document (the @doc@ form) or a script
-- (the @script@ form); the two cannot be mixed in the same request.
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-update.html docs-update>.
--
-- The legacy 'Database.Bloodhound.Common.Requests.updateDocument'
-- function constructs the 'UpdateDoc' form from its @patch@ argument;
-- use 'Database.Bloodhound.Common.Requests.updateDocumentWith' (added
-- alongside this type) to send the 'UpdateScript' form.
data UpdateBody
  = -- | Partial-document update: sends @{"doc": <doc>}@, plus
    -- @{"doc_as_upsert": true}@ when 'ubDocAsUpsert' is set so the
    -- document is created if it does not yet exist.
    UpdateDoc
      { ubDoc :: Value,
        ubDocAsUpsert :: Maybe Bool
      }
  | -- | Script-driven update: sends
    -- @{"script": <script-inner>, "upsert": <doc>?, "scripted_upsert": <bool>?}@.
    -- 'ubUpsert' is the document inserted if the referenced document
    -- does not exist; 'ubScriptedUpsert' = @Just True@ flips that to
    -- \"always run the script for the upsert too\". The script value
    -- is rendered via 'scriptInnerValue' (no @\"script\"@ wrapper)
    -- because it is already placed under the top-level @\"script\"@ key.
    UpdateScript
      { ubScript :: Script,
        ubUpsert :: Maybe Value,
        ubScriptedUpsert :: Maybe Bool
      }
  deriving stock (Eq, Show)

-- | Smart constructor for the @{"doc": …}@ body with no upsert behaviour.
mkUpdateDoc :: Value -> UpdateBody
mkUpdateDoc doc = UpdateDoc {ubDoc = doc, ubDocAsUpsert = Nothing}

-- | Smart constructor for a script-only update (no upsert document,
-- no scripted_upsert).
mkUpdateScript :: Script -> UpdateBody
mkUpdateScript script =
  UpdateScript
    { ubScript = script,
      ubUpsert = Nothing,
      ubScriptedUpsert = Nothing
    }

-- Note: per-constructor field lenses are deliberately omitted. 'UpdateBody'
-- is a discriminated union, so a total 'Lens'' over e.g. 'ubDoc' would
-- either lie (returning a bogus value on 'UpdateScript') or silently
-- drop the script branch on update. Use the constructors / smart
-- constructors ('mkUpdateDoc', 'mkUpdateScript') to build values, and
-- pattern-match to inspect them.

instance ToJSON UpdateBody where
  toJSON (UpdateDoc doc mAsUpsert) =
    omitNulls
      [ "doc" .= doc,
        "doc_as_upsert" .= mAsUpsert
      ]
  toJSON (UpdateScript script mUpsert mScriptedUpsert) =
    omitNulls
      [ "script" .= scriptInnerValue script,
        "upsert" .= mUpsert,
        "scripted_upsert" .= mScriptedUpsert
      ]

-- Lenses for GetDocumentOptions

gdoSourceLens :: Lens' GetDocumentOptions (Maybe Bool)
gdoSourceLens = lens gdoSource (\x y -> x {gdoSource = y})

gdoSourceIncludesLens :: Lens' GetDocumentOptions (Maybe Text)
gdoSourceIncludesLens = lens gdoSourceIncludes (\x y -> x {gdoSourceIncludes = y})

gdoSourceExcludesLens :: Lens' GetDocumentOptions (Maybe Text)
gdoSourceExcludesLens = lens gdoSourceExcludes (\x y -> x {gdoSourceExcludes = y})

gdoStoredFieldsLens :: Lens' GetDocumentOptions (Maybe Text)
gdoStoredFieldsLens = lens gdoStoredFields (\x y -> x {gdoStoredFields = y})

gdoPreferenceLens :: Lens' GetDocumentOptions (Maybe Text)
gdoPreferenceLens = lens gdoPreference (\x y -> x {gdoPreference = y})

gdoRealtimeLens :: Lens' GetDocumentOptions (Maybe Bool)
gdoRealtimeLens = lens gdoRealtime (\x y -> x {gdoRealtime = y})

gdoRefreshLens :: Lens' GetDocumentOptions (Maybe Bool)
gdoRefreshLens = lens gdoRefresh (\x y -> x {gdoRefresh = y})

gdoRoutingLens :: Lens' GetDocumentOptions (Maybe Text)
gdoRoutingLens = lens gdoRouting (\x y -> x {gdoRouting = y})

gdoVersionLens :: Lens' GetDocumentOptions (Maybe Word64)
gdoVersionLens = lens gdoVersion (\x y -> x {gdoVersion = y})

gdoVersionTypeLens :: Lens' GetDocumentOptions (Maybe VersionType)
gdoVersionTypeLens = lens gdoVersionType (\x y -> x {gdoVersionType = y})

-- Lenses for GetDocumentSourceOptions

gdsoSourceIncludesLens :: Lens' GetDocumentSourceOptions (Maybe Text)
gdsoSourceIncludesLens = lens gdsoSourceIncludes (\x y -> x {gdsoSourceIncludes = y})

gdsoSourceExcludesLens :: Lens' GetDocumentSourceOptions (Maybe Text)
gdsoSourceExcludesLens = lens gdsoSourceExcludes (\x y -> x {gdsoSourceExcludes = y})

gdsoPreferenceLens :: Lens' GetDocumentSourceOptions (Maybe Text)
gdsoPreferenceLens = lens gdsoPreference (\x y -> x {gdsoPreference = y})

gdsoRealtimeLens :: Lens' GetDocumentSourceOptions (Maybe Bool)
gdsoRealtimeLens = lens gdsoRealtime (\x y -> x {gdsoRealtime = y})

gdsoRefreshLens :: Lens' GetDocumentSourceOptions (Maybe Bool)
gdsoRefreshLens = lens gdsoRefresh (\x y -> x {gdsoRefresh = y})

gdsoRoutingLens :: Lens' GetDocumentSourceOptions (Maybe Text)
gdsoRoutingLens = lens gdsoRouting (\x y -> x {gdsoRouting = y})

gdsoVersionLens :: Lens' GetDocumentSourceOptions (Maybe Word64)
gdsoVersionLens = lens gdsoVersion (\x y -> x {gdsoVersion = y})

gdsoVersionTypeLens :: Lens' GetDocumentSourceOptions (Maybe VersionType)
gdsoVersionTypeLens = lens gdsoVersionType (\x y -> x {gdsoVersionType = y})

-- Lenses for DeleteDocumentOptions

ddoWaitForActiveShardsLens :: Lens' DeleteDocumentOptions (Maybe ActiveShardCount)
ddoWaitForActiveShardsLens =
  lens ddoWaitForActiveShards (\x y -> x {ddoWaitForActiveShards = y})

ddoRefreshLens :: Lens' DeleteDocumentOptions (Maybe RefreshPolicy)
ddoRefreshLens = lens ddoRefresh (\x y -> x {ddoRefresh = y})

ddoRoutingLens :: Lens' DeleteDocumentOptions (Maybe Text)
ddoRoutingLens = lens ddoRouting (\x y -> x {ddoRouting = y})

ddoTimeoutLens :: Lens' DeleteDocumentOptions (Maybe Text)
ddoTimeoutLens = lens ddoTimeout (\x y -> x {ddoTimeout = y})

ddoVersionLens :: Lens' DeleteDocumentOptions (Maybe Word64)
ddoVersionLens = lens ddoVersion (\x y -> x {ddoVersion = y})

ddoVersionTypeLens :: Lens' DeleteDocumentOptions (Maybe VersionType)
ddoVersionTypeLens = lens ddoVersionType (\x y -> x {ddoVersionType = y})

ddoIfSeqNoLens :: Lens' DeleteDocumentOptions (Maybe Word64)
ddoIfSeqNoLens = lens ddoIfSeqNo (\x y -> x {ddoIfSeqNo = y})

ddoIfPrimaryTermLens :: Lens' DeleteDocumentOptions (Maybe Word64)
ddoIfPrimaryTermLens = lens ddoIfPrimaryTerm (\x y -> x {ddoIfPrimaryTerm = y})

-- Lenses for DocumentExistsOptions

deoStoredFieldsLens :: Lens' DocumentExistsOptions (Maybe Text)
deoStoredFieldsLens = lens deoStoredFields (\x y -> x {deoStoredFields = y})

deoPreferenceLens :: Lens' DocumentExistsOptions (Maybe Text)
deoPreferenceLens = lens deoPreference (\x y -> x {deoPreference = y})

deoRealtimeLens :: Lens' DocumentExistsOptions (Maybe Bool)
deoRealtimeLens = lens deoRealtime (\x y -> x {deoRealtime = y})

deoRefreshLens :: Lens' DocumentExistsOptions (Maybe Bool)
deoRefreshLens = lens deoRefresh (\x y -> x {deoRefresh = y})

deoRoutingLens :: Lens' DocumentExistsOptions (Maybe Text)
deoRoutingLens = lens deoRouting (\x y -> x {deoRouting = y})

deoVersionLens :: Lens' DocumentExistsOptions (Maybe Word64)
deoVersionLens = lens deoVersion (\x y -> x {deoVersion = y})

deoVersionTypeLens :: Lens' DocumentExistsOptions (Maybe VersionType)
deoVersionTypeLens = lens deoVersionType (\x y -> x {deoVersionType = y})

-- Lenses for DocumentSourceExistsOptions

dseoPreferenceLens :: Lens' DocumentSourceExistsOptions (Maybe Text)
dseoPreferenceLens = lens dseoPreference (\x y -> x {dseoPreference = y})

dseoRealtimeLens :: Lens' DocumentSourceExistsOptions (Maybe Bool)
dseoRealtimeLens = lens dseoRealtime (\x y -> x {dseoRealtime = y})

dseoRefreshLens :: Lens' DocumentSourceExistsOptions (Maybe Bool)
dseoRefreshLens = lens dseoRefresh (\x y -> x {dseoRefresh = y})

dseoRoutingLens :: Lens' DocumentSourceExistsOptions (Maybe Text)
dseoRoutingLens = lens dseoRouting (\x y -> x {dseoRouting = y})

dseoVersionLens :: Lens' DocumentSourceExistsOptions (Maybe Word64)
dseoVersionLens = lens dseoVersion (\x y -> x {dseoVersion = y})

dseoVersionTypeLens :: Lens' DocumentSourceExistsOptions (Maybe VersionType)
dseoVersionTypeLens = lens dseoVersionType (\x y -> x {dseoVersionType = y})

-- Lenses for ByQueryOptions

bqoConflictsLens :: Lens' ByQueryOptions (Maybe ConflictsPolicy)
bqoConflictsLens = lens bqoConflicts (\x y -> x {bqoConflicts = y})

bqoWaitForCompletionLens :: Lens' ByQueryOptions (Maybe Bool)
bqoWaitForCompletionLens = lens bqoWaitForCompletion (\x y -> x {bqoWaitForCompletion = y})

bqoRefreshLens :: Lens' ByQueryOptions (Maybe RefreshPolicy)
bqoRefreshLens = lens bqoRefresh (\x y -> x {bqoRefresh = y})

bqoTimeoutLens :: Lens' ByQueryOptions (Maybe Text)
bqoTimeoutLens = lens bqoTimeout (\x y -> x {bqoTimeout = y})

bqoScrollLens :: Lens' ByQueryOptions (Maybe Text)
bqoScrollLens = lens bqoScroll (\x y -> x {bqoScroll = y})

bqoScrollSizeLens :: Lens' ByQueryOptions (Maybe Natural)
bqoScrollSizeLens = lens bqoScrollSize (\x y -> x {bqoScrollSize = y})

bqoSlicesLens :: Lens' ByQueryOptions (Maybe Slices)
bqoSlicesLens = lens bqoSlices (\x y -> x {bqoSlices = y})

bqoRoutingLens :: Lens' ByQueryOptions (Maybe Text)
bqoRoutingLens = lens bqoRouting (\x y -> x {bqoRouting = y})

bqoMaxDocsLens :: Lens' ByQueryOptions (Maybe Natural)
bqoMaxDocsLens = lens bqoMaxDocs (\x y -> x {bqoMaxDocs = y})

bqoRequestCacheLens :: Lens' ByQueryOptions (Maybe Bool)
bqoRequestCacheLens = lens bqoRequestCache (\x y -> x {bqoRequestCache = y})

bqoPipelineLens :: Lens' ByQueryOptions (Maybe Text)
bqoPipelineLens = lens bqoPipeline (\x y -> x {bqoPipeline = y})

boolText :: Bool -> Text
boolText True = "true"
boolText False = "false"
