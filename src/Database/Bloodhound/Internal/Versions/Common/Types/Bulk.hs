{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Bulk
  ( -- * Per-operation metadata
    UpsertActionMetadata (..),
    buildUpsertActionMetadata,
    UpsertPayload (..),

    -- * Bulk operation
    BulkOperation (..),

    -- * Bulk endpoint URI parameters
    BulkSettings (..),
    defaultBulkSettings,
    bulkSettingsParams,

    -- * Response
    BulkResponse (..),
    BulkActionItem (..),
    BulkItem (..),
    BulkAction (..),
    BulkError (..),

    -- * Optics
    bulkTookLens,
    bulkErrorsLens,
    bulkActionItemsLens,
    baiActionLens,
    baiItemLens,
    biIndexLens,
    biIdLens,
    biStatusLens,
    biErrorLens,
    biSeqNoLens,
    biPrimaryTermLens,
    biVersionLens,
    biShardsLens,
    biResultLens,
    beTypeLens,
    beReasonLens,
    bsRefreshLens,
    bsTimeoutLens,
    bsWaitForActiveShardsLens,
    bsRoutingLens,
    bsSourceLens,
    bsSourceIncludesLens,
    bsSourceExcludesLens,
    bsPipelineLens,
    bsRequireAliasLens,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as A
import qualified Data.Aeson.Types as A
import Data.Word (Word64)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Indices
  ( ActiveShardCount,
    renderActiveShardCount,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( DocId,
    IndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes (ShardResult)
import Database.Bloodhound.Internal.Versions.Common.Types.Query
import Database.Bloodhound.Internal.Versions.Common.Types.Refresh
  ( RefreshPolicy,
    renderRefreshPolicy,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.VersionType
  ( VersionType,
    renderVersionType,
  )

-- | Metadata fields that may appear in the action-and-meta-data line of
-- a bulk NDJSON stream. These are the @routing@, @version@,
-- @version_type@, @if_seq_no@, @if_primary_term@, @require_alias@,
-- @retry_on_conflict@ entries documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-bulk.html docs-bulk>.
--
-- Note that the bulk action-line field names /do not/ carry the leading
-- underscore — only the core identity fields (@_index@, @_id@, @_source@)
-- do. This differs from the Index API URI parameters, which omit the
-- underscore by URI convention but are often documented with one.
--
-- The list is a set of overrides — pass @[]@ if you don't need any.
-- Where a server expects two fields together (e.g. @if_seq_no@ and
-- @if_primary_term@ for optimistic concurrency), the partial pair is
-- emitted verbatim and the server returns HTTP 400 on the offending
-- sub-request rather than silently dropping the check.
data UpsertActionMetadata
  = -- | @routing@ — explicit shard routing value.
    UA_Routing Text
  | -- | @version@ — caller-supplied version (paired with
    -- 'UA_VersionType' for external versioning).
    UA_Version Int
  | -- | @version_type@ — internal \/ external \/ external_gt \/
    -- external_gte.
    UA_VersionType VersionType
  | -- | @if_seq_no@ — optimistic-concurrency sequence number.
    UA_IfSeqNo Word64
  | -- | @if_primary_term@ — optimistic-concurrency primary term.
    UA_IfPrimaryTerm Word64
  | -- | @require_alias@ — @True@ requires the @_index@ target to be an
    -- alias (used by data-stream write targets).
    UA_RequireAlias Bool
  | -- | @retry_on_conflict@ — number of times to retry an @update@ or
    -- @upsert@ op on a version conflict before giving up.
    UA_RetryOnConflict Int
  deriving stock (Eq, Show)

-- | Render one piece of metadata as an aeson 'Pair' suitable for the
-- action-and-meta-data JSON line.
buildUpsertActionMetadata :: UpsertActionMetadata -> A.Pair
buildUpsertActionMetadata = \case
  UA_Routing r -> "routing" .= r
  UA_Version n -> "version" .= n
  UA_VersionType t -> "version_type" .= renderVersionType t
  UA_IfSeqNo n -> "if_seq_no" .= n
  UA_IfPrimaryTerm n -> "if_primary_term" .= n
  UA_RequireAlias b -> "require_alias" .= b
  UA_RetryOnConflict n -> "retry_on_conflict" .= n

data UpsertPayload
  = UpsertDoc Value
  | UpsertScript Bool Script Value
  deriving stock (Eq, Show)

-- | 'BulkOperation' is a sum type for expressing the four kinds of bulk
--   operation index, create, delete, and update. 'BulkIndex' behaves like an
--   "upsert", 'BulkCreate' will fail if a document already exists at the DocId.
--   Consult the <http://www.elastic.co/guide/en/elasticsearch/reference/current/docs-bulk.html#docs-bulk Bulk API documentation>
--   for further explanation.
--
--   Every constructor takes a final @[UpsertActionMetadata]@ argument
--   that becomes part of the action-and-meta-data line of the NDJSON
--   stream (the @_routing@, @_version@, @_if_seq_no@ ... fields). Pass
--   @[]@ when no per-op metadata is needed.
--
--   Warning: Bulk operations suffixed with @Auto@ rely on Elasticsearch to
--   generate the id. Often, people use auto-generated identifiers when
--   Elasticsearch is the only place that their data is stored. Do not let
--   Elasticsearch be the only place your data is stored. It does not guarantee
--   durability, and it may silently discard data.
--   This <https://github.com/elastic/elasticsearch/issues/10708 issue> is
--   discussed further on github.
data BulkOperation
  = -- | Create the document, replacing it if it already exists.
    BulkIndex IndexName DocId Value [UpsertActionMetadata]
  | -- | Create a document with an autogenerated id.
    BulkIndexAuto IndexName Value [UpsertActionMetadata]
  | -- | Create a document with an autogenerated id. Use fast JSON encoding.
    BulkIndexEncodingAuto IndexName Encoding [UpsertActionMetadata]
  | -- | Create a document, failing if it already exists.
    BulkCreate IndexName DocId Value [UpsertActionMetadata]
  | -- | Create a document, failing if it already exists. Use fast JSON encoding.
    BulkCreateEncoding IndexName DocId Encoding [UpsertActionMetadata]
  | -- | Delete the document.
    BulkDelete IndexName DocId [UpsertActionMetadata]
  | -- | Update the document, merging the new value with the existing one.
    BulkUpdate IndexName DocId Value [UpsertActionMetadata]
  | -- | Update the document if it already exists, otherwise insert it.
    BulkUpsert IndexName DocId UpsertPayload [UpsertActionMetadata]
  deriving stock (Eq, Show)

-- | URI-level parameters for the @POST /_bulk@ endpoint, documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-bulk.html docs-bulk>.
--
-- All fields are 'Maybe'; 'defaultBulkSettings' leaves every field
-- @Nothing@ so that 'Database.Bloodhound.Common.Requests.bulk'
-- (which uses the default) is byte-for-byte identical to the
-- pre-existing parameterless wire shape.
--
-- The @_source*@ family mirrors the Index API's source filtering: pass
-- 'bsSource' = @Just False@ to disable source retrieval entirely, or
-- 'bsSourceIncludes' \/ 'bsSourceExcludes' with a comma-separated list
-- of field patterns (e.g. @"metadata.*,name"@) to include / exclude.
data BulkSettings = BulkSettings
  { -- | @refresh@ — refresh policy after the bulk completes.
    bsRefresh :: Maybe RefreshPolicy,
    -- | @timeout@ — per-operation request timeout, e.g. @"5s"@ or @"1m"@.
    bsTimeout :: Maybe Text,
    -- | @wait_for_active_shards@ — shard copies required before each
    -- operation returns. Uses the shared 'ActiveShardCount' so @"all"@
    -- and numeric counts are both representable.
    bsWaitForActiveShards :: Maybe ActiveShardCount,
    -- | @routing@ — default shard routing for every operation that
    -- doesn't carry its own @_routing@ metadata.
    bsRouting :: Maybe Text,
    -- | @_source@ — enable \/ disable source retrieval for the bulk
    -- response. Defaults to server-default (true).
    bsSource :: Maybe Bool,
    -- | @_source_includes@ — comma-separated field globs to include.
    bsSourceIncludes :: Maybe Text,
    -- | @_source_excludes@ — comma-separated field globs to exclude.
    bsSourceExcludes :: Maybe Text,
    -- | @pipeline@ — ingest pipeline id applied to every index / update
    -- operation that doesn't override it.
    bsPipeline :: Maybe Text,
    -- | @require_alias@ — when @Just True@, every @_index@ target must
    -- be an alias. Required for data-stream writes. @Nothing@ and
    -- @Just False@ are equivalent on the wire and allow both concrete
    -- indexes and aliases.
    bsRequireAlias :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'BulkSettings' with every field set to 'Nothing'. Produces an empty
-- query-string, preserving the wire behaviour of the legacy
-- parameterless 'Database.Bloodhound.Common.Requests.bulk'.
defaultBulkSettings :: BulkSettings
defaultBulkSettings =
  BulkSettings
    { bsRefresh = Nothing,
      bsTimeout = Nothing,
      bsWaitForActiveShards = Nothing,
      bsRouting = Nothing,
      bsSource = Nothing,
      bsSourceIncludes = Nothing,
      bsSourceExcludes = Nothing,
      bsPipeline = Nothing,
      bsRequireAlias = Nothing
    }

-- | Render a 'BulkSettings' record as a @key=value@ list suitable for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'.
-- 'Nothing' fields are omitted; the order of the list is stable but
-- unspecified — callers should treat it as a set.
bulkSettingsParams :: BulkSettings -> [(Text, Maybe Text)]
bulkSettingsParams BulkSettings {..} =
  catMaybes
    [ ("refresh",) . Just . renderRefreshPolicy <$> bsRefresh,
      ("timeout",) . Just <$> bsTimeout,
      ("wait_for_active_shards",) . Just . renderActiveShardCount <$> bsWaitForActiveShards,
      ("routing",) . Just <$> bsRouting,
      ("_source",) . Just . boolText <$> bsSource,
      ("_source_includes",) . Just <$> bsSourceIncludes,
      ("_source_excludes",) . Just <$> bsSourceExcludes,
      ("pipeline",) . Just <$> bsPipeline,
      ("require_alias",) . Just . boolText <$> bsRequireAlias
    ]
  where
    boolText :: Bool -> Text
    boolText True = "true"
    boolText False = "false"

bsRefreshLens :: Lens' BulkSettings (Maybe RefreshPolicy)
bsRefreshLens = lens bsRefresh (\x y -> x {bsRefresh = y})

bsTimeoutLens :: Lens' BulkSettings (Maybe Text)
bsTimeoutLens = lens bsTimeout (\x y -> x {bsTimeout = y})

bsWaitForActiveShardsLens :: Lens' BulkSettings (Maybe ActiveShardCount)
bsWaitForActiveShardsLens =
  lens bsWaitForActiveShards (\x y -> x {bsWaitForActiveShards = y})

bsRoutingLens :: Lens' BulkSettings (Maybe Text)
bsRoutingLens = lens bsRouting (\x y -> x {bsRouting = y})

bsSourceLens :: Lens' BulkSettings (Maybe Bool)
bsSourceLens = lens bsSource (\x y -> x {bsSource = y})

bsSourceIncludesLens :: Lens' BulkSettings (Maybe Text)
bsSourceIncludesLens = lens bsSourceIncludes (\x y -> x {bsSourceIncludes = y})

bsSourceExcludesLens :: Lens' BulkSettings (Maybe Text)
bsSourceExcludesLens = lens bsSourceExcludes (\x y -> x {bsSourceExcludes = y})

bsPipelineLens :: Lens' BulkSettings (Maybe Text)
bsPipelineLens = lens bsPipeline (\x y -> x {bsPipeline = y})

bsRequireAliasLens :: Lens' BulkSettings (Maybe Bool)
bsRequireAliasLens = lens bsRequireAlias (\x y -> x {bsRequireAlias = y})

data BulkResponse = BulkResponse
  { bulkTook :: Int,
    bulkErrors :: Bool,
    bulkActionItems :: [BulkActionItem]
  }
  deriving stock (Eq, Show)

bulkTookLens :: Lens' BulkResponse Int
bulkTookLens = lens bulkTook (\x y -> x {bulkTook = y})

bulkErrorsLens :: Lens' BulkResponse Bool
bulkErrorsLens = lens bulkErrors (\x y -> x {bulkErrors = y})

bulkActionItemsLens :: Lens' BulkResponse [BulkActionItem]
bulkActionItemsLens = lens bulkActionItems (\x y -> x {bulkActionItems = y})

data BulkActionItem = BulkActionItem
  { baiAction :: BulkAction,
    baiItem :: BulkItem
  }
  deriving stock (Eq, Show)

baiActionLens :: Lens' BulkActionItem BulkAction
baiActionLens = lens baiAction (\x y -> x {baiAction = y})

baiItemLens :: Lens' BulkActionItem BulkItem
baiItemLens = lens baiItem (\x y -> x {baiItem = y})

data BulkItem = BulkItem
  { biIndex :: Text,
    biId :: Maybe Text,
    biStatus :: Maybe Int,
    biError :: Maybe BulkError,
    -- | The following fields are only present on successful writes.
    -- Backends omit them on per-item errors, and some backends also
    -- omit @_shards@ / @_seq_no@ / @_primary_term@ on @delete@ results.
    biSeqNo :: Maybe Int,
    biPrimaryTerm :: Maybe Int,
    biVersion :: Maybe Int,
    biShards :: Maybe ShardResult,
    biResult :: Maybe Text
  }
  deriving stock (Eq, Show)

biIndexLens :: Lens' BulkItem Text
biIndexLens = lens biIndex (\x y -> x {biIndex = y})

biIdLens :: Lens' BulkItem (Maybe Text)
biIdLens = lens biId (\x y -> x {biId = y})

biStatusLens :: Lens' BulkItem (Maybe Int)
biStatusLens = lens biStatus (\x y -> x {biStatus = y})

biErrorLens :: Lens' BulkItem (Maybe BulkError)
biErrorLens = lens biError (\x y -> x {biError = y})

biSeqNoLens :: Lens' BulkItem (Maybe Int)
biSeqNoLens = lens biSeqNo (\x y -> x {biSeqNo = y})

biPrimaryTermLens :: Lens' BulkItem (Maybe Int)
biPrimaryTermLens = lens biPrimaryTerm (\x y -> x {biPrimaryTerm = y})

biVersionLens :: Lens' BulkItem (Maybe Int)
biVersionLens = lens biVersion (\x y -> x {biVersion = y})

biShardsLens :: Lens' BulkItem (Maybe ShardResult)
biShardsLens = lens biShards (\x y -> x {biShards = y})

biResultLens :: Lens' BulkItem (Maybe Text)
biResultLens = lens biResult (\x y -> x {biResult = y})

data BulkAction = Index | Create | Delete | Update
  deriving stock (Eq, Show)

data BulkError = BulkError
  { beType :: Text,
    beReason :: Text
  }
  deriving stock (Eq, Show)

beTypeLens :: Lens' BulkError Text
beTypeLens = lens beType (\x y -> x {beType = y})

beReasonLens :: Lens' BulkError Text
beReasonLens = lens beReason (\x y -> x {beReason = y})

instance FromJSON BulkResponse where
  parseJSON = withObject "BulkResponse" $ \o ->
    BulkResponse <$> o .: "took" <*> o .: "errors" <*> o .: "items"

instance FromJSON BulkActionItem where
  parseJSON j =
    parseItem Index j
      <|> parseItem Create j
      <|> parseItem Delete j
      <|> parseItem Update j
    where
      -- \| The object has a single key: value pair, where the key encodes
      -- the action.
      parseItem :: BulkAction -> A.Value -> A.Parser BulkActionItem
      parseItem action = withObject "BulkActionItem" $ \o -> do
        v <- o .: A.fromText actionText
        pure $! BulkActionItem {baiAction = action, baiItem = v}
        where
          actionText :: Text
          actionText = case action of
            Index -> "index"
            Create -> "create"
            Delete -> "delete"
            Update -> "update"

instance FromJSON BulkItem where
  parseJSON = withObject "BulkItem" $ \o ->
    BulkItem
      <$> o
        .: "_index"
      <*> o
        .:? "_id"
      <*> o
        .:? "status" -- allegedly present but ES example shows a case where it is missing.. so..
      <*> o
        .:? "error"
      <*> o
        .:? "_seq_no"
      <*> o
        .:? "_primary_term"
      <*> o
        .:? "_version"
      <*> o
        .:? "_shards"
      <*> o
        .:? "result"

instance FromJSON BulkError where
  parseJSON = withObject "BulkError" $
    \o -> BulkError <$> o .: "type" <*> o .: "reason"
