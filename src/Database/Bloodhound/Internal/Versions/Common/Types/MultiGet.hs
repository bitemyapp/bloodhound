{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- | Types for the @POST /_mget@ (and @POST /{index}/_mget@) endpoint.
--
--   * 'MultiGetDoc' \/ 'MultiGet' — the request body. Per-document
--     @_source@\/@stored_fields@ filtering lives on each 'MultiGetDoc'
--     (and overrides the URI-level setting for that one document).
--   * 'MultiGetOptions' — the URI-level parameters documented at
--     <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-multi-get.html docs-multi-get>:
--     @_source@, @_source_includes@\/@_source_excludes@,
--     @stored_fields@, @preference@, @realtime@, @refresh@, @routing@.
--     These apply uniformly to every document in the 'MultiGet' body.
--
-- 'MultiGetOptions' deliberately omits @version@ and @version_type@:
-- unlike the single-doc @GET \/{index}\/_doc\/{id}@ API (modelled by
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Document.GetDocumentOptions'),
-- the multi-get endpoint does not accept them as URI parameters. They
-- are only meaningful per-document, and even there the server expects
-- them nested inside each element of the @docs@ array (not on the query
-- string). Surfacing them at the URI level would be a wire-level
-- correctness bug.
module Database.Bloodhound.Internal.Versions.Common.Types.MultiGet
  ( -- * Request body
    MultiGetDoc (..),
    mkMultiGetDoc,
    MultiGet (..),

    -- * URI options
    MultiGetOptions (..),
    defaultMultiGetOptions,
    multiGetOptionsParams,

    -- * Response
    MultiGetResponse (..),

    -- * Optics
    multiGetDocIdLens,
    multiGetDocIndexLens,
    multiGetDocSourceLens,
    multiGetDocStoredFieldsLens,
    multiGetDocsLens,
    mgoSourceLens,
    mgoSourceIncludesLens,
    mgoSourceExcludesLens,
    mgoStoredFieldsLens,
    mgoPreferenceLens,
    mgoRealtimeLens,
    mgoRefreshLens,
    mgoRoutingLens,
    multiGetResponseDocsLens,
  )
where

import Data.Aeson
import Database.Bloodhound.Internal.Client.BHRequest (EsResult)
import Database.Bloodhound.Internal.Utils.Imports
  ( Lens',
    Text,
    catMaybes,
    lens,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Search (Source)

data MultiGetDoc = MultiGetDoc
  { multiGetDocIndex :: Maybe IndexName,
    multiGetDocId :: DocId,
    -- | Per-document @_source@ filtering. When set, overrides the
    -- request-level @_source@ URI parameter for this single document
    -- only. Accepts the same 'Source' shape as the @\_search@ body
    -- field: disable entirely, include\/exclude by pattern, etc. See
    -- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-multi-get.html docs-multi-get>.
    multiGetDocSource :: Maybe Source,
    -- | Per-document @stored_fields@ — comma-separated list of stored
    -- fields to return for this document.
    multiGetDocStoredFields :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Construct a 'MultiGetDoc' from just its id, with no index and no
-- per-document source filtering. The most common case when building a
-- 'MultiGet' body.
mkMultiGetDoc :: DocId -> MultiGetDoc
mkMultiGetDoc docId =
  MultiGetDoc
    { multiGetDocIndex = Nothing,
      multiGetDocId = docId,
      multiGetDocSource = Nothing,
      multiGetDocStoredFields = Nothing
    }

multiGetDocIndexLens :: Lens' MultiGetDoc (Maybe IndexName)
multiGetDocIndexLens = lens multiGetDocIndex (\x y -> x {multiGetDocIndex = y})

multiGetDocIdLens :: Lens' MultiGetDoc DocId
multiGetDocIdLens = lens multiGetDocId (\x y -> x {multiGetDocId = y})

multiGetDocSourceLens :: Lens' MultiGetDoc (Maybe Source)
multiGetDocSourceLens = lens multiGetDocSource (\x y -> x {multiGetDocSource = y})

multiGetDocStoredFieldsLens :: Lens' MultiGetDoc (Maybe Text)
multiGetDocStoredFieldsLens = lens multiGetDocStoredFields (\x y -> x {multiGetDocStoredFields = y})

instance ToJSON MultiGetDoc where
  toJSON MultiGetDoc {..} =
    object $ case multiGetDocIndex of
      Just idx -> basePairs ++ ["_index" .= idx]
      Nothing -> basePairs
    where
      basePairs =
        [ "_id" .= multiGetDocId
        ]
          <> maybe [] (\src -> ["_source" .= src]) multiGetDocSource
          <> maybe [] (\sf -> ["stored_fields" .= sf]) multiGetDocStoredFields

newtype MultiGet = MultiGet
  { multiGetDocs :: [MultiGetDoc]
  }
  deriving stock (Eq, Show)

multiGetDocsLens :: Lens' MultiGet [MultiGetDoc]
multiGetDocsLens = lens multiGetDocs (\x y -> x {multiGetDocs = y})

instance ToJSON MultiGet where
  toJSON MultiGet {..} = object ["docs" .= multiGetDocs]

-- | URI parameters of the @POST /_mget@ and @POST /{index}/_mget@
-- endpoints. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-multi-get.html docs-multi-get>.
--
-- Every field is 'Maybe'; 'defaultMultiGetOptions' leaves them all
-- @Nothing@ so the legacy parameterless 'Database.Bloodhound.Common.Requests.getDocuments'
-- \/ 'Database.Bloodhound.Common.Requests.getDocumentsMulti' entry
-- points remain byte-for-byte identical on the wire, and
-- 'multiGetOptionsParams' drops @Nothing@ fields via 'catMaybes'.
--
-- Per-document @_source@\/@stored_fields@ filtering is /not/ carried
-- here — it lives on each 'MultiGetDoc' in the 'MultiGet' body, and
-- overrides the URI-level setting for that single document.
data MultiGetOptions = MultiGetOptions
  { -- | @_source@ — when @Just False@ the source is omitted from every
    -- response entirely. @Just True@ emits @_source=true@ explicitly
    -- (the server treats it the same as @Nothing@, which omits the
    -- parameter and relies on the default of returning the source).
    mgoSource :: Maybe Bool,
    -- | @_source_includes@ — comma-separated field globs to include.
    mgoSourceIncludes :: Maybe Text,
    -- | @_source_excludes@ — comma-separated field globs to exclude.
    mgoSourceExcludes :: Maybe Text,
    -- | @stored_fields@ — comma-separated list of stored fields to
    -- return. Note this is the deprecated 7.x field-selection
    -- mechanism; new code should prefer the @fields@ body field of
    -- @\_search@. It is still honoured by the multi-get API.
    mgoStoredFields :: Maybe Text,
    -- | @preference@ — shard\/route preference, e.g. @"_local"@.
    mgoPreference :: Maybe Text,
    -- | @realtime@ — when @Just False@, fetch documents from the index
    -- rather than the translog (realtime). Defaults to @true@.
    mgoRealtime :: Maybe Bool,
    -- | @refresh@ — when @Just True@, refresh the relevant shards
    -- before fetching so the multi-get sees the effect of the most
    -- recent indexed documents.
    mgoRefresh :: Maybe Bool,
    -- | @routing@ — target shard routing value. Must match the value
    -- used at index time for routed documents; applies to every
    -- requested document. Per-document routing is not yet modelled on
    -- 'MultiGetDoc' (the per-doc @_index@ IS available via
    -- 'multiGetDocIndex'; only @_routing@ is missing).
    mgoRouting :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'MultiGetOptions' with every field @Nothing@. Emits an empty query
-- string, preserving the wire behaviour of the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.getDocuments' /
-- 'Database.Bloodhound.Common.Requests.getDocumentsMulti'.
defaultMultiGetOptions :: MultiGetOptions
defaultMultiGetOptions =
  MultiGetOptions
    { mgoSource = Nothing,
      mgoSourceIncludes = Nothing,
      mgoSourceExcludes = Nothing,
      mgoStoredFields = Nothing,
      mgoPreference = Nothing,
      mgoRealtime = Nothing,
      mgoRefresh = Nothing,
      mgoRouting = Nothing
    }

-- | Render a 'MultiGetOptions' record as a @key=value@ list for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'. @Nothing@
-- fields are omitted; the order of the list is stable but unspecified.
multiGetOptionsParams :: MultiGetOptions -> [(Text, Maybe Text)]
multiGetOptionsParams MultiGetOptions {..} =
  catMaybes
    [ ("_source",) . Just . boolText <$> mgoSource,
      ("_source_includes",) . Just <$> mgoSourceIncludes,
      ("_source_excludes",) . Just <$> mgoSourceExcludes,
      ("stored_fields",) . Just <$> mgoStoredFields,
      ("preference",) . Just <$> mgoPreference,
      ("realtime",) . Just . boolText <$> mgoRealtime,
      ("refresh",) . Just . boolText <$> mgoRefresh,
      ("routing",) . Just <$> mgoRouting
    ]

mgoSourceLens :: Lens' MultiGetOptions (Maybe Bool)
mgoSourceLens = lens mgoSource (\x y -> x {mgoSource = y})

mgoSourceIncludesLens :: Lens' MultiGetOptions (Maybe Text)
mgoSourceIncludesLens = lens mgoSourceIncludes (\x y -> x {mgoSourceIncludes = y})

mgoSourceExcludesLens :: Lens' MultiGetOptions (Maybe Text)
mgoSourceExcludesLens = lens mgoSourceExcludes (\x y -> x {mgoSourceExcludes = y})

mgoStoredFieldsLens :: Lens' MultiGetOptions (Maybe Text)
mgoStoredFieldsLens = lens mgoStoredFields (\x y -> x {mgoStoredFields = y})

mgoPreferenceLens :: Lens' MultiGetOptions (Maybe Text)
mgoPreferenceLens = lens mgoPreference (\x y -> x {mgoPreference = y})

mgoRealtimeLens :: Lens' MultiGetOptions (Maybe Bool)
mgoRealtimeLens = lens mgoRealtime (\x y -> x {mgoRealtime = y})

mgoRefreshLens :: Lens' MultiGetOptions (Maybe Bool)
mgoRefreshLens = lens mgoRefresh (\x y -> x {mgoRefresh = y})

mgoRoutingLens :: Lens' MultiGetOptions (Maybe Text)
mgoRoutingLens = lens mgoRouting (\x y -> x {mgoRouting = y})

boolText :: Bool -> Text
boolText True = "true"
boolText False = "false"

newtype MultiGetResponse a = MultiGetResponse
  { multiGetResponseDocs :: [EsResult a]
  }
  deriving stock (Eq, Show)

multiGetResponseDocsLens :: Lens' (MultiGetResponse a) [EsResult a]
multiGetResponseDocsLens = lens multiGetResponseDocs (\x y -> x {multiGetResponseDocs = y})

instance (FromJSON a) => FromJSON (MultiGetResponse a) where
  parseJSON = withObject "MultiGetResponse" $ \o -> do
    docs <- o .: "docs"
    MultiGetResponse <$> mapM parseJSON docs
