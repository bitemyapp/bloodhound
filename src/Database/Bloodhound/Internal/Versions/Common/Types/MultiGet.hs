{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.MultiGet
  ( -- * Request
    MultiGetDoc (..),
    mkMultiGetDoc,
    MultiGet (..),

    -- * Response
    MultiGetResponse (..),

    -- * Optics
    multiGetDocIdLens,
    multiGetDocIndexLens,
    multiGetDocSourceLens,
    multiGetDocStoredFieldsLens,
    multiGetDocsLens,
    multiGetResponseDocsLens,
  )
where

import Data.Aeson
import Database.Bloodhound.Internal.Client.BHRequest (EsResult)
import Database.Bloodhound.Internal.Utils.Imports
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
