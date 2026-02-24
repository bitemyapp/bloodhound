{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.MultiGet
  ( -- * Request
    MultiGetDoc (..),
    MultiGet (..),

    -- * Response
    MultiGetResponse (..),

    -- * Optics
    multiGetDocIdLens,
    multiGetDocIndexLens,
    multiGetDocsLens,
    multiGetResponseDocsLens,
  )
where

import Data.Aeson
import Database.Bloodhound.Internal.Client.BHRequest (EsResult)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes

data MultiGetDoc = MultiGetDoc
  { multiGetDocIndex :: Maybe IndexName,
    multiGetDocId :: DocId
  }
  deriving stock (Eq, Show)

multiGetDocIndexLens :: Lens' MultiGetDoc (Maybe IndexName)
multiGetDocIndexLens = lens multiGetDocIndex (\x y -> x {multiGetDocIndex = y})

multiGetDocIdLens :: Lens' MultiGetDoc DocId
multiGetDocIdLens = lens multiGetDocId (\x y -> x {multiGetDocId = y})

instance ToJSON MultiGetDoc where
  toJSON MultiGetDoc {..} =
    object $ case multiGetDocIndex of
      Just idx -> ["_id" .= multiGetDocId, "_index" .= idx]
      Nothing -> ["_id" .= multiGetDocId]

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
