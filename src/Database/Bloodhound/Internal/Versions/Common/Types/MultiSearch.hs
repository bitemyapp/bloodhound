{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.MultiSearch
  ( -- * Request
    MultiSearchItem (..),
    MultiSearch (..),

    -- * Response
    MultiSearchResponse (..),

    -- * Optics
    multiSearchItemIndexLens,
    multiSearchItemSearchLens,
    multiSearchResponsesLens,
  )
where

import Data.Aeson
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as A
import qualified Data.Aeson.Types as A
import Data.ByteString.Builder (Builder, byteString, lazyByteString, toLazyByteString)
import qualified Data.ByteString.Lazy as L
import Data.List.NonEmpty (NonEmpty)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Search

data MultiSearchItem = MultiSearchItem
  { multiSearchItemIndex :: Maybe IndexName,
    multiSearchItemSearch :: Search
  }
  deriving stock (Eq, Show)

multiSearchItemIndexLens :: Lens' MultiSearchItem (Maybe IndexName)
multiSearchItemIndexLens = lens multiSearchItemIndex (\x y -> x {multiSearchItemIndex = y})

multiSearchItemSearchLens :: Lens' MultiSearchItem Search
multiSearchItemSearchLens = lens multiSearchItemSearch (\x y -> x {multiSearchItemSearch = y})

newtype MultiSearch = MultiSearch
  { multiSearchItems :: NonEmpty MultiSearchItem
  }
  deriving stock (Eq, Show)

newtype MultiSearchResponse a = MultiSearchResponse
  { multiSearchResponses :: [SearchResult a]
  }
  deriving stock (Eq, Show)

multiSearchResponsesLens :: Lens' (MultiSearchResponse a) [SearchResult a]
multiSearchResponsesLens = lens multiSearchResponses (\x y -> x {multiSearchResponses = y})

instance ToJSON MultiSearchItem where
  toJSON MultiSearchItem {..} =
    case multiSearchItemIndex of
      Just idx -> object ["index" .= object ["_index" .= idx]]
      Nothing -> object ["index" .= object []]

encodeMultiSearchItems :: NonEmpty MultiSearchItem -> L.ByteString
encodeMultiSearchItems items = toLazyByteString result
  where
    result = mappend encodedItems (byteString "\n")
    encodedItems = foldr encodeItem mempty items
    encodeItem :: MultiSearchItem -> Builder -> Builder
    encodeItem item acc =
      acc
        <> lazyByteString (encode item)
        <> byteString "\n"
        <> lazyByteString (encode (multiSearchItemSearch item))
        <> byteString "\n"

instance FromJSON a => FromJSON (MultiSearchResponse a) where
  parseJSON = withObject "MultiSearchResponse" $ \o -> do
    responses <- o .: "responses"
    parsedResponses <- mapM parseJSON responses
    return $ MultiSearchResponse parsedResponses
