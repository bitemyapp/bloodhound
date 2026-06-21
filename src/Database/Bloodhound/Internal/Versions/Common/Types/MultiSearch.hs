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
    multiSearchItemRoutingLens,
    multiSearchItemSearchTypeLens,
    multiSearchItemPreferenceLens,
    multiSearchItemAllowPartialSearchResultsLens,
    multiSearchResponsesLens,
    encodeMultiSearchItems,
  )
where

import Data.Aeson
import Data.ByteString.Builder (Builder, byteString, lazyByteString, toLazyByteString)
import qualified Data.ByteString.Lazy as L
import Database.Bloodhound.Internal.Client.BHRequest (EsError)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Search

-- | One item in an @_msearch@ request body.
--
-- The header line of each NDJSON pair carries per-search routing hints
-- alongside the @index@ selector. The ES msearch API documents the
-- following per-header fields
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/search-multi-search.html>):
--
--   [@index@]                 target index, optional at the request level
--   [@routing@]               custom routing value(s)
--   [@search_type@]           @query_then_fetch@ or @dfs_query_then_fetch@
--   [@preference@]            shard preference, e.g. @_local@
--   [@allow_partial_search_results@] tolerate shard failures for this item
--
-- All header fields beyond 'multiSearchItemIndex' were added in
-- bloodhound-04f.7.3 and default to 'Nothing' so existing callers keep
-- their byte-for-byte wire shape.
data MultiSearchItem = MultiSearchItem
  { -- | Target index for this search; 'Nothing' falls back to the
    -- request-level path (e.g. @\/{index}\/_msearch@).
    multiSearchItemIndex :: Maybe IndexName,
    -- | Per-search routing value, rendered as @routing@ in the header line.
    multiSearchItemRouting :: Maybe Text,
    -- | Per-search execution mode. Rendered as @search_type@ in the header
    -- line; supersedes any URI-level @search_type@ for this item.
    multiSearchItemSearchType :: Maybe SearchType,
    -- | Per-search shard preference, rendered as @preference@.
    multiSearchItemPreference :: Maybe Text,
    -- | Per-search tolerance for shard failures, rendered as
    -- @allow_partial_search_results@.
    multiSearchItemAllowPartialSearchResults :: Maybe Bool,
    multiSearchItemSearch :: Search
  }
  deriving stock (Eq, Show)

multiSearchItemIndexLens :: Lens' MultiSearchItem (Maybe IndexName)
multiSearchItemIndexLens = lens multiSearchItemIndex (\x y -> x {multiSearchItemIndex = y})

multiSearchItemSearchLens :: Lens' MultiSearchItem Search
multiSearchItemSearchLens = lens multiSearchItemSearch (\x y -> x {multiSearchItemSearch = y})

multiSearchItemRoutingLens :: Lens' MultiSearchItem (Maybe Text)
multiSearchItemRoutingLens = lens multiSearchItemRouting (\x y -> x {multiSearchItemRouting = y})

multiSearchItemSearchTypeLens :: Lens' MultiSearchItem (Maybe SearchType)
multiSearchItemSearchTypeLens = lens multiSearchItemSearchType (\x y -> x {multiSearchItemSearchType = y})

multiSearchItemPreferenceLens :: Lens' MultiSearchItem (Maybe Text)
multiSearchItemPreferenceLens = lens multiSearchItemPreference (\x y -> x {multiSearchItemPreference = y})

multiSearchItemAllowPartialSearchResultsLens :: Lens' MultiSearchItem (Maybe Bool)
multiSearchItemAllowPartialSearchResultsLens =
  lens
    multiSearchItemAllowPartialSearchResults
    (\x y -> x {multiSearchItemAllowPartialSearchResults = y})

newtype MultiSearch = MultiSearch
  { multiSearchItems :: NonEmpty MultiSearchItem
  }
  deriving stock (Eq, Show)

-- | Each element corresponds to one 'MultiSearchItem' in the request,
-- preserving order. A per-item failure (e.g. the header referenced a
-- missing index, returning @{\"error\": ..., \"status\": 404}@) is
-- decoded as 'Left' 'EsError' rather than failing the whole parse with
-- 'EsProtocolException'. A successful sub-search is 'Right'.
--
-- See 'bloodhound-0vc' for the rationale and the wire shape.
newtype MultiSearchResponse a = MultiSearchResponse
  { multiSearchResponses :: [Either EsError (SearchResult a)]
  }
  deriving stock (Eq, Show)

multiSearchResponsesLens :: Lens' (MultiSearchResponse a) [Either EsError (SearchResult a)]
multiSearchResponsesLens = lens multiSearchResponses (\x y -> x {multiSearchResponses = y})

instance ToJSON MultiSearchItem where
  toJSON MultiSearchItem {..} =
    -- The msearch header line uses a flat @index@ string, not the nested
    -- "_index" object form; modern Elasticsearch rejects the nested form
    -- with index_not_found_exception treating the whole object as the
    -- index name. See bloodhound-5vp. Per-header fields (routing,
    -- search_type, preference, allow_partial_search_results) ride
    -- alongside @index@ in the same object. See bloodhound-04f.7.3.
    object $
      catMaybes
        [ ("index" .=) <$> multiSearchItemIndex,
          ("routing" .=) <$> multiSearchItemRouting,
          ("search_type" .=) <$> multiSearchItemSearchType,
          ("preference" .=) <$> multiSearchItemPreference,
          ("allow_partial_search_results" .=) <$> multiSearchItemAllowPartialSearchResults
        ]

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

instance (FromJSON a) => FromJSON (MultiSearchResponse a) where
  parseJSON = withObject "MultiSearchResponse" $ \o -> do
    responses <- o .: "responses"
    parsedResponses <- mapM decodeItem responses
    return $ MultiSearchResponse parsedResponses

-- | Each item is either a per-search error (carrying an @error@ key,
-- see 'EsError's 'FromJSON' for the accepted shapes) or a full
-- 'SearchResult'. Discriminating on the @error@ key keeps a single bad
-- sub-search from poisoning the whole response with an
-- 'EsProtocolException' @key "took" not found@. See 'bloodhound-0vc'.
decodeItem ::
  (FromJSON a) =>
  Value ->
  Parser (Either EsError (SearchResult a))
decodeItem = withObject "MultiSearchResponse item" $ \obj -> do
  mError <- obj .:? "error"
  case (mError :: Maybe Value) of
    Just _ -> Left <$> parseJSON (Object obj)
    Nothing -> Right <$> parseJSON (Object obj)
