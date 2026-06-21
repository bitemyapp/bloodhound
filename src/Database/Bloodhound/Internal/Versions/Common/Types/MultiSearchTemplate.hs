{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.MultiSearchTemplate
  ( -- * Request
    MultiSearchTemplateItem (..),

    -- * Optics
    multiSearchTemplateItemIndexLens,
    multiSearchTemplateItemSearchTemplateLens,
    multiSearchTemplateItemRoutingLens,
    multiSearchTemplateItemSearchTypeLens,
    multiSearchTemplateItemPreferenceLens,
    multiSearchTemplateItemAllowPartialSearchResultsLens,

    -- * Encoding
    encodeMultiSearchTemplateItems,
  )
where

import Data.Aeson
import Data.ByteString.Builder (Builder, byteString, lazyByteString, toLazyByteString)
import qualified Data.ByteString.Lazy as L
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Search

-- | One item in an @_msearch/template@ request body.
--
-- The header line of each NDJSON pair carries the same per-search hints
-- as 'MultiSearchItem' (see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-multi-search-template.html>):
--
--   [@index@]                 target index, optional at the request level
--   [@routing@]               custom routing value(s)
--   [@search_type@]           @query_then_fetch@ or @dfs_query_then_fetch@
--   [@preference@]            shard preference, e.g. @_local@
--   [@allow_partial_search_results@] tolerate shard failures for this item
--
-- The body line is a 'SearchTemplate' rendered by its existing 'ToJSON'
-- instance (@source@\/@id@, @params@, @explain@, @profile@).
data MultiSearchTemplateItem = MultiSearchTemplateItem
  { -- | Target index for this search; 'Nothing' falls back to the
    -- request-level path (e.g. @\/{index}\/_msearch\/template@).
    multiSearchTemplateItemIndex :: Maybe IndexName,
    -- | Per-search routing value, rendered as @routing@ in the header line.
    multiSearchTemplateItemRouting :: Maybe Text,
    -- | Per-search execution mode. Rendered as @search_type@ in the header
    -- line; supersedes any URI-level @search_type@ for this item.
    multiSearchTemplateItemSearchType :: Maybe SearchType,
    -- | Per-search shard preference, rendered as @preference@.
    multiSearchTemplateItemPreference :: Maybe Text,
    -- | Per-search tolerance for shard failures, rendered as
    -- @allow_partial_search_results@.
    multiSearchTemplateItemAllowPartialSearchResults :: Maybe Bool,
    multiSearchTemplateItemSearchTemplate :: SearchTemplate
  }
  deriving stock (Eq, Show)

multiSearchTemplateItemIndexLens :: Lens' MultiSearchTemplateItem (Maybe IndexName)
multiSearchTemplateItemIndexLens =
  lens multiSearchTemplateItemIndex (\x y -> x {multiSearchTemplateItemIndex = y})

multiSearchTemplateItemSearchTemplateLens :: Lens' MultiSearchTemplateItem SearchTemplate
multiSearchTemplateItemSearchTemplateLens =
  lens
    multiSearchTemplateItemSearchTemplate
    (\x y -> x {multiSearchTemplateItemSearchTemplate = y})

multiSearchTemplateItemRoutingLens :: Lens' MultiSearchTemplateItem (Maybe Text)
multiSearchTemplateItemRoutingLens =
  lens multiSearchTemplateItemRouting (\x y -> x {multiSearchTemplateItemRouting = y})

multiSearchTemplateItemSearchTypeLens :: Lens' MultiSearchTemplateItem (Maybe SearchType)
multiSearchTemplateItemSearchTypeLens =
  lens
    multiSearchTemplateItemSearchType
    (\x y -> x {multiSearchTemplateItemSearchType = y})

multiSearchTemplateItemPreferenceLens :: Lens' MultiSearchTemplateItem (Maybe Text)
multiSearchTemplateItemPreferenceLens =
  lens
    multiSearchTemplateItemPreference
    (\x y -> x {multiSearchTemplateItemPreference = y})

multiSearchTemplateItemAllowPartialSearchResultsLens ::
  Lens' MultiSearchTemplateItem (Maybe Bool)
multiSearchTemplateItemAllowPartialSearchResultsLens =
  lens
    multiSearchTemplateItemAllowPartialSearchResults
    (\x y -> x {multiSearchTemplateItemAllowPartialSearchResults = y})

instance ToJSON MultiSearchTemplateItem where
  -- The msearch header line uses a flat @index@ string, not the nested
  -- "_index" object form. The header object is shared verbatim with
  -- 'MultiSearchItem'; see bloodhound-5vp and bloodhound-04f.7.3 for the
  -- rationale. The body line ('SearchTemplate') is encoded separately by
  -- 'encodeMultiSearchTemplateItems', so this instance only renders the
  -- header.
  toJSON MultiSearchTemplateItem {..} =
    object $
      catMaybes
        [ ("index" .=) <$> multiSearchTemplateItemIndex,
          ("routing" .=) <$> multiSearchTemplateItemRouting,
          ("search_type" .=) <$> multiSearchTemplateItemSearchType,
          ("preference" .=) <$> multiSearchTemplateItemPreference,
          ("allow_partial_search_results" .=)
            <$> multiSearchTemplateItemAllowPartialSearchResults
        ]

-- | Render a non-empty list of 'MultiSearchTemplateItem's as the NDJSON
-- body of an @_msearch/template@ request: one header line + one body
-- line per item, separated by newlines, with a trailing newline. Matches
-- the wire shape produced by 'encodeMultiSearchItems' for @_msearch@.
encodeMultiSearchTemplateItems ::
  NonEmpty MultiSearchTemplateItem ->
  L.ByteString
encodeMultiSearchTemplateItems items = toLazyByteString result
  where
    result = encodedItems <> byteString "\n"
    encodedItems = foldr encodeItem mempty items
    encodeItem :: MultiSearchTemplateItem -> Builder -> Builder
    encodeItem item acc =
      acc
        <> lazyByteString (encode item)
        <> byteString "\n"
        <> lazyByteString (encode (multiSearchTemplateItemSearchTemplate item))
        <> byteString "\n"
