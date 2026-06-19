{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.FieldCaps
--
-- Request and response types for the @POST /_field_caps@ and
-- @POST \/{index}\\/_field_caps@ endpoints, which return the
-- capabilities of fields across one or more indices (whether they are
-- searchable, aggregatable, their type, and the indices in which they
-- are defined).
--
-- The request references field names as glob-style patterns (e.g.
-- @\"user\"@, @\"@timestamp@\" or @\"geo*\"@) and optionally carries an
-- @index_filter@ query (only indices matching the query are considered)
-- and / or @runtime_mappings@ (definitions of runtime fields to take
-- into account when computing capabilities).
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-field-caps.html>
-- and
-- <https://docs.opensearch.org/latest/api-reference/search-apis/field-caps/>.
module Database.Bloodhound.Internal.Versions.Common.Types.FieldCaps
  ( -- * Request body
    FieldPattern (..),
    FieldCapsRequest (..),
    defaultFieldCapsRequest,

    -- * URI parameters
    FieldCapsOptions (..),
    defaultFieldCapsOptions,
    fieldCapsOptionsParams,

    -- * Response
    FieldCapsResponse (..),
    FieldCapability (..),

    -- * Optics
    fieldCapsRequestIndexFilterLens,
    fieldCapsRequestRuntimeMappingsLens,
    fcoFieldsLens,
    fcoAllowNoIndicesLens,
    fcoExpandWildcardsLens,
    fcoIgnoreUnavailableLens,
    fcoIncludeUnmappedLens,
    fieldCapsResponseIndicesLens,
    fieldCapsResponseFieldsLens,
    fieldCapabilityTypeLens,
    fieldCapabilitySearchableLens,
    fieldCapabilityAggregatableLens,
    fieldCapabilityIndicesLens,
    fieldCapabilityNonSearchableIndicesLens,
    fieldCapabilityNonAggregatableIndicesLens,
    fieldCapabilityMetadataFieldLens,
    fieldCapabilityMetaLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Query)
import Database.Bloodhound.Internal.Versions.Common.Types.Search
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Optics.Lens

-- | A field-name pattern passed to the @fields@ parameter of
-- 'FieldCapsRequest'. Plain names (@user@), dotted paths
-- (@@timestamp@) and glob patterns (@geo*@) are all valid; the
-- server interprets the wildcards. We wrap 'Text' in a newtype to
-- distinguish patterns from exact 'Database.Bloodhound.Internal.Versions.Common.Types.Newtypes.FieldName's.
newtype FieldPattern = FieldPattern {unFieldPattern :: Text}
  deriving stock (Eq, Show, Ord)
  deriving newtype (ToJSON, FromJSON)

-- | Body of @POST /_field_caps@. Carries only the @index_filter@ query
-- and the @runtime_mappings@ object; the @fields@ array is sent as a
-- URI query parameter (see 'FieldCapsOptions') for cross-version
-- compatibility — Elasticsearch ≤ 7.x does not accept @fields@ in the
-- body (it was added in 8.5). An empty 'FieldCapsRequest' is
-- equivalent to sending @{}@.
data FieldCapsRequest = FieldCapsRequest
  { fieldCapsRequestIndexFilter :: Maybe Query,
    fieldCapsRequestRuntimeMappings :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance ToJSON FieldCapsRequest where
  toJSON req =
    object $
      catMaybes
        [ ("index_filter" .=) <$> fieldCapsRequestIndexFilter req,
          ("runtime_mappings" .=) <$> fieldCapsRequestRuntimeMappings req
        ]

fieldCapsRequestIndexFilterLens :: Lens' FieldCapsRequest (Maybe Query)
fieldCapsRequestIndexFilterLens = lens fieldCapsRequestIndexFilter (\x y -> x {fieldCapsRequestIndexFilter = y})

fieldCapsRequestRuntimeMappingsLens :: Lens' FieldCapsRequest (Maybe (KeyMap Value))
fieldCapsRequestRuntimeMappingsLens = lens fieldCapsRequestRuntimeMappings (\x y -> x {fieldCapsRequestRuntimeMappings = y})

-- | 'FieldCapsRequest' with every body field set to 'Nothing'. Produces
-- an empty JSON object (@{}@) — equivalent to a bodyless request.
defaultFieldCapsRequest :: FieldCapsRequest
defaultFieldCapsRequest =
  FieldCapsRequest
    { fieldCapsRequestIndexFilter = Nothing,
      fieldCapsRequestRuntimeMappings = Nothing
    }

-- | URI parameters accepted by @/_field_caps@: @fields@ (the
-- glob-style field patterns to inspect, comma-joined when more than
-- one), @allow_no_indices@, @expand_wildcards@ (reuses the
-- 'ExpandWildcards' sum type from "Database.Bloodhound.Internal.Versions.Common.Types.Search"),
-- @ignore_unavailable@ and @include_unmapped@. The deprecated 7.x-only
-- @filters@ parameter and the ES-only @types@ (8.2+) /
-- @include_empty_fields@ (8.13+) parameters are not modelled yet.
--
-- Note that @fields@ is a URI parameter rather than a body field:
-- Elasticsearch ≤ 7.x only accepts @fields@ in the query string.
data FieldCapsOptions = FieldCapsOptions
  { fcoFields :: Maybe [FieldPattern],
    fcoAllowNoIndices :: Maybe Bool,
    fcoExpandWildcards :: Maybe [ExpandWildcards],
    fcoIgnoreUnavailable :: Maybe Bool,
    fcoIncludeUnmapped :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'FieldCapsOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so a call made with this value is byte-identical to
-- a parameterless call.
defaultFieldCapsOptions :: FieldCapsOptions
defaultFieldCapsOptions =
  FieldCapsOptions
    { fcoFields = Nothing,
      fcoAllowNoIndices = Nothing,
      fcoExpandWildcards = Nothing,
      fcoIgnoreUnavailable = Nothing,
      fcoIncludeUnmapped = Nothing
    }

fcoFieldsLens :: Lens' FieldCapsOptions (Maybe [FieldPattern])
fcoFieldsLens = lens fcoFields (\x y -> x {fcoFields = y})

fcoAllowNoIndicesLens :: Lens' FieldCapsOptions (Maybe Bool)
fcoAllowNoIndicesLens = lens fcoAllowNoIndices (\x y -> x {fcoAllowNoIndices = y})

fcoExpandWildcardsLens :: Lens' FieldCapsOptions (Maybe [ExpandWildcards])
fcoExpandWildcardsLens = lens fcoExpandWildcards (\x y -> x {fcoExpandWildcards = y})

fcoIgnoreUnavailableLens :: Lens' FieldCapsOptions (Maybe Bool)
fcoIgnoreUnavailableLens = lens fcoIgnoreUnavailable (\x y -> x {fcoIgnoreUnavailable = y})

fcoIncludeUnmappedLens :: Lens' FieldCapsOptions (Maybe Bool)
fcoIncludeUnmappedLens = lens fcoIncludeUnmapped (\x y -> x {fcoIncludeUnmapped = y})

-- | Render 'FieldCapsOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultFieldCapsOptions' produces an empty list.
fieldCapsOptionsParams :: FieldCapsOptions -> [(Text, Maybe Text)]
fieldCapsOptionsParams opts =
  catMaybes
    [ ("fields",) . Just . renderFields <$> fcoFields opts,
      ("allow_no_indices",) . Just . boolText <$> fcoAllowNoIndices opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> fcoExpandWildcards opts,
      ("ignore_unavailable",) . Just . boolText <$> fcoIgnoreUnavailable opts,
      ("include_unmapped",) . Just . boolText <$> fcoIncludeUnmapped opts
    ]
  where
    boolText True = "true"
    boolText False = "false"
    renderFields = T.intercalate "," . map unFieldPattern
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText

-- | Top-level response body for @/_field_caps@. The @indices@ field is
-- @null@ when every selected index agrees on the type family for every
-- returned field; otherwise it lists the indices that contributed to
-- the response. The @fields@ object is keyed first by field name, then
-- by Elasticsearch type name (a field may appear under several types
-- when it has different mappings across indices).
data FieldCapsResponse = FieldCapsResponse
  { fieldCapsResponseIndices :: Maybe [IndexName],
    fieldCapsResponseFields :: KeyMap (KeyMap FieldCapability)
  }
  deriving stock (Eq, Show)

instance FromJSON FieldCapsResponse where
  parseJSON = withObject "FieldCapsResponse" $ \o ->
    FieldCapsResponse
      <$> o .:? "indices"
      <*> o .: "fields"

fieldCapsResponseIndicesLens :: Lens' FieldCapsResponse (Maybe [IndexName])
fieldCapsResponseIndicesLens = lens fieldCapsResponseIndices (\x y -> x {fieldCapsResponseIndices = y})

fieldCapsResponseFieldsLens :: Lens' FieldCapsResponse (KeyMap (KeyMap FieldCapability))
fieldCapsResponseFieldsLens = lens fieldCapsResponseFields (\x y -> x {fieldCapsResponseFields = y})

-- | Capability of a single (field, type) pair. The @type@,
-- @searchable@ and @aggregatable@ fields are always present; the rest
-- are absent when the field has uniform capability across the
-- contributing indices.
data FieldCapability = FieldCapability
  { fieldCapabilityType :: Text,
    fieldCapabilitySearchable :: Bool,
    fieldCapabilityAggregatable :: Bool,
    fieldCapabilityIndices :: Maybe [IndexName],
    fieldCapabilityNonSearchableIndices :: Maybe [IndexName],
    fieldCapabilityNonAggregatableIndices :: Maybe [IndexName],
    fieldCapabilityMetadataField :: Maybe Bool,
    fieldCapabilityMeta :: Maybe (KeyMap [Value])
  }
  deriving stock (Eq, Show)

instance FromJSON FieldCapability where
  parseJSON = withObject "FieldCapability" $ \o ->
    FieldCapability
      <$> o
        .: "type"
      <*> o
        .: "searchable"
      <*> o
        .: "aggregatable"
      <*> o
        .:? "indices"
      <*> o
        .:? "non_searchable_indices"
      <*> o
        .:? "non_aggregatable_indices"
      <*> o
        .:? "metadata_field"
      <*> o
        .:? "meta"

fieldCapabilityTypeLens :: Lens' FieldCapability Text
fieldCapabilityTypeLens = lens fieldCapabilityType (\x y -> x {fieldCapabilityType = y})

fieldCapabilitySearchableLens :: Lens' FieldCapability Bool
fieldCapabilitySearchableLens = lens fieldCapabilitySearchable (\x y -> x {fieldCapabilitySearchable = y})

fieldCapabilityAggregatableLens :: Lens' FieldCapability Bool
fieldCapabilityAggregatableLens = lens fieldCapabilityAggregatable (\x y -> x {fieldCapabilityAggregatable = y})

fieldCapabilityIndicesLens :: Lens' FieldCapability (Maybe [IndexName])
fieldCapabilityIndicesLens = lens fieldCapabilityIndices (\x y -> x {fieldCapabilityIndices = y})

fieldCapabilityNonSearchableIndicesLens :: Lens' FieldCapability (Maybe [IndexName])
fieldCapabilityNonSearchableIndicesLens = lens fieldCapabilityNonSearchableIndices (\x y -> x {fieldCapabilityNonSearchableIndices = y})

fieldCapabilityNonAggregatableIndicesLens :: Lens' FieldCapability (Maybe [IndexName])
fieldCapabilityNonAggregatableIndicesLens = lens fieldCapabilityNonAggregatableIndices (\x y -> x {fieldCapabilityNonAggregatableIndices = y})

fieldCapabilityMetadataFieldLens :: Lens' FieldCapability (Maybe Bool)
fieldCapabilityMetadataFieldLens = lens fieldCapabilityMetadataField (\x y -> x {fieldCapabilityMetadataField = y})

fieldCapabilityMetaLens :: Lens' FieldCapability (Maybe (KeyMap [Value]))
fieldCapabilityMetaLens = lens fieldCapabilityMeta (\x y -> x {fieldCapabilityMeta = y})
