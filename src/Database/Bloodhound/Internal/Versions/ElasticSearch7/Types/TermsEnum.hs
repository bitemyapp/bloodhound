{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.TermsEnum
--
-- Request and response types for the @GET \/{index}\\/_terms_enum@
-- endpoint, which returns a list of terms in a field for auto-complete
-- use cases. The endpoint was introduced in Elasticsearch 7.10 and the
-- wire format is identical across ES 7.x, 8.x and 9.x, so the types
-- live here and are re-exported by the ES8 and ES9 type modules.
--
-- The request carries the @field@ to inspect (required) and an optional
-- @string@ prefix; the server returns the matching @terms@ (capped at
-- @size@, default 10) together with a @_shards@ summary and a
-- @complete@ flag indicating whether the returned list is exhaustive or
-- truncated (e.g. on timeout).
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-terms-enum.html>.
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.TermsEnum
  ( -- * Term value
    TermValue (..),

    -- * Request body
    TermsEnumRequest (..),
    defaultTermsEnumRequest,

    -- * URI parameters
    TermsEnumOptions (..),
    defaultTermsEnumOptions,
    termsEnumOptionsParams,

    -- * Response
    TermsEnumResponse (..),

    -- * Optics
    termsEnumRequestFieldLens,
    termsEnumRequestStringLens,
    termsEnumRequestSizeLens,
    termsEnumRequestTimeoutLens,
    termsEnumRequestCaseInsensitiveLens,
    termsEnumRequestIndexFilterLens,
    termsEnumRequestSearchableLens,
    termsEnumRequestAggregatableLens,
    teoAllowNoIndicesLens,
    teoExpandWildcardsLens,
    teoIgnoreUnavailableLens,
    termsEnumResponseShardsLens,
    termsEnumResponseTermsLens,
    termsEnumResponseCompleteLens,
  )
where

import Data.Aeson
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( FieldName,
    unFieldName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
  ( ShardResult,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Query)
import Database.Bloodhound.Internal.Versions.Common.Types.Search
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Optics.Lens

-- | A single term returned by @/_terms_enum@. The server emits bare
-- JSON strings in the @terms@ array; the newtype keeps them distinct
-- from arbitrary 'Text' at the type level while deriving the trivial
-- 'ToJSON' / 'FromJSON' instances.
newtype TermValue = TermValue {unTermValue :: Text}
  deriving stock (Eq, Show, Ord)
  deriving newtype (ToJSON, FromJSON)

-- | Body of @GET /{index}/_terms_enum@. Only @field@ is required; every
-- other field is optional and omitted from the encoded body when
-- 'Nothing'. The @string@ prefix distinguishes 'Nothing' (the key is
-- omitted entirely) from @'Just' ""@ (the key is sent as
-- @"string":""@); the server treats both identically and returns every
-- term up to @size@.
data TermsEnumRequest = TermsEnumRequest
  { termsEnumRequestField :: FieldName,
    termsEnumRequestString :: Maybe Text,
    termsEnumRequestSize :: Maybe Int,
    termsEnumRequestTimeout :: Maybe Text,
    termsEnumRequestCaseInsensitive :: Maybe Bool,
    termsEnumRequestIndexFilter :: Maybe Query,
    termsEnumRequestSearchable :: Maybe Bool,
    termsEnumRequestAggregatable :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON TermsEnumRequest where
  toJSON req =
    object $
      ("field" .= unFieldName (termsEnumRequestField req))
        : catMaybes
          [ ("string" .=) <$> termsEnumRequestString req,
            ("size" .=) <$> termsEnumRequestSize req,
            ("timeout" .=) <$> termsEnumRequestTimeout req,
            ("case_insensitive" .=) <$> termsEnumRequestCaseInsensitive req,
            ("index_filter" .=) <$> termsEnumRequestIndexFilter req,
            ("searchable" .=) <$> termsEnumRequestSearchable req,
            ("aggregatable" .=) <$> termsEnumRequestAggregatable req
          ]

termsEnumRequestFieldLens :: Lens' TermsEnumRequest FieldName
termsEnumRequestFieldLens =
  lens termsEnumRequestField (\x y -> x {termsEnumRequestField = y})

termsEnumRequestStringLens :: Lens' TermsEnumRequest (Maybe Text)
termsEnumRequestStringLens =
  lens termsEnumRequestString (\x y -> x {termsEnumRequestString = y})

termsEnumRequestSizeLens :: Lens' TermsEnumRequest (Maybe Int)
termsEnumRequestSizeLens =
  lens termsEnumRequestSize (\x y -> x {termsEnumRequestSize = y})

termsEnumRequestTimeoutLens :: Lens' TermsEnumRequest (Maybe Text)
termsEnumRequestTimeoutLens =
  lens termsEnumRequestTimeout (\x y -> x {termsEnumRequestTimeout = y})

termsEnumRequestCaseInsensitiveLens :: Lens' TermsEnumRequest (Maybe Bool)
termsEnumRequestCaseInsensitiveLens =
  lens
    termsEnumRequestCaseInsensitive
    (\x y -> x {termsEnumRequestCaseInsensitive = y})

termsEnumRequestIndexFilterLens :: Lens' TermsEnumRequest (Maybe Query)
termsEnumRequestIndexFilterLens =
  lens
    termsEnumRequestIndexFilter
    (\x y -> x {termsEnumRequestIndexFilter = y})

termsEnumRequestSearchableLens :: Lens' TermsEnumRequest (Maybe Bool)
termsEnumRequestSearchableLens =
  lens
    termsEnumRequestSearchable
    (\x y -> x {termsEnumRequestSearchable = y})

termsEnumRequestAggregatableLens :: Lens' TermsEnumRequest (Maybe Bool)
termsEnumRequestAggregatableLens =
  lens
    termsEnumRequestAggregatable
    (\x y -> x {termsEnumRequestAggregatable = y})

-- | 'TermsEnumRequest' carrying only the required @field@. Every
-- optional body field is 'Nothing', so the encoded body is exactly
-- @{"field":"<name>"}@.
defaultTermsEnumRequest :: FieldName -> TermsEnumRequest
defaultTermsEnumRequest field =
  TermsEnumRequest
    { termsEnumRequestField = field,
      termsEnumRequestString = Nothing,
      termsEnumRequestSize = Nothing,
      termsEnumRequestTimeout = Nothing,
      termsEnumRequestCaseInsensitive = Nothing,
      termsEnumRequestIndexFilter = Nothing,
      termsEnumRequestSearchable = Nothing,
      termsEnumRequestAggregatable = Nothing
    }

-- | URI parameters accepted by @/{index}/_terms_enum@:
-- @allow_no_indices@, @expand_wildcards@ (comma-joined on the wire) and
-- @ignore_unavailable@. Every field is optional so
-- 'defaultTermsEnumOptions' renders to no query string at all —
-- byte-for-byte identical to a parameterless call.
data TermsEnumOptions = TermsEnumOptions
  { teoAllowNoIndices :: Maybe Bool,
    teoExpandWildcards :: Maybe [ExpandWildcards],
    teoIgnoreUnavailable :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'TermsEnumOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so a call made with this value is byte-identical to
-- a parameterless call.
defaultTermsEnumOptions :: TermsEnumOptions
defaultTermsEnumOptions =
  TermsEnumOptions
    { teoAllowNoIndices = Nothing,
      teoExpandWildcards = Nothing,
      teoIgnoreUnavailable = Nothing
    }

teoAllowNoIndicesLens :: Lens' TermsEnumOptions (Maybe Bool)
teoAllowNoIndicesLens =
  lens teoAllowNoIndices (\x y -> x {teoAllowNoIndices = y})

teoExpandWildcardsLens :: Lens' TermsEnumOptions (Maybe [ExpandWildcards])
teoExpandWildcardsLens =
  lens teoExpandWildcards (\x y -> x {teoExpandWildcards = y})

teoIgnoreUnavailableLens :: Lens' TermsEnumOptions (Maybe Bool)
teoIgnoreUnavailableLens =
  lens teoIgnoreUnavailable (\x y -> x {teoIgnoreUnavailable = y})

-- | Render 'TermsEnumOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultTermsEnumOptions' produces an empty list (and therefore no
-- query string).
termsEnumOptionsParams :: TermsEnumOptions -> [(Text, Maybe Text)]
termsEnumOptionsParams opts =
  catMaybes
    [ ("allow_no_indices",) . Just . boolText <$> teoAllowNoIndices opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> teoExpandWildcards opts,
      ("ignore_unavailable",) . Just . boolText <$> teoIgnoreUnavailable opts
    ]
  where
    boolText True = "true"
    boolText False = "false"
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText

-- | Top-level response body for @/{index}/_terms_enum@. The @_shards@
-- summary is 'Nothing' when the server omits it (older patch levels)
-- and 'Just' the usual 'ShardResult' otherwise. The @terms@ array is
-- empty — not absent — when no terms match. The @complete@ flag is
-- @false@ when the server truncated the result set (e.g. on timeout or
-- @size@ cap). Real ES responses always include @complete@; the
-- @'.!= False'@ default is a defensive guard against future server
-- shape drift, so a caller that needs to distinguish \"exhaustive\"
-- from \"unknown\" should treat a 'False' read with no @_shards@ as
-- suspect rather than authoritative.
data TermsEnumResponse = TermsEnumResponse
  { termsEnumResponseShards :: Maybe ShardResult,
    termsEnumResponseTerms :: [TermValue],
    termsEnumResponseComplete :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON TermsEnumResponse where
  parseJSON = withObject "TermsEnumResponse" $ \o ->
    TermsEnumResponse
      <$> o .:? "_shards"
      <*> o .:? "terms" .!= []
      <*> o .:? "complete" .!= False

termsEnumResponseShardsLens :: Lens' TermsEnumResponse (Maybe ShardResult)
termsEnumResponseShardsLens =
  lens termsEnumResponseShards (\x y -> x {termsEnumResponseShards = y})

termsEnumResponseTermsLens :: Lens' TermsEnumResponse [TermValue]
termsEnumResponseTermsLens =
  lens termsEnumResponseTerms (\x y -> x {termsEnumResponseTerms = y})

termsEnumResponseCompleteLens :: Lens' TermsEnumResponse Bool
termsEnumResponseCompleteLens =
  lens termsEnumResponseComplete (\x y -> x {termsEnumResponseComplete = y})
