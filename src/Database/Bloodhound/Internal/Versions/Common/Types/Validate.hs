{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.Validate
-- License : BSD-style (see the file LICENSE)
--
-- Types for the @POST \/{index}/_validate/query@ endpoint, shared
-- verbatim by Elasticsearch (7.x\/8.x\/9.x) and OpenSearch
-- (1.x\/2.x\/3.x). See
--
--   * <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/search-validate.html ES _validate docs>
--   * <https://docs.opensearch.org/latest/api-reference/search-apis/validate/ OpenSearch _validate docs>
module Database.Bloodhound.Internal.Versions.Common.Types.Validate
  ( -- * Response types
    ValidateQueryResponse (..),
    ValidateExplanation (..),

    -- * Request body
    ValidateQuery (..),

    -- * URI parameters
    ValidateOptions (..),
    defaultValidateOptions,
    validateOptionsParams,

    -- * Optics
    validateQueryResponseValidLens,
    validateQueryResponseShardsLens,
    validateQueryResponseExplanationsLens,
    validateExplanationIndexLens,
    validateExplanationShardLens,
    validateExplanationValidLens,
    validateExplanationExplanationLens,
    validateExplanationErrorLens,
    voExplainLens,
    voAllLens,
    voRewriteLens,
    voIgnoreUnavailableLens,
    voAllowNoIndicesLens,
    voExpandWildcardsLens,
    voQLens,
    voAnalyzerLens,
    voAnalyzeWildcardLens,
    voDefaultOperatorLens,
    voDfLens,
    voLenientLens,
    voDefaultFieldLens,
  )
where

import Data.Aeson
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)
import Database.Bloodhound.Internal.Versions.Common.Types.Count
  ( CountShards,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query
  ( Query,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query.Commons
  ( BooleanOperator (And, Or),
  )

-- | Top-level response of @POST \/{index}/_validate/query@. The
-- @valid@ flag is always present and reports whether the supplied
-- 'Query' parsed successfully against the (resolved) index mapping.
--
-- The @_shards@ object is only present when the request was sent with
-- @all=true@ (or when the server independently decided to broadcast
-- the validation across the cluster); it is therefore modelled as a
-- 'Maybe'. Likewise the @explanations@ array is only present when the
-- request opted into detailed feedback via @explain=true@. Both
-- default to 'Nothing' on the minimal @{"valid":bool}@ response
-- returned by a parameterless call.
data ValidateQueryResponse = ValidateQueryResponse
  { -- | Whether the supplied 'Query' parsed successfully.
    validateQueryResponseValid :: Bool,
    -- | Shard-level execution summary. Present only when the request
    -- set 'voAll' to @Just True@; 'Nothing' on the minimal response.
    validateQueryResponseShards :: Maybe CountShards,
    -- | Per-index explanations. Present only when the request set
    -- 'voExplain' to @Just True@; 'Nothing' on the minimal
    -- response. When present, the array has one entry per
    -- concrete index that the validation considered.
    validateQueryResponseExplanations :: Maybe [ValidateExplanation]
  }
  deriving stock (Eq, Show)

instance FromJSON ValidateQueryResponse where
  parseJSON = withObject "ValidateQueryResponse" $ \o ->
    ValidateQueryResponse
      <$> o
        .: "valid"
      <*> o
        .:? "_shards"
      <*> o
        .:? "explanations"

instance ToJSON ValidateQueryResponse where
  toJSON ValidateQueryResponse {..} =
    object $
      catMaybes
        [ Just ("valid" .= validateQueryResponseValid),
          ("_shards" .=) <$> validateQueryResponseShards,
          ("explanations" .=) <$> validateQueryResponseExplanations
        ]

-- | One element of the @explanations@ array returned by
-- @POST \/{index}/_validate/query?explain=true@. Each entry reports
-- the validation outcome for a single concrete index (and, when
-- present, a specific shard).
--
-- The 'validateExplanationExplanation' field is a human-readable
-- description produced by the server's Lucene query rewrite
-- pipeline. Its exact format is server-defined, not stable across
-- versions, and intended for diagnostic display rather than
-- programmatic parsing.
data ValidateExplanation = ValidateExplanation
  { -- | Index the validation considered. The server omits @index@
    -- when validation is not scoped to a specific index (rare).
    validateExplanationIndex :: Maybe IndexName,
    -- | Shard identifier the validation considered. Present only in
    -- the @?explain=true@ form on a single-index request; absent
    -- otherwise.
    validateExplanationShard :: Maybe Text,
    -- | Per-index validity flag. Always present in the explanations
    -- array.
    validateExplanationValid :: Bool,
    -- | Human-readable Lucene rewrite of the parsed query, produced
    -- by the server. Present only when the rewrite pipeline was
    -- invoked; absent on parse failures and on per-shard entries
    -- that did not produce a rewrite.
    validateExplanationExplanation :: Maybe Text,
    -- | Server-supplied error message describing why validation
    -- failed. Present (and 'Just') only when
    -- 'validateExplanationValid' is @False@; absent on a successful
    -- parse.
    validateExplanationError :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ValidateExplanation where
  parseJSON = withObject "ValidateExplanation" $ \o ->
    ValidateExplanation
      <$> o
        .:? "index"
      <*> o
        .:? "shard"
      <*> o
        .: "valid"
      <*> o
        .:? "explanation"
      <*> o
        .:? "error"

instance ToJSON ValidateExplanation where
  toJSON ValidateExplanation {..} =
    object $
      catMaybes
        [ ("index" .=) <$> validateExplanationIndex,
          ("shard" .=) <$> validateExplanationShard,
          Just ("valid" .= validateExplanationValid),
          ("explanation" .=) <$> validateExplanationExplanation,
          ("error" .=) <$> validateExplanationError
        ]

-- Lenses for ValidateQueryResponse

validateQueryResponseValidLens :: Lens' ValidateQueryResponse Bool
validateQueryResponseValidLens =
  lens validateQueryResponseValid (\x y -> x {validateQueryResponseValid = y})

validateQueryResponseShardsLens :: Lens' ValidateQueryResponse (Maybe CountShards)
validateQueryResponseShardsLens =
  lens validateQueryResponseShards (\x y -> x {validateQueryResponseShards = y})

validateQueryResponseExplanationsLens :: Lens' ValidateQueryResponse (Maybe [ValidateExplanation])
validateQueryResponseExplanationsLens =
  lens
    validateQueryResponseExplanations
    (\x y -> x {validateQueryResponseExplanations = y})

-- Lenses for ValidateExplanation

validateExplanationIndexLens :: Lens' ValidateExplanation (Maybe IndexName)
validateExplanationIndexLens =
  lens validateExplanationIndex (\x y -> x {validateExplanationIndex = y})

validateExplanationShardLens :: Lens' ValidateExplanation (Maybe Text)
validateExplanationShardLens =
  lens validateExplanationShard (\x y -> x {validateExplanationShard = y})

validateExplanationValidLens :: Lens' ValidateExplanation Bool
validateExplanationValidLens =
  lens validateExplanationValid (\x y -> x {validateExplanationValid = y})

validateExplanationExplanationLens :: Lens' ValidateExplanation (Maybe Text)
validateExplanationExplanationLens =
  lens validateExplanationExplanation (\x y -> x {validateExplanationExplanation = y})

validateExplanationErrorLens :: Lens' ValidateExplanation (Maybe Text)
validateExplanationErrorLens =
  lens validateExplanationError (\x y -> x {validateExplanationError = y})

-- | Request body of the @_validate/query@ endpoint: a 'Query' wrapped
-- as @{"query": ...}@. The server rejects the larger 'Search' body
-- shape, so the request builder takes a 'Query' directly and wraps it
-- in this newtype. Mirrors
-- "Database.Bloodhound.Internal.Versions.Common.Types.Count".CountQuery
-- and
-- "Database.Bloodhound.Internal.Versions.Common.Types.Explain".ExplainQuery.
newtype ValidateQuery = ValidateQuery {validateQueryQuery :: Query}
  deriving stock (Eq, Show)

instance ToJSON ValidateQuery where
  toJSON (ValidateQuery q) = object ["query" .= q]

-- | URI parameters accepted by @POST \/{index}/_validate/query@ and
-- @POST /_validate/query@. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/search-validate.html ES _validate docs>
-- and
-- <https://docs.opensearch.org/latest/api-reference/search-apis/validate/ OpenSearch _validate docs>.
--
-- Every field is 'Maybe'; 'defaultValidateOptions' leaves them all
-- @Nothing@, which emits no query string and is therefore
-- byte-for-byte equivalent to the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.validateQuery'.
--
-- The two parameters most users reach for:
--
--   * 'voExplain' — request detailed per-index explanations (the
--     @explanations@ array on 'ValidateQueryResponse').
--   * 'voAll' — broadcast the validation across the cluster and
--     surface the @_shards@ summary on 'ValidateQueryResponse'.
--
-- The remaining parameters mirror the URI search surface
-- (@expand_wildcards@, @ignore_unavailable@, @allow_no_indices@, the
-- query-parsing knobs @q@\/@df@\/@analyzer@\/@analyze_wildcard@\/
-- @default_operator@\/@lenient@, plus the Lucene-rewrite knob
-- @rewrite@ and the legacy @default_field@). The query-parsing
-- parameters only affect the URI-query form of @_validate/query@
-- (when @q=...@ is used in place of a JSON body); they are modelled
-- here prospectively for completeness and have no effect when the
-- request is driven by a JSON 'ValidateQuery' body.
data ValidateOptions = ValidateOptions
  { -- | @explain@ — when @Just True@, the response gains the
    -- @explanations@ array (one entry per concrete index).
    voExplain :: Maybe Bool,
    -- | @all@ — when @Just True@, broadcast validation across the
    -- cluster. The response gains the @_shards@ summary.
    voAll :: Maybe Bool,
    -- | @rewrite@ — Lucene rewrite method used when @explain=true@
    -- (e.g. @"constant_score_boolean"@, @"top_terms_N"@).
    voRewrite :: Maybe Text,
    -- | @ignore_unavailable@ — skip missing\/closed indices silently.
    voIgnoreUnavailable :: Maybe Bool,
    -- | @allow_no_indices@ — short-circuit if no concrete index
    -- matches the request.
    voAllowNoIndices :: Maybe Bool,
    -- | @expand_wildcards@ — wildcard-pattern expansion policy.
    -- Reuses the 'ExpandWildcards' sum type shared with the count,
    -- search and explain endpoints.
    voExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | @q@ — URI-form query string (alternative to a JSON
    -- 'ValidateQuery' body).
    voQ :: Maybe Text,
    -- | @analyzer@ — analyzer to apply to the query string.
    voAnalyzer :: Maybe Text,
    -- | @analyze_wildcard@ — when @Just True@, wildcard terms are
    -- analyzed.
    voAnalyzeWildcard :: Maybe Bool,
    -- | @default_operator@ — default boolean operator for the
    -- query-string form (@AND@\/@OR@). ES accepts @and@\/@AND@\/
    -- @or@\/@OR@ on the wire; we emit the canonical uppercase form
    -- used in the ES docs prose, matching the convention in
    -- "Database.Bloodhound.Internal.Versions.Common.Types.Explain".
    voDefaultOperator :: Maybe BooleanOperator,
    -- | @df@ — default field for query-string terms without an
    -- explicit field prefix.
    voDf :: Maybe Text,
    -- | @lenient@ — when @Just True@, format-based failures are
    -- ignored.
    voLenient :: Maybe Bool,
    -- | @default_field@ — legacy override of the index-time default
    -- field. Prefer the field-prefixed query-string form or the
    -- @indices_query@ field; modelled here for completeness.
    voDefaultField :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'ValidateOptions' with every field @Nothing@. Emits an empty
-- query string, preserving the wire behaviour of the parameterless
-- @POST \/{index}/_validate/query@.
defaultValidateOptions :: ValidateOptions
defaultValidateOptions =
  ValidateOptions
    { voExplain = Nothing,
      voAll = Nothing,
      voRewrite = Nothing,
      voIgnoreUnavailable = Nothing,
      voAllowNoIndices = Nothing,
      voExpandWildcards = Nothing,
      voQ = Nothing,
      voAnalyzer = Nothing,
      voAnalyzeWildcard = Nothing,
      voDefaultOperator = Nothing,
      voDf = Nothing,
      voLenient = Nothing,
      voDefaultField = Nothing
    }

-- | Render a 'ValidateOptions' record as a @(key, value)@ list
-- suitable for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'.
-- 'Nothing' fields are omitted, so 'defaultValidateOptions' produces
-- an empty list (and therefore no query string). The order of the
-- list is stable but /unspecified/ — callers and tests should treat
-- it as a set.
validateOptionsParams :: ValidateOptions -> [(Text, Maybe Text)]
validateOptionsParams ValidateOptions {..} =
  catMaybes
    [ ("explain",) . Just . boolText <$> voExplain,
      ("all",) . Just . boolText <$> voAll,
      ("rewrite",) . Just <$> voRewrite,
      ("ignore_unavailable",) . Just . boolText <$> voIgnoreUnavailable,
      ("allow_no_indices",) . Just . boolText <$> voAllowNoIndices,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> voExpandWildcards,
      ("q",) . Just <$> voQ,
      ("analyzer",) . Just <$> voAnalyzer,
      ("analyze_wildcard",) . Just . boolText <$> voAnalyzeWildcard,
      ("default_operator",) . Just . renderDefaultOperator <$> voDefaultOperator,
      ("df",) . Just <$> voDf,
      ("lenient",) . Just . boolText <$> voLenient,
      ("default_field",) . Just <$> voDefaultField
    ]
  where
    boolText True = "true"
    boolText False = "false"
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    -- The @_validate/query@ URI parameter accepts @AND@\/@and@\/
    -- @OR@\/@or@ (all four forms); we emit the canonical uppercase
    -- form used in the ES docs prose, whereas 'BooleanOperator'\'s
    -- 'ToJSON' renders lowercase @and@\/@or@ (the JSON body form).
    -- Render uppercase here to match the documented canonical
    -- query-string contract, mirroring
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.Explain.explainOptionsParams'.
    renderDefaultOperator And = "AND"
    renderDefaultOperator Or = "OR"

-- Lenses for ValidateOptions

voExplainLens :: Lens' ValidateOptions (Maybe Bool)
voExplainLens = lens voExplain (\x y -> x {voExplain = y})

voAllLens :: Lens' ValidateOptions (Maybe Bool)
voAllLens = lens voAll (\x y -> x {voAll = y})

voRewriteLens :: Lens' ValidateOptions (Maybe Text)
voRewriteLens = lens voRewrite (\x y -> x {voRewrite = y})

voIgnoreUnavailableLens :: Lens' ValidateOptions (Maybe Bool)
voIgnoreUnavailableLens =
  lens voIgnoreUnavailable (\x y -> x {voIgnoreUnavailable = y})

voAllowNoIndicesLens :: Lens' ValidateOptions (Maybe Bool)
voAllowNoIndicesLens =
  lens voAllowNoIndices (\x y -> x {voAllowNoIndices = y})

voExpandWildcardsLens :: Lens' ValidateOptions (Maybe (NonEmpty ExpandWildcards))
voExpandWildcardsLens =
  lens voExpandWildcards (\x y -> x {voExpandWildcards = y})

voQLens :: Lens' ValidateOptions (Maybe Text)
voQLens = lens voQ (\x y -> x {voQ = y})

voAnalyzerLens :: Lens' ValidateOptions (Maybe Text)
voAnalyzerLens = lens voAnalyzer (\x y -> x {voAnalyzer = y})

voAnalyzeWildcardLens :: Lens' ValidateOptions (Maybe Bool)
voAnalyzeWildcardLens =
  lens voAnalyzeWildcard (\x y -> x {voAnalyzeWildcard = y})

voDefaultOperatorLens :: Lens' ValidateOptions (Maybe BooleanOperator)
voDefaultOperatorLens =
  lens voDefaultOperator (\x y -> x {voDefaultOperator = y})

voDfLens :: Lens' ValidateOptions (Maybe Text)
voDfLens = lens voDf (\x y -> x {voDf = y})

voLenientLens :: Lens' ValidateOptions (Maybe Bool)
voLenientLens = lens voLenient (\x y -> x {voLenient = y})

voDefaultFieldLens :: Lens' ValidateOptions (Maybe Text)
voDefaultFieldLens = lens voDefaultField (\x y -> x {voDefaultField = y})
