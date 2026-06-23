{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.Explain
-- Copyright : (C) 2014, 2018 Chris Allen
-- License : BSD-style (see the file LICENSE)
-- Maintainer : Chris Allen <cma@bitemyapp.com>
-- Stability : provisional
-- Portability : GHC
--
-- Types for the @POST \/{index}\/_explain\/{id}@ endpoint, shared
-- verbatim by Elasticsearch (7.x\/8.x\/9.x) and OpenSearch
-- (1.x\/2.x\/3.x). See
--
--   * <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-explain.html ES _explain docs>
--   * <https://docs.opensearch.org/latest/api-reference/search-apis/explain/ OpenSearch _explain docs>
module Database.Bloodhound.Internal.Versions.Common.Types.Explain
  ( -- * Response types
    Explanation (..),
    ExplainResponse (..),

    -- * Request body
    ExplainQuery (..),

    -- * URI parameters
    ExplainOptions (..),
    defaultExplainOptions,
    explainOptionsParams,

    -- * Optics
    explanationValueLens,
    explanationDescriptionLens,
    explanationDetailsLens,
    explainResponseIndexLens,
    explainResponseIdLens,
    explainResponseMatchedLens,
    explainResponseExplanationLens,
    eoRoutingLens,
    eoPreferenceLens,
    eoStoredFieldsLens,
    eoSourceLens,
    eoSourceIncludesLens,
    eoSourceExcludesLens,
    eoLenientLens,
    eoDefaultOperatorLens,
    eoDfLens,
    eoAnalyzerLens,
    eoAnalyzeWildcardLens,
  )
where

import Data.Aeson
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( DocId (..),
    IndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query
  ( Query,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query.Commons
  ( BooleanOperator (And, Or),
  )

-- | Recursive score explanation returned by the @_explain@ endpoint.
-- Each node carries the @value@ this sub-clause contributed to the
-- overall score, a human-readable @description@ of how that value was
-- computed, and a (possibly empty) list of child 'Explanation's that
-- were combined to produce it. Leaves carry an empty
-- 'explanationDetails' list.
--
-- The shape is identical between Elasticsearch and OpenSearch and has
-- been stable since the earliest releases that ship the @_explain@
-- endpoint, so it lives in the Common layer and is re-exported by
-- every backend.
data Explanation = Explanation
  { -- | The numeric score contribution. The ES\/OS docs type this as
    -- a @number@; we model it as 'Double' to admit fractional scores.
    -- A value of @0.0@ does /not/ by itself mean "no match": check
    -- 'explainResponseMatched' for that.
    explanationValue :: Double,
    -- | Human-readable description of the scoring formula at this
    -- node. The exact text is server-defined and may change between
    -- versions; callers should treat it as diagnostic prose and not
    -- parse it programmatically.
    explanationDescription :: Text,
    -- | Child explanations combined by the parent. Empty for leaves.
    -- The combinator (sum, product, max, ...) is implicit and is
    -- described in 'explanationDescription'.
    explanationDetails :: [Explanation]
  }
  deriving stock (Eq, Show)

instance FromJSON Explanation where
  parseJSON = withObject "Explanation" $ \o ->
    Explanation
      <$> o
        .: "value"
      <*> o
        .: "description"
      <*> o
        .:? "details"
        .!= []

instance ToJSON Explanation where
  toJSON Explanation {..} =
    object
      [ "value" .= explanationValue,
        "description" .= explanationDescription,
        "details" .= explanationDetails
      ]

-- | Top-level wrapper of the @_explain@ response. The @matched@ flag
-- tells the caller whether the document matched the query at all:
-- when it did not, the server omits the @explanation@ field entirely
-- (hence 'explainResponseExplanation' is a 'Maybe'); when it did,
-- the server returns a recursive 'Explanation' describing how the
-- score was computed. Always inspect 'explainResponseMatched'
-- before reading 'explainResponseExplanation'.
data ExplainResponse = ExplainResponse
  { explainResponseIndex :: IndexName,
    explainResponseId :: DocId,
    explainResponseMatched :: Bool,
    -- | 'Nothing' when 'explainResponseMatched' is @False@ (the
    -- server omits the field entirely) or when the server sends
    -- @\"explanation\": null@. @Just@ an 'Explanation' on a
    -- matched document.
    explainResponseExplanation :: Maybe Explanation
  }
  deriving stock (Eq, Show)

instance FromJSON ExplainResponse where
  parseJSON = withObject "ExplainResponse" $ \o ->
    ExplainResponse
      <$> o
        .: "_index"
      <*> o
        .: "_id"
      <*> o
        .: "matched"
      <*> o
        .:? "explanation"

-- Lenses for Explanation

explanationValueLens :: Lens' Explanation Double
explanationValueLens = lens explanationValue (\x y -> x {explanationValue = y})

explanationDescriptionLens :: Lens' Explanation Text
explanationDescriptionLens =
  lens explanationDescription (\x y -> x {explanationDescription = y})

explanationDetailsLens :: Lens' Explanation [Explanation]
explanationDetailsLens = lens explanationDetails (\x y -> x {explanationDetails = y})

-- Lenses for ExplainResponse

explainResponseIndexLens :: Lens' ExplainResponse IndexName
explainResponseIndexLens =
  lens explainResponseIndex (\x y -> x {explainResponseIndex = y})

explainResponseIdLens :: Lens' ExplainResponse DocId
explainResponseIdLens =
  lens explainResponseId (\x y -> x {explainResponseId = y})

explainResponseMatchedLens :: Lens' ExplainResponse Bool
explainResponseMatchedLens =
  lens explainResponseMatched (\x y -> x {explainResponseMatched = y})

explainResponseExplanationLens :: Lens' ExplainResponse (Maybe Explanation)
explainResponseExplanationLens =
  lens explainResponseExplanation (\x y -> x {explainResponseExplanation = y})

-- | Request body of the @_explain@ endpoint: a 'Query' wrapped as
-- @{"query": ...}@. The server rejects the larger 'Search' body shape
-- (it does not accept @from@, @size@, @track_scores@, etc.), so the
-- request builder takes a 'Query' directly and wraps it in this
-- newtype. Mirrors
-- "Database.Bloodhound.Internal.Versions.Common.Types.Count".CountQuery.
newtype ExplainQuery = ExplainQuery {explainQuery :: Query}
  deriving stock (Eq, Show)

instance ToJSON ExplainQuery where
  toJSON (ExplainQuery q) = object ["query" .= q]

-- | URI parameters of the @POST \/{index}\/_explain\/{id}@ endpoint. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-explain.html ES _explain docs>
-- and
-- <https://docs.opensearch.org/latest/api-reference/search-apis/explain/ OpenSearch _explain docs>.
--
-- Every field is 'Maybe'; 'defaultExplainOptions' leaves them all
-- @Nothing@, which emits no query string and is therefore byte-for-byte
-- equivalent to the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.explainDocument'.
--
-- Important: 'explainDocumentWith' always sends the 'Query' as a JSON
-- body (@{"query": ...}@). The five query-parsing parameters below are
-- only honoured by the server when @_explain@ is driven by a URI-mode
-- @q=...@ query string, /which this client does not currently emit/ —
-- they are therefore inert on the wire today and are modelled here
-- prospectively (so a future URI-search variant can expose them without
-- a schema change). Setting them has no effect until such a variant
-- exists:
--
--   * 'eoDefaultOperator', 'eoAnalyzer', 'eoDf', 'eoAnalyzeWildcard',
--     'eoLenient'
--
-- The source-selection and routing parameters apply regardless of how
-- the query is supplied:
--
--   * 'eoStoredFields', 'eoSource', 'eoSourceIncludes', 'eoSourceExcludes',
--     'eoRouting', 'eoPreference'
data ExplainOptions = ExplainOptions
  { -- | @routing@ — target shard routing value. Must match the value
    -- used at index time for custom-routed documents.
    eoRouting :: Maybe Text,
    -- | @preference@ — shard\/route preference, e.g. @"_local"@.
    eoPreference :: Maybe Text,
    -- | @stored_fields@ — comma-separated list of stored fields to
    -- return.
    eoStoredFields :: Maybe Text,
    -- | @_source@ — when @Just False@ the @_source@ is omitted from the
    -- response entirely. @Just True@ emits @_source=true@ explicitly.
    eoSource :: Maybe Bool,
    -- | @_source_includes@ — comma-separated field globs to include.
    eoSourceIncludes :: Maybe Text,
    -- | @_source_excludes@ — comma-separated field globs to exclude.
    eoSourceExcludes :: Maybe Text,
    -- | @lenient@ — when @Just True@, format-based failures (e.g.
    -- providing text on a numeric field) are ignored.
    eoLenient :: Maybe Bool,
    -- | @default_operator@ — default operator for query-string parsing
    -- (@AND@\/@OR@). ES accepts @and@\/@AND@\/@or@\/@OR@ on the wire;
    -- we emit the canonical uppercase form documented in the prose,
    -- even though 'BooleanOperator'\'s JSON encoding is lowercase (the
    -- body form); see 'explainOptionsParams'.
    eoDefaultOperator :: Maybe BooleanOperator,
    -- | @df@ — default field for query-string terms with no explicit
    -- field prefix.
    eoDf :: Maybe Text,
    -- | @analyzer@ — name of the analyzer to use for the query string.
    eoAnalyzer :: Maybe Text,
    -- | @analyze_wildcard@ — when @Just True@, wildcard terms are
    -- analyzed.
    eoAnalyzeWildcard :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'ExplainOptions' with every field @Nothing@. Emits an empty query
-- string, preserving the wire behaviour of the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.explainDocument'.
defaultExplainOptions :: ExplainOptions
defaultExplainOptions =
  ExplainOptions
    { eoRouting = Nothing,
      eoPreference = Nothing,
      eoStoredFields = Nothing,
      eoSource = Nothing,
      eoSourceIncludes = Nothing,
      eoSourceExcludes = Nothing,
      eoLenient = Nothing,
      eoDefaultOperator = Nothing,
      eoDf = Nothing,
      eoAnalyzer = Nothing,
      eoAnalyzeWildcard = Nothing
    }

-- | Render an 'ExplainOptions' record as a @(key, value)@ list suitable
-- for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'. 'Nothing'
-- fields are omitted, so 'defaultExplainOptions' produces an empty list
-- (and therefore no query string). The order of the list is stable but
-- /unspecified/ — callers and tests should treat it as a set.
explainOptionsParams :: ExplainOptions -> [(Text, Maybe Text)]
explainOptionsParams ExplainOptions {..} =
  catMaybes
    [ ("routing",) . Just <$> eoRouting,
      ("preference",) . Just <$> eoPreference,
      ("stored_fields",) . Just <$> eoStoredFields,
      ("_source",) . Just . boolText <$> eoSource,
      ("_source_includes",) . Just <$> eoSourceIncludes,
      ("_source_excludes",) . Just <$> eoSourceExcludes,
      ("lenient",) . Just . boolText <$> eoLenient,
      ("default_operator",) . Just . renderDefaultOperator <$> eoDefaultOperator,
      ("df",) . Just <$> eoDf,
      ("analyzer",) . Just <$> eoAnalyzer,
      ("analyze_wildcard",) . Just . boolText <$> eoAnalyzeWildcard
    ]
  where
    boolText True = "true"
    boolText False = "false"
    -- The ES @_explain@ URI parameter accepts @AND@\/@and@\/@OR@\/@or@
    -- (all four forms); we emit the canonical uppercase form used in
    -- the ES docs prose, whereas 'BooleanOperator'\'s 'ToJSON' renders
    -- lowercase @and@\/@or@ (the JSON body form). Render uppercase here
    -- to match the documented canonical query-string contract.
    renderDefaultOperator And = "AND"
    renderDefaultOperator Or = "OR"

-- Lenses for ExplainOptions

eoRoutingLens :: Lens' ExplainOptions (Maybe Text)
eoRoutingLens = lens eoRouting (\x y -> x {eoRouting = y})

eoPreferenceLens :: Lens' ExplainOptions (Maybe Text)
eoPreferenceLens = lens eoPreference (\x y -> x {eoPreference = y})

eoStoredFieldsLens :: Lens' ExplainOptions (Maybe Text)
eoStoredFieldsLens = lens eoStoredFields (\x y -> x {eoStoredFields = y})

eoSourceLens :: Lens' ExplainOptions (Maybe Bool)
eoSourceLens = lens eoSource (\x y -> x {eoSource = y})

eoSourceIncludesLens :: Lens' ExplainOptions (Maybe Text)
eoSourceIncludesLens = lens eoSourceIncludes (\x y -> x {eoSourceIncludes = y})

eoSourceExcludesLens :: Lens' ExplainOptions (Maybe Text)
eoSourceExcludesLens = lens eoSourceExcludes (\x y -> x {eoSourceExcludes = y})

eoLenientLens :: Lens' ExplainOptions (Maybe Bool)
eoLenientLens = lens eoLenient (\x y -> x {eoLenient = y})

eoDefaultOperatorLens :: Lens' ExplainOptions (Maybe BooleanOperator)
eoDefaultOperatorLens = lens eoDefaultOperator (\x y -> x {eoDefaultOperator = y})

eoDfLens :: Lens' ExplainOptions (Maybe Text)
eoDfLens = lens eoDf (\x y -> x {eoDf = y})

eoAnalyzerLens :: Lens' ExplainOptions (Maybe Text)
eoAnalyzerLens = lens eoAnalyzer (\x y -> x {eoAnalyzer = y})

eoAnalyzeWildcardLens :: Lens' ExplainOptions (Maybe Bool)
eoAnalyzeWildcardLens = lens eoAnalyzeWildcard (\x y -> x {eoAnalyzeWildcard = y})
