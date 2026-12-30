{-# LANGUAGE OverloadedStrings #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Query.Match
  ( MatchQuery (..),
    MatchPhraseQuery (..),
    MatchPhrasePrefixQuery (..),
    MultiMatchQuery (..),
    MultiMatchQueryType (..),
    mkMatchQuery,
    mkMultiMatchQuery,
    MultiMatchOptions (..),
    defaultMultiMatchOptions,
    multiMatchWith,

    -- * Optics
    matchQueryFieldLens,
    matchQueryQueryStringLens,
    matchQueryOperatorLens,
    matchQueryZeroTermsLens,
    matchQueryCutoffFrequencyLens,
    matchQueryAnalyzerLens,
    matchQueryMaxExpansionsLens,
    matchQueryLenientLens,
    matchQueryBoostLens,
    matchQueryMinimumShouldMatchLens,
    matchQueryFuzzinessLens,
    matchPhraseQueryFieldLens,
    matchPhraseQueryQueryStringLens,
    matchPhraseQueryBoostLens,
    matchPhraseQueryAnalyzerLens,
    matchPhraseQuerySlopLens,
    matchPhraseQueryZeroTermsLens,
    matchPhrasePrefixQueryFieldLens,
    matchPhrasePrefixQueryQueryStringLens,
    matchPhrasePrefixQueryBoostLens,
    matchPhrasePrefixQueryAnalyzerLens,
    matchPhrasePrefixQuerySlopLens,
    matchPhrasePrefixQueryMaxExpansionsLens,
    matchPhrasePrefixQueryZeroTermsLens,
    multiMatchQueryFieldsLens,
    multiMatchQueryStringLens,
    multiMatchQueryOperatorLens,
    multiMatchQueryZeroTermsLens,
    multiMatchQueryTiebreakerLens,
    multiMatchQueryTypeLens,
    multiMatchQueryCutoffFrequencyLens,
    multiMatchQueryAnalyzerLens,
    multiMatchQueryMaxExpansionsLens,
    multiMatchQueryLenientLens,
    mmFuzzinessLens,
    mmPrefixLengthLens,
    mmFuzzyTranspositionsLens,
    mmBoostLens,
  )
where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query.Commons
import GHC.Generics

data MatchQuery = MatchQuery
  { matchQueryField :: FieldName,
    matchQueryQueryString :: QueryString,
    matchQueryOperator :: Maybe BooleanOperator,
    matchQueryZeroTerms :: Maybe ZeroTermsQuery,
    matchQueryCutoffFrequency :: Maybe CutoffFrequency,
    matchQueryAnalyzer :: Maybe Analyzer,
    matchQueryMaxExpansions :: Maybe MaxExpansions,
    matchQueryLenient :: Maybe Lenient,
    matchQueryBoost :: Maybe Boost,
    matchQueryMinimumShouldMatch :: Maybe Text,
    matchQueryFuzziness :: Maybe Fuzziness
  }
  deriving stock (Eq, Show, Generic)

{-# DEPRECATED matchQueryCutoffFrequency, matchQueryCutoffFrequencyLens "cutoff_frequency is marked deprecated:true in the ES/OpenSearch spec; avoid it in new queries." #-}

matchQueryFieldLens :: Lens' MatchQuery FieldName
matchQueryFieldLens = lens matchQueryField (\x y -> x {matchQueryField = y})

matchQueryQueryStringLens :: Lens' MatchQuery QueryString
matchQueryQueryStringLens = lens matchQueryQueryString (\x y -> x {matchQueryQueryString = y})

matchQueryOperatorLens :: Lens' MatchQuery (Maybe BooleanOperator)
matchQueryOperatorLens = lens matchQueryOperator (\x y -> x {matchQueryOperator = y})

matchQueryZeroTermsLens :: Lens' MatchQuery (Maybe ZeroTermsQuery)
matchQueryZeroTermsLens = lens matchQueryZeroTerms (\x y -> x {matchQueryZeroTerms = y})

matchQueryCutoffFrequencyLens :: Lens' MatchQuery (Maybe CutoffFrequency)
matchQueryCutoffFrequencyLens = lens matchQueryCutoffFrequency (\x y -> x {matchQueryCutoffFrequency = y})

matchQueryAnalyzerLens :: Lens' MatchQuery (Maybe Analyzer)
matchQueryAnalyzerLens = lens matchQueryAnalyzer (\x y -> x {matchQueryAnalyzer = y})

matchQueryMaxExpansionsLens :: Lens' MatchQuery (Maybe MaxExpansions)
matchQueryMaxExpansionsLens = lens matchQueryMaxExpansions (\x y -> x {matchQueryMaxExpansions = y})

matchQueryLenientLens :: Lens' MatchQuery (Maybe Lenient)
matchQueryLenientLens = lens matchQueryLenient (\x y -> x {matchQueryLenient = y})

matchQueryBoostLens :: Lens' MatchQuery (Maybe Boost)
matchQueryBoostLens = lens matchQueryBoost (\x y -> x {matchQueryBoost = y})

matchQueryMinimumShouldMatchLens :: Lens' MatchQuery (Maybe Text)
matchQueryMinimumShouldMatchLens = lens matchQueryMinimumShouldMatch (\x y -> x {matchQueryMinimumShouldMatch = y})

matchQueryFuzzinessLens :: Lens' MatchQuery (Maybe Fuzziness)
matchQueryFuzzinessLens = lens matchQueryFuzziness (\x y -> x {matchQueryFuzziness = y})

instance ToJSON MatchQuery where
  toJSON
    ( MatchQuery
        (FieldName fieldName)
        (QueryString mqQueryString)
        booleanOperator
        zeroTermsQuery
        cutoffFrequency
        analyzer
        maxExpansions
        lenient
        boost
        minShouldMatch
        mqFuzziness
      ) =
      object [fromText fieldName .= omitNulls base]
      where
        base =
          [ "query" .= mqQueryString,
            "operator" .= booleanOperator,
            "zero_terms_query" .= zeroTermsQuery,
            "cutoff_frequency" .= cutoffFrequency,
            "analyzer" .= analyzer,
            "max_expansions" .= maxExpansions,
            "lenient" .= lenient,
            "boost" .= boost,
            "minimum_should_match" .= minShouldMatch,
            "fuzziness" .= mqFuzziness
          ]

instance FromJSON MatchQuery where
  parseJSON = withObject "MatchQuery" parse
    where
      parse = fieldTagged $ \fn o ->
        MatchQuery fn
          <$> o .: "query"
          <*> o .:? "operator"
          <*> o .:? "zero_terms_query"
          <*> o .:? "cutoff_frequency"
          <*> o .:? "analyzer"
          <*> o .:? "max_expansions"
          <*> o .:? "lenient"
          <*> o .:? "boost"
          <*> o .:? "minimum_should_match"
          <*> o .:? "fuzziness"

-- | 'mkMatchQuery' is a convenience function that defaults the less common parameters,
--   enabling you to provide only the 'FieldName' and 'QueryString' to make a 'MatchQuery'
mkMatchQuery :: FieldName -> QueryString -> MatchQuery
mkMatchQuery field query = MatchQuery field query Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | A @match_phrase@ query. Distinct from 'MatchQuery' (which has no
--   @type@ field): the ES spec models @match_phrase@ as its own
--   container rather than a @match@ clause tagged with a type.
data MatchPhraseQuery = MatchPhraseQuery
  { matchPhraseQueryField :: FieldName,
    matchPhraseQueryQueryString :: QueryString,
    matchPhraseQueryBoost :: Maybe Boost,
    matchPhraseQueryAnalyzer :: Maybe Analyzer,
    matchPhraseQuerySlop :: Maybe PhraseSlop,
    matchPhraseQueryZeroTerms :: Maybe ZeroTermsQuery
  }
  deriving stock (Eq, Show, Generic)

matchPhraseQueryFieldLens :: Lens' MatchPhraseQuery FieldName
matchPhraseQueryFieldLens = lens matchPhraseQueryField (\x y -> x {matchPhraseQueryField = y})

matchPhraseQueryQueryStringLens :: Lens' MatchPhraseQuery QueryString
matchPhraseQueryQueryStringLens = lens matchPhraseQueryQueryString (\x y -> x {matchPhraseQueryQueryString = y})

matchPhraseQueryBoostLens :: Lens' MatchPhraseQuery (Maybe Boost)
matchPhraseQueryBoostLens = lens matchPhraseQueryBoost (\x y -> x {matchPhraseQueryBoost = y})

matchPhraseQueryAnalyzerLens :: Lens' MatchPhraseQuery (Maybe Analyzer)
matchPhraseQueryAnalyzerLens = lens matchPhraseQueryAnalyzer (\x y -> x {matchPhraseQueryAnalyzer = y})

matchPhraseQuerySlopLens :: Lens' MatchPhraseQuery (Maybe PhraseSlop)
matchPhraseQuerySlopLens = lens matchPhraseQuerySlop (\x y -> x {matchPhraseQuerySlop = y})

matchPhraseQueryZeroTermsLens :: Lens' MatchPhraseQuery (Maybe ZeroTermsQuery)
matchPhraseQueryZeroTermsLens = lens matchPhraseQueryZeroTerms (\x y -> x {matchPhraseQueryZeroTerms = y})

instance ToJSON MatchPhraseQuery where
  toJSON
    ( MatchPhraseQuery
        (FieldName fieldName)
        (QueryString query)
        boost
        analyzer
        slop
        zeroTerms
      ) =
      object [fromText fieldName .= omitNulls base]
      where
        base =
          [ "query" .= query,
            "boost" .= boost,
            "analyzer" .= analyzer,
            "slop" .= slop,
            "zero_terms_query" .= zeroTerms
          ]

instance FromJSON MatchPhraseQuery where
  parseJSON = withObject "MatchPhraseQuery" parse
    where
      parse = fieldTagged $ \fn o ->
        MatchPhraseQuery fn
          <$> o .: "query"
          <*> o .:? "boost"
          <*> o .:? "analyzer"
          <*> o .:? "slop"
          <*> o .:? "zero_terms_query"

-- | A @match_phrase_prefix@ query.
data MatchPhrasePrefixQuery = MatchPhrasePrefixQuery
  { matchPhrasePrefixQueryField :: FieldName,
    matchPhrasePrefixQueryQueryString :: QueryString,
    matchPhrasePrefixQueryBoost :: Maybe Boost,
    matchPhrasePrefixQueryAnalyzer :: Maybe Analyzer,
    matchPhrasePrefixQuerySlop :: Maybe PhraseSlop,
    matchPhrasePrefixQueryMaxExpansions :: Maybe MaxExpansions,
    matchPhrasePrefixQueryZeroTerms :: Maybe ZeroTermsQuery
  }
  deriving stock (Eq, Show, Generic)

matchPhrasePrefixQueryFieldLens :: Lens' MatchPhrasePrefixQuery FieldName
matchPhrasePrefixQueryFieldLens = lens matchPhrasePrefixQueryField (\x y -> x {matchPhrasePrefixQueryField = y})

matchPhrasePrefixQueryQueryStringLens :: Lens' MatchPhrasePrefixQuery QueryString
matchPhrasePrefixQueryQueryStringLens = lens matchPhrasePrefixQueryQueryString (\x y -> x {matchPhrasePrefixQueryQueryString = y})

matchPhrasePrefixQueryBoostLens :: Lens' MatchPhrasePrefixQuery (Maybe Boost)
matchPhrasePrefixQueryBoostLens = lens matchPhrasePrefixQueryBoost (\x y -> x {matchPhrasePrefixQueryBoost = y})

matchPhrasePrefixQueryAnalyzerLens :: Lens' MatchPhrasePrefixQuery (Maybe Analyzer)
matchPhrasePrefixQueryAnalyzerLens = lens matchPhrasePrefixQueryAnalyzer (\x y -> x {matchPhrasePrefixQueryAnalyzer = y})

matchPhrasePrefixQuerySlopLens :: Lens' MatchPhrasePrefixQuery (Maybe PhraseSlop)
matchPhrasePrefixQuerySlopLens = lens matchPhrasePrefixQuerySlop (\x y -> x {matchPhrasePrefixQuerySlop = y})

matchPhrasePrefixQueryMaxExpansionsLens :: Lens' MatchPhrasePrefixQuery (Maybe MaxExpansions)
matchPhrasePrefixQueryMaxExpansionsLens = lens matchPhrasePrefixQueryMaxExpansions (\x y -> x {matchPhrasePrefixQueryMaxExpansions = y})

matchPhrasePrefixQueryZeroTermsLens :: Lens' MatchPhrasePrefixQuery (Maybe ZeroTermsQuery)
matchPhrasePrefixQueryZeroTermsLens = lens matchPhrasePrefixQueryZeroTerms (\x y -> x {matchPhrasePrefixQueryZeroTerms = y})

instance ToJSON MatchPhrasePrefixQuery where
  toJSON
    ( MatchPhrasePrefixQuery
        (FieldName fieldName)
        (QueryString query)
        boost
        analyzer
        slop
        maxExpansions
        zeroTerms
      ) =
      object [fromText fieldName .= omitNulls base]
      where
        base =
          [ "query" .= query,
            "boost" .= boost,
            "analyzer" .= analyzer,
            "slop" .= slop,
            "max_expansions" .= maxExpansions,
            "zero_terms_query" .= zeroTerms
          ]

instance FromJSON MatchPhrasePrefixQuery where
  parseJSON = withObject "MatchPhrasePrefixQuery" parse
    where
      parse = fieldTagged $ \fn o ->
        MatchPhrasePrefixQuery fn
          <$> o .: "query"
          <*> o .:? "boost"
          <*> o .:? "analyzer"
          <*> o .:? "slop"
          <*> o .:? "max_expansions"
          <*> o .:? "zero_terms_query"

data MultiMatchQuery = MultiMatchQuery
  { multiMatchQueryFields :: [FieldName],
    multiMatchQueryString :: QueryString,
    multiMatchQueryOperator :: Maybe BooleanOperator,
    multiMatchQueryZeroTerms :: Maybe ZeroTermsQuery,
    multiMatchQueryTiebreaker :: Maybe Tiebreaker,
    multiMatchQueryType :: Maybe MultiMatchQueryType,
    multiMatchQueryCutoffFrequency :: Maybe CutoffFrequency,
    multiMatchQueryAnalyzer :: Maybe Analyzer,
    multiMatchQueryMaxExpansions :: Maybe MaxExpansions,
    multiMatchQueryLenient :: Maybe Lenient
  }
  deriving stock (Eq, Show, Generic)

{-# DEPRECATED multiMatchQueryCutoffFrequency, multiMatchQueryCutoffFrequencyLens "cutoff_frequency is marked deprecated:true in the ES/OpenSearch spec; avoid it in new queries." #-}

multiMatchQueryFieldsLens :: Lens' MultiMatchQuery [FieldName]
multiMatchQueryFieldsLens = lens multiMatchQueryFields (\x y -> x {multiMatchQueryFields = y})

multiMatchQueryStringLens :: Lens' MultiMatchQuery QueryString
multiMatchQueryStringLens = lens multiMatchQueryString (\x y -> x {multiMatchQueryString = y})

multiMatchQueryOperatorLens :: Lens' MultiMatchQuery (Maybe BooleanOperator)
multiMatchQueryOperatorLens = lens multiMatchQueryOperator (\x y -> x {multiMatchQueryOperator = y})

multiMatchQueryZeroTermsLens :: Lens' MultiMatchQuery (Maybe ZeroTermsQuery)
multiMatchQueryZeroTermsLens = lens multiMatchQueryZeroTerms (\x y -> x {multiMatchQueryZeroTerms = y})

multiMatchQueryTiebreakerLens :: Lens' MultiMatchQuery (Maybe Tiebreaker)
multiMatchQueryTiebreakerLens = lens multiMatchQueryTiebreaker (\x y -> x {multiMatchQueryTiebreaker = y})

multiMatchQueryTypeLens :: Lens' MultiMatchQuery (Maybe MultiMatchQueryType)
multiMatchQueryTypeLens = lens multiMatchQueryType (\x y -> x {multiMatchQueryType = y})

multiMatchQueryCutoffFrequencyLens :: Lens' MultiMatchQuery (Maybe CutoffFrequency)
multiMatchQueryCutoffFrequencyLens = lens multiMatchQueryCutoffFrequency (\x y -> x {multiMatchQueryCutoffFrequency = y})

multiMatchQueryAnalyzerLens :: Lens' MultiMatchQuery (Maybe Analyzer)
multiMatchQueryAnalyzerLens = lens multiMatchQueryAnalyzer (\x y -> x {multiMatchQueryAnalyzer = y})

multiMatchQueryMaxExpansionsLens :: Lens' MultiMatchQuery (Maybe MaxExpansions)
multiMatchQueryMaxExpansionsLens = lens multiMatchQueryMaxExpansions (\x y -> x {multiMatchQueryMaxExpansions = y})

multiMatchQueryLenientLens :: Lens' MultiMatchQuery (Maybe Lenient)
multiMatchQueryLenientLens = lens multiMatchQueryLenient (\x y -> x {multiMatchQueryLenient = y})

-- | Optional parameters for multi_match. Kept separate so the original
-- positional constructor and its wire representation remain compatible.
--
-- @since 1.1.0.0
data MultiMatchOptions = MultiMatchOptions
  { -- | @fuzziness@, e.g. 'FuzzinessAuto'.
    mmFuzziness :: Maybe Fuzziness,
    -- | @prefix_length@.
    mmPrefixLength :: Maybe PrefixLength,
    -- | @fuzzy_transpositions@.
    mmFuzzyTranspositions :: Maybe Bool,
    -- | @boost@.
    mmBoost :: Maybe Boost
  }
  deriving stock (Eq, Show)

-- | Every option 'Nothing'.
--
-- @since 1.1.0.0
defaultMultiMatchOptions :: MultiMatchOptions
defaultMultiMatchOptions = MultiMatchOptions Nothing Nothing Nothing Nothing

-- | @since 1.1.0.0
mmFuzzinessLens :: Lens' MultiMatchOptions (Maybe Fuzziness)
mmFuzzinessLens = lens mmFuzziness (\x y -> x {mmFuzziness = y})

-- | @since 1.1.0.0
mmPrefixLengthLens :: Lens' MultiMatchOptions (Maybe PrefixLength)
mmPrefixLengthLens = lens mmPrefixLength (\x y -> x {mmPrefixLength = y})

-- | @since 1.1.0.0
mmFuzzyTranspositionsLens :: Lens' MultiMatchOptions (Maybe Bool)
mmFuzzyTranspositionsLens = lens mmFuzzyTranspositions (\x y -> x {mmFuzzyTranspositions = y})

-- | @since 1.1.0.0
mmBoostLens :: Lens' MultiMatchOptions (Maybe Boost)
mmBoostLens = lens mmBoost (\x y -> x {mmBoost = y})

instance ToJSON MultiMatchQuery where
  toJSON = multiMatchWith defaultMultiMatchOptions

-- | Encode a multi_match clause with optional fuzzy matching or boosting.
-- Keys are only added on encoding; 'FromJSON' 'MultiMatchQuery' ignores
-- @fuzziness@, @prefix_length@, @fuzzy_transpositions@ and @boost@, so
-- decoding an encoded value yields the base 'MultiMatchQuery'.
--
-- @since 1.1.0.0
multiMatchWith :: MultiMatchOptions -> MultiMatchQuery -> Value
multiMatchWith
  opts
  ( MultiMatchQuery
      fields
      (QueryString query)
      boolOp
      ztQ
      tb
      mmqt
      cf
      analyzer
      maxEx
      lenient
    ) =
    object ["multi_match" .= omitNulls base]
    where
      base =
        [ "fields" .= fmap toJSON fields,
          "query" .= query,
          "operator" .= boolOp,
          "zero_terms_query" .= ztQ,
          "tie_breaker" .= tb,
          "type" .= mmqt,
          "cutoff_frequency" .= cf,
          "analyzer" .= analyzer,
          "max_expansions" .= maxEx,
          "lenient" .= lenient,
          "fuzziness" .= mmFuzziness opts,
          "prefix_length" .= mmPrefixLength opts,
          "fuzzy_transpositions" .= mmFuzzyTranspositions opts,
          "boost" .= mmBoost opts
        ]

instance FromJSON MultiMatchQuery where
  parseJSON = withObject "MultiMatchQuery" parse
    where
      parse raw = do
        o <- raw .: "multi_match"
        MultiMatchQuery
          <$> o .:? "fields" .!= []
          <*> o .: "query"
          <*> o .:? "operator"
          <*> o .:? "zero_terms_query"
          <*> o .:? "tie_breaker"
          <*> o .:? "type"
          <*> o .:? "cutoff_frequency"
          <*> o .:? "analyzer"
          <*> o .:? "max_expansions"
          <*> o .:? "lenient"

-- | 'mkMultiMatchQuery' is a convenience function that defaults the less common parameters,
--   enabling you to provide only the list of 'FieldName's and 'QueryString' to
--   make a 'MultiMatchQuery'.
mkMultiMatchQuery :: [FieldName] -> QueryString -> MultiMatchQuery
mkMultiMatchQuery matchFields query =
  MultiMatchQuery
    matchFields
    query
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing

data MultiMatchQueryType
  = MultiMatchBestFields
  | MultiMatchMostFields
  | MultiMatchCrossFields
  | MultiMatchPhrase
  | MultiMatchPhrasePrefix
  | -- | @bool_prefix@.
    --
    -- @since 1.1.0.0
    MultiMatchBoolPrefix
  deriving stock (Eq, Show, Generic)

instance ToJSON MultiMatchQueryType where
  toJSON MultiMatchBestFields = "best_fields"
  toJSON MultiMatchMostFields = "most_fields"
  toJSON MultiMatchCrossFields = "cross_fields"
  toJSON MultiMatchPhrase = "phrase"
  toJSON MultiMatchPhrasePrefix = "phrase_prefix"
  toJSON MultiMatchBoolPrefix = "bool_prefix"

instance FromJSON MultiMatchQueryType where
  parseJSON = withText "MultiMatchPhrasePrefix" parse
    where
      parse "best_fields" = pure MultiMatchBestFields
      parse "most_fields" = pure MultiMatchMostFields
      parse "cross_fields" = pure MultiMatchCrossFields
      parse "phrase" = pure MultiMatchPhrase
      parse "phrase_prefix" = pure MultiMatchPhrasePrefix
      parse "bool_prefix" = pure MultiMatchBoolPrefix
      parse t = fail ("Unexpected MultiMatchPhrasePrefix: " <> show t)
