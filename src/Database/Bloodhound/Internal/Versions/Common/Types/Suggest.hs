{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Suggest where

import qualified Data.Aeson.KeyMap as X
import qualified Data.Map.Strict as Map
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Query, TemplateQueryKeyValuePairs)
import Database.Bloodhound.Internal.Versions.Common.Types.Query.Commons (Fuzziness)
import GHC.Generics

data Suggest = Suggest
  { suggestText :: Text,
    suggestName :: Text,
    suggestType :: SuggestType
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Suggest where
  toJSON Suggest {..} =
    object
      [ "text" .= suggestText,
        fromText suggestName .= suggestType
      ]

instance FromJSON Suggest where
  parseJSON (Object o) = do
    suggestText' <- o .: "text"
    let dropTextList =
          X.toList $
            X.filterWithKey (\x _ -> x /= "text") o
    suggestName' <-
      case dropTextList of
        [(x, _)] -> return x
        _ -> fail "error parsing Suggest field name"
    suggestType' <- o .: suggestName'
    return $ Suggest suggestText' (toText suggestName') suggestType'
  parseJSON x = typeMismatch "Suggest" x

suggestTextLens :: Lens' Suggest Text
suggestTextLens = lens suggestText (\x y -> x {suggestText = y})

suggestNameLens :: Lens' Suggest Text
suggestNameLens = lens suggestName (\x y -> x {suggestName = y})

suggestTypeLens :: Lens' Suggest SuggestType
suggestTypeLens = lens suggestType (\x y -> x {suggestType = y})

-- | The suggester body of a 'Suggest' request. Each constructor wraps
-- a typed record for one of the suggesters documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-suggesters.html ES search-suggesters>
-- (and identically by OpenSearch). On the wire each variant renders as
-- a single-key object whose key names the suggester (@"phrase"@,
-- @"term"@, @"completion"@); the wrapping 'Suggest' places that object
-- under the user-chosen suggestion name. See the individual suggester
-- types for the field semantics.
data SuggestType
  = SuggestTypePhraseSuggester PhraseSuggester
  | SuggestTypeTermSuggester TermSuggester
  | SuggestTypeCompletionSuggester CompletionSuggester
  | -- | 'SuggestTypeContextSuggester' is a documentation-flavoured wrapper
    -- around 'CompletionSuggester'. The ES \"context suggester\"
    -- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/suggester-context.html>)
    -- is not a separate wire endpoint: it is a completion suggester that
    -- carries @contexts@ filters. This constructor therefore serialises
    -- identically to 'SuggestTypeCompletionSuggester' (as
    -- @{"completion": ...}@), and decoding a completion-shaped body always
    -- yields 'SuggestTypeCompletionSuggester'. The constructor exists so
    -- callers can signal intent at construction time; the wrapped
    -- 'CompletionSuggester' should carry a non-empty
    -- 'completionSuggesterContexts' field.
    SuggestTypeContextSuggester ContextSuggester
  | -- | Escape hatch for suggester types not yet modelled here, or for
    -- undocumented\/future variants the server emits. The 'Text' is the
    -- tag rendered as the object key and the 'Value' is the suggester body
    -- preserved verbatim. 'FromJSON' produces this constructor for any
    -- single-key object whose key is not @phrase@, @term@, or @completion@.
    --
    -- Two caveats: (1) constructing @'SuggestTypeCustom' \"phrase\" v@ (or
    -- any reserved tag) does /not/ round-trip — 'FromJSON' routes it
    -- back through the typed 'PhraseSuggester' parser; use a
    -- non-reserved tag. (2) Round-trip is semantically lossless ('Eq' on
    -- 'Value' is preserved via @decode . encode == id@); byte-identical
    -- re-emission is /not/ guaranteed for multi-key bodies, which aeson
    -- reorders through its hash-ordered 'Data.Aeson.KeyMap.KeyMap'.
    SuggestTypeCustom Text Value
  deriving stock (Eq, Show, Generic)

instance ToJSON SuggestType where
  toJSON (SuggestTypePhraseSuggester x) =
    object ["phrase" .= x]
  toJSON (SuggestTypeTermSuggester x) =
    object ["term" .= x]
  toJSON (SuggestTypeCompletionSuggester x) =
    object ["completion" .= x]
  toJSON (SuggestTypeContextSuggester (ContextSuggester x)) =
    -- The context suggester is wire-identical to a completion
    -- suggester (it /is/ a completion suggester carrying contexts);
    -- emit the @completion@ tag so the server accepts the request.
    object ["completion" .= x]
  toJSON (SuggestTypeCustom tag x) =
    object [fromText tag .= x]

instance FromJSON SuggestType where
  parseJSON = withObject "SuggestType" parse
    where
      parse o =
        case X.toList o of
          [(k, v)] -> dispatch (toText k) v
          _ -> fail "SuggestType must be a single-key object naming the suggester"
      dispatch "phrase" v = SuggestTypePhraseSuggester <$> parseJSON v
      dispatch "term" v = SuggestTypeTermSuggester <$> parseJSON v
      dispatch "completion" v = SuggestTypeCompletionSuggester <$> parseJSON v
      -- @"context"@ is not a real wire tag (the context suggester
      -- serialises as @"completion"@); any other tag is surfaced as
      -- 'SuggestTypeCustom' so unknown\/future suggester types
      -- round-trip losslessly.
      dispatch tag v = pure (SuggestTypeCustom tag v)

data PhraseSuggester = PhraseSuggester
  { phraseSuggesterField :: FieldName,
    phraseSuggesterGramSize :: Maybe Int,
    phraseSuggesterRealWordErrorLikelihood :: Maybe Int,
    phraseSuggesterConfidence :: Maybe Int,
    phraseSuggesterMaxErrors :: Maybe Int,
    phraseSuggesterSeparator :: Maybe Text,
    phraseSuggesterSize :: Maybe Size,
    phraseSuggesterAnalyzer :: Maybe Analyzer,
    phraseSuggesterShardSize :: Maybe Int,
    phraseSuggesterHighlight :: Maybe PhraseSuggesterHighlighter,
    phraseSuggesterCollate :: Maybe PhraseSuggesterCollate,
    phraseSuggesterCandidateGenerators :: [DirectGenerators]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PhraseSuggester where
  toJSON PhraseSuggester {..} =
    omitNulls
      [ "field" .= phraseSuggesterField,
        "gram_size" .= phraseSuggesterGramSize,
        "real_word_error_likelihood"
          .= phraseSuggesterRealWordErrorLikelihood,
        "confidence" .= phraseSuggesterConfidence,
        "max_errors" .= phraseSuggesterMaxErrors,
        "separator" .= phraseSuggesterSeparator,
        "size" .= phraseSuggesterSize,
        "analyzer" .= phraseSuggesterAnalyzer,
        "shard_size" .= phraseSuggesterShardSize,
        "highlight" .= phraseSuggesterHighlight,
        "collate" .= phraseSuggesterCollate,
        "direct_generator"
          .= phraseSuggesterCandidateGenerators
      ]

instance FromJSON PhraseSuggester where
  parseJSON = withObject "PhraseSuggester" parse
    where
      parse o =
        PhraseSuggester
          <$> o .: "field"
          <*> o .:? "gram_size"
          <*> o .:? "real_word_error_likelihood"
          <*> o .:? "confidence"
          <*> o .:? "max_errors"
          <*> o .:? "separator"
          <*> o .:? "size"
          <*> o .:? "analyzer"
          <*> o .:? "shard_size"
          <*> o .:? "highlight"
          <*> o .:? "collate"
          <*> o .:? "direct_generator" .!= []

suggestTypePhraseSuggesterLens :: Lens' SuggestType PhraseSuggester
suggestTypePhraseSuggesterLens = lens (\(SuggestTypePhraseSuggester x) -> x) (const SuggestTypePhraseSuggester)

suggestTypeTermSuggesterLens :: Lens' SuggestType TermSuggester
suggestTypeTermSuggesterLens = lens (\(SuggestTypeTermSuggester x) -> x) (const SuggestTypeTermSuggester)

suggestTypeCompletionSuggesterLens :: Lens' SuggestType CompletionSuggester
suggestTypeCompletionSuggesterLens = lens (\(SuggestTypeCompletionSuggester x) -> x) (const SuggestTypeCompletionSuggester)

suggestTypeContextSuggesterLens :: Lens' SuggestType ContextSuggester
suggestTypeContextSuggesterLens = lens (\(SuggestTypeContextSuggester x) -> x) (const SuggestTypeContextSuggester)

mkPhraseSuggester :: FieldName -> PhraseSuggester
mkPhraseSuggester fName =
  PhraseSuggester
    fName
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    []

phraseSuggesterFieldLens :: Lens' PhraseSuggester FieldName
phraseSuggesterFieldLens = lens phraseSuggesterField (\x y -> x {phraseSuggesterField = y})

phraseSuggesterGramSizeLens :: Lens' PhraseSuggester (Maybe Int)
phraseSuggesterGramSizeLens = lens phraseSuggesterGramSize (\x y -> x {phraseSuggesterGramSize = y})

phraseSuggesterRealWordErrorLikelihoodLens :: Lens' PhraseSuggester (Maybe Int)
phraseSuggesterRealWordErrorLikelihoodLens = lens phraseSuggesterRealWordErrorLikelihood (\x y -> x {phraseSuggesterRealWordErrorLikelihood = y})

phraseSuggesterConfidenceLens :: Lens' PhraseSuggester (Maybe Int)
phraseSuggesterConfidenceLens = lens phraseSuggesterConfidence (\x y -> x {phraseSuggesterConfidence = y})

phraseSuggesterMaxErrorsLens :: Lens' PhraseSuggester (Maybe Int)
phraseSuggesterMaxErrorsLens = lens phraseSuggesterMaxErrors (\x y -> x {phraseSuggesterMaxErrors = y})

phraseSuggesterSeparatorLens :: Lens' PhraseSuggester (Maybe Text)
phraseSuggesterSeparatorLens = lens phraseSuggesterSeparator (\x y -> x {phraseSuggesterSeparator = y})

phraseSuggesterSizeLens :: Lens' PhraseSuggester (Maybe Size)
phraseSuggesterSizeLens = lens phraseSuggesterSize (\x y -> x {phraseSuggesterSize = y})

phraseSuggesterAnalyzerLens :: Lens' PhraseSuggester (Maybe Analyzer)
phraseSuggesterAnalyzerLens = lens phraseSuggesterAnalyzer (\x y -> x {phraseSuggesterAnalyzer = y})

phraseSuggesterShardSizeLens :: Lens' PhraseSuggester (Maybe Int)
phraseSuggesterShardSizeLens = lens phraseSuggesterShardSize (\x y -> x {phraseSuggesterShardSize = y})

phraseSuggesterHighlightLens :: Lens' PhraseSuggester (Maybe PhraseSuggesterHighlighter)
phraseSuggesterHighlightLens = lens phraseSuggesterHighlight (\x y -> x {phraseSuggesterHighlight = y})

phraseSuggesterCollateLens :: Lens' PhraseSuggester (Maybe PhraseSuggesterCollate)
phraseSuggesterCollateLens = lens phraseSuggesterCollate (\x y -> x {phraseSuggesterCollate = y})

phraseSuggesterCandidateGeneratorsLens :: Lens' PhraseSuggester [DirectGenerators]
phraseSuggesterCandidateGeneratorsLens = lens phraseSuggesterCandidateGenerators (\x y -> x {phraseSuggesterCandidateGenerators = y})

data PhraseSuggesterHighlighter = PhraseSuggesterHighlighter
  { phraseSuggesterHighlighterPreTag :: Text,
    phraseSuggesterHighlighterPostTag :: Text
  }
  deriving stock (Eq, Show, Generic)

phraseSuggesterHighlighterPreTagLens :: Lens' PhraseSuggesterHighlighter Text
phraseSuggesterHighlighterPreTagLens = lens phraseSuggesterHighlighterPreTag (\x y -> x {phraseSuggesterHighlighterPreTag = y})

phraseSuggesterHighlighterPostTagLens :: Lens' PhraseSuggesterHighlighter Text
phraseSuggesterHighlighterPostTagLens = lens phraseSuggesterHighlighterPostTag (\x y -> x {phraseSuggesterHighlighterPostTag = y})

instance ToJSON PhraseSuggesterHighlighter where
  toJSON PhraseSuggesterHighlighter {..} =
    object
      [ "pre_tag" .= phraseSuggesterHighlighterPreTag,
        "post_tag" .= phraseSuggesterHighlighterPostTag
      ]

instance FromJSON PhraseSuggesterHighlighter where
  parseJSON = withObject "PhraseSuggesterHighlighter" parse
    where
      parse o =
        PhraseSuggesterHighlighter
          <$> o .: "pre_tag"
          <*> o .: "post_tag"

data PhraseSuggesterCollate = PhraseSuggesterCollate
  { phraseSuggesterCollateTemplateQuery :: Query,
    phraseSuggesterCollateParams :: TemplateQueryKeyValuePairs,
    phraseSuggesterCollatePrune :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PhraseSuggesterCollate where
  toJSON PhraseSuggesterCollate {..} =
    object
      [ "query"
          .= object
            [ "source" .= phraseSuggesterCollateTemplateQuery
            ],
        "params" .= phraseSuggesterCollateParams,
        "prune" .= phraseSuggesterCollatePrune
      ]

instance FromJSON PhraseSuggesterCollate where
  parseJSON (Object o) = do
    query' <- o .: "query"
    inline' <- query' .: "source"
    params' <- o .: "params"
    prune' <- o .:? "prune" .!= False
    return $ PhraseSuggesterCollate inline' params' prune'
  parseJSON x = typeMismatch "PhraseSuggesterCollate" x

phraseSuggesterCollateTemplateQueryLens :: Lens' PhraseSuggesterCollate Query
phraseSuggesterCollateTemplateQueryLens = lens phraseSuggesterCollateTemplateQuery (\x y -> x {phraseSuggesterCollateTemplateQuery = y})

phraseSuggesterCollateParamsLens :: Lens' PhraseSuggesterCollate TemplateQueryKeyValuePairs
phraseSuggesterCollateParamsLens = lens phraseSuggesterCollateParams (\x y -> x {phraseSuggesterCollateParams = y})

phraseSuggesterCollatePruneLens :: Lens' PhraseSuggesterCollate Bool
phraseSuggesterCollatePruneLens = lens phraseSuggesterCollatePrune (\x y -> x {phraseSuggesterCollatePrune = y})

-- ----------------------------------------------------------------------
-- Term suggester
-- ----------------------------------------------------------------------

-- | Sort order for the term suggester's candidate ranking, rendered as
-- @score@ (the server default; rank by similarity) or @frequency@ (rank
-- by document frequency first, then similarity). See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/suggester-term.html>.
data TermSuggesterSort
  = TermSuggesterSortScore
  | TermSuggesterSortFrequency
  deriving stock (Eq, Show, Generic)

instance ToJSON TermSuggesterSort where
  toJSON TermSuggesterSortScore = "score"
  toJSON TermSuggesterSortFrequency = "frequency"

instance FromJSON TermSuggesterSort where
  parseJSON = withText "TermSuggesterSort" parse
    where
      parse "score" = pure TermSuggesterSortScore
      parse "frequency" = pure TermSuggesterSortFrequency
      parse s = fail ("Unexpected TermSuggesterSort: " <> show s)

-- | String-distance algorithm the term suggester uses to rank
-- candidates, rendered verbatim as the @string_distance@ value.
-- @internal@ (the default) is Lucene's built-in Levenshtein; the others
-- trade accuracy for performance.
data TermSuggesterStringDistance
  = TermSuggesterStringDistanceInternal
  | TermSuggesterStringDistanceDamerauLevenshtein
  | TermSuggesterStringDistanceLevenshtein
  | TermSuggesterStringDistanceJaroWinkler
  | TermSuggesterStringDistanceNgram
  deriving stock (Eq, Show, Generic)

instance ToJSON TermSuggesterStringDistance where
  toJSON TermSuggesterStringDistanceInternal = "internal"
  toJSON TermSuggesterStringDistanceDamerauLevenshtein = "damerau_levenshtein"
  toJSON TermSuggesterStringDistanceLevenshtein = "levenshtein"
  toJSON TermSuggesterStringDistanceJaroWinkler = "jarowinkler"
  toJSON TermSuggesterStringDistanceNgram = "ngram"

instance FromJSON TermSuggesterStringDistance where
  parseJSON = withText "TermSuggesterStringDistance" parse
    where
      parse "internal" = pure TermSuggesterStringDistanceInternal
      parse "damerau_levenshtein" = pure TermSuggesterStringDistanceDamerauLevenshtein
      parse "levenshtein" = pure TermSuggesterStringDistanceLevenshtein
      parse "jarowinkler" = pure TermSuggesterStringDistanceJaroWinkler
      parse "ngram" = pure TermSuggesterStringDistanceNgram
      parse s = fail ("Unexpected TermSuggesterStringDistance: " <> show s)

-- | The @term@ suggester, the simplest of the four documented suggester
-- types. It offers term-level corrections for a single field based on
-- edit distance. The field set mirrors
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/suggester-term.html the ES docs>
-- and is identical in OpenSearch. Many fields overlap with
-- 'DirectGenerators' (the per-candidate body of a phrase suggester's
-- @direct_generator@); they are repeated here because the term
-- suggester carries them at the top level of its own body, plus the
-- @sort@ and @string_distance@ knobs that are not legal inside a
-- @direct_generator@.
data TermSuggester = TermSuggester
  { termSuggesterField :: FieldName,
    termSuggesterAnalyzer :: Maybe Analyzer,
    termSuggesterSize :: Maybe Int,
    termSuggesterSort :: Maybe TermSuggesterSort,
    -- | @suggest_mode@ controls suggestion inclusion for terms present
    -- in the source. Defaults to @missing@ server-side. The field is
    -- non-'Maybe' (and therefore always emitted, like
    -- 'directGeneratorSuggestMode' on 'DirectGenerators'); on decode,
    -- however, it /intentionally diverges/ from 'DirectGenerators' by
    -- defaulting a missing field to 'DirectGeneratorSuggestModeMissing'
    -- rather than rejecting the body, so a minimal
    -- @{"term":{"field":"x"}}@ decodes successfully.
    termSuggesterSuggestMode :: DirectGeneratorSuggestModeTypes,
    termSuggesterMaxEdits :: Maybe Double,
    termSuggesterPrefixLength :: Maybe Int,
    termSuggesterMinWordLength :: Maybe Int,
    termSuggesterMaxInspections :: Maybe Int,
    termSuggesterMinDocFreq :: Maybe Double,
    termSuggesterMaxTermFreq :: Maybe Double,
    termSuggesterStringDistance :: Maybe TermSuggesterStringDistance,
    termSuggesterPreFilter :: Maybe Text,
    termSuggesterPostFilter :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON TermSuggester where
  toJSON TermSuggester {..} =
    omitNulls
      [ "field" .= termSuggesterField,
        "analyzer" .= termSuggesterAnalyzer,
        "size" .= termSuggesterSize,
        "sort" .= termSuggesterSort,
        "suggest_mode" .= termSuggesterSuggestMode,
        "max_edits" .= termSuggesterMaxEdits,
        "prefix_length" .= termSuggesterPrefixLength,
        "min_word_length" .= termSuggesterMinWordLength,
        "max_inspections" .= termSuggesterMaxInspections,
        "min_doc_freq" .= termSuggesterMinDocFreq,
        "max_term_freq" .= termSuggesterMaxTermFreq,
        "string_distance" .= termSuggesterStringDistance,
        "pre_filter" .= termSuggesterPreFilter,
        "post_filter" .= termSuggesterPostFilter
      ]

instance FromJSON TermSuggester where
  parseJSON = withObject "TermSuggester" parse
    where
      parse o =
        TermSuggester
          <$> o .: "field"
          <*> o .:? "analyzer"
          <*> o .:? "size"
          <*> o .:? "sort"
          <*> o .:? "suggest_mode" .!= DirectGeneratorSuggestModeMissing
          <*> o .:? "max_edits"
          <*> o .:? "prefix_length"
          <*> o .:? "min_word_length"
          <*> o .:? "max_inspections"
          <*> o .:? "min_doc_freq"
          <*> o .:? "max_term_freq"
          <*> o .:? "string_distance"
          <*> o .:? "pre_filter"
          <*> o .:? "post_filter"

-- | Minimal 'TermSuggester' targeting a field with every tuning knob
-- at its server default (only @field@ is required by the docs).
mkTermSuggester :: FieldName -> TermSuggester
mkTermSuggester fName =
  TermSuggester
    { termSuggesterField = fName,
      termSuggesterAnalyzer = Nothing,
      termSuggesterSize = Nothing,
      termSuggesterSort = Nothing,
      termSuggesterSuggestMode = DirectGeneratorSuggestModeMissing,
      termSuggesterMaxEdits = Nothing,
      termSuggesterPrefixLength = Nothing,
      termSuggesterMinWordLength = Nothing,
      termSuggesterMaxInspections = Nothing,
      termSuggesterMinDocFreq = Nothing,
      termSuggesterMaxTermFreq = Nothing,
      termSuggesterStringDistance = Nothing,
      termSuggesterPreFilter = Nothing,
      termSuggesterPostFilter = Nothing
    }

termSuggesterFieldLens :: Lens' TermSuggester FieldName
termSuggesterFieldLens = lens termSuggesterField (\x y -> x {termSuggesterField = y})

termSuggesterAnalyzerLens :: Lens' TermSuggester (Maybe Analyzer)
termSuggesterAnalyzerLens = lens termSuggesterAnalyzer (\x y -> x {termSuggesterAnalyzer = y})

termSuggesterSizeLens :: Lens' TermSuggester (Maybe Int)
termSuggesterSizeLens = lens termSuggesterSize (\x y -> x {termSuggesterSize = y})

termSuggesterSortLens :: Lens' TermSuggester (Maybe TermSuggesterSort)
termSuggesterSortLens = lens termSuggesterSort (\x y -> x {termSuggesterSort = y})

termSuggesterSuggestModeLens :: Lens' TermSuggester DirectGeneratorSuggestModeTypes
termSuggesterSuggestModeLens = lens termSuggesterSuggestMode (\x y -> x {termSuggesterSuggestMode = y})

termSuggesterMaxEditsLens :: Lens' TermSuggester (Maybe Double)
termSuggesterMaxEditsLens = lens termSuggesterMaxEdits (\x y -> x {termSuggesterMaxEdits = y})

termSuggesterPrefixLengthLens :: Lens' TermSuggester (Maybe Int)
termSuggesterPrefixLengthLens = lens termSuggesterPrefixLength (\x y -> x {termSuggesterPrefixLength = y})

termSuggesterMinWordLengthLens :: Lens' TermSuggester (Maybe Int)
termSuggesterMinWordLengthLens = lens termSuggesterMinWordLength (\x y -> x {termSuggesterMinWordLength = y})

termSuggesterMaxInspectionsLens :: Lens' TermSuggester (Maybe Int)
termSuggesterMaxInspectionsLens = lens termSuggesterMaxInspections (\x y -> x {termSuggesterMaxInspections = y})

termSuggesterMinDocFreqLens :: Lens' TermSuggester (Maybe Double)
termSuggesterMinDocFreqLens = lens termSuggesterMinDocFreq (\x y -> x {termSuggesterMinDocFreq = y})

termSuggesterMaxTermFreqLens :: Lens' TermSuggester (Maybe Double)
termSuggesterMaxTermFreqLens = lens termSuggesterMaxTermFreq (\x y -> x {termSuggesterMaxTermFreq = y})

termSuggesterStringDistanceLens :: Lens' TermSuggester (Maybe TermSuggesterStringDistance)
termSuggesterStringDistanceLens = lens termSuggesterStringDistance (\x y -> x {termSuggesterStringDistance = y})

termSuggesterPreFilterLens :: Lens' TermSuggester (Maybe Text)
termSuggesterPreFilterLens = lens termSuggesterPreFilter (\x y -> x {termSuggesterPreFilter = y})

termSuggesterPostFilterLens :: Lens' TermSuggester (Maybe Text)
termSuggesterPostFilterLens = lens termSuggesterPostFilter (\x y -> x {termSuggesterPostFilter = y})

-- ----------------------------------------------------------------------
-- Completion suggester
-- ----------------------------------------------------------------------

-- | A single filter value inside a completion suggester's @contexts@
-- map. ES supports two context flavours — @category@ (string) and
-- @geo@ — but on the wire a bare value is always a JSON string (the
-- server interprets it according to the field's context definition) and
-- a boosted value is always the object form below. The lat\/lon object
-- form for geo contexts is not modelled here; track as a follow-up if a
-- caller needs it, or fall through to 'SuggestTypeCustom'.
data ContextQueryValue
  = -- | Bare value (a category string or a geohash), rendered as a JSON
    -- string. Decoding a bare JSON string always yields this
    -- constructor; the category\/geo distinction is server-side.
    ContextQueryValueText Text
  | -- | Boosted value: @{"context": <text>, "boost": <n>}@.
    ContextQueryValueBoosted Text Int
  deriving stock (Eq, Show, Generic)

instance ToJSON ContextQueryValue where
  toJSON (ContextQueryValueText t) = toJSON t
  toJSON (ContextQueryValueBoosted t b) = object ["context" .= t, "boost" .= b]

instance FromJSON ContextQueryValue where
  parseJSON (String t) = pure (ContextQueryValueText t)
  parseJSON v =
    -- @boost@ is optional on the wire (it defaults to @1@ server-side),
    -- so a bare @{"context": "x"}@ is accepted for interop with
    -- externally-supplied bodies. Re-encoding always emits @boost@
    -- explicitly, which round-trips because the decoded
    -- 'ContextQueryValueBoosted' carries the defaulted value.
    withObject
      "ContextQueryValue"
      (\o -> ContextQueryValueBoosted <$> o .: "context" <*> o .:? "boost" .!= 1)
      v

-- | Fuzzy sub-block of a completion suggester. Rendered as the
-- @fuzzy@ object. Every field is optional; a record of all-@Nothing@
-- fields renders as @{}@, which the server treats identically to
-- @true@. Use 'Fuzziness' (re-exported from the query layer) for the
-- @fuzziness@ knob.
data CompletionSuggesterFuzzy = CompletionSuggesterFuzzy
  { completionSuggesterFuzzyFuzziness :: Maybe Fuzziness,
    completionSuggesterFuzzyTranspositions :: Maybe Bool,
    completionSuggesterFuzzyMinLength :: Maybe Int,
    completionSuggesterFuzzyPrefixLength :: Maybe Int,
    completionSuggesterFuzzyUnicodeAware :: Maybe Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CompletionSuggesterFuzzy where
  toJSON CompletionSuggesterFuzzy {..} =
    omitNulls
      [ "fuzziness" .= completionSuggesterFuzzyFuzziness,
        "transpositions" .= completionSuggesterFuzzyTranspositions,
        "min_length" .= completionSuggesterFuzzyMinLength,
        "prefix_length" .= completionSuggesterFuzzyPrefixLength,
        "unicode_aware" .= completionSuggesterFuzzyUnicodeAware
      ]

instance FromJSON CompletionSuggesterFuzzy where
  parseJSON = withObject "CompletionSuggesterFuzzy" parse
    where
      parse o =
        CompletionSuggesterFuzzy
          <$> o .:? "fuzziness"
          <*> o .:? "transpositions"
          <*> o .:? "min_length"
          <*> o .:? "prefix_length"
          <*> o .:? "unicode_aware"

completionSuggesterFuzzyFuzzinessLens :: Lens' CompletionSuggesterFuzzy (Maybe Fuzziness)
completionSuggesterFuzzyFuzzinessLens = lens completionSuggesterFuzzyFuzziness (\x y -> x {completionSuggesterFuzzyFuzziness = y})

completionSuggesterFuzzyTranspositionsLens :: Lens' CompletionSuggesterFuzzy (Maybe Bool)
completionSuggesterFuzzyTranspositionsLens = lens completionSuggesterFuzzyTranspositions (\x y -> x {completionSuggesterFuzzyTranspositions = y})

completionSuggesterFuzzyMinLengthLens :: Lens' CompletionSuggesterFuzzy (Maybe Int)
completionSuggesterFuzzyMinLengthLens = lens completionSuggesterFuzzyMinLength (\x y -> x {completionSuggesterFuzzyMinLength = y})

completionSuggesterFuzzyPrefixLengthLens :: Lens' CompletionSuggesterFuzzy (Maybe Int)
completionSuggesterFuzzyPrefixLengthLens = lens completionSuggesterFuzzyPrefixLength (\x y -> x {completionSuggesterFuzzyPrefixLength = y})

completionSuggesterFuzzyUnicodeAwareLens :: Lens' CompletionSuggesterFuzzy (Maybe Bool)
completionSuggesterFuzzyUnicodeAwareLens = lens completionSuggesterFuzzyUnicodeAware (\x y -> x {completionSuggesterFuzzyUnicodeAware = y})

-- | The @completion@ suggester, an auto-complete style suggester backed
-- by an in-memory FST. Field set mirrors
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/suggester-completion.html the ES docs>.
-- The @contexts@ field carries the context filters used by the sibling
-- \"context suggester\" — modelled here (rather than as a separate wire
-- shape) because the two are wire-identical apart from intent. See
-- 'SuggestTypeContextSuggester' for the intent-signalling wrapper.
--
-- @contexts@ is a 'Map.Map' (not an association list) because the wire
-- shape is a JSON object, whose key order is unordered; using 'Map.Map'
-- gives order-independent equality, so @decode . encode == id@ holds
-- irrespective of how aeson orders object keys through its hash-ordered
-- 'Data.Aeson.KeyMap.KeyMap' on the wire.
data CompletionSuggester = CompletionSuggester
  { completionSuggesterField :: FieldName,
    completionSuggesterAnalyzer :: Maybe Analyzer,
    completionSuggesterSize :: Maybe Int,
    completionSuggesterSkipDuplicates :: Maybe Bool,
    completionSuggesterFuzzy :: Maybe CompletionSuggesterFuzzy,
    -- | Optional @contexts@ filters: a map from context name to a
    -- non-empty list of filter values. 'Nothing' renders no @contexts@
    -- field; an empty map renders @"contexts": {}@. The two are
    -- distinguished on the wire so the value round-trips.
    completionSuggesterContexts :: Maybe (Map.Map Text (NonEmpty ContextQueryValue))
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CompletionSuggester where
  toJSON CompletionSuggester {..} =
    omitNulls
      [ "field" .= completionSuggesterField,
        "analyzer" .= completionSuggesterAnalyzer,
        "size" .= completionSuggesterSize,
        "skip_duplicates" .= completionSuggesterSkipDuplicates,
        "fuzzy" .= completionSuggesterFuzzy,
        -- @Nothing@ renders as @null@ (elided by 'omitNulls'); @Just m@
        -- renders as the @contexts@ object via aeson's 'Map' instance.
        -- An empty map renders as @"contexts": {}@, which decodes back
        -- to @Just mempty@, preserving the @Nothing@ / @Just mempty@
        -- distinction required for round-trip.
        "contexts" .= completionSuggesterContexts
      ]

instance FromJSON CompletionSuggester where
  parseJSON = withObject "CompletionSuggester" parse
    where
      parse o =
        CompletionSuggester
          <$> o .: "field"
          <*> o .:? "analyzer"
          <*> o .:? "size"
          <*> o .:? "skip_duplicates"
          <*> o .:? "fuzzy"
          <*> o .:? "contexts"

-- | Minimal 'CompletionSuggester' targeting a field with every optional
-- knob at its server default.
mkCompletionSuggester :: FieldName -> CompletionSuggester
mkCompletionSuggester fName =
  CompletionSuggester
    { completionSuggesterField = fName,
      completionSuggesterAnalyzer = Nothing,
      completionSuggesterSize = Nothing,
      completionSuggesterSkipDuplicates = Nothing,
      completionSuggesterFuzzy = Nothing,
      completionSuggesterContexts = Nothing
    }

completionSuggesterFieldLens :: Lens' CompletionSuggester FieldName
completionSuggesterFieldLens = lens completionSuggesterField (\x y -> x {completionSuggesterField = y})

completionSuggesterAnalyzerLens :: Lens' CompletionSuggester (Maybe Analyzer)
completionSuggesterAnalyzerLens = lens completionSuggesterAnalyzer (\x y -> x {completionSuggesterAnalyzer = y})

completionSuggesterSizeLens :: Lens' CompletionSuggester (Maybe Int)
completionSuggesterSizeLens = lens completionSuggesterSize (\x y -> x {completionSuggesterSize = y})

completionSuggesterSkipDuplicatesLens :: Lens' CompletionSuggester (Maybe Bool)
completionSuggesterSkipDuplicatesLens = lens completionSuggesterSkipDuplicates (\x y -> x {completionSuggesterSkipDuplicates = y})

completionSuggesterFuzzyLens :: Lens' CompletionSuggester (Maybe CompletionSuggesterFuzzy)
completionSuggesterFuzzyLens = lens completionSuggesterFuzzy (\x y -> x {completionSuggesterFuzzy = y})

completionSuggesterContextsLens :: Lens' CompletionSuggester (Maybe (Map.Map Text (NonEmpty ContextQueryValue)))
completionSuggesterContextsLens = lens completionSuggesterContexts (\x y -> x {completionSuggesterContexts = y})

-- ----------------------------------------------------------------------
-- Context suggester (intent wrapper around a completion suggester)
-- ----------------------------------------------------------------------

-- | Intent-signalling wrapper around 'CompletionSuggester'. The ES
-- \"context suggester\"
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/suggester-context.html>)
-- is not a separate wire shape: it is a completion suggester that
-- carries @contexts@ filters. This newtype therefore derives its JSON
-- instances from 'CompletionSuggester', and 'SuggestTypeContextSuggester'
-- serialises it under the @completion@ tag. Construct it with a
-- 'CompletionSuggester' whose 'completionSuggesterContexts' is
-- non-empty. Decoding always yields 'SuggestTypeCompletionSuggester'
-- (see 'SuggestType').
newtype ContextSuggester = ContextSuggester
  { unContextSuggester :: CompletionSuggester
  }
  deriving stock (Eq, Show, Generic)
  deriving newtype (ToJSON, FromJSON)

-- | Build a 'ContextSuggester' from a 'CompletionSuggester'. No checks
-- are performed; callers are expected to supply a non-empty
-- 'completionSuggesterContexts'.
mkContextSuggester :: CompletionSuggester -> ContextSuggester
mkContextSuggester = ContextSuggester

contextSuggesterCompletionSuggesterLens :: Lens' ContextSuggester CompletionSuggester
contextSuggesterCompletionSuggesterLens = lens unContextSuggester (\x y -> x {unContextSuggester = y})

data SuggestOptions = SuggestOptions
  { suggestOptionsText :: Text,
    suggestOptionsScore :: Double,
    suggestOptionsFreq :: Maybe Int,
    suggestOptionsHighlighted :: Maybe Text
  }
  deriving stock (Eq, Read, Show)

instance FromJSON SuggestOptions where
  parseJSON = withObject "SuggestOptions" parse
    where
      parse o =
        SuggestOptions
          <$> o .: "text"
          <*> o .: "score"
          <*> o .:? "freq"
          <*> o .:? "highlighted"

suggestOptionsTextLens :: Lens' SuggestOptions Text
suggestOptionsTextLens = lens suggestOptionsText (\x y -> x {suggestOptionsText = y})

suggestOptionsScoreLens :: Lens' SuggestOptions Double
suggestOptionsScoreLens = lens suggestOptionsScore (\x y -> x {suggestOptionsScore = y})

suggestOptionsFreqLens :: Lens' SuggestOptions (Maybe Int)
suggestOptionsFreqLens = lens suggestOptionsFreq (\x y -> x {suggestOptionsFreq = y})

suggestOptionsHighlightedLens :: Lens' SuggestOptions (Maybe Text)
suggestOptionsHighlightedLens = lens suggestOptionsHighlighted (\x y -> x {suggestOptionsHighlighted = y})

data SuggestResponse = SuggestResponse
  { suggestResponseText :: Text,
    suggestResponseOffset :: Int,
    suggestResponseLength :: Int,
    suggestResponseOptions :: [SuggestOptions]
  }
  deriving stock (Eq, Read, Show)

instance FromJSON SuggestResponse where
  parseJSON = withObject "SuggestResponse" parse
    where
      parse o =
        SuggestResponse
          <$> o .: "text"
          <*> o .: "offset"
          <*> o .: "length"
          <*> o .: "options"

suggestResponseTextLens :: Lens' SuggestResponse Text
suggestResponseTextLens = lens suggestResponseText (\x y -> x {suggestResponseText = y})

suggestResponseOffsetLens :: Lens' SuggestResponse Int
suggestResponseOffsetLens = lens suggestResponseOffset (\x y -> x {suggestResponseOffset = y})

suggestResponseLengthLens :: Lens' SuggestResponse Int
suggestResponseLengthLens = lens suggestResponseLength (\x y -> x {suggestResponseLength = y})

suggestResponseOptionsLens :: Lens' SuggestResponse [SuggestOptions]
suggestResponseOptionsLens = lens suggestResponseOptions (\x y -> x {suggestResponseOptions = y})

data NamedSuggestionResponse = NamedSuggestionResponse
  { nsrName :: Text,
    nsrResponses :: [SuggestResponse]
  }
  deriving stock (Eq, Read, Show)

instance FromJSON NamedSuggestionResponse where
  parseJSON (Object o) = do
    suggestionName' <- case X.toList o of
      [(x, _)] -> return x
      _ -> fail "error parsing NamedSuggestionResponse name"
    suggestionResponses' <- o .: suggestionName'
    return $ NamedSuggestionResponse (toText suggestionName') suggestionResponses'
  parseJSON x = typeMismatch "NamedSuggestionResponse" x

namedSuggestionResponseNameLens :: Lens' NamedSuggestionResponse Text
namedSuggestionResponseNameLens = lens nsrName (\x y -> x {nsrName = y})

namedSuggestionResponseResponsesLens :: Lens' NamedSuggestionResponse [SuggestResponse]
namedSuggestionResponseResponsesLens = lens nsrResponses (\x y -> x {nsrResponses = y})

data DirectGeneratorSuggestModeTypes
  = DirectGeneratorSuggestModeMissing
  | DirectGeneratorSuggestModePopular
  | DirectGeneratorSuggestModeAlways
  deriving stock (Eq, Show, Generic)

instance ToJSON DirectGeneratorSuggestModeTypes where
  toJSON DirectGeneratorSuggestModeMissing = "missing"
  toJSON DirectGeneratorSuggestModePopular = "popular"
  toJSON DirectGeneratorSuggestModeAlways = "always"

instance FromJSON DirectGeneratorSuggestModeTypes where
  parseJSON = withText "DirectGeneratorSuggestModeTypes" parse
    where
      parse "missing" =
        pure DirectGeneratorSuggestModeMissing
      parse "popular" =
        pure DirectGeneratorSuggestModePopular
      parse "always" =
        pure DirectGeneratorSuggestModeAlways
      parse f =
        fail ("Unexpected DirectGeneratorSuggestModeTypes: " <> show f)

data DirectGenerators = DirectGenerators
  { directGeneratorsField :: FieldName,
    directGeneratorsSize :: Maybe Int,
    directGeneratorSuggestMode :: DirectGeneratorSuggestModeTypes,
    directGeneratorMaxEdits :: Maybe Double,
    directGeneratorPrefixLength :: Maybe Int,
    directGeneratorMinWordLength :: Maybe Int,
    directGeneratorMaxInspections :: Maybe Int,
    directGeneratorMinDocFreq :: Maybe Double,
    directGeneratorMaxTermFreq :: Maybe Double,
    directGeneratorPreFilter :: Maybe Text,
    directGeneratorPostFilter :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON DirectGenerators where
  toJSON DirectGenerators {..} =
    omitNulls
      [ "field" .= directGeneratorsField,
        "size" .= directGeneratorsSize,
        "suggest_mode" .= directGeneratorSuggestMode,
        "max_edits" .= directGeneratorMaxEdits,
        "prefix_length" .= directGeneratorPrefixLength,
        "min_word_length" .= directGeneratorMinWordLength,
        "max_inspections" .= directGeneratorMaxInspections,
        "min_doc_freq" .= directGeneratorMinDocFreq,
        "max_term_freq" .= directGeneratorMaxTermFreq,
        "pre_filter" .= directGeneratorPreFilter,
        "post_filter" .= directGeneratorPostFilter
      ]

instance FromJSON DirectGenerators where
  parseJSON = withObject "DirectGenerators" parse
    where
      parse o =
        DirectGenerators
          <$> o .: "field"
          <*> o .:? "size"
          <*> o .: "suggest_mode"
          <*> o .:? "max_edits"
          <*> o .:? "prefix_length"
          <*> o .:? "min_word_length"
          <*> o .:? "max_inspections"
          <*> o .:? "min_doc_freq"
          <*> o .:? "max_term_freq"
          <*> o .:? "pre_filter"
          <*> o .:? "post_filter"

mkDirectGenerators :: FieldName -> DirectGenerators
mkDirectGenerators fn =
  DirectGenerators
    fn
    Nothing
    DirectGeneratorSuggestModeMissing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing
    Nothing

directGeneratorsFieldLens :: Lens' DirectGenerators FieldName
directGeneratorsFieldLens = lens directGeneratorsField (\x y -> x {directGeneratorsField = y})

directGeneratorsSizeLens :: Lens' DirectGenerators (Maybe Int)
directGeneratorsSizeLens = lens directGeneratorsSize (\x y -> x {directGeneratorsSize = y})

directGeneratorSuggestModeLens :: Lens' DirectGenerators DirectGeneratorSuggestModeTypes
directGeneratorSuggestModeLens = lens directGeneratorSuggestMode (\x y -> x {directGeneratorSuggestMode = y})

directGeneratorMaxEditsLens :: Lens' DirectGenerators (Maybe Double)
directGeneratorMaxEditsLens = lens directGeneratorMaxEdits (\x y -> x {directGeneratorMaxEdits = y})

directGeneratorPrefixLengthLens :: Lens' DirectGenerators (Maybe Int)
directGeneratorPrefixLengthLens = lens directGeneratorPrefixLength (\x y -> x {directGeneratorPrefixLength = y})

directGeneratorMinWordLengthLens :: Lens' DirectGenerators (Maybe Int)
directGeneratorMinWordLengthLens = lens directGeneratorMinWordLength (\x y -> x {directGeneratorMinWordLength = y})

directGeneratorMaxInspectionsLens :: Lens' DirectGenerators (Maybe Int)
directGeneratorMaxInspectionsLens = lens directGeneratorMaxInspections (\x y -> x {directGeneratorMaxInspections = y})

directGeneratorMinDocFreqLens :: Lens' DirectGenerators (Maybe Double)
directGeneratorMinDocFreqLens = lens directGeneratorMinDocFreq (\x y -> x {directGeneratorMinDocFreq = y})

directGeneratorMaxTermFreqLens :: Lens' DirectGenerators (Maybe Double)
directGeneratorMaxTermFreqLens = lens directGeneratorMaxTermFreq (\x y -> x {directGeneratorMaxTermFreq = y})

directGeneratorPreFilterLens :: Lens' DirectGenerators (Maybe Text)
directGeneratorPreFilterLens = lens directGeneratorPreFilter (\x y -> x {directGeneratorPreFilter = y})

directGeneratorPostFilterLens :: Lens' DirectGenerators (Maybe Text)
directGeneratorPostFilterLens = lens directGeneratorPostFilter (\x y -> x {directGeneratorPostFilter = y})
