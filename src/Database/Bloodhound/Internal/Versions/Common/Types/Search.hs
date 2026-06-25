{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE UndecidableInstances #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Search
  ( Exclude (..),
    ExpandWildcards (..),
    GetTemplateScript (..),
    Include (..),
    Pattern (..),
    PatternOrPatterns (..),
    AdvanceScrollOptions (..),
    ClearScrollResponse (..),
    ScrollId (..),
    defaultAdvanceScrollOptions,
    advanceScrollOptionsParams,
    asoRestTotalHitsAsIntLens,
    Search (..),
    SearchResult (..),
    SearchTemplate (..),
    SearchTemplateId (..),
    SearchTemplateSource (..),
    SearchType (..),
    SearchOptions (..),
    TrackTotalHits (..),
    defaultSearchOptions,
    expandWildcardsText,
    DocvalueField (..),
    Source (..),
    TrackSortScores,
    unpackId,

    -- * Search body: runtime mappings (.7.1.1)
    RuntimeType (..),
    RuntimeScript (..),
    RuntimeMapping (..),
    RuntimeMappings (..),
    runtimeTypeText,

    -- * Search body: rescore (.7.1.2)
    RescoreScoreMode (..),
    RescoreQuery (..),
    Rescore (..),
    rescoreScoreModeText,

    -- * Search body: collapse (.7.1.3)
    Collapse (..),
    CollapseInnerHits (..),

    -- * Search body: retrievers (.7.1.4)
    Retriever (..),
    RetrieverBase (..),
    StandardRetriever (..),
    KnnRetriever (..),
    RrfRetriever (..),
    RrfRetrieverEntry (..),
    TextSimilarityRetriever (..),
    RuleRetriever (..),
    RetrieverRulesetId (..),
    unRetrieverRulesetId,
    RescorerRetriever (..),
    LinearRetriever (..),
    LinearRetrieverEntry (..),
    ScoreNormalizer (..),
    PinnedRetriever (..),
    SpecifiedDocument (..),
    DiversifyRetriever (..),
    DiversifyType (..),
    RescoreVector (..),
    RetrieverCollapse (..),
    RetrieverRescore (..),
    ChunkRescorer (..),
    ChunkRescorerChunkingStrategy (..),
    ChunkRescorerChunkingSettings (..),
    emptyRetrieverBase,
    mkStandardRetriever,
    mkKnnRetriever,
    mkRrfRetriever,
    mkTextSimilarityRetriever,
    mkRuleRetriever,
    mkRescorerRetriever,
    mkLinearRetriever,
    mkPinnedRetriever,
    mkDiversifyRetriever,

    -- * Optics
    tookLens,
    timedOutLens,
    shardsLens,
    searchHitsLens,
    aggregationsLens,
    scrollIdLens,
    suggestLens,
    pitIdLens,
    clearScrollSucceededLens,
    clearScrollNumFreedLens,
    getTemplateScriptLangLens,
    getTemplateScriptSourceLens,
    getTemplateScriptOptionsLens,
    getTemplateScriptIdLens,
    getTemplateScriptFoundLens,
    knnBodyLens,
    osKnnBodyLens,
    trackTotalHitsLens,
    timeoutLens,
    minScoreLens,
    explainLens,
    searchVersionLens,
    seqNoPrimaryTermLens,
    terminateAfterLens,
    statsLens,
    searchPipelineLens,
    storedFieldsLens,
    runtimeMappingsLens,
    rescoreLens,
    collapseLens,
    retrieverLens,
    soAllowNoIndicesLens,
    soExpandWildcardsLens,
    soIgnoreUnavailableLens,
    soPreferenceLens,
    soRoutingLens,
    soRequestCacheLens,
    soTypedKeysLens,
    soSeqNoPrimaryTermLens,
    soMaxConcurrentShardRequestsLens,
    soBatchedReduceSizeLens,
    soCcsMinimizeRoundtripsLens,
    soAllowPartialSearchResultsLens,
    soPreFilterShardSizeLens,
    soCancelAfterTimeIntervalLens,
    soMaxConcurrentSearchesLens,
    soSourceLens,
    soSourceIncludesLens,
    soSourceExcludesLens,
  )
where

import qualified Data.HashMap.Strict as HM
import Data.Word (Word32)
import Database.Bloodhound.Client.Cluster
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Aggregation
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
import Database.Bloodhound.Internal.Versions.Common.Types.Highlight
import Database.Bloodhound.Internal.Versions.Common.Types.Knn
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.PointInTime
import Database.Bloodhound.Internal.Versions.Common.Types.Query
import Database.Bloodhound.Internal.Versions.Common.Types.Retriever
import Database.Bloodhound.Internal.Versions.Common.Types.Sort
import Database.Bloodhound.Internal.Versions.Common.Types.Suggest
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( TimeUnits (..),
    timeUnitsSuffix,
  )

-- | 'unpackId' is a silly convenience function that gets used once.
unpackId :: DocId -> Text
unpackId (DocId docId) = docId

type TrackSortScores = Bool

data Search = Search
  { queryBody :: Maybe Query,
    filterBody :: Maybe Filter,
    sortBody :: Maybe Sort,
    aggBody :: Maybe Aggregations,
    highlight :: Maybe Highlights,
    -- default False
    trackSortScores :: TrackSortScores,
    from :: From,
    size :: Size,
    searchType :: SearchType,
    searchAfterKey :: Maybe SearchAfterKey,
    fields :: Maybe [FieldName],
    scriptFields :: Maybe ScriptFields,
    docvalueFields :: Maybe [DocvalueField],
    source :: Maybe Source,
    -- | Only one Suggestion request / response per Search is supported.
    suggestBody :: Maybe Suggest,
    pointInTime :: Maybe PointInTime,
    -- | Top-level kNN clauses (ES8+\/ES9+). Serialized as the @\"knn\"@ array
    -- at the root of the search body. Each 'KnnQuery' is a bare clause.
    knnBody :: Maybe [KnnQuery],
    -- | OpenSearch k-NN clause. When set, owns the top-level @\"query\"@ slot
    -- and overrides 'queryBody'. A caller-supplied 'filterBody' is preserved
    -- by being merged into the kNN clause's own @filter@ field (which OS
    -- supports natively). See 'osKnnBodyLens'.
    osKnnBody :: Maybe OpenSearchKnnQuery,
    -- | Number of hits to accurately count for the response, default
    -- @true@ (= 'TrackTotalHitsAll' on the server). Use
    -- 'TrackTotalHitsUpTo' to cap the count for performance on large
    -- result sets, or 'TrackTotalHitsOff' to skip counting entirely.
    trackTotalHits :: Maybe TrackTotalHits,
    -- | Per-search timeout, e.g. @\"1s\"@. Renders the top-level
    -- @\"timeout\"@ body field. Note that this is distinct from the
    -- 'soCancelAfterTimeInterval' URI parameter.
    timeout :: Maybe Text,
    -- | Discard documents scoring below this threshold before sorting
    -- \/ pagination. Renders @\"min_score\"@.
    minScore :: Maybe Double,
    -- | When @True@, include score computation details in each hit.
    -- Renders @\"explain\"@.
    explain :: Maybe Bool,
    -- | When @True@, return a @_version@ field for each hit. Renders
    -- @\"version\"@. The field is named @searchVersion@ to avoid a clash
    -- with 'Status.version'; migrating the library to
    -- @DuplicateRecordFields@ is tracked separately.
    searchVersion :: Maybe Bool,
    -- | When @True@, return @_seq_no@ and @_primary_term@ for each hit.
    -- Renders @\"seq_no_primary_term\"@. See also the URI-level
    -- 'soSeqNoPrimaryTerm'.
    seqNoPrimaryTerm :: Maybe Bool,
    -- | Maximum number of documents to collect per shard. Renders
    -- @\"terminate_after\"@. Server-side default is no limit.
    terminateAfter :: Maybe Int,
    -- | Associative tags for the search, surfaced in
    -- @\/_nodes\/stats\/_searches@. Renders @\"stats\"@ as a JSON array.
    -- Note: an empty list is elided by the renderer ('omitNulls') and is
    -- byte-for-byte indistinguishable from 'Nothing' on the wire.
    stats :: Maybe [Text],
    -- | OpenSearch-only. Selects the registered search pipeline to
    -- apply to the request. Renders @\"search_pipeline\"@.
    --
    -- /Warning/: Elasticsearch does not recognise this body field and
    -- will reject the request if it is set on an ES backend.
    searchPipeline :: Maybe Text,
    -- | Deprecated since ES 7.0 in favour of 'fields', but still
    -- supported by both backends. Renders @\"stored_fields\"@. Use
    -- 'fields' for new code. Note: an empty list is elided by the
    -- renderer ('omitNulls') and is byte-for-byte indistinguishable
    -- from 'Nothing' on the wire.
    storedFields :: Maybe [FieldName],
    -- | Runtime field definitions evaluated at query time. Renders the
    -- top-level @\"runtime_mappings\"@ body field as a JSON object keyed
    -- by field name. See the
    -- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/runtime-search-request.html ES docs>.
    --
    -- /Warning/: OpenSearch does not accept @runtime_mappings@ in the
    -- search body — runtime fields are configured via the index mappings
    -- endpoint instead. Setting this field on an OpenSearch backend will
    -- be rejected by the server. The field is included in the common
    -- record for caller convenience; backend-aware gating is tracked as a
    -- follow-up. Same gating prose as 'searchPipeline' and
    -- 'soCancelAfterTimeInterval'.
    runtimeMappings :: Maybe RuntimeMappings,
    -- | Multi-level rescoring. Renders the top-level @\"rescore\"@ body
    -- field as a JSON array of 'Rescore' clauses. See the
    -- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/search-search.html#search-api-body-rescore ES docs>
    -- and the
    -- <https://docs.opensearch.org/latest/api-reference/search/ OpenSearch docs>.
    rescore :: Maybe [Rescore],
    -- | Field collapsing for result grouping. Renders the top-level
    -- @\"collapse\"@ body field. See the
    -- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/collapse-search-results.html ES docs>
    -- and the
    -- <https://docs.opensearch.org/latest/search-plugins/collapse/ OpenSearch docs>.
    collapse :: Maybe Collapse,
    -- | Elasticsearch Retrievers DSL (ES 8.14+). Renders the top-level
    -- @\"retriever\"@ body field. When set, owns the result ranking;
    -- 'queryBody' is still sent (under @\"query\"@) for filtering. See
    -- "Database.Bloodhound.Internal.Versions.Common.Types.Retriever".
    --
    -- /Warning/: Elasticsearch-only. OpenSearch does not recognise the
    -- @retriever@ body field and will reject the request if it is set on
    -- an OS backend. The field is included in the common record for
    -- caller convenience; backend-aware gating is tracked as a
    -- follow-up. (Inverse of 'searchPipeline', which is OS-only; same
    -- situation as 'runtimeMappings', which is ES-only.)
    retriever :: Maybe Retriever
  }
  deriving stock (Eq, Show)

instance ToJSON Search where
  toJSON Search {..} =
    omitNulls
      [ "query" .= querySlot,
        "sort" .= sortBody,
        "aggregations" .= aggBody,
        "highlight" .= highlight,
        "from" .= from,
        "size" .= size,
        "track_scores" .= trackSortScores,
        "search_after" .= searchAfterKey,
        "fields" .= fields,
        "script_fields" .= scriptFields,
        "docvalue_fields" .= docvalueFields,
        "_source" .= source,
        "suggest" .= suggestBody,
        "pit" .= pointInTime,
        "knn" .= knnBody,
        "track_total_hits" .= trackTotalHits,
        "timeout" .= timeout,
        "min_score" .= minScore,
        "explain" .= explain,
        "version" .= searchVersion,
        "seq_no_primary_term" .= seqNoPrimaryTerm,
        "terminate_after" .= terminateAfter,
        "stats" .= stats,
        "search_pipeline" .= searchPipeline,
        "stored_fields" .= storedFields,
        "runtime_mappings" .= runtimeMappings,
        "rescore" .= rescore,
        "collapse" .= collapse,
        "retriever" .= retriever
      ]
    where
      -- When 'osKnnBody' is set, it owns the @query@ slot. To avoid silently
      -- dropping a caller-supplied 'filterBody', merge it into the kNN
      -- clause's own @filter@ field (which OS supports natively). 'queryBody'
      -- cannot be merged and is overridden with a documented warning in the
      -- Haddock for 'osKnnBody'.
      querySlot =
        case osKnnBody of
          Just osknn -> Just (toJSON (mergeFilterIntoOsKnn filterBody osknn))
          Nothing -> fmap toJSON query'
      query' = case filterBody of
        Nothing -> queryBody
        Just x ->
          Just
            . QueryBoolQuery
            $ mkBoolQuery
              (maybeToList queryBody)
              [x]
              []
              []

data SearchType
  = SearchTypeQueryThenFetch
  | SearchTypeDfsQueryThenFetch
  deriving stock (Eq, Show)

instance ToJSON SearchType where
  toJSON SearchTypeQueryThenFetch = String "query_then_fetch"
  toJSON SearchTypeDfsQueryThenFetch = String "dfs_query_then_fetch"

instance FromJSON SearchType where
  parseJSON (String "query_then_fetch") = pure $ SearchTypeQueryThenFetch
  parseJSON (String "dfs_query_then_fetch") = pure $ SearchTypeDfsQueryThenFetch
  parseJSON _ = empty

-- | Optional URI parameters for the search endpoints
-- (@\/_search@, @\/{index}\/_search@, @\/{index1,index2,...}\/_search@).
--
-- These are distinct from the request @body@ (which lives in 'Search') and
-- control server-side behaviour such as shard routing, result formatting,
-- and error semantics. See the Elasticsearch
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/search-search.html#search-search-api-query-params search docs>
-- and the OpenSearch
-- <https://docs.opensearch.org/latest/api-reference/search/ search docs>
-- for the canonical list. Where the two backends disagree, the field Haddock
-- calls out the difference.
--
-- 'defaultSearchOptions' produces no URI parameters, so the legacy
-- 'searchByIndex' \/ 'searchAll' \/ 'searchByIndices' (which use the default)
-- are byte-for-byte identical to before this type was introduced.
data SearchOptions = SearchOptions
  { -- | Whether to short-circuit the request if a concrete (non-wildcard)
    -- index / alias is missing. Defaults to @false@ server-side.
    soAllowNoIndices :: Maybe Bool,
    -- | Which wildcard patterns to expand. The server accepts a
    -- comma-separated list; we model it as a 'NonEmpty' to encode "at least
    -- one". Both ES and OS accept the same four values.
    soExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | Skip missing / closed indices silently instead of failing.
    soIgnoreUnavailable :: Maybe Bool,
    -- | Shard routing hint, e.g. @_local"@ or @_only_local@. Also accepts an
    -- arbitrary string for custom allocation.
    soPreference :: Maybe Text,
    -- | Custom routing value(s). For multi-route queries pass a
    -- comma-separated string, e.g. @"route1,route2"@.
    soRouting :: Maybe Text,
    -- | Bypass / force the query cache.
    soRequestCache :: Maybe Bool,
    -- | Use the @_typed_keys@ response format (e.g. @aggregations#terms@).
    soTypedKeys :: Maybe Bool,
    -- | Return @_seq_no@ and @_primary_term@ for each hit.
    soSeqNoPrimaryTerm :: Maybe Bool,
    -- | Cap the number of concurrent shard requests per search. Default 5.
    soMaxConcurrentShardRequests :: Maybe Int,
    -- | Number of shards to coordinate before an early partial reduce.
    soBatchedReduceSize :: Maybe Int,
    -- | Minimise round trips for cross-cluster search.
    soCcsMinimizeRoundtrips :: Maybe Bool,
    -- | Return partial results if a shard fails instead of failing the
    -- whole request. Default @true@.
    soAllowPartialSearchResults :: Maybe Bool,
    -- | Pre-filter shard count threshold for distribution-based optimisation.
    soPreFilterShardSize :: Maybe Int,
    -- | OpenSearch-only. Time after which the search is cancelled at the
    -- shard level. Modeled as a magnitude paired with a 'TimeUnits' suffix
    -- (e.g. @(TimeUnitSeconds, 5)@ renders as @5s@). Fractional durations
    -- are not representable; if you need them, fall through to raw
    -- 'performBHRequest'.
    --
    -- /Warning/: Elasticsearch does not recognise this parameter and will
    -- reject the entire request with an @unrecognized query parameter@
    -- error if it is set on an ES backend. The field is included in the
    -- common record for caller convenience; backend-aware gating is
    -- tracked as a follow-up.
    soCancelAfterTimeInterval :: Maybe (TimeUnits, Word32),
    -- | Cap the number of concurrent @_msearch@ sub-requests the
    -- coordinator will fan out. Rendered as @max_concurrent_searches@.
    -- Documented for @\/_msearch@ and @\/{index}\/_msearch@ only
    -- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/search-multi-search.html>);
    -- regular @\/_search@ ignores it. Defaults to the product of
    -- @node.search.concurrent_segment_search_threshold@ and
    -- @data_nodes@ server-side.
    --
    -- /Warning:/ meaningless on @searchByIndex*@. Included in the shared
    -- 'SearchOptions' record so the @*With@ msearch variants can reuse
    -- the same parameter plumbing.
    soMaxConcurrentSearches :: Maybe Int,
    -- | Whether to include the @_source@ field in each hit. Rendered as
    -- the @_source@ URI parameter. @Just False@ disables source
    -- retrieval; @Just True@ emits @_source=true@ explicitly (the server
    -- treats it the same as 'Nothing', which relies on the default of
    -- returning the source).
    --
    -- This is the URI-level toggle, distinct from the body-level
    -- 'source' field (which also supports pattern include\/exclude).
    -- When both are set the URI parameter takes precedence server-side;
    -- prefer setting only one. Mirrors 'gdoSource' on 'GetDocumentOptions'.
    soSource :: Maybe Bool,
    -- | Comma-separated field globs to include in @_source@. Rendered
    -- verbatim as the @_source_includes@ URI parameter. Distinct from
    -- the body-level 'source' field; when both are set the URI parameter
    -- takes precedence server-side. Mirrors 'gdoSourceIncludes'.
    soSourceIncludes :: Maybe Text,
    -- | Comma-separated field globs to exclude from @_source@. Rendered
    -- verbatim as the @_source_excludes@ URI parameter. Distinct from
    -- the body-level 'source' field; when both are set the URI parameter
    -- takes precedence server-side. Mirrors 'gdoSourceExcludes'.
    soSourceExcludes :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'SearchOptions' with every field set to 'Nothing'. Produces an empty
-- query-string, preserving the wire behaviour of the legacy
-- parameterless 'searchByIndex' \/ 'searchAll' \/ 'searchByIndices'.
defaultSearchOptions :: SearchOptions
defaultSearchOptions =
  SearchOptions
    { soAllowNoIndices = Nothing,
      soExpandWildcards = Nothing,
      soIgnoreUnavailable = Nothing,
      soPreference = Nothing,
      soRouting = Nothing,
      soRequestCache = Nothing,
      soTypedKeys = Nothing,
      soSeqNoPrimaryTerm = Nothing,
      soMaxConcurrentShardRequests = Nothing,
      soBatchedReduceSize = Nothing,
      soCcsMinimizeRoundtrips = Nothing,
      soAllowPartialSearchResults = Nothing,
      soPreFilterShardSize = Nothing,
      soCancelAfterTimeInterval = Nothing,
      soMaxConcurrentSearches = Nothing,
      soSource = Nothing,
      soSourceIncludes = Nothing,
      soSourceExcludes = Nothing
    }

soAllowNoIndicesLens :: Lens' SearchOptions (Maybe Bool)
soAllowNoIndicesLens = lens soAllowNoIndices (\x y -> x {soAllowNoIndices = y})

soExpandWildcardsLens :: Lens' SearchOptions (Maybe (NonEmpty ExpandWildcards))
soExpandWildcardsLens = lens soExpandWildcards (\x y -> x {soExpandWildcards = y})

soIgnoreUnavailableLens :: Lens' SearchOptions (Maybe Bool)
soIgnoreUnavailableLens = lens soIgnoreUnavailable (\x y -> x {soIgnoreUnavailable = y})

soPreferenceLens :: Lens' SearchOptions (Maybe Text)
soPreferenceLens = lens soPreference (\x y -> x {soPreference = y})

soRoutingLens :: Lens' SearchOptions (Maybe Text)
soRoutingLens = lens soRouting (\x y -> x {soRouting = y})

soRequestCacheLens :: Lens' SearchOptions (Maybe Bool)
soRequestCacheLens = lens soRequestCache (\x y -> x {soRequestCache = y})

soTypedKeysLens :: Lens' SearchOptions (Maybe Bool)
soTypedKeysLens = lens soTypedKeys (\x y -> x {soTypedKeys = y})

soSeqNoPrimaryTermLens :: Lens' SearchOptions (Maybe Bool)
soSeqNoPrimaryTermLens = lens soSeqNoPrimaryTerm (\x y -> x {soSeqNoPrimaryTerm = y})

soMaxConcurrentShardRequestsLens :: Lens' SearchOptions (Maybe Int)
soMaxConcurrentShardRequestsLens = lens soMaxConcurrentShardRequests (\x y -> x {soMaxConcurrentShardRequests = y})

soBatchedReduceSizeLens :: Lens' SearchOptions (Maybe Int)
soBatchedReduceSizeLens = lens soBatchedReduceSize (\x y -> x {soBatchedReduceSize = y})

soCcsMinimizeRoundtripsLens :: Lens' SearchOptions (Maybe Bool)
soCcsMinimizeRoundtripsLens = lens soCcsMinimizeRoundtrips (\x y -> x {soCcsMinimizeRoundtrips = y})

soAllowPartialSearchResultsLens :: Lens' SearchOptions (Maybe Bool)
soAllowPartialSearchResultsLens = lens soAllowPartialSearchResults (\x y -> x {soAllowPartialSearchResults = y})

soPreFilterShardSizeLens :: Lens' SearchOptions (Maybe Int)
soPreFilterShardSizeLens = lens soPreFilterShardSize (\x y -> x {soPreFilterShardSize = y})

soCancelAfterTimeIntervalLens :: Lens' SearchOptions (Maybe (TimeUnits, Word32))
soCancelAfterTimeIntervalLens = lens soCancelAfterTimeInterval (\x y -> x {soCancelAfterTimeInterval = y})

soMaxConcurrentSearchesLens :: Lens' SearchOptions (Maybe Int)
soMaxConcurrentSearchesLens = lens soMaxConcurrentSearches (\x y -> x {soMaxConcurrentSearches = y})

soSourceLens :: Lens' SearchOptions (Maybe Bool)
soSourceLens = lens soSource (\x y -> x {soSource = y})

soSourceIncludesLens :: Lens' SearchOptions (Maybe Text)
soSourceIncludesLens = lens soSourceIncludes (\x y -> x {soSourceIncludes = y})

soSourceExcludesLens :: Lens' SearchOptions (Maybe Text)
soSourceExcludesLens = lens soSourceExcludes (\x y -> x {soSourceExcludes = y})

data Source
  = NoSource
  | SourcePatterns PatternOrPatterns
  | SourceIncludeExclude Include Exclude
  deriving stock (Eq, Show)

instance ToJSON Source where
  toJSON NoSource = toJSON False
  toJSON (SourcePatterns patterns) = toJSON patterns
  toJSON (SourceIncludeExclude incl excl) = object ["includes" .= incl, "excludes" .= excl]

data PatternOrPatterns
  = PopPattern Pattern
  | PopPatterns [Pattern]
  deriving stock (Eq, Read, Show)

instance ToJSON PatternOrPatterns where
  toJSON (PopPattern pattern) = toJSON pattern
  toJSON (PopPatterns patterns) = toJSON patterns

data Include = Include [Pattern] deriving stock (Eq, Read, Show)

data Exclude = Exclude [Pattern] deriving stock (Eq, Read, Show)

instance ToJSON Include where
  toJSON (Include patterns) = toJSON patterns

instance ToJSON Exclude where
  toJSON (Exclude patterns) = toJSON patterns

newtype Pattern = Pattern Text deriving stock (Eq, Read, Show)

instance ToJSON Pattern where
  toJSON (Pattern pattern) = toJSON pattern

data SearchResult a = SearchResult
  { took :: Int,
    timedOut :: Bool,
    shards :: ShardResult,
    searchHits :: SearchHits a,
    aggregations :: Maybe AggregationResults,
    -- | Only one Suggestion request / response per
    --   Search is supported.
    scrollId :: Maybe ScrollId,
    suggest :: Maybe NamedSuggestionResponse,
    pitId :: Maybe Text
  }
  deriving stock (Eq, Show)

instance (FromJSON a) => FromJSON (SearchResult a) where
  parseJSON (Object v) =
    SearchResult
      <$> v
        .: "took"
      <*> v
        .: "timed_out"
      <*> v
        .: "_shards"
      <*> v
        .: "hits"
      <*> v
        .:? "aggregations"
      <*> v
        .:? "_scroll_id"
      <*> v
        .:? "suggest"
      <*> v
        .:? "pit_id"
  parseJSON _ = empty

tookLens :: Lens' (SearchResult a) Int
tookLens = lens took (\x y -> x {took = y})

timedOutLens :: Lens' (SearchResult a) Bool
timedOutLens = lens timedOut (\x y -> x {timedOut = y})

shardsLens :: Lens' (SearchResult a) ShardResult
shardsLens = lens shards (\x y -> x {shards = y})

searchHitsLens :: Lens' (SearchResult a) (SearchHits a)
searchHitsLens = lens searchHits (\x y -> x {searchHits = y})

aggregationsLens :: Lens' (SearchResult a) (Maybe AggregationResults)
aggregationsLens = lens aggregations (\x y -> x {aggregations = y})

scrollIdLens :: Lens' (SearchResult a) (Maybe ScrollId)
scrollIdLens = lens scrollId (\x y -> x {scrollId = y})

suggestLens :: Lens' (SearchResult a) (Maybe NamedSuggestionResponse)
suggestLens = lens suggest (\x y -> x {suggest = y})

pitIdLens :: Lens' (SearchResult a) (Maybe Text)
pitIdLens = lens pitId (\x y -> x {pitId = y})

knnBodyLens :: Lens' Search (Maybe [KnnQuery])
knnBodyLens = lens knnBody (\x y -> x {knnBody = y})

osKnnBodyLens :: Lens' Search (Maybe OpenSearchKnnQuery)
osKnnBodyLens = lens osKnnBody (\x y -> x {osKnnBody = y})

trackTotalHitsLens :: Lens' Search (Maybe TrackTotalHits)
trackTotalHitsLens = lens trackTotalHits (\x y -> x {trackTotalHits = y})

timeoutLens :: Lens' Search (Maybe Text)
timeoutLens = lens timeout (\x y -> x {timeout = y})

minScoreLens :: Lens' Search (Maybe Double)
minScoreLens = lens minScore (\x y -> x {minScore = y})

explainLens :: Lens' Search (Maybe Bool)
explainLens = lens explain (\x y -> x {explain = y})

searchVersionLens :: Lens' Search (Maybe Bool)
searchVersionLens = lens searchVersion (\x y -> x {searchVersion = y})

seqNoPrimaryTermLens :: Lens' Search (Maybe Bool)
seqNoPrimaryTermLens = lens seqNoPrimaryTerm (\x y -> x {seqNoPrimaryTerm = y})

terminateAfterLens :: Lens' Search (Maybe Int)
terminateAfterLens = lens terminateAfter (\x y -> x {terminateAfter = y})

statsLens :: Lens' Search (Maybe [Text])
statsLens = lens stats (\x y -> x {stats = y})

searchPipelineLens :: Lens' Search (Maybe Text)
searchPipelineLens = lens searchPipeline (\x y -> x {searchPipeline = y})

storedFieldsLens :: Lens' Search (Maybe [FieldName])
storedFieldsLens = lens storedFields (\x y -> x {storedFields = y})

runtimeMappingsLens :: Lens' Search (Maybe RuntimeMappings)
runtimeMappingsLens = lens runtimeMappings (\x y -> x {runtimeMappings = y})

rescoreLens :: Lens' Search (Maybe [Rescore])
rescoreLens = lens rescore (\x y -> x {rescore = y})

collapseLens :: Lens' Search (Maybe Collapse)
collapseLens = lens collapse (\x y -> x {collapse = y})

retrieverLens :: Lens' Search (Maybe Retriever)
retrieverLens = lens retriever (\x y -> x {retriever = y})

-- | Top-level @track_total_hits@ body field. Elasticsearch and OpenSearch
-- accept three shapes for this field: a boolean (@true@ = exact count,
-- @false@ = skip counting) or a positive integer (accurate up to @N@,
-- estimated beyond). See the
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/search-search.html#track-total-hits ES docs>
-- and the
-- <https://docs.opensearch.org/latest/api-reference/search/ OpenSearch docs>.
data TrackTotalHits
  = -- | Render @track_total_hits: true@ — count the exact total.
    TrackTotalHitsAll
  | -- | Render @track_total_hits: false@ — skip counting; @hits.total@ is
    -- @null@ in the response.
    TrackTotalHitsOff
  | -- | Render @track_total_hits: N@ — count accurately up to @N@, estimate
    -- beyond. Useful for capping query planning cost on large matches.
    TrackTotalHitsUpTo Int
  deriving stock (Eq, Show)

instance ToJSON TrackTotalHits where
  toJSON TrackTotalHitsAll = Bool True
  toJSON TrackTotalHitsOff = Bool False
  toJSON (TrackTotalHitsUpTo n) = toJSON n

instance FromJSON TrackTotalHits where
  parseJSON (Bool True) = pure TrackTotalHitsAll
  parseJSON (Bool False) = pure TrackTotalHitsOff
  parseJSON v = TrackTotalHitsUpTo <$> parseJSON v

-- | Merge a caller-supplied 'Filter' into an 'OpenSearchKnnQuery'\'s own
-- @filter@ field. If both are set, they are combined as a bool query's
-- @filter@ clause (AND semantics). If only one is set, that one wins. If
-- neither is set, the result has no @filter@.
mergeFilterIntoOsKnn :: Maybe Filter -> OpenSearchKnnQuery -> OpenSearchKnnQuery
mergeFilterIntoOsKnn sFilter osknn =
  osknn {osknnFilter = combinedFilter}
  where
    combinedFilter =
      case (sFilter, osknnFilter osknn) of
        (Nothing, inner) -> inner
        (outer, Nothing) -> outer
        (Just outer, Just inner) ->
          Just . Filter . QueryBoolQuery $
            mkBoolQuery [] [outer, inner] [] []

newtype ScrollId
  = ScrollId Text
  deriving newtype (Eq, Ord, Show, ToJSON, FromJSON)

-- | URI-level parameters accepted by @POST /_search/scroll@ (the
-- 'advanceScroll' endpoint). Both Elasticsearch and OpenSearch accept
-- @scroll@ and @scroll_id@ as either URI parameters or JSON body fields;
-- this client always sends them in the body (see 'advanceScroll' /
-- 'advanceScrollWith'), which is the documented preferred form, so the
-- 'AdvanceScrollOptions' record only carries the parameters that are
-- /not/ already part of the request body.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/scroll-search.html>
-- and
-- <https://docs.opensearch.org/latest/api-reference/scroll-search/>.
--
-- @'defaultAdvanceScrollOptions'@ produces no URI parameters, so
-- @'advanceScrollWith' 'defaultAdvanceScrollOptions'@ is byte-for-byte
-- identical to the legacy 'advanceScroll'.
data AdvanceScrollOptions = AdvanceScrollOptions
  { -- | When @'Just' 'True'@, send @?rest_total_hits_as_int=true@ so the
    -- server renders @hits.total@ as a bare integer (e.g. @5@) instead of
    -- the object form @{"value": 5, "relation": "eq"}@. The
    -- 'FromJSON' 'HitsTotal' instance accepts both shapes, so callers can
    -- enable this without breaking response decoding. The server-side
    -- default is @false@; explicit @'Just' 'False'@ is sent as
    -- @rest_total_hits_as_int=false@ (matching the rendering convention
    -- used by the other option records), and 'Nothing' omits the
    -- parameter entirely.
    asoRestTotalHitsAsInt :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'AdvanceScrollOptions' with every field set to 'Nothing'. Produces
-- an empty query string, preserving the wire behaviour of the legacy
-- parameterless 'advanceScroll'.
defaultAdvanceScrollOptions :: AdvanceScrollOptions
defaultAdvanceScrollOptions =
  AdvanceScrollOptions
    { asoRestTotalHitsAsInt = Nothing
    }

asoRestTotalHitsAsIntLens :: Lens' AdvanceScrollOptions (Maybe Bool)
asoRestTotalHitsAsIntLens =
  lens asoRestTotalHitsAsInt (\x y -> x {asoRestTotalHitsAsInt = y})

-- | Render 'AdvanceScrollOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultAdvanceScrollOptions' produces an empty list (and therefore
-- no query string). Explicit @'Just' 'False'@ is sent as
-- @rest_total_hits_as_int=false@, matching the convention used by the
-- other @*OptionsParams@ renderers in this package.
advanceScrollOptionsParams :: AdvanceScrollOptions -> [(Text, Maybe Text)]
advanceScrollOptionsParams opts =
  catMaybes
    [ ("rest_total_hits_as_int",) . Just . boolQP <$> asoRestTotalHitsAsInt opts
    ]
  where
    boolQP True = "true"
    boolQP False = "false"

-- | Response body for @DELETE /_search/scroll@ (Clear Scroll API).
-- Same shape as 'ClosePointInTimeResponse' from the PIT API, but kept
-- separate to preserve semantic clarity. Both Elasticsearch and OpenSearch
-- return @{"succeeded": bool, "num_freed": int}@, which is distinct from
-- the 'Acknowledged' shape used by most management endpoints — reusing
-- 'Acknowledged' here would silently break JSON decoding.
data ClearScrollResponse = ClearScrollResponse
  { clearScrollSucceeded :: Bool,
    clearScrollNumFreed :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON ClearScrollResponse where
  parseJSON =
    withObject "ClearScrollResponse" $ \o ->
      ClearScrollResponse
        <$> o .: "succeeded"
        <*> o .: "num_freed"

instance ToJSON ClearScrollResponse where
  toJSON ClearScrollResponse {..} =
    object
      [ "succeeded" .= clearScrollSucceeded,
        "num_freed" .= clearScrollNumFreed
      ]

clearScrollSucceededLens :: Lens' ClearScrollResponse Bool
clearScrollSucceededLens = lens clearScrollSucceeded (\x y -> x {clearScrollSucceeded = y})

clearScrollNumFreedLens :: Lens' ClearScrollResponse Int
clearScrollNumFreedLens = lens clearScrollNumFreed (\x y -> x {clearScrollNumFreed = y})

newtype SearchTemplateId = SearchTemplateId Text deriving stock (Eq, Show)

instance ToJSON SearchTemplateId where
  toJSON (SearchTemplateId x) = toJSON x

newtype SearchTemplateSource = SearchTemplateSource Text deriving stock (Eq, Show)

instance ToJSON SearchTemplateSource where
  toJSON (SearchTemplateSource x) = toJSON x

instance FromJSON SearchTemplateSource where
  parseJSON (String s) = pure $ SearchTemplateSource s
  parseJSON _ = empty

-- $expandWildcards
--
-- The @expand_wildcards@ sum type lives in
-- "Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards"
-- (a leaf module) so that every type module can import it without
-- risking a cycle. It is re-exported from here for backwards
-- compatibility — existing call sites that import it from
-- "Database.Bloodhound.Internal.Versions.Common.Types.Search" keep
-- working unchanged.

data SearchTemplate = SearchTemplate
  { searchTemplate :: Either SearchTemplateId SearchTemplateSource,
    params :: TemplateQueryKeyValuePairs,
    explainSearchTemplate :: Maybe Bool,
    profileSearchTemplate :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON SearchTemplate where
  toJSON SearchTemplate {..} =
    omitNulls
      [ either ("id" .=) ("source" .=) searchTemplate,
        "params" .= params,
        "explain" .= explainSearchTemplate,
        "profile" .= profileSearchTemplate
      ]

data GetTemplateScript = GetTemplateScript
  { getTemplateScriptLang :: Maybe Text,
    getTemplateScriptSource :: Maybe SearchTemplateSource,
    getTemplateScriptOptions :: Maybe (HM.HashMap Text Text),
    getTemplateScriptId :: Text,
    getTemplateScriptFound :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON GetTemplateScript where
  parseJSON (Object v) = do
    script <- v .:? "script"
    maybe
      (GetTemplateScript Nothing Nothing Nothing <$> v .: "_id" <*> v .: "found")
      ( \s ->
          GetTemplateScript
            <$> s
              .:? "lang"
            <*> s
              .:? "source"
            <*> s
              .:? "options"
            <*> v
              .: "_id"
            <*> v
              .: "found"
      )
      script
  parseJSON _ = empty

getTemplateScriptLangLens :: Lens' GetTemplateScript (Maybe Text)
getTemplateScriptLangLens = lens getTemplateScriptLang (\x y -> x {getTemplateScriptLang = y})

getTemplateScriptSourceLens :: Lens' GetTemplateScript (Maybe SearchTemplateSource)
getTemplateScriptSourceLens = lens getTemplateScriptSource (\x y -> x {getTemplateScriptSource = y})

getTemplateScriptOptionsLens :: Lens' GetTemplateScript (Maybe (HM.HashMap Text Text))
getTemplateScriptOptionsLens = lens getTemplateScriptOptions (\x y -> x {getTemplateScriptOptions = y})

getTemplateScriptIdLens :: Lens' GetTemplateScript Text
getTemplateScriptIdLens = lens getTemplateScriptId (\x y -> x {getTemplateScriptId = y})

getTemplateScriptFoundLens :: Lens' GetTemplateScript Bool
getTemplateScriptFoundLens = lens getTemplateScriptFound (\x y -> x {getTemplateScriptFound = y})

data DocvalueField
  = DocvalueFieldName FieldName
  | DocvalueFieldNameAndFormat FieldName Text
  deriving stock (Eq, Show)

instance ToJSON DocvalueField where
  toJSON (DocvalueFieldName fn) = toJSON fn
  toJSON (DocvalueFieldNameAndFormat fn ft) = object ["field" .= fn, "format" .= ft]

instance FromJSON DocvalueField where
  parseJSON (String fn) = pure $ DocvalueFieldName $ FieldName fn
  parseJSON (Object o) = DocvalueFieldNameAndFormat <$> o .: "field" <*> o .: "format"
  parseJSON _ = empty

-- ---------------------------------------------------------------------------
-- Search body: runtime mappings (.7.1.1)
-- ---------------------------------------------------------------------------

-- | Runtime field type for a 'RuntimeMapping'. Both Elasticsearch and
-- OpenSearch (via the mappings endpoint) accept the same six types.
data RuntimeType
  = RuntimeTypeBoolean
  | RuntimeTypeDate
  | RuntimeTypeDouble
  | RuntimeTypeKeyword
  | RuntimeTypeLong
  | RuntimeTypeIP
  deriving stock (Eq, Show)

-- | Wire rendering of a 'RuntimeType' value (single source of truth for
-- both 'ToJSON' and 'FromJSON').
runtimeTypeText :: RuntimeType -> Text
runtimeTypeText RuntimeTypeBoolean = "boolean"
runtimeTypeText RuntimeTypeDate = "date"
runtimeTypeText RuntimeTypeDouble = "double"
runtimeTypeText RuntimeTypeKeyword = "keyword"
runtimeTypeText RuntimeTypeLong = "long"
runtimeTypeText RuntimeTypeIP = "ip"

instance ToJSON RuntimeType where
  toJSON = String . runtimeTypeText

instance FromJSON RuntimeType where
  parseJSON (String "boolean") = pure RuntimeTypeBoolean
  parseJSON (String "date") = pure RuntimeTypeDate
  parseJSON (String "double") = pure RuntimeTypeDouble
  parseJSON (String "keyword") = pure RuntimeTypeKeyword
  parseJSON (String "long") = pure RuntimeTypeLong
  parseJSON (String "ip") = pure RuntimeTypeIP
  parseJSON _ = empty

-- | A Painless \/ expression script that computes the runtime field value.
data RuntimeScript = RuntimeScript
  { runtimeScriptSource :: Text,
    runtimeScriptParams :: Maybe (HM.HashMap Text Value),
    runtimeScriptLang :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON RuntimeScript where
  toJSON RuntimeScript {..} =
    omitNulls
      [ "source" .= runtimeScriptSource,
        "params" .= runtimeScriptParams,
        "lang" .= runtimeScriptLang
      ]

instance FromJSON RuntimeScript where
  parseJSON = withObject "RuntimeScript" $ \o ->
    RuntimeScript
      <$> o
        .: "source"
      <*> o
        .:? "params"
      <*> o
        .:? "lang"

-- | Definition of a single runtime field: its type and optional script.
data RuntimeMapping = RuntimeMapping
  { runtimeMappingType :: RuntimeType,
    runtimeMappingScript :: Maybe RuntimeScript
  }
  deriving stock (Eq, Show)

instance ToJSON RuntimeMapping where
  toJSON RuntimeMapping {..} =
    omitNulls
      [ "type" .= runtimeMappingType,
        "script" .= runtimeMappingScript
      ]

instance FromJSON RuntimeMapping where
  parseJSON = withObject "RuntimeMapping" $ \o ->
    RuntimeMapping
      <$> o
        .: "type"
      <*> o
        .:? "script"

-- | A map of field name to 'RuntimeMapping'. Renders as a bare JSON object
-- (not wrapped in a key) so that it can be placed directly under the
-- @\"runtime_mappings\"@ body field.
newtype RuntimeMappings = RuntimeMappings (HM.HashMap Text RuntimeMapping)
  deriving stock (Eq, Show)
  deriving newtype (ToJSON, FromJSON)

-- ---------------------------------------------------------------------------
-- Search body: rescore (.7.1.2)
-- ---------------------------------------------------------------------------

-- | Score combination mode for a 'RescoreQuery'. Controls how the original
-- query score and the rescore query score are merged.
data RescoreScoreMode
  = RescoreScoreModeAvg
  | RescoreScoreModeMax
  | RescoreScoreModeMin
  | RescoreScoreModeTotal
  | RescoreScoreModeMultiply
  deriving stock (Eq, Show)

-- | Wire rendering of a 'RescoreScoreMode'.
rescoreScoreModeText :: RescoreScoreMode -> Text
rescoreScoreModeText RescoreScoreModeAvg = "avg"
rescoreScoreModeText RescoreScoreModeMax = "max"
rescoreScoreModeText RescoreScoreModeMin = "min"
rescoreScoreModeText RescoreScoreModeTotal = "total"
rescoreScoreModeText RescoreScoreModeMultiply = "multiply"

instance ToJSON RescoreScoreMode where
  toJSON = String . rescoreScoreModeText

instance FromJSON RescoreScoreMode where
  parseJSON (String "avg") = pure RescoreScoreModeAvg
  parseJSON (String "max") = pure RescoreScoreModeMax
  parseJSON (String "min") = pure RescoreScoreModeMin
  parseJSON (String "total") = pure RescoreScoreModeTotal
  -- ES accepts "sum" as an alias for "total"
  parseJSON (String "sum") = pure RescoreScoreModeTotal
  parseJSON (String "multiply") = pure RescoreScoreModeMultiply
  parseJSON _ = empty

-- | The rescore query body. Lives under the @\"query\"@ key of a 'Rescore'
-- clause.
data RescoreQuery = RescoreQuery
  { rescoreQueryRescoreQuery :: Query,
    rescoreQueryQueryWeight :: Maybe Double,
    rescoreQueryRescoreQueryWeight :: Maybe Double,
    rescoreQueryScoreMode :: Maybe RescoreScoreMode
  }
  deriving stock (Eq, Show)

instance ToJSON RescoreQuery where
  toJSON RescoreQuery {..} =
    omitNulls
      [ "rescore_query" .= rescoreQueryRescoreQuery,
        "query_weight" .= rescoreQueryQueryWeight,
        "rescore_query_weight" .= rescoreQueryRescoreQueryWeight,
        "score_mode" .= rescoreQueryScoreMode
      ]

instance FromJSON RescoreQuery where
  parseJSON = withObject "RescoreQuery" $ \o ->
    RescoreQuery
      <$> o
        .: "rescore_query"
      <*> o
        .:? "query_weight"
      <*> o
        .:? "rescore_query_weight"
      <*> o
        .:? "score_mode"

-- | A single rescore clause. The top-level @\"rescore\"@ body field is a
-- JSON array of these.
data Rescore = Rescore
  { rescoreWindowSize :: Maybe Int,
    rescoreQueryBody :: RescoreQuery
  }
  deriving stock (Eq, Show)

instance ToJSON Rescore where
  toJSON Rescore {..} =
    omitNulls
      [ "window_size" .= rescoreWindowSize,
        "query" .= rescoreQueryBody
      ]

instance FromJSON Rescore where
  parseJSON = withObject "Rescore" $ \o ->
    Rescore
      <$> o
        .:? "window_size"
      <*> o
        .: "query"

-- ---------------------------------------------------------------------------
-- Search body: collapse (.7.1.3)
-- ---------------------------------------------------------------------------

-- | Configuration for returning inner hits within a collapsed group.
-- Mirrors a subset of the top-level 'Search' hit options. Distinct from
-- "Database.Bloodhound.Internal.Versions.Common.Types.Query"'s @InnerHits@
-- (used by nested queries) which only carries @from@ and @size@; a future
-- refactor could unify the two.
--
-- The @sort@ option is not yet modelled here because 'SortSpec' lacks a
-- 'FromJSON' instance; add it once the Sort module is made round-trippable.
data CollapseInnerHits = CollapseInnerHits
  { collapseInnerHitsName :: Maybe Text,
    collapseInnerHitsSize :: Maybe Int,
    collapseInnerHitsFrom :: Maybe From,
    -- | Second-level collapse applied to this inner_hits group. Per the
    -- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/collapse-search-results.html ES docs>,
    -- nested collapse lives inside @inner_hits@, not at the top level.
    collapseInnerHitsCollapse :: Maybe Collapse
  }
  deriving stock (Eq, Show)

instance ToJSON CollapseInnerHits where
  toJSON CollapseInnerHits {..} =
    omitNulls
      [ "name" .= collapseInnerHitsName,
        "size" .= collapseInnerHitsSize,
        "from" .= collapseInnerHitsFrom,
        "collapse" .= collapseInnerHitsCollapse
      ]

instance FromJSON CollapseInnerHits where
  parseJSON = withObject "CollapseInnerHits" $ \o ->
    CollapseInnerHits
      <$> o
        .:? "name"
      <*> o
        .:? "size"
      <*> o
        .:? "from"
      <*> o
        .:? "collapse"

-- | Field collapsing groups results by a field value, returning only the
-- top-ranked document per group. Second-level collapse is configured on
-- 'collapseInnerHits', not here (per the ES wire format).
data Collapse = Collapse
  { collapseField :: FieldName,
    collapseInnerHits :: Maybe [CollapseInnerHits],
    collapseMaxConcurrentGroupSearches :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON Collapse where
  toJSON Collapse {..} =
    omitNulls
      [ "field" .= collapseField,
        "inner_hits" .= collapseInnerHits,
        "max_concurrent_group_searches" .= collapseMaxConcurrentGroupSearches
      ]

instance FromJSON Collapse where
  parseJSON = withObject "Collapse" $ \o ->
    Collapse
      <$> o
        .: "field"
      <*> o
        .:? "inner_hits"
      <*> o
        .:? "max_concurrent_group_searches"
