{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Elasticsearch Retrievers DSL (ES 8.14+, extended through ES9).
--
-- A retriever is a top-level search-body clause that produces a ranked list
-- of documents. Unlike @\"query\"@, retrievers are /recursive/: compound
-- retrievers (RRF, linear, rescorer, rule, text_similarity_reranker,
-- diversify, pinned) compose the outputs of other retrievers. When
-- 'Search.retriever' is set, it owns the result ranking; 'Search.queryBody'
-- is still sent (under @\"query\"@) for filtering purposes only — the scores
-- come from the retriever.
--
-- The wire shape is a single-key object under @\"retriever\"@, e.g.:
--
-- @
-- { "retriever": { "rrf": { "retrievers": [ ... ], "rank_window_size": 50 } } }
-- @
--
-- See the
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/group/endpoint-search ES9 retriever docs>.
-- The set of modelled kinds mirrors the ES9 @_types.RetrieverContainer@ oneOf:
--
--     * 'RetrieverStandard'   (@standard@)
--     * 'RetrieverKnn'        (@knn@)
--     * 'RetrieverRRF'        (@rrf@)
--     * 'RetrieverTextSimilarity' (@text_similarity_reranker@)
--     * 'RetrieverRule'       (@rule@)
--     * 'RetrieverRescorer'   (@rescorer@)
--     * 'RetrieverLinear'     (@linear@)
--     * 'RetrieverPinned'     (@pinned@)
--     * 'RetrieverDiversify'  (@diversify@)
--
-- /Warning/: Elasticsearch-only. OpenSearch does not recognise the
-- @retriever@ body field and will reject the request if it is set on an
-- OS backend. The field is included in the common record for caller
-- convenience; backend-aware gating is tracked as a follow-up (same
-- situation as 'Search.runtimeMappings').
module Database.Bloodhound.Internal.Versions.Common.Types.Retriever
  ( Retriever (..),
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

    -- * Smart constructors
    mkStandardRetriever,
    mkKnnRetriever,
    mkRrfRetriever,
    mkTextSimilarityRetriever,
    mkRuleRetriever,
    mkRescorerRetriever,
    mkLinearRetriever,
    mkPinnedRetriever,
    mkDiversifyRetriever,
    emptyRetrieverBase,

    -- * Optics
    standardRetrieverQueryLens,
    rrfRetrieversLens,
    rrfRankWindowSizeLens,
    rrfRankConstantLens,
    textSimilarityRetrieverLens,
    textSimilarityFieldLens,
    textSimilarityInferenceTextLens,
    textSimilarityInferenceIdLens,
    textSimilarityRankWindowSizeLens,
    retrieverBaseFilterLens,
    retrieverBaseMinScoreLens,
    retrieverBaseNameLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import Data.List.NonEmpty (NonEmpty (..))
import Data.String (IsString)
import qualified Data.Text as T
import qualified Data.Vector as V
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Aggregation (SearchAfterKey)
import Database.Bloodhound.Internal.Versions.Common.Types.Knn (KnnQueryVectorBuilder)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( DocId (..),
    FieldName (..),
    IndexName (..),
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Filter, Query)

-- | Opaque wrapper for the ES @collapse@ clause on a retriever. ES's
-- 'Collapse' schema lives in "Common.Types.Search", which itself imports
-- this module (for the @retriever@ search field); to avoid a module
-- cycle we preserve @collapse@ as a JSON passthrough, mirroring the
-- @KnnInnerHits@ precedent. Tracked as a follow-up if typed access is
-- needed.
newtype RetrieverCollapse = RetrieverCollapse
  { getRetrieverCollapse :: Value
  }
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Opaque wrapper for a single ES @rescore@ clause inside a
-- 'RescorerRetriever'. Same cycle-avoidance rationale as
-- 'RetrieverCollapse'. Wrap an existing 'Rescore' via 'toJSON'.
newtype RetrieverRescore = RetrieverRescore
  { getRetrieverRescore :: Value
  }
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | A single retriever clause. Exactly one constructor is active per
-- value; the 'ToJSON' instance renders it as the corresponding
-- single-key object (@{"standard": ...}@, @{"knn": ...}@, etc.).
data Retriever
  = -- | @standard@ — wraps a textual 'Query' (or match-all when 'Nothing').
    -- The simplest retriever; usually the leaf of a compound tree.
    RetrieverStandard StandardRetriever
  | -- | @knn@ — vector similarity search. Uses a dedicated 'KnnRetriever'
    -- record (not the top-level 'KnnQuery') because the ES retriever
    -- field-set diverges: it requires @num_candidates@, rejects @boost@
    -- and @inner_hits@, and adds @visit_percentage@ / @rescore_vector@.
    RetrieverKnn KnnRetriever
  | -- | @rrf@ — reciprocal rank fusion of two or more sub-retrievers.
    RetrieverRRF RrfRetriever
  | -- | @text_similarity_reranker@ — reranks an input retriever's output
    -- through an inference endpoint (e.g. a cross-encoder model).
    -- Renamed from @text_similarity@ in ES 8.14; the older key is
    -- deprecated and rejected by this decoder.
    RetrieverTextSimilarity TextSimilarityRetriever
  | -- | @rule@ — applies stored query rules ('RuleRetriever') to the
    -- output of a child retriever. ES 8.16+.
    RetrieverRule RuleRetriever
  | -- | @rescorer@ — re-scores a child retriever's output with one or
    -- more 'Rescore' clauses. ES 8.16+.
    RetrieverRescorer RescorerRetriever
  | -- | @linear@ — weighted linear combination of several child
    -- retrievers (each entry carries its own @weight@ and
    -- 'ScoreNormalizer'). ES 9.0+.
    RetrieverLinear LinearRetriever
  | -- | @pinned@ — promotes fixed documents (by id or by reference) to
    -- the top of a child retriever's output. ES 8.16+.
    RetrieverPinned PinnedRetriever
  | -- | @diversify@ — re-ranks a child retriever's output to increase
    -- result diversity (Maximal Marginal Relevance, @mmr@). ES 8.18+.
    RetrieverDiversify DiversifyRetriever
  deriving stock (Eq, Show)

-- ---------------------------------------------------------------------------
-- RetrieverBase: the @allOf: RetrieverBase@ fields shared by every retriever
-- kind in the ES9 spec (@filter@, @min_score@, @_name@). Embedded (flattened)
-- into each retriever record via the helpers below so the wire shape stays
-- flat — no nested @base@ object is emitted.
-- ---------------------------------------------------------------------------

-- | Shared base fields rendered into every retriever object. Matches
-- @_types.RetrieverBase@ in the ES9 spec.
data RetrieverBase = RetrieverBase
  { rbFilter :: Maybe Filter,
    rbMinScore :: Maybe Double,
    rbName :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'RetrieverBase' with every field set to 'Nothing'. Convenient default
-- for the smart constructors.
emptyRetrieverBase :: RetrieverBase
emptyRetrieverBase = RetrieverBase Nothing Nothing Nothing

-- | Render the base fields as JSON pairs (nulls already included; the
-- surrounding 'omitNulls' call elides them). Used by every retriever
-- 'ToJSON' instance to flatten the base into its own object.
retrieverBasePairs :: RetrieverBase -> [(Key, Value)]
retrieverBasePairs RetrieverBase {..} =
  [ "filter" .= rbFilter,
    "min_score" .= rbMinScore,
    "_name" .= rbName
  ]

-- | Parse the base fields out of a retriever object. Used by every
-- retriever 'FromJSON' instance.
parseRetrieverBase :: Object -> Parser RetrieverBase
parseRetrieverBase o =
  RetrieverBase
    <$> o .:? "filter"
    <*> o .:? "min_score"
    <*> o .:? "_name"

retrieverBaseFilterLens :: Lens' RetrieverBase (Maybe Filter)
retrieverBaseFilterLens = lens rbFilter (\x y -> x {rbFilter = y})

retrieverBaseMinScoreLens :: Lens' RetrieverBase (Maybe Double)
retrieverBaseMinScoreLens = lens rbMinScore (\x y -> x {rbMinScore = y})

retrieverBaseNameLens :: Lens' RetrieverBase (Maybe Text)
retrieverBaseNameLens = lens rbName (\x y -> x {rbName = y})

-- ---------------------------------------------------------------------------
-- standard
-- ---------------------------------------------------------------------------

-- | @standard@ retriever body. Wraps a textual 'Query'; when 'srQuery' is
-- 'Nothing' the server treats it as @match_all@.
data StandardRetriever = StandardRetriever
  { srBase :: RetrieverBase,
    srQuery :: Maybe Query,
    -- | Pagination cursor (sort values of the last hit of the previous
    -- page). Renders as a JSON array; opaque passthrough of the
    -- @search_after@ values the server returned.
    srSearchAfter :: Maybe SearchAfterKey,
    -- | Maximum number of documents to collect per shard.
    srTerminateAfter :: Maybe Int,
    -- | Collapse the top documents by a specified key.
    srCollapse :: Maybe RetrieverCollapse,
    -- | Sort specification controlling document ordering. Opaque
    -- passthrough because 'SortSpec' is encode-only in this codebase
    -- (it has 'ToJSON' but no 'FromJSON'); wrap a 'Sort' via 'toJSON'.
    srSort :: Maybe Value
  }
  deriving stock (Eq, Show)

-- | Smart constructor for 'StandardRetriever' with the base fields cleared
-- and every optional field set to 'Nothing'.
mkStandardRetriever :: Maybe Query -> StandardRetriever
mkStandardRetriever q =
  StandardRetriever
    { srBase = emptyRetrieverBase,
      srQuery = q,
      srSearchAfter = Nothing,
      srTerminateAfter = Nothing,
      srCollapse = Nothing,
      srSort = Nothing
    }

instance ToJSON StandardRetriever where
  toJSON StandardRetriever {..} =
    omitNulls $
      retrieverBasePairs srBase
        <> [ "query" .= srQuery,
             "search_after" .= srSearchAfter,
             "terminate_after" .= srTerminateAfter,
             "collapse" .= srCollapse,
             "sort" .= srSort
           ]

instance FromJSON StandardRetriever where
  parseJSON = withObject "StandardRetriever" $ \o ->
    StandardRetriever
      <$> parseRetrieverBase o
      <*> o .:? "query"
      <*> o .:? "search_after"
      <*> o .:? "terminate_after"
      <*> o .:? "collapse"
      <*> o .:? "sort"

standardRetrieverQueryLens :: Lens' StandardRetriever (Maybe Query)
standardRetrieverQueryLens = lens srQuery (\x y -> x {srQuery = y})

-- ---------------------------------------------------------------------------
-- knn (dedicated retriever record)
-- ---------------------------------------------------------------------------

-- | @knn@ retriever body. Field-set per the ES9 @_types.KnnRetriever@ spec,
-- which differs from the top-level 'KnnQuery': @num_candidates@ / @field@ /
-- @k@ are required server-side (kept 'Maybe' here to match project
-- convention), @boost@ and @inner_hits@ are NOT accepted, and
-- @visit_percentage@ / @rescore_vector@ are retriever-only.
data KnnRetriever = KnnRetriever
  { knnrBase :: RetrieverBase,
    knnrField :: FieldName,
    -- | Static query vector. One of 'knnrQueryVector' or
    -- 'knnrQueryVectorBuilder' must be supplied; both 'Nothing' will be
    -- rejected by the server.
    knnrQueryVector :: Maybe [Double],
    knnrQueryVectorBuilder :: Maybe KnnQueryVectorBuilder,
    knnrK :: Maybe Int,
    knnrNumCandidates :: Maybe Int,
    knnrSimilarity :: Maybe Double,
    -- | Percentage of vectors to explore per shard (bbq_disk). ES 9.2+.
    knnrVisitPercentage :: Maybe Double,
    -- | Oversampling / rescoring for quantized vectors. ES 8.18+.
    knnrRescoreVector :: Maybe RescoreVector
  }
  deriving stock (Eq, Show)

-- | Smart constructor for 'KnnRetriever'. Only the @field@ is fixed; the
-- caller should set exactly one of 'knnrQueryVector' /
-- 'knnrQueryVectorBuilder' and the required @k@ / @knnrNumCandidates'.
mkKnnRetriever :: FieldName -> KnnRetriever
mkKnnRetriever f =
  KnnRetriever
    { knnrBase = emptyRetrieverBase,
      knnrField = f,
      knnrQueryVector = Nothing,
      knnrQueryVectorBuilder = Nothing,
      knnrK = Nothing,
      knnrNumCandidates = Nothing,
      knnrSimilarity = Nothing,
      knnrVisitPercentage = Nothing,
      knnrRescoreVector = Nothing
    }

instance ToJSON KnnRetriever where
  toJSON KnnRetriever {..} =
    omitNulls $
      retrieverBasePairs knnrBase
        <> [ "field" .= knnrField,
             "query_vector" .= knnrQueryVector,
             "query_vector_builder" .= knnrQueryVectorBuilder,
             "k" .= knnrK,
             "num_candidates" .= knnrNumCandidates,
             "similarity" .= knnrSimilarity,
             "visit_percentage" .= knnrVisitPercentage,
             "rescore_vector" .= knnrRescoreVector
           ]

instance FromJSON KnnRetriever where
  parseJSON = withObject "KnnRetriever" $ \o ->
    KnnRetriever
      <$> parseRetrieverBase o
      <*> o .: "field"
      <*> o .:? "query_vector"
      <*> o .:? "query_vector_builder"
      <*> o .:? "k"
      <*> o .:? "num_candidates"
      <*> o .:? "similarity"
      <*> o .:? "visit_percentage"
      <*> o .:? "rescore_vector"

-- | Oversampling factor applied to @k@ for approximate kNN search over
-- quantized vectors. Matches @_types.RescoreVector@. @oversample@ is
-- required.
newtype RescoreVector = RescoreVector
  { rvOversample :: Double
  }
  deriving stock (Eq, Show)

instance ToJSON RescoreVector where
  toJSON (RescoreVector o) = object ["oversample" .= o]

instance FromJSON RescoreVector where
  parseJSON = withObject "RescoreVector" $ \o ->
    RescoreVector <$> o .: "oversample"

-- ---------------------------------------------------------------------------
-- rrf
-- ---------------------------------------------------------------------------

-- | @rrf@ retriever body. Combines two or more sub-retrievers using
-- reciprocal rank fusion. The server requires at least two retrievers
-- for fusion to be meaningful; the 'NonEmpty' encodes \"at least one\"
-- but the ES-side invariant is @>= 2@.
data RrfRetriever = RrfRetriever
  { rrfBase :: RetrieverBase,
    rrfRetrievers :: NonEmpty RrfRetrieverEntry,
    -- | Cap on the number of candidates pulled from each input retriever
    -- before fusion. Defaults to the search's @size@ server-side.
    rrfRankWindowSize :: Maybe Int,
    -- | Rank constant for classic RRF (default 60 server-side).
    rrfRankConstant :: Maybe Int,
    -- | Optional server-side query string used when the RRF inputs need
    -- a textual context. ES 8.14+.
    rrfQuery :: Maybe Text,
    -- | Optional field list for the RRF composition. ES 8.14+.
    rrfFields :: Maybe [FieldName]
  }
  deriving stock (Eq, Show)

-- | Smart constructor for 'RrfRetriever'. Caller supplies the
-- 'NonEmpty' list of entries; everything else defaults to 'Nothing'.
mkRrfRetriever :: NonEmpty RrfRetrieverEntry -> RrfRetriever
mkRrfRetriever entries =
  RrfRetriever
    { rrfBase = emptyRetrieverBase,
      rrfRetrievers = entries,
      rrfRankWindowSize = Nothing,
      rrfRankConstant = Nothing,
      rrfQuery = Nothing,
      rrfFields = Nothing
    }

instance ToJSON RrfRetriever where
  toJSON RrfRetriever {..} =
    omitNulls $
      retrieverBasePairs rrfBase
        <> [ "retrievers" .= toList rrfRetrievers,
             "rank_window_size" .= rrfRankWindowSize,
             "rank_constant" .= rrfRankConstant,
             "query" .= rrfQuery,
             "fields" .= rrfFields
           ]

instance FromJSON RrfRetriever where
  parseJSON = withObject "RrfRetriever" $ \o ->
    RrfRetriever
      <$> parseRetrieverBase o
      <*> o .: "retrievers"
      <*> o .:? "rank_window_size"
      <*> o .:? "rank_constant"
      <*> o .:? "query"
      <*> o .:? "fields"

-- | A single entry of an 'RrfRetriever.rrfRetrievers' array. ES accepts
-- two shapes:
--
--   * /Bare/ (backward compatible): the retriever object directly, e.g.
--     @{ "standard": { ... } }@. Encoded as 'RrfRetrieverEntryBare'.
--
--   * /Weighted/: an explicit @{ "retriever": ..., "weight": N }@ wrapper
--     giving this input a blend weight (default @1.0@). Encoded as
--     'RrfRetrieverEntryWeighted'.
--
-- Decoding dispatches on the presence of a @retriever@ key.
data RrfRetrieverEntry
  = RrfRetrieverEntryBare Retriever
  | RrfRetrieverEntryWeighted Retriever (Maybe Double)
  deriving stock (Eq, Show)

instance ToJSON RrfRetrieverEntry where
  toJSON (RrfRetrieverEntryBare r) = toJSON r
  toJSON (RrfRetrieverEntryWeighted r w) =
    omitNulls ["retriever" .= r, "weight" .= w]

instance FromJSON RrfRetrieverEntry where
  parseJSON v = withObject "RrfRetrieverEntry" dispatch v
    where
      dispatch o
        | KM.member "retriever" o =
            RrfRetrieverEntryWeighted
              <$> o .: "retriever"
              <*> o .:? "weight"
        | otherwise = RrfRetrieverEntryBare <$> parseJSON v

rrfRetrieversLens :: Lens' RrfRetriever (NonEmpty RrfRetrieverEntry)
rrfRetrieversLens = lens rrfRetrievers (\x y -> x {rrfRetrievers = y})

rrfRankWindowSizeLens :: Lens' RrfRetriever (Maybe Int)
rrfRankWindowSizeLens = lens rrfRankWindowSize (\x y -> x {rrfRankWindowSize = y})

rrfRankConstantLens :: Lens' RrfRetriever (Maybe Int)
rrfRankConstantLens = lens rrfRankConstant (\x y -> x {rrfRankConstant = y})

-- ---------------------------------------------------------------------------
-- text_similarity_reranker
-- ---------------------------------------------------------------------------

-- | @text_similarity_reranker@ retriever body. Reranks the output of an
-- input retriever using a learned model exposed via an inference
-- endpoint.
data TextSimilarityRetriever = TextSimilarityRetriever
  { tsBase :: RetrieverBase,
    -- | Input retriever whose output is reranked. Required.
    tsRetriever :: Retriever,
    -- | Semantic-text field whose value is fed to the reranker. Required.
    tsField :: FieldName,
    -- | Text passed to the reranker as the similarity query. Required.
    tsInferenceText :: Text,
    -- | Inference endpoint ID (e.g. @.rerank_v1@). Optional since ES
    -- 8.14 — when omitted, the field-level @semantic_text@ inference
    -- config is used.
    tsInferenceId :: Maybe Text,
    -- | Cap on the number of candidates pulled from the input retriever
    -- before reranking.
    tsRankWindowSize :: Maybe Int,
    -- | When set, rerank only the best matching chunks of each document.
    -- ES 9.2+.
    tsChunkRescorer :: Maybe ChunkRescorer
  }
  deriving stock (Eq, Show)

-- | Smart constructor for 'TextSimilarityRetriever'. The retriever, field,
-- and inference text are required; the rest default to 'Nothing'.
mkTextSimilarityRetriever ::
  Retriever ->
  FieldName ->
  Text ->
  TextSimilarityRetriever
mkTextSimilarityRetriever r f t =
  TextSimilarityRetriever
    { tsBase = emptyRetrieverBase,
      tsRetriever = r,
      tsField = f,
      tsInferenceText = t,
      tsInferenceId = Nothing,
      tsRankWindowSize = Nothing,
      tsChunkRescorer = Nothing
    }

instance ToJSON TextSimilarityRetriever where
  toJSON TextSimilarityRetriever {..} =
    omitNulls $
      retrieverBasePairs tsBase
        <> [ "retriever" .= tsRetriever,
             "field" .= tsField,
             "inference_text" .= tsInferenceText,
             "inference_id" .= tsInferenceId,
             "rank_window_size" .= tsRankWindowSize,
             "chunk_rescorer" .= tsChunkRescorer
           ]

instance FromJSON TextSimilarityRetriever where
  parseJSON = withObject "TextSimilarityRetriever" $ \o ->
    TextSimilarityRetriever
      <$> parseRetrieverBase o
      <*> o .: "retriever"
      <*> o .: "field"
      <*> o .: "inference_text"
      <*> o .:? "inference_id"
      <*> o .:? "rank_window_size"
      <*> o .:? "chunk_rescorer"

textSimilarityRetrieverLens :: Lens' TextSimilarityRetriever Retriever
textSimilarityRetrieverLens = lens tsRetriever (\x y -> x {tsRetriever = y})

textSimilarityFieldLens :: Lens' TextSimilarityRetriever FieldName
textSimilarityFieldLens = lens tsField (\x y -> x {tsField = y})

textSimilarityInferenceTextLens :: Lens' TextSimilarityRetriever Text
textSimilarityInferenceTextLens =
  lens tsInferenceText (\x y -> x {tsInferenceText = y})

textSimilarityInferenceIdLens :: Lens' TextSimilarityRetriever (Maybe Text)
textSimilarityInferenceIdLens =
  lens tsInferenceId (\x y -> x {tsInferenceId = y})

textSimilarityRankWindowSizeLens :: Lens' TextSimilarityRetriever (Maybe Int)
textSimilarityRankWindowSizeLens =
  lens tsRankWindowSize (\x y -> x {tsRankWindowSize = y})

-- ---------------------------------------------------------------------------
-- rule
-- ---------------------------------------------------------------------------

-- | Opaque identifier for a stored query ruleset (the
-- @\/_query_rules\/{ruleset_id}@ resource). Local to the retriever module
-- so that 'Common' does not depend on the ES8-specific 'RulesetId'.
newtype RetrieverRulesetId = RetrieverRulesetId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unRetrieverRulesetId :: RetrieverRulesetId -> Text
unRetrieverRulesetId (RetrieverRulesetId x) = x

-- | @rule@ retriever body. Evaluates the stored rules in one or more
-- rulesets against 'ruleMatchCriteria', and applies the first matching
-- rule's actions to the output of a child retriever. ES 8.16+.
data RuleRetriever = RuleRetriever
  { ruleBase :: RetrieverBase,
    -- | Ruleset IDs to evaluate. Spec allows either a single id or an
    -- array; both are decoded, always encoded as an array.
    ruleRulesetIds :: NonEmpty RetrieverRulesetId,
    -- | Opaque match-criteria map (@{ "key": "value", ... }@) the rules
    -- match against. Required server-side.
    ruleMatchCriteria :: Object,
    -- | Child retriever whose output rules are applied to. Required.
    ruleRetriever :: Retriever,
    ruleRankWindowSize :: Maybe Int
  }
  deriving stock (Eq, Show)

-- | Smart constructor for 'RuleRetriever'.
mkRuleRetriever ::
  NonEmpty RetrieverRulesetId ->
  Object ->
  Retriever ->
  RuleRetriever
mkRuleRetriever ids criteria r =
  RuleRetriever
    { ruleBase = emptyRetrieverBase,
      ruleRulesetIds = ids,
      ruleMatchCriteria = criteria,
      ruleRetriever = r,
      ruleRankWindowSize = Nothing
    }

instance ToJSON RuleRetriever where
  toJSON RuleRetriever {..} =
    omitNulls $
      retrieverBasePairs ruleBase
        <> [ "ruleset_ids" .= toList ruleRulesetIds,
             "match_criteria" .= ruleMatchCriteria,
             "retriever" .= ruleRetriever,
             "rank_window_size" .= ruleRankWindowSize
           ]

instance FromJSON RuleRetriever where
  parseJSON = withObject "RuleRetriever" $ \o -> do
    base <- parseRetrieverBase o
    -- ES encodes ruleset_ids as either a bare id or an array of ids.
    ids <-
      o .: "ruleset_ids" >>= \case
        Array xs
          | not (null xs) -> do
              parsed <- traverse parseJSON (V.toList xs) :: Parser [RetrieverRulesetId]
              case parsed of
                (y : ys) -> pure (y :| ys)
                [] -> fail "ruleset_ids: empty array"
        other -> do
          single <- parseJSON other :: Parser RetrieverRulesetId
          pure (single :| [])
    criteria <- o .: "match_criteria"
    r <- o .: "retriever"
    window <- o .:? "rank_window_size"
    pure $ RuleRetriever base ids criteria r window

-- ---------------------------------------------------------------------------
-- rescorer
-- ---------------------------------------------------------------------------

-- | @rescorer@ retriever body. Re-scores the output of a child retriever
-- with one or more 'Rescore' clauses. ES 8.16+.
data RescorerRetriever = RescorerRetriever
  { rescorerBase :: RetrieverBase,
    -- | Child retriever whose output is rescored. Required.
    rescorerRetriever :: Retriever,
    -- | One or more rescore clauses. Spec allows a single object or an
    -- array; both are decoded, always encoded as an array.
    rescorerRescore :: NonEmpty RetrieverRescore
  }
  deriving stock (Eq, Show)

-- | Smart constructor for 'RescorerRetriever'.
mkRescorerRetriever ::
  Retriever ->
  NonEmpty RetrieverRescore ->
  RescorerRetriever
mkRescorerRetriever r rescores =
  RescorerRetriever
    { rescorerBase = emptyRetrieverBase,
      rescorerRetriever = r,
      rescorerRescore = rescores
    }

instance ToJSON RescorerRetriever where
  toJSON RescorerRetriever {..} =
    omitNulls $
      retrieverBasePairs rescorerBase
        <> [ "retriever" .= rescorerRetriever,
             "rescore" .= toList rescorerRescore
           ]

instance FromJSON RescorerRetriever where
  parseJSON = withObject "RescorerRetriever" $ \o -> do
    base <- parseRetrieverBase o
    r <- o .: "retriever"
    -- ES encodes rescore as either a single object or an array.
    rescore <-
      o .: "rescore" >>= \case
        Array xs
          | not (null xs) -> do
              parsed <- traverse parseJSON (V.toList xs) :: Parser [RetrieverRescore]
              case parsed of
                (y : ys) -> pure (y :| ys)
                [] -> fail "rescore: empty array"
        other -> do
          single <- parseJSON other :: Parser RetrieverRescore
          pure (single :| [])
    pure $ RescorerRetriever base r rescore

-- ---------------------------------------------------------------------------
-- linear
-- ---------------------------------------------------------------------------

-- | Score normalizer applied to a child retriever's scores before linear
-- combination. Matches @_types.ScoreNormalizer@.
data ScoreNormalizer
  = NoNormalizer
  | MinMaxNormalizer
  | L2NormNormalizer
  deriving stock (Eq, Show)

instance ToJSON ScoreNormalizer where
  toJSON NoNormalizer = String "none"
  toJSON MinMaxNormalizer = String "minmax"
  toJSON L2NormNormalizer = String "l2_norm"

instance FromJSON ScoreNormalizer where
  parseJSON = withText "ScoreNormalizer" $ \case
    "none" -> pure NoNormalizer
    "minmax" -> pure MinMaxNormalizer
    "l2_norm" -> pure L2NormNormalizer
    other -> fail $ "Unknown score normalizer: " <> T.unpack other

-- | A single weighted input of a 'LinearRetriever'. All three fields are
-- required server-side per @_types.InnerRetriever@.
data LinearRetrieverEntry = LinearRetrieverEntry
  { lreRetriever :: Retriever,
    lreWeight :: Double,
    lreNormalizer :: ScoreNormalizer
  }
  deriving stock (Eq, Show)

instance ToJSON LinearRetrieverEntry where
  toJSON LinearRetrieverEntry {..} =
    object
      [ "retriever" .= lreRetriever,
        "weight" .= lreWeight,
        "normalizer" .= lreNormalizer
      ]

instance FromJSON LinearRetrieverEntry where
  parseJSON = withObject "LinearRetrieverEntry" $ \o ->
    LinearRetrieverEntry
      <$> o .: "retriever"
      <*> o .: "weight"
      <*> o .: "normalizer"

-- | @linear@ retriever body. Combines several child retrievers via a
-- weighted linear combination of (optionally normalized) scores. ES 9.0+.
data LinearRetriever = LinearRetriever
  { linearBase :: RetrieverBase,
    linearRetrievers :: [LinearRetrieverEntry],
    linearRankWindowSize :: Maybe Int,
    linearQuery :: Maybe Text,
    linearFields :: Maybe [FieldName],
    -- | Optional top-level normalizer applied after combination.
    linearNormalizer :: Maybe ScoreNormalizer
  }
  deriving stock (Eq, Show)

-- | Smart constructor for 'LinearRetriever'.
mkLinearRetriever :: [LinearRetrieverEntry] -> LinearRetriever
mkLinearRetriever entries =
  LinearRetriever
    { linearBase = emptyRetrieverBase,
      linearRetrievers = entries,
      linearRankWindowSize = Nothing,
      linearQuery = Nothing,
      linearFields = Nothing,
      linearNormalizer = Nothing
    }

instance ToJSON LinearRetriever where
  toJSON LinearRetriever {..} =
    omitNulls $
      retrieverBasePairs linearBase
        <> [ "retrievers" .= linearRetrievers,
             "rank_window_size" .= linearRankWindowSize,
             "query" .= linearQuery,
             "fields" .= linearFields,
             "normalizer" .= linearNormalizer
           ]

instance FromJSON LinearRetriever where
  parseJSON = withObject "LinearRetriever" $ \o ->
    LinearRetriever
      <$> parseRetrieverBase o
      <*> o .:? "retrievers" .!= []
      <*> o .:? "rank_window_size"
      <*> o .:? "query"
      <*> o .:? "fields"
      <*> o .:? "normalizer"

-- ---------------------------------------------------------------------------
-- pinned
-- ---------------------------------------------------------------------------

-- | A document reference pinned to the top of the results. Matches
-- @_types.SpecifiedDocument@; @index@ is optional, @id@ is required.
-- Named @SpecifiedDocument@ (not @PinnedDocument@) to match the spec and
-- to avoid a record-field clash with the pre-existing 'PinnedDoc' of the
-- Query Rules API.
data SpecifiedDocument = SpecifiedDocument
  { sdIndex :: Maybe IndexName,
    sdId :: DocId
  }
  deriving stock (Eq, Show)

instance ToJSON SpecifiedDocument where
  toJSON SpecifiedDocument {..} =
    omitNulls ["_index" .= sdIndex, "_id" .= sdId]

instance FromJSON SpecifiedDocument where
  parseJSON = withObject "SpecifiedDocument" $ \o ->
    SpecifiedDocument
      <$> o .:? "_index"
      <*> o .: "_id"

-- | @pinned@ retriever body. Promotes fixed documents (by id or by
-- reference) to the top of a child retriever's output. ES 8.16+.
data PinnedRetriever = PinnedRetriever
  { pinnedBase :: RetrieverBase,
    -- | Child retriever whose output is pinned onto. Required.
    pinnedRetriever :: Retriever,
    -- | Document ids to pin to the top.
    pinnedIds :: Maybe [Text],
    -- | Document references (index+id) to pin to the top.
    pinnedDocs :: Maybe [SpecifiedDocument],
    pinnedRankWindowSize :: Maybe Int
  }
  deriving stock (Eq, Show)

-- | Smart constructor for 'PinnedRetriever'.
mkPinnedRetriever :: Retriever -> PinnedRetriever
mkPinnedRetriever r =
  PinnedRetriever
    { pinnedBase = emptyRetrieverBase,
      pinnedRetriever = r,
      pinnedIds = Nothing,
      pinnedDocs = Nothing,
      pinnedRankWindowSize = Nothing
    }

instance ToJSON PinnedRetriever where
  toJSON PinnedRetriever {..} =
    omitNulls $
      retrieverBasePairs pinnedBase
        <> [ "retriever" .= pinnedRetriever,
             "ids" .= pinnedIds,
             "docs" .= pinnedDocs,
             "rank_window_size" .= pinnedRankWindowSize
           ]

instance FromJSON PinnedRetriever where
  parseJSON = withObject "PinnedRetriever" $ \o ->
    PinnedRetriever
      <$> parseRetrieverBase o
      <*> o .: "retriever"
      <*> o .:? "ids"
      <*> o .:? "docs"
      <*> o .:? "rank_window_size"

-- ---------------------------------------------------------------------------
-- diversify
-- ---------------------------------------------------------------------------

-- | Diversification strategy. Only @mmr@ (Maximal Marginal Relevance) is
-- documented in the ES9 spec.
data DiversifyType
  = DiversifyMMR
  deriving stock (Eq, Show)

instance ToJSON DiversifyType where
  toJSON DiversifyMMR = String "mmr"

instance FromJSON DiversifyType where
  parseJSON = withText "DiversifyType" $ \case
    "mmr" -> pure DiversifyMMR
    other -> fail $ "Unknown diversify type: " <> T.unpack other

-- | @diversify@ retriever body. Re-ranks a child retriever's output to
-- increase diversity via MMR. ES 8.18+.
data DiversifyRetriever = DiversifyRetriever
  { diversifyBase :: RetrieverBase,
    -- | Diversification strategy. Required.
    diversifyType :: DiversifyType,
    -- | Document field on which to diversify. Required.
    diversifyField :: FieldName,
    -- | Child retriever whose output is diversified. Required.
    diversifyRetriever :: Retriever,
    -- | Number of top documents to return after diversification.
    diversifySize :: Maybe Int,
    diversifyRankWindowSize :: Maybe Int,
    -- | Static query vector used for diversity scoring.
    diversifyQueryVector :: Maybe [Double],
    -- | Model-based query vector builder.
    diversifyQueryVectorBuilder :: Maybe KnnQueryVectorBuilder,
    -- | Relevance/diversity trade-off for MMR. @0.0@ = pure diversity,
    -- @1.0@ = pure relevance. Required for MMR server-side.
    diversifyLambda :: Maybe Double
  }
  deriving stock (Eq, Show)

-- | Smart constructor for 'DiversifyRetriever' defaulting to the only
-- documented 'DiversifyType' (MMR).
mkDiversifyRetriever :: FieldName -> Retriever -> DiversifyRetriever
mkDiversifyRetriever f r =
  DiversifyRetriever
    { diversifyBase = emptyRetrieverBase,
      diversifyType = DiversifyMMR,
      diversifyField = f,
      diversifyRetriever = r,
      diversifySize = Nothing,
      diversifyRankWindowSize = Nothing,
      diversifyQueryVector = Nothing,
      diversifyQueryVectorBuilder = Nothing,
      diversifyLambda = Nothing
    }

instance ToJSON DiversifyRetriever where
  toJSON DiversifyRetriever {..} =
    omitNulls $
      retrieverBasePairs diversifyBase
        <> [ "type" .= diversifyType,
             "field" .= diversifyField,
             "retriever" .= diversifyRetriever,
             "size" .= diversifySize,
             "rank_window_size" .= diversifyRankWindowSize,
             "query_vector" .= diversifyQueryVector,
             "query_vector_builder" .= diversifyQueryVectorBuilder,
             "lambda" .= diversifyLambda
           ]

instance FromJSON DiversifyRetriever where
  parseJSON = withObject "DiversifyRetriever" $ \o ->
    DiversifyRetriever
      <$> parseRetrieverBase o
      <*> o .: "type"
      <*> o .: "field"
      <*> o .: "retriever"
      <*> o .:? "size"
      <*> o .:? "rank_window_size"
      <*> o .:? "query_vector"
      <*> o .:? "query_vector_builder"
      <*> o .:? "lambda"

-- ---------------------------------------------------------------------------
-- chunk_rescorer (for text_similarity_reranker)
-- ---------------------------------------------------------------------------

-- | Chunking strategy for a 'ChunkRescorer'. Matches the @strategy@ field
-- of @_types.mapping.ChunkRescorerChunkingSettings@.
data ChunkRescorerChunkingStrategy
  = ChunkingStrategySentence
  | ChunkingStrategyWord
  | ChunkingStrategyNone
  | ChunkingStrategyRecursive
  deriving stock (Eq, Show)

instance ToJSON ChunkRescorerChunkingStrategy where
  toJSON ChunkingStrategySentence = String "sentence"
  toJSON ChunkingStrategyWord = String "word"
  toJSON ChunkingStrategyNone = String "none"
  toJSON ChunkingStrategyRecursive = String "recursive"

instance FromJSON ChunkRescorerChunkingStrategy where
  parseJSON = withText "ChunkRescorerChunkingStrategy" $ \case
    "sentence" -> pure ChunkingStrategySentence
    "word" -> pure ChunkingStrategyWord
    "none" -> pure ChunkingStrategyNone
    "recursive" -> pure ChunkingStrategyRecursive
    other -> fail $ "Unknown chunking strategy: " <> T.unpack other

-- | Chunking settings applied when rescoring only the best matching
-- chunks. @max_chunk_size@ is required server-side.
data ChunkRescorerChunkingSettings = ChunkRescorerChunkingSettings
  { crcsMaxChunkSize :: Int,
    crcsOverlap :: Maybe Int,
    crcsSentenceOverlap :: Maybe Int,
    crcsSeparatorGroup :: Maybe Text,
    crcsSeparators :: Maybe [Text],
    crcsStrategy :: Maybe ChunkRescorerChunkingStrategy
  }
  deriving stock (Eq, Show)

instance ToJSON ChunkRescorerChunkingSettings where
  toJSON ChunkRescorerChunkingSettings {..} =
    omitNulls
      [ "max_chunk_size" .= crcsMaxChunkSize,
        "overlap" .= crcsOverlap,
        "sentence_overlap" .= crcsSentenceOverlap,
        "separator_group" .= crcsSeparatorGroup,
        "separators" .= crcsSeparators,
        "strategy" .= crcsStrategy
      ]

instance FromJSON ChunkRescorerChunkingSettings where
  parseJSON = withObject "ChunkRescorerChunkingSettings" $ \o ->
    ChunkRescorerChunkingSettings
      <$> o .: "max_chunk_size"
      <*> o .:? "overlap"
      <*> o .:? "sentence_overlap"
      <*> o .:? "separator_group"
      <*> o .:? "separators"
      <*> o .:? "strategy"

-- | When set on a 'TextSimilarityRetriever', rerank only the best matching
-- chunks of each document. ES 9.2+.
data ChunkRescorer = ChunkRescorer
  { crSize :: Maybe Int,
    crChunkingSettings :: Maybe ChunkRescorerChunkingSettings
  }
  deriving stock (Eq, Show)

instance ToJSON ChunkRescorer where
  toJSON ChunkRescorer {..} =
    omitNulls
      [ "size" .= crSize,
        "chunking_settings" .= crChunkingSettings
      ]

instance FromJSON ChunkRescorer where
  parseJSON = withObject "ChunkRescorer" $ \o ->
    ChunkRescorer
      <$> o .:? "size"
      <*> o .:? "chunking_settings"

-- ---------------------------------------------------------------------------
-- Retriever sum-type wire encoding
-- ---------------------------------------------------------------------------

-- | First-key discriminator for the 'Retriever' sum. Used by both
-- 'ToJSON' (to pick the wrapping key) and 'FromJSON' (to dispatch).
retrieverTag :: Retriever -> (AK.Key, Value)
retrieverTag (RetrieverStandard r) = ("standard", toJSON r)
retrieverTag (RetrieverKnn r) = ("knn", toJSON r)
retrieverTag (RetrieverRRF r) = ("rrf", toJSON r)
retrieverTag (RetrieverTextSimilarity r) = ("text_similarity_reranker", toJSON r)
retrieverTag (RetrieverRule r) = ("rule", toJSON r)
retrieverTag (RetrieverRescorer r) = ("rescorer", toJSON r)
retrieverTag (RetrieverLinear r) = ("linear", toJSON r)
retrieverTag (RetrieverPinned r) = ("pinned", toJSON r)
retrieverTag (RetrieverDiversify r) = ("diversify", toJSON r)

instance ToJSON Retriever where
  toJSON r = object [tag .= body]
    where
      (tag, body) = retrieverTag r

instance FromJSON Retriever where
  parseJSON v = withObject "Retriever" (dispatch . KM.toList) v
    where
      dispatch [(tag, body)] =
        case AK.toText tag of
          "standard" -> RetrieverStandard <$> parseJSON body
          "knn" -> RetrieverKnn <$> parseJSON body
          "rrf" -> RetrieverRRF <$> parseJSON body
          "text_similarity_reranker" -> RetrieverTextSimilarity <$> parseJSON body
          "rule" -> RetrieverRule <$> parseJSON body
          "rescorer" -> RetrieverRescorer <$> parseJSON body
          "linear" -> RetrieverLinear <$> parseJSON body
          "pinned" -> RetrieverPinned <$> parseJSON body
          "diversify" -> RetrieverDiversify <$> parseJSON body
          other ->
            fail $
              "Unknown retriever tag: "
                <> T.unpack other
                <> ". Expected one of: standard, knn, rrf, text_similarity_reranker, rule, rescorer, linear, pinned, diversify."
      dispatch other =
        fail $
          "Retriever: expected a single-key object, got "
            <> show (length other)
            <> " keys: "
            <> show (map (AK.toText . fst) other)
