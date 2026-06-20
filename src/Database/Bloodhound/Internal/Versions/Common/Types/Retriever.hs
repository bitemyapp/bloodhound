{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Elasticsearch Retrievers DSL (ES 8.14+).
--
-- A retriever is a top-level search-body clause that produces a ranked list
-- of documents. Unlike @\"query\"@, retrievers are /recursive/: compound
-- retrievers (RRF, text_similarity_reranker) compose the outputs of other
-- retrievers. When 'Search.retriever' is set, it owns the result ranking;
-- 'Search.queryBody' is still sent (under @\"query\"@) for filtering
-- purposes only — the scores come from the retriever.
--
-- The wire shape is a single-key object under @\"retriever\"@, e.g.:
--
-- @
-- { "retriever": { "rrf": { "retrievers": [ ... ], "rank_window_size": 50 } } }
-- @
--
-- See the
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-retrieve.html ES docs>.
--
-- /Scope note/: this module models the three most common retriever types —
-- @standard@, @knn@, @rrf@, and @text_similarity_reranker@. The remaining
-- retriever types (@rule@, @linear@, @pinned@, @diversify@) are tracked as
-- follow-up beads.
--
-- /Warning/: Elasticsearch-only. OpenSearch does not recognise the
-- @retriever@ body field and will reject the request if it is set on an
-- OS backend. The field is included in the common record for caller
-- convenience; backend-aware gating is tracked as a follow-up (same
-- situation as 'Search.runtimeMappings').
module Database.Bloodhound.Internal.Versions.Common.Types.Retriever
  ( Retriever (..),
    StandardRetriever (..),
    RrfRetriever (..),
    TextSimilarityRetriever (..),

    -- * Optics
    standardRetrieverQueryLens,
    standardRetrieverFieldsLens,
    rrfRetrieversLens,
    rrfRankWindowSizeLens,
    rrfRankConstantLens,
    textSimilarityRetrieverLens,
    textSimilarityFieldLens,
    textSimilarityInferenceTextLens,
    textSimilarityInferenceIdLens,
    textSimilarityRankWindowSizeLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Knn (KnnQuery)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( FieldName (..),
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Query)

-- | A single retriever clause. Exactly one constructor is active per
-- value; the 'ToJSON' instance renders it as the corresponding
-- single-key object (@{"standard": ...}@, @{"knn": ...}@, etc.).
--
-- /Limitation/: ES allows a @weight@ field on each entry of an
-- 'RrfRetriever.rrfRetrievers' array (per-input blend weight). The
-- current sum type cannot represent weighted inputs. Tracked as a
-- follow-up.
data Retriever
  = -- | @standard@ — wraps a textual 'Query' (or match-all when 'Nothing').
    -- The simplest retriever; usually the leaf of an RRF tree.
    RetrieverStandard StandardRetriever
  | -- | @knn@ — vector similarity search. Reuses the existing 'KnnQuery'
    -- shape, which is byte-identical to the standalone @\"knn\"@ array
    -- clause but lives under @retriever.knn@ instead of at the top level.
    --
    -- /Field-set divergence/: the ES knn retriever requires @num_candidates@
    -- (no default) and does not accept @window_bytes@, @boost@, or
    -- @inner_hits@. 'KnnQuery' carries all four as optional fields.
    -- Setting @knnWindowBytes@, @knnBoost@, or @knnInnerHits@ will be
    -- silently dropped or rejected by ES at query time, and leaving
    -- @knnNumCandidates = Nothing@ will be rejected as missing-required.
    -- A future bead may split this into a dedicated knn-retriever record.
    RetrieverKnn KnnQuery
  | -- | @rrf@ — reciprocal rank fusion of two or more sub-retrievers.
    RetrieverRRF RrfRetriever
  | -- | @text_similarity_reranker@ — reranks an input retriever's output
    -- through an inference endpoint (e.g. a cross-encoder model).
    -- Renamed from @text_similarity@ in ES 8.14; the older key is
    -- deprecated.
    RetrieverTextSimilarity TextSimilarityRetriever
  deriving stock (Eq, Show)

-- | @standard@ retriever body. Wraps a textual 'Query'; when 'srQuery' is
-- 'Nothing' the server treats it as @match_all@.
--
-- /Fields not yet modelled@: @filter@, @min_score@, @_name@,
-- @search_after@, @terminate_after@, @collapse@ (all optional per the ES
-- spec). Tracked as a follow-up.
data StandardRetriever = StandardRetriever
  { srQuery :: Maybe Query,
    -- | Controls which fields are loaded per hit. Mirrors the simple
    -- (string-list) form of 'Database.Bloodhound.Internal.Versions.Common.Types.Search.fields';
    -- the object form (@{"field": ..., "format": ...}@) is not yet
    -- modelled here.
    srFields :: Maybe [FieldName]
  }
  deriving stock (Eq, Show)

instance ToJSON StandardRetriever where
  toJSON StandardRetriever {..} =
    omitNulls
      [ "query" .= srQuery,
        "fields" .= srFields
      ]

instance FromJSON StandardRetriever where
  parseJSON = withObject "StandardRetriever" $ \o ->
    StandardRetriever
      <$> o
        .:? "query"
      <*> o
        .:? "fields"

standardRetrieverQueryLens :: Lens' StandardRetriever (Maybe Query)
standardRetrieverQueryLens = lens srQuery (\x y -> x {srQuery = y})

standardRetrieverFieldsLens :: Lens' StandardRetriever (Maybe [FieldName])
standardRetrieverFieldsLens = lens srFields (\x y -> x {srFields = y})

-- | @rrf@ retriever body. Combines two or more sub-retrievers using
-- reciprocal rank fusion. The server requires at least two retrievers
-- for fusion to be meaningful; the 'NonEmpty' encodes \"at least one\"
-- but the ES-side invariant is @>= 2@. Send a singleton and ES will
-- reject the request at query time. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-retrieve.html#retriever-rrf>.
data RrfRetriever = RrfRetriever
  { rrfRetrievers :: NonEmpty Retriever,
    -- | Cap on the number of candidates pulled from each input retriever
    -- before fusion. Defaults to the search's @size@ server-side.
    rrfRankWindowSize :: Maybe Int,
    -- | Rank constant for classic RRF (default 60 server-side).
    rrfRankConstant :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON RrfRetriever where
  toJSON RrfRetriever {..} =
    omitNulls
      [ "retrievers" .= toList rrfRetrievers,
        "rank_window_size" .= rrfRankWindowSize,
        "rank_constant" .= rrfRankConstant
      ]

instance FromJSON RrfRetriever where
  parseJSON = withObject "RrfRetriever" $ \o ->
    -- aeson's NonEmpty instance rejects an empty array with
    -- @List is empty@, which matches the server's >=2 invariant
    -- closely enough (the server requires >=2 inputs for fusion to be
    -- meaningful; a single-element array is parseable here but would
    -- be rejected at query time).
    RrfRetriever
      <$> o
        .: "retrievers"
      <*> o
        .:? "rank_window_size"
      <*> o
        .:? "rank_constant"

rrfRetrieversLens :: Lens' RrfRetriever (NonEmpty Retriever)
rrfRetrieversLens = lens rrfRetrievers (\x y -> x {rrfRetrievers = y})

rrfRankWindowSizeLens :: Lens' RrfRetriever (Maybe Int)
rrfRankWindowSizeLens = lens rrfRankWindowSize (\x y -> x {rrfRankWindowSize = y})

rrfRankConstantLens :: Lens' RrfRetriever (Maybe Int)
rrfRankConstantLens = lens rrfRankConstant (\x y -> x {rrfRankConstant = y})

-- | @text_similarity_reranker@ retriever body. Reranks the output of an
-- input retriever using a learned model exposed via an inference
-- endpoint. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-retrieve.html#retriever-text-similarity-reranker>.
data TextSimilarityRetriever = TextSimilarityRetriever
  { -- | Input retriever whose output is reranked. Required.
    tsRetriever :: Retriever,
    -- | Semantic-text field whose value is fed to the reranker. Required.
    tsField :: FieldName,
    -- | Text passed to the reranker as the similarity query. Required.
    tsInferenceText :: Text,
    -- | Inference endpoint ID (e.g. @.rerank_v1@) registered via the
    -- Inference API. Optional since ES 8.14 — when omitted, the
    -- field-level @semantic_text@ inference config is used.
    tsInferenceId :: Maybe Text,
    -- | Cap on the number of candidates pulled from the input retriever
    -- before reranking. Defaults to the search's @size@ server-side.
    tsRankWindowSize :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON TextSimilarityRetriever where
  toJSON TextSimilarityRetriever {..} =
    omitNulls
      [ "retriever" .= tsRetriever,
        "field" .= tsField,
        "inference_text" .= tsInferenceText,
        "inference_id" .= tsInferenceId,
        "rank_window_size" .= tsRankWindowSize
      ]

instance FromJSON TextSimilarityRetriever where
  parseJSON = withObject "TextSimilarityRetriever" $ \o ->
    TextSimilarityRetriever
      <$> o
        .: "retriever"
      <*> o
        .: "field"
      <*> o
        .: "inference_text"
      <*> o
        .:? "inference_id"
      <*> o
        .:? "rank_window_size"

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

-- | First-key discriminator for the 'Retriever' sum. Used by both
-- 'ToJSON' (to pick the wrapping key) and 'FromJSON' (to dispatch).
retrieverTag :: Retriever -> (AK.Key, Value)
retrieverTag (RetrieverStandard r) = ("standard", toJSON r)
retrieverTag (RetrieverKnn r) = ("knn", toJSON r)
retrieverTag (RetrieverRRF r) = ("rrf", toJSON r)
retrieverTag (RetrieverTextSimilarity r) = ("text_similarity_reranker", toJSON r)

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
          other ->
            fail $
              "Unknown retriever tag: "
                <> T.unpack other
                <> ". Expected one of: standard, knn, rrf, text_similarity_reranker."
      dispatch other =
        fail $
          "Retriever: expected a single-key object, got "
            <> show (length other)
            <> " keys: "
            <> show (map (AK.toText . fst) other)
