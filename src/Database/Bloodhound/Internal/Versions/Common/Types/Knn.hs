{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Knn
  ( KnnSearchTarget (..),
    KnnQuery (..),
    KnnQueryVectorBuilder (..),
    KnnInnerHits (..),
    mkKnnQuery,

    -- * OpenSearch k-NN
    OpenSearchKnnQuery (..),
    OpenSearchKnnQueryTermination (..),
    OpenSearchKnnMethodParameters (..),
    OpenSearchKnnEngine (..),
    mkOpenSearchKnnQuery,
    mkOpenSearchKnnQueryByMaxDistance,
    mkOpenSearchKnnQueryByMinScore,
  )
where

import Data.Aeson
import Data.Aeson.Key qualified as AK
import Data.Aeson.KeyMap qualified as KM
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Filter)

-- | Target type for k-NN search.
--
-- Historically distinguished between searching by index name or by field
-- name. Since ES8+ and OpenSearch both carry the index in the request URL
-- rather than the kNN clause body, this type is retained only for source
-- compatibility; new code should supply the index directly to 'knnSearch'.
data KnnSearchTarget
  = KnnByIndex IndexName
  | KnnByField FieldName
  deriving stock (Eq, Show)

-- | Builder for computing a query vector from a trained model (ES8+).
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/knn-search.html#knn-search-query-vector-builder-example>.
data KnnQueryVectorBuilder
  = KnnQueryVectorBuilderTextEmbedding
  { knnTextEmbeddingModelId :: Text,
    knnTextEmbeddingModelText :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON KnnQueryVectorBuilder where
  toJSON (KnnQueryVectorBuilderTextEmbedding modelId modelText) =
    object
      [ "text_embedding"
          .= object
            [ "model_id" .= modelId,
              "model_text" .= modelText
            ]
      ]

instance FromJSON KnnQueryVectorBuilder where
  parseJSON = withObject "KnnQueryVectorBuilder" $ \obj -> do
    te <- obj .: "text_embedding"
    KnnQueryVectorBuilderTextEmbedding
      <$> te
        .: "model_id"
      <*> te
        .: "model_text"

-- | Opaque wrapper for the ES knn @inner_hits@ clause. ES's schema is large
-- and shared with nested queries; this is preserved as a JSON passthrough
-- until a typed model is factored out.
newtype KnnInnerHits = KnnInnerHits {getKnnInnerHits :: Value}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | A single k-NN clause for vector similarity search.
--
-- Serialized as the __bare clause body__ that lives inside the top-level
-- @\"knn\"@ array of a standard ES8+\/ES9+ @POST \/{index}\/_search@ body:
--
-- @
-- { "field": ..., "query_vector": [...], "k": 10, "num_candidates": 100, ... }
-- @
--
-- The index is supplied by the surrounding request path, not by the clause
-- itself. See 'knnSearch' in "Database.Bloodhound.ElasticSearch8.Client".
data KnnQuery = KnnQuery
  { knnField :: FieldName,
    knnQueryVector :: [Double],
    -- | Top-k count. Optional per the ES @_types.KnnSearch@ spec (only
    -- @field@ is required); 'Nothing' lets the server apply its default.
    knnK :: Maybe Int,
    knnNumCandidates :: Maybe Int,
    knnFilter :: Maybe Filter,
    knnSimilarity :: Maybe Double,
    knnBoost :: Maybe Double,
    knnQueryVectorBuilder :: Maybe KnnQueryVectorBuilder,
    knnInnerHits :: Maybe KnnInnerHits
  }
  deriving stock (Eq, Show)

-- | Smart constructor for 'KnnQuery' that defaults every optional field to
-- 'Nothing'. Preferred over the positional 'KnnQuery' constructor.
mkKnnQuery ::
  FieldName ->
  [Double] ->
  Maybe Int ->
  KnnQuery
mkKnnQuery field queryVector k =
  KnnQuery
    { knnField = field,
      knnQueryVector = queryVector,
      knnK = k,
      knnNumCandidates = Nothing,
      knnFilter = Nothing,
      knnSimilarity = Nothing,
      knnBoost = Nothing,
      knnQueryVectorBuilder = Nothing,
      knnInnerHits = Nothing
    }

instance ToJSON KnnQuery where
  toJSON KnnQuery {..} =
    omitNulls
      [ "field" .= knnField,
        "query_vector" .= knnQueryVector,
        "k" .= knnK,
        "num_candidates" .= knnNumCandidates,
        "filter" .= knnFilter,
        "similarity" .= knnSimilarity,
        "boost" .= knnBoost,
        "query_vector_builder" .= knnQueryVectorBuilder,
        "inner_hits" .= knnInnerHits
      ]

instance FromJSON KnnQuery where
  parseJSON = withObject "KnnQuery" $ \obj ->
    KnnQuery
      <$> obj
        .: "field"
      <*> obj
        .:? "query_vector"
        .!= []
      <*> obj
        .:? "k"
      <*> obj
        .:? "num_candidates"
      <*> obj
        .:? "filter"
      <*> obj
        .:? "similarity"
      <*> obj
        .:? "boost"
      <*> obj
        .:? "query_vector_builder"
      <*> obj
        .:? "inner_hits"

-- ---------------------------------------------------------------------------
-- OpenSearch k-NN clause
-- ---------------------------------------------------------------------------

-- | OpenSearch k-NN engine selection. Set in the index mapping's
-- @method.definition@, not in the search body. Exported here so library users
-- building kNN-enabled index mappings have a typed representation.
--
-- See <https://docs.opensearch.org/latest/search-plugins/knn/knn-index/>.
data OpenSearchKnnEngine
  = KnnEngineFaiss
  | KnnEngineNmslib
  | KnnEngineLucene
  deriving stock (Eq, Show)

instance ToJSON OpenSearchKnnEngine where
  toJSON KnnEngineFaiss = String "faiss"
  toJSON KnnEngineNmslib = String "nmslib"
  toJSON KnnEngineLucene = String "lucene"

instance FromJSON OpenSearchKnnEngine where
  parseJSON (String "faiss") = pure KnnEngineFaiss
  parseJSON (String "nmslib") = pure KnnEngineNmslib
  parseJSON (String "lucene") = pure KnnEngineLucene
  parseJSON v = typeMismatch "OpenSearchKnnEngine (faiss|nmslib|lucene)" v

-- | OpenSearch kNN @method_parameters@. The two parameters are engine-coupled:
-- @ef_search@ is valid only for faiss\/nmslib HNSW, @nprobes@ only for Lucene
-- IVF. Sending the wrong one for the index's engine fails at query time, so the
-- sum type makes the invalid combination unrepresentable at the Haskell level.
--
-- Serialized as a single-key object keyed by the active parameter
-- (@{"ef_search": N}@ or @{"nprobes": N}@), matching the OpenSearch wire shape.
--
-- See <https://docs.opensearch.org/latest/search-plugins/knn/search/#method-parameters>.
data OpenSearchKnnMethodParameters
  = -- | faiss \/ nmslib HNSW: tuning knob for the size of the dynamic candidate
    -- list at search time.
    KnnHnswParams {osknnEfSearch :: Int}
  | -- | Lucene IVF: number of buckets to probe at search time.
    KnnIvfParams {osknnNprobes :: Int}
  deriving stock (Eq, Show)

instance ToJSON OpenSearchKnnMethodParameters where
  toJSON (KnnHnswParams efSearch) = object ["ef_search" .= efSearch]
  toJSON (KnnIvfParams nprobes) = object ["nprobes" .= nprobes]

instance FromJSON OpenSearchKnnMethodParameters where
  parseJSON = withObject "OpenSearchKnnMethodParameters" $ \obj ->
    (KnnHnswParams <$> obj .: "ef_search")
      <|> (KnnIvfParams <$> obj .: "nprobes")
      <|> fail
        "OpenSearchKnnMethodParameters: expected exactly one of ef_search, nprobes"

-- | A single OpenSearch k-NN clause for vector similarity search.
--
-- Serialized as the OS-specific query shape:
--
-- @
-- { "knn": { "<field>": { "vector": [...], "k": N, "filter": ..., "boost": ..., "method_parameters": ... } } }
-- @
--
-- which 'Search' places under the top-level @"query"@ key. Note that — unlike
-- the ES 'KnnQuery' which lives at the top-level @\"knn\"@ array — OpenSearch
-- nests the kNN clause inside @query@ with the field name as the dict key.
--
-- The termination strategy is encoded by 'osknnTermination': k-based, radial
-- @max_distance@ (L2 \/ cosine space), or radial @min_score@ (inner product
-- space). The three are mutually exclusive by construction on the encode
-- path because OpenSearch rejects requests carrying more than one of them
-- with
--
-- > "requires exactly one of k, distance or score"
--
-- See 'mkOpenSearchKnnQuery' for the k-based smart constructor and
-- 'mkOpenSearchKnnQueryByMaxDistance' \/ 'mkOpenSearchKnnQueryByMinScore'
-- for the radial variants.
--
-- See <https://docs.opensearch.org/latest/search-plugins/knn/search/>
-- and <https://docs.opensearch.org/latest/search-plugins/knn/radial-search/>.
data OpenSearchKnnQuery = OpenSearchKnnQuery
  { osknnField :: FieldName,
    osknnVector :: [Double],
    osknnTermination :: OpenSearchKnnQueryTermination,
    osknnFilter :: Maybe Filter,
    osknnBoost :: Maybe Double,
    osknnMethodParameters :: Maybe OpenSearchKnnMethodParameters
  }
  deriving stock (Eq, Show)

-- | Termination strategy for an 'OpenSearchKnnQuery'. OpenSearch kNN exposes
-- three mutually exclusive shapes:
--
-- * 'KnnTerminationByK' — top-k nearest neighbours (the classic shape).
-- * 'KnnTerminationByMaxDistance' — radial search in L2 \/ cosine space:
--   return every vector whose distance to the query vector is @<= max_distance@.
-- * 'KnnTerminationByMinScore' — radial search in inner product space:
--   return every vector whose similarity score is @>= min_score@.
--
-- Sending more than one of these in the same clause fails at query time with
-- @requires exactly one of k, distance or score@; the sum type makes that
-- constraint unrepresentable by construction on the encode path.
--
-- See <https://docs.opensearch.org/latest/search-plugins/knn/radial-search/>.
data OpenSearchKnnQueryTermination
  = KnnTerminationByK Int
  | KnnTerminationByMaxDistance Double
  | KnnTerminationByMinScore Double
  deriving stock (Eq, Show)

instance ToJSON OpenSearchKnnQueryTermination where
  toJSON (KnnTerminationByK k) = object ["k" .= k]
  toJSON (KnnTerminationByMaxDistance d) = object ["max_distance" .= d]
  toJSON (KnnTerminationByMinScore s) = object ["min_score" .= s]

instance FromJSON OpenSearchKnnQueryTermination where
  parseJSON = withObject "OpenSearchKnnQueryTermination" $ \o ->
    (KnnTerminationByK <$> o .: "k")
      <|> (KnnTerminationByMaxDistance <$> o .: "max_distance")
      <|> (KnnTerminationByMinScore <$> o .: "min_score")
      <|> fail
        "OpenSearchKnnQueryTermination: expected exactly one of k, max_distance, min_score"

-- | Smart constructor for 'OpenSearchKnnQuery' that defaults every optional
-- field to 'Nothing'. Preferred over the positional constructor.
mkOpenSearchKnnQuery ::
  FieldName ->
  [Double] ->
  Int ->
  OpenSearchKnnQuery
mkOpenSearchKnnQuery field vector k =
  OpenSearchKnnQuery
    { osknnField = field,
      osknnVector = vector,
      osknnTermination = KnnTerminationByK k,
      osknnFilter = Nothing,
      osknnBoost = Nothing,
      osknnMethodParameters = Nothing
    }

-- | Smart constructor for the radial-search 'OpenSearchKnnQuery' variant
-- (@max_distance@, L2 \/ cosine space). Defaults every optional field to
-- 'Nothing'. Mutually exclusive with k at the OpenSearch query level —
-- enforced here by the 'OpenSearchKnnQueryTermination' sum.
mkOpenSearchKnnQueryByMaxDistance ::
  FieldName ->
  [Double] ->
  Double ->
  OpenSearchKnnQuery
mkOpenSearchKnnQueryByMaxDistance field vector maxDistance =
  OpenSearchKnnQuery
    { osknnField = field,
      osknnVector = vector,
      osknnTermination = KnnTerminationByMaxDistance maxDistance,
      osknnFilter = Nothing,
      osknnBoost = Nothing,
      osknnMethodParameters = Nothing
    }

-- | Smart constructor for the radial-search 'OpenSearchKnnQuery' variant
-- (@min_score@, inner product space). Defaults every optional field to
-- 'Nothing'. Mutually exclusive with k at the OpenSearch query level —
-- enforced here by the 'OpenSearchKnnQueryTermination' sum.
mkOpenSearchKnnQueryByMinScore ::
  FieldName ->
  [Double] ->
  Double ->
  OpenSearchKnnQuery
mkOpenSearchKnnQueryByMinScore field vector minScore =
  OpenSearchKnnQuery
    { osknnField = field,
      osknnVector = vector,
      osknnTermination = KnnTerminationByMinScore minScore,
      osknnFilter = Nothing,
      osknnBoost = Nothing,
      osknnMethodParameters = Nothing
    }

-- | Render the field name as an Aeson 'AK.Key' so it can be used as a JSON
-- object key.
fieldNameKey :: FieldName -> AK.Key
fieldNameKey (FieldName t) = AK.fromText t

-- | Flatten an 'OpenSearchKnnQueryTermination' into the single Aeson pair
-- that lives alongside the other clause-body fields. Used by the
-- 'OpenSearchKnnQuery' ToJSON instance so that @k@ \/ @max_distance@ \/
-- @min_score@ appear at the same level as @vector@, @filter@, etc.
terminationPair :: OpenSearchKnnQueryTermination -> (AK.Key, Value)
terminationPair (KnnTerminationByK k) = ("k", toJSON k)
terminationPair (KnnTerminationByMaxDistance d) = ("max_distance", toJSON d)
terminationPair (KnnTerminationByMinScore s) = ("min_score", toJSON s)

instance ToJSON OpenSearchKnnQuery where
  toJSON OpenSearchKnnQuery {..} =
    object
      [ "knn"
          .= object
            [ fieldNameKey osknnField .= clauseBody
            ]
      ]
    where
      clauseBody =
        omitNulls
          [ "vector" .= osknnVector,
            terminationPair osknnTermination,
            "filter" .= osknnFilter,
            "boost" .= osknnBoost,
            "method_parameters" .= osknnMethodParameters
          ]

instance FromJSON OpenSearchKnnQuery where
  parseJSON = withObject "OpenSearchKnnQuery" $ \obj -> do
    knnObj <- obj .: "knn"
    case KM.toList knnObj of
      [(fieldKey, clauseVal)] -> withClauseBody fieldKey clauseVal
      _ -> fail "OpenSearchKnnQuery: expected a single-field knn object"
    where
      withClauseBody fieldKey clauseVal =
        withObject
          "OpenSearchKnnQuery clause body"
          ( \clause -> do
              fieldVector <- clause .:? "vector" .!= []
              fieldTermination <- parseJSON (Object clause)
              fieldFilter <- clause .:? "filter"
              fieldBoost <- clause .:? "boost"
              fieldMethod <- clause .:? "method_parameters"
              return $
                OpenSearchKnnQuery
                  (FieldName (AK.toText fieldKey))
                  fieldVector
                  fieldTermination
                  fieldFilter
                  fieldBoost
                  fieldMethod
          )
          clauseVal
