{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Knn
  ( KnnSearchTarget (..),
    KnnQuery (..),
    KnnQueryVectorBuilder (..),
    KnnInnerHits (..),
    mkKnnQuery,
  )
where

import Data.Aeson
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
    knnK :: Int,
    knnNumCandidates :: Maybe Int,
    knnWindowBytes :: Maybe Int,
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
  Int ->
  KnnQuery
mkKnnQuery field queryVector k =
  KnnQuery
    { knnField = field,
      knnQueryVector = queryVector,
      knnK = k,
      knnNumCandidates = Nothing,
      knnWindowBytes = Nothing,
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
        "window_bytes" .= knnWindowBytes,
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
        .: "k"
      <*> obj
        .:? "num_candidates"
      <*> obj
        .:? "window_bytes"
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
