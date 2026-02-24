{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Knn
  ( KnnSearchTarget (..),
    KnnQuery (..),
  )
where

import Data.Aeson
import qualified Data.Text as T
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes

-- | Target type for k-NN search
-- Can be either an index name or a specific field name
data KnnSearchTarget
  = KnnByIndex IndexName
  | KnnByField FieldName
  deriving stock (Eq, Show)

-- | k-NN query for vector similarity search
-- Used in ES8+, ES9, and OpenSearch
data KnnQuery = KnnQuery
  { knnIndex :: KnnSearchTarget,
    knnField :: FieldName,
    knnQueryVector :: [[Double]],
    knnK :: Int,
    knnNumCandidates :: Maybe Int,
    knnWindowBytes :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON KnnQuery where
  toJSON KnnQuery {..} =
    object
      [ "index" .= indexJSON,
        "knn"
          .= object
            [ "field" .= knnField,
              "query_vector" .= knnQueryVector,
              "k" .= knnK
            ]
      ]
    where
      indexJSON =
        case knnIndex of
          KnnByIndex idx -> toJSON idx
          KnnByField field -> toJSON field

instance FromJSON KnnQuery where
  parseJSON = withObject "KnnQuery" $ \obj -> do
    indexOrField <- obj .: "index"
    knnTarget <-
      if T.isPrefixOf "knn" indexOrField
        then KnnByField <$> parseJSON (String indexOrField)
        else KnnByIndex <$> parseJSON (String indexOrField)
    knn <- obj .: "knn"
    knnField <- knn .: "field"
    queryVector <- knn .: "query_vector"
    knnK <- knn .: "k"
    knnNumCandidates <- knn .:? "num_candidates"
    knnWindowBytes <- knn .:? "window_bytes"
    return $ KnnQuery knnTarget knnField queryVector knnK knnNumCandidates knnWindowBytes
