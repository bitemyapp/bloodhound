{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Knn
  ( KnnDefinition(..)
  ) where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query

data KnnDefinition = KnnDefinition
  { knnField :: FieldName
  , knnQueryVector :: [Double]
  , knnK :: Int
  , knnNumCandidates :: Int
  , knnBoost :: Maybe Double
  , knnFilter :: Maybe Filter
  } deriving stock (Eq, Show)

instance ToJSON KnnDefinition where
  toJSON KnnDefinition{..} =
    omitNulls
      [ "field" .= knnField
      , "query_vector" .= knnQueryVector
      , "k" .= knnK
      , "num_candidates" .= knnNumCandidates
      , "boost" .= knnBoost
      , "filter" .= knnFilter
      ]
