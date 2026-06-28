{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.PointInTime
--
-- Request and response types for the Elasticsearch 9 point-in-time
-- endpoints: @POST \/{index}\/_pit@ (open) and @DELETE \/_pit@ (close).
-- The wire shapes match the ES7 variants
-- (see "Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.PointInTime"),
-- except that the ES9 open response additionally surfaces an @_shards@
-- summary, which the ES9 docs mark as Required and which is therefore
-- parsed strictly here (matching the OpenSearch 2\/3 variants).
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/point-in-time-api.html>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.PointInTime where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes (ShardResult)

-- | Response body for @POST /{index}/_pit@ (open point in time) on
-- Elasticsearch 9. Per the ES9 docs the @_shards@ summary is a Required
-- field and is parsed strictly (a payload omitting it is rejected,
-- matching the OpenSearch 2\/3 variants). Callers that need the shard
-- breakdown can read 'oes9Shards'; those that only need the id keep
-- using 'oes9PitId'.
data OpenPointInTimeResponse = OpenPointInTimeResponse
  { oes9PitId :: Text,
    oes9Shards :: ShardResult
  }
  deriving stock (Eq, Show)

openPointInTimeIdLens :: Lens' OpenPointInTimeResponse Text
openPointInTimeIdLens = lens oes9PitId (\x y -> x {oes9PitId = y})

openPointInTimeShardsLens :: Lens' OpenPointInTimeResponse ShardResult
openPointInTimeShardsLens = lens oes9Shards (\x y -> x {oes9Shards = y})

instance ToJSON OpenPointInTimeResponse where
  toJSON OpenPointInTimeResponse {..} =
    object ["id" .= oes9PitId, "_shards" .= oes9Shards]

instance FromJSON OpenPointInTimeResponse where
  parseJSON (Object o) =
    OpenPointInTimeResponse <$> o .: "id" <*> o .: "_shards"
  parseJSON x = typeMismatch "OpenPointInTimeResponse" x

-- | Request body for @DELETE /_pit@ (close point in time) on
-- Elasticsearch 9. The wire shape is identical to the ES7 variant (see
-- "Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.PointInTime"):
--
-- @
-- { "id": "<pit_id>" }
-- @
--
-- The value is a /single/ @id@ string. 'cPitId' is the value previously
-- obtained from 'OpenPointInTimeResponse'.
data ClosePointInTime = ClosePointInTime
  { cPitId :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON ClosePointInTime where
  toJSON ClosePointInTime {..} =
    object ["id" .= cPitId]

instance FromJSON ClosePointInTime where
  parseJSON (Object o) = ClosePointInTime <$> o .: "id"
  parseJSON x = typeMismatch "ClosePointInTime" x

closePointInTimeIdLens :: Lens' ClosePointInTime Text
closePointInTimeIdLens = lens cPitId (\x y -> x {cPitId = y})

-- | Response body for @DELETE /_pit@ (close point in time) on
-- Elasticsearch 9. The wire shape is identical to the ES7 variant (see
-- "Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.PointInTime"):
--
-- @
-- { "succeeded": \<bool\>, "num_freed": \<int\> }
-- @
--
-- 'succeeded' is whether the close completed for every requested pit;
-- 'numFreed' (wire @num_freed@) is the number of search contexts
-- released.
data ClosePointInTimeResponse = ClosePointInTimeResponse
  { succeeded :: Bool,
    numFreed :: Int
  }
  deriving stock (Eq, Show)

instance ToJSON ClosePointInTimeResponse where
  toJSON ClosePointInTimeResponse {..} =
    object
      [ "succeeded" .= succeeded,
        "num_freed" .= numFreed
      ]

instance FromJSON ClosePointInTimeResponse where
  parseJSON (Object o) = do
    succeeded' <- o .: "succeeded"
    numFreed' <- o .: "num_freed"
    return $ ClosePointInTimeResponse succeeded' numFreed'
  parseJSON x = typeMismatch "ClosePointInTimeResponse" x

closePointInTimeSucceededLens :: Lens' ClosePointInTimeResponse Bool
closePointInTimeSucceededLens = lens succeeded (\x y -> x {succeeded = y})

closePointInTimeNumFreedLens :: Lens' ClosePointInTimeResponse Int
closePointInTimeNumFreedLens = lens numFreed (\x y -> x {numFreed = y})
