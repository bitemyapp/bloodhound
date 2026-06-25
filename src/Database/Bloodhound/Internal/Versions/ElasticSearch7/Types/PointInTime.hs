{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.PointInTime
--
-- Request and response types for the Elasticsearch point-in-time
-- endpoints: @POST \/{index}\/_pit@ (open) and @DELETE \/_pit@ (close).
-- ES9 defines its own open/close variants that additionally surface an
-- @_shards@ summary on open
-- (see "Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.PointInTime").
--
-- Elasticsearch only ever documented @POST \/{index}\/_pit@ (open) and
-- @DELETE \/_pit@ (close); there is no list-all PITs endpoint on any ES
-- version (verified live: @GET \/_pit@ returns @405@ on 7.17, 8.19 and
-- 9.4 — see bloodhound-cfv). OpenSearch's @GET \/_search\/point_in_time\/_all@
-- is unrelated and lives in the OpenSearch2\/3 type modules.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/point-in-time-api.html>.
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.PointInTime where

import Database.Bloodhound.Internal.Utils.Imports

-- | Response body for @POST /{index}/_pit@ (open point in time) on
-- Elasticsearch 7. The wire shape is a single field:
--
-- @
-- { "id": "<pit_id>" }
-- @
--
-- ES7 surfaces only the pit id — unlike OpenSearch (which adds @_shards@
-- and @creation_time@) and ES9 (which adds @_shards@). 'oPitId' maps to
-- the wire @id@ key and is the value to feed into 'ClosePointInTime' or
-- a search's @pit.id@.
data OpenPointInTimeResponse = OpenPointInTimeResponse
  { oPitId :: Text
  }
  deriving stock (Eq, Show)

openPointInTimeIdLens :: Lens' OpenPointInTimeResponse Text
openPointInTimeIdLens = lens oPitId (\x y -> x {oPitId = y})

instance ToJSON OpenPointInTimeResponse where
  toJSON OpenPointInTimeResponse {..} =
    object ["id" .= oPitId]

instance FromJSON OpenPointInTimeResponse where
  parseJSON (Object o) = OpenPointInTimeResponse <$> o .: "id"
  parseJSON x = typeMismatch "OpenPointInTimeResponse" x

-- | Request body for @DELETE /_pit@ (close point in time) on
-- Elasticsearch 7. The wire shape is a single field:
--
-- @
-- { "id": "<pit_id>" }
-- @
--
-- The value is a /single/ @id@ string — contrast OpenSearch's
-- ClosePointInTime, whose @pit_id@ is a JSON array even for one pit.
-- 'cPitId' is the value previously obtained from 'OpenPointInTimeResponse'.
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
-- Elasticsearch 7. The wire shape is:
--
-- @
-- { "succeeded": \<bool\>, "num_freed": \<int\> }
-- @
--
-- 'succeeded' is whether the close completed for every requested pit;
-- 'numFreed' (wire @num_freed@) is the number of search contexts
-- released. Contrast OpenSearch's ClosePointInTimeResponse, which
-- returns a per-pit @pits@ array instead of an aggregate flag.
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
