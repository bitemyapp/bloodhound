{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.PointInTime
--
-- Request and response types for the Elasticsearch point-in-time
-- endpoints: @POST \/{index}\\/_pit@ (open) and @DELETE \/_pit@ (close).
-- The open/close/list wire shapes are identical across ES 7.16+ and 8.x,
-- so these types live here; the list-all types ('ListPITsResponse',
-- 'PITInfo') are re-exported by the ES8 and ES9 type modules. ES9 defines
-- its own open/close variants that additionally surface an @_shards@
-- summary on open
-- (see "Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.PointInTime").
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/point-in-time-api.html>.
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.PointInTime where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.PointInTime
  ( PointInTime,
  )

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

-- | Element type for the @GET /_pit@ list-all-PITs response. The wire
-- shape (@{\"id\",\"keep_alive\"}@) matches the common 'PointInTime', so
-- 'PITInfo' is just an alias.
type PITInfo = PointInTime

-- | Envelope of the @GET /_pit@ response (@{\"pits\":[...] }@). The ES
-- wire format is identical across ES 7.16+, 8.x and 9.x, so this type is
-- defined here and re-exported by the ES8 and ES9 type modules.
newtype ListPITsResponse = ListPITsResponse
  { listPITs :: [PITInfo]
  }
  deriving stock (Eq, Show)

instance ToJSON ListPITsResponse where
  toJSON ListPITsResponse {..} =
    object ["pits" .= listPITs]

instance FromJSON ListPITsResponse where
  parseJSON (Object o) = ListPITsResponse <$> o .: "pits"
  parseJSON x = typeMismatch "ListPITsResponse" x

listPITsLens :: Lens' ListPITsResponse [PITInfo]
listPITsLens = lens listPITs (\x y -> x {listPITs = y})
