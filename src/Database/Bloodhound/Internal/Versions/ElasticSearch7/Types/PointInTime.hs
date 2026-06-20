{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.PointInTime where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.PointInTime
  ( PointInTime,
  )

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
