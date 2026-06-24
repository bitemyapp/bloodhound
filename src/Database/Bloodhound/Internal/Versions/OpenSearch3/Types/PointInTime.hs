{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.PointInTime where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.KeepAlive
  ( KeepAlive,
    keepAliveMilliseconds,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes (POSIXMS)
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes (ShardResult)

data OpenPointInTimeResponse = OpenPointInTimeResponse
  { oos3PitId :: Text,
    oos3Shards :: ShardResult,
    oos3CreationTime :: POSIXMS
  }
  deriving stock (Eq, Show)

instance ToJSON OpenPointInTimeResponse where
  toJSON OpenPointInTimeResponse {..} =
    object ["pit_id" .= oos3PitId, "_shards" .= oos3Shards, "creation_time" .= oos3CreationTime]

instance FromJSON OpenPointInTimeResponse where
  parseJSON (Object o) =
    OpenPointInTimeResponse
      <$> o .: "pit_id"
      <*> o .: "_shards"
      <*> o .: "creation_time"
  parseJSON x = typeMismatch "OpenPointInTimeResponse" x

openPointInTimeIdLens :: Lens' OpenPointInTimeResponse Text
openPointInTimeIdLens = lens oos3PitId (\x y -> x {oos3PitId = y})

openPointInTimeShardsLens :: Lens' OpenPointInTimeResponse ShardResult
openPointInTimeShardsLens = lens oos3Shards (\x y -> x {oos3Shards = y})

openPointInTimeCreationTimeLens :: Lens' OpenPointInTimeResponse POSIXMS
openPointInTimeCreationTimeLens = lens oos3CreationTime (\x y -> x {oos3CreationTime = y})

-- | Request body for the OpenSearch @DELETE /_search/point_in_time@ (Delete
-- PITs by ID) API. The wire body is an /array/ of pit ids:
--
-- @
-- { "pit_id": ["<id1>", "<id2>", ...] }
-- @
--
-- Note that OpenSearch (unlike Elasticsearch's @close@ endpoint) does not
-- accept a single @id@ field; the value is always a JSON array even for one
-- pit, so a single-pit close is encoded as @{"pit_id":["<id>"]}@.
data ClosePointInTime = ClosePointInTime
  { cPitIds :: [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON ClosePointInTime where
  toJSON ClosePointInTime {..} =
    object ["pit_id" .= cPitIds]

instance FromJSON ClosePointInTime where
  parseJSON (Object o) = ClosePointInTime <$> o .: "pit_id"
  parseJSON x = typeMismatch "ClosePointInTime" x

closePointInTimeIdsLens :: Lens' ClosePointInTime [Text]
closePointInTimeIdsLens = lens cPitIds (\x y -> x {cPitIds = y})

-- | Per-pit result entry inside a 'ClosePointInTimeResponse'. The OpenSearch
-- Delete-PITs-by-ID response surfaces, for each requested pit id, whether the
-- deletion succeeded and the pit id it refers to:
--
-- @
-- { "successful": true, "pit_id": "<id>" }
-- @
data ClosePointInTimeResult = ClosePointInTimeResult
  { cpitSuccessful :: Bool,
    cpitId :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON ClosePointInTimeResult where
  toJSON ClosePointInTimeResult {..} =
    object
      [ "successful" .= cpitSuccessful,
        "pit_id" .= cpitId
      ]

instance FromJSON ClosePointInTimeResult where
  parseJSON (Object o) =
    ClosePointInTimeResult
      <$> o .: "successful"
      <*> o .: "pit_id"
  parseJSON x = typeMismatch "ClosePointInTimeResult" x

closePointInTimeResultSuccessfulLens :: Lens' ClosePointInTimeResult Bool
closePointInTimeResultSuccessfulLens =
  lens cpitSuccessful (\x y -> x {cpitSuccessful = y})

closePointInTimeResultIdLens :: Lens' ClosePointInTimeResult Text
closePointInTimeResultIdLens =
  lens cpitId (\x y -> x {cpitId = y})

-- | Response of the OpenSearch @DELETE /_search/point_in_time@ (Delete PITs
-- by ID) API. Unlike Elasticsearch's @close@ endpoint (which returns
-- @{"succeeded", "num_freed"}@), OpenSearch returns one entry per requested
-- pit id:
--
-- @
-- { "pits": [ {"successful": true, "pit_id": "<id>"}, ... ] }
-- @
data ClosePointInTimeResponse = ClosePointInTimeResponse
  { closePITs :: [ClosePointInTimeResult]
  }
  deriving stock (Eq, Show)

instance ToJSON ClosePointInTimeResponse where
  toJSON ClosePointInTimeResponse {..} =
    object ["pits" .= closePITs]

instance FromJSON ClosePointInTimeResponse where
  parseJSON (Object o) = ClosePointInTimeResponse <$> o .: "pits"
  parseJSON x = typeMismatch "ClosePointInTimeResponse" x

closePointInTimesLens :: Lens' ClosePointInTimeResponse [ClosePointInTimeResult]
closePointInTimesLens = lens closePITs (\x y -> x {closePITs = y})

-- | Element type for the @GET /_search/point_in_time/_all@ list-all-PITs
-- response. Unlike 'OpenPointInTimeResponse' (the @POST@ create-PIT
-- response, which carries a per-entry @_shards@ summary), each list
-- entry exposes only the @pit_id@, the @creation_time@ and the remaining
-- @keep_alive@ — there is no @_shards@ key in the list response.
--
-- The wire @keep_alive@ is a bare millisecond count (a JSON number, e.g.
-- @6000000@), not the @<n><unit>@ string grammar accepted on create. The
-- 'FromJSON' instance therefore parses the number via
-- 'keepAliveMilliseconds'; the 'ToJSON' round trip re-renders it as a
-- @<n>ms@ string, so the codec is asymmetric by design (mirroring
-- 'POSIXMS').
data PITInfo = PITInfo
  { pitInfoId :: Text,
    pitInfoCreationTime :: POSIXMS,
    pitInfoKeepAlive :: KeepAlive
  }
  deriving stock (Eq, Show)

instance ToJSON PITInfo where
  toJSON PITInfo {..} =
    object
      [ "pit_id" .= pitInfoId,
        "creation_time" .= pitInfoCreationTime,
        "keep_alive" .= pitInfoKeepAlive
      ]

instance FromJSON PITInfo where
  parseJSON (Object o) =
    PITInfo
      <$> o .: "pit_id"
      <*> o .: "creation_time"
      <*> (keepAliveMilliseconds <$> o .: "keep_alive")
  parseJSON x = typeMismatch "PITInfo" x

pitInfoIdLens :: Lens' PITInfo Text
pitInfoIdLens = lens pitInfoId (\x y -> x {pitInfoId = y})

pitInfoCreationTimeLens :: Lens' PITInfo POSIXMS
pitInfoCreationTimeLens = lens pitInfoCreationTime (\x y -> x {pitInfoCreationTime = y})

pitInfoKeepAliveLens :: Lens' PITInfo KeepAlive
pitInfoKeepAliveLens = lens pitInfoKeepAlive (\x y -> x {pitInfoKeepAlive = y})

-- | Envelope of the @GET /_search/point_in_time/_all@ response
-- (@{\"pits\":[...] }@). Each 'PITInfo' carries the pit id,
-- @creation_time@ and remaining @keep_alive@; the create-response-only
-- @_shards@ field is absent from list entries.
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
