{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.PointInTime where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.KeepAlive (KeepAlive)

data PointInTime = PointInTime
  { pointInTimeId :: Text,
    pointInTimeKeepAlive :: KeepAlive
  }
  deriving stock (Eq, Show)

instance ToJSON PointInTime where
  toJSON PointInTime {..} =
    object
      [ "id" .= pointInTimeId,
        "keep_alive" .= pointInTimeKeepAlive
      ]

instance FromJSON PointInTime where
  parseJSON (Object o) = PointInTime <$> o .: "id" <*> o .: "keep_alive"
  parseJSON x = typeMismatch "PointInTime" x

pointInTimeIdLens :: Lens' PointInTime Text
pointInTimeIdLens = lens pointInTimeId (\x y -> x {pointInTimeId = y})

pointInTimeKeepAliveLens :: Lens' PointInTime KeepAlive
pointInTimeKeepAliveLens = lens pointInTimeKeepAlive (\x y -> x {pointInTimeKeepAlive = y})

-- | /Point-in-time summary/ returned by the dynamic 'listAllPITs'
-- dispatcher. ES's @GET /_pit@ surfaces both the id and the configured
-- @keep_alive@; OpenSearch's @GET /_search/point_in_time@ surfaces only
-- the pit id (plus @_shards@ and @creation_time@, dropped here), so the
-- keep-alive field is 'Maybe'.
--
-- Per-backend guarantees:
--
-- * For all ElasticSearch backends (7.16+, 8.x, 9.x) 'pitSummaryKeepAlive'
--   is always 'Just' — callers can safely pattern-match on the 'Just'
--   constructor without defending against 'Nothing'.
-- * For OpenSearch 2 and 3 it is always 'Nothing'.
data PITSummary = PITSummary
  { pitSummaryId :: Text,
    pitSummaryKeepAlive :: Maybe KeepAlive
  }
  deriving stock (Eq, Show)

pitSummaryIdLens :: Lens' PITSummary Text
pitSummaryIdLens = lens pitSummaryId (\x y -> x {pitSummaryId = y})

pitSummaryKeepAliveLens :: Lens' PITSummary (Maybe KeepAlive)
pitSummaryKeepAliveLens = lens pitSummaryKeepAlive (\x y -> x {pitSummaryKeepAlive = y})
