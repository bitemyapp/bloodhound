{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.IngestGeoIp
-- Description : Types for the Elasticsearch GeoIP / IP-location database APIs
--
-- Defines the request and response shapes for the ingest GeoIP and
-- IP-location database configuration endpoints (GA since 8.15, shared
-- verbatim by ES 8.x and 9.x), plus the GeoIP downloader statistics
-- endpoint:
--
-- * @GET /_ingest/geoip/stats@ — 'GeoIpStatsResponse'.
-- * @GET /_ingest/geoip/database[/{id}]@ — 'GeoIpDatabasesResponse'.
-- * @PUT /_ingest/geoip/database/{id}@ — body 'GeoIpDatabasePutBody'.
-- * @DELETE /_ingest/geoip/database/{id}@ — returns 'Acknowledged'.
-- * @GET /_ingest/ip_location/database[/{id}]@ — 'GeoIpDatabasesResponse'.
-- * @PUT /_ingest/ip_location/database/{id}@ — body 'IpLocationDatabasePutBody'.
-- * @DELETE /_ingest/ip_location/database/{id}@ — returns 'Acknowledged'.
--
-- The GET response's @database@ object is the stored configuration; like
-- the ingest pipeline body it is carried here as an opaque 'Value' until
-- a typed schema lands. The @id@ path segment accepts a single id, a
-- comma-separated list, or @*@ (wildcard) — all represented by the plain
-- 'GeoIpDatabaseId' newtype.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v9/group/endpoint-ingest>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.IngestGeoIp
  ( -- * Identity
    GeoIpDatabaseId (..),
    unGeoIpDatabaseId,

    -- * PUT request body
    GeoIpMaxmindConfig (..),
    geoIpMaxmindConfigAccountIdLens,
    GeoIpDatabasePutBody (..),
    geoIpDatabasePutBodyNameLens,
    geoIpDatabasePutBodyMaxmindLens,
    IpLocationDatabasePutBody (..),
    ipLocationDatabasePutBodyNameLens,
    ipLocationDatabasePutBodyMaxmindLens,
    ipLocationDatabasePutBodyIpInfoLens,

    -- * GET response
    GeoIpDatabaseInfo (..),
    geoIpDatabaseInfoIdLens,
    geoIpDatabaseInfoVersionLens,
    geoIpDatabaseInfoModifiedDateMillisLens,
    geoIpDatabaseInfoDatabaseLens,
    GeoIpDatabasesResponse (..),
    geoIpDatabasesResponseDatabasesLens,

    -- * Stats response
    GeoIpStats (..),
    geoIpStatsSuccessfulDownloadsLens,
    geoIpStatsFailedDownloadsLens,
    geoIpStatsTotalDownloadTimeLens,
    geoIpStatsDatabasesCountLens,
    geoIpStatsSkippedUpdatesLens,
    geoIpStatsExpiredDatabasesLens,
    GeoIpNodeDatabase (..),
    geoIpNodeDatabaseNameLens,
    GeoIpNodeStats (..),
    geoIpNodeStatsDatabasesLens,
    geoIpNodeStatsFilesInTempLens,
    GeoIpStatsResponse (..),
    geoIpStatsResponseStatsLens,
    geoIpStatsResponseNodesLens,
  )
where

import Data.Aeson
import Data.Map.Strict qualified as M
import Data.String (IsString)
import Database.Bloodhound.Internal.Utils.Imports

-- | The @<id>@ path segment of
-- @\/_ingest\/(geoip|ip_location)\/database\/<id>@. Accepts a single id,
-- a comma-separated list (e.g. @"mydb,other"@) or a wildcard @"*"@; the
-- value is forwarded verbatim as the final URL component.
newtype GeoIpDatabaseId = GeoIpDatabaseId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unGeoIpDatabaseId :: GeoIpDatabaseId -> Text
unGeoIpDatabaseId (GeoIpDatabaseId x) = x

-- | The @maxmind@ provider configuration nested inside the PUT body. The
-- wire shape is @{"account_id": "..."}@; @account_id@ is the MaxMind
-- license key used to download databases directly from MaxMind.
data GeoIpMaxmindConfig = GeoIpMaxmindConfig
  { gimcAccountId :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON GeoIpMaxmindConfig where
  toJSON GeoIpMaxmindConfig {..} =
    object ["account_id" .= gimcAccountId]

instance FromJSON GeoIpMaxmindConfig where
  parseJSON = withObject "GeoIpMaxmindConfig" $ \o ->
    GeoIpMaxmindConfig <$> o .: "account_id"

geoIpMaxmindConfigAccountIdLens :: Lens' GeoIpMaxmindConfig Text
geoIpMaxmindConfigAccountIdLens =
  lens gimcAccountId (\x y -> x {gimcAccountId = y})

-- | The PUT request body for
-- @PUT \/_ingest\/geoip\/database\/{id}@. The @name@ field is the
-- database file name (e.g. @"GeoLite2-City.mmdb"@); the @maxmind@
-- provider is required for GeoIP databases — a request without it is
-- rejected by the server, so it is carried as a plain (non-'Maybe')
-- 'GeoIpMaxmindConfig' to make the invalid state unrepresentable.
data GeoIpDatabasePutBody = GeoIpDatabasePutBody
  { gipbName :: Text,
    gipbMaxmind :: GeoIpMaxmindConfig
  }
  deriving stock (Eq, Show)

instance ToJSON GeoIpDatabasePutBody where
  toJSON GeoIpDatabasePutBody {..} =
    object
      [ "name" .= gipbName,
        "maxmind" .= gipbMaxmind
      ]

instance FromJSON GeoIpDatabasePutBody where
  parseJSON = withObject "GeoIpDatabasePutBody" $ \o ->
    GeoIpDatabasePutBody
      <$> o .: "name"
      <*> o .: "maxmind"

geoIpDatabasePutBodyNameLens :: Lens' GeoIpDatabasePutBody Text
geoIpDatabasePutBodyNameLens =
  lens gipbName (\x y -> x {gipbName = y})

geoIpDatabasePutBodyMaxmindLens :: Lens' GeoIpDatabasePutBody GeoIpMaxmindConfig
geoIpDatabasePutBodyMaxmindLens =
  lens gipbMaxmind (\x y -> x {gipbMaxmind = y})

-- | The PUT request body for
-- @PUT \/_ingest\/ip_location\/database\/{id}@. The @name@ field is the
-- database file name (e.g. @"GeoLite2-City.mmdb"@). Exactly one provider
-- is required: either @maxmind@ or @ipinfo@. Since the two are
-- interchangeable at the type level, both are 'Maybe' and encoding omits
-- a 'Nothing' provider so the caller selects which to send. Note: the
-- type cannot enforce single-selection; setting both to 'Just' or both
-- to 'Nothing' will produce a body the server rejects — the caller is
-- responsible for setting exactly one.
data IpLocationDatabasePutBody = IpLocationDatabasePutBody
  { ilpbName :: Text,
    ilpbMaxmind :: Maybe GeoIpMaxmindConfig,
    ilpbIpInfo :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON IpLocationDatabasePutBody where
  toJSON IpLocationDatabasePutBody {..} =
    omitNulls
      [ "name" .= ilpbName,
        "maxmind" .= ilpbMaxmind,
        "ipinfo" .= ilpbIpInfo
      ]

instance FromJSON IpLocationDatabasePutBody where
  parseJSON = withObject "IpLocationDatabasePutBody" $ \o ->
    IpLocationDatabasePutBody
      <$> o .: "name"
      <*> o .:? "maxmind"
      <*> o .:? "ipinfo"

ipLocationDatabasePutBodyNameLens :: Lens' IpLocationDatabasePutBody Text
ipLocationDatabasePutBodyNameLens =
  lens ilpbName (\x y -> x {ilpbName = y})

ipLocationDatabasePutBodyMaxmindLens :: Lens' IpLocationDatabasePutBody (Maybe GeoIpMaxmindConfig)
ipLocationDatabasePutBodyMaxmindLens =
  lens ilpbMaxmind (\x y -> x {ilpbMaxmind = y})

ipLocationDatabasePutBodyIpInfoLens :: Lens' IpLocationDatabasePutBody (Maybe Value)
ipLocationDatabasePutBodyIpInfoLens =
  lens ilpbIpInfo (\x y -> x {ilpbIpInfo = y})

-- | A single entry in the @databases@ array of the GET
-- @\/_ingest\/(geoip|ip_location)\/database[\/{id}]@ response. The
-- @database@ field is the stored configuration object, carried as an
-- opaque 'Value'. All four fields are documented as Required for both
-- GeoIP and IP-location database responses, so the 'FromJSON' parser
-- demands them strictly.
data GeoIpDatabaseInfo = GeoIpDatabaseInfo
  { gidiId :: Text,
    gidiVersion :: Scientific,
    gidiModifiedDateMillis :: Scientific,
    gidiDatabase :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON GeoIpDatabaseInfo where
  toJSON GeoIpDatabaseInfo {..} =
    object
      [ "id" .= gidiId,
        "version" .= gidiVersion,
        "modified_date_millis" .= gidiModifiedDateMillis,
        "database" .= gidiDatabase
      ]

instance FromJSON GeoIpDatabaseInfo where
  parseJSON = withObject "GeoIpDatabaseInfo" $ \o ->
    GeoIpDatabaseInfo
      <$> o .: "id"
      <*> o .: "version"
      <*> o .: "modified_date_millis"
      <*> o .: "database"

geoIpDatabaseInfoIdLens :: Lens' GeoIpDatabaseInfo Text
geoIpDatabaseInfoIdLens =
  lens gidiId (\x y -> x {gidiId = y})

geoIpDatabaseInfoVersionLens :: Lens' GeoIpDatabaseInfo Scientific
geoIpDatabaseInfoVersionLens =
  lens gidiVersion (\x y -> x {gidiVersion = y})

geoIpDatabaseInfoModifiedDateMillisLens :: Lens' GeoIpDatabaseInfo Scientific
geoIpDatabaseInfoModifiedDateMillisLens =
  lens gidiModifiedDateMillis (\x y -> x {gidiModifiedDateMillis = y})

geoIpDatabaseInfoDatabaseLens :: Lens' GeoIpDatabaseInfo Value
geoIpDatabaseInfoDatabaseLens =
  lens gidiDatabase (\x y -> x {gidiDatabase = y})

-- | Response body of the GET database-configuration endpoints. The
-- server returns a @databases@ array of 'GeoIpDatabaseInfo'; an empty or
-- missing array decodes to @[]@.
newtype GeoIpDatabasesResponse = GeoIpDatabasesResponse
  { gdrDatabases :: [GeoIpDatabaseInfo]
  }
  deriving stock (Eq, Show)
  deriving newtype (Semigroup, Monoid)

instance ToJSON GeoIpDatabasesResponse where
  toJSON GeoIpDatabasesResponse {..} =
    object ["databases" .= gdrDatabases]

instance FromJSON GeoIpDatabasesResponse where
  parseJSON = withObject "GeoIpDatabasesResponse" $ \o ->
    GeoIpDatabasesResponse <$> o .:? "databases" .!= []

geoIpDatabasesResponseDatabasesLens :: Lens' GeoIpDatabasesResponse [GeoIpDatabaseInfo]
geoIpDatabasesResponseDatabasesLens =
  lens gdrDatabases (\x y -> x {gdrDatabases = y})

-- | Aggregate downloader statistics returned by
-- @GET /_ingest/geoip/stats@. All six numeric fields are documented as
-- Required and parsed strictly with @.:@. The numeric fields are
-- 'Scientific' to tolerate both integer and fractional JSON encodings.
data GeoIpStats = GeoIpStats
  { gisSuccessfulDownloads :: Scientific,
    gisFailedDownloads :: Scientific,
    gisTotalDownloadTime :: Scientific,
    gisDatabasesCount :: Scientific,
    gisSkippedUpdates :: Scientific,
    gisExpiredDatabases :: Scientific
  }
  deriving stock (Eq, Show)

instance ToJSON GeoIpStats where
  toJSON GeoIpStats {..} =
    object
      [ "successful_downloads" .= gisSuccessfulDownloads,
        "failed_downloads" .= gisFailedDownloads,
        "total_download_time" .= gisTotalDownloadTime,
        "databases_count" .= gisDatabasesCount,
        "skipped_updates" .= gisSkippedUpdates,
        "expired_databases" .= gisExpiredDatabases
      ]

instance FromJSON GeoIpStats where
  parseJSON = withObject "GeoIpStats" $ \o -> do
    gisSuccessfulDownloads <- o .: "successful_downloads"
    gisFailedDownloads <- o .: "failed_downloads"
    gisTotalDownloadTime <- o .: "total_download_time"
    gisDatabasesCount <- o .: "databases_count"
    gisSkippedUpdates <- o .: "skipped_updates"
    gisExpiredDatabases <- o .: "expired_databases"
    pure GeoIpStats {..}

geoIpStatsSuccessfulDownloadsLens :: Lens' GeoIpStats Scientific
geoIpStatsSuccessfulDownloadsLens =
  lens gisSuccessfulDownloads (\x y -> x {gisSuccessfulDownloads = y})

geoIpStatsFailedDownloadsLens :: Lens' GeoIpStats Scientific
geoIpStatsFailedDownloadsLens =
  lens gisFailedDownloads (\x y -> x {gisFailedDownloads = y})

geoIpStatsTotalDownloadTimeLens :: Lens' GeoIpStats Scientific
geoIpStatsTotalDownloadTimeLens =
  lens gisTotalDownloadTime (\x y -> x {gisTotalDownloadTime = y})

geoIpStatsDatabasesCountLens :: Lens' GeoIpStats Scientific
geoIpStatsDatabasesCountLens =
  lens gisDatabasesCount (\x y -> x {gisDatabasesCount = y})

geoIpStatsSkippedUpdatesLens :: Lens' GeoIpStats Scientific
geoIpStatsSkippedUpdatesLens =
  lens gisSkippedUpdates (\x y -> x {gisSkippedUpdates = y})

geoIpStatsExpiredDatabasesLens :: Lens' GeoIpStats Scientific
geoIpStatsExpiredDatabasesLens =
  lens gisExpiredDatabases (\x y -> x {gisExpiredDatabases = y})

-- | A single database name reported under a node's @databases@ list in
-- the GeoIP stats response. The wire shape is @{"name": "..."}@.
data GeoIpNodeDatabase = GeoIpNodeDatabase
  { gindName :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON GeoIpNodeDatabase where
  toJSON GeoIpNodeDatabase {..} =
    object ["name" .= gindName]

instance FromJSON GeoIpNodeDatabase where
  parseJSON = withObject "GeoIpNodeDatabase" $ \o ->
    GeoIpNodeDatabase <$> o .: "name"

geoIpNodeDatabaseNameLens :: Lens' GeoIpNodeDatabase Text
geoIpNodeDatabaseNameLens =
  lens gindName (\x y -> x {gindName = y})

-- | Per-node GeoIP statistics. @databases@ is the list of locally cached
-- database files; @files_in_temp@ lists transient files in the node's
-- temporary directory. Both default to @[]@ when the server omits them.
data GeoIpNodeStats = GeoIpNodeStats
  { ginsDatabases :: [GeoIpNodeDatabase],
    ginsFilesInTemp :: [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON GeoIpNodeStats where
  toJSON GeoIpNodeStats {..} =
    object
      [ "databases" .= ginsDatabases,
        "files_in_temp" .= ginsFilesInTemp
      ]

instance FromJSON GeoIpNodeStats where
  parseJSON = withObject "GeoIpNodeStats" $ \o ->
    GeoIpNodeStats
      <$> o .:? "databases" .!= []
      <*> o .:? "files_in_temp" .!= []

geoIpNodeStatsDatabasesLens :: Lens' GeoIpNodeStats [GeoIpNodeDatabase]
geoIpNodeStatsDatabasesLens =
  lens ginsDatabases (\x y -> x {ginsDatabases = y})

geoIpNodeStatsFilesInTempLens :: Lens' GeoIpNodeStats [Text]
geoIpNodeStatsFilesInTempLens =
  lens ginsFilesInTemp (\x y -> x {ginsFilesInTemp = y})

-- | Response body of @GET /_ingest/geoip/stats@. The @stats@ field
-- carries the aggregate 'GeoIpStats'; the @nodes@ field is a 'Map' keyed
-- by node id whose values are per-node 'GeoIpNodeStats'. Both fields are
-- documented as Required and parsed strictly with @.:@.
data GeoIpStatsResponse = GeoIpStatsResponse
  { gisrStats :: GeoIpStats,
    gisrNodes :: M.Map Text GeoIpNodeStats
  }
  deriving stock (Eq, Show)

instance ToJSON GeoIpStatsResponse where
  toJSON GeoIpStatsResponse {..} =
    object
      [ "stats" .= gisrStats,
        "nodes" .= gisrNodes
      ]

instance FromJSON GeoIpStatsResponse where
  parseJSON = withObject "GeoIpStatsResponse" $ \o ->
    GeoIpStatsResponse
      <$> o .: "stats"
      <*> o .: "nodes"

geoIpStatsResponseStatsLens :: Lens' GeoIpStatsResponse GeoIpStats
geoIpStatsResponseStatsLens =
  lens gisrStats (\x y -> x {gisrStats = y})

geoIpStatsResponseNodesLens :: Lens' GeoIpStatsResponse (M.Map Text GeoIpNodeStats)
geoIpStatsResponseNodesLens =
  lens gisrNodes (\x y -> x {gisrNodes = y})
