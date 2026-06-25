{-# LANGUAGE OverloadedStrings #-}

module Test.IngestGeoIpSpec (spec) where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Scientific (Scientific)
import qualified Database.Bloodhound.ElasticSearch9.Requests as RequestsES9
import qualified Database.Bloodhound.ElasticSearch9.Types as Types
import TestsUtils.Import

hasKey :: Key -> LBS.ByteString -> Bool
hasKey k bs = case decode bs of
  Just (Object obj) -> k `KM.member` obj
  _ -> False

spec :: Spec
spec =
  describe "Ingest GeoIP / IP-location database APIs (/_ingest/geoip/*, /_ingest/ip_location/*)" $ do
    describe "GeoIpDatabaseId JSON" $ do
      it "round-trips an id" $ do
        let i = Types.GeoIpDatabaseId "my-geoip-db"
        decode (encode i) `shouldBe` Just i

      it "unGeoIpDatabaseId extracts the underlying Text" $
        Types.unGeoIpDatabaseId (Types.GeoIpDatabaseId "x")
          `shouldBe` ("x" :: Text)

    describe "GeoIpMaxmindConfig JSON" $ do
      it "encodes as {account_id: ...}" $
        encode (Types.GeoIpMaxmindConfig "my-key")
          `shouldBe` "{\"account_id\":\"my-key\"}"

      it "round-trips" $ do
        let c = Types.GeoIpMaxmindConfig "k"
        decode (encode c) `shouldBe` Just c

    describe "GeoIpDatabasePutBody JSON" $ do
      it "encodes a maxmind-only body, omitting ipinfo" $ do
        let body =
              Types.GeoIpDatabasePutBody
                { Types.gipbName = "GeoLite2-City.mmdb",
                  Types.gipbMaxmind = Just (Types.GeoIpMaxmindConfig "acct"),
                  Types.gipbIpInfo = Nothing
                }
        hasKey "ipinfo" (encode body) `shouldBe` False
        hasKey "maxmind" (encode body) `shouldBe` True
        decode (encode body) `shouldBe` Just body

      it "omits maxmind when Nothing" $ do
        let body =
              Types.GeoIpDatabasePutBody
                { Types.gipbName = "db",
                  Types.gipbMaxmind = Nothing,
                  Types.gipbIpInfo = Nothing
                }
        hasKey "maxmind" (encode body) `shouldBe` False
        hasKey "ipinfo" (encode body) `shouldBe` False
        decode (encode body) `shouldBe` Just body

      it "decodes a full body" $ do
        let raw =
              LBS.pack
                "{\"name\":\"GeoLite2-City.mmdb\",\"maxmind\":{\"account_id\":\"acct\"}}"
        case decode raw :: Maybe Types.GeoIpDatabasePutBody of
          Just b -> do
            Types.gipbName b `shouldBe` ("GeoLite2-City.mmdb" :: Text)
            Types.gipbMaxmind b
              `shouldBe` Just (Types.GeoIpMaxmindConfig "acct")
          Nothing -> expectationFailure "failed to decode GeoIpDatabasePutBody"

    describe "GeoIpDatabaseInfo JSON" $ do
      it "decodes a documented GET entry verbatim" $ do
        let raw =
              LBS.pack
                "{\"id\":\"my-geoip-db\",\"version\":42,\"modified_date_millis\":1700000000000,\"database\":{\"name\":\"GeoLite2-City.mmdb\"}}"
        case decode raw :: Maybe Types.GeoIpDatabaseInfo of
          Just info -> do
            Types.gidiId info `shouldBe` Just "my-geoip-db"
            Types.gidiVersion info `shouldBe` Just (42 :: Scientific)
          Nothing -> expectationFailure "failed to decode GeoIpDatabaseInfo"

      it "decodes an entry missing optional fields" $
        decode (LBS.pack "{\"id\":\"only-id\"}")
          `shouldSatisfy` (\x -> case x of Just (_ :: Types.GeoIpDatabaseInfo) -> True; _ -> False)

    describe "GeoIpDatabasesResponse JSON" $ do
      it "decodes a databases array" $ do
        let raw =
              LBS.pack
                "{\"databases\":[{\"id\":\"a\"},{\"id\":\"b\"}]}"
        case decode raw :: Maybe Types.GeoIpDatabasesResponse of
          Just resp -> length (Types.gdrDatabases resp) `shouldBe` 2
          Nothing -> expectationFailure "failed to decode GeoIpDatabasesResponse"

      it "defaults a missing databases key to []" $
        case decode (LBS.pack "{}") :: Maybe Types.GeoIpDatabasesResponse of
          Just resp -> length (Types.gdrDatabases resp) `shouldBe` 0
          Nothing -> expectationFailure "failed to decode empty GeoIpDatabasesResponse"

    describe "GeoIpStats JSON" $ do
      it "decodes a stats object verbatim" $ do
        let raw =
              LBS.pack
                "{\"successful_downloads\":3,\"failed_downloads\":1,\"total_download_time\":4591,\"databases_count\":2,\"skipped_updates\":0,\"expired_databases\":0}"
        case decode raw :: Maybe Types.GeoIpStats of
          Just s -> do
            Types.gisSuccessfulDownloads s
              `shouldBe` Just (3 :: Scientific)
            Types.gisDatabasesCount s
              `shouldBe` Just (2 :: Scientific)
          Nothing -> expectationFailure "failed to decode GeoIpStats"

      it "decodes an empty object (all Nothing)" $
        decode (LBS.pack "{}")
          `shouldBe` Just
            (Types.GeoIpStats Nothing Nothing Nothing Nothing Nothing Nothing)

    describe "GeoIpNodeStats JSON" $ do
      it "decodes per-node databases and files_in_temp" $ do
        let raw =
              LBS.pack
                "{\"databases\":[{\"name\":\"GeoLite2-City.mmdb\"}],\"files_in_temp\":[\"tmp1\"]}"
        case decode raw :: Maybe Types.GeoIpNodeStats of
          Just ns -> do
            length (Types.ginsDatabases ns) `shouldBe` 1
            Types.ginsFilesInTemp ns `shouldBe` ["tmp1"]
          Nothing -> expectationFailure "failed to decode GeoIpNodeStats"

    describe "GeoIpStatsResponse JSON" $ do
      it "decodes the documented stats+nodes shape" $ do
        let raw =
              LBS.pack
                "{\"stats\":{\"successful_downloads\":1,\"failed_downloads\":0,\"total_download_time\":10,\"databases_count\":1,\"skipped_updates\":0,\"expired_databases\":0},\"nodes\":{\"node-1\":{\"databases\":[{\"name\":\"GeoLite2-City.mmdb\"}],\"files_in_temp\":[]}}}"
        case decode raw :: Maybe Types.GeoIpStatsResponse of
          Just resp -> do
            Types.gisrStats resp
              `shouldSatisfy` isJust
            length (Types.gisrNodes resp) `shouldBe` 1
          Nothing -> expectationFailure "failed to decode GeoIpStatsResponse"

      it "decodes a response missing stats" $
        case decode (LBS.pack "{\"nodes\":{}}") :: Maybe Types.GeoIpStatsResponse of
          Just resp -> do
            Types.gisrStats resp `shouldBe` Nothing
            length (Types.gisrNodes resp) `shouldBe` 0
          Nothing -> expectationFailure "failed to decode stats-less response"

    describe "endpoint shape" $ do
      it "GETs /_ingest/geoip/stats with no body" $ do
        let req = RequestsES9.getGeoIpStats
        getRawEndpoint (bhRequestEndpoint req)
          `shouldBe` ["_ingest", "geoip", "stats"]
        bhRequestBody req `shouldSatisfy` isNothing

      it "GETs /_ingest/geoip/database (all) with no body" $ do
        let req = RequestsES9.getGeoIpDatabases
        getRawEndpoint (bhRequestEndpoint req)
          `shouldBe` ["_ingest", "geoip", "database"]

      it "GETs /_ingest/geoip/database/<id>" $ do
        let req = RequestsES9.getGeoIpDatabase "mydb"
        getRawEndpoint (bhRequestEndpoint req)
          `shouldBe` ["_ingest", "geoip", "database", "mydb"]

      it "PUTs /_ingest/geoip/database/<id> with a body" $ do
        let body =
              Types.GeoIpDatabasePutBody
                { Types.gipbName = "GeoLite2-City.mmdb",
                  Types.gipbMaxmind = Just (Types.GeoIpMaxmindConfig "acct"),
                  Types.gipbIpInfo = Nothing
                }
            req = RequestsES9.putGeoIpDatabase "mydb" body
        getRawEndpoint (bhRequestEndpoint req)
          `shouldBe` ["_ingest", "geoip", "database", "mydb"]
        bhRequestBody req `shouldSatisfy` isJust

      it "DELETEs /_ingest/geoip/database/<id>" $ do
        let req = RequestsES9.deleteGeoIpDatabase "*"
        getRawEndpoint (bhRequestEndpoint req)
          `shouldBe` ["_ingest", "geoip", "database", "*"]
        bhRequestBody req `shouldSatisfy` isNothing

      it "GETs /_ingest/ip_location/database/<id>" $ do
        let req = RequestsES9.getIpLocationDatabase "ipdb"
        getRawEndpoint (bhRequestEndpoint req)
          `shouldBe` ["_ingest", "ip_location", "database", "ipdb"]

      it "GETs /_ingest/ip_location/database (all) with no body" $ do
        let req = RequestsES9.getIpLocationDatabases
        getRawEndpoint (bhRequestEndpoint req)
          `shouldBe` ["_ingest", "ip_location", "database"]
        bhRequestBody req `shouldSatisfy` isNothing

      it "PUTs /_ingest/ip_location/database/<id> with a body" $ do
        let body =
              Types.GeoIpDatabasePutBody
                { Types.gipbName = "ipinfo-db",
                  Types.gipbMaxmind = Nothing,
                  Types.gipbIpInfo = Just (object ["token" .= ("t" :: Text)])
                }
            req = RequestsES9.putIpLocationDatabase "ipdb" body
        getRawEndpoint (bhRequestEndpoint req)
          `shouldBe` ["_ingest", "ip_location", "database", "ipdb"]
        bhRequestBody req `shouldSatisfy` isJust

      it "DELETEs /_ingest/ip_location/database/<id>" $ do
        let req = RequestsES9.deleteIpLocationDatabase "ipdb"
        getRawEndpoint (bhRequestEndpoint req)
          `shouldBe` ["_ingest", "ip_location", "database", "ipdb"]
