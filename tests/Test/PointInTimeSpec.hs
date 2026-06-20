module Test.PointInTimeSpec (spec) where

import qualified Data.Text as Text
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Database.Bloodhound.ElasticSearch7.Client as ClientES7
import qualified Database.Bloodhound.ElasticSearch7.Requests as ES7Requests
import qualified Database.Bloodhound.ElasticSearch7.Types as ES7Types
import qualified Database.Bloodhound.ElasticSearch9.Client as ClientES9
import qualified Database.Bloodhound.ElasticSearch9.Types as ES9Types
import qualified Database.Bloodhound.OpenSearch2.Client as ClientOS2
import qualified Database.Bloodhound.OpenSearch2.Requests as OS2Requests
import qualified Database.Bloodhound.OpenSearch2.Types as OS2Types
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
import qualified Database.Bloodhound.OpenSearch3.Types as OS3Types
import Optics (set, view)
import TestsUtils.Common
import TestsUtils.Import
import Prelude

spec :: Spec
spec = do
  describe "KeepAlive rendering" $ do
    it "renders a single-minute value as <n>m" $
      keepAliveToText (keepAliveMinutes 1) `shouldBe` "1m"

    it "renders every supported unit suffix" $ do
      keepAliveToText (keepAliveDays 1) `shouldBe` "1d"
      keepAliveToText (keepAliveHours 1) `shouldBe` "1h"
      keepAliveToText (keepAliveMinutes 1) `shouldBe` "1m"
      keepAliveToText (keepAliveSeconds 30) `shouldBe` "30s"
      keepAliveToText (keepAliveMilliseconds 500) `shouldBe` "500ms"
      keepAliveToText (keepAliveMicroseconds 5) `shouldBe` "5micros"
      keepAliveToText (keepAliveNanoseconds 7) `shouldBe` "7nanos"

    it "Show instance matches the wire format" $
      show (keepAliveSeconds 30) `shouldBe` "30s"

  describe "KeepAlive JSON" $ do
    it "encodes as a JSON string in <n><unit> form" $
      decode (encode (keepAliveMinutes 1)) `shouldBe` Just ("1m" :: Text.Text)

    it "decodes a plain @1m@ string back to KeepAlive" $
      decode (encode ("1m" :: Text.Text)) `shouldBe` Just (keepAliveMinutes 1)

    it "round-trips through ToJSON/FromJSON for every unit" $
      mapM_
        (\ka -> (decode . encode) ka `shouldBe` Just ka)
        [ keepAliveDays 2,
          keepAliveHours 12,
          keepAliveMinutes 1,
          keepAliveSeconds 45,
          keepAliveMilliseconds 250,
          keepAliveMicroseconds 9,
          keepAliveNanoseconds 3
        ]

    it "rejects malformed input (no magnitude)" $
      decode (encode ("" :: Text.Text)) `shouldBe` (Nothing :: Maybe KeepAlive)

    it "rejects malformed input (bad unit)" $
      decode (encode ("1x" :: Text.Text)) `shouldBe` (Nothing :: Maybe KeepAlive)

    it "rejects magnitudes that overflow Word32" $
      decode (encode ("4294967296s" :: Text.Text)) `shouldBe` (Nothing :: Maybe KeepAlive)

    it "accepts leading zeros in the magnitude" $
      decode (encode ("01s" :: Text.Text)) `shouldBe` Just (keepAliveSeconds 1)

    it "forwards zero durations as-is (the server will reject them)" $ do
      keepAliveToText (keepAliveSeconds 0) `shouldBe` "0s"
      getRawEndpointQueries
        (bhRequestEndpoint (ES7Requests.openPointInTime testIndex (keepAliveSeconds 0)))
        `shouldBe` [("keep_alive", Just "0s")]

  describe "PointInTime JSON" $ do
    it "encodes to the wire object {\"id\",\"keep_alive\"} with KeepAlive rendered as <n><unit>" $
      encode (PointInTime "pit-id" (keepAliveMinutes 1))
        `shouldBe` "{\"id\":\"pit-id\",\"keep_alive\":\"1m\"}"

    it "round-trips a PointInTime through ToJSON/FromJSON" $ do
      let pit = PointInTime "pit-id" (keepAliveMinutes 1)
      (decode . encode) pit `shouldBe` Just pit

    it "round-trips through ToJSON/FromJSON for every KeepAlive unit" $
      mapM_
        ( \ka -> do
            let pit = PointInTime "pit-id" ka
            (decode . encode) pit `shouldBe` Just pit
        )
        [ keepAliveDays 2,
          keepAliveHours 12,
          keepAliveMinutes 1,
          keepAliveSeconds 45,
          keepAliveMilliseconds 250,
          keepAliveMicroseconds 9,
          keepAliveNanoseconds 3
        ]

    it "decodes a well-formed wire object into PointInTime" $
      decode "{\"id\":\"pit-id\",\"keep_alive\":\"1m\"}"
        `shouldBe` Just (PointInTime "pit-id" (keepAliveMinutes 1))

    it "rejects malformed keep_alive values in the wire object" $
      decode "{\"id\":\"pit-id\",\"keep_alive\":\"1x\"}"
        `shouldBe` (Nothing :: Maybe PointInTime)

    it "rejects a missing keep_alive field" $
      decode "{\"id\":\"pit-id\"}"
        `shouldBe` (Nothing :: Maybe PointInTime)

    it "pointInTimeKeepAliveLens round-trips a KeepAlive" $ do
      let pit = PointInTime "pit-id" (keepAliveMinutes 1)
          pit' = set pointInTimeKeepAliveLens (keepAliveSeconds 30) pit
      view pointInTimeKeepAliveLens pit' `shouldBe` keepAliveSeconds 30

  describe "openPointInTime endpoint shape" $ do
    -- Pure checks against the BHRequest shape; no live backend needed.
    it "ES7 emits /{index}/_pit with keep_alive as a query param (not in the path)" $ do
      let req = ES7Requests.openPointInTime testIndex (keepAliveSeconds 30)
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` [unIndexName testIndex, "_pit"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("keep_alive", Just "30s")]

    it "OS3 emits /{index}/_search/point_in_time with keep_alive as a query param" $ do
      let req = OS3Requests.openPointInTime testIndex (keepAliveMinutes 5)
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` [unIndexName testIndex, "_search", "point_in_time"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("keep_alive", Just "5m")]

  describe "listAllPITs endpoint shape" $ do
    it "ES7 emits GET /_pit with no query params" $ do
      let req = ES7Requests.listAllPITs
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_pit"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "OS2 emits GET /_search/point_in_time with no query params" $ do
      let req = OS2Requests.listAllPITs
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_search", "point_in_time"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "OS3 emits GET /_search/point_in_time with no query params" $ do
      let req = OS3Requests.listAllPITs
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_search", "point_in_time"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

  describe "listAllPITs JSON (ElasticSearch)" $ do
    it "decodes a well-formed {\"pits\":[{\"id\",\"keep_alive\"}]} payload" $
      decode "{\"pits\":[{\"id\":\"pit-1\",\"keep_alive\":\"1m\"},{\"id\":\"pit-2\",\"keep_alive\":\"30s\"}]}"
        `shouldBe` Just
          ( ES7Types.ListPITsResponse
              [ PointInTime "pit-1" (keepAliveMinutes 1),
                PointInTime "pit-2" (keepAliveSeconds 30)
              ]
          )

    it "round-trips a ListPITsResponse through ToJSON/FromJSON" $ do
      let resp =
            ES7Types.ListPITsResponse
              [ PointInTime "pit-1" (keepAliveMinutes 1),
                PointInTime "pit-2" (keepAliveSeconds 30)
              ]
      (decode . encode) resp `shouldBe` Just resp

    it "decodes an empty pits array" $
      decode "{\"pits\":[]}"
        `shouldBe` Just (ES7Types.ListPITsResponse [])

    it "rejects a missing pits field" $
      decode "{\"id\":\"pit-1\"}"
        `shouldBe` (Nothing :: Maybe ES7Types.ListPITsResponse)

    it "rejects a malformed keep_alive in a pits element" $
      decode "{\"pits\":[{\"id\":\"pit-1\",\"keep_alive\":\"1x\"}]}"
        `shouldBe` (Nothing :: Maybe ES7Types.ListPITsResponse)

  describe "listAllPITs JSON (OpenSearch 2)" $ do
    it "decodes a well-formed {\"pits\":[{\"pit_id\",\"_shards\",\"creation_time\"}]} payload" $
      decode
        "{\"pits\":[{\"pit_id\":\"pit-1\",\"_shards\":{\"total\":2,\"successful\":2,\"skipped\":0,\"failed\":0},\"creation_time\":1700000000.0}]}"
        `shouldBe` Just
          ( OS2Types.ListPITsResponse
              [ OS2Types.OpenPointInTimeResponse
                  "pit-1"
                  (ShardResult 2 2 0 0)
                  1700000000.0
              ]
          )

    it "round-trips a ListPITsResponse through ToJSON/FromJSON" $ do
      let resp =
            OS2Types.ListPITsResponse
              [ OS2Types.OpenPointInTimeResponse "pit-1" (ShardResult 1 1 0 0) 1700000000.0
              ]
      (decode . encode) resp `shouldBe` Just resp

    it "decodes an empty pits array" $
      decode "{\"pits\":[]}"
        `shouldBe` Just (OS2Types.ListPITsResponse [])

    it "rejects a missing pits field" $
      decode "{\"pit_id\":\"pit-1\"}"
        `shouldBe` (Nothing :: Maybe OS2Types.ListPITsResponse)

    it "rejects a malformed pit_id in a pits element" $
      decode "{\"pits\":[{\"pit_id\":42,\"_shards\":{\"total\":1,\"successful\":1,\"skipped\":0,\"failed\":0},\"creation_time\":1.0}]}"
        `shouldBe` (Nothing :: Maybe OS2Types.ListPITsResponse)

  describe "listAllPITs JSON (OpenSearch 3)" $ do
    -- Note: POSIXMS's ToJSON renders the underlying UTCTime as an ISO-8601
    -- string while FromJSON expects a numeric millisecond count, so the
    -- codec is asymmetric by design (mirroring ES's wire behaviour). We
    -- only verify the decode direction, which is the direction a response
    -- flows off the wire, and check the pit_id / _shards fields rather
    -- than reconstructing the POSIXMS value (avoids duplicating the
    -- parser's truncation arithmetic here).
    it "decodes a well-formed {\"pits\":[{\"pit_id\",\"_shards\",\"creation_time\"}]} payload" $
      decode
        "{\"pits\":[{\"pit_id\":\"pit-1\",\"_shards\":{\"total\":2,\"successful\":2,\"skipped\":0,\"failed\":0},\"creation_time\":1700000000123}]}"
        `shouldBe` Just
          ( OS3Types.ListPITsResponse
              [ OS3Types.OpenPointInTimeResponse
                  "pit-1"
                  (ShardResult 2 2 0 0)
                  (posixMSFromMillis 1700000000123)
              ]
          )

    it "the decoded pit_id and _shards match the wire payload" $ do
      let decoded = decode "{\"pits\":[{\"pit_id\":\"pit-99\",\"_shards\":{\"total\":4,\"successful\":3,\"skipped\":1,\"failed\":0},\"creation_time\":1700000000000}]}" :: Maybe OS3Types.ListPITsResponse
      case decoded of
        Just (OS3Types.ListPITsResponse [p]) -> do
          OS3Types.oos3PitId p `shouldBe` "pit-99"
          OS3Types.oos3Shards p `shouldBe` ShardResult 4 3 1 0
        _ -> expectationFailure "expected a single-element ListPITsResponse"

    it "decodes an empty pits array" $
      decode "{\"pits\":[]}"
        `shouldBe` Just (OS3Types.ListPITsResponse [])

    it "rejects a missing pits field" $
      decode "{\"pit_id\":\"pit-1\"}"
        `shouldBe` (Nothing :: Maybe OS3Types.ListPITsResponse)

    it "rejects a malformed _shards object in a pits element" $
      decode "{\"pits\":[{\"pit_id\":\"pit-1\",\"_shards\":\"not-an-object\",\"creation_time\":1700000000123}]}"
        `shouldBe` (Nothing :: Maybe OS3Types.ListPITsResponse)

  describe "Point in time (PIT) API (ElasticSearch 7)" $ do
    it' <- runIO esOnlyIT
    it' "returns a single document using the point in time (PIT) API" $
      withTestEnv $ do
        _ <- insertData
        _ <- insertOther
        let search =
              ( mkSearch
                  (Just $ MatchAllQuery Nothing)
                  Nothing
              )
                { size = Size 1
                }
        regular_search <- searchTweet search
        pit_search' <- pitSearch testIndex (keepAliveMinutes 1) search :: BH IO [Hit Tweet]
        let pit_search = map hitSource pit_search'
        liftIO $
          regular_search `shouldBe` Right exampleTweet -- Check that the size restriction is being honored
        liftIO $
          pit_search `shouldMatchList` [Just exampleTweet]
    it' "returns many documents using the point in time (PIT) API" $
      withTestEnv $ do
        resetIndex
        let ids = [1 .. 1000]
        let docs = map exampleTweetWithAge ids
        let docIds = map (Text.pack . show) ids
        mapM_ (uncurry insertTweetWithDocId) (docs `zip` docIds)
        let sort = mkSort (FieldName "postDate") Ascending
        let search =
              ( mkSearch
                  (Just $ MatchAllQuery Nothing)
                  Nothing
              )
                { sortBody = Just [DefaultSortSpec sort]
                }
        scan_search' <- scanSearch testIndex search :: BH IO [Hit Tweet]
        let scan_search = map hitSource scan_search'
        pit_search' <- pitSearch testIndex (keepAliveMinutes 1) search :: BH IO [Hit Tweet]
        let pit_search = map hitSource pit_search'
        let expectedHits = map Just docs
        liftIO $
          scan_search `shouldMatchList` expectedHits
        liftIO $
          pit_search `shouldMatchList` expectedHits
    it' "listAllPITs returns the id of an open PIT" $
      withTestEnv $ do
        resetIndex
        openResp <- ClientES7.openPointInTime testIndex (keepAliveMinutes 1)
        case openResp of
          Left e -> liftIO $ expectationFailure $ "openPointInTime failed: " <> show e
          Right OpenPointInTimeResponse {..} -> do
            listResult <-
              try (ClientES7.listAllPITs :: BH IO [PointInTime]) ::
                BH IO (Either EsError [PointInTime])
            -- Always close the PIT (auto-expire is 1m, but be tidy).
            -- closePointInTime returns a ParsedEsResponse (no transport
            -- throw for a valid pit id), so we just discard the result.
            _ <- ClientES7.closePointInTime (ClosePointInTime oPitId)
            case listResult of
              Left (EsError (Just 405) _) ->
                liftIO $
                  pendingWith
                    "GET /_pit not supported by this server (requires ES >= 7.16)"
              Left err ->
                liftIO $ expectationFailure $ "listAllPITs failed: " <> show err
              Right pits -> do
                let ids = map pointInTimeId pits
                liftIO $ oPitId `elem` ids `shouldBe` True

  describe "Point in time (PIT) API (ElasticSearch 9)" $ do
    it "round-trips OpenPointInTimeResponse through ToJSON/FromJSON" $ do
      let resp = ES9Types.OpenPointInTimeResponse "pit-id-xyz"
      decode (encode resp) `shouldBe` Just resp

    it "round-trips ClosePointInTime through ToJSON/FromJSON" $ do
      let cpit = ES9Types.ClosePointInTime "pit-id-xyz"
      decode (encode cpit) `shouldBe` Just cpit

    it "round-trips ClosePointInTimeResponse through ToJSON/FromJSON" $ do
      let resp = ES9Types.ClosePointInTimeResponse True 5
      decode (encode resp) `shouldBe` Just resp

    it "uses the ES9 local PointInTime types (not the ES7 inherited ones)" $
      withTestEnv $ do
        _ <- insertData
        let search =
              ( mkSearch
                  (Just $ MatchAllQuery Nothing)
                  Nothing
              )
                { size = Size 1
                }
        -- This exercises the ES9 client's pitSearch which uses OpenPointInTimeResponse { oes9PitId }
        -- rather than the ES7 inherited field name oPitId.
        pit_search' <- ClientES9.pitSearch testIndex (keepAliveMinutes 1) search :: BH IO [Hit Tweet]
        let pit_search = map hitSource pit_search'
        liftIO $
          pit_search `shouldMatchList` [Just exampleTweet]

  xdescribe "Point in time (PIT) API (OpenSearch 2)" $ do
    it' <- runIO os2OnlyIT
    it' "returns a single document using the point in time (PIT) API" $
      withTestEnv $ do
        _ <- insertData
        _ <- insertOther
        let search =
              ( mkSearch
                  (Just $ MatchAllQuery Nothing)
                  Nothing
              )
                { size = Size 1
                }
        regular_search <- searchTweet search
        pit_search' <- ClientOS2.pitSearch testIndex (keepAliveMinutes 1) search :: BH IO [Hit Tweet]
        let pit_search = map hitSource pit_search'
        liftIO $
          regular_search `shouldBe` Right exampleTweet -- Check that the size restriction is being honored
        liftIO $
          pit_search `shouldMatchList` [Just exampleTweet]
    it' "returns many documents using the point in time (PIT) API" $
      withTestEnv $ do
        resetIndex
        let ids = [1 .. 1000]
        let docs = map exampleTweetWithAge ids
        let docIds = map (Text.pack . show) ids
        mapM_ (uncurry insertTweetWithDocId) (docs `zip` docIds)
        let sort = mkSort (FieldName "postDate") Ascending
        let search =
              ( mkSearch
                  (Just $ MatchAllQuery Nothing)
                  Nothing
              )
                { sortBody = Just [DefaultSortSpec sort]
                }
        scan_search' <- scanSearch testIndex search :: BH IO [Hit Tweet]
        let scan_search = map hitSource scan_search'
        pit_search' <- ClientOS2.pitSearch testIndex (keepAliveMinutes 1) search :: BH IO [Hit Tweet]
        let pit_search = map hitSource pit_search'
        let expectedHits = map Just docs
        liftIO $
          scan_search `shouldMatchList` expectedHits
        liftIO $
          pit_search `shouldMatchList` expectedHits

-- | Build a 'POSIXMS' from a millisecond count, mirroring the
-- 'FromJSON' instance's truncating behaviour so the expected value in
-- the OS3 decode test matches what the parser actually yields.
posixMSFromMillis :: Integer -> POSIXMS
posixMSFromMillis n = POSIXMS (posixSecondsToUTCTime (fromInteger (n `div` 1000)))
