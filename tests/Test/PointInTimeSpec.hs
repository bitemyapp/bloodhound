module Test.PointInTimeSpec (spec) where

import qualified Data.Text as Text
import qualified Database.Bloodhound.ElasticSearch7.Requests as ES7Requests
import qualified Database.Bloodhound.ElasticSearch9.Client as ClientES9
import qualified Database.Bloodhound.ElasticSearch9.Types as ES9Types
import qualified Database.Bloodhound.OpenSearch2.Client as ClientOS2
import qualified Database.Bloodhound.OpenSearch3.Requests as OS3Requests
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
