{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.EventQueryLanguageSpec (spec) where

import Data.Aeson
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Text as T
import Database.Bloodhound.Client.Cluster (BackendType (..))
import qualified Database.Bloodhound.ElasticSearch7.Client as ClientES7
import qualified Database.Bloodhound.ElasticSearch7.Requests as RequestsES7
import qualified Database.Bloodhound.ElasticSearch7.Types as ES7Types
import qualified Database.Bloodhound.ElasticSearch8.Client as ClientES8
import qualified Database.Bloodhound.ElasticSearch8.Requests as RequestsES8
import qualified Database.Bloodhound.ElasticSearch9.Client as ClientES9
import qualified Database.Bloodhound.ElasticSearch9.Requests as RequestsES9
import TestsUtils.Common
import TestsUtils.Import

hasKey :: Key -> LBS.ByteString -> Bool
hasKey k bs = case decode bs of
  Just (Object obj) -> k `KM.member` obj
  _ -> False

-- | Minimal request value carrying only the required 'eqlQuery' field.
minimalRequest :: ES7Types.EQLRequest
minimalRequest =
  ES7Types.EQLRequest
    { ES7Types.eqlQuery = "process where process.name == \"cmd.exe\"",
      ES7Types.eqlQueryId = Nothing,
      ES7Types.eqlWaitForCompletionTimeout = Nothing,
      ES7Types.eqlKeepOnCompletion = Nothing,
      ES7Types.eqlKeepAlive = Nothing,
      ES7Types.eqlSize = Nothing,
      ES7Types.eqlFetchSize = Nothing,
      ES7Types.eqlFields = Nothing,
      ES7Types.eqlFilter = Nothing,
      ES7Types.eqlResultPosition = Nothing,
      ES7Types.eqlTiebreakerField = Nothing,
      ES7Types.eqlEventCategoryField = Nothing,
      ES7Types.eqlTimestampField = Nothing,
      ES7Types.eqlParams = Nothing
    }

-- | Fully-populated request value with every optional field set.
fullRequest :: ES7Types.EQLRequest
fullRequest =
  ES7Types.EQLRequest
    { ES7Types.eqlQuery = "process where process.name == \"cmd.exe\"",
      ES7Types.eqlQueryId = Just "q-42",
      ES7Types.eqlWaitForCompletionTimeout = Just "5s",
      ES7Types.eqlKeepOnCompletion = Just True,
      ES7Types.eqlKeepAlive = Just "1m",
      ES7Types.eqlSize = Just 100,
      ES7Types.eqlFetchSize = Just 50,
      ES7Types.eqlFields = Just [toJSON ("@timestamp" :: Text)],
      ES7Types.eqlFilter = Just (Filter (TermQuery (Term "user" "alice") Nothing)),
      ES7Types.eqlResultPosition = Just ES7Types.EQLTail,
      ES7Types.eqlTiebreakerField = Just "tiebreaker",
      ES7Types.eqlEventCategoryField = Just "event.category",
      ES7Types.eqlTimestampField = Just "@timestamp",
      ES7Types.eqlParams = Just [toJSON ("foo" :: Text), toJSON (42 :: Int)]
    }

spec :: Spec
spec = describe "EQL Search API (POST /{index}/_eql/search)" $ do
  describe "EQLRequest JSON" $ do
    it "serializes the required query field" $ do
      let json = encode minimalRequest
      json `shouldSatisfy` hasKey "query"

    it "omits all optional Nothing fields" $ do
      let json = encode minimalRequest
      json `shouldNotSatisfy` hasKey "query_id"
      json `shouldNotSatisfy` hasKey "wait_for_completion_timeout"
      json `shouldNotSatisfy` hasKey "keep_on_completion"
      json `shouldNotSatisfy` hasKey "keep_alive"
      json `shouldNotSatisfy` hasKey "size"
      json `shouldNotSatisfy` hasKey "fetch_size"
      json `shouldNotSatisfy` hasKey "fields"
      json `shouldNotSatisfy` hasKey "filter"
      json `shouldNotSatisfy` hasKey "result_position"
      json `shouldNotSatisfy` hasKey "tiebreaker_field"
      json `shouldNotSatisfy` hasKey "event_category_field"
      json `shouldNotSatisfy` hasKey "timestamp_field"
      json `shouldNotSatisfy` hasKey "params"

    it "includes optional fields when set" $ do
      let json = encode fullRequest
      json `shouldSatisfy` hasKey "query_id"
      json `shouldSatisfy` hasKey "wait_for_completion_timeout"
      json `shouldSatisfy` hasKey "keep_on_completion"
      json `shouldSatisfy` hasKey "keep_alive"
      json `shouldSatisfy` hasKey "size"
      json `shouldSatisfy` hasKey "fetch_size"
      json `shouldSatisfy` hasKey "fields"
      json `shouldSatisfy` hasKey "filter"
      json `shouldSatisfy` hasKey "result_position"
      json `shouldSatisfy` hasKey "tiebreaker_field"
      json `shouldSatisfy` hasKey "event_category_field"
      json `shouldSatisfy` hasKey "timestamp_field"
      json `shouldSatisfy` hasKey "params"

    it "encodes result_position as a bare string (\"head\"/\"tail\")" $ do
      let json = encode fullRequest
      let Just (Object obj) = decode json
      KM.lookup "result_position" obj `shouldBe` Just "tail"
      let headReq = fullRequest {ES7Types.eqlResultPosition = Just ES7Types.EQLHead}
      let Just (Object objH) = decode (encode headReq)
      KM.lookup "result_position" objH `shouldBe` Just "head"

    it "round-trips a minimal request through ToJSON/FromJSON" $
      decode (encode minimalRequest) `shouldBe` Just minimalRequest

    it "round-trips a fully-populated request through ToJSON/FromJSON" $
      decode (encode fullRequest) `shouldBe` Just fullRequest

  describe "EQLResult JSON" $ do
    it "decodes a complete synchronous response with one event" $ do
      let raw =
            LBS.pack
              "{\"is_running\":false,\"did_timeout\":false,\"timed_out\":false,\"took\":3,\"total\":{\"value\":1,\"relation\":\"eq\"},\"hits\":{\"total\":{\"value\":1,\"relation\":\"eq\"},\"events\":[{\"_index\":\"logs-1\",\"_id\":\"1\",\"_source\":{\"event\":{\"category\":\"process\"}},\"_version\":1,\"_seq_no\":0,\"_primary_term\":1}]}}"
      let Just (result :: ES7Types.EQLResult Value) = decode raw
      ES7Types.eqlIsRunning result `shouldBe` Just False
      ES7Types.eqlTimedOut result `shouldBe` Just False
      ES7Types.eqlTook result `shouldBe` Just 3
      ES7Types.eqlTotal result
        `shouldBe` Just (ES7Types.EQLTotal 1 ES7Types.EQLTotalEq)
      let Just hits = ES7Types.eqlHits result
      ES7Types.eqlHitsTotal hits
        `shouldBe` Just (ES7Types.EQLTotal 1 ES7Types.EQLTotalEq)
      length (ES7Types.eqlHitsEvents hits) `shouldBe` 1
      let event = head (ES7Types.eqlHitsEvents hits)
      ES7Types.eqlHitIndex event `shouldBe` Just "logs-1"
      ES7Types.eqlHitDocId event `shouldBe` Just "1"
      ES7Types.eqlHitVersion event `shouldBe` Just 1
      ES7Types.eqlHitSeqNo event `shouldBe` Just 0
      ES7Types.eqlHitPrimaryTerm event `shouldBe` Just 1

    it "decodes a still-running async response (no hits/pits)" $ do
      let raw = LBS.pack "{\"is_running\":true,\"did_timeout\":false,\"timed_out\":false,\"took\":1}"
      let Just (result :: ES7Types.EQLResult Value) = decode raw
      ES7Types.eqlIsRunning result `shouldBe` Just True
      ES7Types.eqlHits result `shouldSatisfy` isNothing
      ES7Types.eqlPits result `shouldSatisfy` isNothing

    it "decodes a response with pits array (async with keep_on_completion)" $ do
      let raw =
            LBS.pack
              "{\"is_running\":false,\"took\":2,\"pits\":[{\"id\":\"46ToAwMDaWR5fdfdfdf==\",\"keep_alive\":\"1m\"}]}"
      let Just (result :: ES7Types.EQLResult Value) = decode raw
      let Just pits = ES7Types.eqlPits result
      length pits `shouldBe` 1
      ES7Types.eqlPitId (head pits) `shouldBe` "46ToAwMDaWR5fdfdfdf=="
      ES7Types.eqlPitKeepAlive (head pits) `shouldBe` Just "1m"

  describe "small types JSON" $ do
    it "round-trips EQLTotal through ToJSON/FromJSON" $ do
      let total = ES7Types.EQLTotal 42 ES7Types.EQLTotalEq
      decode (encode total) `shouldBe` Just total
      let totalGte = ES7Types.EQLTotal 100 ES7Types.EQLTotalGte
      decode (encode totalGte) `shouldBe` Just totalGte

    it "round-trips EQLResultPosition through ToJSON/FromJSON" $ do
      decode (encode ES7Types.EQLHead) `shouldBe` Just ES7Types.EQLHead
      decode (encode ES7Types.EQLTail) `shouldBe` Just ES7Types.EQLTail

    it "round-trips EQLPit through ToJSON/FromJSON" $ do
      let pit = ES7Types.EQLPit "abc" (Just "30s")
      decode (encode pit) `shouldBe` Just pit

    it "rejects unknown result_position strings" $ do
      let raw = LBS.pack "\"sideways\""
      let parsed = decode raw :: Maybe ES7Types.EQLResultPosition
      parsed `shouldBe` Nothing

    it "rejects unknown total relation strings" $ do
      let raw = LBS.pack "{\"value\":1,\"relation\":\"around\"}"
      let parsed = decode raw :: Maybe ES7Types.EQLTotal
      parsed `shouldBe` Nothing

  describe "endpoint shape" $ do
    let index = [qqIndexName|eql-shape-test|]

    it "ES7 POSTs to /{index}/_eql/search with no query string" $ do
      let req = RequestsES7.eqlSearch @Value index minimalRequest
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` [unIndexName index, "_eql", "search"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "ES7 embeds the query field in the body" $ do
      let req = RequestsES7.eqlSearch @Value index minimalRequest
      let body = bhRequestBody req
      body `shouldSatisfy` isJust
      let Just bodyBytes = body
      hasKey "query" bodyBytes `shouldBe` True

    it "ES8 reuses the ES7 request builder (identical endpoint)" $ do
      let req8 = RequestsES8.eqlSearch @Value index minimalRequest
      getRawEndpoint (bhRequestEndpoint req8)
        `shouldBe` [unIndexName index, "_eql", "search"]
      getRawEndpointQueries (bhRequestEndpoint req8) `shouldBe` []

    it "ES9 reuses the ES8 request builder (identical endpoint)" $ do
      let req9 = RequestsES9.eqlSearch @Value index minimalRequest
      getRawEndpoint (bhRequestEndpoint req9)
        `shouldBe` [unIndexName index, "_eql", "search"]
      getRawEndpointQueries (bhRequestEndpoint req9) `shouldBe` []

  describe "live integration (requires ES7.10+ backend)" $
    backendSpecific [ElasticSearch7, ElasticSearch8, ElasticSearch9] $ do
      it "returns events matching an EQL predicate" $
        withTestEnv $ do
          _ <- insertEqlData
          result <- eqlSearchForBackend ("process where true" :: Text)
          case result of
            Left e ->
              liftIO $
                expectationFailure $
                  "eqlSearch failed: " <> show e
            Right eqlResult -> liftIO $ do
              ES7Types.eqlIsRunning eqlResult
                `shouldSatisfy` (\x -> x == Just False || isNothing x)
              let mbHits = ES7Types.eqlHits eqlResult
              mbHits `shouldSatisfy` isJust
              let Just hits = mbHits
              length (ES7Types.eqlHitsEvents hits)
                `shouldSatisfy` (\n -> n >= 1)
              let total = ES7Types.eqlHitsTotal hits
              total `shouldSatisfy` isJust
              let Just (ES7Types.EQLTotal v _) = total
              v `shouldSatisfy` (>= 1)

-- ---------------------------------------------------------------------------
-- - EQL test fixtures
-- ---------------------------------------------------------------------------

eqlTestIndex :: IndexName
eqlTestIndex = [qqIndexName|bloodhound-tests-eql-1|]

-- | Sample event document. The @timestamp@ and @event.category@ fields
-- are required by EQL; @message@ is included so the decoded @_source@
-- has a recognisable value.
data EqlEvent = EqlEvent
  { eqlEventTimestamp :: Text,
    eqlEventEvent :: EventCategory,
    eqlEventMessage :: Text
  }
  deriving stock (Eq, Show)

newtype EventCategory = EventCategory {eventCategory :: Value}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

instance ToJSON EqlEvent where
  toJSON e =
    object
      [ "@timestamp" .= eqlEventTimestamp e,
        "event" .= eqlEventEvent e,
        "message" .= eqlEventMessage e
      ]

instance FromJSON EqlEvent where
  parseJSON (Object v) =
    EqlEvent
      <$> v .: "@timestamp"
      <*> v .: "event"
      <*> v .: "message"
  parseJSON _ = empty

-- | Mapping declaring @\\@timestamp@ as a date and @event.category@ as a
-- keyword — the two fields EQL needs to order events.
eqlEventMapping :: Value
eqlEventMapping =
  object
    [ "properties"
        .= object
          [ "@timestamp" .= object ["type" .= ("date" :: Text)],
            "event"
              .= object
                [ "properties"
                    .= object
                      ["category" .= object ["type" .= ("keyword" :: Text)]]
                ],
            "message" .= object ["type" .= ("keyword" :: Text)]
          ]
    ]

exampleEqlEventA :: EqlEvent
exampleEqlEventA =
  EqlEvent
    { eqlEventTimestamp = "2020-12-06T21:00:00.000Z",
      eqlEventEvent = EventCategory (object ["category" .= ("process" :: Text)]),
      eqlEventMessage = "process A"
    }

exampleEqlEventB :: EqlEvent
exampleEqlEventB =
  EqlEvent
    { eqlEventTimestamp = "2020-12-06T21:00:01.000Z",
      eqlEventEvent = EventCategory (object ["category" .= ("process" :: Text)]),
      eqlEventMessage = "process B"
    }

deleteEqlExampleIndex :: BH IO (BHResponse StatusDependant Acknowledged, Acknowledged)
deleteEqlExampleIndex =
  performBHRequest $ keepBHResponse $ deleteIndex eqlTestIndex

createEqlExampleIndex :: BH IO (BHResponse StatusDependant Acknowledged, Acknowledged)
createEqlExampleIndex = do
  result <-
    tryPerformBHRequest
      ( keepBHResponse $
          createIndex
            (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits)
            eqlTestIndex
      )
  case result of
    Left e
      | "already exists" `T.isSuffixOf` errorMessage e ->
          return (error "createEqlExampleIndex: already exists", Acknowledged False)
      | otherwise -> throwEsError e
    Right ack -> return ack

-- | Reset (delete + recreate + map + seed) the EQL test index.
insertEqlData :: BH IO ()
insertEqlData = do
  _ <- tryEsError deleteEqlExampleIndex
  _ <- createEqlExampleIndex
  _ <- performBHRequest $ putMapping @Value eqlTestIndex eqlEventMapping
  _ <- performBHRequest $ indexDocument eqlTestIndex defaultIndexDocumentSettings exampleEqlEventA (DocId "a")
  _ <- performBHRequest $ indexDocument eqlTestIndex defaultIndexDocumentSettings exampleEqlEventB (DocId "b")
  _ <- performBHRequest $ refreshIndex eqlTestIndex
  pure ()

-- | Dispatch to the right eqlSearch client based on the detected backend.
-- The wire format is identical across ES 7.10+, 8.x and 9.x; the dispatch
-- exists only because each version has its own 'WithBackend' constraint.
eqlSearchForBackend :: Text -> BH IO (Either EsError (ES7Types.EQLResult EqlEvent))
eqlSearchForBackend queryText = do
  backend <- liftIO detectBackendType
  let req = minimalRequest {ES7Types.eqlQuery = queryText}
  case backend of
    Just ElasticSearch7 -> ClientES7.eqlSearch eqlTestIndex req
    Just ElasticSearch8 -> ClientES8.eqlSearch eqlTestIndex req
    Just ElasticSearch9 -> ClientES9.eqlSearch eqlTestIndex req
    _ -> ClientES8.eqlSearch eqlTestIndex req
