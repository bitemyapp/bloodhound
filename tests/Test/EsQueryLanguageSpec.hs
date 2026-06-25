{-# LANGUAGE OverloadedStrings #-}

module Test.EsQueryLanguageSpec (spec) where

import Data.Aeson
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T
import Database.Bloodhound.Client.Cluster (BackendType (..))
import qualified Database.Bloodhound.ElasticSearch8.Client as ClientES8
import qualified Database.Bloodhound.ElasticSearch8.Requests as RequestsES8
import qualified Database.Bloodhound.ElasticSearch8.Types as ES8Types
import qualified Database.Bloodhound.ElasticSearch9.Client as ClientES9
import TestsUtils.Common
import TestsUtils.Import

hasKey :: Key -> LBS.ByteString -> Bool
hasKey k bs = case decode bs of
  Just (Object obj) -> k `KM.member` obj
  _ -> False

-- | A minimal 'ESQLRequest' with every optional field set to 'Nothing'.
-- Produces a body containing only the @query@ key.
minimalReq :: Text -> ES8Types.ESQLRequest
minimalReq q =
  ES8Types.ESQLRequest
    { esqlQuery = q,
      esqlLocale = Nothing,
      esqlTimeZone = Nothing,
      esqlFilter = Nothing,
      esqlParams = Nothing,
      esqlColumnar = Nothing,
      esqlProfile = Nothing,
      esqlTables = Nothing,
      esqlIncludeCcsMetadata = Nothing,
      esqlIncludeExecutionMetadata = Nothing
    }

spec :: Spec
spec = describe "ES|QL Query API (POST /_query)" $ do
  describe "ESQLRequest JSON" $ do
    it "serializes the required query field" $ do
      let json = encode (minimalReq "FROM logs | LIMIT 10")
      json `shouldSatisfy` hasKey "query"

    it "omits all optional Nothing fields" $ do
      let json = encode (minimalReq "FROM logs | LIMIT 10")
      json `shouldNotSatisfy` hasKey "locale"
      json `shouldNotSatisfy` hasKey "time_zone"
      json `shouldNotSatisfy` hasKey "filter"
      json `shouldNotSatisfy` hasKey "params"
      json `shouldNotSatisfy` hasKey "columnar"
      json `shouldNotSatisfy` hasKey "profile"
      json `shouldNotSatisfy` hasKey "tables"
      json `shouldNotSatisfy` hasKey "include_ccs_metadata"
      json `shouldNotSatisfy` hasKey "include_execution_metadata"

    it "never emits the removed field_multi_value_leniency key" $ do
      let json = encode (minimalReq "FROM logs | LIMIT 10")
      json `shouldNotSatisfy` hasKey "field_multi_value_leniency"

    it "includes the original optional fields when set" $ do
      let req =
            ES8Types.ESQLRequest
              { esqlQuery = "FROM logs | LIMIT 10",
                esqlLocale = Just "en-US",
                esqlTimeZone = Just "UTC",
                esqlFilter = Just (Filter (TermQuery (Term "user" "alice") Nothing)),
                esqlParams = Just [toJSON ("foo" :: Text), toJSON (42 :: Int)],
                esqlColumnar = Nothing,
                esqlProfile = Nothing,
                esqlTables = Nothing,
                esqlIncludeCcsMetadata = Nothing,
                esqlIncludeExecutionMetadata = Nothing
              }
      let json = encode req
      json `shouldSatisfy` hasKey "locale"
      json `shouldSatisfy` hasKey "time_zone"
      json `shouldSatisfy` hasKey "filter"
      json `shouldSatisfy` hasKey "params"

    it "includes the new body fields when set" $ do
      let req =
            ES8Types.ESQLRequest
              { esqlQuery = "FROM logs | LIMIT 10",
                esqlLocale = Nothing,
                esqlTimeZone = Nothing,
                esqlFilter = Nothing,
                esqlParams = Nothing,
                esqlColumnar = Just True,
                esqlProfile = Just True,
                esqlTables = Just (object ["colors" .= [object ["id" .= (1 :: Int), "name" .= ("red" :: Text)]]]),
                esqlIncludeCcsMetadata = Just True,
                esqlIncludeExecutionMetadata = Just True
              }
      let json = encode req
      json `shouldSatisfy` hasKey "columnar"
      json `shouldSatisfy` hasKey "profile"
      json `shouldSatisfy` hasKey "tables"
      json `shouldSatisfy` hasKey "include_ccs_metadata"
      json `shouldSatisfy` hasKey "include_execution_metadata"

    it "round-trips a minimal request through ToJSON/FromJSON" $ do
      let req = minimalReq "FROM logs | LIMIT 10"
      decode (encode req) `shouldBe` Just req

    it "round-trips a fully-populated request through ToJSON/FromJSON" $ do
      let req =
            ES8Types.ESQLRequest
              { esqlQuery = "FROM logs | LIMIT 10",
                esqlLocale = Just "en-US",
                esqlTimeZone = Just "UTC",
                esqlFilter = Just (Filter (TermQuery (Term "user" "alice") Nothing)),
                esqlParams = Just [toJSON ("foo" :: Text), toJSON (42 :: Int)],
                esqlColumnar = Just True,
                esqlProfile = Just False,
                esqlTables = Just (object ["colors" .= [object ["id" .= (1 :: Int)]]]),
                esqlIncludeCcsMetadata = Just True,
                esqlIncludeExecutionMetadata = Just False
              }
      decode (encode req) `shouldBe` Just req

  describe "ESQLResult JSON" $ do
    it "decodes a complete synchronous response with all spec fields" $ do
      let raw =
            LBS.pack
              "{\"is_partial\":false,\"all_columns\":true,\"columns\":[{\"name\":\"user\",\"type\":\"keyword\"},{\"name\":\"age\",\"type\":\"long\"}],\"values\":[[\"alice\",30],[\"bob\",40]],\"took\":5}"
      let expected =
            ES8Types.ESQLResult
              { esqlIsPartial = False,
                esqlAllColumns = Just True,
                esqlColumns =
                  [ ES8Types.ESQLColumn "user" "keyword",
                    ES8Types.ESQLColumn "age" "long"
                  ],
                esqlValues = [[String "alice", Number 30], [String "bob", Number 40]],
                esqlClusters = Nothing,
                esqlProfileValue = Nothing,
                esqlTook = Just 5
              }
      decode raw `shouldBe` Just expected

    it "decodes a response carrying _clusters and profile" $ do
      let raw =
            LBS.pack
              "{\"is_partial\":false,\"columns\":[{\"name\":\"user\",\"type\":\"keyword\"}],\"values\":[[\"alice\"]],\"_clusters\":{\"total\":1,\"successful\":1,\"skipped\":0},\"profile\":{\"parsed\":{}},\"took\":7}"
      let Just result = decode raw
      ES8Types.esqlIsPartial result `shouldBe` False
      ES8Types.esqlClusters result `shouldSatisfy` isJust
      ES8Types.esqlProfileValue result `shouldSatisfy` isJust
      ES8Types.esqlTook result `shouldBe` Just 7

    it "rejects a response missing the required is_partial key" $ do
      let raw =
            LBS.pack
              "{\"columns\":[{\"name\":\"user\",\"type\":\"text\"}],\"values\":[[\"bitemyapp\"]]}"
      decode raw `shouldSatisfy` (isNothing :: Maybe ES8Types.ESQLResult -> Bool)

    it "rejects a response missing the required columns key" $ do
      let raw =
            LBS.pack "{\"is_partial\":false,\"values\":[]}"
      decode raw `shouldSatisfy` (isNothing :: Maybe ES8Types.ESQLResult -> Bool)

    it "rejects a response missing the required values key" $ do
      let raw =
            LBS.pack
              "{\"is_partial\":false,\"columns\":[{\"name\":\"user\",\"type\":\"text\"}]}"
      decode raw `shouldSatisfy` (isNothing :: Maybe ES8Types.ESQLResult -> Bool)

    it "round-trips ESQLColumn through ToJSON/FromJSON" $ do
      let col = ES8Types.ESQLColumn "user" "keyword"
      decode (encode col) `shouldBe` Just col

    it "never emits the removed total_rows or is_running keys" $ do
      let r =
            ES8Types.ESQLResult
              { esqlIsPartial = False,
                esqlAllColumns = Nothing,
                esqlColumns = [ES8Types.ESQLColumn "user" "keyword"],
                esqlValues = [[String "alice"]],
                esqlClusters = Nothing,
                esqlProfileValue = Nothing,
                esqlTook = Just 5
              }
          json = encode r
      json `shouldNotSatisfy` hasKey "total_rows"
      json `shouldNotSatisfy` hasKey "is_running"

    it "round-trips a fully-populated ESQLResult through ToJSON/FromJSON" $ do
      let r =
            ES8Types.ESQLResult
              { esqlIsPartial = False,
                esqlAllColumns = Just True,
                esqlColumns = [ES8Types.ESQLColumn "user" "keyword"],
                esqlValues = [[String "alice", Number 30]],
                esqlClusters = Just (object ["total" .= (1 :: Int)]),
                esqlProfileValue = Just (object ["parsed" .= object []]),
                esqlTook = Just 5
              }
      decode (encode r) `shouldBe` Just r

  describe "endpoint shape" $ do
    it "esql POSTs to /_query with no query string" $ do
      let req = RequestsES8.esql (minimalReq "FROM x")
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "esql embeds the query field in the body" $ do
      let req = RequestsES8.esql (minimalReq "FROM x | LIMIT 1")
      let body = bhRequestBody req
      body `shouldSatisfy` isJust
      let Just bodyBytes = body
      hasKey "query" bodyBytes `shouldBe` True

    it "esqlWith with default options is byte-identical to esql (no query string)" $ do
      let r1 = RequestsES8.esql (minimalReq "FROM x")
      let r2 = RequestsES8.esqlWith (minimalReq "FROM x") ES8Types.defaultESQLQueryOptions
      getRawEndpoint (bhRequestEndpoint r1) `shouldBe` getRawEndpoint (bhRequestEndpoint r2)
      getRawEndpointQueries (bhRequestEndpoint r1)
        `shouldBe` getRawEndpointQueries (bhRequestEndpoint r2)
      bhRequestBody r1 `shouldBe` bhRequestBody r2

    it "esqlWith emits delimiter as a query parameter" $ do
      let opts =
            ES8Types.defaultESQLQueryOptions
              { ES8Types.esqloDelimiter = Just "|"
              }
      let req = RequestsES8.esqlWith (minimalReq "FROM x") opts
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` [("delimiter", Just "|")]

    it "esqlWith renders booleans as true/false strings" $ do
      let opts =
            ES8Types.defaultESQLQueryOptions
              { ES8Types.esqloDropNullColumns = Just True,
                ES8Types.esqloAllowPartialResults = Just False
              }
      let req = RequestsES8.esqlWith (minimalReq "FROM x") opts
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldContain` [("drop_null_columns", Just "true")]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldContain` [("allow_partial_results", Just "false")]

  describe "live integration (requires ES8+ backend)" $
    backendSpecific [ElasticSearch8, ElasticSearch9] $ do
      it "returns rows from an indexed document" $
        withTestEnv $ do
          _ <- insertData
          let req = minimalReq ("FROM \"" <> unIndexName testIndex <> "\" | LIMIT 5")
          result <- do
            backend <- liftIO detectBackendType
            if backend == Just ElasticSearch9
              then ClientES9.esql req
              else ClientES8.esql req
          case result of
            Left e -> liftIO $ expectationFailure $ "esql failed: " <> show e
            Right esqlResult -> liftIO $ do
              ES8Types.esqlIsPartial esqlResult `shouldBe` False
              ES8Types.esqlColumns esqlResult `shouldNotBe` []
              let values = ES8Types.esqlValues esqlResult
              values `shouldNotBe` []
              -- Canned tweet is `user = "bitemyapp"`; assert it appears in the rows
              let flattened = concat values
              flattened `shouldContain` [String "bitemyapp"]

  describe "Async ES|QL API (POST/GET/DELETE /_query/async)" $ do
    describe "AsyncESQLId JSON" $ do
      it "round-trips as a bare JSON string" $ do
        let i = ES8Types.AsyncESQLId "FmRleEct"
        decode (encode i) `shouldBe` Just i
        encode i `shouldBe` "\"FmRleEct\""

    describe "AsyncESQLRequest JSON" $ do
      it "merges async-only fields onto the base ESQLRequest body" $ do
        let areq =
              (ES8Types.mkAsyncESQLRequest (minimalReq "FROM logs | LIMIT 10"))
                { ES8Types.asyncESQLRequestWaitForCompletionTimeout = Just "5s",
                  ES8Types.asyncESQLRequestKeepAlive = Just "10d",
                  ES8Types.asyncESQLRequestKeepOnCompletion = Just True
                }
            json = encode areq
        json `shouldSatisfy` hasKey "query"
        json `shouldSatisfy` hasKey "wait_for_completion_timeout"
        json `shouldSatisfy` hasKey "keep_alive"
        json `shouldSatisfy` hasKey "keep_on_completion"

      it "omits async fields when they are Nothing" $ do
        let areq = ES8Types.mkAsyncESQLRequest (minimalReq "FROM logs | LIMIT 10")
            json = encode areq
        json `shouldNotSatisfy` hasKey "wait_for_completion_timeout"
        json `shouldNotSatisfy` hasKey "keep_alive"
        json `shouldNotSatisfy` hasKey "keep_on_completion"

      it "forwards base body fields (columnar/profile/ccs) onto the async body" $ do
        let base =
              ES8Types.ESQLRequest
                { esqlQuery = "FROM logs | LIMIT 10",
                  esqlLocale = Nothing,
                  esqlTimeZone = Nothing,
                  esqlFilter = Nothing,
                  esqlParams = Nothing,
                  esqlColumnar = Just True,
                  esqlProfile = Just True,
                  esqlTables = Nothing,
                  esqlIncludeCcsMetadata = Just True,
                  esqlIncludeExecutionMetadata = Nothing
                }
            areq = ES8Types.mkAsyncESQLRequest base
            json = encode areq
        json `shouldSatisfy` hasKey "columnar"
        json `shouldSatisfy` hasKey "profile"
        json `shouldSatisfy` hasKey "include_ccs_metadata"

      it "round-trips a fully-populated AsyncESQLRequest" $ do
        let base =
              ES8Types.ESQLRequest
                { esqlQuery = "FROM logs | LIMIT 10",
                  esqlLocale = Just "en-US",
                  esqlTimeZone = Just "UTC",
                  esqlFilter = Just (Filter (TermQuery (Term "user" "alice") Nothing)),
                  esqlParams = Just [toJSON ("foo" :: Text), toJSON (42 :: Int)],
                  esqlColumnar = Just True,
                  esqlProfile = Just True,
                  esqlTables = Nothing,
                  esqlIncludeCcsMetadata = Just True,
                  esqlIncludeExecutionMetadata = Nothing
                }
            areq =
              (ES8Types.mkAsyncESQLRequest base)
                { ES8Types.asyncESQLRequestWaitForCompletionTimeout = Just "5s",
                  ES8Types.asyncESQLRequestKeepAlive = Just "10d",
                  ES8Types.asyncESQLRequestKeepOnCompletion = Just True
                }
        decode (encode areq) `shouldBe` Just areq

    describe "AsyncESQLResult JSON" $ do
      it "decodes a deferred submission (id present, query still running)" $ do
        let raw =
              LBS.pack
                "{\"id\":\"FmRleEct\",\"is_running\":true,\"documents_found\":0,\"values_loaded\":0,\"start_time_in_millis\":1700000000000,\"expiration_time_in_millis\":1700000060000,\"columns\":[],\"values\":[]}"
            Just result = decode raw
        ES8Types.asyncESQLResultId result
          `shouldBe` Just (ES8Types.AsyncESQLId "FmRleEct")
        ES8Types.asyncESQLResultIsRunning result `shouldBe` True
        ES8Types.asyncESQLResultStartTimeInMillis result `shouldBe` Just 1700000000000
        ES8Types.asyncESQLResultExpirationTimeInMillis result `shouldBe` Just 1700000060000
        ES8Types.asyncESQLResultDocumentsFound result `shouldBe` Just 0
        ES8Types.asyncESQLResultValuesLoaded result `shouldBe` Just 0
        ES8Types.asyncESQLResultCompletionTimeInMillis result `shouldSatisfy` isNothing

      it "decodes a completed result with columns, values, completion_time and counters" $ do
        let raw =
              LBS.pack
                "{\"id\":\"FmRleEct\",\"is_running\":false,\"is_partial\":false,\"completion_time_in_millis\":1700000010000,\"took\":42,\"documents_found\":2,\"values_loaded\":4,\"start_time_in_millis\":1700000000000,\"expiration_time_in_millis\":1700000060000,\"columns\":[{\"name\":\"user\",\"type\":\"keyword\"}],\"values\":[[\"alice\"]]}"
            Just result = decode raw
        ES8Types.asyncESQLResultIsRunning result `shouldBe` False
        ES8Types.asyncESQLResultIsPartial result `shouldBe` False
        ES8Types.asyncESQLResultCompletionTimeInMillis result `shouldBe` Just 1700000010000
        ES8Types.asyncESQLResultTook result `shouldBe` Just 42
        ES8Types.asyncESQLResultDocumentsFound result `shouldBe` Just 2
        ES8Types.asyncESQLResultValuesLoaded result `shouldBe` Just 4
        ES8Types.asyncESQLResultColumns result
          `shouldBe` Just [ES8Types.ESQLColumn "user" "keyword"]
        ES8Types.asyncESQLResultValues result `shouldBe` Just [[String "alice"]]

      it "decodes a wait_for_completion_timeout synchronous-completion response (no id)" $ do
        let raw =
              LBS.pack
                "{\"is_running\":false,\"is_partial\":false,\"completion_time_in_millis\":1700000010000,\"took\":7,\"documents_found\":1,\"values_loaded\":1,\"start_time_in_millis\":1700000000000,\"expiration_time_in_millis\":1700000060000,\"columns\":[{\"name\":\"user\",\"type\":\"keyword\"}],\"values\":[[\"bob\"]]}"
            Just result = decode raw
        ES8Types.asyncESQLResultId result `shouldSatisfy` isNothing
        ES8Types.asyncESQLResultIsRunning result `shouldBe` False
        ES8Types.asyncESQLResultValues result `shouldBe` Just [[String "bob"]]

      it "decodes a profile section when one is attached" $ do
        let raw =
              LBS.pack
                "{\"is_running\":false,\"is_partial\":false,\"took\":1,\"columns\":[],\"values\":[],\"profile\":{\"query\":{\"took_millis\":1}}}"
            Just result = decode raw
        ES8Types.asyncESQLResultProfile result
          `shouldSatisfy` (isJust :: Maybe Value -> Bool)

      it "defaults is_running to False and is_partial to True when keys are absent" $ do
        let raw = LBS.pack "{\"id\":\"Fm_==_RxD_123\"}"
            Just result = decode raw
        ES8Types.asyncESQLResultIsRunning result `shouldBe` False
        ES8Types.asyncESQLResultIsPartial result `shouldBe` True

      it "rejects malformed input (non-object)" $
        decode (LBS.pack "[1,2,3]") `shouldSatisfy` (isNothing :: Maybe ES8Types.AsyncESQLResult -> Bool)

    describe "endpoint shape" $ do
      it "esqlAsync POSTs to /_query/async with no query string (params go in the body)" $ do
        let req =
              RequestsES8.esqlAsync $
                ES8Types.mkAsyncESQLRequest $
                  minimalReq "FROM x"
        getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query", "async"]
        getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

      it "esqlAsync embeds wait_for_completion_timeout in the body when set" $ do
        let areq =
              ( ES8Types.mkAsyncESQLRequest $
                  minimalReq "FROM x"
              )
                { ES8Types.asyncESQLRequestWaitForCompletionTimeout = Just "5s"
                }
            req = RequestsES8.esqlAsync areq
        getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query", "async"]
        getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []
        let Just bodyBytes = bhRequestBody req
        hasKey "wait_for_completion_timeout" bodyBytes `shouldBe` True

      it "esqlAsync embeds the query field in the body" $ do
        let req =
              RequestsES8.esqlAsync $
                ES8Types.mkAsyncESQLRequest $
                  minimalReq "FROM x | LIMIT 1"
        let Just bodyBytes = bhRequestBody req
        hasKey "query" bodyBytes `shouldBe` True

      it "esqlAsyncWith with default options is byte-identical to esqlAsync (no query string)" $ do
        let base = ES8Types.mkAsyncESQLRequest (minimalReq "FROM x")
            r1 = RequestsES8.esqlAsync base
            r2 = RequestsES8.esqlAsyncWith base ES8Types.defaultESQLQueryOptions
        getRawEndpoint (bhRequestEndpoint r1) `shouldBe` getRawEndpoint (bhRequestEndpoint r2)
        getRawEndpointQueries (bhRequestEndpoint r1)
          `shouldBe` getRawEndpointQueries (bhRequestEndpoint r2)
        bhRequestBody r1 `shouldBe` bhRequestBody r2

      it "esqlAsyncWith emits delimiter/drop_null_columns/allow_partial_results as query params" $ do
        let opts =
              ES8Types.defaultESQLQueryOptions
                { ES8Types.esqloDelimiter = Just "|",
                  ES8Types.esqloDropNullColumns = Just True,
                  ES8Types.esqloAllowPartialResults = Just False
                }
            req =
              RequestsES8.esqlAsyncWith
                (ES8Types.mkAsyncESQLRequest (minimalReq "FROM x"))
                opts
        getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query", "async"]
        getRawEndpointQueries (bhRequestEndpoint req)
          `shouldContain` [("delimiter", Just "|")]
        getRawEndpointQueries (bhRequestEndpoint req)
          `shouldContain` [("drop_null_columns", Just "true")]
        getRawEndpointQueries (bhRequestEndpoint req)
          `shouldContain` [("allow_partial_results", Just "false")]

      it "getAsyncESQL GETs /_query/async/{id} with no query when timeout is Nothing" $ do
        let req = RequestsES8.getAsyncESQL (ES8Types.AsyncESQLId "Fm_==_RxD_123") Nothing
        getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query", "async", "Fm_==_RxD_123"]
        getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

      it "getAsyncESQL forwards wait_for_completion_timeout as a query string" $ do
        let req = RequestsES8.getAsyncESQL (ES8Types.AsyncESQLId "abc") (Just "5s")
        getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query", "async", "abc"]
        getRawEndpointQueries (bhRequestEndpoint req)
          `shouldBe` [("wait_for_completion_timeout", Just "5s")]

      it "getAsyncESQLWith with default options matches getAsyncESQL with no timeout" $ do
        let r1 = RequestsES8.getAsyncESQL (ES8Types.AsyncESQLId "abc") Nothing
            r2 = RequestsES8.getAsyncESQLWith (ES8Types.AsyncESQLId "abc") ES8Types.defaultGetAsyncESQLOptions
        getRawEndpoint (bhRequestEndpoint r1) `shouldBe` getRawEndpoint (bhRequestEndpoint r2)
        getRawEndpointQueries (bhRequestEndpoint r1)
          `shouldBe` getRawEndpointQueries (bhRequestEndpoint r2)

      it "getAsyncESQLWith forwards wait_for_completion_timeout from the options record" $ do
        let opts = ES8Types.defaultGetAsyncESQLOptions {ES8Types.gaesqloWaitForCompletionTimeout = Just "5s"}
            req = RequestsES8.getAsyncESQLWith (ES8Types.AsyncESQLId "abc") opts
        getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query", "async", "abc"]
        getRawEndpointQueries (bhRequestEndpoint req)
          `shouldBe` [("wait_for_completion_timeout", Just "5s")]

      it "getAsyncESQLWith emits keep_alive and drop_null_columns as query params" $ do
        let opts =
              ES8Types.defaultGetAsyncESQLOptions
                { ES8Types.gaesqloKeepAlive = Just "10d",
                  ES8Types.gaesqloDropNullColumns = Just True
                }
            req = RequestsES8.getAsyncESQLWith (ES8Types.AsyncESQLId "abc") opts
        getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query", "async", "abc"]
        getRawEndpointQueries (bhRequestEndpoint req)
          `shouldContain` [("keep_alive", Just "10d")]
        getRawEndpointQueries (bhRequestEndpoint req)
          `shouldContain` [("drop_null_columns", Just "true")]

      it "deleteAsyncESQL DELETEs /_query/async/{id} with no query" $ do
        let req = RequestsES8.deleteAsyncESQL (ES8Types.AsyncESQLId "FmRleEct")
        getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query", "async", "FmRleEct"]
        getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

      it "stopAsyncESQL POSTs /_query/async/{id}/stop with no query" $ do
        let req = RequestsES8.stopAsyncESQL (ES8Types.AsyncESQLId "FmRleEct")
        getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query", "async", "FmRleEct", "stop"]
        getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    describe "live integration (requires ES8+ backend)" $
      backendSpecific [ElasticSearch8, ElasticSearch9] $ do
        it "submit→poll→delete round-trip returns rows from an indexed document" $
          withTestEnv $ do
            _ <- insertData
            backend <- liftIO detectBackendType
            let base = minimalReq ("FROM \"" <> unIndexName testIndex <> "\" | LIMIT 5")
                -- wait_for_completion_timeout=5s + keep_on_completion=true so
                -- the POST returns a completed result *and* stores it under
                -- an id we can poll and delete.
                areq =
                  (ES8Types.mkAsyncESQLRequest base)
                    { ES8Types.asyncESQLRequestWaitForCompletionTimeout = Just "5s",
                      ES8Types.asyncESQLRequestKeepOnCompletion = Just True
                    }
            submitted <-
              if backend == Just ElasticSearch9
                then ClientES9.esqlAsync areq
                else ClientES8.esqlAsync areq
            case submitted of
              Left e ->
                liftIO $ expectationFailure $ "esqlAsync failed: " <> show e
              Right sub -> do
                liftIO $ ES8Types.asyncESQLResultIsRunning sub `shouldBe` False
                case ES8Types.asyncESQLResultId sub of
                  Nothing ->
                    -- Server completed synchronously but did not retain the
                    -- result (no keep_on_completion in this branch). Nothing
                    -- to poll or delete; assert the rows were returned.
                    liftIO $
                      ES8Types.asyncESQLResultValues sub
                        `shouldSatisfy` (isJust :: Maybe [[Value]] -> Bool)
                  Just asyncId -> do
                    polled <-
                      if backend == Just ElasticSearch9
                        then ClientES9.getAsyncESQL asyncId (Just "5s")
                        else ClientES8.getAsyncESQL asyncId (Just "5s")
                    liftIO $
                      case polled of
                        Left e ->
                          expectationFailure $ "getAsyncESQL failed: " <> show e
                        Right polledRes -> do
                          ES8Types.asyncESQLResultIsRunning polledRes `shouldBe` False
                          ES8Types.asyncESQLResultColumns polledRes `shouldSatisfy` isJust
                    del <-
                      if backend == Just ElasticSearch9
                        then ClientES9.deleteAsyncESQL asyncId
                        else ClientES8.deleteAsyncESQL asyncId
                    liftIO $ del `shouldBe` Acknowledged True

        it "surfaces an EsError for a non-existent async ES|QL id" $
          withTestEnv $ do
            -- Submit a real async query, retaining its result under an id
            -- (keep_on_completion=true). DELETE it once so the id is
            -- validly-formatted but purged, then DELETE the same id again:
            -- a genuinely non-existent (already-purged) id yields a 404,
            -- whereas a malformed id would yield a 400. This exercises the
            -- real 'non-existent' path the 'StatusDependant' handler decodes.
            backend <- liftIO detectBackendType
            let base = minimalReq "ROW x = 1"
                areq =
                  (ES8Types.mkAsyncESQLRequest base)
                    { ES8Types.asyncESQLRequestWaitForCompletionTimeout = Just "5s",
                      ES8Types.asyncESQLRequestKeepOnCompletion = Just True
                    }
            submitted <-
              if backend == Just ElasticSearch9
                then ClientES9.esqlAsync areq
                else ClientES8.esqlAsync areq
            case submitted of
              Left e
                | endpointMissing e ->
                    liftIO $ pendingWith "async ES|QL requires Elasticsearch 8+"
                | otherwise ->
                    liftIO $ expectationFailure $ "esqlAsync failed: " <> show e
              Right sub -> case ES8Types.asyncESQLResultId sub of
                Nothing ->
                  liftIO $
                    pendingWith
                      "async submission did not retain an id (keep_on_completion=true)"
                Just asyncId -> do
                  firstDel <-
                    if backend == Just ElasticSearch9
                      then ClientES9.deleteAsyncESQL asyncId
                      else ClientES8.deleteAsyncESQL asyncId
                  liftIO $ firstDel `shouldBe` Acknowledged True
                  result <-
                    tryEsError $
                      if backend == Just ElasticSearch9
                        then ClientES9.deleteAsyncESQL asyncId
                        else ClientES8.deleteAsyncESQL asyncId
                  liftIO $
                    case result of
                      Left err -> errorStatus err `shouldBe` Just 404
                      Right r ->
                        expectationFailure $
                          "expected EsError for purged async ES|QL id, got: " <> show r

    describe "stop running async query (requires ES8.11+)" $
      backendSpecific [ElasticSearch8, ElasticSearch9] $ do
        it "submit→stop returns the final result with is_running=false" $
          withTestEnv $ do
            -- Submit a long-running async query (wait_for_completion_timeout=0ms
            -- forces the server to defer; keep_alive=5m retains the result under
            -- an id we can stop and then clean up).
            let base = minimalReq "ROW x = 1"
                areq =
                  (ES8Types.mkAsyncESQLRequest base)
                    { ES8Types.asyncESQLRequestWaitForCompletionTimeout = Just "0ms",
                      ES8Types.asyncESQLRequestKeepAlive = Just "5m"
                    }
            backend <- liftIO detectBackendType
            submitted <-
              if backend == Just ElasticSearch9
                then ClientES9.esqlAsync areq
                else ClientES8.esqlAsync areq
            case submitted of
              Left e
                | endpointMissing e ->
                    liftIO $ pendingWith "stopAsyncESQL requires Elasticsearch 8.11+"
                | otherwise ->
                    liftIO $ expectationFailure $ "esqlAsync failed: " <> show e
              Right sub -> case ES8Types.asyncESQLResultId sub of
                Nothing ->
                  liftIO $
                    pendingWith
                      "Async submission did not return an id to stop (server completed synchronously)"
                Just asyncId -> do
                  stopResp <-
                    if backend == Just ElasticSearch9
                      then ClientES9.stopAsyncESQL asyncId
                      else ClientES8.stopAsyncESQL asyncId
                  case stopResp of
                    Left e
                      | endpointMissing e ->
                          liftIO $ pendingWith "stopAsyncESQL requires Elasticsearch 8.11+"
                      | otherwise ->
                          liftIO $ expectationFailure $ "stopAsyncESQL failed: " <> show e
                    Right stopped -> liftIO $ do
                      ES8Types.asyncESQLResultIsRunning stopped `shouldBe` False
                      ES8Types.asyncESQLResultColumns stopped `shouldSatisfy` isJust
                  -- Clean up the retained async result regardless of outcome.
                  void $
                    tryEsError $
                      if backend == Just ElasticSearch9
                        then ClientES9.deleteAsyncESQL asyncId
                        else ClientES8.deleteAsyncESQL asyncId

-- | Detect the @no handler found for uri@ shape returned by Elasticsearch
-- when an endpoint isn't registered on this version. Mirrors the helper in
-- "Test.EsQueryViewsSpec".
endpointMissing :: EsError -> Bool
endpointMissing e =
  "no handler found" `T.isInfixOf` T.toLower (errorMessage e)
