{-# LANGUAGE OverloadedStrings #-}

module Test.EsQueryLanguageSpec (spec) where

import Data.Aeson
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Maybe (isJust, isNothing)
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

spec :: Spec
spec = describe "ES|QL Query API (POST /_query)" $ do
  describe "ESQLRequest JSON" $ do
    it "serializes the required query field" $ do
      let req = ES8Types.ESQLRequest "FROM logs | LIMIT 10" Nothing Nothing Nothing Nothing Nothing
      let json = encode req
      json `shouldSatisfy` hasKey "query"

    it "omits all optional Nothing fields" $ do
      let req = ES8Types.ESQLRequest "FROM logs | LIMIT 10" Nothing Nothing Nothing Nothing Nothing
      let json = encode req
      json `shouldNotSatisfy` hasKey "locale"
      json `shouldNotSatisfy` hasKey "time_zone"
      json `shouldNotSatisfy` hasKey "field_multi_value_leniency"
      json `shouldNotSatisfy` hasKey "filter"
      json `shouldNotSatisfy` hasKey "params"

    it "includes optional fields when set" $ do
      let req =
            ES8Types.ESQLRequest
              { esqlQuery = "FROM logs | LIMIT 10",
                esqlLocale = Just "en-US",
                esqlTimeZone = Just "UTC",
                esqlFieldMultiValueLeniency = Just True,
                esqlFilter = Just (Filter (TermQuery (Term "user" "alice") Nothing)),
                esqlParams = Just [toJSON ("foo" :: Text), toJSON (42 :: Int)]
              }
      let json = encode req
      json `shouldSatisfy` hasKey "locale"
      json `shouldSatisfy` hasKey "time_zone"
      json `shouldSatisfy` hasKey "field_multi_value_leniency"
      json `shouldSatisfy` hasKey "filter"
      json `shouldSatisfy` hasKey "params"

    it "round-trips a minimal request through ToJSON/FromJSON" $ do
      let req = ES8Types.ESQLRequest "FROM logs | LIMIT 10" Nothing Nothing Nothing Nothing Nothing
      decode (encode req) `shouldBe` Just req

    it "round-trips a fully-populated request through ToJSON/FromJSON" $ do
      let req =
            ES8Types.ESQLRequest
              { esqlQuery = "FROM logs | LIMIT 10",
                esqlLocale = Just "en-US",
                esqlTimeZone = Just "UTC",
                esqlFieldMultiValueLeniency = Just True,
                esqlFilter = Just (Filter (TermQuery (Term "user" "alice") Nothing)),
                esqlParams = Just [toJSON ("foo" :: Text), toJSON (42 :: Int)]
              }
      decode (encode req) `shouldBe` Just req

  describe "ESQLResult JSON" $ do
    it "decodes a complete response with columns and values" $ do
      let raw =
            LBS.pack
              "{\"is_running\":false,\"columns\":[{\"name\":\"user\",\"type\":\"keyword\"},{\"name\":\"age\",\"type\":\"long\"}],\"values\":[[\"alice\",30],[\"bob\",40]],\"took\":5,\"total_rows\":2}"
      let expected =
            ES8Types.ESQLResult
              { esqlIsRunning = Just False,
                esqlColumns =
                  Just
                    [ ES8Types.ESQLColumn "user" "keyword",
                      ES8Types.ESQLColumn "age" "long"
                    ],
                esqlValues = Just [[String "alice", Number 30], [String "bob", Number 40]],
                esqlTook = Just 5,
                esqlTotalRows = Just 2
              }
      decode raw `shouldBe` Just expected

    it "decodes a still-running response (no columns/values)" $ do
      let raw = LBS.pack "{\"is_running\":true,\"took\":1}"
      let Just result = decode raw
      ES8Types.esqlIsRunning result `shouldBe` Just True
      ES8Types.esqlColumns result `shouldSatisfy` isNothing
      ES8Types.esqlValues result `shouldSatisfy` isNothing
      ES8Types.esqlTook result `shouldBe` Just 1

    it "decodes a synchronous response (no is_running/total_rows keys)" $ do
      let raw =
            LBS.pack
              "{\"took\":305,\"columns\":[{\"name\":\"user\",\"type\":\"text\"}],\"values\":[[\"bitemyapp\"]]}"
      let Just result = decode raw
      ES8Types.esqlIsRunning result `shouldSatisfy` isNothing
      ES8Types.esqlTotalRows result `shouldSatisfy` isNothing
      ES8Types.esqlColumns result `shouldSatisfy` isJust
      ES8Types.esqlTook result `shouldBe` Just 305

    it "round-trips ESQLColumn through ToJSON/FromJSON" $ do
      let col = ES8Types.ESQLColumn "user" "keyword"
      decode (encode col) `shouldBe` Just col

  describe "endpoint shape" $ do
    it "POSTs to /_query with no query string" $ do
      let req = RequestsES8.esql (ES8Types.ESQLRequest "FROM x" Nothing Nothing Nothing Nothing Nothing)
      getRawEndpoint (bhRequestEndpoint req) `shouldBe` ["_query"]
      getRawEndpointQueries (bhRequestEndpoint req) `shouldBe` []

    it "embeds the query field in the body" $ do
      let req = RequestsES8.esql (ES8Types.ESQLRequest "FROM x | LIMIT 1" Nothing Nothing Nothing Nothing Nothing)
      let body = bhRequestBody req
      body `shouldSatisfy` isJust
      let Just bodyBytes = body
      hasKey "query" bodyBytes `shouldBe` True

  describe "live integration (requires ES8+ backend)" $
    backendSpecific [ElasticSearch8, ElasticSearch9] $ do
      it "returns rows from an indexed document" $
        withTestEnv $ do
          _ <- insertData
          let req = ES8Types.ESQLRequest ("FROM \"" <> unIndexName testIndex <> "\" | LIMIT 5") Nothing Nothing Nothing Nothing Nothing
          result <- do
            backend <- liftIO detectBackendType
            if backend == Just ElasticSearch9
              then ClientES9.esql req
              else ClientES8.esql req
          case result of
            Left e -> liftIO $ expectationFailure $ "esql failed: " <> show e
            Right esqlResult -> liftIO $ do
              ES8Types.esqlIsRunning esqlResult `shouldSatisfy` (\x -> x == Just False || isNothing x)
              ES8Types.esqlColumns esqlResult `shouldSatisfy` isJust
              ES8Types.esqlValues esqlResult `shouldSatisfy` isJust
              let Just values = ES8Types.esqlValues esqlResult
              values `shouldNotBe` []
              -- Canned tweet is `user = "bitemyapp"`; assert it appears in the rows
              let flattened = concat values
              flattened `shouldContain` [String "bitemyapp"]
