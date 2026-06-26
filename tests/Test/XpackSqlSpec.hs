{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns -Wno-x-partial #-}

module Test.XpackSqlSpec (spec) where

import Data.Aeson
import Data.ByteString.Lazy.Char8 qualified as LBS
import Database.Bloodhound.Common.Requests qualified as Requests
import TestsUtils.Import
import Prelude

------------------------------------------------------------------------------
-- Sample payloads drawn from the ES 7.17 SQL docs
------------------------------------------------------------------------------

-- | Minimal @POST /_sql@ request body — just the required @query@.
sampleMinimalRequestBytes :: LBS.ByteString
sampleMinimalRequestBytes =
  "{\
  \  \"query\": \"SELECT * FROM library ORDER BY page_count DESC LIMIT 5\"\
  \}"

-- | A @POST /_sql@ request body exercising the documented optional
-- fields: @fetch_size@ (paginated), @columnar@, @time_zone@, @filter@
-- (Query DSL), @params@ (prepared-statement bind variables) and
-- @runtime_mappings@.
sampleFullRequestBytes :: LBS.ByteString
sampleFullRequestBytes =
  "{\
  \  \"query\": \"SELECT author, name, page_count FROM library WHERE page_count > ?\",\
  \  \"fetch_size\": 20,\
  \  \"columnar\": false,\
  \  \"time_zone\": \"UTC\",\
  \  \"filter\": {\"range\": {\"release_date\": {\"gte\": \"2000-01-01\"}}},\
  \  \"params\": [300],\
  \  \"runtime_mappings\": {\
  \    \"day_of_week\": {\
  \      \"type\": \"keyword\",\
  \      \"script\": \"emit(doc['release_date'].value.dayOfWeekEnum.toString())\"\
  \    }\
  \  }\
  \}"

-- | A cursor-only follow-up request — @POST /_sql@ with @cursor@ set.
-- Per the docs, the server only honours @columnar@ and @time_zone@ when
-- @cursor@ is present and ignores every other field.
sampleCursorRequestBytes :: LBS.ByteString
sampleCursorRequestBytes =
  "{\
  \  \"cursor\": \"d:eyJzY2FuX2NvbnRleHQiOnsib3VpbmciOnsib3VpbmciOiIxIn19Cw==\"\
  \}"

-- | @POST /_sql@ JSON response with @columns@ and @rows@, no cursor
-- (final page). Mirrors the canonical library example.
sampleRowResponseBytes :: LBS.ByteString
sampleRowResponseBytes =
  "{\
  \  \"columns\": [\
  \    {\"name\": \"author\", \"type\": \"text\"},\
  \    {\"name\": \"name\", \"type\": \"text\"},\
  \    {\"name\": \"page_count\", \"type\": \"long\"},\
  \    {\"name\": \"release_date\", \"type\": \"datetime\"}\
  \  ],\
  \  \"rows\": [\
  \    [\"Peter F. Hamilton\", \"Pandora's Star\", 768, \"2004-03-02T00:00:00.000Z\"],\
  \    [\"Vernor Vinge\", \"A Fire Upon the Deep\", 613, \"1992-06-01T00:00:00.000Z\"]\
  \  ]\
  \}"

-- | @POST /_sql@ response with a @cursor@ (paginated first page).
samplePaginatedResponseBytes :: LBS.ByteString
samplePaginatedResponseBytes =
  "{\
  \  \"columns\": [{\"name\": \"author\", \"type\": \"text\"}],\
  \  \"rows\": [[\"Peter F. Hamilton\"]],\
  \  \"cursor\": \"d:sToKE4=\"\
  \}"

-- | @POST /_sql@ columnar response (@columnar: true@): @columns@ as
-- usual but @values@ laid out per-column rather than per-row. The
-- decoder does not flatten columnar @rows@ — it only round-trips the
-- raw JSON matrix — so we assert that here.
sampleColumnarResponseBytes :: LBS.ByteString
sampleColumnarResponseBytes =
  "{\
  \  \"columns\": [\
  \    {\"name\": \"author\", \"type\": \"text\"},\
  \    {\"name\": \"page_count\", \"type\": \"long\"}\
  \  ],\
  \  \"values\": [\
  \    [\"Peter F. Hamilton\", \"Vernor Vinge\"],\
  \    [768, 613]\
  \  ]\
  \}"

-- | Async / saved-sync response: carries @id@, @is_running@ and
-- @is_partial@ instead of (or alongside) @rows@.
sampleAsyncResponseBytes :: LBS.ByteString
sampleAsyncResponseBytes =
  "{\
  \  \"id\": \"FmRexEctYk1QeUZjcEI4UmnrVlLFQXdBQV8tMg==\",\
  \  \"is_running\": false,\
  \  \"is_partial\": true\
  \}"

-- | @POST /_sql/close@ response.
sampleCloseResponseBytes :: LBS.ByteString
sampleCloseResponseBytes =
  "{\"succeeded\": true}"

------------------------------------------------------------------------------
-- Spec
------------------------------------------------------------------------------

spec :: Spec
spec = do
  describe "SqlQuery / SqlCursor newtypes" $ do
    it "SqlQuery round-trips a bare SQL string" $ do
      encode (SqlQuery "SELECT 1") `shouldBe` "\"SELECT 1\""
      decode "\"SELECT 1\"" `shouldBe` Just (SqlQuery "SELECT 1")

    it "SqlCursor round-trips an opaque token" $ do
      let tok = "d:eyJzY2FuX2NvbnRleHQiOnt9Cg=="
      encode (SqlCursor tok) `shouldBe` encode (String tok)
      decode (encode (String tok)) `shouldBe` Just (SqlCursor tok)

    it "rejects a non-string cursor" $
      (decode "42" :: Maybe SqlCursor) `shouldBe` Nothing

  describe "SqlRequest JSON" $ do
    it "decodes a minimal {query} body" $ do
      let Just req = decode sampleMinimalRequestBytes :: Maybe SqlRequest
      sreqQuery req `shouldBe` Just (SqlQuery "SELECT * FROM library ORDER BY page_count DESC LIMIT 5")
      sreqCursor req `shouldBe` Nothing
      sreqFetchSize req `shouldBe` Nothing

    it "decodes the full optional-field body" $ do
      let Just req = decode sampleFullRequestBytes :: Maybe SqlRequest
      sreqFetchSize req `shouldBe` Just 20
      sreqColumnar req `shouldBe` Just False
      sreqTimeZone req `shouldBe` Just "UTC"
      sreqParams req `shouldBe` Just [Number 300]
      sreqFilter req `shouldNotBe` Nothing
      sreqRuntimeMappings req `shouldNotBe` Nothing

    it "decodes a cursor-only follow-up body" $ do
      let Just req = decode sampleCursorRequestBytes :: Maybe SqlRequest
      sreqQuery req `shouldBe` Nothing
      unSqlCursor <$> sreqCursor req `shouldBe` Just "d:eyJzY2FuX2NvbnRleHQiOnsib3VpbmciOnsib3VpbmciOiIxIn19Cw=="

    it "omits Nothing fields when encoding (minimal request round-trips to {query})" $ do
      let req = defaultSqlRequest "SELECT 1"
      decode (encode req) `shouldBe` Just req
      -- The encoded body should NOT contain optional keys.
      LBS.unpack (encode req)
        `shouldNotContain` "fetch_size"
      LBS.unpack (encode req)
        `shouldNotContain` "cursor"

    it "encodes a full request with all optional fields present" $ do
      let Just original = decode sampleFullRequestBytes :: Maybe SqlRequest
          reDecoded = decode (encode original) :: Maybe SqlRequest
      Just original `shouldBe` reDecoded

    it "defaultSqlRequest sets only the query" $ do
      let req = defaultSqlRequest "SELECT 1"
      sreqQuery req `shouldBe` Just "SELECT 1"
      sreqCursor req `shouldBe` Nothing

  describe "SqlColumn JSON" $ do
    it "decodes a {name,type} object" $ do
      let Just col = decode "{\"name\":\"author\",\"type\":\"text\"}"
      scolName col `shouldBe` "author"
      scolType col `shouldBe` "text"

    it "round-trips through encode/decode" $ do
      let col = SqlColumn "release_date" "datetime"
      decode (encode col) `shouldBe` Just col

    it "rejects an object missing the name field" $
      (decode "{\"type\":\"long\"}" :: Maybe SqlColumn) `shouldBe` Nothing

  describe "SqlResponse JSON" $ do
    it "parses a row-oriented response (final page, no cursor)" $ do
      let Just resp = decode sampleRowResponseBytes :: Maybe SqlResponse
      length <$> srespColumns resp `shouldBe` Just 4
      let Just cols = srespColumns resp
      scolName (head cols) `shouldBe` "author"
      scolType (cols !! 1) `shouldBe` "text"
      length (srespRows resp) `shouldBe` 2
      head (head (srespRows resp)) `shouldBe` String "Peter F. Hamilton"
      srespCursor resp `shouldBe` Nothing

    it "parses a paginated first-page response with cursor" $ do
      let Just resp = decode samplePaginatedResponseBytes :: Maybe SqlResponse
      unSqlCursor <$> srespCursor resp `shouldBe` Just "d:sToKE4="
      length (srespRows resp) `shouldBe` 1

    it "parses an async / saved-sync response" $ do
      let Just resp = decode sampleAsyncResponseBytes :: Maybe SqlResponse
      srespId resp `shouldBe` Just "FmRexEctYk1QeUZjcEI4UmnrVlLFQXdBQV8tMg=="
      srespIsRunning resp `shouldBe` Just False
      srespIsPartial resp `shouldBe` Just True
      srespRows resp `shouldBe` []

    it "tolerates a missing rows field (defaults to [])" $ do
      let Just resp = decode "{\"columns\":[]}" :: Maybe SqlResponse
      srespRows resp `shouldBe` []

    it "tolerates an empty response {}" $ do
      let Just resp = decode "{}" :: Maybe SqlResponse
      srespColumns resp `shouldBe` Nothing
      srespRows resp `shouldBe` []

    it "columnar response: does not pick up values as rows (rows defaults to [])" $ do
      let Just resp = decode sampleColumnarResponseBytes :: Maybe SqlResponse
      srespRows resp `shouldBe` []
      length <$> srespColumns resp `shouldBe` Just 2

  describe "SqlCloseRequest / SqlCloseResponse JSON" $ do
    it "SqlCloseRequest encodes {cursor:...}" $ do
      let req = SqlCloseRequest "d:abc123"
      decode (encode req) `shouldBe` Just req
      LBS.unpack (encode req) `shouldContain` "\"cursor\""

    it "SqlCloseRequest decodes a {cursor:...} body" $ do
      let Just req = decode "{\"cursor\":\"d:xyz\"}" :: Maybe SqlCloseRequest
      unSqlCursor (unSqlCloseRequest req) `shouldBe` "d:xyz"

    it "SqlCloseResponse decodes {succeeded:true}" $ do
      let Just resp = decode sampleCloseResponseBytes :: Maybe SqlCloseResponse
      scloseSucceeded resp `shouldBe` True

    it "SqlCloseResponse rejects a body missing succeeded" $
      (decode "{}" :: Maybe SqlCloseResponse) `shouldBe` Nothing

  describe "SqlFormat" $ do
    it "sqlFormatText renders every documented wire spelling" $ do
      sqlFormatText SqlFormatJson `shouldBe` "json"
      sqlFormatText SqlFormatYaml `shouldBe` "yaml"
      sqlFormatText SqlFormatCbor `shouldBe` "cbor"
      sqlFormatText SqlFormatSmile `shouldBe` "smile"
      sqlFormatText SqlFormatCsv `shouldBe` "csv"
      sqlFormatText SqlFormatTsv `shouldBe` "tsv"
      sqlFormatText SqlFormatTxt `shouldBe` "txt"

    it "is Bounded and Enum-able (covers all 7 formats)" $
      [minBound .. maxBound] `shouldBe` [SqlFormatJson .. SqlFormatTxt]

  describe "SqlOptions params" $ do
    it "defaultSqlOptions produces no query string" $
      sqlOptionsParams defaultSqlOptions `shouldBe` []

    it "format is rendered as a format=<spelling> pair" $ do
      let opts = defaultSqlOptions {soptsFormat = Just SqlFormatCsv}
      sqlOptionsParams opts `shouldBe` [("format", Just "csv")]

    it "delimiter is rendered as a single-char string" $ do
      let opts = defaultSqlOptions {soptsDelimiter = Just '|'}
      sqlOptionsParams opts `shouldBe` [("delimiter", Just "|")]

    it "both fields render together in declaration order" $ do
      let opts =
            defaultSqlOptions
              { soptsFormat = Just SqlFormatCsv,
                soptsDelimiter = Just ';'
              }
      sqlOptionsParams opts
        `shouldBe` [("format", Just "csv"), ("delimiter", Just ";")]

  -- ----------------------------------------------------------------
  -- Endpoint shape tests (BHRequest, no ES required).
  -- ----------------------------------------------------------------
  describe "Endpoint shapes" $ do
    let req = defaultSqlRequest "SELECT 1"
        cursor = SqlCursor "d:abc"

    it "xpackSqlQuery POSTs /_sql with a body and no query string" $ do
      let r = Requests.xpackSqlQuery req
      bhRequestMethod r `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint r) `shouldBe` ["_sql"]
      getRawEndpointQueries (bhRequestEndpoint r) `shouldBe` []
      bhRequestBody r `shouldNotBe` Nothing

    it "xpackSqlQueryWith carries format/delimiter as query parameters" $ do
      let opts =
            defaultSqlOptions
              { soptsFormat = Just SqlFormatCsv,
                soptsDelimiter = Just '|'
              }
          r = Requests.xpackSqlQueryWith opts req
      bhRequestMethod r `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint r) `shouldBe` ["_sql"]
      getRawEndpointQueries (bhRequestEndpoint r)
        `shouldBe` [("format", Just "csv"), ("delimiter", Just "|")]
      bhRequestBody r `shouldNotBe` Nothing

    it "xpackSqlTranslate POSTs /_sql/translate with a body" $ do
      let r = Requests.xpackSqlTranslate req
      bhRequestMethod r `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_sql", "translate"]
      bhRequestBody r `shouldNotBe` Nothing

    it "xpackSqlExplain POSTs /_sql/explain with a body" $ do
      let r = Requests.xpackSqlExplain req
      bhRequestMethod r `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_sql", "explain"]
      bhRequestBody r `shouldNotBe` Nothing

    it "xpackSqlCloseCursor POSTs /_sql/close with a {cursor} body" $ do
      let r = Requests.xpackSqlCloseCursor cursor
      bhRequestMethod r `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint r)
        `shouldBe` ["_sql", "close"]
      bhRequestBody r `shouldNotBe` Nothing
      -- Body must be the object form {"cursor":"..."}.
      let Just body = bhRequestBody r
      let Just v = decode body :: Maybe Value
      v `shouldBe` object ["cursor" .= String "d:abc"]
