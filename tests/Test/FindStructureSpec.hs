{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Test.FindStructureSpec (spec) where

import Data.Aeson.Key qualified as AK
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.List (sort)
import Database.Bloodhound.Client.Cluster (BackendType (..))
import Database.Bloodhound.ElasticSearch7.Client qualified as ClientES7
import Database.Bloodhound.ElasticSearch7.Requests qualified as Requests
import Database.Bloodhound.ElasticSearch7.Types qualified as ES7Types
import Optics (set, view)
import TestsUtils.Common
import TestsUtils.Import

-- | Stable ordering for equality: 'withQueries' preserves the order in
-- which params are emitted, but the tests compare the @Set@ of params
-- to avoid coupling to internal field ordering of
-- 'FindStructureOptions'.
normalize :: [(Text, Maybe Text)] -> [(Text, Maybe Text)]
normalize = sort

-- | Real ES 7.17.25 response captured live (basic license, 2026-06-26)
-- against @POST /_text_structure/find_structure?explain=true@ with a
-- two-line CSV sample @foo,bar\\n1,2\\n3,4\\n@.
sampleResponseBytes :: LBS.ByteString
sampleResponseBytes =
  "{\"num_lines_analyzed\":3,\"num_messages_analyzed\":2,\
  \\"sample_start\":\"foo,bar\\n1,2\\n\",\
  \\"charset\":\"UTF-8\",\"has_byte_order_marker\":false,\"format\":\"delimited\",\
  \\"exclude_lines_pattern\":\"^\\\"?foo\\\"?,\\\"?bar\\\"?\",\
  \\"column_names\":[\"foo\",\"bar\"],\"has_header_row\":true,\"delimiter\":\",\",\
  \\"quote\":\"\\\"\",\"need_client_timezone\":false,\
  \\"mappings\":{\"properties\":{\"bar\":{\"type\":\"long\"},\"foo\":{\"type\":\"long\"}}},\
  \\"ingest_pipeline\":{\"description\":\"Ingest pipeline created by text structure finder\",\
  \\"processors\":[{\"csv\":{\"field\":\"message\",\"target_fields\":[\"foo\",\"bar\"],\"ignore_missing\":false}}]},\
  \\"field_stats\":{\"bar\":{\"count\":2,\"cardinality\":2,\"min_value\":2,\"max_value\":4,\"mean_value\":3,\"median_value\":3,\
  \\"top_hits\":[{\"value\":2,\"count\":1},{\"value\":4,\"count\":1}]},\
  \\"foo\":{\"count\":2,\"cardinality\":2,\"min_value\":1,\"max_value\":3,\"mean_value\":2,\"median_value\":2,\
  \\"top_hits\":[{\"value\":1,\"count\":1},{\"value\":3,\"count\":1}]}},\
  \\"explanation\":[\"Using character encoding [UTF-8] ...\",\"Deciding sample is CSV\"]}"

spec :: Spec
spec = do
  -- ------------------------------------------------------------------ --
  -- Pure JSON decoder tests (no ES required).                          --
  -- ------------------------------------------------------------------ --
  describe "FindStructureResponse JSON parsing" $ do
    it "decodes the live-captured delimited-form response" $ do
      let Just (r :: ES7Types.FindStructureResponse) = decode sampleResponseBytes
      ES7Types.fsrNumLinesAnalyzed r `shouldBe` Just 3
      ES7Types.fsrNumMessagesAnalyzed r `shouldBe` Just 2
      ES7Types.fsrCharset r `shouldBe` Just "UTF-8"
      ES7Types.fsrFormat r `shouldBe` Just "delimited"
      ES7Types.fsrColumnNames r `shouldBe` Just ["foo", "bar"]
      ES7Types.fsrHasHeaderRow r `shouldBe` Just True
      ES7Types.fsrDelimiter r `shouldBe` Just ","
      ES7Types.fsrNeedClientTimezone r `shouldBe` Just False
      ES7Types.fsrExplanation r `shouldSatisfy` (\m -> case m of Just (_ : _) -> True; _ -> False)

    it "round-trips via ToJSON/FromJSON" $ do
      let Just (original :: ES7Types.FindStructureResponse) = decode sampleResponseBytes
          reDecoded = decode (encode original) :: Maybe ES7Types.FindStructureResponse
      Just original `shouldBe` reDecoded

    it "tolerates a minimal response with only format" $ do
      let Just (r :: ES7Types.FindStructureResponse) = decode "{\"format\":\"ndjson\"}"
      ES7Types.fsrFormat r `shouldBe` Just "ndjson"
      ES7Types.fsrColumnNames r `shouldBe` Nothing
      ES7Types.fsrMappings r `shouldBe` Nothing

    it "field_stats decode into FindStructureFieldStats with top_hits" $ do
      let Just (r :: ES7Types.FindStructureResponse) = decode sampleResponseBytes
      case ES7Types.fsrFieldStats r of
        Just stats -> case KM.lookup (AK.fromString "foo") stats of
          Just fs -> do
            ES7Types.fssCount fs `shouldBe` Just 2
            ES7Types.fssMinValue fs `shouldBe` Just (toJSON (1 :: Int))
            case ES7Types.fssTopHits fs of
              Just (h1 : _) -> ES7Types.fthValue h1 `shouldBe` toJSON (1 :: Int)
              _ -> expectationFailure "expected non-empty top_hits"
          Nothing -> expectationFailure "expected foo entry"
        Nothing -> expectationFailure "expected field_stats"

    it "tolerates string-valued top_hits (non-numeric columns)" $ do
      let bytes =
            "{\"field_stats\":{\"user\":\
            \{\"count\":2,\"min_value\":\"alice\",\"max_value\":\"bob\",\
            \\"top_hits\":[{\"value\":\"alice\",\"count\":1}]}}}"
          Just (r :: ES7Types.FindStructureResponse) = decode bytes
      case ES7Types.fsrFieldStats r of
        Just stats -> case KM.lookup (AK.fromString "user") stats of
          Just fs -> do
            ES7Types.fssMinValue fs `shouldBe` Just (String "alice")
            case ES7Types.fssTopHits fs of
              Just (h1 : _) -> ES7Types.fthValue h1 `shouldBe` String "alice"
              _ -> expectationFailure "expected non-empty top_hits for string column"
          Nothing -> expectationFailure "expected user entry"
        Nothing -> expectationFailure "expected field_stats"

  -- ------------------------------------------------------------------ --
  -- Optics.                                                            --
  -- ------------------------------------------------------------------ --
  describe "FindStructure lenses" $ do
    it "fsrFormatLens is a lawful get/set" $ do
      let r =
            ES7Types.FindStructureResponse
              { ES7Types.fsrNumLinesAnalyzed = Nothing,
                ES7Types.fsrNumMessagesAnalyzed = Nothing,
                ES7Types.fsrSampleStart = Nothing,
                ES7Types.fsrCharset = Nothing,
                ES7Types.fsrHasByteOrderMarker = Nothing,
                ES7Types.fsrFormat = Nothing,
                ES7Types.fsrNeedClientTimezone = Nothing,
                ES7Types.fsrColumnNames = Nothing,
                ES7Types.fsrHasHeaderRow = Nothing,
                ES7Types.fsrDelimiter = Nothing,
                ES7Types.fsrQuote = Nothing,
                ES7Types.fsrExcludeLinesPattern = Nothing,
                ES7Types.fsrGrokPattern = Nothing,
                ES7Types.fsrMappings = Nothing,
                ES7Types.fsrIngestPipeline = Nothing,
                ES7Types.fsrFieldStats = Nothing,
                ES7Types.fsrExplanation = Nothing
              }
          r' = set ES7Types.fsrFormatLens (Just "ndjson") r
      view ES7Types.fsrFormatLens r' `shouldBe` Just "ndjson"

  -- ------------------------------------------------------------------ --
  -- Options rendering.                                                 --
  -- ------------------------------------------------------------------ --
  describe "FindStructureOptions URI param rendering" $ do
    it "defaultFindStructureOptions emits no query string" $
      ES7Types.findStructureOptionsParams ES7Types.defaultFindStructureOptions
        `shouldBe` []

    it "renders the optional params when set" $ do
      let opts =
            ES7Types.defaultFindStructureOptions
              { ES7Types.fsoExplain = Just True,
                ES7Types.fsoLinesToSample = Just 100,
                ES7Types.fsoCharset = Just "UTF-8"
              }
      normalize (ES7Types.findStructureOptionsParams opts)
        `shouldBe` [ ("charset", Just "UTF-8"),
                     ("explain", Just "true"),
                     ("lines_to_sample", Just "100")
                   ]

  -- ------------------------------------------------------------------ --
  -- Endpoint shape (BHRequest, no ES required).                        --
  -- ------------------------------------------------------------------ --
  describe "findStructure endpoint shape" $ do
    let sample = "foo,bar\n1,2\n3,4\n"

    it "POSTs /_text_structure/find_structure with no query string by default" $ do
      let req = Requests.findStructure sample
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_text_structure", "find_structure"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` []

    it "sends the raw text body verbatim (not JSON-encoded)" $ do
      let req = Requests.findStructure sample
      bhRequestBody req `shouldBe` Just sample

    it "forwards explain=true via the With variant" $ do
      let opts = ES7Types.defaultFindStructureOptions {ES7Types.fsoExplain = Just True}
          req = Requests.findStructureWith opts sample
      lookup "explain" (getRawEndpointQueries (bhRequestEndpoint req))
        `shouldBe` Just (Just "true")

  -- ------------------------------------------------------------------ --
  -- Live integration (ES 7.17.25 only).                                --
  -- ------------------------------------------------------------------ --
  describe "findStructure endpoint" $
    backendSpecific [ElasticSearch7] $ do
      it "classifies a CSV sample as 'delimited' with column_names" $
        withTestEnv $ do
          r <- ClientES7.findStructure "foo,bar\n1,2\n3,4\n"
          liftIO $ do
            ES7Types.fsrFormat r `shouldBe` Just "delimited"
            ES7Types.fsrColumnNames r `shouldBe` Just ["foo", "bar"]
            ES7Types.fsrDelimiter r `shouldBe` Just ","
