{-# LANGUAGE OverloadedStrings #-}

module Test.ReindexResponseSpec (spec) where

import Data.Aeson (decode, encode)
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Maybe (isJust)
import Database.Bloodhound.Common.Types
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.QuickCheck (property)
import TestsUtils.Generators ()

-- brings Arbitrary instances for ReindexResponse/ReindexRetries into scope

-- | A fully-populated ES reindex response carrying the six bead-named
-- fields added in bloodhound-04f.23 (commit 1: total, deleted, noops,
-- timed_out, retries{bulk,search}, throttled_until_millis). Mirrors the
-- documented example shape.
sampleFullResponse :: LBS.ByteString
sampleFullResponse =
  LBS.pack
    ( unlines
        [ "{",
          "  \"took\": 3589,",
          "  \"updated\": 100,",
          "  \"created\": 200,",
          "  \"batches\": 1,",
          "  \"version_conflicts\": 0,",
          "  \"throttled_millis\": 0,",
          "  \"total\": 300,",
          "  \"deleted\": 0,",
          "  \"noops\": 0,",
          "  \"timed_out\": false,",
          "  \"retries\": {\"bulk\": 0, \"search\": 0},",
          "  \"throttled_until_millis\": 0",
          "}"
        ]
    )

-- | Minimal response that only carries the formerly hard-required keys.
-- Confirms the relaxed decoder still reads them and that the new fields
-- default to 'Nothing'.
sampleMinimalResponse :: LBS.ByteString
sampleMinimalResponse =
  LBS.pack
    ( unlines
        [ "{",
          "  \"updated\": 0,",
          "  \"created\": 0,",
          "  \"batches\": 0,",
          "  \"version_conflicts\": 0,",
          "  \"throttled_millis\": 0",
          "}"
        ]
    )

spec :: Spec
spec = describe "ReindexResponse JSON" $ do
  it "decodes a fully-populated response" $ do
    let Just decoded = decode sampleFullResponse :: Maybe ReindexResponse
    reindexResponseTook decoded `shouldBe` Just 3589
    reindexResponseUpdated decoded `shouldBe` Just 100
    reindexResponseCreated decoded `shouldBe` Just 200
    reindexResponseBatches decoded `shouldBe` Just 1
    reindexResponseVersionConflicts decoded `shouldBe` Just 0
    reindexResponseThrottledMillis decoded `shouldBe` Just 0
    reindexResponseTotal decoded `shouldBe` Just 300
    reindexResponseDeleted decoded `shouldBe` Just 0
    reindexResponseNoops decoded `shouldBe` Just 0
    reindexResponseTimedOut decoded `shouldBe` Just False
    reindexResponseRetries decoded `shouldSatisfy` isJust
    reindexResponseThrottledUntilMillis decoded `shouldBe` Just 0

  it "decodes the nested retries object" $ do
    let Just decoded = decode sampleFullResponse :: Maybe ReindexResponse
        Just retries = reindexResponseRetries decoded
    reindexRetriesBulk retries `shouldBe` Just 0
    reindexRetriesSearch retries `shouldBe` Just 0

  it "decodes a minimal response with new fields all Nothing" $ do
    let Just decoded = decode sampleMinimalResponse :: Maybe ReindexResponse
    reindexResponseTook decoded `shouldBe` Nothing
    reindexResponseUpdated decoded `shouldBe` Just 0
    reindexResponseCreated decoded `shouldBe` Just 0
    reindexResponseBatches decoded `shouldBe` Just 0
    reindexResponseVersionConflicts decoded `shouldBe` Just 0
    reindexResponseThrottledMillis decoded `shouldBe` Just 0
    reindexResponseTotal decoded `shouldBe` Nothing
    reindexResponseDeleted decoded `shouldBe` Nothing
    reindexResponseNoops decoded `shouldBe` Nothing
    reindexResponseTimedOut decoded `shouldBe` Nothing
    reindexResponseRetries decoded `shouldBe` Nothing
    reindexResponseThrottledUntilMillis decoded `shouldBe` Nothing

  it "decodes the empty object as all Nothing" $ do
    let Just decoded = decode "{}" :: Maybe ReindexResponse
    reindexResponseTook decoded `shouldBe` Nothing
    reindexResponseUpdated decoded `shouldBe` Nothing
    reindexResponseThrottledMillis decoded `shouldBe` Nothing
    reindexResponseRetries decoded `shouldBe` Nothing
    reindexResponseThrottledUntilMillis decoded `shouldBe` Nothing

  it "round-trips a fully-populated response" $ do
    let Just decoded = decode sampleFullResponse :: Maybe ReindexResponse
    (decode . encode) decoded `shouldBe` Just decoded

  it "round-trips a minimal response" $ do
    let Just decoded = decode sampleMinimalResponse :: Maybe ReindexResponse
    (decode . encode) decoded `shouldBe` Just decoded

  describe "ReindexRetries JSON" $ do
    it "decodes both fields" $ do
      let Just decoded = decode "{\"bulk\": 3, \"search\": 1}" :: Maybe ReindexRetries
      reindexRetriesBulk decoded `shouldBe` Just 3
      reindexRetriesSearch decoded `shouldBe` Just 1

    it "decodes an empty object as all Nothing" $ do
      case decode "{}" :: Maybe ReindexRetries of
        Just decoded -> do
          reindexRetriesBulk decoded `shouldBe` Nothing
          reindexRetriesSearch decoded `shouldBe` Nothing
        Nothing -> fail "expected a decoded ReindexRetries, got Nothing"

    it "round-trips via encode . decode" $ do
      let original = ReindexRetries {reindexRetriesBulk = Just 5, reindexRetriesSearch = Just 2}
      (decode . encode) original `shouldBe` Just original

    it "never emits keys for Nothing fields" $ do
      let encoded = encode (ReindexRetries {reindexRetriesBulk = Nothing, reindexRetriesSearch = Nothing})
      case decode encoded :: Maybe ReindexRetries of
        Just decoded -> do
          reindexRetriesBulk decoded `shouldBe` Nothing
          reindexRetriesSearch decoded `shouldBe` Nothing
        Nothing -> fail "expected a decoded ReindexRetries, got Nothing"

  describe "malformed inputs" $ do
    it "rejects an array" $ do
      let decoded = decode "[]" :: Maybe ReindexResponse
      decoded `shouldBe` Nothing

    it "rejects a bare string" $ do
      let decoded = decode "\"not-an-object\"" :: Maybe ReindexResponse
      decoded `shouldBe` Nothing

    it "rejects null" $ do
      let decoded = decode "null" :: Maybe ReindexResponse
      decoded `shouldBe` Nothing

    it "rejects an array for retries" $ do
      let decoded = decode "{\"retries\": []}" :: Maybe ReindexResponse
      decoded `shouldBe` Nothing

  -- Property-based round-trips driven by the Arbitrary instances in
  -- TestsUtils.Generators. Confirms ToJSON and FromJSON are exact
  -- inverses on randomly generated values, not just hand-rolled samples.
  describe "QuickCheck round-trips" $ do
    it "ReindexRetries: decode . encode == id" $
      property $
        \r -> (decode . encode) (r :: ReindexRetries) == Just r

    it "ReindexResponse: decode . encode == id" $
      property $
        \r -> (decode . encode) (r :: ReindexResponse) == Just r
