{-# LANGUAGE OverloadedStrings #-}

module Test.ScrollSpec (spec) where

import Data.Aeson
  ( decode,
    eitherDecode,
    encode,
  )
import Data.Aeson.Types (parseEither, parseJSON)
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Either (isLeft)
import Data.Maybe (isJust)
import Database.Bloodhound.Common.Types
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Prelude

-- Sample Clear Scroll response body, as documented by both Elasticsearch
-- and OpenSearch:
--   https://www.elastic.co/guide/en/elasticsearch/reference/current/clear-scroll-api.html
--   https://docs.opensearch.org/latest/api-reference/scroll-search/
sampleClearScrollResponseBody :: LBS.ByteString
sampleClearScrollResponseBody =
  LBS.pack
    ( unlines
        [ "{",
          "  \"succeeded\": true,",
          "  \"num_freed\": 2",
          "}"
        ]
    )

spec :: Spec
spec =
  describe "Clear Scroll API response" $ do
    it "decodes a well-formed {succeeded,num_freed} body" $ do
      let decoded = decode sampleClearScrollResponseBody :: Maybe ClearScrollResponse
      decoded `shouldSatisfy` isJust
      let Just r = decoded
      clearScrollSucceeded r `shouldBe` True
      clearScrollNumFreed r `shouldBe` 2

    it "round-trips decode -> encode -> decode" $ do
      let Just (r1 :: ClearScrollResponse) = decode sampleClearScrollResponseBody
      let reencoded = encode r1
      decode reencoded `shouldBe` Just r1

    it "rejects a body missing num_freed" $ do
      let malformed =
            LBS.pack
              ( unlines
                  [ "{",
                    "  \"succeeded\": true",
                    "}"
                  ]
              )
      let result = parseEither parseJSON =<< eitherDecode malformed :: Either String ClearScrollResponse
      result `shouldSatisfy` isLeft

    it "rejects a body missing succeeded" $ do
      let malformed =
            LBS.pack
              ( unlines
                  [ "{",
                    "  \"num_freed\": 1",
                    "}"
                  ]
              )
      let result = parseEither parseJSON =<< eitherDecode malformed :: Either String ClearScrollResponse
      result `shouldSatisfy` isLeft

    it "rejects a non-object body" $ do
      let result = parseEither parseJSON =<< eitherDecode "[1,2,3]" :: Either String ClearScrollResponse
      result `shouldSatisfy` isLeft
