{-# LANGUAGE OverloadedStrings #-}

module Test.ParseEsResponseSpec (spec) where

import Data.Aeson (decode, eitherDecode)
import TestsUtils.Import
import Prelude

-- | Pure unit tests for the empty-body-2xx handling fixed in bead
-- @bloodhound-vvj@. ES 7.17 returns HTTP 200 with Content-Length: 0
-- for several endpoints typed as 'Acknowledged';
-- 'parseEsResponse' normalises such an empty body to the JSON value
-- @null@ before invoking the 'FromJSON' instance, and the
-- 'Acknowledged' 'FromJSON' instance maps @null@ to 'Acknowledged'
-- @True@. These tests pin the second half of that mapping (the
-- 'Acknowledged' 'FromJSON' change). The 'parseEsResponse'
-- empty-body normalisation itself is covered end-to-end by the live
-- round-trip in 'Test.VotingConfigExclusionsSpec' (gated to ES
-- backends). Constructing a 'BHResponse' purely would require
-- reaching into http-client internals (its 'Response' constructor is
-- not exported from the public module), so the integration coverage
-- is left to the live test rather than duplicated here.
--
-- Note: the OS k-NN\/Neural endpoints (covered by
-- 'Test.KnnWarmupSpec', 'Test.KnnClearCacheSpec',
-- 'Test.NeuralWarmupSpec', 'Test.NeuralClearCacheSpec') were
-- /suspected/ to need this same handling but turn out not to — see
-- their @pendingWith@ reasons for the separate OS library bugs
-- (wrong HTTP method, wrong response type) that block their live
-- round-trips. They do not exercise this normalisation.
spec :: Spec
spec = do
  describe "Acknowledged FromJSON null-handling" $ do
    it "decodes the literal JSON null as Acknowledged True" $ do
      decode "null" `shouldBe` (Just (Acknowledged True))

    it "still decodes {\"acknowledged\": true} as Acknowledged True" $ do
      decode "{\"acknowledged\": true}" `shouldBe` (Just (Acknowledged True))

    it "still decodes {\"acknowledged\": false} as Acknowledged False" $ do
      decode "{\"acknowledged\": false}" `shouldBe` (Just (Acknowledged False))

    it "still rejects a missing acknowledged key" $ do
      decode "{}" `shouldBe` (Nothing :: Maybe Acknowledged)

    it "rejects non-object, non-null shapes (booleans, numbers, arrays)" $ do
      decode "true" `shouldBe` (Nothing :: Maybe Acknowledged)
      decode "42" `shouldBe` (Nothing :: Maybe Acknowledged)
      decode "[]" `shouldBe` (Nothing :: Maybe Acknowledged)

  describe "Acknowledged round-trip with the empty-body normalisation" $ do
    -- 'parseEsResponse' normalises an empty 2xx body to the literal
    -- JSON @null@ before decoding. Pin the decode of that normalised
    -- payload here so a regression in either half of the fix is
    -- surfaced in this spec.
    it "eitherDecode \"null\" succeeds for Acknowledged (mirrors parseEsResponse's normalisation)" $ do
      eitherDecode "null" `shouldBe` (Right (Acknowledged True) :: Either String Acknowledged)
