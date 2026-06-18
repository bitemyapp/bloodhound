{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Test.NodesSpec (spec) where

import Data.Aeson (decode)
import Test.Hspec (Spec, describe, it, shouldBe)
import TestsUtils.Common
import TestsUtils.Import
import Prelude

spec :: Spec
spec = do
  describe "getNodesInfo" $
    it "fetches the responding node when LocalNode is used" $
      withTestEnv $ do
        NodesInfo {..} <- performBHRequest $ getNodesInfo LocalNode
        -- This is really just a smoke test for response
        -- parsing. Node info is so variable, there's not much I can
        -- assert here.
        liftIO $ length nodesInfo `shouldBe` 1

  describe "getNodesStats" $
    it "fetches the responding node when LocalNode is used" $
      withTestEnv $ do
        NodesStats {..} <- performBHRequest $ getNodesStats LocalNode
        -- This is really just a smoke test for response
        -- parsing. Node stats is so variable, there's not much I can
        -- assert here.
        liftIO $ length nodesStats `shouldBe` 1

  describe "ThreadPoolType FromJSON" $ do
    it "parses \"resizable\" as ThreadPoolResizable" $
      decode "\"resizable\"" `shouldBe` Just ThreadPoolResizable

    it "parses \"scaling\" as ThreadPoolScaling" $
      decode "\"scaling\"" `shouldBe` Just ThreadPoolScaling

    it "parses \"fixed\" as ThreadPoolFixed" $
      decode "\"fixed\"" `shouldBe` Just ThreadPoolFixed

    it "parses \"cached\" as ThreadPoolCached" $
      decode "\"cached\"" `shouldBe` Just ThreadPoolCached

    it "parses \"fixed_auto_queue_size\" as ThreadPoolFixedAutoQueueSize" $
      decode "\"fixed_auto_queue_size\"" `shouldBe` Just ThreadPoolFixedAutoQueueSize

    it "rejects unknown thread pool types" $
      decode "\"bogus\"" `shouldBe` (Nothing :: Maybe ThreadPoolType)
