{-# LANGUAGE OverloadedStrings #-}

module Test.ClusterHealthSpec where

import qualified Data.Text as T
import TestsUtils.Common
import TestsUtils.Import
import qualified Database.Bloodhound.Common.Client as Client

spec :: Spec
spec =
  describe "cluster health API" $ do
    it "returns cluster health information" $
      withTestEnv $ do
        health <- Client.getClusterHealth
        liftIO $ clusterHealthClusterName health `shouldSatisfy` (not . T.null)
        liftIO $ clusterHealthNumberOfNodes health `shouldSatisfy` (> 0)
        liftIO $ clusterHealthNumberOfDataNodes health `shouldSatisfy` (> 0)

    it "returns valid health status" $
      withTestEnv $ do
        health <- Client.getClusterHealth
        liftIO $ clusterHealthStatus health `shouldSatisfy` (`elem` [ClusterHealthGreen, ClusterHealthYellow, ClusterHealthRed])

    it "returns shard information" $
      withTestEnv $ do
        health <- Client.getClusterHealth
        liftIO $ clusterHealthActivePrimaryShards health `shouldSatisfy` (>= 0)
        liftIO $ clusterHealthActiveShards health `shouldSatisfy` (>= 0)
