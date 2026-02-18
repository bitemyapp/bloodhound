{-# LANGUAGE OverloadedStrings #-}

module Test.ClusterHealthSpec where

import TestsUtils.Common
import TestsUtils.Import

spec :: Spec
spec =
  describe "cluster health API" $ do
    it "returns cluster health information" $
      withTestEnv $ do
        result <- getClusterHealth @BH
        case result of
          Left _ -> liftIO $ expectationFailure "Failed to get cluster health"
          Right health -> do
            liftIO $ clusterHealthClusterName health `shouldSatisfy` (not . T.null)
            liftIO $ clusterHealthNumberOfNodes health `shouldSatisfy` (> 0)
            liftIO $ clusterHealthNumberOfDataNodes health `shouldSatisfy` (> 0)

    it "returns valid health status" $
      withTestEnv $ do
        result <- getClusterHealth @BH
        case result of
          Left _ -> liftIO $ expectationFailure "Failed to get cluster health"
          Right health ->
            liftIO $ clusterHealthStatus health `shouldSatisfy` (`elem` [ClusterHealthGreen, ClusterHealthYellow, ClusterHealthRed])

    it "returns shard information" $
      withTestEnv $ do
        result <- getClusterHealth @BH
        case result of
          Left _ -> liftIO $ expectationFailure "Failed to get cluster health"
          Right health -> do
            liftIO $ clusterHealthActivePrimaryShards health `shouldSatisfy` (>= 0)
            liftIO $ clusterHealthActiveShards health `shouldSatisfy` (>= 0)
