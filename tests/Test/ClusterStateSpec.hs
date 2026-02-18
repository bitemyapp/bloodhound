{-# LANGUAGE OverloadedStrings #-}

module Test.ClusterStateSpec where

import TestsUtils.Common
import TestsUtils.Import

spec :: Spec
spec =
  describe "cluster state API" $ do
    it "returns cluster state information" $
      withTestEnv $ do
        result <- getClusterState @BH
        case result of
          Left _ -> liftIO $ expectationFailure "Failed to get cluster state"
          Right state -> do
            liftIO $ clusterStateClusterName state `shouldSatisfy` (not . T.null)
            liftIO $ clusterStateClusterUuid state `shouldSatisfy` (not . T.null)
            liftIO $ clusterStateVersion state `shouldSatisfy` (> 0)

    it "returns nodes information" $
      withTestEnv $ do
        result <- getClusterState @BH
        case result of
          Left _ -> liftIO $ expectationFailure "Failed to get cluster state"
          Right state ->
            liftIO $ clusterStateNodes state `shouldSatisfy` (not . null)
