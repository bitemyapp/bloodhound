{-# LANGUAGE OverloadedStrings #-}

module Test.ClusterStateSpec where

import qualified Data.Text as T
import TestsUtils.Common
import TestsUtils.Import
import qualified Database.Bloodhound.Common.Client as Client

spec :: Spec
spec =
  describe "cluster state API" $ do
    it "returns cluster state information" $
      withTestEnv $ do
        state <- Client.getClusterState
        liftIO $ clusterStateClusterName state `shouldSatisfy` (not . T.null)
        liftIO $ clusterStateClusterUuid state `shouldSatisfy` (not . T.null)
        liftIO $ clusterStateVersion state `shouldSatisfy` (> 0)

    it "returns nodes information" $
      withTestEnv $ do
        state <- Client.getClusterState
        liftIO $ clusterStateNodes state `shouldSatisfy` (not . null)
