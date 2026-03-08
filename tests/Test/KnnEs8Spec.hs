{-# LANGUAGE OverloadedStrings #-}

module Test.KnnEs8Spec (spec) where

import qualified Database.Bloodhound
import Database.Bloodhound.ElasticSearch8.Client
import TestsUtils.Common
import TestsUtils.Import

spec :: Spec
spec =
  describe "k-NN Search API - Elasticsearch 8" $ do
    it "executes k-NN search with basic parameters" $
      withTestEnv $ do
        _ <- insertData
        let knnQuery =
              KnnQuery
                (KnnByIndex testIndex)
                (FieldName "vector")
                [[0.1, 0.2, 0.3, 0.4, 0.5]]
                3
                Nothing
                Nothing
        let search = mkSearch Nothing Nothing
        result <- tryPerformBHRequest $ knnSearch @Tweet testIndex knnQuery search
        liftIO $ result `shouldSatisfy` isRight

    it "executes k-NN search with optional parameters" $
      withTestEnv $ do
        _ <- insertData
        let knnQuery =
              KnnQuery
                (KnnByIndex testIndex)
                (FieldName "vector")
                [[0.1, 0.2, 0.3, 0.4, 0.5]]
                5
                (Just 100)
                (Just 1048576)
        let search = mkSearch Nothing Nothing
        result <- tryPerformBHRequest $ knnSearch @Tweet testIndex knnQuery search
        liftIO $ result `shouldSatisfy` isRight
