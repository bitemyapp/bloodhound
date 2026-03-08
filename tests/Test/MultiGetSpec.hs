{-# LANGUAGE OverloadedStrings #-}

module Test.MultiGetSpec where

import TestsUtils.Common
import TestsUtils.Import

spec :: Spec
spec =
  describe "multi-get API" $ do
    it "fetches multiple documents by ID" $
      withTestEnv $ do
        _ <- insertData
        _ <- insertOther
        result <- tryPerformBHRequest $ getDocuments @Tweet testIndex [DocId "1", DocId "2"]
        case result of
          Left _ -> liftIO $ expectationFailure "Multi-get failed"
          Right resp -> do
            let docs = multiGetResponseDocs resp
            liftIO $ length docs `shouldBe` 2

    it "returns found status for existing documents" $
      withTestEnv $ do
        _ <- insertData
        result <- tryPerformBHRequest $ getDocuments @Tweet testIndex [DocId "1"]
        case result of
          Left _ -> liftIO $ expectationFailure "Multi-get failed"
          Right resp -> do
            let docs = multiGetResponseDocs resp
            liftIO $ length docs `shouldBe` 1
            let firstDoc = head docs
            liftIO $ foundResult firstDoc `shouldSatisfy` isJust

    it "returns not found for missing documents" $
      withTestEnv $ do
        _ <- insertData
        result <- tryPerformBHRequest $ getDocuments @Tweet testIndex [DocId "nonexistent"]
        case result of
          Left _ -> liftIO $ expectationFailure "Multi-get failed"
          Right resp -> do
            let docs = multiGetResponseDocs resp
            liftIO $ length docs `shouldBe` 1
            let firstDoc = head docs
            liftIO $ foundResult firstDoc `shouldBe` Nothing

    it "handles mixed found and not found documents" $
      withTestEnv $ do
        _ <- insertData
        result <- tryPerformBHRequest $ getDocuments @Tweet testIndex [DocId "1", DocId "nonexistent"]
        case result of
          Left _ -> liftIO $ expectationFailure "Multi-get failed"
          Right resp -> do
            let docs = multiGetResponseDocs resp
            liftIO $ length docs `shouldBe` 2
            let [firstDoc, secondDoc] = docs
            liftIO $ foundResult firstDoc `shouldSatisfy` isJust
            liftIO $ foundResult secondDoc `shouldBe` Nothing
