{-# LANGUAGE OverloadedStrings #-}

module Test.MultiSearchSpec where

import TestsUtils.Common
import TestsUtils.Import

spec :: Spec
spec =
  describe "multi-search API" $ do
    it "executes multiple searches in a single request" $
      withTestEnv $ do
        _ <- insertData
        _ <- insertOther
        let query1 = TermQuery (Term "user" "bitemyapp") Nothing
        let search1 = mkSearch (Just query1) Nothing
        let query2 = TermQuery (Term "user" "notmyapp") Nothing
        let search2 = mkSearch (Just query2) Nothing
        let items = MultiSearchItem Nothing search1 :| [MultiSearchItem Nothing search2]
        result <- tryPerformBHRequest $ multiSearch @Tweet items
        case result of
          Left _ -> liftIO $ expectationFailure "Multi-search failed"
          Right resp -> do
            let responses = multiSearchResponses resp
            liftIO $ length responses `shouldBe` 2

    it "executes multiple searches on a specific index" $
      withTestEnv $ do
        _ <- insertData
        let query1 = TermQuery (Term "user" "bitemyapp") Nothing
        let search1 = mkSearch (Just query1) Nothing
        let query2 = MatchAllQuery Nothing
        let search2 = mkSearch (Just query2) Nothing
        let searches = search1 :| [search2]
        result <- tryPerformBHRequest $ multiSearchByIndex @Tweet testIndex searches
        case result of
          Left _ -> liftIO $ expectationFailure "Multi-search by index failed"
          Right resp -> do
            let responses = multiSearchResponses resp
            liftIO $ length responses `shouldBe` 2
            let firstResult = head responses
            let hitsCount = value . hitsTotal . searchHits $ firstResult
            liftIO $ hitsCount `shouldSatisfy` (> 0)

    it "handles searches on different indices" $
      withTestEnv $ do
        _ <- insertData
        _ <- insertOther
        let query1 = TermQuery (Term "user" "bitemyapp") Nothing
        let search1 = mkSearch (Just query1) Nothing
        let query2 = TermQuery (Term "user" "notmyapp") Nothing
        let search2 = mkSearch (Just query2) Nothing
        let items =
              MultiSearchItem (Just testIndex) search1
                :| [ MultiSearchItem (Just testIndex) search2
                      ]
        result <- tryPerformBHRequest $ multiSearch @Tweet items
        case result of
          Left _ -> liftIO $ expectationFailure "Multi-search failed"
          Right resp -> do
            let responses = multiSearchResponses resp
            liftIO $ length responses `shouldBe` 2
