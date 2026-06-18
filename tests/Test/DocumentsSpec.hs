{-# LANGUAGE OverloadedStrings #-}

module Test.DocumentsSpec where

import TestsUtils.Common
import TestsUtils.Import

spec :: Spec
spec =
  describe "document API" $ do
    it "indexes, updates, gets, and then deletes the generated document" $
      withTestEnv $ do
        _ <- insertData
        _ <- updateData
        newTweet <- performBHRequest $ getDocument @Tweet testIndex (DocId "1")
        liftIO $ getSource newTweet `shouldBe` Just patchedTweet

    it "indexes, gets, and then deletes the generated document with a DocId containing a space" $
      withTestEnv $ do
        _ <- insertWithSpaceInId
        newTweet <- performBHRequest $ getDocument @Tweet testIndex (DocId "Hello World")
        liftIO $ getSource newTweet `shouldBe` Just exampleTweet

    it "produces a parseable result when looking up a bogus document" $
      withTestEnv $ do
        noTweet <- performBHRequest $ getDocument @Tweet testIndex (DocId "bogus")
        liftIO $ foundResult noTweet `shouldBe` Nothing

    it "can use optimistic concurrency control" $
      withTestEnv $ do
        let ev = ExternalDocVersion minBound
        let cfg = defaultIndexDocumentSettings {idsVersionControl = ExternalGT ev}
        resetIndex
        (res, _) <- insertData' cfg
        liftIO $ isCreated res `shouldBe` True
        insertedConflict <- tryEsError $ insertData' cfg
        case insertedConflict of
          Right (res', _) -> liftIO $ isVersionConflict res' `shouldBe` True
          Left e -> liftIO $ errorStatus e `shouldBe` Just 409

    it "can use predicates on the response" $
      withTestEnv $ do
        let ev = ExternalDocVersion minBound
        let cfg = defaultIndexDocumentSettings {idsVersionControl = ExternalGT ev}
        resetIndex
        (res, _) <- insertData' cfg
        liftIO $ isCreated res `shouldBe` True
        liftIO $ isSuccess res `shouldBe` True
        liftIO $ isVersionConflict res `shouldBe` False

        res' <- insertData'' cfg
        liftIO $ isCreated res' `shouldBe` False
        liftIO $ isSuccess res' `shouldBe` False
        liftIO $ isVersionConflict res' `shouldBe` True

    it "indexes two documents in a parent/child relationship and checks that the child exists" $
      withTestEnv $ do
        resetIndex
        _ <- performBHRequest $ putMapping @Value testIndex ConversationMapping

        let parentSettings = defaultIndexDocumentSettings {idsJoinRelation = Just (ParentDocument (FieldName "reply_join") (RelationName "message"))}
        let childSettings = defaultIndexDocumentSettings {idsJoinRelation = Just (ChildDocument (FieldName "reply_join") (RelationName "reply") (DocId "1"))}

        _ <- performBHRequest $ indexDocument testIndex parentSettings exampleTweet (DocId "1")
        _ <- performBHRequest $ indexDocument testIndex childSettings otherTweet (DocId "2")

        _ <- performBHRequest $ refreshIndex testIndex

        let query = QueryHasParentQuery $ HasParentQuery (RelationName "message") (MatchAllQuery Nothing) Nothing Nothing
        let search = mkSearch (Just query) Nothing

        response <- performBHRequest $ searchByIndex @Value testIndex search
        liftIO $ hitsTotal (searchHits response) `shouldBe` HitsTotal 1 HTR_EQ

    it "updates documents by query" $ withTestEnv $ do
      _ <- insertData
      _ <- insertOther
      _ <- insertExtra
      let query = (TermQuery (Term "user" "bitemyapp") Nothing)
          script =
            Script
              (Just (ScriptLanguage "painless"))
              (ScriptInline "ctx._source.age *= 2")
              Nothing
      _ <- performBHRequest $ updateByQuery @Value testIndex query (Just script)
      _ <- performBHRequest $ refreshIndex testIndex
      let search = mkSearch (Just query) Nothing
      parsed <- searchTweets search
      case parsed of
        Left e ->
          liftIO $ expectationFailure ("Expected tweets as search result but got: " <> show e)
        Right sr -> do
          let results =
                map (fmap age . hitSource) (hits (searchHits sr))
          liftIO $
            results `shouldBe` [Just $ age exampleTweet * 2, Just $ age tweetWithExtra * 2]

    describe "IndexDocumentSettings URI params" $ do
      it "op_type=create succeeds when the document does not exist yet" $
        withTestEnv $ do
          resetIndex
          let cfg = defaultIndexDocumentSettings {idsOpType = Just OpCreate}
          res <- performBHRequest $ indexDocument testIndex cfg exampleTweet (DocId "op-create-1")
          liftIO $ idxDocResult res `shouldBe` "created"

      it "op_type=create yields a 409 version-conflict on an existing doc" $
        withTestEnv $ do
          resetIndex
          let cfg = defaultIndexDocumentSettings {idsOpType = Just OpCreate}
          _ <- performBHRequest $ indexDocument testIndex cfg exampleTweet (DocId "op-create-2")
          secondAttempt <- tryEsError $ dispatch $ indexDocument testIndex cfg exampleTweet (DocId "op-create-2")
          case secondAttempt of
            Right resp ->
              liftIO $ isVersionConflict resp `shouldBe` True
            Left e ->
              liftIO $ errorStatus e `shouldBe` Just 409

      it "refresh=wait_for makes the doc searchable without an explicit refresh" $
        withTestEnv $ do
          resetIndex
          let cfg = defaultIndexDocumentSettings {idsRefresh = Just RefreshWaitFor}
          _ <- performBHRequest $ indexDocument testIndex cfg exampleTweet (DocId "wait-for-1")
          -- No refreshIndex call here — RefreshWaitFor should make the doc
          -- visible to the search below.
          let search = mkSearch (Just (TermQuery (Term "user" "bitemyapp") Nothing)) Nothing
          result <- searchTweets search
          case result of
            Left e ->
              liftIO $ expectationFailure ("Search failed after refresh=wait_for: " <> show e)
            Right sr ->
              liftIO $ hitsTotal (searchHits sr) `shouldBe` HitsTotal 1 HTR_EQ

      it "wait_for_active_shards=all succeeds on a single-shard index" $
        withTestEnv $ do
          resetIndex
          let cfg =
                defaultIndexDocumentSettings
                  { idsWaitForActiveShards = Just AllActiveShards
                  }
          res <- performBHRequest $ indexDocument testIndex cfg exampleTweet (DocId "wfas-1")
          liftIO $ idxDocResult res `shouldBe` "created"

      it "if_seq_no/if_primary_term rejects a stale sequence number with 409" $
        withTestEnv $ do
          resetIndex
          -- First write succeeds and gives us the current seq_no/primary_term.
          let createCfg = defaultIndexDocumentSettings {idsOpType = Just OpCreate}
          first' <- performBHRequest $ indexDocument testIndex createCfg exampleTweet (DocId "seqno-1")
          -- Now attempt a second write with a deliberately stale seq_no
          -- (offset by +1 from the actual one); the server must reject
          -- the write with HTTP 409.
          let staleSeqNo = fromIntegral (idxDocSeqNo first') + 1
              staleTerm = fromIntegral (idxDocPrimaryTerm first')
              staleCfg =
                defaultIndexDocumentSettings
                  { idsIfSeqNo = Just staleSeqNo,
                    idsIfPrimaryTerm = Just staleTerm
                  }
          conflict <- tryEsError $ dispatch $ indexDocument testIndex staleCfg exampleTweet (DocId "seqno-1")
          case conflict of
            Right resp ->
              liftIO $ isVersionConflict resp `shouldBe` True
            Left e ->
              liftIO $ errorStatus e `shouldBe` Just 409

      it "if_seq_no/if_primary_term accepts the current sequence number" $
        withTestEnv $ do
          resetIndex
          let createCfg = defaultIndexDocumentSettings {idsOpType = Just OpCreate}
          first' <- performBHRequest $ indexDocument testIndex createCfg exampleTweet (DocId "seqno-2")
          let currSeqNo = fromIntegral (idxDocSeqNo first')
              currTerm = fromIntegral (idxDocPrimaryTerm first')
              matchingCfg =
                defaultIndexDocumentSettings
                  { idsIfSeqNo = Just currSeqNo,
                    idsIfPrimaryTerm = Just currTerm
                  }
          res <- performBHRequest $ indexDocument testIndex matchingCfg exampleTweet (DocId "seqno-2")
          liftIO $ idxDocResult res `shouldBe` "updated"

      it "if_seq_no without if_primary_term is rejected by the server (not silently dropped)" $
        withTestEnv $ do
          resetIndex
          let halfSetCfg = defaultIndexDocumentSettings {idsIfSeqNo = Just 0}
          result <- tryEsError $ dispatch $ indexDocument testIndex halfSetCfg exampleTweet (DocId "seqno-half")
          case result of
            Right resp ->
              -- Server should reject the half-set request rather than
              -- silently indexing without OCC.
              liftIO $ isSuccess resp `shouldBe` False
            Left e ->
              liftIO $ errorStatus e `shouldBe` Just 400
