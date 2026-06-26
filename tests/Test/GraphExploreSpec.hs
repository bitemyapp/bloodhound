{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Test.GraphExploreSpec (spec) where

import Data.Aeson.Key qualified as AK
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.List (sort)
import Database.Bloodhound.ElasticSearch7.Requests qualified as Requests
import Database.Bloodhound.ElasticSearch7.Types qualified as ES7Types
import Optics (set, view)
import TestsUtils.Common
import TestsUtils.Import

-- | Stable ordering for equality.
normalize :: [(Text, Maybe Text)] -> [(Text, Maybe Text)]
normalize = sort

-- | Response fixture derived from the ES 7.17 docs
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/graph-explore-api.html>).
-- The basic-license cluster used elsewhere in this PR returns @403@
-- for graph explore, so the response shape is /not/ live-verified —
-- see "Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.GraphExplore"
-- for the implications.
sampleResponseBytes :: LBS.ByteString
sampleResponseBytes =
  "{\"vertices\":[{\"field\":\"user\",\"term\":\"alice\",\"weight\":42.0,\"depth\":0},\
  \{\"field\":\"user\",\"term\":\"bob\",\"weight\":10.5,\"depth\":1}],\
  \\"connections\":[{\"source\":{\"field\":\"user\",\"term\":\"alice\",\"depth\":0},\
  \\"target\":{\"field\":\"user\",\"term\":\"bob\",\"depth\":1},\
  \\"weight\":3.0,\"doc_count\":7,\"vertices\":[]}],\
  \\"fields\":{\"user\":[\"alice\",\"bob\"]},\
  \\"_shards\":{\"total\":1,\"successful\":1,\"skipped\":0,\"failed\":0}}"

spec :: Spec
spec = do
  -- ------------------------------------------------------------------ --
  -- Pure JSON decoder tests (no ES required).                          --
  -- ------------------------------------------------------------------ --
  describe "GraphExploreResponse JSON parsing" $ do
    it "decodes the documented response shape" $ do
      let Just (r :: ES7Types.GraphExploreResponse) = decode sampleResponseBytes
      ES7Types.gerVertices r `shouldSatisfy` (\v -> length v == 2)
      case ES7Types.gerVertices r of
        (v1 : _) -> do
          ES7Types.gvField v1 `shouldBe` "user"
          ES7Types.gvTerm v1 `shouldBe` "alice"
          ES7Types.gvWeight v1 `shouldBe` Just 42.0
        _ -> expectationFailure "expected at least one vertex"
      case ES7Types.gerConnections r of
        (c1 : _) -> do
          ES7Types.gvrTerm (ES7Types.gcSource c1) `shouldBe` "alice"
          ES7Types.gvrTerm (ES7Types.gcTarget c1) `shouldBe` "bob"
          ES7Types.gcDocCount c1 `shouldBe` Just 7
        _ -> expectationFailure "expected at least one connection"
      case KM.lookup (AK.fromString "user") (ES7Types.gerFields r) of
        Just terms -> terms `shouldBe` ["alice", "bob"]
        Nothing -> expectationFailure "expected user field"
      ES7Types.gerShards r `shouldSatisfy` isJust

    it "round-trips via ToJSON/FromJSON" $ do
      let Just (original :: ES7Types.GraphExploreResponse) = decode sampleResponseBytes
          reDecoded = decode (encode original) :: Maybe ES7Types.GraphExploreResponse
      Just original `shouldBe` reDecoded

    it "tolerates a response with only an empty vertices array" $ do
      let Just (r :: ES7Types.GraphExploreResponse) =
            decode "{\"vertices\":[],\"connections\":[]}"
      ES7Types.gerVertices r `shouldBe` []
      ES7Types.gerConnections r `shouldBe` []

  -- ------------------------------------------------------------------ --
  -- Request body encoding.                                             --
  -- ------------------------------------------------------------------ --
  describe "GraphExploreRequest body encoding" $ do
    it "defaultGraphExploreRequest emits query + vertices" $ do
      let req = ES7Types.defaultGraphExploreRequest (MatchAllQuery Nothing) "user"
          Object o = toJSON req
      KM.lookup (AK.fromString "query") o `shouldSatisfy` isJust
      case KM.lookup (AK.fromString "vertices") o of
        Just (Array vs) -> length vs `shouldBe` 1
        _ -> expectationFailure "expected singleton vertices array"

    it "omits connections/controls when not set" $ do
      let req = ES7Types.defaultGraphExploreRequest (MatchAllQuery Nothing) "user"
          Object o = toJSON req
      KM.member (AK.fromString "connections") o `shouldBe` False
      KM.member (AK.fromString "controls") o `shouldBe` False

  -- ------------------------------------------------------------------ --
  -- Optics.                                                            --
  -- ------------------------------------------------------------------ --
  describe "GraphExplore lenses" $ do
    it "gvTermLens is a lawful get/set" $ do
      let v =
            ES7Types.GraphVertex
              { ES7Types.gvField = "user",
                ES7Types.gvTerm = "alice",
                ES7Types.gvWeight = Nothing,
                ES7Types.gvDepth = Nothing
              }
          v' = set ES7Types.gvTermLens "bob" v
      view ES7Types.gvTermLens v' `shouldBe` "bob"

  -- ------------------------------------------------------------------ --
  -- Options rendering.                                                 --
  -- ------------------------------------------------------------------ --
  describe "GraphExploreOptions URI param rendering" $ do
    it "defaultGraphExploreOptions emits no query string" $
      ES7Types.graphExploreOptionsParams ES7Types.defaultGraphExploreOptions
        `shouldBe` []

    it "renders routing + timeout when set" $ do
      let opts =
            ES7Types.defaultGraphExploreOptions
              { ES7Types.geoRouting = Just "1",
                ES7Types.geoTimeout = Just "5s"
              }
      normalize (ES7Types.graphExploreOptionsParams opts)
        `shouldBe` [ ("routing", Just "1"),
                     ("timeout", Just "5s")
                   ]

  -- ------------------------------------------------------------------ --
  -- Endpoint shape (BHRequest, no ES required).                        --
  -- ------------------------------------------------------------------ --
  describe "graphExplore endpoint shape" $ do
    let idx = [qqIndexName|logs|]
        reqBody = ES7Types.defaultGraphExploreRequest (MatchAllQuery Nothing) "user"

    it "POSTs /{index}/_graph/explore with no query string by default" $ do
      let req = Requests.graphExplore idx reqBody
      bhRequestMethod req `shouldBe` "POST"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["logs", "_graph", "explore"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` []

    it "sends a JSON-encoded body" $ do
      let req = Requests.graphExplore idx reqBody
      bhRequestBody req `shouldSatisfy` isJust

    it "forwards routing via the With variant" $ do
      let opts = ES7Types.defaultGraphExploreOptions {ES7Types.geoRouting = Just "1"}
          req = Requests.graphExploreWith opts idx reqBody
      lookup "routing" (getRawEndpointQueries (bhRequestEndpoint req))
        `shouldBe` Just (Just "1")
