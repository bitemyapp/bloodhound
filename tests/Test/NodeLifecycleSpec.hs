{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Test.NodeLifecycleSpec (spec) where

import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.List (sort)
import Database.Bloodhound.Client.Cluster (BackendType (..))
import Database.Bloodhound.ElasticSearch7.Client qualified as ClientES7
import Database.Bloodhound.ElasticSearch7.Requests qualified as Requests
import Database.Bloodhound.ElasticSearch7.Types qualified as ES7Types
import Optics (set, view)
import TestsUtils.Common
import TestsUtils.Import

-- | Stable ordering for equality.
normalize :: [(Text, Maybe Text)] -> [(Text, Maybe Text)]
normalize = sort

-- | Real ES 7.17.25 response captured live (basic license, 2026-06-26).
-- On basic license the @nodes@ map is empty: the endpoint returns 200
-- but exposes no per-node state. The typed @cluster_name@ field is
-- present, the per-node inner shape is not — see the
-- "NodeLifecycleInfo" module header for the implications.
sampleEmptyNodesResponse :: LBS.ByteString
sampleEmptyNodesResponse =
  "{\"_nodes\":{\"total\":0,\"successful\":0,\"failed\":0},\
  \\"cluster_name\":\"docker-cluster\",\
  \\"nodes\":{}}"

spec :: Spec
spec = do
  -- ------------------------------------------------------------------ --
  -- Pure JSON decoder tests (no ES required).                          --
  -- ------------------------------------------------------------------ --
  describe "NodeLifecycleResponse JSON parsing" $ do
    it "parses the basic-license empty-nodes response" $ do
      let Just (r :: ES7Types.NodeLifecycleResponse) = decode sampleEmptyNodesResponse
      ES7Types.nlrClusterName r `shouldBe` Just "docker-cluster"
      ES7Types.nlrNodes r `shouldBe` KM.empty

    it "round-trips via ToJSON/FromJSON" $ do
      let Just (original :: ES7Types.NodeLifecycleResponse) = decode sampleEmptyNodesResponse
          reDecoded = decode (encode original) :: Maybe ES7Types.NodeLifecycleResponse
      Just original `shouldBe` reDecoded

    it "tolerates a missing nodes field (defaults to empty)" $ do
      let Just (r :: ES7Types.NodeLifecycleResponse) =
            decode "{\"cluster_name\":\"c\"}"
      ES7Types.nlrClusterName r `shouldBe` Just "c"
      ES7Types.nlrNodes r `shouldBe` KM.empty

  -- ------------------------------------------------------------------ --
  -- Optics.                                                            --
  -- ------------------------------------------------------------------ --
  describe "NodeLifecycle lenses" $ do
    it "nlrClusterNameLens is a lawful get/set" $ do
      let r =
            ES7Types.NodeLifecycleResponse
              { ES7Types.nlrClusterName = Nothing,
                ES7Types.nlrNodes = KM.empty
              }
          r' = set ES7Types.nlrClusterNameLens (Just "c") r
      view ES7Types.nlrClusterNameLens r' `shouldBe` Just "c"

  -- ------------------------------------------------------------------ --
  -- Options rendering.                                                 --
  -- ------------------------------------------------------------------ --
  describe "NodeLifecycleOptions URI param rendering" $ do
    it "defaultNodeLifecycleOptions emits no query string" $
      ES7Types.nodeLifecycleOptionsParams ES7Types.defaultNodeLifecycleOptions
        `shouldBe` []

    it "renders timeout + master_timeout when set" $ do
      let opts =
            ES7Types.defaultNodeLifecycleOptions
              { ES7Types.nloTimeout = Just "5s",
                ES7Types.nloMasterTimeout = Just "30s"
              }
      normalize (ES7Types.nodeLifecycleOptionsParams opts)
        `shouldBe` [ ("master_timeout", Just "30s"),
                     ("timeout", Just "5s")
                   ]

  -- ------------------------------------------------------------------ --
  -- Endpoint shape (BHRequest, no ES required).                        --
  -- ------------------------------------------------------------------ --
  describe "nodeLifecycle endpoint shape" $ do
    it "GETs /_nodes/lifecycle with no query string by default" $ do
      let req = Requests.nodeLifecycle
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_nodes", "lifecycle"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` []

    it "sends no body" $
      bhRequestBody Requests.nodeLifecycle `shouldBe` Nothing

  -- ------------------------------------------------------------------ --
  -- Live integration (ES 7.17.25 only). Basic license returns an empty
  -- nodes map — verify the call succeeds without raising an EsError.
  -- ------------------------------------------------------------------ --
  describe "nodeLifecycle endpoint" $
    backendSpecific [ElasticSearch7] $ do
      it "returns 200 with an empty nodes map on basic license" $
        withTestEnv $ do
          r <- ClientES7.nodeLifecycle
          liftIO $ do
            ES7Types.nlrNodes r `shouldBe` KM.empty
            ES7Types.nlrClusterName r `shouldSatisfy` isJust
