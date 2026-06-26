{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Test.XpackUsageSpec (spec) where

import Data.Aeson.Key qualified as AK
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

-- | A trimmed slice of the live ES 7.17.25 @_xpack/usage@ response
-- (basic license, 2026-06-26). Two features with divergent shapes
-- (@data_tiers@ carries per-tier shard counts; @graph@ is
-- @available: false@ on basic) plus the common @{available, enabled}@
-- envelope.
sampleResponseBytes :: LBS.ByteString
sampleResponseBytes =
  "{\"data_tiers\":{\"available\":true,\"enabled\":true,\
  \\"data_warm\":{\"node_count\":1,\"index_count\":0,\"total_shard_count\":0}},\
  \\"graph\":{\"available\":false,\"enabled\":true},\
  \\"ml\":{\"available\":false,\"enabled\":true,\"node_count\":0}}"

spec :: Spec
spec = do
  -- ------------------------------------------------------------------ --
  -- Pure JSON decoder tests (no ES required).                          --
  -- ------------------------------------------------------------------ --
  describe "XpackUsageResponse JSON parsing" $ do
    it "decodes each top-level key as an XpackFeatureUsage envelope" $ do
      let Just (r :: ES7Types.XpackUsageResponse) = decode sampleResponseBytes
          features = ES7Types.xurFeatures r
      KM.size features `shouldBe` 3
      case KM.lookup (AK.fromString "data_tiers") features of
        Just f -> do
          ES7Types.xfuAvailable f `shouldBe` True
          ES7Types.xfuEnabled f `shouldBe` True
          -- xfuRaw preserves the per-feature nested object.
          case ES7Types.xfuRaw f of
            Object o -> KM.lookup (AK.fromString "data_warm") o `shouldSatisfy` isJust
            _ -> expectationFailure "expected xfuRaw to be an Object"
        Nothing -> expectationFailure "expected data_tiers entry"
      case KM.lookup (AK.fromString "graph") features of
        Just f -> ES7Types.xfuAvailable f `shouldBe` False
        Nothing -> expectationFailure "expected graph entry"

    it "round-trips via ToJSON/FromJSON" $ do
      let Just (original :: ES7Types.XpackUsageResponse) = decode sampleResponseBytes
          reDecoded = decode (encode original) :: Maybe ES7Types.XpackUsageResponse
      -- xfuRaw is preserved byte-for-byte, so the whole response is
      -- a round-trip identity.
      Just original `shouldBe` reDecoded

  -- ------------------------------------------------------------------ --
  -- Optics.                                                            --
  -- ------------------------------------------------------------------ --
  describe "XpackFeatureUsage lenses" $ do
    it "xfuAvailableLens is a lawful get/set" $ do
      let raw = object ["available" .= False, "enabled" .= True]
          f =
            ES7Types.XpackFeatureUsage
              { ES7Types.xfuAvailable = False,
                ES7Types.xfuEnabled = True,
                ES7Types.xfuRaw = raw
              }
          f' = set ES7Types.xfuAvailableLens True f
      view ES7Types.xfuAvailableLens f' `shouldBe` True

  -- ------------------------------------------------------------------ --
  -- Options rendering.                                                 --
  -- ------------------------------------------------------------------ --
  describe "XpackUsageOptions URI param rendering" $ do
    it "defaultXpackUsageOptions emits no query string" $
      ES7Types.xpackUsageOptionsParams ES7Types.defaultXpackUsageOptions
        `shouldBe` []

    it "renders master_timeout when set" $ do
      let opts = ES7Types.defaultXpackUsageOptions {ES7Types.xuoMasterTimeout = Just "30s"}
      ES7Types.xpackUsageOptionsParams opts
        `shouldBe` [("master_timeout", Just "30s")]

  -- ------------------------------------------------------------------ --
  -- Endpoint shape (BHRequest, no ES required).                        --
  -- ------------------------------------------------------------------ --
  describe "xpackUsage endpoint shape" $ do
    it "GETs /_xpack/usage with no query string by default" $ do
      let req = Requests.xpackUsage
      bhRequestMethod req `shouldBe` "GET"
      getRawEndpoint (bhRequestEndpoint req)
        `shouldBe` ["_xpack", "usage"]
      getRawEndpointQueries (bhRequestEndpoint req)
        `shouldBe` []

    it "sends no body" $
      bhRequestBody Requests.xpackUsage `shouldBe` Nothing

  -- ------------------------------------------------------------------ --
  -- Live integration (ES 7.17.25 only).                                --
  -- ------------------------------------------------------------------ --
  describe "xpackUsage endpoint" $
    backendSpecific [ElasticSearch7] $ do
      it "returns the data_tiers envelope with available=true on basic" $
        withTestEnv $ do
          r <- ClientES7.xpackUsage
          liftIO $ do
            let features = ES7Types.xurFeatures r
            case KM.lookup (AK.fromString "data_tiers") features of
              Just f -> ES7Types.xfuAvailable f `shouldBe` True
              Nothing -> expectationFailure "expected data_tiers feature"

      it "reports graph as available=false on basic license" $
        withTestEnv $ do
          r <- ClientES7.xpackUsage
          liftIO $ do
            let features = ES7Types.xurFeatures r
            case KM.lookup (AK.fromString "graph") features of
              Just f -> ES7Types.xfuAvailable f `shouldBe` False
              Nothing -> expectationFailure "expected graph feature"
