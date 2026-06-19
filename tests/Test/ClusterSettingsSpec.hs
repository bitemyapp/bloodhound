{-# LANGUAGE OverloadedStrings #-}

module Test.ClusterSettingsSpec where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.HashMap.Strict as HM
import qualified Data.List as L
import qualified Data.Text as T
import qualified Database.Bloodhound.Common.Client as Client
import TestsUtils.Common
import TestsUtils.Import

spec :: Spec
spec = do
  describe "cluster settings API" $ do
    it "getClusterSettings decodes persistent and transient maps" $
      withTestEnv $ do
        settings <- Client.getClusterSettings
        -- Persistent and transient are always present in the response
        -- (they may be empty on a fresh cluster, but the keys exist).
        -- Defaults absent because include_defaults was not sent.
        liftIO $ clusterSettingsDefaults settings `shouldBe` Nothing

    it "getClusterSettingsWith defaultClusterSettingsOptions matches the bare call" $
      withTestEnv $ do
        bare <- Client.getClusterSettings
        withOpts <- Client.getClusterSettingsWith defaultClusterSettingsOptions
        liftIO $ clusterSettingsPersistent bare `shouldBe` clusterSettingsPersistent withOpts
        liftIO $ clusterSettingsTransient bare `shouldBe` clusterSettingsTransient withOpts
        -- Defaults are not requested in either call.
        liftIO $ clusterSettingsDefaults bare `shouldBe` Nothing
        liftIO $ clusterSettingsDefaults withOpts `shouldBe` Nothing

    it "getClusterSettingsWith include_defaults=True populates the defaults layer" $
      withTestEnv $ do
        let opts = defaultClusterSettingsOptions {csoIncludeDefaults = Just True}
        settings <- Client.getClusterSettingsWith opts
        -- ES always ships a large built-in defaults map.
        liftIO $ clusterSettingsDefaults settings `shouldSatisfy` isJust
        liftIO $
          clusterSettingsDefaults settings
            `shouldSatisfy` maybe False (not . null)

    it "getClusterSettingsWith flat_settings=True still decodes" $
      withTestEnv $ do
        let opts = defaultClusterSettingsOptions {csoFlatSettings = Just True}
        settings <- Client.getClusterSettingsWith opts
        -- With flat_settings the keys are dotted strings, but the
        -- outer shape (persistent + transient) is unchanged.
        liftIO $ clusterSettingsDefaults settings `shouldBe` Nothing

    it "getClusterSettingsWith include_defaults+flat_settings=True populates flat defaults" $
      withTestEnv $ do
        let opts =
              defaultClusterSettingsOptions
                { csoIncludeDefaults = Just True,
                  csoFlatSettings = Just True
                }
        settings <- Client.getClusterSettingsWith opts
        liftIO $
          clusterSettingsDefaults settings
            `shouldSatisfy` maybe False (not . null)

  -- ------------------------------------------------------------------ --
  -- clusterSettingsOptionsParams: pure URI rendering (no ES required)   --
  -- ------------------------------------------------------------------ --
  describe "clusterSettingsOptionsParams URI rendering" $ do
    let normalize :: [(T.Text, Maybe T.Text)] -> [(T.Text, Maybe T.Text)]
        normalize = L.sort

    it "defaultClusterSettingsOptions emits no params" $
      clusterSettingsOptionsParams defaultClusterSettingsOptions
        `shouldBe` []

    it "renders flat_settings as lowercase true/false" $ do
      let opts = defaultClusterSettingsOptions {csoFlatSettings = Just True}
      clusterSettingsOptionsParams opts `shouldBe` [("flat_settings", Just "true")]
      let opts' = defaultClusterSettingsOptions {csoFlatSettings = Just False}
      clusterSettingsOptionsParams opts' `shouldBe` [("flat_settings", Just "false")]

    it "renders include_defaults as lowercase true/false" $ do
      let opts = defaultClusterSettingsOptions {csoIncludeDefaults = Just True}
      clusterSettingsOptionsParams opts `shouldBe` [("include_defaults", Just "true")]

    it "renders master_timeout as <n><suffix>" $ do
      let opts = defaultClusterSettingsOptions {csoMasterTimeout = Just (TimeUnitSeconds, 30)}
      clusterSettingsOptionsParams opts `shouldBe` [("master_timeout", Just "30s")]

    it "emits every param together when all are set" $ do
      let opts =
            defaultClusterSettingsOptions
              { csoFlatSettings = Just True,
                csoMasterTimeout = Just (TimeUnitMilliseconds, 500),
                csoIncludeDefaults = Just False
              }
      normalize (clusterSettingsOptionsParams opts)
        `shouldBe` [ ("flat_settings", Just "true"),
                     ("include_defaults", Just "false"),
                     ("master_timeout", Just "500ms")
                   ]

  -- ------------------------------------------------------------------ --
  -- ClusterSettings JSON roundtrip: pure, no ES required.               --
  -- Locks in the conditional emission of the "defaults" key (only when  --
  -- Just) and the unconditional emission of persistent/transient.       --
  -- ------------------------------------------------------------------ --
  describe "ClusterSettings JSON roundtrip" $ do
    let singleton k v = HM.singleton k (Aeson.String v)
        decodeAsObject :: Aeson.Value -> Maybe Aeson.Object
        decodeAsObject (Aeson.Object o) = Just o
        decodeAsObject _ = Nothing

    it "roundtrips when defaults is Nothing (no defaults key emitted)" $ do
      let cs =
            ClusterSettings
              { clusterSettingsPersistent = singleton "cluster.routing.allocation.enable" "all",
                clusterSettingsTransient = HM.empty,
                clusterSettingsDefaults = Nothing
              }
          encoded = Aeson.encode cs
          decoded = Aeson.decode' encoded :: Maybe ClusterSettings
      decoded `shouldBe` Just cs
      -- Confirm the defaults key is genuinely absent from the wire form.
      let wireObject = Aeson.decode' encoded >>= decodeAsObject
      wireObject `shouldSatisfy` maybe False (not . AKM.member "defaults")

    it "roundtrips when defaults is Just (defaults key present, even if empty)" $ do
      let cs =
            ClusterSettings
              { clusterSettingsPersistent = HM.empty,
                clusterSettingsTransient = HM.empty,
                clusterSettingsDefaults = Just HM.empty
              }
          encoded = Aeson.encode cs
          decoded = Aeson.decode' encoded :: Maybe ClusterSettings
      decoded `shouldBe` Just cs
      let wireObject = Aeson.decode' encoded >>= decodeAsObject
      wireObject `shouldSatisfy` maybe False (AKM.member "defaults")

    it "decodes the minimal ES response shape" $ do
      let bytes = "{\"persistent\":{},\"transient\":{}}"
          decoded = Aeson.decode' bytes :: Maybe ClusterSettings
      decoded
        `shouldBe` Just
          ( ClusterSettings
              { clusterSettingsPersistent = HM.empty,
                clusterSettingsTransient = HM.empty,
                clusterSettingsDefaults = Nothing
              }
          )
