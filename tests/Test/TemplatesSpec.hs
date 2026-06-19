{-# LANGUAGE OverloadedStrings #-}

module Test.TemplatesSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.List as L
import qualified Data.Text as T
import TestsUtils.Common
import TestsUtils.Import

spec :: Spec
spec = do
  describe "template API" $ do
    it "can create a template" $
      withTestEnv $ do
        let idxTpl = IndexTemplate [IndexPattern "tweet-*"] (Just (IndexSettings (ShardCount 1) (ReplicaCount 1) defaultIndexMappingsLimits)) (toJSON TweetMapping)
        resp <- performBHRequest $ putTemplate idxTpl (TemplateName "tweet-tpl")
        liftIO $ resp `shouldBe` Acknowledged True

    it "can detect if a template exists" $
      withTestEnv $ do
        exists <- performBHRequest $ templateExists (TemplateName "tweet-tpl")
        liftIO $ exists `shouldBe` True

    it "can delete a template" $
      withTestEnv $ do
        resp <- performBHRequest $ deleteTemplate (TemplateName "tweet-tpl")
        liftIO $ resp `shouldBe` Acknowledged True

    it "can detect if a template doesn't exist" $
      withTestEnv $ do
        exists <- performBHRequest $ templateExists (TemplateName "tweet-tpl")
        liftIO $ exists `shouldBe` False

  -- ------------------------------------------------------------------ --
  -- Composable index templates (PUT /_index_template/{name}).           --
  -- ------------------------------------------------------------------ --
  describe "composable index template API" $ do
    let content =
          ComposableTemplateContent
            { -- The composable template's @settings@ field is flat
              -- (@number_of_shards@ lives directly under @settings@),
              -- /not/ the wrapped @{"settings":{"index":{...}}}@ shape
              -- produced by 'IndexSettings'\'s 'ToJSON'. Pass a flat
              -- object here.
              ctcSettings =
                Just
                  ( Aeson.object
                      [ "number_of_shards" Aeson..= (1 :: Int),
                        "number_of_replicas" Aeson..= (1 :: Int)
                      ]
                  ),
              ctcMappings = Just (toJSON TweetMapping),
              ctcAliases = Nothing
            }
        tpl =
          ComposableTemplate
            { ctIndexPatterns = [IndexPattern "composable-tweet-*"],
              ctTemplate = Just content,
              ctPriority = Just 100,
              ctVersion = Nothing,
              ctComposedOf = Nothing,
              ctAllowAutoCreate = Nothing
            }
        name = TemplateName "bh-composable-tpl"

    it "putIndexTemplate returns Acknowledged True" $
      withTestEnv $ do
        resp <- performBHRequest $ putIndexTemplate name tpl
        liftIO $ resp `shouldBe` Acknowledged True

    it "putIndexTemplate is idempotent (re-PUT succeeds)" $
      withTestEnv $ do
        resp <- performBHRequest $ putIndexTemplate name tpl
        liftIO $ resp `shouldBe` Acknowledged True

    it "putIndexTemplateWith create=true fails when the template already exists" $
      withTestEnv $ do
        -- Ensure the template exists (idempotent upsert).
        _ <- performBHRequest $ putIndexTemplate name tpl
        -- create=true must refuse to overwrite an existing template.
        result <-
          tryPerformBHRequest $
            putIndexTemplateWith name tpl defaultComposableTemplateOptions {ctoCreate = Just True}
        liftIO $ case result of
          Left _ -> return ()
          Right _ -> expectationFailure "expected create=true to fail but the PUT succeeded"

  -- ------------------------------------------------------------------ --
  -- composableTemplateOptionsParams: pure URI rendering (no ES needed)  --
  -- ------------------------------------------------------------------ --
  describe "composableTemplateOptionsParams URI rendering" $ do
    let normalize :: [(T.Text, Maybe T.Text)] -> [(T.Text, Maybe T.Text)]
        normalize = L.sort

    it "defaultComposableTemplateOptions emits no params" $
      composableTemplateOptionsParams defaultComposableTemplateOptions
        `shouldBe` []

    it "renders create as lowercase true/false" $ do
      let opts = defaultComposableTemplateOptions {ctoCreate = Just True}
      composableTemplateOptionsParams opts `shouldBe` [("create", Just "true")]
      let opts' = defaultComposableTemplateOptions {ctoCreate = Just False}
      composableTemplateOptionsParams opts' `shouldBe` [("create", Just "false")]

    it "renders master_timeout as <n><suffix>" $ do
      let opts = defaultComposableTemplateOptions {ctoMasterTimeout = Just (TimeUnitSeconds, 30)}
      composableTemplateOptionsParams opts `shouldBe` [("master_timeout", Just "30s")]

    it "renders cause as the raw text" $ do
      let opts = defaultComposableTemplateOptions {ctoCause = Just "reload"}
      composableTemplateOptionsParams opts `shouldBe` [("cause", Just "reload")]

    it "emits every param together when all are set" $ do
      let opts =
            defaultComposableTemplateOptions
              { ctoCreate = Just True,
                ctoMasterTimeout = Just (TimeUnitMilliseconds, 500),
                ctoCause = Just "reload"
              }
      normalize (composableTemplateOptionsParams opts)
        `shouldBe` [ ("cause", Just "reload"),
                     ("create", Just "true"),
                     ("master_timeout", Just "500ms")
                   ]

  -- ------------------------------------------------------------------ --
  -- ComposableTemplate JSON: pure, no ES required.                      --
  -- Locks in conditional emission of optional fields (absent when       --
  -- Nothing) and required index_patterns.                               --
  -- ------------------------------------------------------------------ --
  describe "ComposableTemplate JSON" $ do
    let decodeAsObject :: Aeson.Value -> Maybe Aeson.Object
        decodeAsObject (Aeson.Object o) = Just o
        decodeAsObject _ = Nothing
        minimalCt =
          ComposableTemplate
            { ctIndexPatterns = [IndexPattern "log-*"],
              ctTemplate = Nothing,
              ctPriority = Nothing,
              ctVersion = Nothing,
              ctComposedOf = Nothing,
              ctAllowAutoCreate = Nothing
            }

    it "emits only index_patterns when everything else is Nothing" $ do
      let encoded = Aeson.encode minimalCt
          wireObject = Aeson.decode' encoded >>= decodeAsObject
      wireObject `shouldSatisfy` maybe False ((== 1) . length . AKM.keys)
      wireObject `shouldSatisfy` maybe False (AKM.member "index_patterns")

    it "roundtrips a fully-populated template" $ do
      let fullContent =
            ComposableTemplateContent
              { ctcSettings = Just (Aeson.object ["index.refresh_interval" Aeson..= ("1s" :: T.Text)]),
                ctcMappings = Just (toJSON TweetMapping),
                ctcAliases = Just (AKM.singleton "live" (Aeson.object []))
              }
          ct =
            ComposableTemplate
              { ctIndexPatterns = [IndexPattern "tweet-*"],
                ctTemplate = Just fullContent,
                ctPriority = Just 100,
                ctVersion = Just 3,
                ctComposedOf = Just [TemplateName "ct-base"],
                ctAllowAutoCreate = Just True
              }
          encoded = Aeson.encode ct
          decoded = Aeson.decode' encoded :: Maybe ComposableTemplate
      decoded `shouldBe` Just ct

    it "roundtrips the minimal template (optional fields absent on the wire)" $ do
      let encoded = Aeson.encode minimalCt
          decoded = Aeson.decode' encoded :: Maybe ComposableTemplate
      decoded `shouldBe` Just minimalCt
      let wireObject = Aeson.decode' encoded >>= decodeAsObject
      wireObject `shouldSatisfy` maybe False (not . AKM.member "template")
      wireObject `shouldSatisfy` maybe False (not . AKM.member "priority")
