{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.RequestContentTypeSpec (spec) where

import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Vector qualified as V
import Database.Bloodhound.Client.Cluster qualified as BH
import Database.Bloodhound.Common.Requests qualified as R
import Database.Bloodhound.Common.Types qualified as T
import Network.HTTP.Client qualified as HTTP
import Test.Hspec

-- | The @Content-Type@ header and path 'mkHttpRequest' would send.
wire :: T.BHRequest c b -> IO (Maybe ByteString, ByteString)
wire request = do
  manager <- HTTP.newManager HTTP.defaultManagerSettings
  http <- BH.mkHttpRequest (BH.mkBHEnv (T.Server "http://localhost:9200") manager) request
  pure (lookup "Content-Type" (HTTP.requestHeaders http), HTTP.path http)

spec :: Spec
spec = describe "Request Content-Type" $ do
  let index = either (error . show) id (T.mkIndexName "library")
      search = R.mkSearch (Just (T.MatchAllQuery Nothing)) Nothing
      item = T.MultiSearchItem Nothing Nothing Nothing Nothing Nothing search
      template =
        R.mkSearchTemplate
          (Right (T.SearchTemplateSource "{\"query\":{\"match_all\":{}}}"))
          (T.TemplateQueryKeyValuePairs mempty)
      templateItem = T.MultiSearchTemplateItem Nothing Nothing Nothing Nothing Nothing template
  it "sends application/x-ndjson to the bulk endpoint" $
    wire (R.bulkWith @T.StatusDependant T.defaultBulkSettings (V.singleton (T.BulkDelete index (T.DocId "1") [])))
      `shouldReturn` (Just "application/x-ndjson", "/_bulk")
  it "sends application/x-ndjson to the multi-search endpoints" $ do
    wire (R.multiSearchWith @Value T.defaultSearchOptions (item :| []))
      `shouldReturn` (Just "application/x-ndjson", "/_msearch")
    wire (R.multiSearchByIndexWith @Value T.defaultSearchOptions index (search :| []))
      `shouldReturn` (Just "application/x-ndjson", "/library/_msearch")
    wire (R.multiSearchTemplateWith @Value T.defaultSearchOptions (templateItem :| []))
      `shouldReturn` (Just "application/x-ndjson", "/_msearch/template")
    wire (R.multiSearchTemplateByIndexWith @Value T.defaultSearchOptions index (template :| []))
      `shouldReturn` (Just "application/x-ndjson", "/library/_msearch/template")
    wire (R.fleetMultiSearchWith @Value index T.defaultFleetSearchOptions (item :| []))
      `shouldReturn` (Just "application/x-ndjson", "/library/_fleet/_fleet_msearch")
  it "keeps application/json when the body is one JSON object" $
    wire (R.getDocumentsWith @Value T.defaultMultiGetOptions index [T.DocId "1"])
      `shouldReturn` (Just "application/json", "/library/_mget")
