{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.ElasticSearch9.Requests
  ( module Reexport,
    knnSearch,
  )
where

import Data.Aeson
import Data.Aeson.Text (encodeToLazyText)
import qualified Data.Text.Lazy as TL
import Database.Bloodhound.Client.Cluster
import Database.Bloodhound.Common.Requests as Reexport
import Database.Bloodhound.Common.Types
import Database.Bloodhound.Internal.Utils.Requests
import Prelude hiding (filter, head)

-- | knnSearch executes a k-NN vector search request for Elasticsearch 9
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/knn-search.html>.
knnSearch ::
  (FromJSON a) =>
  IndexName ->
  KnnQuery ->
  Search ->
  BHRequest StatusDependant (ParsedEsResponse (SearchResult a))
knnSearch indexName knnQuery search =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode search)
  where
    endpoint = withQueries (mkEndpoint [unIndexName indexName, "_knn_search"]) [("index", Just knnJSON)]
    knnJSON = TL.toStrict $ encodeToLazyText knnQuery
