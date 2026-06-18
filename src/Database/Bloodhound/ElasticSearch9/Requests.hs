{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.ElasticSearch9.Requests
  ( module Reexport,
    knnSearch,
  )
where

import Data.Aeson
import Database.Bloodhound.Client.Cluster
import Database.Bloodhound.Common.Requests as Reexport
import Database.Bloodhound.Common.Types
import Database.Bloodhound.Internal.Utils.Requests
import Prelude hiding (filter, head)

-- | knnSearch executes a k-NN vector search request for Elasticsearch 9.
--
-- ES9 (like ES8) has no standalone @\/{index}\/_knn_search@ endpoint: kNN
-- is a top-level @\"knn\"@ clause in a standard @POST \/{index}\/_search@
-- body. This function injects the supplied 'KnnQuery' as a single-element
-- @\"knn\"@ array on the body of the given 'Search' and POSTs it to
-- @\/{index}\/_search@.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/knn-search.html>.
knnSearch ::
  (FromJSON a) =>
  IndexName ->
  KnnQuery ->
  Search ->
  BHRequest StatusDependant (SearchResult a)
knnSearch indexName knnQuery search =
  post @StatusDependant endpoint (encode searchWithKnn)
  where
    endpoint = mkEndpoint [unIndexName indexName, "_search"]
    searchWithKnn = search {knnBody = Just [knnQuery]}
