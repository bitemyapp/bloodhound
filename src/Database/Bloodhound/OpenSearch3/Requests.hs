{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.OpenSearch3.Requests
  ( module Reexport,
    deleteISMPolicy,
    addISMPolicy,
    openPointInTime,
    closePointInTime,
    neuralSearch,
    knnSearch,
    putISMPolicy,
  )
where

import Data.Aeson
import qualified Data.Text as T
import Database.Bloodhound.Client.Cluster
import Database.Bloodhound.Common.Requests as Reexport
import Database.Bloodhound.Common.Types
import Database.Bloodhound.Internal.Utils.Requests
import Database.Bloodhound.Internal.Versions.Common.Types.KeepAlive
import Database.Bloodhound.OpenSearch3.Types
import Prelude hiding (filter, head)

-- | 'openPointInTime' opens a point in time for an index given an 'IndexName',
-- using the supplied 'KeepAlive' duration (e.g. @keepAliveMinutes 1@).
--
-- For more information see
-- <https://opensearch.org/docs/latest/search-plugins/point-in-time/>.
openPointInTime ::
  IndexName ->
  KeepAlive ->
  BHRequest StatusDependant (ParsedEsResponse OpenPointInTimeResponse)
openPointInTime indexName keepAlive =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint emptyBody
  where
    endpoint =
      [unIndexName indexName, "_search", "point_in_time"]
        `withQueries` [("keep_alive", Just (keepAliveToText keepAlive))]

-- | 'closePointInTime' closes a point in time given a 'ClosePointInTime'.
--
-- For more information see
-- <https://opensearch.org/docs/latest/search-plugins/point-in-time/>.
closePointInTime ::
  ClosePointInTime ->
  BHRequest StatusDependant (ParsedEsResponse ClosePointInTimeResponse)
closePointInTime q = do
  withBHResponseParsedEsResponse $ deleteWithBody @StatusDependant ["_search", "point_in_time"] (encode q)

-- | 'neuralSearch' executes a neural search request.
--
-- For more information see
-- <https://opensearch.org/docs/latest/search-plugins/neural-search/>.
neuralSearch ::
  (FromJSON a) =>
  [IndexName] ->
  Search ->
  BHRequest StatusDependant (ParsedEsResponse (SearchResult a))
neuralSearch indices search =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode search)
  where
    baseEndpoint = mkEndpoint ["_plugins", "_neural", "search"]
    endpoint =
      if null indices
        then baseEndpoint
        else withQueries baseEndpoint [("index", Just $ T.intercalate "," $ map unIndexName indices)]

-- | 'knnSearch' executes a k-NN vector search against a single index for
-- OpenSearch 3+.
--
-- OpenSearch does not expose a @\/{index}\/_knn_search@ endpoint (that path is
-- Elasticsearch-specific and was never wired up correctly here before). kNN
-- search in OpenSearch uses the standard @POST \/{index}\/_search@ body with
-- the kNN clause nested inside @query@ as @\"query\": {\"knn\": {<field>: {...}}}@.
-- This function injects the supplied 'OpenSearchKnnQuery' via 'Search.osKnnBody'
-- (which 'Search.toJSON' renders at the @query@ slot) and POSTs to @\/_search@.
--
-- For more information see
-- <https://docs.opensearch.org/latest/search-plugins/knn/search/>.
knnSearch ::
  (FromJSON a) =>
  IndexName ->
  OpenSearchKnnQuery ->
  Search ->
  BHRequest StatusDependant (SearchResult a)
knnSearch indexName osknnQuery search =
  post @StatusDependant endpoint (encode searchWithKnn)
  where
    endpoint = mkEndpoint [unIndexName indexName, "_search"]
    searchWithKnn = search {osKnnBody = Just osknnQuery}

-- | 'putISMPolicy' creates or updates an ISM policy.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/#create-policy>
putISMPolicy ::
  PolicyId ->
  ISMPolicy ->
  BHRequest StatusDependant (ParsedEsResponse PutISMPolicyResponse)
putISMPolicy policyId policy =
  withBHResponseParsedEsResponse $
    put @StatusDependant (mkEndpoint ["_plugins", "_ism", "policies", unPolicyId policyId]) (encode policy)

-- | 'addISMPolicy' applies an existing ISM policy to one or more indices.
-- The @policy_id@ in the body identifies the policy to attach. Indices that
-- already have a policy attached (or reject the operation for other reasons)
-- appear in the @failed_indices@ field of the response.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/#add-policy>
addISMPolicy ::
  PolicyId ->
  IndexName ->
  BHRequest StatusDependant (ParsedEsResponse AddISMPolicyResponse)
addISMPolicy policyId indexName =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode body)
  where
    endpoint = mkEndpoint ["_plugins", "_ism", "add", unIndexName indexName]
    body = object ["policy_id" .= unPolicyId policyId]

-- | 'deleteISMPolicy' deletes an ISM policy by id.
-- OpenSearch stores policies as documents in @.opendistro-ism-config@, so the
-- response is the standard document-delete envelope (parsed here as
-- 'IndexedDocument'), not an 'Acknowledged' ack.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/#delete-policy>
deleteISMPolicy ::
  PolicyId ->
  BHRequest StatusDependant (ParsedEsResponse IndexedDocument)
deleteISMPolicy policyId =
  withBHResponseParsedEsResponse $
    delete @StatusDependant (mkEndpoint ["_plugins", "_ism", "policies", unPolicyId policyId])
