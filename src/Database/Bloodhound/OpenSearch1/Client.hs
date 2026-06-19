{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.OpenSearch1.Client
  ( module Reexport,
    deleteISMPolicy,
    addISMPolicy,
    putISMPolicy,
  )
where

import Database.Bloodhound.Client.Cluster as Cluster
import Database.Bloodhound.Common.Client as Reexport
import qualified Database.Bloodhound.OpenSearch1.Requests as Requests
import Database.Bloodhound.OpenSearch1.Types

-- | 'putISMPolicy' creates or updates an ISM policy.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/#create-policy>
putISMPolicy ::
  (MonadBH m, WithBackend OpenSearch1 m) =>
  PolicyId ->
  ISMPolicy ->
  m (ParsedEsResponse PutISMPolicyResponse)
putISMPolicy policyId policy = performBHRequest $ Requests.putISMPolicy policyId policy

-- | 'addISMPolicy' applies an existing ISM policy to an index.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/#add-policy>
addISMPolicy ::
  (MonadBH m, WithBackend OpenSearch1 m) =>
  PolicyId ->
  IndexName ->
  m (ParsedEsResponse AddISMPolicyResponse)
addISMPolicy policyId indexName = performBHRequest $ Requests.addISMPolicy policyId indexName

-- | 'deleteISMPolicy' deletes an ISM policy by id.
-- OpenSearch stores policies as documents in @.opendistro-ism-config@, so the
-- response is the standard document-delete envelope (parsed here as
-- 'IndexedDocument'), not an 'Acknowledged' ack.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/#delete-policy>
deleteISMPolicy ::
  (MonadBH m, WithBackend OpenSearch1 m) =>
  PolicyId ->
  m (ParsedEsResponse IndexedDocument)
deleteISMPolicy policyId = performBHRequest $ Requests.deleteISMPolicy policyId
