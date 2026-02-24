{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.OpenSearch1.Client
  ( module Reexport,
    putISMPolicy,
  )
where

import Data.Text (Text)
import Database.Bloodhound.Client.Cluster as Cluster
import Database.Bloodhound.Common.Client as Reexport
import qualified Database.Bloodhound.OpenSearch1.Requests as Requests
import Database.Bloodhound.OpenSearch1.Types

-- | 'putISMPolicy' creates or updates an ISM policy.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/#create-policy>
putISMPolicy ::
  (MonadBH m, WithBackend OpenSearch1 m) =>
  Text ->
  ISMPolicy ->
  m (ParsedEsResponse PutISMPolicyResponse)
putISMPolicy policyName policy = performBHRequest $ Requests.putISMPolicy policyName policy
