{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Database.Bloodhound.OpenSearch1.Requests
  ( module Reexport,
    putISMPolicy,
  )
where

import Data.Aeson (encode)
import Data.Text (Text)
import Database.Bloodhound.Common.Requests as Reexport
import Database.Bloodhound.Internal.Client.BHRequest
import Database.Bloodhound.Internal.Utils.Requests (put)
import Database.Bloodhound.OpenSearch1.Types

-- | 'putISMPolicy' creates or updates an ISM policy.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/#create-policy>
putISMPolicy ::
  Text ->
  ISMPolicy ->
  BHRequest StatusDependant (ParsedEsResponse PutISMPolicyResponse)
putISMPolicy policyName policy =
  withBHResponseParsedEsResponse $
    put @StatusDependant (mkEndpoint ["_plugins", "_ism", "policies", policyName]) (encode policy)
