{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Database.Bloodhound.OpenSearch1.Requests
  ( module Reexport,
    deleteISMPolicy,
    addISMPolicy,
    putISMPolicy,
    removeISMPolicy,
    changeISMPolicy,
    retryISMIndex,
    explainISMIndex,
    explainISMIndexWith,
    getISMPolicy,
    getISMPolicies,
  )
where

import Data.Aeson (encode, object, (.=))
import Data.Text (Text)
import Database.Bloodhound.Common.Requests as Reexport
import Database.Bloodhound.Internal.Client.BHRequest
import Database.Bloodhound.Internal.Utils.Requests (delete, get, post, put)
import Database.Bloodhound.OpenSearch1.Types

-- | 'putISMPolicy' creates or updates an ISM policy.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/#create-policy>
putISMPolicy ::
  PolicyId ->
  ISMPolicyRequest ->
  BHRequest StatusDependant (ParsedEsResponse PutISMPolicyResponse)
putISMPolicy policyId policy =
  withBHResponseParsedEsResponse $
    put @StatusDependant (mkEndpoint ["_plugins", "_ism", "policies", unPolicyId policyId]) (encode policy)

-- | 'addISMPolicy' applies an existing ISM policy to one or more indices.
-- The @policy_id@ in the body identifies the policy to attach. Indices that
-- already have a policy attached (or reject the operation for other reasons)
-- appear in the @failed_indices@ field of the response.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#add-policy>
addISMPolicy ::
  PolicyId ->
  IndexName ->
  BHRequest StatusDependant (ParsedEsResponse ISMUpdatedIndicesResponse)
addISMPolicy policyId indexName =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode body)
  where
    endpoint = mkEndpoint ["_plugins", "_ism", "add", unIndexName indexName]
    body = object ["policy_id" .= unPolicyId policyId]

-- | 'removeISMPolicy' detaches any ISM policy from the given index. The
-- response reports how many indices were updated (OpenSearch returns the same
-- @updated_indices\/failures\/failed_indices@ shape as 'addISMPolicy', not a
-- bare @acknowledged@ flag).
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#remove-policy>
removeISMPolicy ::
  IndexName ->
  BHRequest StatusDependant (ParsedEsResponse ISMUpdatedIndicesResponse)
removeISMPolicy indexName =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode (object []))
  where
    endpoint = mkEndpoint ["_plugins", "_ism", "remove", unIndexName indexName]

-- | 'changeISMPolicy' updates the managed-index policy attached to @index@ to
-- the policy named in the 'ChangePolicyRequest'. The change is asynchronous.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#change-policy>
changeISMPolicy ::
  IndexName ->
  ChangePolicyRequest ->
  BHRequest StatusDependant (ParsedEsResponse ISMUpdatedIndicesResponse)
changeISMPolicy indexName req =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode req)
  where
    endpoint = mkEndpoint ["_plugins", "_ism", "change_policy", unIndexName indexName]

-- | 'retryISMIndex' retries the failed ISM action for an index. Pass
-- @Just state@ to retry into a specific state, or 'Nothing' to retry the
-- current one. The index must be managed by ISM and in a failed state.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#retry-failed-index>
retryISMIndex ::
  IndexName ->
  Maybe Text ->
  BHRequest StatusDependant (ParsedEsResponse ISMUpdatedIndicesResponse)
retryISMIndex indexName mState =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint body
  where
    endpoint = mkEndpoint ["_plugins", "_ism", "retry", unIndexName indexName]
    body = case mState of
      Nothing -> encode (object [])
      Just st -> encode (object ["state" .= st])

-- | 'explainISMIndex' returns the ISM state of @index@. Equivalent to
-- 'explainISMIndexWith' with both @show_policy@ and @validate_action@ off.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#explain-index>
explainISMIndex ::
  IndexName ->
  BHRequest StatusDependant (ParsedEsResponse ISMExplanation)
explainISMIndex indexName = explainISMIndexWith indexName False False

-- | 'explainISMIndexWith' returns the ISM state of @index@ with optional
-- @show_policy@ (embed the currently-applied policy) and @validate_action@
-- (embed the error-prevention validation status) query flags. Each flag is
-- only sent when 'True', matching OpenSearch's "omitted == off" semantics.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#explain-index>
explainISMIndexWith ::
  IndexName ->
  Bool ->
  Bool ->
  BHRequest StatusDependant (ParsedEsResponse ISMExplanation)
explainISMIndexWith indexName showPolicy validateAction =
  withBHResponseParsedEsResponse $
    get @StatusDependant endpoint
  where
    baseEndpoint = mkEndpoint ["_plugins", "_ism", "explain", unIndexName indexName]
    endpoint =
      withQueries baseEndpoint $
        [ (flag, Just "true")
          | (cond, flag) <-
              [ (showPolicy, "show_policy"),
                (validateAction, "validate_action")
              ],
            cond
        ]

-- | 'getISMPolicy' fetches a single policy by id. The response is the bare
-- policy object (no @policies@ wrapper).
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#get-policy>
getISMPolicy ::
  PolicyId ->
  BHRequest StatusDependant (ParsedEsResponse ISMPolicyInfo)
getISMPolicy policyId =
  withBHResponseParsedEsResponse $
    get @StatusDependant (mkEndpoint ["_plugins", "_ism", "policies", unPolicyId policyId])

-- | 'getISMPolicies' lists policies, optionally filtered / paginated via an
-- 'ISMPoliciesQuery'.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#get-policies>
getISMPolicies ::
  Maybe ISMPoliciesQuery ->
  BHRequest StatusDependant (ParsedEsResponse GetISMPoliciesResponse)
getISMPolicies mQuery =
  withBHResponseParsedEsResponse $
    get @StatusDependant endpoint
  where
    baseEndpoint = mkEndpoint ["_plugins", "_ism", "policies"]
    endpoint = case mQuery of
      Nothing -> baseEndpoint
      Just query -> withQueries baseEndpoint (ismPoliciesQueryToPairs query)

-- | 'deleteISMPolicy' deletes an ISM policy by id.
-- OpenSearch stores policies as documents in @.opendistro-ism-config@, so the
-- response is the standard document-delete envelope (parsed here as
-- 'IndexedDocument'), not an 'Acknowledged' ack.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#delete-policy>
deleteISMPolicy ::
  PolicyId ->
  BHRequest StatusDependant (ParsedEsResponse IndexedDocument)
deleteISMPolicy policyId =
  withBHResponseParsedEsResponse $
    delete @StatusDependant (mkEndpoint ["_plugins", "_ism", "policies", unPolicyId policyId])
