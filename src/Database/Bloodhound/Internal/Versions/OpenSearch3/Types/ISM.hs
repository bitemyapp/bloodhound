{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.ISM where

import Database.Bloodhound.Internal.Client.Doc (DocVersion)
import Database.Bloodhound.Internal.Utils.Imports

-- | 'ISMPolicy' is a wrapper around a JSON value representing the policy definition.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/#create-policy>
newtype ISMPolicy = ISMPolicy Value
  deriving stock (Eq, Show)
  deriving newtype (ToJSON, FromJSON)

-- | 'PolicyId' identifies an ISM policy in the
-- @\/_plugins\/_ism\/policies\/{id}@ URL path. Wraps 'Text' so it round-trips
-- through JSON as a bare string but is distinct at the Haskell type level.
-- See <https://opensearch.org/docs/latest/im-plugin/ism/api/>
newtype PolicyId = PolicyId {unPolicyId :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

data PutISMPolicyResponse = PutISMPolicyResponse
  { putISMPolicyResponseId :: Text,
    putISMPolicyResponseVersion :: DocVersion,
    putISMPolicyResponsePrimaryTerm :: Int,
    putISMPolicyResponseSeqNo :: Int,
    putISMPolicyResponsePolicy :: ISMPolicy
  }
  deriving stock (Eq, Show)

instance FromJSON PutISMPolicyResponse where
  parseJSON = withObject "PutISMPolicyResponse" $ \v -> do
    putISMPolicyResponseId <- v .: "_id"
    putISMPolicyResponseVersion <- v .: "_version"
    putISMPolicyResponsePrimaryTerm <- v .: "_primary_term"
    putISMPolicyResponseSeqNo <- v .: "_seq_no"
    envelope <- v .: "policy"
    putISMPolicyResponsePolicy <- envelope .: "policy"
    return PutISMPolicyResponse {..}

instance ToJSON PutISMPolicyResponse where
  toJSON PutISMPolicyResponse {..} =
    object
      [ "_id" .= putISMPolicyResponseId,
        "_version" .= putISMPolicyResponseVersion,
        "_primary_term" .= putISMPolicyResponsePrimaryTerm,
        "_seq_no" .= putISMPolicyResponseSeqNo,
        "policy" .= object ["policy" .= putISMPolicyResponsePolicy]
      ]

-- | One entry in the @failed_indices@ array of an 'AddISMPolicyResponse'.
-- Carries the index that rejected the add operation along with the reason.
-- @index_uuid@ is @null@ when the index does not exist.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#add-policy>
data ISMFailedIndex = ISMFailedIndex
  { ismFailedIndexName :: Text,
    ismFailedIndexUuid :: Maybe Text,
    ismFailedIndexReason :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMFailedIndex where
  parseJSON = withObject "ISMFailedIndex" $ \v -> do
    ismFailedIndexName <- v .: "index_name"
    ismFailedIndexUuid <- v .:? "index_uuid"
    ismFailedIndexReason <- v .: "reason"
    return ISMFailedIndex {..}

instance ToJSON ISMFailedIndex where
  toJSON ISMFailedIndex {..} =
    object
      [ "index_name" .= ismFailedIndexName,
        "index_uuid" .= ismFailedIndexUuid,
        "reason" .= ismFailedIndexReason
      ]

-- | Response body for @POST /_plugins/_ism/add/{index}@.
-- OpenSearch reports @updated_indices@, whether any @failures@ occurred, and a
-- @failed_indices@ list describing each index that rejected the policy.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#add-policy>
data AddISMPolicyResponse = AddISMPolicyResponse
  { addISMPolicyResponseUpdatedIndices :: Int,
    addISMPolicyResponseFailures :: Bool,
    addISMPolicyResponseFailedIndices :: [ISMFailedIndex]
  }
  deriving stock (Eq, Show)

instance FromJSON AddISMPolicyResponse where
  parseJSON = withObject "AddISMPolicyResponse" $ \v -> do
    addISMPolicyResponseUpdatedIndices <- v .: "updated_indices"
    addISMPolicyResponseFailures <- v .: "failures"
    addISMPolicyResponseFailedIndices <- v .:? "failed_indices" .!= []
    return AddISMPolicyResponse {..}

instance ToJSON AddISMPolicyResponse where
  toJSON AddISMPolicyResponse {..} =
    object
      [ "updated_indices" .= addISMPolicyResponseUpdatedIndices,
        "failures" .= addISMPolicyResponseFailures,
        "failed_indices" .= addISMPolicyResponseFailedIndices
      ]
