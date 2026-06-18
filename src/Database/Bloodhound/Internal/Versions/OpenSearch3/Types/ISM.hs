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
