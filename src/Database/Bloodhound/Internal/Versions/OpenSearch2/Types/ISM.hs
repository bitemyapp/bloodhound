{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.ISM where

import qualified Data.Aeson.Key as AKey
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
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

-- | One entry in the @failed_indices@ array of an 'ISMUpdatedIndicesResponse'.
-- Carries the index that rejected an ISM policy operation along with the
-- reason. @index_uuid@ is @null@ when the index does not exist.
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

-- | Response body shared by the ISM index-mutation endpoints
-- @POST /_plugins/_ism/add\/remove\/change_policy\/retry\/{index}@.
-- OpenSearch reports @updated_indices@, whether any @failures@ occurred, and a
-- @failed_indices@ list describing each index that rejected the operation.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/>
data ISMUpdatedIndicesResponse = ISMUpdatedIndicesResponse
  { ismUpdatedIndicesResponseUpdatedIndices :: Int,
    ismUpdatedIndicesResponseFailures :: Bool,
    ismUpdatedIndicesResponseFailedIndices :: [ISMFailedIndex]
  }
  deriving stock (Eq, Show)

-- | Backwards-compatible alias. The @add@, @remove@, @change_policy@ and
-- @retry@ ISM endpoints all share this response shape; the type was originally
-- introduced as @AddISMPolicyResponse@ before the shared shape was recognised.
type AddISMPolicyResponse = ISMUpdatedIndicesResponse

instance FromJSON ISMUpdatedIndicesResponse where
  parseJSON = withObject "ISMUpdatedIndicesResponse" $ \v -> do
    ismUpdatedIndicesResponseUpdatedIndices <- v .: "updated_indices"
    ismUpdatedIndicesResponseFailures <- v .: "failures"
    ismUpdatedIndicesResponseFailedIndices <- v .:? "failed_indices" .!= []
    return ISMUpdatedIndicesResponse {..}

instance ToJSON ISMUpdatedIndicesResponse where
  toJSON ISMUpdatedIndicesResponse {..} =
    object
      [ "updated_indices" .= ismUpdatedIndicesResponseUpdatedIndices,
        "failures" .= ismUpdatedIndicesResponseFailures,
        "failed_indices" .= ismUpdatedIndicesResponseFailedIndices
      ]

-- | Optional filter inside a 'ChangePolicyRequest'. Restricts the policy change
-- to managed indices currently in the given @state@.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#change-policy>
data ISMChangePolicyInclude = ISMChangePolicyInclude
  { ismChangePolicyIncludeState :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMChangePolicyInclude where
  parseJSON = withObject "ISMChangePolicyInclude" $ \v -> do
    ismChangePolicyIncludeState <- v .: "state"
    return ISMChangePolicyInclude {..}

instance ToJSON ISMChangePolicyInclude where
  toJSON ISMChangePolicyInclude {..} =
    object ["state" .= ismChangePolicyIncludeState]

-- | Request body for @POST /_plugins/_ism/change_policy\/{index}@.
-- @policy_id@ selects the new policy; @state@ optionally names the state the
-- managed index transitions to after the change takes effect; @include@
-- optionally filters which currently-managed indices the change applies to.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#change-policy>
data ChangePolicyRequest = ChangePolicyRequest
  { changePolicyRequestId :: PolicyId,
    changePolicyRequestState :: Maybe Text,
    changePolicyRequestInclude :: [ISMChangePolicyInclude]
  }
  deriving stock (Eq, Show)

instance FromJSON ChangePolicyRequest where
  parseJSON = withObject "ChangePolicyRequest" $ \v -> do
    changePolicyRequestId <- v .: "policy_id"
    changePolicyRequestState <- v .:? "state"
    changePolicyRequestInclude <- v .:? "include" .!= []
    return ChangePolicyRequest {..}

instance ToJSON ChangePolicyRequest where
  toJSON ChangePolicyRequest {..} =
    omitNulls
      [ "policy_id" .= unPolicyId changePolicyRequestId,
        "state" .= changePolicyRequestState,
        "include" .= changePolicyRequestInclude
      ]

-- $explainSubshapes
--
-- The @GET /_plugins/_ism/explain/{index}@ response is a JSON object keyed by
-- index name. Each value mixes (a) arbitrary index settings whose keys contain
-- dots (e.g. @index.plugins.index_state_management.policy_id@) with (b) a
-- fixed set of managed-index fields (@index@, @state@, @action@, ...). To stay
-- lossless for the unmanaged case, the dotted @policy_id@ settings are
-- captured explicitly; every managed-index field is 'Maybe' so the minimal
-- unmanaged body @{"index.plugins...policy_id": "p"}@ decodes cleanly.
--
-- The full @policy@ sub-object is carried as an opaque 'Value' until the typed
-- ISM policy schema lands (tracked separately).
--
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#explain-index>

-- | A named ISM runtime entity (a @state@ or an @action@) with the epoch-ms
-- instant at which it became active.
data ISMExplanationNamed = ISMExplanationNamed
  { ismExplanationNamedName :: Text,
    ismExplanationNamedStartTime :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationNamed where
  parseJSON = withObject "ISMExplanationNamed" $ \v -> do
    ismExplanationNamedName <- v .: "name"
    ismExplanationNamedStartTime <- v .:? "start_time"
    return ISMExplanationNamed {..}

instance ToJSON ISMExplanationNamed where
  toJSON ISMExplanationNamed {..} =
    omitNulls
      [ "name" .= ismExplanationNamedName,
        "start_time" .= ismExplanationNamedStartTime
      ]

-- | The @action@ object in an explain entry.
data ISMExplanationAction = ISMExplanationAction
  { ismExplanationActionName :: Text,
    ismExplanationActionStartTime :: Maybe Int,
    ismExplanationActionIndex :: Maybe Int,
    ismExplanationActionFailed :: Maybe Bool,
    ismExplanationActionConsumedRetries :: Maybe Int,
    ismExplanationActionLastRetryTime :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationAction where
  parseJSON = withObject "ISMExplanationAction" $ \v -> do
    ismExplanationActionName <- v .: "name"
    ismExplanationActionStartTime <- v .:? "start_time"
    ismExplanationActionIndex <- v .:? "index"
    ismExplanationActionFailed <- v .:? "failed"
    ismExplanationActionConsumedRetries <- v .:? "consumed_retries"
    ismExplanationActionLastRetryTime <- v .:? "last_retry_time"
    return ISMExplanationAction {..}

instance ToJSON ISMExplanationAction where
  toJSON ISMExplanationAction {..} =
    omitNulls
      [ "name" .= ismExplanationActionName,
        "start_time" .= ismExplanationActionStartTime,
        "index" .= ismExplanationActionIndex,
        "failed" .= ismExplanationActionFailed,
        "consumed_retries" .= ismExplanationActionConsumedRetries,
        "last_retry_time" .= ismExplanationActionLastRetryTime
      ]

-- | The @step@ object in an explain entry.
data ISMExplanationStep = ISMExplanationStep
  { ismExplanationStepName :: Text,
    ismExplanationStepStartTime :: Maybe Int,
    ismExplanationStepStepStatus :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationStep where
  parseJSON = withObject "ISMExplanationStep" $ \v -> do
    ismExplanationStepName <- v .: "name"
    ismExplanationStepStartTime <- v .:? "start_time"
    ismExplanationStepStepStatus <- v .:? "step_status"
    return ISMExplanationStep {..}

instance ToJSON ISMExplanationStep where
  toJSON ISMExplanationStep {..} =
    omitNulls
      [ "name" .= ismExplanationStepName,
        "start_time" .= ismExplanationStepStartTime,
        "step_status" .= ismExplanationStepStepStatus
      ]

-- | The @retry_info@ object in an explain entry.
data ISMExplanationRetryInfo = ISMExplanationRetryInfo
  { ismExplanationRetryInfoFailed :: Bool,
    ismExplanationRetryInfoConsumedRetries :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationRetryInfo where
  parseJSON = withObject "ISMExplanationRetryInfo" $ \v -> do
    ismExplanationRetryInfoFailed <- v .: "failed"
    ismExplanationRetryInfoConsumedRetries <- v .: "consumed_retries"
    return ISMExplanationRetryInfo {..}

instance ToJSON ISMExplanationRetryInfo where
  toJSON ISMExplanationRetryInfo {..} =
    object
      [ "failed" .= ismExplanationRetryInfoFailed,
        "consumed_retries" .= ismExplanationRetryInfoConsumedRetries
      ]

-- | The @info@ object in an explain entry.
data ISMExplanationInfo = ISMExplanationInfo
  { ismExplanationInfoMessage :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationInfo where
  parseJSON = withObject "ISMExplanationInfo" $ \v -> do
    ismExplanationInfoMessage <- v .: "message"
    return ISMExplanationInfo {..}

instance ToJSON ISMExplanationInfo where
  toJSON ISMExplanationInfo {..} =
    object ["message" .= ismExplanationInfoMessage]

-- | The @validate@ object returned when explain is called with
-- @validate_action=true@.
data ISMExplanationValidate = ISMExplanationValidate
  { ismExplanationValidateValidationMessage :: Text,
    ismExplanationValidateValidationStatus :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationValidate where
  parseJSON = withObject "ISMExplanationValidate" $ \v -> do
    ismExplanationValidateValidationMessage <- v .: "validation_message"
    ismExplanationValidateValidationStatus <- v .: "validation_status"
    return ISMExplanationValidate {..}

instance ToJSON ISMExplanationValidate where
  toJSON ISMExplanationValidate {..} =
    object
      [ "validation_message" .= ismExplanationValidateValidationMessage,
        "validation_status" .= ismExplanationValidateValidationStatus
      ]

-- | Per-index value in an 'ISMExplanation'. Every field is 'Maybe' because the
-- explain response ranges from a bare settings-only object (unmanaged index)
-- to the full managed-index status. The dotted @policy_id@ settings are
-- captured explicitly so the unmanaged case is not lossy.
data ISMExplanationEntry = ISMExplanationEntry
  { ismExplanationEntryIndex :: Maybe Text,
    ismExplanationEntryIndexUuid :: Maybe Text,
    ismExplanationEntryPolicyId :: Maybe Text,
    ismExplanationEntryEnabled :: Maybe Bool,
    ismExplanationEntryEnabledTime :: Maybe Int,
    ismExplanationEntryPolicySeqNo :: Maybe Int,
    ismExplanationEntryPolicyPrimaryTerm :: Maybe Int,
    ismExplanationEntryRolledOver :: Maybe Bool,
    ismExplanationEntryIndexCreationDate :: Maybe Int,
    ismExplanationEntryState :: Maybe ISMExplanationNamed,
    ismExplanationEntryAction :: Maybe ISMExplanationAction,
    ismExplanationEntryStep :: Maybe ISMExplanationStep,
    ismExplanationEntryRetryInfo :: Maybe ISMExplanationRetryInfo,
    ismExplanationEntryInfo :: Maybe ISMExplanationInfo,
    ismExplanationEntryPolicy :: Maybe Value,
    ismExplanationEntryValidate :: Maybe ISMExplanationValidate,
    ismExplanationEntryPolicyIdSetting :: Maybe Text,
    ismExplanationEntryOpendistroPolicyIdSetting :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanationEntry where
  parseJSON = withObject "ISMExplanationEntry" $ \v -> do
    ismExplanationEntryIndex <- v .:? "index"
    ismExplanationEntryIndexUuid <- v .:? "index_uuid"
    ismExplanationEntryPolicyId <- v .:? "policy_id"
    ismExplanationEntryEnabled <- v .:? "enabled"
    ismExplanationEntryEnabledTime <- v .:? "enabled_time"
    ismExplanationEntryPolicySeqNo <- v .:? "policy_seq_no"
    ismExplanationEntryPolicyPrimaryTerm <- v .:? "policy_primary_term"
    ismExplanationEntryRolledOver <- v .:? "rolled_over"
    ismExplanationEntryIndexCreationDate <- v .:? "index_creation_date"
    ismExplanationEntryState <- v .:? "state"
    ismExplanationEntryAction <- v .:? "action"
    ismExplanationEntryStep <- v .:? "step"
    ismExplanationEntryRetryInfo <- v .:? "retry_info"
    ismExplanationEntryInfo <- v .:? "info"
    ismExplanationEntryPolicy <- v .:? "policy"
    ismExplanationEntryValidate <- v .:? "validate"
    ismExplanationEntryPolicyIdSetting <-
      v .:? "index.plugins.index_state_management.policy_id"
    ismExplanationEntryOpendistroPolicyIdSetting <-
      v .:? "index.opendistro.index_state_management.policy_id"
    return ISMExplanationEntry {..}

instance ToJSON ISMExplanationEntry where
  toJSON ISMExplanationEntry {..} =
    omitNulls
      [ "index" .= ismExplanationEntryIndex,
        "index_uuid" .= ismExplanationEntryIndexUuid,
        "policy_id" .= ismExplanationEntryPolicyId,
        "enabled" .= ismExplanationEntryEnabled,
        "enabled_time" .= ismExplanationEntryEnabledTime,
        "policy_seq_no" .= ismExplanationEntryPolicySeqNo,
        "policy_primary_term" .= ismExplanationEntryPolicyPrimaryTerm,
        "rolled_over" .= ismExplanationEntryRolledOver,
        "index_creation_date" .= ismExplanationEntryIndexCreationDate,
        "state" .= ismExplanationEntryState,
        "action" .= ismExplanationEntryAction,
        "step" .= ismExplanationEntryStep,
        "retry_info" .= ismExplanationEntryRetryInfo,
        "info" .= ismExplanationEntryInfo,
        "policy" .= ismExplanationEntryPolicy,
        "validate" .= ismExplanationEntryValidate,
        "index.plugins.index_state_management.policy_id" .= ismExplanationEntryPolicyIdSetting,
        "index.opendistro.index_state_management.policy_id" .= ismExplanationEntryOpendistroPolicyIdSetting
      ]

-- | Response of @GET /_plugins/_ism/explain/{index}@: a map keyed by index
-- name plus an optional @total_managed_indices@ count (present when at least
-- one queried index is managed). Unknown per-index keys are ignored; the
-- dotted @policy_id@ settings are captured by 'ISMExplanationEntry'.
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#explain-index>
data ISMExplanation = ISMExplanation
  { ismExplanationEntries :: Map.Map Text ISMExplanationEntry,
    ismExplanationTotalManagedIndices :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON ISMExplanation where
  parseJSON = withObject "ISMExplanation" $ \v -> do
    ismExplanationTotalManagedIndices <- v .:? "total_managed_indices"
    let entryPairs =
          [ (AKey.toText k, val)
            | (k, val) <- KM.toList v,
              k /= "total_managed_indices"
          ]
    ismExplanationEntries <-
      Map.fromList
        <$> traverse
          (\(k, val) -> fmap ((,) k) (parseJSON val))
          entryPairs
    return ISMExplanation {..}

instance ToJSON ISMExplanation where
  toJSON ISMExplanation {..} =
    Object $
      KM.fromList $
        [ (AKey.fromText k, toJSON e)
          | (k, e) <- Map.toList ismExplanationEntries
        ]
          <> [ (AKey.fromText "total_managed_indices", toJSON n)
               | Just n <- [ismExplanationTotalManagedIndices]
             ]

-- | A single policy entry as returned by @GET /_plugins/_ism/policies[\/{id}]@.
-- The @policy@ sub-object is the full managed-policy wrapper (with
-- @policy_id@, @schema_version@, @states@, ...) and is carried as an opaque
-- 'Value' until the typed ISM policy schema lands (tracked separately).
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#get-policies>
data ISMPolicyInfo = ISMPolicyInfo
  { ismPolicyInfoId :: Text,
    ismPolicyInfoVersion :: Maybe DocVersion,
    ismPolicyInfoSeqNo :: Int,
    ismPolicyInfoPrimaryTerm :: Int,
    ismPolicyInfoPolicy :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON ISMPolicyInfo where
  parseJSON = withObject "ISMPolicyInfo" $ \v -> do
    ismPolicyInfoId <- v .: "_id"
    ismPolicyInfoVersion <- v .:? "_version"
    ismPolicyInfoSeqNo <- v .: "_seq_no"
    ismPolicyInfoPrimaryTerm <- v .: "_primary_term"
    ismPolicyInfoPolicy <- v .: "policy"
    return ISMPolicyInfo {..}

instance ToJSON ISMPolicyInfo where
  toJSON ISMPolicyInfo {..} =
    omitNulls
      [ "_id" .= ismPolicyInfoId,
        "_version" .= ismPolicyInfoVersion,
        "_seq_no" .= ismPolicyInfoSeqNo,
        "_primary_term" .= ismPolicyInfoPrimaryTerm,
        "policy" .= ismPolicyInfoPolicy
      ]

-- | Response of @GET /_plugins/_ism/policies@ (the list variant).
-- See <https://docs.opensearch.org/latest/im-plugin/ism/api/#get-policies>
data GetISMPoliciesResponse = GetISMPoliciesResponse
  { getISMPoliciesResponsePolicies :: [ISMPolicyInfo]
  }
  deriving stock (Eq, Show)

instance FromJSON GetISMPoliciesResponse where
  parseJSON = withObject "GetISMPoliciesResponse" $ \v -> do
    getISMPoliciesResponsePolicies <- v .: "policies"
    return GetISMPoliciesResponse {..}

instance ToJSON GetISMPoliciesResponse where
  toJSON GetISMPoliciesResponse {..} =
    object ["policies" .= getISMPoliciesResponsePolicies]

-- | Optional filtering / pagination parameters for 'getISMPolicies'.
-- All fields are optional; see the @Get policies@ query parameters table.
data ISMPoliciesQuery = ISMPoliciesQuery
  { ismPoliciesQuerySize :: Maybe Int,
    ismPoliciesQueryFrom :: Maybe Int,
    ismPoliciesQuerySortField :: Maybe Text,
    ismPoliciesQuerySortOrder :: Maybe Text,
    ismPoliciesQueryQueryString :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Render an 'ISMPoliciesQuery' as the query-string pairs accepted by the
-- @GET /_plugins/_ism/policies@ endpoint. 'Nothing' fields are omitted so the
-- request only carries the parameters the caller set.
ismPoliciesQueryToPairs :: ISMPoliciesQuery -> [(Text, Maybe Text)]
ismPoliciesQueryToPairs ISMPoliciesQuery {..} =
  catMaybes
    [ fmap (\n -> ("size", Just (showText n))) ismPoliciesQuerySize,
      fmap (\n -> ("from", Just (showText n))) ismPoliciesQueryFrom,
      fmap (\t -> ("sortField", Just t)) ismPoliciesQuerySortField,
      fmap (\t -> ("sortOrder", Just t)) ismPoliciesQuerySortOrder,
      fmap (\t -> ("queryString", Just t)) ismPoliciesQueryQueryString
    ]
