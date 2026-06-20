{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.SLM
-- Description : Types for the Elasticsearch Snapshot Lifecycle Management (SLM) API
--
-- Defines the request and response shapes for the ES SLM API:
--
-- * @PUT /_slm/policy/{id}@ — 'SLMPolicy' request body.
-- * @GET /_slm/policy[/{id}]@ — 'SLMPolicyInfo' / 'SLMPolicies' response.
-- * @DELETE /_slm/policy/{id}@ — no body (returns 'Acknowledged').
-- * @POST /_slm/execute/{id}@ — 'SLMExecutionResult' response.
-- * @GET /_slm/status@ — 'SLMStatus' / 'SLMOperationMode' response.
--
-- SLM ships in Elasticsearch 7.4 and later (ES7\/ES8\/ES9 share the same
-- surface), which is why these types live in the Common layer alongside
-- the ILM types. The wire shape mirrors the ILM API closely: SLM has the
-- same id-keyed GET response, the same @RUNNING\/STOPPING\/STOPPED@
-- operation-mode enum, and the same id-stamping idiom in
-- "Database.Bloodhound.Common.Requests"'s @getSLMPolicy@.
--
-- Unlike ILM (see "Database.Bloodhound.Internal.Versions.Common.Types.ILM"),
-- SLM does @not@ wrap the policy under a @policy@ key in the @PUT@ request
-- body: ES expects @schedule@, @name@, @repository@, @config@ and
-- @retention@ directly at the top level of the request body. 'SLMPolicy''s
-- 'ToJSON' therefore emits the carried 'Value' verbatim and 'FromJSON'
-- accepts any JSON object verbatim. The caller is responsible for shaping
-- the body, e.g.:
--
-- @
-- 'SLMPolicy' '$' 'object'
--   [ "schedule"   '.=' String "\"0 0 1 * * ?\"",
--     "name"       '.=' String "\"<daily-{now\/d}>\"",
--     "repository" '.=' String "my-repo",
--     "retention"  '.=' object ["expire_after" '.=' String "30d"]
--   ]
-- @
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/snapshot-lifecycle-management-api.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.SLM
  ( SLMPolicyId (..),
    SLMPolicy (..),
    SLMPolicyInfo (..),
    SLMPolicies (..),
    SLMExecutionResult (..),
    SLMOperationMode (..),
    SLMStatus (..),

    -- * Optics
    slmPolicyBodyLens,
    slmPolicyInfoIdLens,
    slmPolicyInfoVersionLens,
    slmPolicyInfoModifiedDateLens,
    slmPolicyInfoModifiedDateStringLens,
    slmPolicyInfoPolicyLens,
    slmPoliciesListLens,
    slmExecutionSnapshotLens,
    slmStatusOperationModeLens,
    slmStatusSnapshotCreationCountLens,
    slmStatusSnapshotDeletionCountLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( SnapshotName (..),
  )

-- | Identifies an SLM policy in the @\/_slm\/policy\/{id}@ URL path. Wraps
-- 'Text' so it round-trips through JSON as a bare string but is distinct at
-- the Haskell type level from ILM's 'Database.Bloodhound.Internal.Versions.Common.Types.ILM.ILMPolicyId'
-- (index lifecycle policies) and from OpenSearch's plugin-local policy ids.
newtype SLMPolicyId = SLMPolicyId {unSLMPolicyId :: Text}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Request body of @PUT /_slm/policy/{id}@. ES expects the SLM policy
-- fields (@schedule@, @name@, @repository@, optional @config@ and
-- @retention@) at the top level of the body — there is @no@ @policy@
-- wrapper like ILM has. The body is therefore carried as an opaque
-- 'Value' that 'ToJSON' emits verbatim; a typed SLM policy schema is
-- tracked as a follow-up (the same approach the ILM module takes for
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ILM.ILMPolicy').
newtype SLMPolicy = SLMPolicy {unSLMPolicy :: Value}
  deriving stock (Eq, Show)

instance ToJSON SLMPolicy where
  toJSON (SLMPolicy body) = body

instance FromJSON SLMPolicy where
  -- SLM request bodies are JSON objects. Reject non-objects so that
  -- @decode "[1,2,3]" :: Maybe SLMPolicy@ yields 'Nothing', protecting
  -- callers from trivially malformed input. (The same shape is enforced
  -- by the rejection-case tests in "Test.SLMSpec".)
  parseJSON = withObject "SLMPolicy" (pure . SLMPolicy . Object)

-- | A single policy entry as returned by @GET /_slm/policy[\/{id}]@. The
-- @policy@ sub-object is the full SLM policy body (@schedule@, @name@,
-- @repository@, @config@, @retention@) and is carried as an opaque
-- 'Value' pending a typed schema — the same treatment already used for
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ILM.ILMPolicyInfo'.
data SLMPolicyInfo = SLMPolicyInfo
  { slmPolicyInfoId :: SLMPolicyId,
    -- | @version@ is server-managed and may be @-1@ / absent for policies
    -- that have never been saved.
    slmPolicyInfoVersion :: Maybe Int,
    -- | Epoch milliseconds. Negative or absent on unmodified policies.
    slmPolicyInfoModifiedDate :: Maybe Int,
    slmPolicyInfoModifiedDateString :: Maybe Text,
    slmPolicyInfoPolicy :: Value
  }
  deriving stock (Eq, Show)

-- | The id is the JSON object key in the outer response, not a field
-- inside the value; 'slmPolicyInfoId' is therefore filled with @""@ here
-- and the list-decoding wrapper 'SLMPolicies' overwrites it with the real
-- key. This matches the ILM @GET \/policy@ decode — see the Haddock on
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ILM.ILMPolicyInfo'.
--
-- The @modified_date@ field is tolerant of both wire shapes seen across
-- supported ES versions: early 7.x emits it as an epoch-millis 'Number'
-- alongside a @modified_date_string@ sibling, while ES 7.17+ (and 8.x\/9.x)
-- emit it as an ISO-8601 'String' and drop the @*_string@ sibling. A
-- 'Number' populates 'slmPolicyInfoModifiedDate'; a 'String' falls through
-- to 'slmPolicyInfoModifiedDateString' (an explicit @modified_date_string@
-- sibling, when present, takes precedence on either path).
instance FromJSON SLMPolicyInfo where
  parseJSON = withObject "SLMPolicyInfo" $ \o -> do
    slmPolicyInfoVersion <- o .:? "version"
    rawModifiedDate <- (o .:? "modified_date") :: Parser (Maybe Value)
    explicitDateString <- o .:? "modified_date_string"
    let (slmPolicyInfoModifiedDate, inheritedDateString) =
          case rawModifiedDate of
            Just (Number n) -> (Just (round n), Nothing)
            Just (String s) -> (Nothing, Just s)
            _ -> (Nothing, Nothing)
        slmPolicyInfoModifiedDateString = explicitDateString <|> inheritedDateString
    slmPolicyInfoPolicy <- o .: "policy"
    return SLMPolicyInfo {slmPolicyInfoId = SLMPolicyId "", ..}

instance ToJSON SLMPolicyInfo where
  toJSON SLMPolicyInfo {..} =
    omitNulls $
      catMaybes
        [ fmap ("version" .=) slmPolicyInfoVersion,
          fmap ("modified_date" .=) slmPolicyInfoModifiedDate,
          fmap ("modified_date_string" .=) slmPolicyInfoModifiedDateString,
          Just ("policy" .= slmPolicyInfoPolicy)
        ]

-- | The response body of @GET /_slm/policy[\/{id}]@. ES keys the response
-- by policy id, so the JSON is an object whose keys are ids and whose
-- values are the policy bodies. The 'FromJSON' walks the keys and folds
-- each one into the corresponding 'SLMPolicyInfo' (overriding the
-- placeholder id set by 'SLMPolicyInfo's own decoder). Round-trip the
-- whole 'SLMPolicies' through @encode . decode@ to preserve ids.
newtype SLMPolicies = SLMPolicies {unSLMPolicies :: [SLMPolicyInfo]}
  deriving stock (Eq, Show)

instance FromJSON SLMPolicies where
  parseJSON = withObject "Collection of SLMPolicyInfo" parse
    where
      parse = fmap SLMPolicies . mapM stamp . KM.toList
      stamp (rawId, v) = do
        p <- parseJSON v
        return p {slmPolicyInfoId = SLMPolicyId (toText rawId)}

instance ToJSON SLMPolicies where
  toJSON (SLMPolicies ps) =
    Object . KM.fromList $
      [ (fromText (unSLMPolicyId (slmPolicyInfoId p)), toJSON p)
        | p <- ps
      ]

-- | Response body of @POST /_slm/execute/{id}@. ES replies with a JSON
-- object whose sole field is @snapshot_name@, e.g.
-- @{"snapshot_name": "<nightly-snapshots-2026-06-21.000001>"}@. The
-- 'slmExecutionSnapshot' accessor is provided so request builders can
-- project directly to a 'SnapshotName'.
newtype SLMExecutionResult = SLMExecutionResult {slmExecutionSnapshot :: SnapshotName}
  deriving stock (Eq, Show)

instance FromJSON SLMExecutionResult where
  parseJSON = withObject "SLMExecutionResult" $ \o ->
    SLMExecutionResult <$> o .: "snapshot_name"

instance ToJSON SLMExecutionResult where
  toJSON (SLMExecutionResult name) =
    object ["snapshot_name" .= name]

-- | The cluster-wide SLM operation mode returned by @GET /_slm/status@.
-- The enum is identical to ILM's
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ILM.ILMOperationMode'
-- — both plugins reuse the same three-valued @RUNNING\/STOPPING\/STOPPED@
-- spelling. An unknown value fails to decode (the enum has been stable
-- since SLM shipped in ES 7.4, so a new mode would warrant a deliberate
-- constructor addition here).
data SLMOperationMode
  = SLMOperationModeRunning
  | SLMOperationModeStopping
  | SLMOperationModeStopped
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON SLMOperationMode where
  toJSON SLMOperationModeRunning = String "RUNNING"
  toJSON SLMOperationModeStopping = String "STOPPING"
  toJSON SLMOperationModeStopped = String "STOPPED"

instance FromJSON SLMOperationMode where
  parseJSON = withText "SLMOperationMode" parseOperationMode
    where
      parseOperationMode "RUNNING" = pure SLMOperationModeRunning
      parseOperationMode "STOPPING" = pure SLMOperationModeStopping
      parseOperationMode "STOPPED" = pure SLMOperationModeStopped
      parseOperationMode other =
        fail ("unknown SLM operation_mode: " <> show other)

-- | Response body of @GET /_slm/status@. The @operation_mode@ field is
-- always present; the @snapshot_creation_count@ and
-- @snapshot_deletion_count@ counters are tolerated as 'Maybe' because
-- older ES versions omitted them. Any other field ES adds in future
-- (@policy_protection_indicator@, @retention_runs@, ...) is ignored by
-- the decoder — the wire format is forward-compatible by design.
data SLMStatus = SLMStatus
  { slmStatusOperationMode :: SLMOperationMode,
    slmStatusSnapshotCreationCount :: Maybe Int,
    slmStatusSnapshotDeletionCount :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON SLMStatus where
  parseJSON = withObject "SLMStatus" $ \o -> do
    slmStatusOperationMode <- o .: "operation_mode"
    slmStatusSnapshotCreationCount <- o .:? "snapshot_creation_count"
    slmStatusSnapshotDeletionCount <- o .:? "snapshot_deletion_count"
    return SLMStatus {..}

instance ToJSON SLMStatus where
  toJSON SLMStatus {..} =
    omitNulls $
      catMaybes
        [ Just ("operation_mode" .= slmStatusOperationMode),
          fmap ("snapshot_creation_count" .=) slmStatusSnapshotCreationCount,
          fmap ("snapshot_deletion_count" .=) slmStatusSnapshotDeletionCount
        ]

-- Lenses

slmPolicyBodyLens :: Lens' SLMPolicy Value
slmPolicyBodyLens = lens unSLMPolicy (\x y -> x {unSLMPolicy = y})

slmPolicyInfoIdLens :: Lens' SLMPolicyInfo SLMPolicyId
slmPolicyInfoIdLens = lens slmPolicyInfoId (\x y -> x {slmPolicyInfoId = y})

slmPolicyInfoVersionLens :: Lens' SLMPolicyInfo (Maybe Int)
slmPolicyInfoVersionLens =
  lens slmPolicyInfoVersion (\x y -> x {slmPolicyInfoVersion = y})

slmPolicyInfoModifiedDateLens :: Lens' SLMPolicyInfo (Maybe Int)
slmPolicyInfoModifiedDateLens =
  lens slmPolicyInfoModifiedDate (\x y -> x {slmPolicyInfoModifiedDate = y})

slmPolicyInfoModifiedDateStringLens :: Lens' SLMPolicyInfo (Maybe Text)
slmPolicyInfoModifiedDateStringLens =
  lens slmPolicyInfoModifiedDateString (\x y -> x {slmPolicyInfoModifiedDateString = y})

slmPolicyInfoPolicyLens :: Lens' SLMPolicyInfo Value
slmPolicyInfoPolicyLens =
  lens slmPolicyInfoPolicy (\x y -> x {slmPolicyInfoPolicy = y})

slmPoliciesListLens :: Lens' SLMPolicies [SLMPolicyInfo]
slmPoliciesListLens =
  lens unSLMPolicies (\(SLMPolicies _) y -> SLMPolicies y)

slmExecutionSnapshotLens :: Lens' SLMExecutionResult SnapshotName
slmExecutionSnapshotLens =
  lens slmExecutionSnapshot (\x y -> x {slmExecutionSnapshot = y})

slmStatusOperationModeLens :: Lens' SLMStatus SLMOperationMode
slmStatusOperationModeLens =
  lens slmStatusOperationMode (\x y -> x {slmStatusOperationMode = y})

slmStatusSnapshotCreationCountLens :: Lens' SLMStatus (Maybe Int)
slmStatusSnapshotCreationCountLens =
  lens slmStatusSnapshotCreationCount (\x y -> x {slmStatusSnapshotCreationCount = y})

slmStatusSnapshotDeletionCountLens :: Lens' SLMStatus (Maybe Int)
slmStatusSnapshotDeletionCountLens =
  lens slmStatusSnapshotDeletionCount (\x y -> x {slmStatusSnapshotDeletionCount = y})
