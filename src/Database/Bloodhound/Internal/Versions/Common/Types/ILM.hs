{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.ILM
-- Description : Types for the Elasticsearch Index Lifecycle Management (ILM) API
--
-- Defines the request and response shapes for the ES ILM
-- @PUT \/_ilm\/policy\/{id}@, @GET /_ilm/policy[\/{id}]@ and
-- @GET /_ilm/explain/{index}@ endpoints. ILM ships in Elasticsearch 7.x
-- and later (ES7\/ES8\/ES9 share the same surface), which is why these
-- types live in the Common layer.
--
-- The ES ILM @GET \/policy@ response is keyed by policy id: the JSON
-- object's /keys/ are the policy ids and its /values/ are the policy
-- bodies. 'ILMPolicyInfo''s 'FromJSON' therefore fills 'ilmPolicyInfoId'
-- with a placeholder (@""@) that the list-decoding wrapper in
-- "Database.Bloodhound.Common.Requests" overrides with the actual key. As a
-- consequence, a standalone @decode . encode :: ILMPolicyInfo ->
-- Maybe ILMPolicyInfo@ does not preserve the id; round-trip the whole
-- @[ILMPolicyInfo]@ via 'getILMPolicy' instead.
--
-- The @GET \/explain@ response is shaped similarly but nested one level
-- deeper: @{\"indices\": {\<name\>: {...}}}@. Each inner body also
-- carries its own @index@ field, so 'ILMExplanation''s 'FromJSON' reads
-- it directly (no placeholder trick) and 'ILMExplanations's 'FromJSON'
-- just walks the @indices@ object's values.
module Database.Bloodhound.Internal.Versions.Common.Types.ILM
  ( ILMPolicyId (..),
    ILMPolicy (..),
    ILMPolicyInfo (..),
    ILMInUseBy (..),
    ILMPolicies (..),
    ILMExplanation (..),
    ILMExplanations (..),
    ILMExplainOptions (..),
    defaultILMExplainOptions,

    -- * ILM control (start/stop/status/move)
    ILMStepKey (..),
    MoveStepRequest (..),
    ILMOperationMode (..),
    ILMStatus (..),
    MigrateDataTiersRequest (..),
    defaultMigrateDataTiersRequest,
    MigrateDataTiersOptions (..),
    defaultMigrateDataTiersOptions,
    MigrateDataTiersResponse (..),

    -- * Optics
    ilmPolicyBodyLens,
    ilmPolicyInfoIdLens,
    ilmPolicyInfoVersionLens,
    ilmPolicyInfoModifiedDateLens,
    ilmPolicyInfoModifiedDateStringLens,
    ilmPolicyInfoPolicyLens,
    ilmPolicyInfoInUseByLens,
    ilmInUseByIndicesLens,
    ilmInUseByDataStreamsLens,
    ilmPoliciesListLens,
    ilmExplanationIndexLens,
    ilmExplanationManagedLens,
    ilmExplanationPolicyLens,
    ilmExplanationPhaseLens,
    ilmExplanationPhaseTimeLens,
    ilmExplanationPhaseTimeMillisLens,
    ilmExplanationActionLens,
    ilmExplanationActionTimeLens,
    ilmExplanationActionTimeMillisLens,
    ilmExplanationStepLens,
    ilmExplanationStepTimeLens,
    ilmExplanationStepTimeMillisLens,
    ilmExplanationStepInfoLens,
    ilmExplanationAgeLens,
    ilmExplanationLifecycleDateLens,
    ilmExplanationLifecycleDateMillisLens,
    ilmExplanationIndexCreationDateLens,
    ilmExplanationIndexCreationDateMillisLens,
    ilmExplanationTimeSinceIndexCreationLens,
    ilmExplanationsListLens,
    ilmeoOnlyErrorsLens,
    ilmeoOnlyManagedLens,
    ilmeoMasterTimeoutLens,
    ilmStepKeyPhaseLens,
    ilmStepKeyActionLens,
    ilmStepKeyNameLens,
    moveStepRequestCurrentStepLens,
    moveStepRequestNextStepLens,
    ilmStatusOperationModeLens,
    migrateDataTiersRequestLegacyTemplateToDeleteLens,
    migrateDataTiersRequestNodeAttributeLens,
    migrateDataTiersOptionsDryRunLens,
    migrateDataTiersResponseDryRunLens,
    migrateDataTiersResponseRemovedLegacyTemplateLens,
    migrateDataTiersResponseMigratedIlmPoliciesLens,
    migrateDataTiersResponseMigratedIndicesLens,
    migrateDataTiersResponseMigratedLegacyTemplatesLens,
    migrateDataTiersResponseMigratedComposableTemplatesLens,
    migrateDataTiersResponseMigratedComponentTemplatesLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes (IndexName, unIndexName)
import Database.Bloodhound.Internal.Versions.Common.Types.Units (TimeUnits)

-- | Identifies an ILM policy in the @\/_ilm\/policy\/{id}@ URL path. Wraps
-- 'Text' so it round-trips through JSON as a bare string but is distinct at
-- the Haskell type level from OpenSearch's 'PolicyId' (which is plugin-local).
newtype ILMPolicyId = ILMPolicyId {unILMPolicyId :: Text}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Request body of @PUT /_ilm/policy\/{id}@. ES wraps the actual policy
-- (phases, actions, ...) under a @policy@ field, so that is exactly what the
-- 'ToJSON' instance produces and what 'FromJSON' expects. The policy proper
-- is carried as an opaque 'Value' until a typed ILM policy schema lands
-- (tracked separately) — the same treatment already used for
-- 'ilmPolicyInfoPolicy'.
newtype ILMPolicy = ILMPolicy {unILMPolicy :: Value}
  deriving stock (Eq, Show)

instance ToJSON ILMPolicy where
  toJSON (ILMPolicy body) = object ["policy" .= body]

instance FromJSON ILMPolicy where
  parseJSON = withObject "ILMPolicy" $ \o -> ILMPolicy <$> o .: "policy"

-- | A single policy entry as returned by @GET /_ilm/policy[\/{id}]@. The
-- @policy@ sub-object is the full ILM policy body (phases, actions, ...) and
-- is carried as an opaque 'Value' until a typed ILM policy schema lands
-- (tracked separately).
data ILMPolicyInfo = ILMPolicyInfo
  { ilmPolicyInfoId :: ILMPolicyId,
    -- | @version@ is server-managed and may be @-1@ / absent for policies
    -- that have never been saved.
    ilmPolicyInfoVersion :: Maybe Int,
    -- | Epoch milliseconds. Negative or absent on unmodified policies.
    ilmPolicyInfoModifiedDate :: Maybe Int,
    ilmPolicyInfoModifiedDateString :: Maybe Text,
    ilmPolicyInfoPolicy :: Value,
    ilmPolicyInfoInUseBy :: Maybe ILMInUseBy
  }
  deriving stock (Eq, Show)

-- | The id is the JSON object key in the outer response, not a field inside
-- the value; 'ilmPolicyInfoId' is therefore filled with @""@ here and the
-- list-decoding wrapper in "Database.Bloodhound.Common.Requests" overwrites
-- it with the real key.
--
-- The @modified_date@ field is tolerant of both wire shapes seen across
-- supported ES versions: early 7.x emits it as an epoch-millis 'Number'
-- alongside a @modified_date_string@ sibling, while ES 7.17+ (and 8.x\/9.x)
-- emit it as an ISO-8601 'String' and drop the @*_string@ sibling. A
-- 'Number' populates 'ilmPolicyInfoModifiedDate'; a 'String' falls through
-- to 'ilmPolicyInfoModifiedDateString' (an explicit @modified_date_string@
-- sibling, when present, takes precedence on either path).
instance FromJSON ILMPolicyInfo where
  parseJSON = withObject "ILMPolicyInfo" $ \o -> do
    ilmPolicyInfoVersion <- o .:? "version"
    rawModifiedDate <- (o .:? "modified_date") :: Parser (Maybe Value)
    explicitDateString <- o .:? "modified_date_string"
    let (ilmPolicyInfoModifiedDate, inheritedDateString) =
          case rawModifiedDate of
            Just (Number n) -> (Just (round n), Nothing)
            Just (String s) -> (Nothing, Just s)
            _ -> (Nothing, Nothing)
        ilmPolicyInfoModifiedDateString = explicitDateString <|> inheritedDateString
    ilmPolicyInfoPolicy <- o .: "policy"
    ilmPolicyInfoInUseBy <- o .:? "in_use_by"
    return ILMPolicyInfo {ilmPolicyInfoId = ILMPolicyId "", ..}

instance ToJSON ILMPolicyInfo where
  toJSON ILMPolicyInfo {..} =
    omitNulls $
      catMaybes
        [ fmap ("version" .=) ilmPolicyInfoVersion,
          fmap ("modified_date" .=) ilmPolicyInfoModifiedDate,
          fmap ("modified_date_string" .=) ilmPolicyInfoModifiedDateString,
          Just ("policy" .= ilmPolicyInfoPolicy),
          fmap ("in_use_by" .=) ilmPolicyInfoInUseBy
        ]

-- | The @in_use_by@ field of an ILM policy response: which concrete indices
-- and data streams are currently managed by the policy. Both lists default
-- to @[]@ when the server omits them.
data ILMInUseBy = ILMInUseBy
  { ilmInUseByIndices :: [IndexName],
    ilmInUseByDataStreams :: [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON ILMInUseBy where
  parseJSON = withObject "ILMInUseBy" $ \o -> do
    ilmInUseByIndices <- o .:? "indices" .!= []
    ilmInUseByDataStreams <- o .:? "data_streams" .!= []
    return ILMInUseBy {..}

instance ToJSON ILMInUseBy where
  toJSON ILMInUseBy {..} =
    object
      [ "indices" .= ilmInUseByIndices,
        "data_streams" .= ilmInUseByDataStreams
      ]

-- | The response body of @GET /_ilm/policy[\/{id}]@. ES keys the response by
-- policy id, so the JSON is an object whose keys are ids and whose values are
-- the policy bodies. The 'FromJSON' walks the keys and folds each one into
-- the corresponding 'ILMPolicyInfo' (overriding the placeholder id set by
-- 'ILMPolicyInfo's own decoder). Round-trip the whole 'ILMPolicies' through
-- @encode . decode@ to preserve ids.
newtype ILMPolicies = ILMPolicies {unILMPolicies :: [ILMPolicyInfo]}
  deriving stock (Eq, Show)

instance FromJSON ILMPolicies where
  parseJSON = withObject "Collection of ILMPolicyInfo" parse
    where
      parse = fmap ILMPolicies . mapM stamp . KM.toList
      stamp (rawId, v) = do
        p <- parseJSON v
        return p {ilmPolicyInfoId = ILMPolicyId (toText rawId)}

instance ToJSON ILMPolicies where
  toJSON (ILMPolicies ps) =
    Object . KM.fromList $
      [ (fromText (unILMPolicyId (ilmPolicyInfoId p)), toJSON p)
        | p <- ps
      ]

-- Lenses

ilmPolicyBodyLens :: Lens' ILMPolicy Value
ilmPolicyBodyLens = lens unILMPolicy (\x y -> x {unILMPolicy = y})

ilmPolicyInfoIdLens :: Lens' ILMPolicyInfo ILMPolicyId
ilmPolicyInfoIdLens = lens ilmPolicyInfoId (\x y -> x {ilmPolicyInfoId = y})

ilmPolicyInfoVersionLens :: Lens' ILMPolicyInfo (Maybe Int)
ilmPolicyInfoVersionLens = lens ilmPolicyInfoVersion (\x y -> x {ilmPolicyInfoVersion = y})

ilmPolicyInfoModifiedDateLens :: Lens' ILMPolicyInfo (Maybe Int)
ilmPolicyInfoModifiedDateLens = lens ilmPolicyInfoModifiedDate (\x y -> x {ilmPolicyInfoModifiedDate = y})

ilmPolicyInfoModifiedDateStringLens :: Lens' ILMPolicyInfo (Maybe Text)
ilmPolicyInfoModifiedDateStringLens = lens ilmPolicyInfoModifiedDateString (\x y -> x {ilmPolicyInfoModifiedDateString = y})

ilmPolicyInfoPolicyLens :: Lens' ILMPolicyInfo Value
ilmPolicyInfoPolicyLens = lens ilmPolicyInfoPolicy (\x y -> x {ilmPolicyInfoPolicy = y})

ilmPolicyInfoInUseByLens :: Lens' ILMPolicyInfo (Maybe ILMInUseBy)
ilmPolicyInfoInUseByLens = lens ilmPolicyInfoInUseBy (\x y -> x {ilmPolicyInfoInUseBy = y})

ilmInUseByIndicesLens :: Lens' ILMInUseBy [IndexName]
ilmInUseByIndicesLens = lens ilmInUseByIndices (\x y -> x {ilmInUseByIndices = y})

ilmInUseByDataStreamsLens :: Lens' ILMInUseBy [Text]
ilmInUseByDataStreamsLens = lens ilmInUseByDataStreams (\x y -> x {ilmInUseByDataStreams = y})

ilmPoliciesListLens :: Lens' ILMPolicies [ILMPolicyInfo]
ilmPoliciesListLens = lens unILMPolicies (\(ILMPolicies _) y -> ILMPolicies y)

-- $ilm-explain
--
-- /Explain lifecycle state/ retrieves the per-index ILM status (managed
-- flag, current phase\/action\/step, age, error details, ...). One request
-- can cover many indices because the @index@ path segment accepts
-- wildcards and comma-lists; the response is therefore keyed by the
-- concrete matched index names.

-- | A single per-index entry in the @GET /_ilm/explain/{index}@ response.
-- Only 'ilmExplanationManaged' is reliably present; every other field is
-- 'Maybe' because Elasticsearch omits @phase@, @action@, @step@, ... on
-- indices that ILM is not currently driving. Time fields come in pairs:
-- an ISO-8601 @*_time@ \/ @*_date@ string alongside the matching
-- @*_millis@ epoch-milliseconds 'Int' — both are kept since callers
-- sometimes want one and sometimes the other.
--
-- The @step_info@ payload is a free-form object that ES only populates
-- when the current step is in an error state. It is carried as an opaque
-- 'Value' (matching 'ilmPolicyInfoPolicy') pending a typed schema.
data ILMExplanation = ILMExplanation
  { ilmExplanationIndex :: IndexName,
    ilmExplanationManaged :: Bool,
    ilmExplanationPolicy :: Maybe Text,
    -- | Current lifecycle phase: @new@, @hot@, @warm@, @cold@,
    -- @frozen@, @delete@, @complete@. Open-ended on the wire — parsed as
    -- 'Text' rather than an enum so future phases don't break decode.
    ilmExplanationPhase :: Maybe Text,
    ilmExplanationPhaseTime :: Maybe Text,
    ilmExplanationPhaseTimeMillis :: Maybe Int,
    ilmExplanationAction :: Maybe Text,
    ilmExplanationActionTime :: Maybe Text,
    ilmExplanationActionTimeMillis :: Maybe Int,
    ilmExplanationStep :: Maybe Text,
    ilmExplanationStepTime :: Maybe Text,
    ilmExplanationStepTimeMillis :: Maybe Int,
    ilmExplanationStepInfo :: Maybe Value,
    ilmExplanationAge :: Maybe Text,
    ilmExplanationLifecycleDate :: Maybe Text,
    ilmExplanationLifecycleDateMillis :: Maybe Int,
    ilmExplanationIndexCreationDate :: Maybe Text,
    ilmExplanationIndexCreationDateMillis :: Maybe Int,
    ilmExplanationTimeSinceIndexCreation :: Maybe Text
  }
  deriving stock (Eq, Show)

-- The ES per-index body always includes an @index@ field whose value
-- matches the outer @indices@ object key, so 'FromJSON' reads it
-- directly via 'IndexName's own validated parser. No placeholder trick
-- is needed (contrast with 'ILMPolicyInfo', whose id is only present as
-- the JSON object key and not inside the value).
instance FromJSON ILMExplanation where
  parseJSON = withObject "ILMExplanation" $ \o -> do
    ilmExplanationIndex <- o .: "index"
    ilmExplanationManaged <- o .: "managed"
    ilmExplanationPolicy <- o .:? "policy"
    ilmExplanationPhase <- o .:? "phase"
    ilmExplanationPhaseTime <- o .:? "phase_time"
    ilmExplanationPhaseTimeMillis <- o .:? "phase_time_millis"
    ilmExplanationAction <- o .:? "action"
    ilmExplanationActionTime <- o .:? "action_time"
    ilmExplanationActionTimeMillis <- o .:? "action_time_millis"
    ilmExplanationStep <- o .:? "step"
    ilmExplanationStepTime <- o .:? "step_time"
    ilmExplanationStepTimeMillis <- o .:? "step_time_millis"
    ilmExplanationStepInfo <- o .:? "step_info"
    ilmExplanationAge <- o .:? "age"
    ilmExplanationLifecycleDate <- o .:? "lifecycle_date"
    ilmExplanationLifecycleDateMillis <- o .:? "lifecycle_date_millis"
    ilmExplanationIndexCreationDate <- o .:? "index_creation_date"
    ilmExplanationIndexCreationDateMillis <- o .:? "index_creation_date_millis"
    ilmExplanationTimeSinceIndexCreation <- o .:? "time_since_index_creation"
    return ILMExplanation {..}

instance ToJSON ILMExplanation where
  toJSON ILMExplanation {..} =
    omitNulls $
      catMaybes
        [ Just ("index" .= ilmExplanationIndex),
          Just ("managed" .= ilmExplanationManaged),
          ("policy" .=) <$> ilmExplanationPolicy,
          ("phase" .=) <$> ilmExplanationPhase,
          ("phase_time" .=) <$> ilmExplanationPhaseTime,
          ("phase_time_millis" .=) <$> ilmExplanationPhaseTimeMillis,
          ("action" .=) <$> ilmExplanationAction,
          ("action_time" .=) <$> ilmExplanationActionTime,
          ("action_time_millis" .=) <$> ilmExplanationActionTimeMillis,
          ("step" .=) <$> ilmExplanationStep,
          ("step_time" .=) <$> ilmExplanationStepTime,
          ("step_time_millis" .=) <$> ilmExplanationStepTimeMillis,
          ("step_info" .=) <$> ilmExplanationStepInfo,
          ("age" .=) <$> ilmExplanationAge,
          ("lifecycle_date" .=) <$> ilmExplanationLifecycleDate,
          ("lifecycle_date_millis" .=) <$> ilmExplanationLifecycleDateMillis,
          ("index_creation_date" .=) <$> ilmExplanationIndexCreationDate,
          ("index_creation_date_millis" .=) <$> ilmExplanationIndexCreationDateMillis,
          ("time_since_index_creation" .=) <$> ilmExplanationTimeSinceIndexCreation
        ]

-- | Response body of @GET /_ilm/explain/{index}@. ES nests the per-index
-- entries under an @indices@ object whose keys are index names and whose
-- values are 'ILMExplanation' bodies. The 'FromJSON' simply decodes the
-- @indices@ object as a list of 'ILMExplanation' values, since each
-- inner body already carries its own @index@ field.
newtype ILMExplanations = ILMExplanations {unILMExplanations :: [ILMExplanation]}
  deriving stock (Eq, Show)

instance FromJSON ILMExplanations where
  parseJSON = withObject "ILMExplanations" $ \o -> do
    raw <- o .: "indices"
    ILMExplanations <$> withObject "Collection of ILMExplanation" parseValues raw
    where
      parseValues obj = mapM (parseJSON . snd) (KM.toList obj)

instance ToJSON ILMExplanations where
  toJSON (ILMExplanations es) =
    object
      [ "indices"
          .= Object
            ( KM.fromList
                [ (fromText (unIndexName (ilmExplanationIndex e)), toJSON e)
                  | e <- es
                ]
            )
      ]

-- | URI parameters accepted by @GET /_ilm/explain/{index}@:
--
-- * @only_errors@    — restrict the response to indices in an ILM error
--   state (policy missing or a step failing).
-- * @only_managed@   — restrict the response to indices ILM currently
--   manages.
-- * @master_timeout@ — time to wait for the master node, rendered via
--   'timeUnitsSuffix' (e.g. @('TimeUnitSeconds', 30)@ -> @30s@).
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/ilm-explain-lifecycle.html>.
data ILMExplainOptions = ILMExplainOptions
  { ilmeoOnlyErrors :: Maybe Bool,
    ilmeoOnlyManaged :: Maybe Bool,
    ilmeoMasterTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | The empty options record: no URI parameters are emitted, making
-- @'explainILMWith' 'defaultILMExplainOptions'@ byte-for-byte identical
-- to 'explainILM'.
defaultILMExplainOptions :: ILMExplainOptions
defaultILMExplainOptions =
  ILMExplainOptions
    { ilmeoOnlyErrors = Nothing,
      ilmeoOnlyManaged = Nothing,
      ilmeoMasterTimeout = Nothing
    }

-- ILMExplanation lenses

ilmExplanationIndexLens :: Lens' ILMExplanation IndexName
ilmExplanationIndexLens = lens ilmExplanationIndex (\x y -> x {ilmExplanationIndex = y})

ilmExplanationManagedLens :: Lens' ILMExplanation Bool
ilmExplanationManagedLens = lens ilmExplanationManaged (\x y -> x {ilmExplanationManaged = y})

ilmExplanationPolicyLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationPolicyLens = lens ilmExplanationPolicy (\x y -> x {ilmExplanationPolicy = y})

ilmExplanationPhaseLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationPhaseLens = lens ilmExplanationPhase (\x y -> x {ilmExplanationPhase = y})

ilmExplanationPhaseTimeLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationPhaseTimeLens = lens ilmExplanationPhaseTime (\x y -> x {ilmExplanationPhaseTime = y})

ilmExplanationPhaseTimeMillisLens :: Lens' ILMExplanation (Maybe Int)
ilmExplanationPhaseTimeMillisLens = lens ilmExplanationPhaseTimeMillis (\x y -> x {ilmExplanationPhaseTimeMillis = y})

ilmExplanationActionLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationActionLens = lens ilmExplanationAction (\x y -> x {ilmExplanationAction = y})

ilmExplanationActionTimeLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationActionTimeLens = lens ilmExplanationActionTime (\x y -> x {ilmExplanationActionTime = y})

ilmExplanationActionTimeMillisLens :: Lens' ILMExplanation (Maybe Int)
ilmExplanationActionTimeMillisLens = lens ilmExplanationActionTimeMillis (\x y -> x {ilmExplanationActionTimeMillis = y})

ilmExplanationStepLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationStepLens = lens ilmExplanationStep (\x y -> x {ilmExplanationStep = y})

ilmExplanationStepTimeLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationStepTimeLens = lens ilmExplanationStepTime (\x y -> x {ilmExplanationStepTime = y})

ilmExplanationStepTimeMillisLens :: Lens' ILMExplanation (Maybe Int)
ilmExplanationStepTimeMillisLens = lens ilmExplanationStepTimeMillis (\x y -> x {ilmExplanationStepTimeMillis = y})

ilmExplanationStepInfoLens :: Lens' ILMExplanation (Maybe Value)
ilmExplanationStepInfoLens = lens ilmExplanationStepInfo (\x y -> x {ilmExplanationStepInfo = y})

ilmExplanationAgeLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationAgeLens = lens ilmExplanationAge (\x y -> x {ilmExplanationAge = y})

ilmExplanationLifecycleDateLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationLifecycleDateLens = lens ilmExplanationLifecycleDate (\x y -> x {ilmExplanationLifecycleDate = y})

ilmExplanationLifecycleDateMillisLens :: Lens' ILMExplanation (Maybe Int)
ilmExplanationLifecycleDateMillisLens = lens ilmExplanationLifecycleDateMillis (\x y -> x {ilmExplanationLifecycleDateMillis = y})

ilmExplanationIndexCreationDateLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationIndexCreationDateLens = lens ilmExplanationIndexCreationDate (\x y -> x {ilmExplanationIndexCreationDate = y})

ilmExplanationIndexCreationDateMillisLens :: Lens' ILMExplanation (Maybe Int)
ilmExplanationIndexCreationDateMillisLens = lens ilmExplanationIndexCreationDateMillis (\x y -> x {ilmExplanationIndexCreationDateMillis = y})

ilmExplanationTimeSinceIndexCreationLens :: Lens' ILMExplanation (Maybe Text)
ilmExplanationTimeSinceIndexCreationLens = lens ilmExplanationTimeSinceIndexCreation (\x y -> x {ilmExplanationTimeSinceIndexCreation = y})

ilmExplanationsListLens :: Lens' ILMExplanations [ILMExplanation]
ilmExplanationsListLens = lens unILMExplanations (\(ILMExplanations _) y -> ILMExplanations y)

-- ILMExplainOptions lenses

ilmeoOnlyErrorsLens :: Lens' ILMExplainOptions (Maybe Bool)
ilmeoOnlyErrorsLens = lens ilmeoOnlyErrors (\x y -> x {ilmeoOnlyErrors = y})

ilmeoOnlyManagedLens :: Lens' ILMExplainOptions (Maybe Bool)
ilmeoOnlyManagedLens = lens ilmeoOnlyManaged (\x y -> x {ilmeoOnlyManaged = y})

ilmeoMasterTimeoutLens :: Lens' ILMExplainOptions (Maybe (TimeUnits, Word32))
ilmeoMasterTimeoutLens = lens ilmeoMasterTimeout (\x y -> x {ilmeoMasterTimeout = y})

-- $ilm-control
--
-- /ILM control/ endpoints drive the plugin's overall operation mode and
-- force individual indices between lifecycle steps. They are:
--
-- * @POST /_ilm/start@, @POST /_ilm/stop@ — start/stop the plugin
--   ('startILM', 'stopILM').
-- * @GET /_ilm/status@ — read the operation mode ('getILMStatus',
--   'ILMStatus' \/ 'ILMOperationMode').
-- * @POST /_ilm/move/{index}@ — force an index into a specific step
--   ('moveILMStep', 'MoveStepRequest' \/ 'ILMStepKey').
-- * @POST /_ilm/retry/{index}@ — retry an errored step ('retryILMStep').
-- * @POST /_ilm/remove/{index}@ — detach an index from ILM ('removeILM').
-- * @POST /_ilm/migrate_to_data_tiers@ — migrate node-attribute allocation
--   to data-tier routing ('migrateDataTiers', 'MigrateDataTiersRequest',
--   'MigrateDataTiersResponse').
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/ilm-start.html>,
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/ilm-stop.html>,
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/ilm-get-status.html>,
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/ilm-move-to-step.html>,
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/ilm-retry-policy.html>,
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/ilm-remove-policy.html>.

-- | A single step identifier inside a 'MoveStepRequest' body. Each of the
-- @current_step@ and @next_step@ objects in the @POST /_ilm/move/{index}@
-- request is one of these.
--
-- Note the wire-shape gotcha: the step identifier is carried under the
-- @name@ key (NOT @step@, unlike the 'ilmExplanationStep' field of the
-- /explain/ response — the two endpoints genuinely disagree). The
-- 'ToJSON'\/'FromJSON' instances below honour that.
--
-- Only the @phase@ is required; @action@ and @name@ are optional, and
-- ES will resolve a partial @next_step@ (phase-only, or phase+action) to
-- the first matching step in the policy.
data ILMStepKey = ILMStepKey
  { ilmStepKeyPhase :: Text,
    ilmStepKeyAction :: Maybe Text,
    -- | Step identifier. Rendered as the @name@ JSON key (see the note
    -- above).
    ilmStepKeyName :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON ILMStepKey where
  toJSON ILMStepKey {..} =
    omitNulls $
      catMaybes
        [ Just ("phase" .= ilmStepKeyPhase),
          ("action" .=) <$> ilmStepKeyAction,
          ("name" .=) <$> ilmStepKeyName
        ]

instance FromJSON ILMStepKey where
  parseJSON = withObject "ILMStepKey" $ \o -> do
    ilmStepKeyPhase <- o .: "phase"
    ilmStepKeyAction <- o .:? "action"
    ilmStepKeyName <- o .:? "name"
    return ILMStepKey {..}

-- | Request body of @POST /_ilm/move/{index}@. Forces the index from
-- 'moveStepRequestCurrentStep' into 'moveStepRequestNextStep'. Both
-- steps must be present in the request body (ES rejects a partial body),
-- though each individual 'ILMStepKey' may leave @action@\/@name@ absent.
data MoveStepRequest = MoveStepRequest
  { moveStepRequestCurrentStep :: ILMStepKey,
    moveStepRequestNextStep :: ILMStepKey
  }
  deriving stock (Eq, Show)

instance ToJSON MoveStepRequest where
  toJSON MoveStepRequest {..} =
    object
      [ "current_step" .= moveStepRequestCurrentStep,
        "next_step" .= moveStepRequestNextStep
      ]

instance FromJSON MoveStepRequest where
  parseJSON = withObject "MoveStepRequest" $ \o -> do
    moveStepRequestCurrentStep <- o .: "current_step"
    moveStepRequestNextStep <- o .: "next_step"
    return MoveStepRequest {..}

-- | The cluster-wide ILM operation mode returned by @GET /_ilm/status@.
-- ES exposes exactly three values, all in upper case; the
-- 'ToJSON'\/'FromJSON' instances honour that spelling. An unknown value
-- fails to decode (the enum has been stable since ILM shipped, so a new
-- mode would warrant a deliberate constructor addition here).
data ILMOperationMode
  = ILMOperationModeRunning
  | ILMOperationModeStopping
  | ILMOperationModeStopped
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON ILMOperationMode where
  toJSON ILMOperationModeRunning = String "RUNNING"
  toJSON ILMOperationModeStopping = String "STOPPING"
  toJSON ILMOperationModeStopped = String "STOPPED"

instance FromJSON ILMOperationMode where
  parseJSON = withText "ILMOperationMode" parseOperationMode
    where
      parseOperationMode "RUNNING" = pure ILMOperationModeRunning
      parseOperationMode "STOPPING" = pure ILMOperationModeStopping
      parseOperationMode "STOPPED" = pure ILMOperationModeStopped
      parseOperationMode other =
        fail ("unknown ILM operation_mode: " <> show other)

-- | Response body of @GET /_ilm/status@. Wraps the single
-- 'ilmStatusOperationMode' field.
newtype ILMStatus = ILMStatus {ilmStatusOperationMode :: ILMOperationMode}
  deriving stock (Eq, Show)

instance ToJSON ILMStatus where
  toJSON (ILMStatus mode) =
    object ["operation_mode" .= mode]

instance FromJSON ILMStatus where
  parseJSON = withObject "ILMStatus" $ \o ->
    ILMStatus <$> o .: "operation_mode"

-- | Optional body of @POST /_ilm/migrate_to_data_tiers@. Both fields are
-- optional: when omitted, Elasticsearch auto-detects the node attribute
-- from the cluster's existing index routing allocations and only deletes
-- a legacy template if it is unambiguously tied to the detected
-- attribute. Pass them explicitly to disambiguate multi-attribute
-- clusters or to name a specific legacy template to remove.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-ilm-migrate-to-data-tiers>.
data MigrateDataTiersRequest = MigrateDataTiersRequest
  { migrateDataTiersRequestLegacyTemplateToDelete :: Maybe Text,
    migrateDataTiersRequestNodeAttribute :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'migrateDataTiers' sends an empty body, letting ES auto-detect both
-- fields. Use the 'migrateDataTiersWith' builder to override them.
defaultMigrateDataTiersRequest :: MigrateDataTiersRequest
defaultMigrateDataTiersRequest =
  MigrateDataTiersRequest
    { migrateDataTiersRequestLegacyTemplateToDelete = Nothing,
      migrateDataTiersRequestNodeAttribute = Nothing
    }

instance ToJSON MigrateDataTiersRequest where
  toJSON MigrateDataTiersRequest {..} =
    omitNulls $
      catMaybes
        [ ("legacy_template_to_delete" .=)
            <$> migrateDataTiersRequestLegacyTemplateToDelete,
          ("node_attribute" .=) <$> migrateDataTiersRequestNodeAttribute
        ]

instance FromJSON MigrateDataTiersRequest where
  parseJSON = withObject "MigrateDataTiersRequest" $ \o -> do
    migrateDataTiersRequestLegacyTemplateToDelete <- o .:? "legacy_template_to_delete"
    migrateDataTiersRequestNodeAttribute <- o .:? "node_attribute"
    return MigrateDataTiersRequest {..}

-- | Optional URI parameters of @POST /_ilm/migrate_to_data_tiers@.
-- Currently only @dry_run@ is exposed; @master_timeout@ is tracked as a
-- follow-up (the same param is already modelled on 'ILMExplainOptions').
data MigrateDataTiersOptions = MigrateDataTiersOptions
  { migrateDataTiersOptionsDryRun :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | No options: ES performs the migration for real. Set
-- 'migrateDataTiersOptionsDryRun' = 'Just' 'True' to preview the
-- affected indices and templates without applying any change.
defaultMigrateDataTiersOptions :: MigrateDataTiersOptions
defaultMigrateDataTiersOptions = MigrateDataTiersOptions {migrateDataTiersOptionsDryRun = Nothing}

-- | Response body of @POST /_ilm/migrate_to_data_tiers@. ES returns a
-- flat object describing what was (or, with @dry_run=true@, what /would/
-- be) migrated. The @removed_legacy_template@ field is documented as
-- required but is absent when no legacy template was removed, so it is
-- decoded as 'Maybe' 'Text'. The @migrated_indices@ field has an unusual
-- union wire shape (@string | array[string]@): a single migrated index
-- comes back as a bare string rather than a one-element array. The
-- 'FromJSON' instance normalises both forms into a single
-- @['Text']@ list so callers never see the asymmetry; 'ToJSON' always
-- emits the array form.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-ilm-migrate-to-data-tiers>.
data MigrateDataTiersResponse = MigrateDataTiersResponse
  { migrateDataTiersResponseDryRun :: Bool,
    migrateDataTiersResponseRemovedLegacyTemplate :: Maybe Text,
    migrateDataTiersResponseMigratedIlmPolicies :: [Text],
    migrateDataTiersResponseMigratedIndices :: [Text],
    migrateDataTiersResponseMigratedLegacyTemplates :: [Text],
    migrateDataTiersResponseMigratedComposableTemplates :: [Text],
    migrateDataTiersResponseMigratedComponentTemplates :: [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON MigrateDataTiersResponse where
  toJSON MigrateDataTiersResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("dry_run" .= migrateDataTiersResponseDryRun),
          ("removed_legacy_template" .=)
            <$> migrateDataTiersResponseRemovedLegacyTemplate,
          Just ("migrated_ilm_policies" .= migrateDataTiersResponseMigratedIlmPolicies),
          Just ("migrated_indices" .= migrateDataTiersResponseMigratedIndices),
          Just ("migrated_legacy_templates" .= migrateDataTiersResponseMigratedLegacyTemplates),
          Just ("migrated_composable_templates" .= migrateDataTiersResponseMigratedComposableTemplates),
          Just ("migrated_component_templates" .= migrateDataTiersResponseMigratedComponentTemplates)
        ]

instance FromJSON MigrateDataTiersResponse where
  parseJSON = withObject "MigrateDataTiersResponse" $ \o -> do
    migrateDataTiersResponseDryRun <- o .: "dry_run"
    migrateDataTiersResponseRemovedLegacyTemplate <- o .:? "removed_legacy_template"
    migrateDataTiersResponseMigratedIlmPolicies <- o .:? "migrated_ilm_policies" .!= []
    migrateDataTiersResponseMigratedIndices <- parseIndicesField =<< o .:? "migrated_indices"
    migrateDataTiersResponseMigratedLegacyTemplates <- o .:? "migrated_legacy_templates" .!= []
    migrateDataTiersResponseMigratedComposableTemplates <- o .:? "migrated_composable_templates" .!= []
    migrateDataTiersResponseMigratedComponentTemplates <- o .:? "migrated_component_templates" .!= []
    return MigrateDataTiersResponse {..}
    where
      -- @migrated_indices@ has a union wire shape: @string | array[string]@.
      -- Normalise both forms (and an absent field) to @['Text']@.
      parseIndicesField Nothing = pure []
      parseIndicesField (Just (String s)) = pure [s]
      parseIndicesField (Just xs) = parseJSON xs

-- ILMStepKey lenses

ilmStepKeyPhaseLens :: Lens' ILMStepKey Text
ilmStepKeyPhaseLens = lens ilmStepKeyPhase (\x y -> x {ilmStepKeyPhase = y})

ilmStepKeyActionLens :: Lens' ILMStepKey (Maybe Text)
ilmStepKeyActionLens = lens ilmStepKeyAction (\x y -> x {ilmStepKeyAction = y})

ilmStepKeyNameLens :: Lens' ILMStepKey (Maybe Text)
ilmStepKeyNameLens = lens ilmStepKeyName (\x y -> x {ilmStepKeyName = y})

-- MoveStepRequest lenses

moveStepRequestCurrentStepLens :: Lens' MoveStepRequest ILMStepKey
moveStepRequestCurrentStepLens =
  lens moveStepRequestCurrentStep (\x y -> x {moveStepRequestCurrentStep = y})

moveStepRequestNextStepLens :: Lens' MoveStepRequest ILMStepKey
moveStepRequestNextStepLens =
  lens moveStepRequestNextStep (\x y -> x {moveStepRequestNextStep = y})

-- ILMStatus lens

ilmStatusOperationModeLens :: Lens' ILMStatus ILMOperationMode
ilmStatusOperationModeLens =
  lens ilmStatusOperationMode (\x y -> x {ilmStatusOperationMode = y})

-- MigrateDataTiers lenses

migrateDataTiersRequestLegacyTemplateToDeleteLens ::
  Lens' MigrateDataTiersRequest (Maybe Text)
migrateDataTiersRequestLegacyTemplateToDeleteLens =
  lens
    migrateDataTiersRequestLegacyTemplateToDelete
    (\x y -> x {migrateDataTiersRequestLegacyTemplateToDelete = y})

migrateDataTiersRequestNodeAttributeLens ::
  Lens' MigrateDataTiersRequest (Maybe Text)
migrateDataTiersRequestNodeAttributeLens =
  lens
    migrateDataTiersRequestNodeAttribute
    (\x y -> x {migrateDataTiersRequestNodeAttribute = y})

migrateDataTiersOptionsDryRunLens :: Lens' MigrateDataTiersOptions (Maybe Bool)
migrateDataTiersOptionsDryRunLens =
  lens
    migrateDataTiersOptionsDryRun
    (\x y -> x {migrateDataTiersOptionsDryRun = y})

migrateDataTiersResponseDryRunLens :: Lens' MigrateDataTiersResponse Bool
migrateDataTiersResponseDryRunLens =
  lens
    migrateDataTiersResponseDryRun
    (\x y -> x {migrateDataTiersResponseDryRun = y})

migrateDataTiersResponseRemovedLegacyTemplateLens ::
  Lens' MigrateDataTiersResponse (Maybe Text)
migrateDataTiersResponseRemovedLegacyTemplateLens =
  lens
    migrateDataTiersResponseRemovedLegacyTemplate
    (\x y -> x {migrateDataTiersResponseRemovedLegacyTemplate = y})

migrateDataTiersResponseMigratedIlmPoliciesLens ::
  Lens' MigrateDataTiersResponse [Text]
migrateDataTiersResponseMigratedIlmPoliciesLens =
  lens
    migrateDataTiersResponseMigratedIlmPolicies
    (\x y -> x {migrateDataTiersResponseMigratedIlmPolicies = y})

migrateDataTiersResponseMigratedIndicesLens ::
  Lens' MigrateDataTiersResponse [Text]
migrateDataTiersResponseMigratedIndicesLens =
  lens
    migrateDataTiersResponseMigratedIndices
    (\x y -> x {migrateDataTiersResponseMigratedIndices = y})

migrateDataTiersResponseMigratedLegacyTemplatesLens ::
  Lens' MigrateDataTiersResponse [Text]
migrateDataTiersResponseMigratedLegacyTemplatesLens =
  lens
    migrateDataTiersResponseMigratedLegacyTemplates
    (\x y -> x {migrateDataTiersResponseMigratedLegacyTemplates = y})

migrateDataTiersResponseMigratedComposableTemplatesLens ::
  Lens' MigrateDataTiersResponse [Text]
migrateDataTiersResponseMigratedComposableTemplatesLens =
  lens
    migrateDataTiersResponseMigratedComposableTemplates
    (\x y -> x {migrateDataTiersResponseMigratedComposableTemplates = y})

migrateDataTiersResponseMigratedComponentTemplatesLens ::
  Lens' MigrateDataTiersResponse [Text]
migrateDataTiersResponseMigratedComponentTemplatesLens =
  lens
    migrateDataTiersResponseMigratedComponentTemplates
    (\x y -> x {migrateDataTiersResponseMigratedComponentTemplates = y})
