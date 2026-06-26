{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Enrich
-- Description : Types for the Elasticsearch Enrich policy API
--
-- Defines the request and response shapes for the ES X-Pack Enrich policy
-- endpoints (under @\/_enrich\/policy*@). An enrich policy attaches a
-- follower lookup index built from a source index, letting documents
-- indexed into other indices be decorated with fields resolved by
-- matching a key (@match@, @geo_match@, @range@).
--
-- * @PUT /_enrich/policy/{policy_id}@ — create or update ('EnrichPolicy').
-- * @DELETE /_enrich/policy/{policy_id}@ — returns 'Acknowledged'.
-- * @GET /_enrich/policy[/{policy_id}]@ — 'EnrichPoliciesResponse'.
-- * @POST /_enrich/policy/{policy_id}/_execute@ — returns 'Acknowledged'
--   (with 'EnrichExecuteOptions' for @wait_for_completion@).
-- * @GET /_enrich/_execute_stats@ — 'EnrichExecuteStatsResponse'.
-- * @GET /_enrich/policy/{policy_id}/_execute_stats@ — same response
--   shape, filtered to one policy.
--
-- Enrich ships in Elasticsearch 7.5 and later and lives in the free
-- (basic) X-Pack tier; ES7\/ES8\/ES9 share the same wire surface, which
-- is why these types live in the Common layer alongside SLM\/ILM.
-- OpenSearch does not implement the enrich API, so calls against an
-- OpenSearch cluster will fail at runtime — the types are still hosted
-- under @Common@ to match the project's SLM\/DiskUsage precedent.
--
-- The policy body uses a @sum-type-as-object-key@ encoding: the policy
-- type name (@match@, @geo_match@, @range@) is the JSON object key and
-- the 'EnrichPolicyConfig' is its value. 'EnrichPolicyConfig' models the
-- stable enrich-specific fields (@indices@, @match_field@,
-- @enrich_fields@, optional @query@) and carries an @epcExtras@
-- 'KeyMap' catch-all so unknown sibling fields survive a round-trip
-- (the same strategy used by
-- "Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.MlAnomalyJobs").
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/enrich-apis.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Enrich
  ( -- * Identity
    EnrichPolicyId (..),

    -- * Policy type tag
    EnrichPolicyType (..),
    enrichPolicyTypeText,

    -- * Policy config (inner object)
    EnrichPolicyConfig (..),
    defaultEnrichPolicyConfig,
    enrichPolicyConfigIndicesLens,
    enrichPolicyConfigMatchFieldLens,
    enrichPolicyConfigEnrichFieldsLens,
    enrichPolicyConfigQueryLens,
    enrichPolicyConfigExtrasLens,

    -- * Policy (PUT body / GET @config@)
    EnrichPolicy (..),
    enrichPolicyTypeTagLens,
    enrichPolicyConfigLens,

    -- * GET response
    EnrichPolicyInfo (..),
    enrichPolicyInfoNameLens,
    enrichPolicyInfoPolicyLens,
    EnrichPoliciesResponse (..),
    enrichPoliciesResponseListLens,

    -- * Execute stats
    EnrichPolicyPhase (..),
    enrichPolicyPhaseText,
    EnrichExecuteStatsEntry (..),
    enrichExecuteStatsEntryPolicyLens,
    enrichExecuteStatsEntryLastExecutionTimeLens,
    enrichExecuteStatsEntryRunningPolicyIndexSearchLens,
    enrichExecuteStatsEntryPhaseLens,
    enrichExecuteStatsEntryExtrasLens,
    EnrichExecuteStatsResponse (..),
    enrichExecuteStatsResponseExecutorPoolLens,
    enrichExecuteStatsResponseStatsLens,

    -- * Execute options
    EnrichExecuteOptions (..),
    defaultEnrichExecuteOptions,
    enrichExecuteOptionsParams,
    enrichExecuteOptionsWaitForCompletionLens,
  )
where

import Data.Aeson
import Data.Aeson.Key (fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Data.Vector qualified as V
import Database.Bloodhound.Internal.Utils.Imports (Lens', Parser, lens, omitNulls)
import Database.Bloodhound.Internal.Versions.Common.Types.Indices
  ( IndexPattern (..),
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( FieldName (..),
  )

-- | Identifies an enrich policy in the @\/_enrich\/policy\/{policy_id}@
-- URL path. Wraps 'Text' so it round-trips through JSON as a bare string
-- but is distinct at the Haskell type level from SLM\/ILM policy ids.
newtype EnrichPolicyId = EnrichPolicyId {unEnrichPolicyId :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | The enrich policy type — the JSON object key that tags the policy
-- config in both the PUT body and the GET @config@ value. Documented
-- values: @match@, @geo_match@, @range@; the custom branch absorbs
-- anything newer (ES has historically added policy types under the same
-- envelope, e.g. future @mismatch@-style processors).
data EnrichPolicyType
  = EnrichPolicyTypeMatch
  | EnrichPolicyTypeGeoMatch
  | EnrichPolicyTypeRange
  | EnrichPolicyTypeCustom Text
  deriving stock (Eq, Show)

-- | The wire spelling of each 'EnrichPolicyType' — used both as the
-- object key on encode and to recognise the key on decode.
enrichPolicyTypeText :: EnrichPolicyType -> Text
enrichPolicyTypeText = \case
  EnrichPolicyTypeMatch -> "match"
  EnrichPolicyTypeGeoMatch -> "geo_match"
  EnrichPolicyTypeRange -> "range"
  EnrichPolicyTypeCustom t -> t

-- | The policy type tag serialises as a bare string (the same token used
-- as the object key by 'EnrichPolicy'). This instance lets the tag be
-- carried as a JSON value too; the policy body encoder still emits it as
-- the object key via 'enrichPolicyTypeText'.
instance ToJSON EnrichPolicyType where
  toJSON = toJSON . enrichPolicyTypeText

instance FromJSON EnrichPolicyType where
  parseJSON = withText "EnrichPolicyType" $ \t -> pure $
    case t of
      "match" -> EnrichPolicyTypeMatch
      "geo_match" -> EnrichPolicyTypeGeoMatch
      "range" -> EnrichPolicyTypeRange
      other -> EnrichPolicyTypeCustom other

-- | A single enrich policy config — the /inner/ object that is the value
-- of the type-tag key (@match@ \/ @geo_match@ \/ @range@) in the PUT
-- body and in the GET @config@ value. The stable enrich-specific fields
-- are typed; any unknown sibling fields are preserved in 'epcExtras' so
-- the structure round-trips through @encode . decode@ even when ES adds
-- new optional fields.
data EnrichPolicyConfig = EnrichPolicyConfig
  { -- | @indices@ — one or more source indices (or wildcard patterns
    -- such as @logs-*@). Accepted on decode either as a JSON array of
    -- strings or as a single bare string; always emitted as an array on
    -- encode.
    epcIndices :: NonEmpty IndexPattern,
    -- | @match_field@ — the field used as the lookup key in the source
    -- index.
    epcMatchField :: FieldName,
    -- | @enrich_fields@ — the fields copied from the source index into
    -- the follower enrich index. Accepted on decode either as an array
    -- or a single bare string; always emitted as an array on encode.
    epcEnrichFields :: NonEmpty FieldName,
    -- | @query@ — optional filter restricting which source documents are
    -- eligible. Carried as an opaque 'Value' because it is a standard
    -- ES query DSL body (callers build it with the typed 'Query' and
    -- 'toJSON' it in). This mirrors the SLM\/MlAnomalyJob precedent for
    -- non-category-specific nested bodies.
    epcQuery :: Maybe Value,
    -- | Catch-all for every other sibling field ES adds in future
    -- (@description@, @remote_indices@, ...) so decode is
    -- forward-compatible and @encode . decode@ round-trips.
    epcExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | A minimal config: one 'IndexPattern' and one 'FieldName' for both
-- @match_field@ and @enrich_fields@, no @query@, no extras. Intended as
-- a starting point callers then overwrite with the record lenses.
defaultEnrichPolicyConfig ::
  IndexPattern ->
  FieldName ->
  NonEmpty FieldName ->
  EnrichPolicyConfig
defaultEnrichPolicyConfig indices matchField enrichFields =
  EnrichPolicyConfig
    { epcIndices = indices :| [],
      epcMatchField = matchField,
      epcEnrichFields = enrichFields,
      epcQuery = Nothing,
      epcExtras = KM.empty
    }

-- Known keys inside the config object — used to split the decoded
-- 'Object' into the typed fields and the @epcExtras@ catch-all.
configKnownKeys :: [Key]
configKnownKeys = ["indices", "match_field", "enrich_fields", "query"]

instance FromJSON EnrichPolicyConfig where
  parseJSON = withObject "EnrichPolicyConfig" $ \o -> do
    indices <- parseIndices =<< o .:? "indices"
    matchField <- o .: "match_field"
    enrichFields <- parseFieldList "enrich_fields" =<< o .: "enrich_fields"
    query <- o .:? "query"
    let extras = KM.fromList . filter ((`notElem` configKnownKeys) . fst) $ KM.toList o
    pure EnrichPolicyConfig {epcIndices = indices, epcMatchField = matchField, epcEnrichFields = enrichFields, epcQuery = query, epcExtras = extras}
    where
      -- ES accepts @indices@ as either a JSON array or a single string.
      -- A single string is normalised to a one-element 'NonEmpty' list.
      parseIndices :: Maybe Value -> Parser (NonEmpty IndexPattern)
      parseIndices (Just (Array xs))
        | V.null xs = fail "enrich policy 'indices' array must be non-empty"
        | otherwise = toNonEmptyM (V.toList xs)
      parseIndices (Just v@(String _)) = (:| []) <$> parseJSON v
      parseIndices Nothing = fail "enrich policy is missing required 'indices'"
      parseIndices _ = fail "enrich policy 'indices' must be a string or array of strings"

      -- Generic non-empty list-of-strings parser used for both
      -- @enrich_fields@ (typed) and would-be-typed siblings. Accepts a
      -- single bare string as a one-element list.
      parseFieldList :: (FromJSON a) => String -> Value -> Parser (NonEmpty a)
      parseFieldList label (Array xs)
        | V.null xs = fail ("enrich policy '" <> label <> "' array must be non-empty")
        | otherwise = toNonEmptyM (V.toList xs)
      parseFieldList _ v@(String _) = (:| []) <$> parseJSON v
      parseFieldList label _ = fail ("enrich policy '" <> label <> "' must be a string or array of strings")

      -- Parse every element of a list, failing the whole parse if any
      -- element is malformed; the empty case was already excluded by the
      -- callers above, so 'NonEmpty' construction is total here.
      toNonEmptyM :: (FromJSON a) => [Value] -> Parser (NonEmpty a)
      toNonEmptyM [] = fail "enrich policy field: unexpected empty array"
      toNonEmptyM (h : rest) = (:|) <$> parseJSON h <*> traverse parseJSON rest

instance ToJSON EnrichPolicyConfig where
  toJSON EnrichPolicyConfig {..} =
    -- 'object' (not 'omitNulls') so the @epcExtras@ catch-all survives a
    -- round-trip even when it carries a @null@ or empty-array value — the
    -- documented forward-compat guarantee. The known fields are pre-filtered
    -- by 'catMaybes' (stripping 'Nothing's), so they never contribute a
    -- 'Null' here, and the extras have already had the known keys stripped
    -- on decode.
    object $
      catMaybes
        [ Just ("indices" .= NE.toList epcIndices),
          Just ("match_field" .= epcMatchField),
          Just ("enrich_fields" .= NE.toList epcEnrichFields),
          ("query" .=) <$> epcQuery
        ]
        -- Merge the extras catch-all last so caller-supplied keys are
        -- preserved verbatim; the four known keys above are deliberately
        -- not present in @epcExtras@ (the decoder strips them out).
        <> [toPair kv | kv <- KM.toList epcExtras]
    where
      toPair (k, v) = k .= v

-- | The PUT request body for @PUT /_enrich/policy/{policy_id}@ and the
-- @config@ value in the GET response. The policy type name is the JSON
-- object key and the 'EnrichPolicyConfig' is the (sole) value. There is
-- exactly one key on the wire.
data EnrichPolicy = EnrichPolicy
  { epTypeTag :: EnrichPolicyType,
    epConfig :: EnrichPolicyConfig
  }
  deriving stock (Eq, Show)

instance ToJSON EnrichPolicy where
  toJSON EnrichPolicy {..} =
    Object $
      KM.singleton
        (fromText (enrichPolicyTypeText epTypeTag))
        (toJSON epConfig)

instance FromJSON EnrichPolicy where
  parseJSON = withObject "EnrichPolicy" parse
    where
      parse o =
        case KM.toList o of
          [(k, v)] -> do
            cfg <- parseJSON v
            pure
              EnrichPolicy
                { epTypeTag = parseTypeKey (toText k),
                  epConfig = cfg
                }
          [] -> fail "enrich policy body must have exactly one type key, got an empty object"
          _ -> fail ("enrich policy body must have exactly one type key, got " <> show (length (KM.toList o)) <> " keys")

      parseTypeKey :: Text -> EnrichPolicyType
      parseTypeKey "match" = EnrichPolicyTypeMatch
      parseTypeKey "geo_match" = EnrichPolicyTypeGeoMatch
      parseTypeKey "range" = EnrichPolicyTypeRange
      parseTypeKey other = EnrichPolicyTypeCustom other

-- | A single policy entry as returned by @GET /_enrich/policy[/{id}]@.
-- The @config@ sub-object is the full 'EnrichPolicy' body (type tag +
-- config) and @name@ is the policy id.
data EnrichPolicyInfo = EnrichPolicyInfo
  { epiName :: EnrichPolicyId,
    epiPolicy :: EnrichPolicy
  }
  deriving stock (Eq, Show)

instance FromJSON EnrichPolicyInfo where
  parseJSON = withObject "EnrichPolicyInfo" $ \o -> do
    name <- o .: "name"
    policy <- o .: "config"
    pure EnrichPolicyInfo {epiName = name, epiPolicy = policy}

instance ToJSON EnrichPolicyInfo where
  toJSON EnrichPolicyInfo {..} =
    object
      [ "name" .= epiName,
        "config" .= epiPolicy
      ]

-- | Response body of @GET /_enrich/policy[/{id}]@: a @policies@ array of
-- 'EnrichPolicyInfo' entries.
newtype EnrichPoliciesResponse = EnrichPoliciesResponse
  { unEnrichPoliciesResponse :: [EnrichPolicyInfo]
  }
  deriving stock (Eq, Show)

instance FromJSON EnrichPoliciesResponse where
  parseJSON = withObject "EnrichPoliciesResponse" $ \o ->
    EnrichPoliciesResponse <$> o .: "policies"

instance ToJSON EnrichPoliciesResponse where
  toJSON (EnrichPoliciesResponse ps) =
    object ["policies" .= ps]

-- | The @phase@ of an enrich policy execution as returned by
-- @GET /_enrich/.../_execute_stats@. Documented values: @ENDED@,
-- @RUNNING@; the custom branch absorbs anything newer.
data EnrichPolicyPhase
  = EnrichPolicyPhaseEnded
  | EnrichPolicyPhaseRunning
  | EnrichPolicyPhaseCustom Text
  deriving stock (Eq, Show)

enrichPolicyPhaseText :: EnrichPolicyPhase -> Text
enrichPolicyPhaseText = \case
  EnrichPolicyPhaseEnded -> "ENDED"
  EnrichPolicyPhaseRunning -> "RUNNING"
  EnrichPolicyPhaseCustom t -> t

instance ToJSON EnrichPolicyPhase where
  toJSON = toJSON . enrichPolicyPhaseText

instance FromJSON EnrichPolicyPhase where
  parseJSON = withText "EnrichPolicyPhase" $ \t -> pure $
    case t of
      "ENDED" -> EnrichPolicyPhaseEnded
      "RUNNING" -> EnrichPolicyPhaseRunning
      other -> EnrichPolicyPhaseCustom other

-- | One entry of the @execute_stats@ array. @last_execution_time@ is
-- carried as a raw 'Value' because ES 7.x emits it as epoch-millis
-- while 8.x\/9.x emit an ISO-8601 string — the 'Maybe' 'Value' on
-- 'eseeLastExecutionTime' tolerates both shapes
-- without forcing a lossy conversion. Unknown sibling fields are
-- preserved in 'eseeExtras'.
data EnrichExecuteStatsEntry = EnrichExecuteStatsEntry
  { eseePolicy :: EnrichPolicyId,
    -- | Epoch milliseconds (ES 7.x) or ISO-8601 string (ES 8.x\/9.x).
    -- Carried as a raw 'Value' to tolerate both shapes; absent before
    -- the first execution.
    eseeLastExecutionTime :: Maybe Value,
    eseeRunningPolicyIndexSearch :: Maybe Bool,
    eseePhase :: Maybe EnrichPolicyPhase,
    eseeExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

executeStatsEntryKnownKeys :: [Key]
executeStatsEntryKnownKeys =
  ["policy", "last_execution_time", "running_policy_index_search", "phase"]

instance FromJSON EnrichExecuteStatsEntry where
  parseJSON = withObject "EnrichExecuteStatsEntry" $ \o -> do
    policy <- o .: "policy"
    lastExecutionTime <- o .:? "last_execution_time"
    running <- o .:? "running_policy_index_search"
    phase <- o .:? "phase"
    let extras =
          KM.fromList $
            filter ((`notElem` executeStatsEntryKnownKeys) . fst) $
              KM.toList o
    pure
      EnrichExecuteStatsEntry
        { eseePolicy = policy,
          eseeLastExecutionTime = lastExecutionTime,
          eseeRunningPolicyIndexSearch = running,
          eseePhase = phase,
          eseeExtras = extras
        }

instance ToJSON EnrichExecuteStatsEntry where
  toJSON EnrichExecuteStatsEntry {..} =
    -- 'object' (not 'omitNulls') so the @eseeExtras@ catch-all survives a
    -- round-trip even when it carries a @null@ or empty-array value. The
    -- known fields are pre-filtered by 'catMaybes' (stripping 'Nothing's).
    object $
      catMaybes
        [ Just ("policy" .= eseePolicy),
          ("last_execution_time" .=) <$> eseeLastExecutionTime,
          ("running_policy_index_search" .=) <$> eseeRunningPolicyIndexSearch,
          ("phase" .=) <$> eseePhase
        ]
        <> [toPair kv | kv <- KM.toList eseeExtras]
    where
      toPair (k, v) = k .= v

-- | Response body of @GET /_enrich/_execute_stats@ (and the per-policy
-- @GET /_enrich/policy/{id}/_execute_stats@ variant): the
-- @executor_pool@ name plus the @execute_stats@ array.
data EnrichExecuteStatsResponse = EnrichExecuteStatsResponse
  { eesrExecutorPool :: Maybe Text,
    eesrStats :: [EnrichExecuteStatsEntry]
  }
  deriving stock (Eq, Show)

instance FromJSON EnrichExecuteStatsResponse where
  parseJSON = withObject "EnrichExecuteStatsResponse" $ \o -> do
    executorPool <- o .:? "executor_pool"
    stats <- fromMaybe [] <$> (o .:? "execute_stats")
    pure
      EnrichExecuteStatsResponse
        { eesrExecutorPool = executorPool,
          eesrStats = stats
        }

instance ToJSON EnrichExecuteStatsResponse where
  toJSON EnrichExecuteStatsResponse {..} =
    omitNulls $
      catMaybes
        [ ("executor_pool" .=) <$> eesrExecutorPool,
          Just ("execute_stats" .= eesrStats)
        ]

-- | URI parameters accepted by @POST /_enrich/policy/{policy_id}/_execute@.
-- Only @wait_for_completion@ is documented for the execute endpoint; it
-- defaults to @true@ on the server, which makes the call synchronous and
-- returns 'Acknowledged'. When set to @false@ ES returns a task handle
-- instead — callers that need that shape should decode the raw body
-- separately.
data EnrichExecuteOptions = EnrichExecuteOptions
  { eeoWaitForCompletion :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | An empty options record — encodes to no query string, reproducing
-- the parameterless 'executeEnrichPolicy'.
defaultEnrichExecuteOptions :: EnrichExecuteOptions
defaultEnrichExecuteOptions =
  EnrichExecuteOptions
    { eeoWaitForCompletion = Nothing
    }

-- | Render an 'EnrichExecuteOptions' as a @(key, value)@ list for
-- 'withQueries'. 'Nothing' fields are omitted.
enrichExecuteOptionsParams :: EnrichExecuteOptions -> [(Text, Maybe Text)]
enrichExecuteOptionsParams EnrichExecuteOptions {..} =
  catMaybes
    [ ("wait_for_completion",) . Just . boolText <$> eeoWaitForCompletion
    ]
  where
    boolText True = "true"
    boolText False = "false"

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

enrichPolicyConfigIndicesLens ::
  Lens' EnrichPolicyConfig (NonEmpty IndexPattern)
enrichPolicyConfigIndicesLens =
  lens epcIndices (\x y -> x {epcIndices = y})

enrichPolicyConfigMatchFieldLens ::
  Lens' EnrichPolicyConfig FieldName
enrichPolicyConfigMatchFieldLens =
  lens epcMatchField (\x y -> x {epcMatchField = y})

enrichPolicyConfigEnrichFieldsLens ::
  Lens' EnrichPolicyConfig (NonEmpty FieldName)
enrichPolicyConfigEnrichFieldsLens =
  lens epcEnrichFields (\x y -> x {epcEnrichFields = y})

enrichPolicyConfigQueryLens ::
  Lens' EnrichPolicyConfig (Maybe Value)
enrichPolicyConfigQueryLens =
  lens epcQuery (\x y -> x {epcQuery = y})

enrichPolicyConfigExtrasLens ::
  Lens' EnrichPolicyConfig (KeyMap Value)
enrichPolicyConfigExtrasLens =
  lens epcExtras (\x y -> x {epcExtras = y})

enrichPolicyTypeTagLens :: Lens' EnrichPolicy EnrichPolicyType
enrichPolicyTypeTagLens =
  lens epTypeTag (\x y -> x {epTypeTag = y})

enrichPolicyConfigLens :: Lens' EnrichPolicy EnrichPolicyConfig
enrichPolicyConfigLens =
  lens epConfig (\x y -> x {epConfig = y})

enrichPolicyInfoNameLens :: Lens' EnrichPolicyInfo EnrichPolicyId
enrichPolicyInfoNameLens =
  lens epiName (\x y -> x {epiName = y})

enrichPolicyInfoPolicyLens :: Lens' EnrichPolicyInfo EnrichPolicy
enrichPolicyInfoPolicyLens =
  lens epiPolicy (\x y -> x {epiPolicy = y})

enrichPoliciesResponseListLens ::
  Lens' EnrichPoliciesResponse [EnrichPolicyInfo]
enrichPoliciesResponseListLens =
  lens
    unEnrichPoliciesResponse
    (\_ y -> EnrichPoliciesResponse y)

enrichExecuteStatsEntryPolicyLens ::
  Lens' EnrichExecuteStatsEntry EnrichPolicyId
enrichExecuteStatsEntryPolicyLens =
  lens eseePolicy (\x y -> x {eseePolicy = y})

enrichExecuteStatsEntryLastExecutionTimeLens ::
  Lens' EnrichExecuteStatsEntry (Maybe Value)
enrichExecuteStatsEntryLastExecutionTimeLens =
  lens eseeLastExecutionTime (\x y -> x {eseeLastExecutionTime = y})

enrichExecuteStatsEntryRunningPolicyIndexSearchLens ::
  Lens' EnrichExecuteStatsEntry (Maybe Bool)
enrichExecuteStatsEntryRunningPolicyIndexSearchLens =
  lens
    eseeRunningPolicyIndexSearch
    (\x y -> x {eseeRunningPolicyIndexSearch = y})

enrichExecuteStatsEntryPhaseLens ::
  Lens' EnrichExecuteStatsEntry (Maybe EnrichPolicyPhase)
enrichExecuteStatsEntryPhaseLens =
  lens eseePhase (\x y -> x {eseePhase = y})

enrichExecuteStatsEntryExtrasLens ::
  Lens' EnrichExecuteStatsEntry (KeyMap Value)
enrichExecuteStatsEntryExtrasLens =
  lens eseeExtras (\x y -> x {eseeExtras = y})

enrichExecuteStatsResponseExecutorPoolLens ::
  Lens' EnrichExecuteStatsResponse (Maybe Text)
enrichExecuteStatsResponseExecutorPoolLens =
  lens eesrExecutorPool (\x y -> x {eesrExecutorPool = y})

enrichExecuteStatsResponseStatsLens ::
  Lens' EnrichExecuteStatsResponse [EnrichExecuteStatsEntry]
enrichExecuteStatsResponseStatsLens =
  lens eesrStats (\x y -> x {eesrStats = y})

enrichExecuteOptionsWaitForCompletionLens ::
  Lens' EnrichExecuteOptions (Maybe Bool)
enrichExecuteOptionsWaitForCompletionLens =
  lens eeoWaitForCompletion (\x y -> x {eeoWaitForCompletion = y})
