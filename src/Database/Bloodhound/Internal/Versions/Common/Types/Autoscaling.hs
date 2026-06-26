{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Autoscaling
-- Description : Types for the Elasticsearch X-Pack Autoscaling API
--
-- Defines the request and response shapes for the ES X-Pack Autoscaling
-- endpoints (under @\/_autoscaling\/*@). Autoscaling lets an orchestration
-- layer (Elasticsearch Service, Elastic Cloud Enterprise, Elastic Cloud on
-- Kubernetes) ask Elasticsearch how big each node tier should be; a policy
-- names a set of node @roles@ and a bag of @deciders@ that compute the
-- required capacity.
--
-- * @PUT /_autoscaling/policy/{name}@ — create or update ('AutoscalingPolicy'),
--   returns 'Acknowledged'.
-- * @GET /_autoscaling/policy/{name}@ — 'AutoscalingPolicy'.
-- * @DELETE /_autoscaling/policy/{name}@ — returns 'Acknowledged'.
-- * @GET /_autoscaling/capacity@ — 'AutoscalingCapacity'.
--
-- Autoscaling ships in Elasticsearch 7.x and later (X-Pack, indirect-use by
-- cloud orchestrators) and shares its wire surface across ES7\/ES8\/ES9,
-- which is why these types live in the Common layer alongside SLM\/ILM\/Enrich.
-- OpenSearch does not implement the autoscaling API, so calls against an
-- OpenSearch cluster will fail at runtime — the types are still hosted under
-- @Common@ to match the project's SLM\/Enrich precedent.
--
-- The capacity response carries a number of loosely-specified,
-- decider-specific objects (notably @reason_details@, which the docs state is
-- not subject to backwards-compatibility guarantees). The stable, documented
-- fields are typed; volatile sibling fields are preserved in per-record
-- @extras@ 'KeyMap' catch-alls so the structure round-trips through
-- @encode . decode@ even when ES adds new optional fields.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/autoscaling-apis.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Autoscaling
  ( -- * Policy identity
    AutoscalingPolicyName (..),

    -- * Policy (PUT body / GET response)
    AutoscalingPolicy (..),
    defaultAutoscalingPolicy,
    autoscalingPolicyRolesLens,
    autoscalingPolicyDecidersLens,
    autoscalingPolicyExtrasLens,

    -- * Capacity (GET /_autoscaling/capacity)
    AutoscalingCapacity (..),
    autoscalingCapacityPoliciesLens,
    AutoscalingCapacityPolicy (..),
    autoscalingCapacityPolicyRequiredCapacityLens,
    autoscalingCapacityPolicyCurrentCapacityLens,
    autoscalingCapacityPolicyCurrentNodesLens,
    autoscalingCapacityPolicyDecidersLens,
    autoscalingCapacityPolicyExtrasLens,
    CapacitySize (..),
    capacitySizeNodeLens,
    capacitySizeTotalLens,
    capacitySizeExtrasLens,
    AutoscalingResource (..),
    autoscalingResourceStorageLens,
    autoscalingResourceMemoryLens,
    autoscalingResourceExtrasLens,
    AutoscalingCurrentNode (..),
    autoscalingCurrentNodeNameLens,
    autoscalingCurrentNodeExtrasLens,
    AutoscalingDeciderResult (..),
    autoscalingDeciderResultRequiredCapacityLens,
    autoscalingDeciderResultReasonSummaryLens,
    autoscalingDeciderResultReasonDetailsLens,
    autoscalingDeciderResultExtrasLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Int (Int64)
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)

-- | Names an autoscaling policy in the
-- @\/_autoscaling\/policy\/{name}@ URL path. Wraps 'Text' so it round-trips
-- through JSON as a bare string but is distinct at the Haskell type level
-- from other policy ids (SLM\/ILM\/Enrich).
newtype AutoscalingPolicyName = AutoscalingPolicyName
  { unAutoscalingPolicyName :: Text
  }
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

------------------------------------------------------------------------------
-- Policy
------------------------------------------------------------------------------

-- Known keys inside the policy object — used to split the decoded 'Object'
-- into the typed fields and the @apExtras@ catch-all.
policyKnownKeys :: [Key]
policyKnownKeys = ["roles", "deciders"]

-- | An autoscaling policy — the PUT request body for
-- @PUT /_autoscaling/policy/{name}@ and the verbatim body returned by
-- @GET /_autoscaling/policy/{name}@.
--
-- * @roles@ names the node roles the policy governs (e.g. @"data_hot"@,
--   @"data_content"@); an empty list is a valid (if unusual) policy that
--   matches no nodes.
-- * @deciders@ maps decider names to their decider-specific config objects
--   (e.g. @{"fixed": {}}@). Carried as an opaque 'KeyMap' 'Value' because
--   each decider owns its own schema and ES may add new deciders; this
--   mirrors the SLM\/Enrich precedent for category-specific nested bodies.
--
-- Unknown sibling fields are preserved in 'apExtras' so the structure
-- round-trips through @encode . decode@ even when ES adds new optional
-- fields.
data AutoscalingPolicy = AutoscalingPolicy
  { apRoles :: [Text],
    apDeciders :: KeyMap Value,
    apExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | A minimal empty policy (no roles, no deciders, no extras). Intended as a
-- starting point callers then overwrite with the record lenses. ES rejects a
-- policy without @deciders@ on PUT, so callers must populate at least one
-- decider before sending.
defaultAutoscalingPolicy :: AutoscalingPolicy
defaultAutoscalingPolicy =
  AutoscalingPolicy
    { apRoles = [],
      apDeciders = KM.empty,
      apExtras = KM.empty
    }

instance FromJSON AutoscalingPolicy where
  parseJSON = withObject "AutoscalingPolicy" $ \o -> do
    roles <- fromMaybe [] <$> (o .:? "roles")
    deciders <- fromMaybe KM.empty <$> (o .:? "deciders")
    let extras =
          KM.fromList $
            filter ((`notElem` policyKnownKeys) . fst) $
              KM.toList o
    pure
      AutoscalingPolicy
        { apRoles = roles,
          apDeciders = deciders,
          apExtras = extras
        }

instance ToJSON AutoscalingPolicy where
  toJSON AutoscalingPolicy {..} =
    -- 'object' (not 'omitNulls') so the @apExtras@ catch-all survives a
    -- round-trip even when it carries a @null@ or empty-array value. The two
    -- known fields are emitted unconditionally per the documented wire shape;
    -- @apExtras@ has already had the known keys stripped on decode.
    object $
      [ "roles" .= apRoles,
        "deciders" .= apDeciders
      ]
        <> [toPair kv | kv <- KM.toList apExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Capacity
------------------------------------------------------------------------------

-- | Response body of @GET /_autoscaling/capacity@: a @policies@ map keyed by
-- policy name. Carried as a 'KeyMap' because the policy names are dynamic
-- object keys (there is no stable enumerated set).
newtype AutoscalingCapacity = AutoscalingCapacity
  { acPolicies :: KeyMap AutoscalingCapacityPolicy
  }
  deriving stock (Eq, Show)

instance FromJSON AutoscalingCapacity where
  parseJSON = withObject "AutoscalingCapacity" $ \o -> do
    policies <- fromMaybe KM.empty <$> (o .:? "policies")
    pure AutoscalingCapacity {acPolicies = policies}

instance ToJSON AutoscalingCapacity where
  toJSON (AutoscalingCapacity policies) =
    object ["policies" .= policies]

-- Known keys inside a per-policy capacity object.
capacityPolicyKnownKeys :: [Key]
capacityPolicyKnownKeys =
  ["required_capacity", "current_capacity", "current_nodes", "deciders"]

-- | The capacity result for a single policy, as nested under
-- @policies.<name>@ in the 'AutoscalingCapacity' response.
--
-- * @required_capacity@ — the capacity ES says the tier needs (the max across
--   all enabled deciders).
-- * @current_capacity@ — the capacity of the nodes ES currently bases its
--   calculation on.
-- * @current_nodes@ — the nodes used for the capacity calculation; callers
--   should verify these match the operator's view of the cluster.
-- * @deciders@ — per-decider capacity results, useful for diagnosing how the
--   outer @required_capacity@ was derived (diagnostic only).
--
-- Unknown sibling fields are preserved in 'acpExtras'.
data AutoscalingCapacityPolicy = AutoscalingCapacityPolicy
  { acpRequiredCapacity :: Maybe CapacitySize,
    acpCurrentCapacity :: Maybe CapacitySize,
    acpCurrentNodes :: Maybe [AutoscalingCurrentNode],
    acpDeciders :: Maybe (KeyMap AutoscalingDeciderResult),
    acpExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

instance FromJSON AutoscalingCapacityPolicy where
  parseJSON = withObject "AutoscalingCapacityPolicy" $ \o -> do
    requiredCapacity <- o .:? "required_capacity"
    currentCapacity <- o .:? "current_capacity"
    currentNodes <- o .:? "current_nodes"
    deciders <- o .:? "deciders"
    let extras =
          KM.fromList $
            filter ((`notElem` capacityPolicyKnownKeys) . fst) $
              KM.toList o
    pure
      AutoscalingCapacityPolicy
        { acpRequiredCapacity = requiredCapacity,
          acpCurrentCapacity = currentCapacity,
          acpCurrentNodes = currentNodes,
          acpDeciders = deciders,
          acpExtras = extras
        }

instance ToJSON AutoscalingCapacityPolicy where
  toJSON AutoscalingCapacityPolicy {..} =
    object $
      catMaybes
        [ ("required_capacity" .=) <$> acpRequiredCapacity,
          ("current_capacity" .=) <$> acpCurrentCapacity,
          ("current_nodes" .=) <$> acpCurrentNodes,
          ("deciders" .=) <$> acpDeciders
        ]
        <> [toPair kv | kv <- KM.toList acpExtras]
    where
      toPair (k, v) = k .= v

-- Known keys inside a capacity size object (@node@ \/ @total@ envelope).
capacitySizeKnownKeys :: [Key]
capacitySizeKnownKeys = ["node", "total"]

-- | A capacity envelope holding a per-node and a total 'AutoscalingResource'.
-- Used for both @required_capacity@ and @current_capacity@ in
-- 'AutoscalingCapacityPolicy' and for each decider's @required_capacity@ in
-- 'AutoscalingDeciderResult'.
data CapacitySize = CapacitySize
  { capNode :: Maybe AutoscalingResource,
    capTotal :: Maybe AutoscalingResource,
    capExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

instance FromJSON CapacitySize where
  parseJSON = withObject "CapacitySize" $ \o -> do
    node <- o .:? "node"
    total <- o .:? "total"
    let extras =
          KM.fromList $
            filter ((`notElem` capacitySizeKnownKeys) . fst) $
              KM.toList o
    pure
      CapacitySize
        { capNode = node,
          capTotal = total,
          capExtras = extras
        }

instance ToJSON CapacitySize where
  toJSON CapacitySize {..} =
    object $
      catMaybes
        [ ("node" .=) <$> capNode,
          ("total" .=) <$> capTotal
        ]
        <> [toPair kv | kv <- KM.toList capExtras]
    where
      toPair (k, v) = k .= v

-- Known keys inside a resource object (@storage@ \/ @memory@ envelope).
resourceKnownKeys :: [Key]
resourceKnownKeys = ["storage", "memory"]

-- | A storage\/memory byte pair. Both fields are optional byte counts
-- (Int64): ES omits a field when it has no opinion for that resource.
-- Unknown sibling fields are preserved in 'arExtras'.
data AutoscalingResource = AutoscalingResource
  { arStorage :: Maybe Int64,
    arMemory :: Maybe Int64,
    arExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

instance FromJSON AutoscalingResource where
  parseJSON = withObject "AutoscalingResource" $ \o -> do
    storage <- o .:? "storage"
    memory <- o .:? "memory"
    let extras =
          KM.fromList $
            filter ((`notElem` resourceKnownKeys) . fst) $
              KM.toList o
    pure
      AutoscalingResource
        { arStorage = storage,
          arMemory = memory,
          arExtras = extras
        }

instance ToJSON AutoscalingResource where
  toJSON AutoscalingResource {..} =
    object $
      catMaybes
        [ ("storage" .=) <$> arStorage,
          ("memory" .=) <$> arMemory
        ]
        <> [toPair kv | kv <- KM.toList arExtras]
    where
      toPair (k, v) = k .= v

-- Known keys inside a @current_nodes@ element.
currentNodeKnownKeys :: [Key]
currentNodeKnownKeys = ["name"]

-- | A single entry of the @current_nodes@ array. Only @name@ is documented;
-- any sibling fields are preserved in 'acndExtras'.
data AutoscalingCurrentNode = AutoscalingCurrentNode
  { acndName :: Text,
    acndExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

instance FromJSON AutoscalingCurrentNode where
  parseJSON = withObject "AutoscalingCurrentNode" $ \o -> do
    name <- o .: "name"
    let extras =
          KM.fromList $
            filter ((`notElem` currentNodeKnownKeys) . fst) $
              KM.toList o
    pure
      AutoscalingCurrentNode
        { acndName = name,
          acndExtras = extras
        }

instance ToJSON AutoscalingCurrentNode where
  toJSON AutoscalingCurrentNode {..} =
    object $
      ["name" .= acndName]
        <> [toPair kv | kv <- KM.toList acndExtras]
    where
      toPair (k, v) = k .= v

-- Known keys inside a per-decider result object.
deciderResultKnownKeys :: [Key]
deciderResultKnownKeys =
  ["required_capacity", "reason_summary", "reason_details"]

-- | The capacity result for a single decider, as nested under
-- @deciders.<decider_name>@. @reason_summary@ is a human-readable
-- explanation; @reason_details@ is a per-decider structure the docs state
-- should not be relied on for application purposes and is not subject to
-- backwards-compatibility guarantees, hence the opaque 'Value'. Unknown
-- sibling fields are preserved in 'adrExtras'.
data AutoscalingDeciderResult = AutoscalingDeciderResult
  { adrRequiredCapacity :: Maybe CapacitySize,
    adrReasonSummary :: Maybe Text,
    adrReasonDetails :: Maybe Value,
    adrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

instance FromJSON AutoscalingDeciderResult where
  parseJSON = withObject "AutoscalingDeciderResult" $ \o -> do
    requiredCapacity <- o .:? "required_capacity"
    reasonSummary <- o .:? "reason_summary"
    reasonDetails <- o .:? "reason_details"
    let extras =
          KM.fromList $
            filter ((`notElem` deciderResultKnownKeys) . fst) $
              KM.toList o
    pure
      AutoscalingDeciderResult
        { adrRequiredCapacity = requiredCapacity,
          adrReasonSummary = reasonSummary,
          adrReasonDetails = reasonDetails,
          adrExtras = extras
        }

instance ToJSON AutoscalingDeciderResult where
  toJSON AutoscalingDeciderResult {..} =
    object $
      catMaybes
        [ ("required_capacity" .=) <$> adrRequiredCapacity,
          ("reason_summary" .=) <$> adrReasonSummary,
          ("reason_details" .=) <$> adrReasonDetails
        ]
        <> [toPair kv | kv <- KM.toList adrExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

autoscalingPolicyRolesLens :: Lens' AutoscalingPolicy [Text]
autoscalingPolicyRolesLens =
  lens apRoles (\x y -> x {apRoles = y})

autoscalingPolicyDecidersLens ::
  Lens' AutoscalingPolicy (KeyMap Value)
autoscalingPolicyDecidersLens =
  lens apDeciders (\x y -> x {apDeciders = y})

autoscalingPolicyExtrasLens ::
  Lens' AutoscalingPolicy (KeyMap Value)
autoscalingPolicyExtrasLens =
  lens apExtras (\x y -> x {apExtras = y})

autoscalingCapacityPoliciesLens ::
  Lens' AutoscalingCapacity (KeyMap AutoscalingCapacityPolicy)
autoscalingCapacityPoliciesLens =
  lens
    acPolicies
    (\_ y -> AutoscalingCapacity y)

autoscalingCapacityPolicyRequiredCapacityLens ::
  Lens' AutoscalingCapacityPolicy (Maybe CapacitySize)
autoscalingCapacityPolicyRequiredCapacityLens =
  lens acpRequiredCapacity (\x y -> x {acpRequiredCapacity = y})

autoscalingCapacityPolicyCurrentCapacityLens ::
  Lens' AutoscalingCapacityPolicy (Maybe CapacitySize)
autoscalingCapacityPolicyCurrentCapacityLens =
  lens acpCurrentCapacity (\x y -> x {acpCurrentCapacity = y})

autoscalingCapacityPolicyCurrentNodesLens ::
  Lens' AutoscalingCapacityPolicy (Maybe [AutoscalingCurrentNode])
autoscalingCapacityPolicyCurrentNodesLens =
  lens acpCurrentNodes (\x y -> x {acpCurrentNodes = y})

autoscalingCapacityPolicyDecidersLens ::
  Lens' AutoscalingCapacityPolicy (Maybe (KeyMap AutoscalingDeciderResult))
autoscalingCapacityPolicyDecidersLens =
  lens acpDeciders (\x y -> x {acpDeciders = y})

autoscalingCapacityPolicyExtrasLens ::
  Lens' AutoscalingCapacityPolicy (KeyMap Value)
autoscalingCapacityPolicyExtrasLens =
  lens acpExtras (\x y -> x {acpExtras = y})

capacitySizeNodeLens :: Lens' CapacitySize (Maybe AutoscalingResource)
capacitySizeNodeLens =
  lens capNode (\x y -> x {capNode = y})

capacitySizeTotalLens :: Lens' CapacitySize (Maybe AutoscalingResource)
capacitySizeTotalLens =
  lens capTotal (\x y -> x {capTotal = y})

capacitySizeExtrasLens :: Lens' CapacitySize (KeyMap Value)
capacitySizeExtrasLens =
  lens capExtras (\x y -> x {capExtras = y})

autoscalingResourceStorageLens :: Lens' AutoscalingResource (Maybe Int64)
autoscalingResourceStorageLens =
  lens arStorage (\x y -> x {arStorage = y})

autoscalingResourceMemoryLens :: Lens' AutoscalingResource (Maybe Int64)
autoscalingResourceMemoryLens =
  lens arMemory (\x y -> x {arMemory = y})

autoscalingResourceExtrasLens ::
  Lens' AutoscalingResource (KeyMap Value)
autoscalingResourceExtrasLens =
  lens arExtras (\x y -> x {arExtras = y})

autoscalingCurrentNodeNameLens :: Lens' AutoscalingCurrentNode Text
autoscalingCurrentNodeNameLens =
  lens acndName (\x y -> x {acndName = y})

autoscalingCurrentNodeExtrasLens ::
  Lens' AutoscalingCurrentNode (KeyMap Value)
autoscalingCurrentNodeExtrasLens =
  lens acndExtras (\x y -> x {acndExtras = y})

autoscalingDeciderResultRequiredCapacityLens ::
  Lens' AutoscalingDeciderResult (Maybe CapacitySize)
autoscalingDeciderResultRequiredCapacityLens =
  lens adrRequiredCapacity (\x y -> x {adrRequiredCapacity = y})

autoscalingDeciderResultReasonSummaryLens ::
  Lens' AutoscalingDeciderResult (Maybe Text)
autoscalingDeciderResultReasonSummaryLens =
  lens adrReasonSummary (\x y -> x {adrReasonSummary = y})

autoscalingDeciderResultReasonDetailsLens ::
  Lens' AutoscalingDeciderResult (Maybe Value)
autoscalingDeciderResultReasonDetailsLens =
  lens adrReasonDetails (\x y -> x {adrReasonDetails = y})

autoscalingDeciderResultExtrasLens ::
  Lens' AutoscalingDeciderResult (KeyMap Value)
autoscalingDeciderResultExtrasLens =
  lens adrExtras (\x y -> x {adrExtras = y})
