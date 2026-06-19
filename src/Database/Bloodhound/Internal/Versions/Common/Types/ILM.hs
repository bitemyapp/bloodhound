{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.ILM
-- Description : Types for the Elasticsearch Index Lifecycle Management (ILM) API
--
-- Defines the request and response shapes for the ES ILM
-- @PUT \/_ilm\/policy\/{id}@ and @GET /_ilm/policy[\/{id}]@ endpoints. ILM
-- ships in Elasticsearch 7.x and later (ES7\/ES8\/ES9 share the same
-- surface), which is why these types live in the Common layer.
--
-- The ES ILM @GET@ response is keyed by policy id: the JSON object's /keys/
-- are the policy ids and its /values/ are the policy bodies.
-- 'ILMPolicyInfo''s 'FromJSON' therefore fills 'ilmPolicyInfoId' with a
-- placeholder (@""@) that the list-decoding wrapper in
-- "Database.Bloodhound.Common.Requests" overrides with the actual key. As a
-- consequence, a standalone @decode . encode :: ILMPolicyInfo ->
-- Maybe ILMPolicyInfo@ does not preserve the id; round-trip the whole
-- @[ILMPolicyInfo]@ via 'getILMPolicy' instead.
module Database.Bloodhound.Internal.Versions.Common.Types.ILM
  ( ILMPolicyId (..),
    ILMPolicy (..),
    ILMPolicyInfo (..),
    ILMInUseBy (..),
    ILMPolicies (..),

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
  )
where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes (IndexName)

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
instance FromJSON ILMPolicyInfo where
  parseJSON = withObject "ILMPolicyInfo" $ \o -> do
    ilmPolicyInfoVersion <- o .:? "version"
    ilmPolicyInfoModifiedDate <- o .:? "modified_date"
    ilmPolicyInfoModifiedDateString <- o .:? "modified_date_string"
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
