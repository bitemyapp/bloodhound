{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Security.Roles
-- Description : Types for the ES X-Pack Security role API (/_security/role/*)
--
-- Request and response shapes for the role-management endpoints under
-- @\/_security\/role*@:
--
-- * @PUT /_security/role/{name}@ — 'Role' body, 'RoleCreatedResponse' on
--   success (@{"role":{"created":true}}@ — @created@ is @false@ on
--   overwrite).
-- * @GET /_security/role[/{name}]@ — 'RolesListResponse' (an ES object
--   keyed by role name, decoded to a list of @('RoleName', 'Role')@
--   pairs so the common single-role case still round-trips cleanly).
-- * @DELETE /_security/role/{name}@ — 'RoleDeletedResponse'
--   (@{"found":true,"acknowledged":true}@).
-- * @POST /_security/role/{name}/_clear_cache@ — 'ClearRoleCacheResponse'
--   (@{"cleared":[...names]}@).
--
-- The 'Role' body is the same document shape used by API-key
-- @role_descriptors@ (see
-- "Database.Bloodhound.Internal.Versions.Common.Types.Security.ApiKeys"),
-- which is why the cluster \/ index \/ application privilege fields come
-- from "Database.Bloodhound.Internal.Versions.Common.Types.Security.Privileges".
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/security-api-roles.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Security.Roles
  ( -- * Identity
    RoleName (..),

    -- * Role body
    Role (..),
    defaultRole,
    roleClusterLens,
    roleIndicesLens,
    roleApplicationsLens,
    roleRunAsLens,
    roleMetadataLens,
    roleTransientMetadataLens,
    roleExtrasLens,

    -- * PUT response
    RoleCreatedResponse (..),
    roleCreatedResponseCreatedLens,

    -- * DELETE response
    RoleDeletedResponse (..),
    roleDeletedResponseFoundLens,
    roleDeletedResponseAcknowledgedLens,

    -- * List response
    RolesListResponse (..),
    rolesListResponseEntriesLens,

    -- * Clear cache response
    ClearRoleCacheResponse (..),
    clearRoleCacheResponseClearedLens,
  )
where

import Data.Aeson
import Data.Aeson.Key (Key, fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', Parser, lens, omitNulls)
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Privileges
  ( ApplicationPrivilege (..),
    ClusterPrivilege (..),
    IndexPrivilege (..),
  )

------------------------------------------------------------------------------
-- Identity
------------------------------------------------------------------------------

-- | A role name, used both as the URL path segment for
-- @\/_security\/role\/{name}@ and as the JSON object key in the list
-- response. Wraps 'Text' for round-trip-as-bare-string while staying
-- distinct at the type level from other security identifiers.
newtype RoleName = RoleName {unRoleName :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

------------------------------------------------------------------------------
-- Role body
------------------------------------------------------------------------------

-- | A role document — the PUT body for @\/_security\/role\/{name}@ and
-- the value associated with each role name in the GET response. The
-- typed fields are the stable documented ones; 'rExtras' carries
-- everything else so @encode . decode@ round-trips even when ES adds
-- new optional sibling fields.
data Role = Role
  { -- | @cluster@ — cluster-level privileges. May be empty.
    rCluster :: [ClusterPrivilege],
    -- | @indices@ — per-index privilege entries.
    rIndices :: [IndexPrivilege],
    -- | @applications@ — application privilege entries.
    rApplications :: [ApplicationPrivilege],
    -- | @run_as@ — usernames the role may impersonate. Carried as
    -- 'Text' (rather than a dedicated 'UserName') so this module has no
    -- dependency on the Users module; the strings are usernames per the
    -- ES semantics.
    rRunAs :: [Text],
    -- | @metadata@ — user-provided metadata. ES filters keys starting
    -- with @_@ (reserved) on input; callers must pre-strip them.
    rMetadata :: KeyMap Value,
    -- | @transient_metadata@ — effective metadata merged from the role
    -- and its owner. Present only in GET responses; never sent on PUT.
    rTransientMetadata :: Maybe (KeyMap Value),
    -- | Catch-all for unknown sibling fields.
    rExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | A role with all privilege lists empty and no metadata — a starting
-- point callers overwrite via the record lenses.
defaultRole :: Role
defaultRole =
  Role
    { rCluster = [],
      rIndices = [],
      rApplications = [],
      rRunAs = [],
      rMetadata = KM.empty,
      rTransientMetadata = Nothing,
      rExtras = KM.empty
    }

roleKnownKeys :: [Text]
roleKnownKeys =
  [ "cluster",
    "indices",
    "applications",
    "run_as",
    "metadata",
    "transient_metadata"
  ]

instance FromJSON Role where
  parseJSON = withObject "Role" $ \o -> do
    cluster <- fromMaybe [] <$> o .:? "cluster"
    indices <- fromMaybe [] <$> o .:? "indices"
    applications <- fromMaybe [] <$> o .:? "applications"
    runAs <- fromMaybe [] <$> o .:? "run_as"
    metadata <- fromMaybe KM.empty <$> o .:? "metadata"
    transientMetadata <- o .:? "transient_metadata"
    let extras =
          KM.fromList $
            filter
              ((`notElem` roleKnownKeys) . toText . fst)
              (KM.toList o)
    pure
      Role
        { rCluster = cluster,
          rIndices = indices,
          rApplications = applications,
          rRunAs = runAs,
          rMetadata = metadata,
          rTransientMetadata = transientMetadata,
          rExtras = extras
        }

instance ToJSON Role where
  toJSON Role {..} =
    omitNulls $
      catMaybes
        [ Just ("cluster" .= rCluster),
          Just ("indices" .= rIndices),
          Just ("applications" .= rApplications),
          Just ("run_as" .= rRunAs),
          -- @metadata@ encodes to a non-'Null' 'Object', so it
          -- survives 'omitNulls' (which drops only 'Null' and empty
          -- arrays, not empty objects).
          Just ("metadata" .= rMetadata),
          ("transient_metadata" .=) <$> rTransientMetadata
        ]
        <> [toPair kv | kv <- KM.toList rExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- PUT response
------------------------------------------------------------------------------

-- | Response of @PUT /_security/role/{name}@. ES wraps the boolean in a
-- nested @role@ object: @{"role":{"created":true}}@. @created@ is
-- @false@ when the call updated an existing role rather than creating a
-- new one.
newtype RoleCreatedResponse = RoleCreatedResponse
  { rcCreated :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON RoleCreatedResponse where
  parseJSON = withObject "RoleCreatedResponse" $ \o -> do
    -- Pull the nested object as an opaque 'Value' so the inferred type
    -- of 'roleVal' is NOT 'RoleCreatedResponse' (which would recurse
    -- back into this instance).
    roleVal <- (o .: "role") :: Parser Value
    withObject
      "RoleCreatedResponse.role"
      (\obj -> RoleCreatedResponse <$> obj .: "created")
      roleVal

instance ToJSON RoleCreatedResponse where
  toJSON RoleCreatedResponse {..} =
    object ["role" .= object ["created" .= rcCreated]]

------------------------------------------------------------------------------
-- DELETE response
------------------------------------------------------------------------------

-- | Response of @DELETE /_security/role/{name}@. @found@ is @false@
-- when the role did not exist (ES still returns 200 + acknowledged).
data RoleDeletedResponse = RoleDeletedResponse
  { rdFound :: Maybe Bool,
    rdAcknowledged :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON RoleDeletedResponse where
  parseJSON = withObject "RoleDeletedResponse" $ \o -> do
    found <- o .:? "found"
    ack <- o .: "acknowledged"
    pure RoleDeletedResponse {rdFound = found, rdAcknowledged = ack}

instance ToJSON RoleDeletedResponse where
  toJSON RoleDeletedResponse {..} =
    omitNulls $
      catMaybes
        [ ("found" .=) <$> rdFound,
          Just ("acknowledged" .= rdAcknowledged)
        ]

------------------------------------------------------------------------------
-- List response
------------------------------------------------------------------------------

-- | Response of @GET /_security/role[/{name}]@: an ES object keyed by
-- role name, each value a 'Role'. The decoder folds the object into a
-- list of @('RoleName', 'Role')@ pairs so both the list-all and
-- get-one variants share one response type. The encoder reproduces the
-- object-keyed shape.
newtype RolesListResponse = RolesListResponse
  { rolesListEntries :: [(RoleName, Role)]
  }
  deriving stock (Eq, Show)

instance FromJSON RolesListResponse where
  parseJSON = withObject "RolesListResponse" $ \o -> do
    let pairs = KM.toList o
    entries <- traverse parseEntry pairs
    pure (RolesListResponse entries)
    where
      parseEntry (k, v) = do
        role <- parseJSON v
        -- The object key is the role name on the wire; reattach it as
        -- a 'RoleName'. 'toText' round-trips the 'Key' to 'Text'
        -- losslessly for role names (which cannot contain NUL bytes).
        pure (RoleName (toText k), role)

instance ToJSON RolesListResponse where
  toJSON (RolesListResponse entries) =
    Object (KM.fromList [(fromText (unRoleName n), toJSON r) | (n, r) <- entries])

------------------------------------------------------------------------------
-- Clear cache response
------------------------------------------------------------------------------

-- | Response of @POST /_security/role/{name}/_clear_cache@:
-- @{"cleared":[...names]}@. Lists the role names whose cache was
-- cleared.
newtype ClearRoleCacheResponse = ClearRoleCacheResponse
  { clearedRoles :: [RoleName]
  }
  deriving stock (Eq, Show)

instance FromJSON ClearRoleCacheResponse where
  parseJSON = withObject "ClearRoleCacheResponse" $ \o -> do
    cleared <- fromMaybe [] <$> o .:? "cleared"
    pure (ClearRoleCacheResponse cleared)

instance ToJSON ClearRoleCacheResponse where
  toJSON (ClearRoleCacheResponse names) =
    object ["cleared" .= names]

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

roleClusterLens :: Lens' Role [ClusterPrivilege]
roleClusterLens = lens rCluster (\x y -> x {rCluster = y})

roleIndicesLens :: Lens' Role [IndexPrivilege]
roleIndicesLens = lens rIndices (\x y -> x {rIndices = y})

roleApplicationsLens :: Lens' Role [ApplicationPrivilege]
roleApplicationsLens = lens rApplications (\x y -> x {rApplications = y})

roleRunAsLens :: Lens' Role [Text]
roleRunAsLens = lens rRunAs (\x y -> x {rRunAs = y})

roleMetadataLens :: Lens' Role (KeyMap Value)
roleMetadataLens = lens rMetadata (\x y -> x {rMetadata = y})

roleTransientMetadataLens ::
  Lens' Role (Maybe (KeyMap Value))
roleTransientMetadataLens =
  lens rTransientMetadata (\x y -> x {rTransientMetadata = y})

roleExtrasLens :: Lens' Role (KeyMap Value)
roleExtrasLens = lens rExtras (\x y -> x {rExtras = y})

roleCreatedResponseCreatedLens :: Lens' RoleCreatedResponse Bool
roleCreatedResponseCreatedLens =
  lens rcCreated (\x y -> x {rcCreated = y})

roleDeletedResponseFoundLens ::
  Lens' RoleDeletedResponse (Maybe Bool)
roleDeletedResponseFoundLens =
  lens rdFound (\x y -> x {rdFound = y})

roleDeletedResponseAcknowledgedLens ::
  Lens' RoleDeletedResponse Bool
roleDeletedResponseAcknowledgedLens =
  lens rdAcknowledged (\x y -> x {rdAcknowledged = y})

rolesListResponseEntriesLens ::
  Lens' RolesListResponse [(RoleName, Role)]
rolesListResponseEntriesLens =
  lens rolesListEntries (\_ y -> RolesListResponse y)

clearRoleCacheResponseClearedLens ::
  Lens' ClearRoleCacheResponse [RoleName]
clearRoleCacheResponseClearedLens =
  lens clearedRoles (\x y -> x {clearedRoles = y})
