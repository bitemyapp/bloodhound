{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Security.Privileges
-- Description : Shared privilege vocabulary for the ES X-Pack Security API
--
-- The privilege model used across the Security sub-categories: cluster
-- privileges, index privileges (with field security and an optional
-- filter query), and application privileges. These types are factored
-- out because they appear in three places:
--
-- * 'Role' bodies (@/_security\/role*@) — see
--   "Database.Bloodhound.Internal.Versions.Common.Types.Security.Roles".
-- * 'User' @has_privileges@ requests and the API-key @role_descriptors@
--   body — see "Database.Bloodhound.Internal.Versions.Common.Types.Security.Users"
--   and "...Security.ApiKeys".
--
-- Cluster, index and application privilege /names/ are open-ended
-- string vocabularies that ES extends across versions, so they are
-- carried as newtypes around 'Text' (matching the project's
-- 'IndexPattern' \/ 'FieldName' precedent) rather than a closed
-- sum-type that would bit-rot.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/security-privileges.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Security.Privileges
  ( -- * Privilege-name newtypes
    ClusterPrivilege (..),
    IndexPrivilegeName (..),
    ApplicationName (..),
    ApplicationPrivilegeName (..),
    ResourceName (..),

    -- * Field-level security
    FieldSecurity (..),
    defaultFieldSecurity,
    fieldSecurityGrantLens,
    fieldSecurityExceptLens,

    -- * Index privilege entry
    IndexPrivilege (..),
    defaultIndexPrivilege,
    indexPrivilegeNamesLens,
    indexPrivilegePrivilegesLens,
    indexPrivilegeFieldSecurityLens,
    indexPrivilegeQueryLens,
    indexPrivilegeExtrasLens,

    -- * Application privilege entry
    ApplicationPrivilege (..),
    defaultApplicationPrivilege,
    applicationPrivilegeApplicationLens,
    applicationPrivilegePrivilegesLens,
    applicationPrivilegeResourcesLens,
    applicationPrivilegeExtrasLens,

    -- * Application privilege CRUD (/_security/privilege/*)
    ActionName (..),

    -- ** PUT request body
    ApplicationPrivilegeDefinition (..),
    defaultApplicationPrivilegeDefinition,
    applicationPrivilegeDefinitionActionsLens,
    applicationPrivilegeDefinitionMetadataLens,
    applicationPrivilegeDefinitionExtrasLens,

    -- ** GET leaf
    ApplicationPrivilegeInfo (..),
    applicationPrivilegeInfoApplicationLens,
    applicationPrivilegeInfoNameLens,
    applicationPrivilegeInfoActionsLens,
    applicationPrivilegeInfoMetadataLens,
    applicationPrivilegeInfoExtrasLens,

    -- ** Responses
    PrivilegesListResponse (..),
    privilegesListResponseEntriesLens,
    PrivilegeCreatedResponse (..),
    privilegeCreatedResponseCreatedLens,
    PrivilegeDeletedResponse (..),
    privilegeDeletedResponseFoundLens,
    ClearPrivilegeCacheResponse (..),
    clearPrivilegeCacheBodyLens,
  )
where

import Control.Applicative ((<|>))
import Data.Aeson
import Data.Aeson.Key (fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes)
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

------------------------------------------------------------------------------
-- Privilege-name newtypes
------------------------------------------------------------------------------

-- | A cluster-level privilege name (@all@, @monitor@, @manage@,
-- @manage_security@, ...). ES documents ~40 stable values but adds new
-- ones across versions, so this is an opaque wrapper around 'Text'
-- rather than a closed sum-type.
newtype ClusterPrivilege = ClusterPrivilege {unClusterPrivilege :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | An index-level privilege name (@read@, @write@, @create@, @delete@,
-- @view_index_metadata@, ...). Same open-ended-vocabulary rationale as
-- 'ClusterPrivilege'.
newtype IndexPrivilegeName = IndexPrivilegeName {unIndexPrivilegeName :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | An application name (first path segment of an application
-- privilege, e.g. @myapp@).
newtype ApplicationName = ApplicationName {unApplicationName :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | An application privilege name (application-defined, e.g. @read@,
-- @write@ within an application's own vocabulary).
newtype ApplicationPrivilegeName = ApplicationPrivilegeName
  { unApplicationPrivilegeName :: Text
  }
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | A resource string within an application privilege (e.g. @*@,
-- @index:1@). Resources are application-specific opaque strings.
newtype ResourceName = ResourceName {unResourceName :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

------------------------------------------------------------------------------
-- Field-level security
------------------------------------------------------------------------------

-- | The @field_security@ sub-object of an 'IndexPrivilege'. Both
-- @grant@ and @except@ accept either a single bare field name or an
-- array of field names on decode; both are always emitted as arrays on
-- encode. Either side may be 'Nothing' (an absent @grant@ means "all
-- fields" per the ES semantics).
data FieldSecurity = FieldSecurity
  { fsGrant :: Maybe (NonEmpty FieldName),
    fsExcept :: Maybe (NonEmpty FieldName)
  }
  deriving stock (Eq, Show)

-- | @grant = Nothing, except = Nothing@ — encodes to an empty object
-- (matching the @{}@ ES accepts as "default field security").
defaultFieldSecurity :: FieldSecurity
defaultFieldSecurity =
  FieldSecurity
    { fsGrant = Nothing,
      fsExcept = Nothing
    }

instance FromJSON FieldSecurity where
  parseJSON = withObject "FieldSecurity" $ \o -> do
    grant <- parseFieldList =<< o .:? "grant"
    except <- parseFieldList =<< o .:? "except"
    pure FieldSecurity {fsGrant = grant, fsExcept = except}
    where
      parseFieldList :: Maybe Value -> Parser (Maybe (NonEmpty FieldName))
      parseFieldList Nothing = pure Nothing
      parseFieldList (Just (Array xs))
        | V.null xs = pure Nothing
        | otherwise = Just <$> toNonEmptyM (V.toList xs)
      parseFieldList (Just v@(String _)) = Just . (:| []) <$> parseJSON v
      parseFieldList _ = fail "field_security grant/except must be a string or array of strings"

instance ToJSON FieldSecurity where
  toJSON FieldSecurity {..} =
    omitNulls $
      catMaybes
        [ ("grant" .=) <$> fsGrant,
          ("except" .=) <$> fsExcept
        ]

------------------------------------------------------------------------------
-- Index privilege entry
------------------------------------------------------------------------------

-- | A single entry in a role's @indices@ array. The stable ES fields
-- are typed; unknown sibling fields survive a round-trip in
-- 'ipExtras' (the same forward-compat strategy used by
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Enrich.EnrichPolicyConfig').
data IndexPrivilege = IndexPrivilege
  { ipNames :: NonEmpty IndexPattern,
    ipPrivileges :: NonEmpty IndexPrivilegeName,
    ipFieldSecurity :: Maybe FieldSecurity,
    -- | Optional filter restricting the documents the privilege grants
    -- access to. Carried as an opaque 'Value' because it is a standard
    -- ES query DSL body (callers build it with the typed 'Query' and
    -- 'toJSON' it in).
    ipQuery :: Maybe Value,
    ipExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | Minimal index privilege: one pattern, one privilege, no
-- field-security, no query, no extras.
defaultIndexPrivilege ::
  IndexPattern ->
  IndexPrivilegeName ->
  IndexPrivilege
defaultIndexPrivilege name priv =
  IndexPrivilege
    { ipNames = name :| [],
      ipPrivileges = priv :| [],
      ipFieldSecurity = Nothing,
      ipQuery = Nothing,
      ipExtras = KM.empty
    }

indexPrivilegeKnownKeys :: [Key]
indexPrivilegeKnownKeys = ["names", "privileges", "field_security", "query"]

instance FromJSON IndexPrivilege where
  parseJSON = withObject "IndexPrivilege" $ \o -> do
    names <- parseNames =<< o .: "names"
    privileges <- parsePrivileges =<< o .: "privileges"
    fieldSecurity <- o .:? "field_security"
    query <- o .:? "query"
    let extras =
          KM.fromList $
            filter ((`notElem` indexPrivilegeKnownKeys) . fst) $
              KM.toList o
    pure
      IndexPrivilege
        { ipNames = names,
          ipPrivileges = privileges,
          ipFieldSecurity = fieldSecurity,
          ipQuery = query,
          ipExtras = extras
        }
    where
      parseNames :: Value -> Parser (NonEmpty IndexPattern)
      parseNames = parseStringOrArray "index privilege 'names'"

      parsePrivileges :: Value -> Parser (NonEmpty IndexPrivilegeName)
      parsePrivileges = parseStringOrArray "index privilege 'privileges'"

instance ToJSON IndexPrivilege where
  toJSON IndexPrivilege {..} =
    object $
      catMaybes
        [ Just ("names" .= ipNames),
          Just ("privileges" .= ipPrivileges),
          ("field_security" .=) <$> ipFieldSecurity,
          ("query" .=) <$> ipQuery
        ]
        <> [toPair kv | kv <- KM.toList ipExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Application privilege entry
------------------------------------------------------------------------------

-- | A single entry in a role's @applications@ array. @application@,
-- @privileges@ and @resources@ are typed; unknown siblings go to
-- 'apvExtras'.
data ApplicationPrivilege = ApplicationPrivilege
  { apvApplication :: ApplicationName,
    apvPrivileges :: [ApplicationPrivilegeName],
    apvResources :: [ResourceName],
    apvExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | Minimal application privilege: one application, no privileges, the
-- wildcard resource (@"*"@).
defaultApplicationPrivilege :: ApplicationName -> ApplicationPrivilege
defaultApplicationPrivilege app =
  ApplicationPrivilege
    { apvApplication = app,
      apvPrivileges = [],
      apvResources = ["*"],
      apvExtras = KM.empty
    }

applicationPrivilegeKnownKeys :: [Key]
applicationPrivilegeKnownKeys = ["application", "privileges", "resources"]

instance FromJSON ApplicationPrivilege where
  parseJSON = withObject "ApplicationPrivilege" $ \o -> do
    application <- o .: "application"
    privileges <- parseOptList "application privilege 'privileges'" =<< o .:? "privileges"
    resources <- parseOptList "application privilege 'resources'" =<< o .:? "resources"
    let extras =
          KM.fromList $
            filter ((`notElem` applicationPrivilegeKnownKeys) . fst) $
              KM.toList o
    pure
      ApplicationPrivilege
        { apvApplication = application,
          apvPrivileges = privileges,
          apvResources = resources,
          apvExtras = extras
        }

instance ToJSON ApplicationPrivilege where
  toJSON ApplicationPrivilege {..} =
    object $
      catMaybes
        [ Just ("application" .= apvApplication),
          Just ("privileges" .= apvPrivileges),
          Just ("resources" .= apvResources)
        ]
        <> [toPair kv | kv <- KM.toList apvExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Parsing helpers
------------------------------------------------------------------------------

-- | Parse a field that ES accepts either as a JSON array of strings or
-- as a single bare string, yielding a 'NonEmpty'. An empty array fails
-- (these fields are documented as required-and-non-empty).
parseStringOrArray ::
  (FromJSON a) =>
  String ->
  Value ->
  Parser (NonEmpty a)
parseStringOrArray label (Array xs)
  | V.null xs = fail (label <> " array must be non-empty")
  | otherwise = toNonEmptyM (V.toList xs)
parseStringOrArray _ v@(String _) = (:| []) <$> parseJSON v
parseStringOrArray label _ = fail (label <> " must be a string or array of strings")

-- | Like 'parseStringOrArray' but for /optional/ fields: @Nothing@ or an
-- empty array yields @[]@, a bare string yields a singleton, otherwise
-- the full list. Used for @resources@ and other list fields where ES
-- tolerates an absent value.
parseOptList ::
  (FromJSON a) =>
  String ->
  Maybe Value ->
  Parser [a]
parseOptList _ Nothing = pure []
parseOptList _ (Just (Array xs)) = traverse parseJSON (V.toList xs)
parseOptList _ (Just v@(String _)) = (: []) <$> parseJSON v
parseOptList label (Just _) = fail (label <> " must be a string or array of strings")

-- | Parse every element of a non-empty list, failing the whole parse
-- if any element is malformed. The empty case has already been
-- excluded by callers.
toNonEmptyM :: (FromJSON a) => [Value] -> Parser (NonEmpty a)
toNonEmptyM [] = fail "unexpected empty array"
toNonEmptyM (h : rest) = (:|) <$> parseJSON h <*> traverse parseJSON rest

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

fieldSecurityGrantLens :: Lens' FieldSecurity (Maybe (NonEmpty FieldName))
fieldSecurityGrantLens = lens fsGrant (\x y -> x {fsGrant = y})

fieldSecurityExceptLens :: Lens' FieldSecurity (Maybe (NonEmpty FieldName))
fieldSecurityExceptLens = lens fsExcept (\x y -> x {fsExcept = y})

indexPrivilegeNamesLens :: Lens' IndexPrivilege (NonEmpty IndexPattern)
indexPrivilegeNamesLens = lens ipNames (\x y -> x {ipNames = y})

indexPrivilegePrivilegesLens ::
  Lens' IndexPrivilege (NonEmpty IndexPrivilegeName)
indexPrivilegePrivilegesLens =
  lens ipPrivileges (\x y -> x {ipPrivileges = y})

indexPrivilegeFieldSecurityLens ::
  Lens' IndexPrivilege (Maybe FieldSecurity)
indexPrivilegeFieldSecurityLens =
  lens ipFieldSecurity (\x y -> x {ipFieldSecurity = y})

indexPrivilegeQueryLens :: Lens' IndexPrivilege (Maybe Value)
indexPrivilegeQueryLens = lens ipQuery (\x y -> x {ipQuery = y})

indexPrivilegeExtrasLens :: Lens' IndexPrivilege (KeyMap Value)
indexPrivilegeExtrasLens = lens ipExtras (\x y -> x {ipExtras = y})

applicationPrivilegeApplicationLens ::
  Lens' ApplicationPrivilege ApplicationName
applicationPrivilegeApplicationLens =
  lens apvApplication (\x y -> x {apvApplication = y})

applicationPrivilegePrivilegesLens ::
  Lens' ApplicationPrivilege [ApplicationPrivilegeName]
applicationPrivilegePrivilegesLens =
  lens apvPrivileges (\x y -> x {apvPrivileges = y})

applicationPrivilegeResourcesLens ::
  Lens' ApplicationPrivilege [ResourceName]
applicationPrivilegeResourcesLens =
  lens apvResources (\x y -> x {apvResources = y})

applicationPrivilegeExtrasLens ::
  Lens' ApplicationPrivilege (KeyMap Value)
applicationPrivilegeExtrasLens =
  lens apvExtras (\x y -> x {apvExtras = y})

------------------------------------------------------------------------------
-- Application privilege CRUD (/_security/privilege/*)
--
-- The @/_security/privilege*@ endpoints manage application privileges
-- /as definitions/: each privilege is identified by an
-- @<application>@\/@<privilege>@ pair and grants a list of @actions@. This
-- is distinct from the role-binding 'ApplicationPrivilege' above, which
-- records how a /role/ references a privilege (application + privilege
-- names + resources). The two shapes are not interchangeable on the wire:
-- definitions carry @actions@\/@metadata@, role bindings carry
-- @privileges@\/@resources@.
--
-- Wire envelopes (see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/security-api-put-privileges.html>
-- and friends):
--

-- * @PUT /_security/privilege/{app}/{name}@ — 'ApplicationPrivilegeDefinition'

--   body, 'PrivilegeCreatedResponse' (the @created@ leaf of the
--   @{app:{name:{created}}}@ envelope).

-- * @GET /_security/privilege[/{app}[/{name}]]@ — 'PrivilegesListResponse'

--   (an @{app:{name:leaf}}@ object; the leaf is 'ApplicationPrivilegeInfo').

-- * @DELETE /_security/privilege/{app}/{name}@ — 'PrivilegeDeletedResponse'

--   (the @found@ leaf of the @{app:{name:{found}}}@ envelope).

-- * @POST /_security/privilege/{apps}/_clear_cache@ —

--   'ClearPrivilegeCacheResponse'.

-- | An action name granted by an application privilege (e.g.
-- @data:read\/*@, @action:login@). Action names are an open-ended,
-- application-defined string vocabulary (ES only requires they contain
-- @\/@, @*@ or @:@), so — like 'ClusterPrivilege' — this is an opaque
-- 'Text' wrapper rather than a closed sum-type.
newtype ActionName = ActionName {unActionName :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

------------------------------------------------------------------------------
-- PUT request body
------------------------------------------------------------------------------

-- | The body of @PUT /_security/privilege/{app}/{name}@. @actions@ is
-- required and must be non-empty (ES rejects an empty array); @metadata@
-- is an optional opaque object whose @_*@-prefixed keys are reserved for
-- system use. Unknown sibling fields round-trip in 'apdExtras'.
data ApplicationPrivilegeDefinition = ApplicationPrivilegeDefinition
  { apdActions :: NonEmpty ActionName,
    apdMetadata :: Maybe Value,
    apdExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | Minimal privilege definition: the given @actions@, no metadata, no
-- extras.
defaultApplicationPrivilegeDefinition ::
  NonEmpty ActionName ->
  ApplicationPrivilegeDefinition
defaultApplicationPrivilegeDefinition actions =
  ApplicationPrivilegeDefinition
    { apdActions = actions,
      apdMetadata = Nothing,
      apdExtras = KM.empty
    }

applicationPrivilegeDefinitionKnownKeys :: [Key]
applicationPrivilegeDefinitionKnownKeys = ["actions", "metadata"]

instance FromJSON ApplicationPrivilegeDefinition where
  parseJSON = withObject "ApplicationPrivilegeDefinition" $ \o -> do
    actions <- parseStringOrArray "privilege definition 'actions'" =<< o .: "actions"
    metadata <- o .:? "metadata"
    let extras =
          KM.fromList $
            filter ((`notElem` applicationPrivilegeDefinitionKnownKeys) . fst) $
              KM.toList o
    pure
      ApplicationPrivilegeDefinition
        { apdActions = actions,
          apdMetadata = metadata,
          apdExtras = extras
        }

instance ToJSON ApplicationPrivilegeDefinition where
  toJSON ApplicationPrivilegeDefinition {..} =
    object $
      catMaybes
        [ Just ("actions" .= apdActions),
          ("metadata" .=) <$> apdMetadata
        ]
        <> [toPair kv | kv <- KM.toList apdExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- GET leaf
------------------------------------------------------------------------------

-- | A single privilege as returned by @GET /_security/privilege*@. ES
-- echoes both @application@ and @name@ alongside the @actions@ and
-- optional @metadata@. Unknown sibling fields round-trip in 'apiExtras'.
data ApplicationPrivilegeInfo = ApplicationPrivilegeInfo
  { apiApplication :: ApplicationName,
    apiName :: ApplicationPrivilegeName,
    apiActions :: [ActionName],
    apiMetadata :: Maybe Value,
    apiExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

applicationPrivilegeInfoKnownKeys :: [Key]
applicationPrivilegeInfoKnownKeys =
  ["application", "name", "actions", "metadata"]

instance FromJSON ApplicationPrivilegeInfo where
  parseJSON = withObject "ApplicationPrivilegeInfo" $ \o -> do
    application <- o .: "application"
    name <- o .: "name"
    actions <- parseOptList "privilege info 'actions'" =<< o .:? "actions"
    metadata <- o .:? "metadata"
    let extras =
          KM.fromList $
            filter ((`notElem` applicationPrivilegeInfoKnownKeys) . fst) $
              KM.toList o
    pure
      ApplicationPrivilegeInfo
        { apiApplication = application,
          apiName = name,
          apiActions = actions,
          apiMetadata = metadata,
          apiExtras = extras
        }

instance ToJSON ApplicationPrivilegeInfo where
  toJSON ApplicationPrivilegeInfo {..} =
    object $
      catMaybes
        [ Just ("application" .= apiApplication),
          Just ("name" .= apiName),
          Just ("actions" .= apiActions),
          ("metadata" .=) <$> apiMetadata
        ]
        <> [toPair kv | kv <- KM.toList apiExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- GET list response (two-level {app:{name:leaf}})
------------------------------------------------------------------------------

-- | Response of @GET /_security/privilege[/{app}[/{name}]]@: an ES object
-- keyed by application name, then by privilege name, whose leaf is an
-- 'ApplicationPrivilegeInfo'. The decoder folds the two-level object into
-- a list of @(application, [(privilege, info)])@ pairs so the list-all,
-- list-app and get-one variants share one response type. The encoder
-- reproduces the object-keyed shape.
newtype PrivilegesListResponse = PrivilegesListResponse
  { privilegesListEntries ::
      [(ApplicationName, [(ApplicationPrivilegeName, ApplicationPrivilegeInfo)])]
  }
  deriving stock (Eq, Show)

instance FromJSON PrivilegesListResponse where
  parseJSON = withObject "PrivilegesListResponse" $ \o -> do
    entries <- traverse parseApp (KM.toList o)
    pure (PrivilegesListResponse entries)
    where
      parseApp (appKey, appVal) =
        withObject "PrivilegesListResponse application" parseNames appVal
        where
          parseNames appObj = do
            namePairs <- traverse parseName (KM.toList appObj)
            pure (ApplicationName (toText appKey), namePairs)
          parseName (nameKey, leafVal) = do
            info <- parseJSON leafVal
            pure (ApplicationPrivilegeName (toText nameKey), info)

instance ToJSON PrivilegesListResponse where
  toJSON (PrivilegesListResponse entries) =
    Object $
      KM.fromList
        [ ( fromText (unApplicationName app),
            Object
              ( KM.fromList
                  [ (fromText (unApplicationPrivilegeName n), toJSON info)
                    | (n, info) <- namePairs
                  ]
              )
          )
          | (app, namePairs) <- entries
        ]

------------------------------------------------------------------------------
-- PUT / DELETE response leaves (two-level envelope, leaf-only projection)
------------------------------------------------------------------------------

-- | Response of @PUT /_security/privilege/{app}/{name}@. ES wraps the
-- boolean in a two-level @{app:{name:{created}}}@ envelope; since the
-- request always targets a single privilege, the decoder descends to that
-- leaf and exposes only @created@ (@false@ when an existing privilege was
-- updated rather than created). 'toJSON' emits the leaf alone — the
-- application\/privilege names are not retained by this projection.
newtype PrivilegeCreatedResponse = PrivilegeCreatedResponse
  { pcCreated :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON PrivilegeCreatedResponse where
  parseJSON =
    parsePrivilegeEnvelopeLeaf "PrivilegeCreatedResponse" $ \leaf ->
      PrivilegeCreatedResponse <$> leaf .: "created"

instance ToJSON PrivilegeCreatedResponse where
  toJSON PrivilegeCreatedResponse {..} = object ["created" .= pcCreated]

-- | Response of @DELETE /_security/privilege/{app}/{name}@. Like
-- 'PrivilegeCreatedResponse', ES wraps @found@ in @{app:{name:{found}}}@;
-- the decoder descends to the leaf. @found@ is @false@ when the privilege
-- did not exist.
newtype PrivilegeDeletedResponse = PrivilegeDeletedResponse
  { pdFound :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON PrivilegeDeletedResponse where
  parseJSON =
    parsePrivilegeEnvelopeLeaf "PrivilegeDeletedResponse" $ \leaf -> do
      found <- leaf .:? "found"
      pure PrivilegeDeletedResponse {pdFound = found}

instance ToJSON PrivilegeDeletedResponse where
  toJSON PrivilegeDeletedResponse {..} =
    omitNulls $ catMaybes [("found" .=) <$> pdFound]

------------------------------------------------------------------------------
-- Clear-cache response
------------------------------------------------------------------------------

-- | Response of @POST /_security/privilege/{apps}/_clear_cache@. ES
-- returns a (frequently empty) object whose concrete shape varies across
-- versions, so the body is carried opaquely and round-trips whatever ES
-- sends.
newtype ClearPrivilegeCacheResponse = ClearPrivilegeCacheResponse
  { cpcBody :: KeyMap Value
  }
  deriving stock (Eq, Show)

instance FromJSON ClearPrivilegeCacheResponse where
  parseJSON = withObject "ClearPrivilegeCacheResponse" $ \o ->
    pure (ClearPrivilegeCacheResponse o)

instance ToJSON ClearPrivilegeCacheResponse where
  toJSON (ClearPrivilegeCacheResponse o) = Object o

------------------------------------------------------------------------------
-- Envelope-descent helper
------------------------------------------------------------------------------

-- | Both 'PrivilegeCreatedResponse' and 'PrivilegeDeletedResponse' arrive
-- as a two-level @{app:{name:leaf}}@ envelope. The request always targets
-- a single privilege, so the envelope has exactly one application and one
-- name; this helper descends to that leaf object and hands it to
-- @parseLeaf@. It also accepts a /bare/ leaf object (no envelope) so that
-- 'toJSON' — which emits only the leaf — round-trips, and so partial or
-- proxy responses that drop the envelope still decode. Descent is tried
-- first: a bare leaf fails to descend (its single value is not an
-- object), then the leaf parser runs directly. A malformed (empty or
-- shallow) envelope fails to parse.
parsePrivilegeEnvelopeLeaf ::
  String ->
  (Object -> Parser a) ->
  Value ->
  Parser a
parsePrivilegeEnvelopeLeaf label parseLeaf v =
  descend v <|> withObject (label <> " leaf") parseLeaf v
  where
    descend = withObject label descApp
    descApp o =
      case KM.toList o of
        [] -> fail (label <> ": empty envelope, expected {app:{name:{...}}}")
        ((_, appVal) : _) ->
          withObject (label <> " application") descName appVal
    descName appObj =
      case KM.toList appObj of
        [] -> fail (label <> ": empty application object")
        ((_, leafVal) : _) ->
          withObject (label <> " leaf") parseLeaf leafVal

------------------------------------------------------------------------------
-- Lenses (CRUD layer)
------------------------------------------------------------------------------

applicationPrivilegeDefinitionActionsLens ::
  Lens' ApplicationPrivilegeDefinition (NonEmpty ActionName)
applicationPrivilegeDefinitionActionsLens =
  lens apdActions (\x y -> x {apdActions = y})

applicationPrivilegeDefinitionMetadataLens ::
  Lens' ApplicationPrivilegeDefinition (Maybe Value)
applicationPrivilegeDefinitionMetadataLens =
  lens apdMetadata (\x y -> x {apdMetadata = y})

applicationPrivilegeDefinitionExtrasLens ::
  Lens' ApplicationPrivilegeDefinition (KeyMap Value)
applicationPrivilegeDefinitionExtrasLens =
  lens apdExtras (\x y -> x {apdExtras = y})

applicationPrivilegeInfoApplicationLens ::
  Lens' ApplicationPrivilegeInfo ApplicationName
applicationPrivilegeInfoApplicationLens =
  lens apiApplication (\x y -> x {apiApplication = y})

applicationPrivilegeInfoNameLens ::
  Lens' ApplicationPrivilegeInfo ApplicationPrivilegeName
applicationPrivilegeInfoNameLens =
  lens apiName (\x y -> x {apiName = y})

applicationPrivilegeInfoActionsLens ::
  Lens' ApplicationPrivilegeInfo [ActionName]
applicationPrivilegeInfoActionsLens =
  lens apiActions (\x y -> x {apiActions = y})

applicationPrivilegeInfoMetadataLens ::
  Lens' ApplicationPrivilegeInfo (Maybe Value)
applicationPrivilegeInfoMetadataLens =
  lens apiMetadata (\x y -> x {apiMetadata = y})

applicationPrivilegeInfoExtrasLens ::
  Lens' ApplicationPrivilegeInfo (KeyMap Value)
applicationPrivilegeInfoExtrasLens =
  lens apiExtras (\x y -> x {apiExtras = y})

privilegesListResponseEntriesLens ::
  Lens'
    PrivilegesListResponse
    [(ApplicationName, [(ApplicationPrivilegeName, ApplicationPrivilegeInfo)])]
privilegesListResponseEntriesLens =
  lens privilegesListEntries (\_ y -> PrivilegesListResponse y)

privilegeCreatedResponseCreatedLens ::
  Lens' PrivilegeCreatedResponse Bool
privilegeCreatedResponseCreatedLens =
  lens pcCreated (\x y -> x {pcCreated = y})

privilegeDeletedResponseFoundLens ::
  Lens' PrivilegeDeletedResponse (Maybe Bool)
privilegeDeletedResponseFoundLens =
  lens pdFound (\x y -> x {pdFound = y})

clearPrivilegeCacheBodyLens ::
  Lens' ClearPrivilegeCacheResponse (KeyMap Value)
clearPrivilegeCacheBodyLens =
  lens cpcBody (\x y -> x {cpcBody = y})
