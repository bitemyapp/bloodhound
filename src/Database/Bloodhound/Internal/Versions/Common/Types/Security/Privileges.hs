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
  )
where

import Data.Aeson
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
