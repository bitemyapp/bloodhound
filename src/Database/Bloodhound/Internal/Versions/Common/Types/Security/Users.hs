{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Security.Users
-- Description : Types for the ES X-Pack Security user API (/_security/user/*)
--
-- Request and response shapes for the user-management endpoints under
-- @\/_security\/user*@:
--
-- * @PUT /_security/user/{username}@ — 'UserCreateBody' body,
--   'UserCreatedResponse' on success (@{"created":true}@ — @created@
--   is @false@ on overwrite). The same endpoint creates and updates.
-- * @GET /_security/user[/{username}]@ — 'UsersListResponse' (an ES
--   object keyed by username, decoded to a list of
--   @('UserName', 'User')@ pairs).
-- * @DELETE /_security/user/{username}@ — 'UserDeletedResponse'
--   (@{"found":true,"acknowledged":true}@).
-- * @PUT /_security/user/{username}/_enable@ — 'Acknowledged'.
-- * @PUT /_security/user/{username}/_disable@ — 'Acknowledged'.
-- * @POST /_security/user/{username}/_password@ — 'ChangePasswordBody'
--   body, 'Acknowledged' on success.
-- * @POST /_security/user[/{username}]/_has_privileges@ —
--   'HasPrivilegesRequest' body, 'HasPrivilegesResponse' (a nested
--   boolean tree reporting each requested privilege).
-- * @GET /_security/user/_privileges@ — 'UserPrivileges' (the current
--   user's effective privileges).
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/security-api-users.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Security.Users
  ( -- * Identity
    UserName (..),

    -- * User (GET response)
    User (..),
    userRolesLens,
    userFullNameLens,
    userEmailLens,
    userEnabledLens,
    userMetadataLens,
    userExtrasLens,

    -- * Create/update body
    UserCreateBody (..),
    defaultUserCreateBody,
    userCreateBodyPasswordLens,
    userCreateBodyRolesLens,
    userCreateBodyFullNameLens,
    userCreateBodyEmailLens,
    userCreateBodyEnabledLens,
    userCreateBodyMetadataLens,

    -- * PUT / DELETE responses
    UserCreatedResponse (..),
    UserDeletedResponse (..),

    -- * List response
    UsersListResponse (..),

    -- * Change password
    ChangePasswordBody (..),

    -- * Has privileges
    HasPrivilegesRequest (..),
    defaultHasPrivilegesRequest,
    hasPrivilegesRequestClusterLens,
    hasPrivilegesRequestIndexLens,
    hasPrivilegesRequestApplicationLens,
    HasPrivilegesResponse (..),
    HasPrivilegesIndexResult (..),
    HasPrivilegesApplicationResult (..),

    -- * Effective privileges (GET /_security/user/_privileges)
    UserPrivileges (..),
    UserIndexPrivileges (..),
    UserApplicationPrivileges (..),
  )
where

import Data.Aeson
import Data.Aeson.Key (Key, fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', Pair, Parser, lens, omitNulls)
import Database.Bloodhound.Internal.Utils.Secret (SecretText (..))
import Database.Bloodhound.Internal.Versions.Common.Types.Indices
  ( IndexPattern (..),
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Privileges
  ( ApplicationName (..),
    ApplicationPrivilegeName (..),
    ClusterPrivilege (..),
    IndexPrivilegeName (..),
    ResourceName (..),
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Roles
  ( RoleName (..),
  )

------------------------------------------------------------------------------
-- Identity
------------------------------------------------------------------------------

-- | A username — the @\/_security\/user\/{username}@ path segment and
-- the JSON object key in the list response.
newtype UserName = UserName {unUserName :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

------------------------------------------------------------------------------
-- User (GET response)
------------------------------------------------------------------------------

-- | A user record — the value associated with each username in the GET
-- response. ES emits @null@ for an unset @full_name@ \/ @email@ rather
-- than omitting them, so those stay 'Maybe' on decode and encode.
data User = User
  { uUsername :: UserName,
    uRoles :: [RoleName],
    uFullName :: Maybe Text,
    uEmail :: Maybe Text,
    uEnabled :: Bool,
    uMetadata :: KeyMap Value,
    uExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

userKnownKeys :: [Text]
userKnownKeys = ["username", "roles", "full_name", "email", "enabled", "metadata"]

instance FromJSON User where
  parseJSON = withObject "User" $ \o -> do
    username <- o .: "username"
    roles <- fromMaybe [] <$> o .:? "roles"
    fullName <- o .:? "full_name"
    email <- o .:? "email"
    enabled <- fromMaybe True <$> o .:? "enabled"
    metadata <- fromMaybe KM.empty <$> o .:? "metadata"
    let extras =
          KM.fromList $
            filter ((`notElem` userKnownKeys) . toText . fst) $
              KM.toList o
    pure
      User
        { uUsername = username,
          uRoles = roles,
          uFullName = fullName,
          uEmail = email,
          uEnabled = enabled,
          uMetadata = metadata,
          uExtras = extras
        }

instance ToJSON User where
  toJSON User {..} =
    omitNulls $
      catMaybes
        [ Just ("username" .= uUsername),
          Just ("roles" .= uRoles),
          Just ("full_name" .= uFullName),
          Just ("email" .= uEmail),
          Just ("enabled" .= uEnabled),
          Just ("metadata" .= uMetadata)
        ]
        <> [toPair kv | kv <- KM.toList uExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Create/update body
------------------------------------------------------------------------------

-- | The PUT body for @\/_security\/user\/{username}@. The same endpoint
-- handles create and update, so every field is 'Maybe' except @roles@
-- (which ES replaces wholesale when present). 'ucbPassword' is required
-- on create but absent on a pure-update. It is wrapped in 'SecretText'
-- so 'show' never leaks it.
data UserCreateBody = UserCreateBody
  { ucbPassword :: Maybe SecretText,
    ucbRoles :: [RoleName],
    ucbFullName :: Maybe Text,
    ucbEmail :: Maybe Text,
    ucbEnabled :: Maybe Bool,
    ucbMetadata :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | Empty body — @enabled@ left to the server default (@true@ on
-- create, unchanged on update), no password, no roles.
defaultUserCreateBody :: UserCreateBody
defaultUserCreateBody =
  UserCreateBody
    { ucbPassword = Nothing,
      ucbRoles = [],
      ucbFullName = Nothing,
      ucbEmail = Nothing,
      ucbEnabled = Nothing,
      ucbMetadata = KM.empty
    }

instance ToJSON UserCreateBody where
  toJSON UserCreateBody {..} =
    omitNulls $
      catMaybes
        [ ("password" .=) <$> ucbPassword,
          Just ("roles" .= ucbRoles),
          ("full_name" .=) <$> ucbFullName,
          ("email" .=) <$> ucbEmail,
          ("enabled" .=) <$> ucbEnabled,
          Just ("metadata" .= ucbMetadata)
        ]

instance FromJSON UserCreateBody where
  parseJSON = withObject "UserCreateBody" $ \o -> do
    password <- o .:? "password"
    roles <- fromMaybe [] <$> o .:? "roles"
    fullName <- o .:? "full_name"
    email <- o .:? "email"
    enabled <- o .:? "enabled"
    metadata <- fromMaybe KM.empty <$> o .:? "metadata"
    pure
      UserCreateBody
        { ucbPassword = password,
          ucbRoles = roles,
          ucbFullName = fullName,
          ucbEmail = email,
          ucbEnabled = enabled,
          ucbMetadata = metadata
        }

------------------------------------------------------------------------------
-- PUT / DELETE responses
------------------------------------------------------------------------------

-- | Response of @PUT /_security/user/{username}@:
-- @{"created":true}@ (false when the user was updated rather than
-- created).
newtype UserCreatedResponse = UserCreatedResponse
  { ucCreated :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON UserCreatedResponse where
  parseJSON = withObject "UserCreatedResponse" $ \o ->
    -- Explicit 'UserCreatedResponse <$>' breaks the otherwise-recursive
    -- inference of @o .: "created"@ back into this instance.
    UserCreatedResponse <$> o .: "created"

instance ToJSON UserCreatedResponse where
  toJSON UserCreatedResponse {..} = object ["created" .= ucCreated]

-- | Response of @DELETE /_security/user/{username}@:
-- @{"found":true,"acknowledged":true}@. @found@ is @false@ (or absent
-- on older ES) when the user did not exist.
data UserDeletedResponse = UserDeletedResponse
  { udFound :: Maybe Bool,
    udAcknowledged :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON UserDeletedResponse where
  parseJSON = withObject "UserDeletedResponse" $ \o -> do
    found <- o .:? "found"
    ack <- o .: "acknowledged"
    pure UserDeletedResponse {udFound = found, udAcknowledged = ack}

instance ToJSON UserDeletedResponse where
  toJSON UserDeletedResponse {..} =
    omitNulls $
      catMaybes
        [ ("found" .=) <$> udFound,
          Just ("acknowledged" .= udAcknowledged)
        ]

------------------------------------------------------------------------------
-- List response
------------------------------------------------------------------------------

-- | Response of @GET /_security/user[/{username}]@: an ES object keyed
-- by username, each value a 'User'.
newtype UsersListResponse = UsersListResponse
  { usersListEntries :: [(UserName, User)]
  }
  deriving stock (Eq, Show)

instance FromJSON UsersListResponse where
  parseJSON = withObject "UsersListResponse" $ \o -> do
    entries <- traverse parseEntry (KM.toList o)
    pure (UsersListResponse entries)
    where
      parseEntry (k, v) = do
        u <- parseJSON v
        pure (UserName (toText k), u)

instance ToJSON UsersListResponse where
  toJSON (UsersListResponse entries) =
    Object (KM.fromList [(fromText (unUserName n), toJSON u) | (n, u) <- entries])

------------------------------------------------------------------------------
-- Change password
------------------------------------------------------------------------------

-- | Body of @POST /_security/user/{username}/_password@:
-- @{"password":"..."}@. The password is wrapped in 'SecretText' so
-- 'show' never leaks it.
newtype ChangePasswordBody = ChangePasswordBody
  { cpbPassword :: SecretText
  }
  deriving stock (Eq, Show)

instance ToJSON ChangePasswordBody where
  toJSON (ChangePasswordBody pw) = object ["password" .= pw]

instance FromJSON ChangePasswordBody where
  parseJSON = withObject "ChangePasswordBody" $ \o ->
    ChangePasswordBody <$> o .: "password"

------------------------------------------------------------------------------
-- Has privileges
------------------------------------------------------------------------------

-- | Request body for @POST /_security/user[/{username}]/_has_privileges@.
-- The wire shape nests privileges under per-pattern and per-resource
-- objects; the encoder builds that nesting from the flat Haskell lists.
data HasPrivilegesRequest = HasPrivilegesRequest
  { -- | @cluster@ — cluster privileges to check.
    hprCluster :: [ClusterPrivilege],
    -- | @index@ — @(pattern, privileges)@ pairs; encoded as
    -- @{pattern: {privileges: [...]}}@.
    hprIndex :: [(IndexPattern, [IndexPrivilegeName])],
    -- | @application@ — @(application, per-resource)@ pairs; encoded as
    -- @{app: {resource: {privileges: [...]}}}@.
    hprApplication :: [(ApplicationName, [(ResourceName, [ApplicationPrivilegeName])])]
  }
  deriving stock (Eq, Show)

-- | An empty request — checks nothing, @has_all_requested@ will be
-- @true@.
defaultHasPrivilegesRequest :: HasPrivilegesRequest
defaultHasPrivilegesRequest =
  HasPrivilegesRequest
    { hprCluster = [],
      hprIndex = [],
      hprApplication = []
    }

instance ToJSON HasPrivilegesRequest where
  toJSON HasPrivilegesRequest {..} =
    omitNulls $
      catMaybes
        [ if null hprCluster then Nothing else Just ("cluster" .= hprCluster),
          if null hprIndex then Nothing else Just ("index" .= object indexPairs),
          if null hprApplication then Nothing else Just ("application" .= object appPairs)
        ]
    where
      -- One object key per index pattern:
      -- @{pattern: {privileges: [...]}}@. The generator is at the
      -- outer level, producing one 'Pair' per pattern.
      indexPairs :: [Pair]
      indexPairs =
        [ fromText (unIndexPattern p) .= object ["privileges" .= ps]
          | (p, ps) <- hprIndex
        ]
      -- One object key per application, nesting one object per resource:
      -- @{app: {resource: {privileges: [...]}}}@.
      appPairs :: [Pair]
      appPairs =
        [ fromText (unApplicationName a)
            .= object
              [ fromText (unResourceName r) .= object ["privileges" .= ps]
                | (r, ps) <- rss
              ]
          | (a, rss) <- hprApplication
        ]

instance FromJSON HasPrivilegesRequest where
  parseJSON = withObject "HasPrivilegesRequest" $ \o -> do
    cluster <- fromMaybe [] <$> o .:? "cluster"
    index <- parseIndexSection =<< o .:? "index"
    application <- parseApplicationSection =<< o .:? "application"
    pure
      HasPrivilegesRequest
        { hprCluster = cluster,
          hprIndex = index,
          hprApplication = application
        }
    where
      parseIndexSection :: Maybe Value -> Parser [(IndexPattern, [IndexPrivilegeName])]
      parseIndexSection Nothing = pure []
      parseIndexSection (Just v) =
        withObject
          "HasPrivilegesRequest.index"
          ( \o' ->
              fmap concat $
                traverse parseIndexEntry (KM.toList o')
          )
          v

      parseIndexEntry :: (Key, Value) -> Parser [(IndexPattern, [IndexPrivilegeName])]
      parseIndexEntry (k, v) = do
        privs <-
          withObject
            "has-privileges index entry"
            (\o' -> fromMaybe [] <$> o' .:? "privileges")
            v
        pure [(IndexPattern (toText k), privs)]

      parseApplicationSection ::
        Maybe Value ->
        Parser [(ApplicationName, [(ResourceName, [ApplicationPrivilegeName])])]
      parseApplicationSection Nothing = pure []
      parseApplicationSection (Just v) =
        withObject
          "HasPrivilegesRequest.application"
          ( \o' ->
              traverse parseAppEntry (KM.toList o')
          )
          v

      parseAppEntry ::
        (Key, Value) ->
        Parser (ApplicationName, [(ResourceName, [ApplicationPrivilegeName])])
      parseAppEntry (k, v) = do
        resources <-
          withObject
            "has-privileges application entry"
            ( \o' ->
                traverse parseResourceEntry (KM.toList o')
            )
            v
        pure (ApplicationName (toText k), resources)

      parseResourceEntry ::
        (Key, Value) ->
        Parser (ResourceName, [ApplicationPrivilegeName])
      parseResourceEntry (k, v) = do
        privs <-
          withObject
            "has-privileges resource entry"
            (\o' -> fromMaybe [] <$> o' .:? "privileges")
            v
        pure (ResourceName (toText k), privs)

-- | The index privileges result for a single pattern: a per-privilege
-- boolean map.
newtype HasPrivilegesIndexResult = HasPrivilegesIndexResult
  { hpirPrivileges :: [(IndexPrivilegeName, Bool)]
  }
  deriving stock (Eq, Show)

instance FromJSON HasPrivilegesIndexResult where
  parseJSON = withObject "HasPrivilegesIndexResult" $ \o ->
    pure $
      HasPrivilegesIndexResult
        [ (IndexPrivilegeName (toText k), b)
          | (k, v) <- KM.toList o,
            Just b <- [parseBool v]
        ]

instance ToJSON HasPrivilegesIndexResult where
  toJSON (HasPrivilegesIndexResult ps) =
    Object $
      KM.fromList
        [ fromText (unIndexPrivilegeName p) .= Bool b
          | (p, b) <- ps
        ]

-- | The application privileges result for a single application: a
-- per-resource, per-privilege boolean tree.
newtype HasPrivilegesApplicationResult = HasPrivilegesApplicationResult
  { hparResources :: [(ResourceName, [(ApplicationPrivilegeName, Bool)])]
  }
  deriving stock (Eq, Show)

instance FromJSON HasPrivilegesApplicationResult where
  parseJSON = withObject "HasPrivilegesApplicationResult" $ \o -> do
    rs <- traverse parseResource (KM.toList o)
    pure (HasPrivilegesApplicationResult rs)
    where
      parseResource (k, v) = do
        privs <-
          withObject
            "has-privileges application resource"
            ( \o' ->
                pure
                  [ (ApplicationPrivilegeName (toText k'), b)
                    | (k', v') <- KM.toList o',
                      Just b <- [parseBool v']
                  ]
            )
            v
        pure (ResourceName (toText k), privs)

instance ToJSON HasPrivilegesApplicationResult where
  toJSON (HasPrivilegesApplicationResult rs) =
    Object $
      KM.fromList
        [ fromText (unResourceName r) .= object privPairs
          | (r, ps) <- rs,
            let privPairs =
                  [ fromText (unApplicationPrivilegeName p) .= Bool b
                    | (p, b) <- ps
                  ]
        ]

-- | Response of @POST /_security/user[/{username}]/_has_privileges@:
-- the requesting username, an overall @has_all_requested@ flag, and a
-- per-privilege boolean tree mirroring the 'HasPrivilegesRequest'
-- shape.
data HasPrivilegesResponse = HasPrivilegesResponse
  { hpUsername :: UserName,
    hpHasAllRequested :: Bool,
    hpCluster :: [(ClusterPrivilege, Bool)],
    hpIndex :: [(IndexPattern, [(IndexPrivilegeName, Bool)])],
    hpApplication :: [(ApplicationName, [(ResourceName, [(ApplicationPrivilegeName, Bool)])])]
  }
  deriving stock (Eq, Show)

instance FromJSON HasPrivilegesResponse where
  parseJSON = withObject "HasPrivilegesResponse" $ \o -> do
    username <- o .: "username"
    hasAll <- o .: "has_all_requested"
    cluster <- parseClusterBools =<< o .:? "cluster"
    index <- parseIndexResults =<< o .:? "index"
    application <- parseApplicationResults =<< o .:? "application"
    pure
      HasPrivilegesResponse
        { hpUsername = username,
          hpHasAllRequested = hasAll,
          hpCluster = cluster,
          hpIndex = index,
          hpApplication = application
        }
    where
      parseClusterBools :: Maybe Value -> Parser [(ClusterPrivilege, Bool)]
      parseClusterBools Nothing = pure []
      parseClusterBools (Just v) =
        withObject
          "HasPrivilegesResponse.cluster"
          (\o' -> pure [(ClusterPrivilege (toText k), b) | (k, v') <- KM.toList o', Just b <- [parseBool v']])
          v

      parseIndexResults ::
        Maybe Value ->
        Parser [(IndexPattern, [(IndexPrivilegeName, Bool)])]
      parseIndexResults Nothing = pure []
      parseIndexResults (Just v) =
        withObject
          "HasPrivilegesResponse.index"
          ( \o' ->
              traverse
                (\(k, v') -> (IndexPattern (toText k),) . hpirPrivileges <$> parseJSON v')
                (KM.toList o')
          )
          v

      parseApplicationResults ::
        Maybe Value ->
        Parser [(ApplicationName, [(ResourceName, [(ApplicationPrivilegeName, Bool)])])]
      parseApplicationResults Nothing = pure []
      parseApplicationResults (Just v) =
        withObject
          "HasPrivilegesResponse.application"
          ( \o' ->
              traverse
                (\(k, v') -> (ApplicationName (toText k),) . hparResources <$> parseJSON v')
                (KM.toList o')
          )
          v

instance ToJSON HasPrivilegesResponse where
  toJSON HasPrivilegesResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("username" .= hpUsername),
          Just ("has_all_requested" .= hpHasAllRequested),
          if null hpCluster
            then Nothing
            else
              Just
                ( "cluster"
                    .= object
                      [fromText (unClusterPrivilege p) .= Bool b | (p, b) <- hpCluster]
                ),
          if null hpIndex
            then Nothing
            else
              Just
                ( "index"
                    .= object
                      [ fromText (unIndexPattern p) .= toJSON (HasPrivilegesIndexResult ps)
                        | (p, ps) <- hpIndex
                      ]
                ),
          if null hpApplication
            then Nothing
            else
              Just
                ( "application"
                    .= object
                      [ fromText (unApplicationName a) .= toJSON (HasPrivilegesApplicationResult rs)
                        | (a, rs) <- hpApplication
                      ]
                )
        ]

-- | Extract a 'Bool' from a 'Value' that ES guarantees is a JSON
-- boolean. Returns 'Nothing' for non-bool leaves, in which case the
-- list-comprehension decoders above /silently skip/ that entry. ES
-- contractually returns booleans for every requested privilege, so in
-- practice no entry is dropped; the silent-skip is a deliberate
-- forward-compat choice (a future non-bool leaf would not abort the
-- whole parse). Callers that need lossless accounting should compare
-- the request privilege set against the response keys.
parseBool :: Value -> Maybe Bool
parseBool (Bool b) = Just b
parseBool _ = Nothing

------------------------------------------------------------------------------
-- Effective privileges (GET /_security/user/_privileges)
------------------------------------------------------------------------------

-- | One index-privileges entry in the @GET /_security/user/_privileges@
-- response: @{names, privileges}@ (no field-security or query, unlike
-- the richer 'IndexPrivilege' in a role body).
data UserIndexPrivileges = UserIndexPrivileges
  { uipNames :: [IndexPattern],
    uipPrivileges :: [IndexPrivilegeName]
  }
  deriving stock (Eq, Show)

instance FromJSON UserIndexPrivileges where
  parseJSON = withObject "UserIndexPrivileges" $ \o -> do
    names <- fromMaybe [] <$> o .:? "names"
    privs <- fromMaybe [] <$> o .:? "privileges"
    pure UserIndexPrivileges {uipNames = names, uipPrivileges = privs}

instance ToJSON UserIndexPrivileges where
  toJSON UserIndexPrivileges {..} =
    object
      [ "names" .= uipNames,
        "privileges" .= uipPrivileges
      ]

-- | One application-privileges entry in the
-- @GET /_security/user/_privileges@ response: @{application,
-- privileges, resources}@.
data UserApplicationPrivileges = UserApplicationPrivileges
  { uapApplication :: ApplicationName,
    uapPrivileges :: [ApplicationPrivilegeName],
    uapResources :: [ResourceName]
  }
  deriving stock (Eq, Show)

instance FromJSON UserApplicationPrivileges where
  parseJSON = withObject "UserApplicationPrivileges" $ \o -> do
    app <- o .: "application"
    privs <- fromMaybe [] <$> o .:? "privileges"
    resources <- fromMaybe [] <$> o .:? "resources"
    pure
      UserApplicationPrivileges
        { uapApplication = app,
          uapPrivileges = privs,
          uapResources = resources
        }

instance ToJSON UserApplicationPrivileges where
  toJSON UserApplicationPrivileges {..} =
    object
      [ "application" .= uapApplication,
        "privileges" .= uapPrivileges,
        "resources" .= uapResources
      ]

-- | Response of @GET /_security/user/_privileges@: the current user's
-- effective privileges.
data UserPrivileges = UserPrivileges
  { upUsername :: UserName,
    upCluster :: [ClusterPrivilege],
    upIndex :: [UserIndexPrivileges],
    upApplication :: [UserApplicationPrivileges],
    upRunAs :: [Text],
    upExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

userPrivilegesKnownKeys :: [Text]
userPrivilegesKnownKeys =
  ["username", "cluster", "index", "application", "run_as"]

instance FromJSON UserPrivileges where
  parseJSON = withObject "UserPrivileges" $ \o -> do
    username <- o .: "username"
    cluster <- fromMaybe [] <$> o .:? "cluster"
    index <- fromMaybe [] <$> o .:? "index"
    application <- fromMaybe [] <$> o .:? "application"
    runAs <- fromMaybe [] <$> o .:? "run_as"
    let extras =
          KM.fromList $
            filter ((`notElem` userPrivilegesKnownKeys) . toText . fst) $
              KM.toList o
    pure
      UserPrivileges
        { upUsername = username,
          upCluster = cluster,
          upIndex = index,
          upApplication = application,
          upRunAs = runAs,
          upExtras = extras
        }

instance ToJSON UserPrivileges where
  toJSON UserPrivileges {..} =
    omitNulls $
      catMaybes
        [ Just ("username" .= upUsername),
          Just ("cluster" .= upCluster),
          Just ("index" .= upIndex),
          Just ("application" .= upApplication),
          Just ("run_as" .= upRunAs)
        ]
        <> [toPair kv | kv <- KM.toList upExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

userRolesLens :: Lens' User [RoleName]
userRolesLens = lens uRoles (\x y -> x {uRoles = y})

userFullNameLens :: Lens' User (Maybe Text)
userFullNameLens = lens uFullName (\x y -> x {uFullName = y})

userEmailLens :: Lens' User (Maybe Text)
userEmailLens = lens uEmail (\x y -> x {uEmail = y})

userEnabledLens :: Lens' User Bool
userEnabledLens = lens uEnabled (\x y -> x {uEnabled = y})

userMetadataLens :: Lens' User (KeyMap Value)
userMetadataLens = lens uMetadata (\x y -> x {uMetadata = y})

userExtrasLens :: Lens' User (KeyMap Value)
userExtrasLens = lens uExtras (\x y -> x {uExtras = y})

userCreateBodyPasswordLens :: Lens' UserCreateBody (Maybe SecretText)
userCreateBodyPasswordLens =
  lens ucbPassword (\x y -> x {ucbPassword = y})

userCreateBodyRolesLens :: Lens' UserCreateBody [RoleName]
userCreateBodyRolesLens = lens ucbRoles (\x y -> x {ucbRoles = y})

userCreateBodyFullNameLens :: Lens' UserCreateBody (Maybe Text)
userCreateBodyFullNameLens =
  lens ucbFullName (\x y -> x {ucbFullName = y})

userCreateBodyEmailLens :: Lens' UserCreateBody (Maybe Text)
userCreateBodyEmailLens = lens ucbEmail (\x y -> x {ucbEmail = y})

userCreateBodyEnabledLens :: Lens' UserCreateBody (Maybe Bool)
userCreateBodyEnabledLens =
  lens ucbEnabled (\x y -> x {ucbEnabled = y})

userCreateBodyMetadataLens ::
  Lens' UserCreateBody (KeyMap Value)
userCreateBodyMetadataLens =
  lens ucbMetadata (\x y -> x {ucbMetadata = y})

hasPrivilegesRequestClusterLens ::
  Lens' HasPrivilegesRequest [ClusterPrivilege]
hasPrivilegesRequestClusterLens =
  lens hprCluster (\x y -> x {hprCluster = y})

hasPrivilegesRequestIndexLens ::
  Lens' HasPrivilegesRequest [(IndexPattern, [IndexPrivilegeName])]
hasPrivilegesRequestIndexLens =
  lens hprIndex (\x y -> x {hprIndex = y})

hasPrivilegesRequestApplicationLens ::
  Lens'
    HasPrivilegesRequest
    [(ApplicationName, [(ResourceName, [ApplicationPrivilegeName])])]
hasPrivilegesRequestApplicationLens =
  lens hprApplication (\x y -> x {hprApplication = y})
