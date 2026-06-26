{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Security.Authentication
-- Description : Types for the ES X-Pack Security authentication APIs (/_security/_authenticate, _whoami, _logout)
--
-- Response shape for @GET /_security/_authenticate@, which returns
-- information about the credentials the request was made with. The same
-- endpoint validates an API key when it is supplied via the
-- @Authorization: ApiKey \<encoded>@ header (there is no separate
-- @\/_security\/api_key\/_authenticate@ endpoint).
--
-- The response overlaps a 'User' (username, roles, full_name, email,
-- metadata, enabled) but adds the authentication \/ lookup realms, the
-- @authentication_provider@, and a @principal@; it therefore has its own
-- type rather than reusing 'User'. Unknown sibling fields (e.g. @api_key@
-- metadata when authenticated with an API key) survive a round-trip in
-- 'authExtras'.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/security-api-authenticate.html>.
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/security-api-whoami.html>
-- and
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/security-api-logout.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Security.Authentication
  ( -- * Authenticate
    AuthenticateResponse (..),
    SecurityRealm (..),
    authenticateResponseExtrasLens,

    -- * GET /_security/_whoami
    WhoAmIResponse (..),
    whoAmIResponseExtrasLens,

    -- * POST /_security/_logout
    LogoutRequest (..),
    defaultLogoutRequest,
    LogoutResponse (..),
  )
where

import Data.Aeson
import Data.Aeson.Key (toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens, omitNulls)
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Roles
  ( RoleName (..),
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Users
  ( UserName (..),
  )

------------------------------------------------------------------------------
-- Realm
------------------------------------------------------------------------------

-- | One of the @authentication_realm@ \/ @lookup_realm@ sub-objects in an
-- 'AuthenticateResponse': a name + type pair.
data SecurityRealm = SecurityRealm
  { srName :: Maybe Text,
    srType :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SecurityRealm where
  parseJSON = withObject "SecurityRealm" $ \o -> do
    name <- o .:? "name"
    typ <- o .:? "type"
    pure SecurityRealm {srName = name, srType = typ}

instance ToJSON SecurityRealm where
  toJSON SecurityRealm {..} =
    omitNulls $
      catMaybes
        [ ("name" .=) <$> srName,
          ("type" .=) <$> srType
        ]

------------------------------------------------------------------------------
-- Authenticate response
------------------------------------------------------------------------------

-- | Response of @GET /_security/_authenticate@: the principal the request
-- authenticated as, plus the realms that resolved it.
data AuthenticateResponse = AuthenticateResponse
  { authUsername :: UserName,
    authRoles :: [RoleName],
    authFullName :: Maybe Text,
    authEmail :: Maybe Text,
    authEnabled :: Maybe Bool,
    authMetadata :: KeyMap Value,
    -- | @authentication_realm@ — the realm that authenticated the
    -- credential.
    authAuthenticationRealm :: Maybe SecurityRealm,
    -- | @lookup_realm@ — the realm the user was looked up in (may differ
    -- from the authentication realm for delegated authentication).
    authLookupRealm :: Maybe SecurityRealm,
    -- | @authentication_provider@ — e.g. @reserved@, @realm1@, @_api_key@.
    authAuthenticationProvider :: Maybe Text,
    -- | @principal@ — the principal identifier (usually the username, but
    -- a distinct field on the wire).
    authPrincipal :: Maybe Text,
    -- | Catch-all for every other sibling field ES adds in future (e.g.
    -- @api_key@ metadata when authenticated with an API key) so decode is
    -- forward-compatible and @encode . decode@ round-trips.
    authExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

authenticateKnownKeys :: [Text]
authenticateKnownKeys =
  [ "username",
    "roles",
    "full_name",
    "email",
    "enabled",
    "metadata",
    "authentication_realm",
    "lookup_realm",
    "authentication_provider",
    "principal"
  ]

instance FromJSON AuthenticateResponse where
  parseJSON = withObject "AuthenticateResponse" $ \o -> do
    username <- o .: "username"
    roles <- fromMaybe [] <$> o .:? "roles"
    fullName <- o .:? "full_name"
    email <- o .:? "email"
    enabled <- o .:? "enabled"
    metadata <- fromMaybe KM.empty <$> o .:? "metadata"
    authRealm <- o .:? "authentication_realm"
    lookupRealm <- o .:? "lookup_realm"
    authProvider <- o .:? "authentication_provider"
    principal <- o .:? "principal"
    let extras =
          KM.fromList $
            filter ((`notElem` authenticateKnownKeys) . toText . fst) $
              KM.toList o
    pure
      AuthenticateResponse
        { authUsername = username,
          authRoles = roles,
          authFullName = fullName,
          authEmail = email,
          authEnabled = enabled,
          authMetadata = metadata,
          authAuthenticationRealm = authRealm,
          authLookupRealm = lookupRealm,
          authAuthenticationProvider = authProvider,
          authPrincipal = principal,
          authExtras = extras
        }

instance ToJSON AuthenticateResponse where
  toJSON AuthenticateResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("username" .= authUsername),
          Just ("roles" .= authRoles),
          ("full_name" .=) <$> authFullName,
          ("email" .=) <$> authEmail,
          ("enabled" .=) <$> authEnabled,
          Just ("metadata" .= authMetadata),
          ("authentication_realm" .=) <$> authAuthenticationRealm,
          ("lookup_realm" .=) <$> authLookupRealm,
          ("authentication_provider" .=) <$> authAuthenticationProvider,
          ("principal" .=) <$> authPrincipal
        ]
        <> [toPair kv | kv <- KM.toList authExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- GET /_security/_whoami
------------------------------------------------------------------------------

-- | Response of @GET /_security/_whoami@ (ES 7.16+): a slimmer view of the
-- current authenticated user than 'AuthenticateResponse'. The wire object
-- carries @username@, @roles@, the optional @principal@ \/ @delegate@
-- fields, the @authentication_realm@ (and optionally the @lookup_realm@).
-- @principal@, @delegate@ and @lookup_realm@ are 'Maybe' for cross-version
-- robustness; unknown sibling fields survive a round-trip in 'wmExtras'.
data WhoAmIResponse = WhoAmIResponse
  { wmUsername :: UserName,
    wmRoles :: [RoleName],
    wmPrincipal :: Maybe Text,
    wmDelegate :: Maybe Bool,
    wmAuthenticationRealm :: SecurityRealm,
    wmLookupRealm :: Maybe SecurityRealm,
    wmExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

whoAmIResponseKnownKeys :: [Text]
whoAmIResponseKnownKeys =
  [ "username",
    "roles",
    "principal",
    "delegate",
    "authentication_realm",
    "lookup_realm"
  ]

instance FromJSON WhoAmIResponse where
  parseJSON = withObject "WhoAmIResponse" $ \o -> do
    username <- o .: "username"
    roles <- fromMaybe [] <$> o .:? "roles"
    principal <- o .:? "principal"
    delegate <- o .:? "delegate"
    authRealm <- o .: "authentication_realm"
    lookupRealm <- o .:? "lookup_realm"
    let extras =
          KM.fromList $
            filter ((`notElem` whoAmIResponseKnownKeys) . toText . fst) $
              KM.toList o
    pure
      WhoAmIResponse
        { wmUsername = username,
          wmRoles = roles,
          wmPrincipal = principal,
          wmDelegate = delegate,
          wmAuthenticationRealm = authRealm,
          wmLookupRealm = lookupRealm,
          wmExtras = extras
        }

instance ToJSON WhoAmIResponse where
  toJSON WhoAmIResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("username" .= wmUsername),
          Just ("roles" .= wmRoles),
          ("principal" .=) <$> wmPrincipal,
          ("delegate" .=) <$> wmDelegate,
          Just ("authentication_realm" .= wmAuthenticationRealm),
          ("lookup_realm" .=) <$> wmLookupRealm
        ]
        <> [toPair kv | kv <- KM.toList wmExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- POST /_security/_logout
------------------------------------------------------------------------------

-- | Request body for @POST /_security/_logout@: the SAML\/OIDC SSO access
-- @token@ to invalidate (and, optionally, its @refresh_token@). ES rejects
-- an empty body, so the @token@ is required; pass 'defaultLogoutRequest'
-- and set 'lrToken'.
data LogoutRequest = LogoutRequest
  { lrToken :: Text,
    lrRefreshToken :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Minimal logout request carrying only the access token.
defaultLogoutRequest :: Text -> LogoutRequest
defaultLogoutRequest token =
  LogoutRequest {lrToken = token, lrRefreshToken = Nothing}

instance ToJSON LogoutRequest where
  toJSON LogoutRequest {..} =
    omitNulls $
      catMaybes
        [ Just ("token" .= lrToken),
          ("refresh_token" .=) <$> lrRefreshToken
        ]

instance FromJSON LogoutRequest where
  parseJSON = withObject "LogoutRequest" $ \o -> do
    token <- o .: "token"
    refreshToken <- o .:? "refresh_token"
    pure LogoutRequest {lrToken = token, lrRefreshToken = refreshToken}

-- | Response of @POST /_security/_logout@: @{"changed":true}@ when a
-- SAML\/OIDC SSO token was found and removed, @{"changed":false}@ when no
-- token matched.
newtype LogoutResponse = LogoutResponse
  { loChanged :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON LogoutResponse where
  parseJSON = withObject "LogoutResponse" $ \o ->
    LogoutResponse <$> o .: "changed"

instance ToJSON LogoutResponse where
  toJSON LogoutResponse {..} = object ["changed" .= loChanged]

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

authenticateResponseExtrasLens :: Lens' AuthenticateResponse (KeyMap Value)
authenticateResponseExtrasLens =
  lens authExtras (\x y -> x {authExtras = y})

whoAmIResponseExtrasLens :: Lens' WhoAmIResponse (KeyMap Value)
whoAmIResponseExtrasLens =
  lens wmExtras (\x y -> x {wmExtras = y})
