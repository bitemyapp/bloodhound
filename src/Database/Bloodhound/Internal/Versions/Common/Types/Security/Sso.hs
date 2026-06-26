{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Security.Sso
-- Description : Types for the ES X-Pack Security SSO / token APIs
--
-- Request and response shapes for the single-sign-on and OAuth2 token
-- endpoints under @\/_security\/oauth2@, @\/_security\/oidc@, and
-- @\/_security\/saml@ (ES X-Pack only — OpenSearch does not implement
-- these). The SAML and OpenID Connect flows are SP-initiated SSO: a
-- @...\/prepare@ call mints an authentication-request URL, the user's
-- browser is redirected to the IdP, and the resulting @...\/authenticate@
-- call exchanges the IdP response for an Elasticsearch access\/refresh
-- token pair.
--
-- OAuth2 token API (@\/_security\/oauth2\/token@):
--
-- * @POST /_security/oauth2/token@ — 'GetTokenRequest' body,
--   'GetTokenResponse'. Mints a bearer token via one of four grant
--   types ('OAuth2GrantType'). @client_credentials@ yields an
--   access-only token; @password@ \/ @_kerberos@ also return a
--   @refresh_token@.
-- * @DELETE /_security/oauth2/token@ — 'InvalidateTokenRequest' body,
--   'InvalidateTokenResponse'. Revokes a token (or every token for a
--   realm\/user). The natural DELETE counterpart to the POST above.
--
-- SAML API (@\/_security\/saml@):
--
-- * @POST /_security/saml/prepare@ — 'SamlPrepareRequest' body,
--   'SamlPrepareResponse' (the redirect URL + the request @id@ the
--   caller must echo back at authenticate time).
-- * @POST /_security/saml/authenticate@ — 'SamlAuthenticateRequest'
--   body, 'SsoTokenResponse' (an access\/refresh token pair).
-- * @POST /_security/saml/logout@ — 'SamlLogoutRequest' body,
--   'SsoRedirectResponse' (an optional IdP logout redirect URL).
--
-- OpenID Connect API (@\/_security\/oidc@):
--
-- * @POST /_security/oidc/prepare@ — 'OidcPrepareRequest' body,
--   'OidcPrepareResponse' (the redirect URL + the @state@ \/ @nonce@
--   the caller must echo back at authenticate time).
-- * @POST /_security/oidc/authenticate@ — 'OidcAuthenticateRequest'
--   body, 'SsoTokenResponse'.
-- * @POST /_security/oidc/logout@ — 'OidcLogoutRequest' body,
--   'SsoRedirectResponse'.
--
-- The SAML and OIDC @authenticate@ responses share the
-- 'SsoTokenResponse' token-pair shape; the OAuth2 @POST@ response
-- ('GetTokenResponse') additionally carries the elaborate
-- 'TokenAuthentication' detail block.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/security-api.html#security-token-apis>.
module Database.Bloodhound.Internal.Versions.Common.Types.Security.Sso
  ( -- * Identity
    SsoToken (..),
    SsoRefreshToken (..),

    -- * OAuth2 token — get (POST /_security/oauth2/token)
    OAuth2GrantType (..),
    oAuth2GrantTypeText,
    GetTokenRequest (..),
    defaultGetTokenRequest,
    GetTokenResponse (..),
    TokenAuthentication (..),
    SsoRealmInfo (..),
    tokenAuthenticationExtrasLens,

    -- * OAuth2 token — invalidate (DELETE /_security/oauth2/token)
    InvalidateTokenRequest (..),
    defaultInvalidateTokenRequest,
    InvalidateTokenResponse (..),
    InvalidateTokenError (..),

    -- * Shared authenticate / logout responses
    SsoTokenResponse (..),
    SsoRedirectResponse (..),

    -- * SAML (/_security/saml/*)
    SamlPrepareRequest (..),
    defaultSamlPrepareRequest,
    SamlPrepareResponse (..),
    SamlAuthenticateRequest (..),
    SamlLogoutRequest (..),

    -- * OpenID Connect (/_security/oidc/*)
    OidcPrepareRequest (..),
    defaultOidcPrepareRequest,
    OidcPrepareResponse (..),
    OidcAuthenticateRequest (..),
    OidcLogoutRequest (..),
  )
where

import Data.Aeson
import Data.Aeson.Key (toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens, omitNulls)
import Database.Bloodhound.Internal.Utils.Secret (SecretText (..))

------------------------------------------------------------------------------
-- Identity
------------------------------------------------------------------------------

-- | An Elasticsearch access token — the @access_token@ string returned
-- by every token-minting endpoint. Sent back to ES in an
-- @Authorization: Bearer ...@ header. The inner 'SecretText' ensures
-- 'show' never leaks the token.
newtype SsoToken = SsoToken {unSsoToken :: SecretText}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | An Elasticsearch refresh token — the @refresh_token@ string used to
-- mint a new access token before the old one expires. Returned by the
-- @password@, @_kerberos@, and SAML\/OIDC authenticate flows (but NOT
-- by @client_credentials@). The inner 'SecretText' ensures 'show'
-- never leaks the token.
newtype SsoRefreshToken = SsoRefreshToken {unSsoRefreshToken :: SecretText}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

------------------------------------------------------------------------------
-- OAuth2 token — get (POST /_security/oauth2/token)
------------------------------------------------------------------------------

-- | The @grant_type@ discriminator for @POST /_security/oauth2/token@.
data OAuth2GrantType
  = -- | @password@ — exchange a username + password for a token pair.
    OAuth2GrantPassword
  | -- | @_kerberos@ — exchange a SPNEGO Kerberos ticket for a token
    -- pair (the leading underscore is part of the wire spelling).
    OAuth2GrantKerberos
  | -- | @client_credentials@ — mint a token for the authenticated
    -- caller; access-only (no refresh token).
    OAuth2GrantClientCredentials
  | -- | @refresh_token@ — refresh an existing token pair.
    OAuth2GrantRefreshToken
  deriving stock (Eq, Show)

-- | The wire spelling of each 'OAuth2GrantType'.
oAuth2GrantTypeText :: OAuth2GrantType -> Text
oAuth2GrantTypeText OAuth2GrantPassword = "password"
oAuth2GrantTypeText OAuth2GrantKerberos = "_kerberos"
oAuth2GrantTypeText OAuth2GrantClientCredentials = "client_credentials"
oAuth2GrantTypeText OAuth2GrantRefreshToken = "refresh_token"

instance ToJSON OAuth2GrantType where
  toJSON = toJSON . oAuth2GrantTypeText

instance FromJSON OAuth2GrantType where
  parseJSON = withText "OAuth2GrantType" $ \case
    "password" -> pure OAuth2GrantPassword
    "_kerberos" -> pure OAuth2GrantKerberos
    "client_credentials" -> pure OAuth2GrantClientCredentials
    "refresh_token" -> pure OAuth2GrantRefreshToken
    other -> fail ("unknown grant_type: " <> show other)

-- | Request body for @POST /_security/oauth2/token@. The fields
-- populated depend on 'gtqGrantType': @password@ needs
-- 'gtqUsername' \/ 'gtqPassword'; @_kerberos@ needs 'gtqKerberosTicket';
-- @refresh_token@ needs 'gtqRefreshToken'; @client_credentials@ needs
-- none of these. Credential-bearing fields ('gtqPassword',
-- 'gtqKerberosTicket') are wrapped in 'SecretText' so 'show' never
-- leaks them.
data GetTokenRequest = GetTokenRequest
  { gtqGrantType :: OAuth2GrantType,
    gtqUsername :: Maybe Text,
    gtqPassword :: Maybe SecretText,
    gtqKerberosTicket :: Maybe SecretText,
    gtqRefreshToken :: Maybe SsoRefreshToken,
    -- | @scope@ — currently always issued as @FULL@ regardless of the
    -- value sent.
    gtqScope :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Minimal @client_credentials@ request — a token for the caller with
-- no extra selectors.
defaultGetTokenRequest :: GetTokenRequest
defaultGetTokenRequest =
  GetTokenRequest
    { gtqGrantType = OAuth2GrantClientCredentials,
      gtqUsername = Nothing,
      gtqPassword = Nothing,
      gtqKerberosTicket = Nothing,
      gtqRefreshToken = Nothing,
      gtqScope = Nothing
    }

instance ToJSON GetTokenRequest where
  toJSON GetTokenRequest {..} =
    omitNulls $
      catMaybes
        [ Just ("grant_type" .= gtqGrantType),
          ("username" .=) <$> gtqUsername,
          ("password" .=) <$> gtqPassword,
          ("kerberos_ticket" .=) <$> gtqKerberosTicket,
          ("refresh_token" .=) <$> gtqRefreshToken,
          ("scope" .=) <$> gtqScope
        ]

instance FromJSON GetTokenRequest where
  parseJSON = withObject "GetTokenRequest" $ \o -> do
    grantType <- o .: "grant_type"
    username <- o .:? "username"
    password <- o .:? "password"
    kerberosTicket <- o .:? "kerberos_ticket"
    refreshToken <- o .:? "refresh_token"
    scope <- o .:? "scope"
    pure
      GetTokenRequest
        { gtqGrantType = grantType,
          gtqUsername = username,
          gtqPassword = password,
          gtqKerberosTicket = kerberosTicket,
          gtqRefreshToken = refreshToken,
          gtqScope = scope
        }

-- | A realm reference — the shape of the @authentication_realm@ and
-- @lookup_realm@ sub-objects inside 'TokenAuthentication'.
data SsoRealmInfo = SsoRealmInfo
  { sriName :: Maybe Text,
    sriType :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SsoRealmInfo where
  parseJSON = withObject "SsoRealmInfo" $ \o -> do
    name <- o .:? "name"
    typ <- o .:? "type"
    pure SsoRealmInfo {sriName = name, sriType = typ}

instance ToJSON SsoRealmInfo where
  toJSON SsoRealmInfo {..} =
    omitNulls $
      catMaybes
        [ ("name" .=) <$> sriName,
          ("type" .=) <$> sriType
        ]

-- | The nested @authentication@ object in a 'GetTokenResponse' — a
-- description of the user the access token represents, annotated with
-- the realms that authenticated and looked up the user. ES emits
-- @null@ (not omitted) for an unset @full_name@ \/ @email@.
data TokenAuthentication = TokenAuthentication
  { taUsername :: Maybe Text,
    taRoles :: Maybe [Text],
    taFullName :: Maybe Text,
    taEmail :: Maybe Text,
    taMetadata :: Maybe (KeyMap Value),
    taEnabled :: Maybe Bool,
    taAuthenticationRealm :: Maybe SsoRealmInfo,
    taLookupRealm :: Maybe SsoRealmInfo,
    taAuthenticationType :: Maybe Text,
    -- | Catch-all for future sibling fields so decode is
    -- forward-compatible and @encode . decode@ round-trips.
    taExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

tokenAuthenticationKnownKeys :: [Text]
tokenAuthenticationKnownKeys =
  [ "username",
    "roles",
    "full_name",
    "email",
    "metadata",
    "enabled",
    "authentication_realm",
    "lookup_realm",
    "authentication_type"
  ]

instance FromJSON TokenAuthentication where
  parseJSON = withObject "TokenAuthentication" $ \o -> do
    username <- o .:? "username"
    roles <- o .:? "roles"
    fullName <- o .:? "full_name"
    email <- o .:? "email"
    metadata <- o .:? "metadata"
    enabled <- o .:? "enabled"
    authRealm <- o .:? "authentication_realm"
    lookupRealm <- o .:? "lookup_realm"
    authType <- o .:? "authentication_type"
    let extras =
          KM.fromList $
            filter ((`notElem` tokenAuthenticationKnownKeys) . toText . fst) $
              KM.toList o
    pure
      TokenAuthentication
        { taUsername = username,
          taRoles = roles,
          taFullName = fullName,
          taEmail = email,
          taMetadata = metadata,
          taEnabled = enabled,
          taAuthenticationRealm = authRealm,
          taLookupRealm = lookupRealm,
          taAuthenticationType = authType,
          taExtras = extras
        }

instance ToJSON TokenAuthentication where
  toJSON TokenAuthentication {..} =
    omitNulls $
      catMaybes
        [ ("username" .=) <$> taUsername,
          ("roles" .=) <$> taRoles,
          ("full_name" .=) <$> taFullName,
          ("email" .=) <$> taEmail,
          ("metadata" .=) <$> taMetadata,
          ("enabled" .=) <$> taEnabled,
          ("authentication_realm" .=) <$> taAuthenticationRealm,
          ("lookup_realm" .=) <$> taLookupRealm,
          ("authentication_type" .=) <$> taAuthenticationType
        ]
        <> [toPair kv | kv <- KM.toList taExtras]
    where
      toPair (k, v) = k .= v

-- | Response of @POST /_security/oauth2/token@. The @refresh_token@ is
-- absent for @client_credentials@; the
-- @kerberos_authentication_response_token@ is present only for
-- @_kerberos@ with mutual authentication. The @authentication@ detail
-- block is the only place the realm metadata appears.
data GetTokenResponse = GetTokenResponse
  { gtrAccessToken :: SsoToken,
    -- | @type@ — always @Bearer@.
    gtrType :: Maybe Text,
    gtrExpiresIn :: Int,
    gtrRefreshToken :: Maybe SsoRefreshToken,
    gtrKerberosAuthenticationResponseToken :: Maybe SecretText,
    gtrAuthentication :: Maybe TokenAuthentication
  }
  deriving stock (Eq, Show)

instance FromJSON GetTokenResponse where
  parseJSON = withObject "GetTokenResponse" $ \o -> do
    accessToken <- o .: "access_token"
    typ <- o .:? "type"
    expiresIn <- o .: "expires_in"
    refreshToken <- o .:? "refresh_token"
    kerberosResponseToken <- o .:? "kerberos_authentication_response_token"
    authentication <- o .:? "authentication"
    pure
      GetTokenResponse
        { gtrAccessToken = accessToken,
          gtrType = typ,
          gtrExpiresIn = expiresIn,
          gtrRefreshToken = refreshToken,
          gtrKerberosAuthenticationResponseToken = kerberosResponseToken,
          gtrAuthentication = authentication
        }

instance ToJSON GetTokenResponse where
  toJSON GetTokenResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("access_token" .= gtrAccessToken),
          ("type" .=) <$> gtrType,
          Just ("expires_in" .= gtrExpiresIn),
          ("refresh_token" .=) <$> gtrRefreshToken,
          ("kerberos_authentication_response_token" .=)
            <$> gtrKerberosAuthenticationResponseToken,
          ("authentication" .=) <$> gtrAuthentication
        ]

------------------------------------------------------------------------------
-- OAuth2 token — invalidate (DELETE /_security/oauth2/token)
------------------------------------------------------------------------------

-- | Request body for @DELETE /_security/oauth2/token@. Either
-- 'ittToken' \/ 'ittRefreshToken' (single-token invalidation) OR
-- 'ittRealmName' \/ 'ittUsername' (bulk per-realm\/user) — ES rejects
-- mixing the two groups. The credential-bearing 'ittToken' is wrapped
-- in 'SecretText' so 'show' never leaks it.
data InvalidateTokenRequest = InvalidateTokenRequest
  { ittToken :: Maybe SecretText,
    ittRefreshToken :: Maybe SsoRefreshToken,
    ittRealmName :: Maybe Text,
    ittUsername :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Empty filter — the caller must set at least one selector (ES
-- rejects an empty body).
defaultInvalidateTokenRequest :: InvalidateTokenRequest
defaultInvalidateTokenRequest =
  InvalidateTokenRequest
    { ittToken = Nothing,
      ittRefreshToken = Nothing,
      ittRealmName = Nothing,
      ittUsername = Nothing
    }

instance ToJSON InvalidateTokenRequest where
  toJSON InvalidateTokenRequest {..} =
    omitNulls $
      catMaybes
        [ ("token" .=) <$> ittToken,
          ("refresh_token" .=) <$> ittRefreshToken,
          ("realm_name" .=) <$> ittRealmName,
          ("username" .=) <$> ittUsername
        ]

instance FromJSON InvalidateTokenRequest where
  parseJSON = withObject "InvalidateTokenRequest" $ \o -> do
    token <- o .:? "token"
    refreshToken <- o .:? "refresh_token"
    realmName <- o .:? "realm_name"
    username <- o .:? "username"
    pure
      InvalidateTokenRequest
        { ittToken = token,
          ittRefreshToken = refreshToken,
          ittRealmName = realmName,
          ittUsername = username
        }

-- | One error detail from an invalidate call that partially failed.
-- @caused_by@ nests recursively (the same shape), mirroring the ES
-- exception chain.
data InvalidateTokenError = InvalidateTokenError
  { iteType :: Maybe Text,
    iteReason :: Maybe Text,
    iteCausedBy :: Maybe InvalidateTokenError
  }
  deriving stock (Eq, Show)

instance FromJSON InvalidateTokenError where
  parseJSON = withObject "InvalidateTokenError" $ \o -> do
    typ <- o .:? "type"
    reason <- o .:? "reason"
    causedBy <- o .:? "caused_by"
    pure
      InvalidateTokenError
        { iteType = typ,
          iteReason = reason,
          iteCausedBy = causedBy
        }

instance ToJSON InvalidateTokenError where
  toJSON InvalidateTokenError {..} =
    omitNulls $
      catMaybes
        [ ("type" .=) <$> iteType,
          ("reason" .=) <$> iteReason,
          ("caused_by" .=) <$> iteCausedBy
        ]

-- | Response of @DELETE /_security/oauth2/token@.
data InvalidateTokenResponse = InvalidateTokenResponse
  { itrInvalidatedTokens :: Int,
    itrPreviouslyInvalidatedTokens :: Int,
    itrErrorCount :: Maybe Int,
    itrErrorDetails :: [InvalidateTokenError]
  }
  deriving stock (Eq, Show)

instance FromJSON InvalidateTokenResponse where
  parseJSON = withObject "InvalidateTokenResponse" $ \o -> do
    invalidated <- fromMaybe 0 <$> o .:? "invalidated_tokens"
    previouslyInvalidated <- fromMaybe 0 <$> o .:? "previously_invalidated_tokens"
    errorCount <- o .:? "error_count"
    errorDetails <- fromMaybe [] <$> o .:? "error_details"
    pure
      InvalidateTokenResponse
        { itrInvalidatedTokens = invalidated,
          itrPreviouslyInvalidatedTokens = previouslyInvalidated,
          itrErrorCount = errorCount,
          itrErrorDetails = errorDetails
        }

instance ToJSON InvalidateTokenResponse where
  toJSON InvalidateTokenResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("invalidated_tokens" .= itrInvalidatedTokens),
          Just ("previously_invalidated_tokens" .= itrPreviouslyInvalidatedTokens),
          ("error_count" .=) <$> itrErrorCount,
          if null itrErrorDetails
            then Nothing
            else Just ("error_details" .= itrErrorDetails)
        ]

------------------------------------------------------------------------------
-- Shared authenticate / logout responses
------------------------------------------------------------------------------

-- | The access\/refresh token pair returned by the SAML and OIDC
-- @authenticate@ endpoints. SAML additionally populates @username@ and
-- @realm@; OIDC populates @type@ (@Bearer@). Every field except
-- @access_token@ and @expires_in@ is optional because each flow emits a
-- different subset.
data SsoTokenResponse = SsoTokenResponse
  { strAccessToken :: SsoToken,
    strExpiresIn :: Int,
    strRefreshToken :: Maybe SsoRefreshToken,
    strUsername :: Maybe Text,
    strRealm :: Maybe Text,
    -- | @type@ — always @Bearer@ when present (OIDC).
    strType :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SsoTokenResponse where
  parseJSON = withObject "SsoTokenResponse" $ \o -> do
    accessToken <- o .: "access_token"
    expiresIn <- o .: "expires_in"
    refreshToken <- o .:? "refresh_token"
    username <- o .:? "username"
    realm <- o .:? "realm"
    typ <- o .:? "type"
    pure
      SsoTokenResponse
        { strAccessToken = accessToken,
          strExpiresIn = expiresIn,
          strRefreshToken = refreshToken,
          strUsername = username,
          strRealm = realm,
          strType = typ
        }

instance ToJSON SsoTokenResponse where
  toJSON SsoTokenResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("access_token" .= strAccessToken),
          Just ("expires_in" .= strExpiresIn),
          ("refresh_token" .=) <$> strRefreshToken,
          ("username" .=) <$> strUsername,
          ("realm" .=) <$> strRealm,
          ("type" .=) <$> strType
        ]

-- | The optional redirect URL returned by the SAML and OIDC @logout@
-- endpoints — when the realm is configured for single logout, ES hands
-- back an IdP URL to redirect the browser to.
newtype SsoRedirectResponse = SsoRedirectResponse
  { srdRedirect :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SsoRedirectResponse where
  parseJSON = withObject "SsoRedirectResponse" $ \o -> do
    redirect <- o .:? "redirect"
    pure SsoRedirectResponse {srdRedirect = redirect}

instance ToJSON SsoRedirectResponse where
  toJSON SsoRedirectResponse {..} =
    omitNulls $
      catMaybes
        [ ("redirect" .=) <$> srdRedirect
        ]

------------------------------------------------------------------------------
-- SAML (/_security/saml/*)
------------------------------------------------------------------------------

-- | Request body for @POST /_security/saml/prepare@. Exactly one of
-- 'sprAcs' (an Assertion Consumer Service URL) or 'sprRealm' (a realm
-- name) is required.
data SamlPrepareRequest = SamlPrepareRequest
  { sprAcs :: Maybe Text,
    sprRealm :: Maybe Text,
    sprRelayState :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Empty — the caller must set 'sprAcs' or 'sprRealm'.
defaultSamlPrepareRequest :: SamlPrepareRequest
defaultSamlPrepareRequest =
  SamlPrepareRequest
    { sprAcs = Nothing,
      sprRealm = Nothing,
      sprRelayState = Nothing
    }

instance ToJSON SamlPrepareRequest where
  toJSON SamlPrepareRequest {..} =
    omitNulls $
      catMaybes
        [ ("acs" .=) <$> sprAcs,
          ("realm" .=) <$> sprRealm,
          ("relay_state" .=) <$> sprRelayState
        ]

instance FromJSON SamlPrepareRequest where
  parseJSON = withObject "SamlPrepareRequest" $ \o -> do
    acs <- o .:? "acs"
    realm <- o .:? "realm"
    relayState <- o .:? "relay_state"
    pure
      SamlPrepareRequest
        { sprAcs = acs,
          sprRealm = realm,
          sprRelayState = relayState
        }

-- | Response of @POST /_security/saml/prepare@. The @id@ must be
-- stored and echoed back as one of 'sarIds' at authenticate time.
data SamlPrepareResponse = SamlPrepareResponse
  { sppId :: Text,
    sppRealm :: Text,
    sppRedirect :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON SamlPrepareResponse where
  parseJSON = withObject "SamlPrepareResponse" $ \o -> do
    i <- o .: "id"
    realm <- o .: "realm"
    redirect <- o .: "redirect"
    pure
      SamlPrepareResponse
        { sppId = i,
          sppRealm = realm,
          sppRedirect = redirect
        }

instance ToJSON SamlPrepareResponse where
  toJSON SamlPrepareResponse {..} =
    object
      [ "id" .= sppId,
        "realm" .= sppRealm,
        "redirect" .= sppRedirect
      ]

-- | Request body for @POST /_security/saml/authenticate@. The
-- @content@ field is the base64-encoded SAML @<Response>@ from the
-- IdP — a bearer assertion that authenticates the caller — and is
-- wrapped in 'SecretText' so 'show' never leaks it.
data SamlAuthenticateRequest = SamlAuthenticateRequest
  { -- | @content@ — the base64-encoded SAML @<Response>@ from the IdP.
    sarContent :: SecretText,
    -- | @ids@ — every outstanding SAML request id for this user
    -- (including the one from 'sppId').
    sarIds :: [Text],
    sarRealm :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON SamlAuthenticateRequest where
  toJSON SamlAuthenticateRequest {..} =
    omitNulls $
      catMaybes
        [ Just ("content" .= sarContent),
          if null sarIds then Nothing else Just ("ids" .= sarIds),
          ("realm" .=) <$> sarRealm
        ]

instance FromJSON SamlAuthenticateRequest where
  parseJSON = withObject "SamlAuthenticateRequest" $ \o -> do
    content <- o .: "content"
    ids <- fromMaybe [] <$> o .:? "ids"
    realm <- o .:? "realm"
    pure
      SamlAuthenticateRequest
        { sarContent = content,
          sarIds = ids,
          sarRealm = realm
        }

-- | Request body for @POST /_security/saml/logout@.
data SamlLogoutRequest = SamlLogoutRequest
  { -- | @token@ — the access token to invalidate.
    slrToken :: SsoToken,
    slrRefreshToken :: Maybe SsoRefreshToken
  }
  deriving stock (Eq, Show)

instance ToJSON SamlLogoutRequest where
  toJSON SamlLogoutRequest {..} =
    omitNulls $
      catMaybes
        [ Just ("token" .= slrToken),
          ("refresh_token" .=) <$> slrRefreshToken
        ]

instance FromJSON SamlLogoutRequest where
  parseJSON = withObject "SamlLogoutRequest" $ \o -> do
    token <- o .: "token"
    refreshToken <- o .:? "refresh_token"
    pure
      SamlLogoutRequest
        { slrToken = token,
          slrRefreshToken = refreshToken
        }

------------------------------------------------------------------------------
-- OpenID Connect (/_security/oidc/*)
------------------------------------------------------------------------------

-- | Request body for @POST /_security/oidc/prepare@. Exactly one of
-- 'oprRealm' or 'oprIss' (a 3rd-party-SSO issuer) is required;
-- 'oprLoginHint' is valid only with 'oprIss'. 'oprState' and
-- 'oprNonce' are generated server-side when omitted (and returned in
-- the response to echo back at authenticate time).
data OidcPrepareRequest = OidcPrepareRequest
  { oprRealm :: Maybe Text,
    oprState :: Maybe Text,
    oprNonce :: Maybe Text,
    oprIss :: Maybe Text,
    oprLoginHint :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Empty — the caller must set 'oprRealm' or 'oprIss'.
defaultOidcPrepareRequest :: OidcPrepareRequest
defaultOidcPrepareRequest =
  OidcPrepareRequest
    { oprRealm = Nothing,
      oprState = Nothing,
      oprNonce = Nothing,
      oprIss = Nothing,
      oprLoginHint = Nothing
    }

instance ToJSON OidcPrepareRequest where
  toJSON OidcPrepareRequest {..} =
    omitNulls $
      catMaybes
        [ ("realm" .=) <$> oprRealm,
          ("state" .=) <$> oprState,
          ("nonce" .=) <$> oprNonce,
          ("iss" .=) <$> oprIss,
          ("login_hint" .=) <$> oprLoginHint
        ]

instance FromJSON OidcPrepareRequest where
  parseJSON = withObject "OidcPrepareRequest" $ \o -> do
    realm <- o .:? "realm"
    state <- o .:? "state"
    nonce <- o .:? "nonce"
    iss <- o .:? "iss"
    loginHint <- o .:? "login_hint"
    pure
      OidcPrepareRequest
        { oprRealm = realm,
          oprState = state,
          oprNonce = nonce,
          oprIss = iss,
          oprLoginHint = loginHint
        }

-- | Response of @POST /_security/oidc/prepare@. The @state@ and
-- @nonce@ must be echoed back at authenticate time (whether caller- or
-- server-supplied).
data OidcPrepareResponse = OidcPrepareResponse
  { oppRedirect :: Text,
    oppState :: Text,
    oppNonce :: Text,
    oppRealm :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON OidcPrepareResponse where
  parseJSON = withObject "OidcPrepareResponse" $ \o -> do
    redirect <- o .: "redirect"
    state <- o .: "state"
    nonce <- o .: "nonce"
    realm <- o .:? "realm"
    pure
      OidcPrepareResponse
        { oppRedirect = redirect,
          oppState = state,
          oppNonce = nonce,
          oppRealm = realm
        }

instance ToJSON OidcPrepareResponse where
  toJSON OidcPrepareResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("redirect" .= oppRedirect),
          Just ("state" .= oppState),
          Just ("nonce" .= oppNonce),
          ("realm" .=) <$> oppRealm
        ]

-- | Request body for @POST /_security/oidc/authenticate@.
data OidcAuthenticateRequest = OidcAuthenticateRequest
  { oarRedirectUri :: Text,
    oarState :: Text,
    oarNonce :: Text,
    oarRealm :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON OidcAuthenticateRequest where
  toJSON OidcAuthenticateRequest {..} =
    omitNulls $
      catMaybes
        [ Just ("redirect_uri" .= oarRedirectUri),
          Just ("state" .= oarState),
          Just ("nonce" .= oarNonce),
          ("realm" .=) <$> oarRealm
        ]

instance FromJSON OidcAuthenticateRequest where
  parseJSON = withObject "OidcAuthenticateRequest" $ \o -> do
    redirectUri <- o .: "redirect_uri"
    state <- o .: "state"
    nonce <- o .: "nonce"
    realm <- o .:? "realm"
    pure
      OidcAuthenticateRequest
        { oarRedirectUri = redirectUri,
          oarState = state,
          oarNonce = nonce,
          oarRealm = realm
        }

-- | Request body for @POST /_security/oidc/logout@. The access-token
-- field is sent as @token@ on the wire (the documented example
-- spelling; the ES 7.17 reference table names it @access_token@ but the
-- server accepts @token@).
data OidcLogoutRequest = OidcLogoutRequest
  { olrToken :: SsoToken,
    olrRefreshToken :: Maybe SsoRefreshToken
  }
  deriving stock (Eq, Show)

instance ToJSON OidcLogoutRequest where
  toJSON OidcLogoutRequest {..} =
    omitNulls $
      catMaybes
        [ Just ("token" .= olrToken),
          ("refresh_token" .=) <$> olrRefreshToken
        ]

instance FromJSON OidcLogoutRequest where
  parseJSON = withObject "OidcLogoutRequest" $ \o -> do
    token <-
      o .:? "token" >>= \case
        Just t -> pure t
        Nothing -> o .: "access_token"
    refreshToken <- o .:? "refresh_token"
    pure
      OidcLogoutRequest
        { olrToken = token,
          olrRefreshToken = refreshToken
        }

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

tokenAuthenticationExtrasLens :: Lens' TokenAuthentication (KeyMap Value)
tokenAuthenticationExtrasLens =
  lens taExtras (\x y -> x {taExtras = y})
