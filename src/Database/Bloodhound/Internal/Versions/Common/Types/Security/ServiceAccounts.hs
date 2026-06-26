{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Security.ServiceAccounts
-- Description : Types for the ES X-Pack Security service account API (/_security/service/*)
--
-- Request and response shapes for the service-account endpoints under
-- @\/_security\/service*@. Service accounts are reserved principals
-- (@\<namespace\>@\/@\<service\>@, e.g. @elastic\/fleet-server@) that
-- authenticate with service tokens rather than passwords.
--
-- * @GET /_security/service@ — 'ServiceAccountsListResponse' (an ES
--   object keyed by the full @\<namespace\>@\/@\<service\>@ principal,
--   decoded to a list of pairs so list-all and get-one share one type).
-- * @GET /_security/service/{namespace}[/{service}]@ — same shape.
-- * @POST /_security/service/{namespace}/{service}/credential/token[/{token_name}]@
--   — 'CreateServiceTokenResponse' (the secret token @value@ is returned
--   exactly once).
-- * @GET /_security/service/{namespace}/{service}/credential@ —
--   'GetServiceCredentialsResponse' (index-backed @tokens@ plus the
--   file-backed @nodes_credentials@).
-- * @DELETE /_security/service/{namespace}/{service}/credential/token/{token_name}@
--   — 'ServiceTokenDeletedResponse' (@{"found":true}@; 404 + @found=false@
--   when absent).
--
-- The read-only @role_descriptor@ is structurally a 'Role', so it is
-- reused rather than duplicated. Service tokens never expire.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/security-api-service-account.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Security.ServiceAccounts
  ( -- * Identity
    ServiceAccountNamespace (..),
    ServiceAccountService (..),
    ServiceTokenName (..),

    -- * Service account body
    ServiceAccount (..),
    defaultServiceAccount,
    serviceAccountRoleDescriptorLens,
    serviceAccountExtrasLens,

    -- * List response
    ServiceAccountsListResponse (..),
    serviceAccountsListResponseEntriesLens,

    -- * Create-token response
    ServiceTokenSecret (..),
    serviceTokenSecretNameLens,
    serviceTokenSecretValueLens,
    serviceTokenSecretExtrasLens,
    CreateServiceTokenResponse (..),
    createServiceTokenResponseCreatedLens,
    createServiceTokenResponseTokenLens,
    createServiceTokenResponseExtrasLens,

    -- * Get-credentials response
    GetServiceCredentialsResponse (..),
    getServiceCredentialsResponseServiceAccountLens,
    getServiceCredentialsResponseCountLens,
    getServiceCredentialsResponseTokensLens,
    getServiceCredentialsResponseNodesCredentialsLens,
    getServiceCredentialsResponseExtrasLens,

    -- * Delete-token response
    ServiceTokenDeletedResponse (..),
    serviceTokenDeletedResponseFoundLens,
    serviceTokenDeletedResponseExtrasLens,
  )
where

import Data.Aeson
import Data.Aeson.Key (Key, fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens, omitNulls)
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Roles (Role)

------------------------------------------------------------------------------
-- Identity
------------------------------------------------------------------------------

-- | The namespace half of a service account principal (e.g. @elastic@).
newtype ServiceAccountNamespace = ServiceAccountNamespace
  { unServiceAccountNamespace :: Text
  }
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | The service half of a service account principal (e.g. @fleet-server@).
newtype ServiceAccountService = ServiceAccountService
  { unServiceAccountService :: Text
  }
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | A service account token identifier.
newtype ServiceTokenName = ServiceTokenName
  { unServiceTokenName :: Text
  }
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

------------------------------------------------------------------------------
-- Service account body
------------------------------------------------------------------------------

-- | A service account as returned by @GET /_security/service*@. The
-- @role_descriptor@ is the reserved role the account acts under; it is
-- structurally a 'Role'. Unknown sibling fields round-trip in 'saExtras'.
data ServiceAccount = ServiceAccount
  { saRoleDescriptor :: Maybe Role,
    saExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | An empty service account — a starting point callers overwrite via the
-- record lenses.
defaultServiceAccount :: ServiceAccount
defaultServiceAccount =
  ServiceAccount
    { saRoleDescriptor = Nothing,
      saExtras = KM.empty
    }

serviceAccountKnownKeys :: [Text]
serviceAccountKnownKeys = ["role_descriptor"]

instance FromJSON ServiceAccount where
  parseJSON = withObject "ServiceAccount" $ \o -> do
    roleDescriptor <- o .:? "role_descriptor"
    let extras =
          KM.fromList $
            filter
              ((`notElem` serviceAccountKnownKeys) . toText . fst)
              (KM.toList o)
    pure
      ServiceAccount
        { saRoleDescriptor = roleDescriptor,
          saExtras = extras
        }

instance ToJSON ServiceAccount where
  toJSON ServiceAccount {..} =
    omitNulls $
      catMaybes
        [ ("role_descriptor" .=) <$> saRoleDescriptor
        ]
        <> [k .= v | (k, v) <- KM.toList saExtras]

------------------------------------------------------------------------------
-- List response
------------------------------------------------------------------------------

-- | Response of @GET /_security/service*@: an ES object keyed by the full
-- @\<namespace\>\/\<service\>@ principal. The decoder folds the object
-- into a list of @('Text', 'ServiceAccount')@ pairs so list-all and
-- get-one share one response type. The encoder reproduces the
-- object-keyed shape.
newtype ServiceAccountsListResponse = ServiceAccountsListResponse
  { serviceAccountsListEntries :: [(Text, ServiceAccount)]
  }
  deriving stock (Eq, Show)

instance FromJSON ServiceAccountsListResponse where
  parseJSON = withObject "ServiceAccountsListResponse" $ \o -> do
    let pairs = KM.toList o
    entries <- traverse parseEntry pairs
    pure (ServiceAccountsListResponse entries)
    where
      parseEntry (k, v) = do
        account <- parseJSON v
        pure (toText k, account)

instance ToJSON ServiceAccountsListResponse where
  toJSON (ServiceAccountsListResponse entries) =
    Object (KM.fromList [(fromText n, toJSON a) | (n, a) <- entries])

------------------------------------------------------------------------------
-- Create-token response
------------------------------------------------------------------------------

-- | The @token@ sub-object of 'CreateServiceTokenResponse': the token
-- @name@ and its secret bearer @value@. The @value@ is the credential to
-- send in an @Authorization: Bearer@ header; it is returned exactly once
-- on creation.
data ServiceTokenSecret = ServiceTokenSecret
  { stsName :: Maybe Text,
    stsValue :: Maybe Text,
    stsExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

serviceTokenSecretKnownKeys :: [Text]
serviceTokenSecretKnownKeys = ["name", "value"]

instance FromJSON ServiceTokenSecret where
  parseJSON = withObject "ServiceTokenSecret" $ \o -> do
    name <- o .:? "name"
    value <- o .:? "value"
    let extras =
          KM.fromList $
            filter
              ((`notElem` serviceTokenSecretKnownKeys) . toText . fst)
              (KM.toList o)
    pure
      ServiceTokenSecret
        { stsName = name,
          stsValue = value,
          stsExtras = extras
        }

instance ToJSON ServiceTokenSecret where
  toJSON ServiceTokenSecret {..} =
    omitNulls $
      catMaybes
        [ ("name" .=) <$> stsName,
          ("value" .=) <$> stsValue
        ]
        <> [k .= v | (k, v) <- KM.toList stsExtras]

-- | Response of @POST ...\/credential\/token@: whether the token was
-- created and its secret 'ServiceTokenSecret'.
data CreateServiceTokenResponse = CreateServiceTokenResponse
  { cstrCreated :: Maybe Bool,
    cstrToken :: Maybe ServiceTokenSecret,
    cstrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

createServiceTokenResponseKnownKeys :: [Text]
createServiceTokenResponseKnownKeys = ["created", "token"]

instance FromJSON CreateServiceTokenResponse where
  parseJSON = withObject "CreateServiceTokenResponse" $ \o -> do
    created <- o .:? "created"
    token <- o .:? "token"
    let extras =
          KM.fromList $
            filter
              ((`notElem` createServiceTokenResponseKnownKeys) . toText . fst)
              (KM.toList o)
    pure
      CreateServiceTokenResponse
        { cstrCreated = created,
          cstrToken = token,
          cstrExtras = extras
        }

instance ToJSON CreateServiceTokenResponse where
  toJSON CreateServiceTokenResponse {..} =
    omitNulls $
      catMaybes
        [ ("created" .=) <$> cstrCreated,
          ("token" .=) <$> cstrToken
        ]
        <> [k .= v | (k, v) <- KM.toList cstrExtras]

------------------------------------------------------------------------------
-- Get-credentials response
------------------------------------------------------------------------------

-- | Response of @GET ...\/credential@: the index-backed @tokens@ (a map
-- of token name to an empty object — secret values are not returned) and
-- the file-backed @nodes_credentials@ collected from across the cluster.
-- The latter is a deeply-nested, node-status-shaped object, carried as an
-- opaque 'Value'.
data GetServiceCredentialsResponse = GetServiceCredentialsResponse
  { gscrServiceAccount :: Maybe Text,
    gscrCount :: Maybe Int,
    gscrTokens :: Maybe (KeyMap Value),
    gscrNodesCredentials :: Maybe Value,
    gscrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

getServiceCredentialsResponseKnownKeys :: [Text]
getServiceCredentialsResponseKnownKeys =
  ["service_account", "count", "tokens", "nodes_credentials"]

instance FromJSON GetServiceCredentialsResponse where
  parseJSON = withObject "GetServiceCredentialsResponse" $ \o -> do
    serviceAccount <- o .:? "service_account"
    count <- o .:? "count"
    tokens <- o .:? "tokens"
    nodesCredentials <- o .:? "nodes_credentials"
    let extras =
          KM.fromList $
            filter
              ((`notElem` getServiceCredentialsResponseKnownKeys) . toText . fst)
              (KM.toList o)
    pure
      GetServiceCredentialsResponse
        { gscrServiceAccount = serviceAccount,
          gscrCount = count,
          gscrTokens = tokens,
          gscrNodesCredentials = nodesCredentials,
          gscrExtras = extras
        }

instance ToJSON GetServiceCredentialsResponse where
  toJSON GetServiceCredentialsResponse {..} =
    omitNulls $
      catMaybes
        [ ("service_account" .=) <$> gscrServiceAccount,
          ("count" .=) <$> gscrCount,
          ("tokens" .=) <$> gscrTokens,
          ("nodes_credentials" .=) <$> gscrNodesCredentials
        ]
        <> [k .= v | (k, v) <- KM.toList gscrExtras]

------------------------------------------------------------------------------
-- Delete-token response
------------------------------------------------------------------------------

-- | Response of @DELETE ...\/credential\/token\/{token_name}@: whether
-- the token was found and deleted. A missing token yields 404 with
-- @found=false@ (surfaced via 'StatusDependant').
data ServiceTokenDeletedResponse = ServiceTokenDeletedResponse
  { stdFound :: Maybe Bool,
    stdExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

serviceTokenDeletedResponseKnownKeys :: [Text]
serviceTokenDeletedResponseKnownKeys = ["found"]

instance FromJSON ServiceTokenDeletedResponse where
  parseJSON = withObject "ServiceTokenDeletedResponse" $ \o -> do
    found <- o .:? "found"
    let extras =
          KM.fromList $
            filter
              ((`notElem` serviceTokenDeletedResponseKnownKeys) . toText . fst)
              (KM.toList o)
    pure
      ServiceTokenDeletedResponse
        { stdFound = found,
          stdExtras = extras
        }

instance ToJSON ServiceTokenDeletedResponse where
  toJSON ServiceTokenDeletedResponse {..} =
    omitNulls $
      catMaybes
        [ ("found" .=) <$> stdFound
        ]
        <> [k .= v | (k, v) <- KM.toList stdExtras]

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

serviceAccountRoleDescriptorLens :: Lens' ServiceAccount (Maybe Role)
serviceAccountRoleDescriptorLens =
  lens saRoleDescriptor (\x y -> x {saRoleDescriptor = y})

serviceAccountExtrasLens :: Lens' ServiceAccount (KeyMap Value)
serviceAccountExtrasLens =
  lens saExtras (\x y -> x {saExtras = y})

serviceAccountsListResponseEntriesLens ::
  Lens' ServiceAccountsListResponse [(Text, ServiceAccount)]
serviceAccountsListResponseEntriesLens =
  lens
    serviceAccountsListEntries
    (\_ y -> ServiceAccountsListResponse y)

serviceTokenSecretNameLens :: Lens' ServiceTokenSecret (Maybe Text)
serviceTokenSecretNameLens =
  lens stsName (\x y -> x {stsName = y})

serviceTokenSecretValueLens :: Lens' ServiceTokenSecret (Maybe Text)
serviceTokenSecretValueLens =
  lens stsValue (\x y -> x {stsValue = y})

serviceTokenSecretExtrasLens :: Lens' ServiceTokenSecret (KeyMap Value)
serviceTokenSecretExtrasLens =
  lens stsExtras (\x y -> x {stsExtras = y})

createServiceTokenResponseCreatedLens ::
  Lens' CreateServiceTokenResponse (Maybe Bool)
createServiceTokenResponseCreatedLens =
  lens cstrCreated (\x y -> x {cstrCreated = y})

createServiceTokenResponseTokenLens ::
  Lens' CreateServiceTokenResponse (Maybe ServiceTokenSecret)
createServiceTokenResponseTokenLens =
  lens cstrToken (\x y -> x {cstrToken = y})

createServiceTokenResponseExtrasLens ::
  Lens' CreateServiceTokenResponse (KeyMap Value)
createServiceTokenResponseExtrasLens =
  lens cstrExtras (\x y -> x {cstrExtras = y})

getServiceCredentialsResponseServiceAccountLens ::
  Lens' GetServiceCredentialsResponse (Maybe Text)
getServiceCredentialsResponseServiceAccountLens =
  lens gscrServiceAccount (\x y -> x {gscrServiceAccount = y})

getServiceCredentialsResponseCountLens ::
  Lens' GetServiceCredentialsResponse (Maybe Int)
getServiceCredentialsResponseCountLens =
  lens gscrCount (\x y -> x {gscrCount = y})

getServiceCredentialsResponseTokensLens ::
  Lens' GetServiceCredentialsResponse (Maybe (KeyMap Value))
getServiceCredentialsResponseTokensLens =
  lens gscrTokens (\x y -> x {gscrTokens = y})

getServiceCredentialsResponseNodesCredentialsLens ::
  Lens' GetServiceCredentialsResponse (Maybe Value)
getServiceCredentialsResponseNodesCredentialsLens =
  lens gscrNodesCredentials (\x y -> x {gscrNodesCredentials = y})

getServiceCredentialsResponseExtrasLens ::
  Lens' GetServiceCredentialsResponse (KeyMap Value)
getServiceCredentialsResponseExtrasLens =
  lens gscrExtras (\x y -> x {gscrExtras = y})

serviceTokenDeletedResponseFoundLens ::
  Lens' ServiceTokenDeletedResponse (Maybe Bool)
serviceTokenDeletedResponseFoundLens =
  lens stdFound (\x y -> x {stdFound = y})

serviceTokenDeletedResponseExtrasLens ::
  Lens' ServiceTokenDeletedResponse (KeyMap Value)
serviceTokenDeletedResponseExtrasLens =
  lens stdExtras (\x y -> x {stdExtras = y})
