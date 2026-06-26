{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Security.ApiKeys
-- Description : Types for the ES X-Pack Security API key API (/_security/api_key)
--
-- Request and response shapes for the API-key endpoints under
-- @\/_security\/api_key*@ (ES 7.x surface — the ES 8.8+
-- @\/_security\/api_key\/_query_api_key@ and @...\/_authenticate@
-- endpoints are intentionally out of scope and tracked separately):
--
-- * @POST /_security/api_key@ — 'CreateApiKeyRequest' body,
--   'ApiKeyCreatedResponse' on success (the plaintext @api_key@ and the
--   base64 @encoded@ token are returned exactly once).
-- * @POST /_security/api_key/grant@ — 'GrantApiKeyRequest' body,
--   'ApiKeyCreatedResponse'. Used to mint an API key on behalf of
--   another principal.
-- * @GET /_security/api_key@ — 'RetrieveApiKeyRequest' body,
--   'ApiKeyRetrievalResponse' (the plaintext key is /not/ included on
--   retrieval).
-- * @DELETE /_security/api_key@ — 'InvalidateApiKeyRequest' body,
--   'InvalidateApiKeyResponse'.
-- * @PUT /_security/api_key/{id}@ — 'UpdateApiKeyRequest' body,
--   'Acknowledged' on success.
--
-- The @role_descriptors@ field embeds the same document shape as a
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Security.Roles.Role'
-- body, keyed by role name; it is therefore decoded to a list of
-- @('RoleName', 'Role')@ pairs.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/security-api-api-keys.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Security.ApiKeys
  ( -- * Identity
    ApiKeyId (..),
    ApiKeyName (..),
    RoleDescriptors,

    -- * Create
    CreateApiKeyRequest (..),
    defaultCreateApiKeyRequest,
    createApiKeyRequestRoleDescriptorsLens,
    ApiKeyCreatedResponse (..),

    -- * Grant
    GrantApiKeyRequest (..),
    GrantType (..),
    grantTypeText,
    ApiKeySpec (..),
    defaultApiKeySpec,

    -- * Retrieve
    RetrieveApiKeyRequest (..),
    defaultRetrieveApiKeyRequest,
    ApiKeyInfo (..),
    apiKeyInfoExtrasLens,
    ApiKeyRetrievalResponse (..),

    -- * Invalidate
    InvalidateApiKeyRequest (..),
    defaultInvalidateApiKeyRequest,
    InvalidateApiKeyResponse (..),
    InvalidateApiKeyError (..),

    -- * Update
    UpdateApiKeyRequest (..),

    -- * Query (ES 8.x: @POST /_security/_query/api_key@)
    QueryApiKeyRequest (..),
    defaultQueryApiKeyRequest,
    QueryApiKeyResponse (..),
  )
where

import Data.Aeson
import Data.Aeson.Key (fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', Pair, Parser, lens, omitNulls)
import Database.Bloodhound.Internal.Utils.Secret (SecretText (..))
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Roles
  ( Role (..),
    RoleName (..),
  )

------------------------------------------------------------------------------
-- Identity
------------------------------------------------------------------------------

-- | The immutable id half of an API key (the @id@ segment; the
-- @api_key@ half is the secret and is returned only on create).
newtype ApiKeyId = ApiKeyId {unApiKeyId :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | The human-readable name of an API key.
newtype ApiKeyName = ApiKeyName {unApiKeyName :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | An API-key @role_descriptors@ map: an object keyed by role name,
-- each value a 'Role' body. Decoded to a list of @('RoleName', 'Role')@
-- pairs so both encode and decode keep key ordering stable.
type RoleDescriptors = [(RoleName, Role)]

------------------------------------------------------------------------------
-- Create
------------------------------------------------------------------------------

-- | Request body for @POST /_security/api_key@.
data CreateApiKeyRequest = CreateApiKeyRequest
  { cakName :: ApiKeyName,
    -- | @role_descriptors@ — optional role grants embedded in the key.
    -- 'Nothing' omits the field (the key inherits the creating user's
    -- privileges); @Just []@ is normalised to 'Nothing' on encode.
    cakRoleDescriptors :: Maybe RoleDescriptors,
    -- | @expiration@ — ES accepts either a duration (@1d@, @7d@) or an
    -- epoch-millis number. Carried as 'Text' so callers can spell
    -- either; 'Nothing' omits the field (key never expires).
    cakExpiration :: Maybe Text,
    cakMetadata :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

-- | Minimal create request: just the name, no role descriptors, no
-- expiration, no metadata.
defaultCreateApiKeyRequest :: ApiKeyName -> CreateApiKeyRequest
defaultCreateApiKeyRequest name =
  CreateApiKeyRequest
    { cakName = name,
      cakRoleDescriptors = Nothing,
      cakExpiration = Nothing,
      cakMetadata = Nothing
    }

instance ToJSON CreateApiKeyRequest where
  toJSON CreateApiKeyRequest {..} =
    omitNulls $
      catMaybes
        [ Just ("name" .= cakName),
          encodeRoleDescriptors cakRoleDescriptors,
          ("expiration" .=) <$> cakExpiration,
          ("metadata" .=) <$> cakMetadata
        ]

instance FromJSON CreateApiKeyRequest where
  parseJSON = withObject "CreateApiKeyRequest" $ \o -> do
    name <- o .: "name"
    rds <- decodeRoleDescriptors =<< o .:? "role_descriptors"
    expiration <- o .:? "expiration"
    metadata <- o .:? "metadata"
    pure
      CreateApiKeyRequest
        { cakName = name,
          cakRoleDescriptors = rds,
          cakExpiration = expiration,
          cakMetadata = metadata
        }

-- | Response of @POST /_security/api_key@ and @.../_grant@. The
-- @api_key@ (plaintext secret) and @encoded@ (base64 @id:api_key@) are
-- present ONLY here — ES never returns them again on retrieval. Both
-- are wrapped in 'SecretText' so 'show' never leaks them to debug
-- output, test diffs, or exception rendering.
data ApiKeyCreatedResponse = ApiKeyCreatedResponse
  { akcId :: ApiKeyId,
    akcName :: ApiKeyName,
    -- | The plaintext secret. Present only on create/grant.
    akcApiKey :: Maybe SecretText,
    -- | The base64 @id:api_key@ convenience token. Present only on
    -- create/grant.
    akcEncoded :: Maybe SecretText,
    akcMetadata :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance FromJSON ApiKeyCreatedResponse where
  parseJSON = withObject "ApiKeyCreatedResponse" $ \o -> do
    akcId' <- o .: "id"
    akcName' <- o .: "name"
    apiKey <- o .:? "api_key"
    encoded <- o .:? "encoded"
    metadata <- o .:? "metadata"
    pure
      ApiKeyCreatedResponse
        { akcId = akcId',
          akcName = akcName',
          akcApiKey = apiKey,
          akcEncoded = encoded,
          akcMetadata = metadata
        }

instance ToJSON ApiKeyCreatedResponse where
  toJSON ApiKeyCreatedResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("id" .= akcId),
          Just ("name" .= akcName),
          ("api_key" .=) <$> akcApiKey,
          ("encoded" .=) <$> akcEncoded,
          ("metadata" .=) <$> akcMetadata
        ]

------------------------------------------------------------------------------
-- Grant
------------------------------------------------------------------------------

-- | The @grant_type@ discriminator for @POST /_security/api_key/grant@.
data GrantType
  = -- | @access_token@ — grant on behalf of the bearer of an existing
    -- access token (carried in 'ggrAccessToken').
    GrantTypeAccessToken
  | -- | @password@ — grant on behalf of a user authenticating with
    -- username + password ('ggrUsername' \/ 'ggrPassword').
    GrantTypePassword
  deriving stock (Eq, Show)

-- | The wire spelling of each 'GrantType'.
grantTypeText :: GrantType -> Text
grantTypeText GrantTypeAccessToken = "access_token"
grantTypeText GrantTypePassword = "password"

instance ToJSON GrantType where
  toJSON = toJSON . grantTypeText

instance FromJSON GrantType where
  parseJSON = withText "GrantType" $ \case
    "access_token" -> pure GrantTypeAccessToken
    "password" -> pure GrantTypePassword
    other -> fail ("unknown grant_type: " <> show other)

-- | The @api_key@ sub-object of a 'GrantApiKeyRequest' — a subset of
-- 'CreateApiKeyRequest' (name, optional role descriptors / expiration /
-- metadata) carried without its own @name@-required constraint.
data ApiKeySpec = ApiKeySpec
  { aksName :: ApiKeyName,
    aksRoleDescriptors :: Maybe RoleDescriptors,
    aksExpiration :: Maybe Text,
    aksMetadata :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

-- | Spec with only a name.
defaultApiKeySpec :: ApiKeyName -> ApiKeySpec
defaultApiKeySpec name =
  ApiKeySpec
    { aksName = name,
      aksRoleDescriptors = Nothing,
      aksExpiration = Nothing,
      aksMetadata = Nothing
    }

instance ToJSON ApiKeySpec where
  toJSON ApiKeySpec {..} =
    omitNulls $
      catMaybes
        [ Just ("name" .= aksName),
          encodeRoleDescriptors aksRoleDescriptors,
          ("expiration" .=) <$> aksExpiration,
          ("metadata" .=) <$> aksMetadata
        ]

instance FromJSON ApiKeySpec where
  parseJSON = withObject "ApiKeySpec" $ \o -> do
    name <- o .: "name"
    rds <- decodeRoleDescriptors =<< o .:? "role_descriptors"
    expiration <- o .:? "expiration"
    metadata <- o .:? "metadata"
    pure
      ApiKeySpec
        { aksName = name,
          aksRoleDescriptors = rds,
          aksExpiration = expiration,
          aksMetadata = metadata
        }

-- | Request body for @POST /_security/api_key/grant@. The fields
-- populated depend on 'gbrGrantType': @access_token@ needs
-- 'ggrAccessToken', @password@ needs 'ggrUsername' \/ 'ggrPassword'.
-- The credential-bearing fields ('ggrAccessToken', 'ggrPassword') are
-- wrapped in 'SecretText' so 'show' never leaks them.
data GrantApiKeyRequest = GrantApiKeyRequest
  { ggrGrantType :: GrantType,
    -- | For 'GrantTypeAccessToken': the bearer token to act as.
    ggrAccessToken :: Maybe SecretText,
    -- | For 'GrantTypePassword': the username to act as.
    ggrUsername :: Maybe Text,
    -- | For 'GrantTypePassword': that user's password.
    ggrPassword :: Maybe SecretText,
    ggrApiKey :: ApiKeySpec,
    -- | Optional @run_as@ — a user to impersonate.
    ggrRunAs :: Maybe [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON GrantApiKeyRequest where
  toJSON GrantApiKeyRequest {..} =
    omitNulls $
      catMaybes
        [ Just ("grant_type" .= ggrGrantType),
          ("access_token" .=) <$> ggrAccessToken,
          ("username" .=) <$> ggrUsername,
          ("password" .=) <$> ggrPassword,
          Just ("api_key" .= ggrApiKey),
          ("run_as" .=) <$> ggrRunAs
        ]

instance FromJSON GrantApiKeyRequest where
  parseJSON = withObject "GrantApiKeyRequest" $ \o -> do
    grantType <- o .: "grant_type"
    accessToken <- o .:? "access_token"
    username <- o .:? "username"
    password <- o .:? "password"
    apiKey <- o .: "api_key"
    runAs <- o .:? "run_as"
    pure
      GrantApiKeyRequest
        { ggrGrantType = grantType,
          ggrAccessToken = accessToken,
          ggrUsername = username,
          ggrPassword = password,
          ggrApiKey = apiKey,
          ggrRunAs = runAs
        }

------------------------------------------------------------------------------
-- Retrieve
------------------------------------------------------------------------------

-- | Request body for @GET /_security/api_key@. Every field optional;
-- 'defaultRetrieveApiKeyRequest' returns all keys the caller may see.
data RetrieveApiKeyRequest = RetrieveApiKeyRequest
  { rakId :: Maybe ApiKeyId,
    rakName :: Maybe ApiKeyName,
    -- | @owner@ — restrict to keys owned by the caller. Defaults to
    -- @true@ server-side when @username@ is absent.
    rakOwner :: Maybe Bool,
    rakRealmName :: Maybe Text,
    rakUsername :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Empty filter — ES returns every key the caller can see.
defaultRetrieveApiKeyRequest :: RetrieveApiKeyRequest
defaultRetrieveApiKeyRequest =
  RetrieveApiKeyRequest
    { rakId = Nothing,
      rakName = Nothing,
      rakOwner = Nothing,
      rakRealmName = Nothing,
      rakUsername = Nothing
    }

instance ToJSON RetrieveApiKeyRequest where
  toJSON RetrieveApiKeyRequest {..} =
    omitNulls $
      catMaybes
        [ ("id" .=) <$> rakId,
          ("name" .=) <$> rakName,
          ("owner" .=) <$> rakOwner,
          ("realm_name" .=) <$> rakRealmName,
          ("username" .=) <$> rakUsername
        ]

instance FromJSON RetrieveApiKeyRequest where
  parseJSON = withObject "RetrieveApiKeyRequest" $ \o -> do
    i <- o .:? "id"
    name <- o .:? "name"
    owner <- o .:? "owner"
    realm <- o .:? "realm_name"
    username <- o .:? "username"
    pure
      RetrieveApiKeyRequest
        { rakId = i,
          rakName = name,
          rakOwner = owner,
          rakRealmName = realm,
          rakUsername = username
        }

-- | A single API key as returned by @GET /_security/api_key@. Note the
-- absence of @api_key@ \/ @encoded@ — those are create-only. ES extends
-- this response across versions (e.g. @agent@, @creation_by@,
-- @role_template@), so unknown sibling fields survive a round-trip in
-- 'akiExtras'.
data ApiKeyInfo = ApiKeyInfo
  { akiId :: ApiKeyId,
    akiName :: ApiKeyName,
    -- | @creation@ — epoch millis.
    akiCreation :: Maybe Integer,
    -- | @expiration@ — epoch millis, or 'Nothing' for a non-expiring
    -- key.
    akiExpiration :: Maybe Integer,
    akiInvalidated :: Maybe Bool,
    akiUsername :: Maybe Text,
    akiRealm :: Maybe Text,
    akiRoleDescriptors :: Maybe RoleDescriptors,
    akiMetadata :: Maybe (KeyMap Value),
    -- | Catch-all for every other sibling field ES adds in future
    -- (@agent@, @creation_by@, @task@, @role_template@, ...) so decode
    -- is forward-compatible and @encode . decode@ round-trips.
    akiExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

apiKeyInfoKnownKeys :: [Text]
apiKeyInfoKnownKeys =
  [ "id",
    "name",
    "creation",
    "expiration",
    "invalidated",
    "username",
    "realm",
    "role_descriptors",
    "metadata"
  ]

instance FromJSON ApiKeyInfo where
  parseJSON = withObject "ApiKeyInfo" $ \o -> do
    i <- o .: "id"
    name <- o .: "name"
    creation <- o .:? "creation"
    expiration <- o .:? "expiration"
    invalidated <- o .:? "invalidated"
    username <- o .:? "username"
    realm <- o .:? "realm"
    rds <- decodeRoleDescriptors =<< o .:? "role_descriptors"
    metadata <- o .:? "metadata"
    let extras =
          KM.fromList $
            filter ((`notElem` apiKeyInfoKnownKeys) . toText . fst) $
              KM.toList o
    pure
      ApiKeyInfo
        { akiId = i,
          akiName = name,
          akiCreation = creation,
          akiExpiration = expiration,
          akiInvalidated = invalidated,
          akiUsername = username,
          akiRealm = realm,
          akiRoleDescriptors = rds,
          akiMetadata = metadata,
          akiExtras = extras
        }

instance ToJSON ApiKeyInfo where
  toJSON ApiKeyInfo {..} =
    omitNulls $
      catMaybes
        [ Just ("id" .= akiId),
          Just ("name" .= akiName),
          ("creation" .=) <$> akiCreation,
          ("expiration" .=) <$> akiExpiration,
          ("invalidated" .=) <$> akiInvalidated,
          ("username" .=) <$> akiUsername,
          ("realm" .=) <$> akiRealm,
          encodeRoleDescriptors akiRoleDescriptors,
          ("metadata" .=) <$> akiMetadata
        ]
        <> [toPair kv | kv <- KM.toList akiExtras]
    where
      toPair (k, v) = k .= v

-- | Response of @GET /_security/api_key@: a list of 'ApiKeyInfo' and a
-- total @count@.
data ApiKeyRetrievalResponse = ApiKeyRetrievalResponse
  { akrApiKeys :: [ApiKeyInfo],
    akrCount :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON ApiKeyRetrievalResponse where
  parseJSON = withObject "ApiKeyRetrievalResponse" $ \o -> do
    keys <- fromMaybe [] <$> o .:? "api_keys"
    count <- o .:? "count"
    pure ApiKeyRetrievalResponse {akrApiKeys = keys, akrCount = count}

instance ToJSON ApiKeyRetrievalResponse where
  toJSON ApiKeyRetrievalResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("api_keys" .= akrApiKeys),
          ("count" .=) <$> akrCount
        ]

------------------------------------------------------------------------------
-- Invalidate
------------------------------------------------------------------------------

-- | Request body for @DELETE /_security/api_key@ (invalidation).
data InvalidateApiKeyRequest = InvalidateApiKeyRequest
  { iakId :: Maybe ApiKeyId,
    iakName :: Maybe ApiKeyName,
    iakOwner :: Maybe Bool,
    iakRealmName :: Maybe Text,
    iakUsername :: Maybe Text,
    -- | @ignore_missing@ — suppress the error when no keys match.
    iakIgnoreMissing :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | Empty filter (the caller must still set at least one selector — ES
-- rejects an unqualified invalidate-all).
defaultInvalidateApiKeyRequest :: InvalidateApiKeyRequest
defaultInvalidateApiKeyRequest =
  InvalidateApiKeyRequest
    { iakId = Nothing,
      iakName = Nothing,
      iakOwner = Nothing,
      iakRealmName = Nothing,
      iakUsername = Nothing,
      iakIgnoreMissing = Nothing
    }

instance ToJSON InvalidateApiKeyRequest where
  toJSON InvalidateApiKeyRequest {..} =
    omitNulls $
      catMaybes
        [ ("id" .=) <$> iakId,
          ("name" .=) <$> iakName,
          ("owner" .=) <$> iakOwner,
          ("realm_name" .=) <$> iakRealmName,
          ("username" .=) <$> iakUsername,
          ("ignore_missing" .=) <$> iakIgnoreMissing
        ]

instance FromJSON InvalidateApiKeyRequest where
  parseJSON = withObject "InvalidateApiKeyRequest" $ \o -> do
    i <- o .:? "id"
    name <- o .:? "name"
    owner <- o .:? "owner"
    realm <- o .:? "realm_name"
    username <- o .:? "username"
    ignoreMissing <- o .:? "ignore_missing"
    pure
      InvalidateApiKeyRequest
        { iakId = i,
          iakName = name,
          iakOwner = owner,
          iakRealmName = realm,
          iakUsername = username,
          iakIgnoreMissing = ignoreMissing
        }

-- | One error detail from an invalidate call that partially failed.
data InvalidateApiKeyError = InvalidateApiKeyError
  { iaeId :: Maybe ApiKeyId,
    iaeName :: Maybe ApiKeyName,
    iaeType :: Maybe Text,
    iaeReason :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON InvalidateApiKeyError where
  parseJSON = withObject "InvalidateApiKeyError" $ \o -> do
    i <- o .:? "id"
    name <- o .:? "name"
    t <- o .:? "type"
    reason <- o .:? "reason"
    pure
      InvalidateApiKeyError
        { iaeId = i,
          iaeName = name,
          iaeType = t,
          iaeReason = reason
        }

instance ToJSON InvalidateApiKeyError where
  toJSON InvalidateApiKeyError {..} =
    omitNulls $
      catMaybes
        [ ("id" .=) <$> iaeId,
          ("name" .=) <$> iaeName,
          ("type" .=) <$> iaeType,
          ("reason" .=) <$> iaeReason
        ]

-- | Response of @DELETE /_security/api_key@.
data InvalidateApiKeyResponse = InvalidateApiKeyResponse
  { iarInvalidatedApiKeys :: [ApiKeyId],
    iarPreviouslyOwnedApiKeys :: [ApiKeyId],
    iarErrorCount :: Maybe Int,
    iarErrorDetails :: [InvalidateApiKeyError]
  }
  deriving stock (Eq, Show)

instance FromJSON InvalidateApiKeyResponse where
  parseJSON = withObject "InvalidateApiKeyResponse" $ \o -> do
    invalidated <- fromMaybe [] <$> o .:? "invalidated_api_keys"
    previouslyOwned <- fromMaybe [] <$> o .:? "previously_owned_api_keys"
    errorCount <- o .:? "error_count"
    errorDetails <- fromMaybe [] <$> o .:? "error_details"
    pure
      InvalidateApiKeyResponse
        { iarInvalidatedApiKeys = invalidated,
          iarPreviouslyOwnedApiKeys = previouslyOwned,
          iarErrorCount = errorCount,
          iarErrorDetails = errorDetails
        }

instance ToJSON InvalidateApiKeyResponse where
  toJSON InvalidateApiKeyResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("invalidated_api_keys" .= iarInvalidatedApiKeys),
          Just ("previously_owned_api_keys" .= iarPreviouslyOwnedApiKeys),
          ("error_count" .=) <$> iarErrorCount,
          if null iarErrorDetails then Nothing else Just ("error_details" .= iarErrorDetails)
        ]

------------------------------------------------------------------------------
-- Update
------------------------------------------------------------------------------

-- | Request body for @PUT /_security/api_key/{id}@. Both fields
-- optional; ES replaces the corresponding map wholesale when present.
data UpdateApiKeyRequest = UpdateApiKeyRequest
  { uakRoleDescriptors :: Maybe RoleDescriptors,
    uakMetadata :: Maybe (KeyMap Value)
  }
  deriving stock (Eq, Show)

instance ToJSON UpdateApiKeyRequest where
  toJSON UpdateApiKeyRequest {..} =
    omitNulls $
      catMaybes
        [ encodeRoleDescriptors uakRoleDescriptors,
          ("metadata" .=) <$> uakMetadata
        ]

instance FromJSON UpdateApiKeyRequest where
  parseJSON = withObject "UpdateApiKeyRequest" $ \o -> do
    rds <- decodeRoleDescriptors =<< o .:? "role_descriptors"
    metadata <- o .:? "metadata"
    pure UpdateApiKeyRequest {uakRoleDescriptors = rds, uakMetadata = metadata}

------------------------------------------------------------------------------
-- Query (ES 8.x: /_security/_query/api_key)
------------------------------------------------------------------------------

-- | Request body for @POST /_security/_query/api_key@ (ES 7.16+ \/ 8.x).
-- Unlike the simple 'RetrieveApiKeyRequest' (which takes a fixed set of
-- scalar filters), the query endpoint accepts a Query-DSL @query@, optional
-- @aggs@, and pagination \/ sort \/ search_after controls. The @query@,
-- @aggregations@, and @sort@ fields accept only a /subset/ of the full Query
-- DSL, so they are carried as opaque 'Value's — this keeps decode
-- forward-compatible and avoids emitting clauses ES rejects here. These
-- endpoints do not exist on the ES 7.x surface that 'RetrieveApiKeyRequest'
-- targets.
data QueryApiKeyRequest = QueryApiKeyRequest
  { qakQuery :: Maybe Value,
    -- | @aggs@ \/ @aggregations@ — encoded as @aggs@; decode accepts either
    -- spelling.
    qakAggregations :: Maybe Value,
    qakFrom :: Maybe Int,
    qakSize :: Maybe Int,
    qakSort :: Maybe Value,
    qakSearchAfter :: Maybe [Value]
  }
  deriving stock (Eq, Show)

-- | Empty query — equivalent to a @match_all@ with default @from@ \/ @size@
-- (the server returns the first 10 keys).
defaultQueryApiKeyRequest :: QueryApiKeyRequest
defaultQueryApiKeyRequest =
  QueryApiKeyRequest
    { qakQuery = Nothing,
      qakAggregations = Nothing,
      qakFrom = Nothing,
      qakSize = Nothing,
      qakSort = Nothing,
      qakSearchAfter = Nothing
    }

instance ToJSON QueryApiKeyRequest where
  toJSON QueryApiKeyRequest {..} =
    omitNulls $
      catMaybes
        [ ("query" .=) <$> qakQuery,
          ("aggs" .=) <$> qakAggregations,
          ("from" .=) <$> qakFrom,
          ("size" .=) <$> qakSize,
          ("sort" .=) <$> qakSort,
          ("search_after" .=) <$> qakSearchAfter
        ]

instance FromJSON QueryApiKeyRequest where
  parseJSON = withObject "QueryApiKeyRequest" $ \o -> do
    query <- o .:? "query"
    aggs <-
      case (KM.lookup "aggs" o, KM.lookup "aggregations" o) of
        (Just v, _) -> pure (Just v)
        (Nothing, Just v) -> pure (Just v)
        (Nothing, Nothing) -> pure Nothing
    from' <- o .:? "from"
    size <- o .:? "size"
    sort <- o .:? "sort"
    searchAfter <- o .:? "search_after"
    pure
      QueryApiKeyRequest
        { qakQuery = query,
          qakAggregations = aggs,
          qakFrom = from',
          qakSize = size,
          qakSort = sort,
          qakSearchAfter = searchAfter
        }

-- | Response of @POST /_security/_query/api_key@: a page of 'ApiKeyInfo',
-- the @total@ matching the @query@, and the @count@ returned in this page.
-- Each entry reuses 'ApiKeyInfo'; its @akiExtras@ catch-all absorbs the
-- query-only sibling fields (@realm_type@, @profile_uid@, @invalidation@,
-- @type@, @_sort@, @limited_by@, ...). Aggregation results and any future
-- top-level fields survive a round-trip in 'qkrExtras'.
data QueryApiKeyResponse = QueryApiKeyResponse
  { qkrApiKeys :: [ApiKeyInfo],
    qkrTotal :: Maybe Int,
    qkrCount :: Maybe Int,
    qkrExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

queryApiKeyResponseKnownKeys :: [Text]
queryApiKeyResponseKnownKeys = ["api_keys", "total", "count"]

instance FromJSON QueryApiKeyResponse where
  parseJSON = withObject "QueryApiKeyResponse" $ \o -> do
    apiKeys <- fromMaybe [] <$> o .:? "api_keys"
    total <- o .:? "total"
    count <- o .:? "count"
    let extras =
          KM.fromList $
            filter ((`notElem` queryApiKeyResponseKnownKeys) . toText . fst) $
              KM.toList o
    pure
      QueryApiKeyResponse
        { qkrApiKeys = apiKeys,
          qkrTotal = total,
          qkrCount = count,
          qkrExtras = extras
        }

instance ToJSON QueryApiKeyResponse where
  toJSON QueryApiKeyResponse {..} =
    omitNulls $
      catMaybes
        [ Just ("api_keys" .= qkrApiKeys),
          ("total" .=) <$> qkrTotal,
          ("count" .=) <$> qkrCount
        ]
        <> [toPair kv | kv <- KM.toList qkrExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- role_descriptors encode / decode helpers
------------------------------------------------------------------------------

-- | Encode a 'RoleDescriptors' map as @Nothing@ when empty/'Nothing',
-- otherwise as an object keyed by role name.
encodeRoleDescriptors :: Maybe RoleDescriptors -> Maybe Pair
encodeRoleDescriptors Nothing = Nothing
encodeRoleDescriptors (Just []) = Nothing
encodeRoleDescriptors (Just entries) =
  Just ("role_descriptors" .= Object (KM.fromList [mkKey n .= toJSON r | (n, r) <- entries]))
  where
    mkKey (RoleName t) = fromText t

-- | Decode the @role_descriptors@ object into a list of pairs. 'Nothing'
-- stays 'Nothing'; an empty object becomes @Just []@.
decodeRoleDescriptors :: Maybe Value -> Parser (Maybe RoleDescriptors)
decodeRoleDescriptors Nothing = pure Nothing
decodeRoleDescriptors (Just v) =
  Just <$> withObject "role_descriptors" parseMap v
  where
    parseMap o = traverse parseEntry (KM.toList o)
    parseEntry (k, val) = do
      role <- parseJSON val
      pure (RoleName (toText k), role)

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

createApiKeyRequestRoleDescriptorsLens ::
  Lens' CreateApiKeyRequest (Maybe RoleDescriptors)
createApiKeyRequestRoleDescriptorsLens =
  lens cakRoleDescriptors (\x y -> x {cakRoleDescriptors = y})

apiKeyInfoExtrasLens :: Lens' ApiKeyInfo (KeyMap Value)
apiKeyInfoExtrasLens =
  lens akiExtras (\x y -> x {akiExtras = y})
