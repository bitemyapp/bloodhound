{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Security.RoleMappings
-- Description : Types for the ES X-Pack Security role mapping API
--
-- Request and response shapes for the role-mapping endpoints under
-- @\/_security\/role_mapping*@:
--
-- * @PUT /_security/role_mapping/{name}@ — 'RoleMapping' body,
--   'Acknowledged' on success.
-- * @GET /_security/role_mapping[/{name}]@ — 'RoleMappingsListResponse'
--   (an ES object keyed by mapping name, decoded to a list of
--   @('RoleMappingName', 'RoleMapping')@ pairs).
-- * @DELETE /_security/role_mapping/{name}@ — 'Acknowledged'.
--
-- The 'romRules' field is a recursive rule tree ('RoleMappingRule'):
-- composite @all@ \/ @any@ \/ @except@ rules nest arbitrarily deep,
-- and leaf rules are field rules (@username@, @dn@, @groups@,
-- @realm.name@, @metadata.*@) carried as a 'KeyMap' so the typed
-- surface tracks the structural recursion while staying
-- forward-compatible with new field-rule kinds ES may add.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/security-api-role-mapping.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Security.RoleMappings
  ( -- * Identity
    RoleMappingName (..),

    -- * Rule tree
    RoleMappingRule (..),

    -- * Body
    RoleMapping (..),
    defaultRoleMapping,
    roleMappingEnabledLens,
    roleMappingRolesLens,
    roleMappingRulesLens,
    roleMappingMetadataLens,
    roleMappingExtrasLens,

    -- * List response
    RoleMappingsListResponse (..),
    roleMappingsListResponseEntriesLens,
  )
where

import Data.Aeson
import Data.Aeson.Key (fromText, toText)
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Parser)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (catMaybes, fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Data.Vector qualified as V
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens, omitNulls)
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Roles
  ( RoleName (..),
  )

------------------------------------------------------------------------------
-- Identity
------------------------------------------------------------------------------

-- | A role-mapping name — the @\/_security\/role_mapping\/{name}@ path
-- segment and the JSON object key in the list response.
newtype RoleMappingName = RoleMappingName {unRoleMappingName :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

------------------------------------------------------------------------------
-- Rule tree
------------------------------------------------------------------------------

-- | The recursive @rules@ body of a 'RoleMapping'. ES encodes each rule
-- as a single-key JSON object; the four documented keys get typed
-- branches, everything else falls into 'RuleCustom'.
data RoleMappingRule
  = -- | @{"all":[...]}@ — matches when every sub-rule matches.
    RuleAll (NonEmpty RoleMappingRule)
  | -- | @{"any":[...]}@ — matches when at least one sub-rule matches.
    RuleAny (NonEmpty RoleMappingRule)
  | -- | @{"except":{...}}@ — matches when the nested rule does NOT.
    RuleExcept RoleMappingRule
  | -- | @{"field":{...}}@ — a field rule. The inner object maps a
    -- field path (@username@, @dn@, @groups@, @realm.name@,
    -- @metadata.*@, ...) to a value or pattern; carried as an opaque
    -- 'KeyMap' because the leaf shapes are heterogeneous (string, list,
    -- or a @{value, template}@ object) and ES extends them.
    RuleField (KeyMap Value)
  | -- | Any future single-key rule ES adds; preserved verbatim so
    -- @encode . decode@ round-trips.
    RuleCustom Key Value
  deriving stock (Eq, Show)

instance FromJSON RoleMappingRule where
  parseJSON = withObject "RoleMappingRule" $ \o ->
    case KM.toList o of
      [(k, v)]
        | k == "all" -> RuleAll <$> parseSubRules v
        | k == "any" -> RuleAny <$> parseSubRules v
        | k == "except" -> RuleExcept <$> parseJSON v
        | k == "field" -> RuleField <$> parseFieldObj v
        | otherwise -> pure (RuleCustom k v)
      [] -> fail "role mapping rule: empty object"
      _ -> fail "role mapping rule: expected a single-key object"
    where
      parseSubRules :: Value -> Parser (NonEmpty RoleMappingRule)
      parseSubRules = withArray "rule list" $ \arr ->
        case NE.nonEmpty (V.toList arr) of
          Nothing -> fail "role mapping all/any rule: empty array"
          Just xs -> traverse parseJSON xs

      parseFieldObj :: Value -> Parser (KeyMap Value)
      parseFieldObj = withObject "field rule" pure

instance ToJSON RoleMappingRule where
  toJSON = \case
    RuleAll rs -> object ["all" .= NE.toList rs]
    RuleAny rs -> object ["any" .= NE.toList rs]
    RuleExcept r -> object ["except" .= r]
    RuleField km -> object ["field" .= Object km]
    RuleCustom k v -> Object (KM.singleton k v)

------------------------------------------------------------------------------
-- Body
------------------------------------------------------------------------------

-- | A role mapping document — the PUT body and the value in the list
-- response. @enabled@ defaults to @true@ when absent.
data RoleMapping = RoleMapping
  { -- | @enabled@ — whether the mapping is active. 'Nothing' on encode
    -- means "let the server default (@true@) apply".
    romEnabled :: Maybe Bool,
    -- | @roles@ — role names granted when @romRules@ matches.
    romRoles :: [RoleName],
    -- | @rules@ — the matcher that decides whether the mapping applies
    -- to an authenticated principal.
    romRules :: RoleMappingRule,
    -- | @metadata@ — user-provided metadata.
    romMetadata :: KeyMap Value,
    -- | Catch-all for unknown sibling fields.
    romExtras :: KeyMap Value
  }
  deriving stock (Eq, Show)

-- | A role mapping with @enabled = Nothing@, no roles, a trivial
-- @any@ rule over the empty list (caller-overwritable), no metadata.
defaultRoleMapping :: RoleMapping
defaultRoleMapping =
  RoleMapping
    { romEnabled = Nothing,
      romRoles = [],
      romRules = RuleAny (RuleField KM.empty :| []),
      romMetadata = KM.empty,
      romExtras = KM.empty
    }

roleMappingKnownKeys :: [Text]
roleMappingKnownKeys = ["enabled", "roles", "rules", "metadata"]

instance FromJSON RoleMapping where
  parseJSON = withObject "RoleMapping" $ \o -> do
    enabled <- o .:? "enabled"
    roles <- fromMaybe [] <$> o .:? "roles"
    rules <- o .: "rules"
    metadata <- fromMaybe KM.empty <$> o .:? "metadata"
    let extras =
          KM.fromList $
            filter
              ((`notElem` roleMappingKnownKeys) . toText . fst)
              (KM.toList o)
    pure
      RoleMapping
        { romEnabled = enabled,
          romRoles = roles,
          romRules = rules,
          romMetadata = metadata,
          romExtras = extras
        }

instance ToJSON RoleMapping where
  toJSON RoleMapping {..} =
    omitNulls $
      catMaybes
        [ ("enabled" .=) <$> romEnabled,
          Just ("roles" .= romRoles),
          Just ("rules" .= romRules),
          Just ("metadata" .= romMetadata)
        ]
        <> [toPair kv | kv <- KM.toList romExtras]
    where
      toPair (k, v) = k .= v

------------------------------------------------------------------------------
-- List response
------------------------------------------------------------------------------

-- | Response of @GET /_security/role_mapping[/{name}]@: an ES object
-- keyed by mapping name, each value a 'RoleMapping'. Decoded to a list
-- of @('RoleMappingName', 'RoleMapping')@ pairs.
newtype RoleMappingsListResponse = RoleMappingsListResponse
  { roleMappingsListEntries :: [(RoleMappingName, RoleMapping)]
  }
  deriving stock (Eq, Show)

instance FromJSON RoleMappingsListResponse where
  parseJSON = withObject "RoleMappingsListResponse" $ \o -> do
    entries <- traverse parseEntry (KM.toList o)
    pure (RoleMappingsListResponse entries)
    where
      parseEntry (k, v) = do
        rm <- parseJSON v
        pure (RoleMappingName (toText k), rm)

instance ToJSON RoleMappingsListResponse where
  toJSON (RoleMappingsListResponse entries) =
    Object
      (KM.fromList [(fromText (unRoleMappingName n), toJSON rm) | (n, rm) <- entries])

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

roleMappingEnabledLens :: Lens' RoleMapping (Maybe Bool)
roleMappingEnabledLens = lens romEnabled (\x y -> x {romEnabled = y})

roleMappingRolesLens :: Lens' RoleMapping [RoleName]
roleMappingRolesLens = lens romRoles (\x y -> x {romRoles = y})

roleMappingRulesLens :: Lens' RoleMapping RoleMappingRule
roleMappingRulesLens = lens romRules (\x y -> x {romRules = y})

roleMappingMetadataLens :: Lens' RoleMapping (KeyMap Value)
roleMappingMetadataLens = lens romMetadata (\x y -> x {romMetadata = y})

roleMappingExtrasLens :: Lens' RoleMapping (KeyMap Value)
roleMappingExtrasLens = lens romExtras (\x y -> x {romExtras = y})

roleMappingsListResponseEntriesLens ::
  Lens' RoleMappingsListResponse [(RoleMappingName, RoleMapping)]
roleMappingsListResponseEntriesLens =
  lens roleMappingsListEntries (\_ y -> RoleMappingsListResponse y)
