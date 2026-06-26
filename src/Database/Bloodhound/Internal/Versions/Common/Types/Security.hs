-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Security
-- Description : Umbrella re-export of the X-Pack Security sub-modules
--
-- The X-Pack Security API is large; its types are split across
-- sub-modules under @Security\/@ and re-exported here so callers can
-- @import ... Common.Types.Security@ and get the full vocabulary. This
-- mirrors the
-- "Database.Bloodhound.Internal.Versions.Common.Types.Query" layout.
--
-- 'SecretText' is re-exported here because every credential-bearing
-- field in this API surface (API keys, passwords, OAuth2 tokens, SAML
-- assertions) is wrapped in it — callers need to name the type to
-- spell field values or signatures.
module Database.Bloodhound.Internal.Versions.Common.Types.Security
  ( module X,
    SecretText (..),
  )
where

import Database.Bloodhound.Internal.Utils.Secret (SecretText (..))
import Database.Bloodhound.Internal.Versions.Common.Types.Security.ApiKeys as X
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Authentication as X
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Privileges as X
import Database.Bloodhound.Internal.Versions.Common.Types.Security.RoleMappings as X
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Roles as X
import Database.Bloodhound.Internal.Versions.Common.Types.Security.ServiceAccounts as X
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Sso as X
import Database.Bloodhound.Internal.Versions.Common.Types.Security.Users as X
