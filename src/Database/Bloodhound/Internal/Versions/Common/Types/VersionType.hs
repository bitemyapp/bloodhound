{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared @version_type@ parameter used by the Index, Bulk and Reindex
-- APIs to control how the externally-supplied @_version@ field is
-- interpreted. The OpenSearch\/ES spec enum is three values:
--
--   * @internal@ — the default; the server bumps the existing version.
--   * @external@ — use the caller-supplied version, fail on collision.
--   * @external_gte@ — use the caller-supplied version if it is greater
--     than or equal to the stored one. Used for cumulative indexing.
--
-- @external_gt@ is intentionally absent: it appears in /no/ spec enum
-- (@[internal,external,external_gte]@) and the server rejects it.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-index_.html#docs-index-api-version-type>
-- (Index API) and
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-bulk.html#bulk-api-request-body docs-bulk>
-- (Bulk API @_version_type@ per-op metadata).
module Database.Bloodhound.Internal.Versions.Common.Types.VersionType
  ( VersionType (..),
    renderVersionType,
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), withText)
import Data.Text (Text)
import GHC.Generics (Generic)

data VersionType
  = VersionTypeInternal
  | VersionTypeExternal
  | VersionTypeExternalGTE
  deriving stock (Eq, Show, Generic)

instance ToJSON VersionType where
  toJSON =
    String . renderVersionType

instance FromJSON VersionType where
  parseJSON = withText "VersionType" $ \s -> case s of
    "internal" -> pure VersionTypeInternal
    "external" -> pure VersionTypeExternal
    "external_gte" -> pure VersionTypeExternalGTE
    _ -> fail $ "Expected one of [internal, external, external_gte], found: " <> show s

-- | Render as the bare URI / metadata value (without quotes), e.g.
-- @\"external_gte\"@. Suitable both for the per-op @_version_type@
-- metadata field of a bulk line and the @version_type=@ query-string
-- parameter of the Index API.
renderVersionType :: VersionType -> Text
renderVersionType = \case
  VersionTypeInternal -> "internal"
  VersionTypeExternal -> "external"
  VersionTypeExternalGTE -> "external_gte"
