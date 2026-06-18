{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared @version_type@ parameter used by the Index, Bulk and Reindex
-- APIs to control how the externally-supplied @_version@ field is
-- interpreted. Elasticsearch accepts four values:
--
--   * @internal@ — the default; the server bumps the existing version.
--   * @external@ — use the caller-supplied version, fail on collision.
--   * @external_gt@ — use the caller-supplied version only if it is
--     strictly greater than the stored one.
--   * @external_gte@ — like @external_gt@ but also accepts equality.
--     Used for cumulative indexing.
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
  | VersionTypeExternalGT
  | VersionTypeExternalGTE
  deriving stock (Eq, Show, Generic)

instance ToJSON VersionType where
  toJSON =
    String . renderVersionType

instance FromJSON VersionType where
  parseJSON = withText "VersionType" $ \s -> case s of
    "internal" -> pure VersionTypeInternal
    "external" -> pure VersionTypeExternal
    "external_gt" -> pure VersionTypeExternalGT
    "external_gte" -> pure VersionTypeExternalGTE
    _ -> fail $ "Expected one of [internal, external, external_gt, external_gte], found: " <> show s

-- | Render as the bare URI / metadata value (without quotes), e.g.
-- @\"external_gte\"@. Suitable both for the per-op @_version_type@
-- metadata field of a bulk line and the @version_type=@ query-string
-- parameter of the Index API.
renderVersionType :: VersionType -> Text
renderVersionType = \case
  VersionTypeInternal -> "internal"
  VersionTypeExternal -> "external"
  VersionTypeExternalGT -> "external_gt"
  VersionTypeExternalGTE -> "external_gte"
