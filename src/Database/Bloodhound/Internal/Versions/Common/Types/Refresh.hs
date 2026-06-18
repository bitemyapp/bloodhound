{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | @refresh@ URI parameter shared by several document-mutating APIs
-- (Index, Update, Bulk, By-Query, Reindex, Delete-by-Query).
--
-- Elasticsearch accepts three values:
--
--   * @false@ — default; do not refresh the index after the operation.
--   * @true@ — refresh the primary shard (and replicas that can be reached)
--     immediately so the new document is visible to search. Comes with a
--     performance cost.
--   * @wait_for@ — force a refresh only if one is not already in progress,
--     otherwise wait for the next in-flight refresh to complete. Combines
--     low cost with eventually-consistent visibility.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-refresh.html>
module Database.Bloodhound.Internal.Versions.Common.Types.Refresh
  ( RefreshPolicy (..),
    renderRefreshPolicy,
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), withText)
import Data.Text (Text)
import GHC.Generics (Generic)

data RefreshPolicy
  = -- | Render as @\"false\"@ — the default. Equivalent to omitting the
    -- parameter entirely.
    RefreshFalse
  | -- | Render as @\"true\"@ — refresh immediately.
    RefreshTrue
  | -- | Render as @\"wait_for\"@ — wait for the next natural refresh.
    RefreshWaitFor
  deriving stock (Eq, Show, Generic)

instance ToJSON RefreshPolicy where
  toJSON RefreshFalse = String "false"
  toJSON RefreshTrue = String "true"
  toJSON RefreshWaitFor = String "wait_for"

instance FromJSON RefreshPolicy where
  parseJSON = withText "RefreshPolicy" $ \case
    "false" -> pure RefreshFalse
    "true" -> pure RefreshTrue
    "wait_for" -> pure RefreshWaitFor
    s -> fail $ "Expected one of [false, true, wait_for], found: " <> show s

-- | Render as the bare URI parameter value, e.g. @\"wait_for\"@.
renderRefreshPolicy :: RefreshPolicy -> Text
renderRefreshPolicy RefreshFalse = "false"
renderRefreshPolicy RefreshTrue = "true"
renderRefreshPolicy RefreshWaitFor = "wait_for"
