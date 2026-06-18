{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared @op_type@ parameter used by the Index, Update, Bulk and Reindex
-- APIs. Elasticsearch accepts only two values:
--
--   * @index@ — create the document if it does not exist, or replace an
--     existing one (the default behaviour of 'Database.Bloodhound.Common.Requests.indexDocument').
--   * @create@ — fail with HTTP 409 (@version_conflict_engine_exception@)
--     if a document with the same @_id@ already exists.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-index_.html#docs-index-api-op-type>
-- (Index API) and <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-reindex.html#_reindexing_from_many_sources>
-- (Reindex API).
module Database.Bloodhound.Internal.Versions.Common.Types.OpType
  ( OpType (..),
    renderOpType,
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), withText)
import Data.Text (Text)
import GHC.Generics (Generic)

data OpType
  = -- | Render as @"create"@ — index only if no document with the same
    -- @_id@ exists; otherwise the server returns HTTP 409.
    OpCreate
  | -- | Render as @"index"@ — create or overwrite (default).
    OpIndex
  deriving stock (Eq, Show, Generic)

instance FromJSON OpType where
  parseJSON = withText "OpType" $ \case
    "create" -> pure OpCreate
    "index" -> pure OpIndex
    s -> fail $ "Expected one of [create, index], found: " <> show s

instance ToJSON OpType where
  toJSON OpCreate = String "create"
  toJSON OpIndex = String "index"

-- | Render as the bare URI parameter value (without quotes), e.g.
-- @\"create\"@. Suitable for use as a @op_type=...@ query-string parameter.
renderOpType :: OpType -> Text
renderOpType OpCreate = "create"
renderOpType OpIndex = "index"
