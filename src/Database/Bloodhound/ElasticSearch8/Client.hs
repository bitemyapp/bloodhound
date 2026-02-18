{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.ElasticSearch8.Client
  ( module Reexport,
  )
where

import Database.Bloodhound.Common.Client as Reexport
import Database.Bloodhound.ElasticSearch8.Types

-- | Elasticsearch 8 client module.
-- Currently re-exports all Common functionality.
-- ES8-specific features (vector search, API key auth, etc.) will be added here.
--
-- ES8-specific notes:
-- - Types removed from mappings (already handled in Common)
-- - Security enabled by default
-- - New vector search APIs (TODO)
-- - ES|QL query language (TODO)
