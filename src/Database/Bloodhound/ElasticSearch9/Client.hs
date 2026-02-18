{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.ElasticSearch9.Client
  ( module Reexport,
  )
where

import Database.Bloodhound.Common.Client as Reexport
import Database.Bloodhound.ElasticSearch9.Types

-- | Elasticsearch 9 client module.
-- Currently re-exports all Common functionality.
-- ES9-specific features will be added here.
--
-- ES9-specific notes:
-- - Enhanced vector search capabilities
-- - New query types
-- - New aggregation types
