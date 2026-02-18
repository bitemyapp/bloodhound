{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.OpenSearch3.Client
  ( module Reexport,
  )
where

import Database.Bloodhound.Common.Client as Reexport
import Database.Bloodhound.OpenSearch3.Types

-- | OpenSearch 3 client module.
-- Currently re-exports all Common functionality.
-- OS3-specific features will be added here.
--
-- OS3-specific notes:
-- - Enhanced neural search
-- - Flow Framework
-- - New k-NN capabilities
