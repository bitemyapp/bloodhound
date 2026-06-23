{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
-- Copyright : (C) 2014, 2018 Chris Allen
-- License : BSD-style (see the file LICENSE)
-- Maintainer : Chris Allen <cma@bitemyapp.com>
-- Stability : provisional
-- Portability : GHC
--
-- The @expand_wildcards@ URI parameter accepted by many index and
-- search endpoints (resolve-index, field-caps, search, etc.). Kept in a
-- dedicated leaf module so that every type module can import it
-- without risking a cycle (in particular
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Indices' needs it
-- for 'ResolveIndexOptions' but cannot import
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Search', which
-- sits above it in the module graph).
module Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards (..),
    expandWildcardsText,
  )
where

import Control.Applicative (empty)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..))
import Data.Text (Text)
import Prelude hiding (filter, head)

data ExpandWildcards
  = ExpandWildcardsAll
  | ExpandWildcardsOpen
  | ExpandWildcardsClosed
  | -- | @hidden@ — match hidden indices (e.g. @.kibana@). Must be
    -- combined with 'ExpandWildcardsOpen' and\/or 'ExpandWildcardsClosed'
    -- when sent to the server; on its own the server rejects it.
    ExpandWildcardsHidden
  | -- | @aliases@ — match only alias-resolution targets (ES 8.0+;
    -- rejected with an @illegal_argument_exception@ by ES 7.x and
    -- OpenSearch).
    ExpandWildcardsAliases
  | -- | @foreign@ — match foreign indices, i.e. cross-cluster search
    -- targets resolved via a remote cluster alias (ES 8.0+; rejected
    -- by ES 7.x and OpenSearch).
    ExpandWildcardsForeign
  | ExpandWildcardsNone
  deriving stock (Eq, Show)

-- | Wire rendering of a single 'ExpandWildcards' value. Both the
-- 'ToJSON' instance and the various URI param renderers go through
-- this function, so there is a single source of truth for the string.
expandWildcardsText :: ExpandWildcards -> Text
expandWildcardsText ExpandWildcardsAll = "all"
expandWildcardsText ExpandWildcardsOpen = "open"
expandWildcardsText ExpandWildcardsClosed = "closed"
expandWildcardsText ExpandWildcardsHidden = "hidden"
expandWildcardsText ExpandWildcardsAliases = "aliases"
expandWildcardsText ExpandWildcardsForeign = "foreign"
expandWildcardsText ExpandWildcardsNone = "none"

instance ToJSON ExpandWildcards where
  toJSON = String . expandWildcardsText

instance FromJSON ExpandWildcards where
  parseJSON (String "all") = pure ExpandWildcardsAll
  parseJSON (String "open") = pure ExpandWildcardsOpen
  parseJSON (String "closed") = pure ExpandWildcardsClosed
  parseJSON (String "hidden") = pure ExpandWildcardsHidden
  parseJSON (String "aliases") = pure ExpandWildcardsAliases
  parseJSON (String "foreign") = pure ExpandWildcardsForeign
  parseJSON (String "none") = pure ExpandWildcardsNone
  parseJSON _ = empty
