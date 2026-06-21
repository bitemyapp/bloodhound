{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.Common.Types.VotingConfigExclusion
  ( -- * Voting config exclusions
    VotingConfigExclusionOptions (..),
    defaultVotingConfigExclusionOptions,
    votingConfigExclusionOptionsParams,
  )
where

import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
  ( FullNodeId (..),
    NodeName (..),
  )

-- | Options for @POST /_cluster/voting_config_exclusions@ — the
-- manually-added voting config exclusions ES uses when a node has
-- left the cluster permanently and you need to bump the voting
-- configuration down without waiting for auto-converge. Either list
-- is optional, but the server requires at least one @node_ids@ or
-- @node_names@ entry; pass 'mempty' to construct the no-param record
-- (then add ids/names via record updates, or use the smart defaults
-- via 'defaultVotingConfigExclusionOptions').
--
-- The two fields are mutually independent on the wire: ES renders
-- them as two separate comma-separated query parameters
-- (@node_ids=a,b&node_names=c,d@). An empty list in either field
-- means that parameter is omitted entirely, not rendered as an empty
-- string.
--
-- Note: this endpoint is Elasticsearch-only — OpenSearch does not
-- expose voting config exclusions in its cluster API surface. Calls
-- against an OpenSearch cluster will return HTTP 404.
--
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current-cluster-voting-config-exclusions.html>)
data VotingConfigExclusionOptions = VotingConfigExclusionOptions
  { votingConfigExclusionOptionsNodeIds :: [FullNodeId],
    votingConfigExclusionOptionsNodeNames :: [NodeName]
  }
  deriving stock (Eq, Show)

-- | 'mempty'-style default: empty @node_ids@ and @node_names@ lists.
-- Renders no query parameters; callers must populate at least one
-- field before sending or ES will reject the request with
-- @validation_exception@.
defaultVotingConfigExclusionOptions :: VotingConfigExclusionOptions
defaultVotingConfigExclusionOptions =
  VotingConfigExclusionOptions
    { votingConfigExclusionOptionsNodeIds = [],
      votingConfigExclusionOptionsNodeNames = []
    }

-- | Render a 'VotingConfigExclusionOptions' as the @(key, value)@
-- pairs ES expects on the query string. Empty lists are omitted (not
-- rendered as empty strings) so the absence of @node_names@ in the
-- common case of \"ids only\" produces a single clean
-- @node_ids=a,b,c@ query parameter.
votingConfigExclusionOptionsParams :: VotingConfigExclusionOptions -> [(Text, Maybe Text)]
votingConfigExclusionOptionsParams opts =
  catMaybes
    [ renderList "node_ids" (coerceFullNodeId <$> votingConfigExclusionOptionsNodeIds opts),
      renderList "node_names" (coerceNodeName <$> votingConfigExclusionOptionsNodeNames opts)
    ]
  where
    renderList _ [] = Nothing
    renderList k xs = Just (k, Just (T.intercalate "," xs))
    coerceFullNodeId (FullNodeId t) = t
    coerceNodeName (NodeName t) = t
