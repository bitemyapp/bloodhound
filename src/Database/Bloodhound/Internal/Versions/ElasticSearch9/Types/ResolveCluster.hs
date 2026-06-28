{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.ResolveCluster
-- Description : Types for the ES9 @GET /_resolve/cluster@ endpoint
--
-- Request option and response shapes for the Elasticsearch 9
-- @GET /_resolve/cluster[\/{name}]@ endpoint
-- (indices-resolve-cluster), which resolves the cluster alias component
-- of index expressions (including @\<cluster\>:\<name\>@ remote-cluster
-- references) into the connected remote clusters the caller can search.
--
-- The bare @GET /_resolve/cluster@ form (no index expression) returns
-- information about every configured remote cluster without doing any
-- index matching; in that shape the server omits the @matching_indices@,
-- @error@ and @version@ fields, which are modelled as 'Maybe' so the same
-- parser handles both responses. The querying cluster is keyed under the
-- literal string @"(local)"@.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-indices-resolve-cluster>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.ResolveCluster
  ( -- * Response
    ResolveClusterResponse (..),
    ResolveClusterInfo (..),
    ResolveClusterVersion (..),

    -- * Options
    ResolveClusterOptions (..),
    defaultResolveClusterOptions,
    resolveClusterOptionsParams,

    -- * Optics
    resolveClusterResponseEntriesLens,
    rciConnectedLens,
    rciSkipUnavailableLens,
    rciMatchingIndicesLens,
    rciErrorLens,
    rciVersionLens,
    rcvBuildFlavorLens,
    rcvMinimumIndexCompatibilityVersionLens,
    rcvMinimumWireCompatibilityVersionLens,
    rcvNumberLens,
    rcoExpandWildcardsLens,
    rcoIgnoreUnavailableLens,
    rcoAllowNoIndicesLens,
    rcoIgnoreThrottledLens,
    rcoTimeoutLens,
  )
where

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
import Database.Bloodhound.Internal.Versions.Common.Types.Units

-- | Top-level envelope of @GET /_resolve/cluster@: a map keyed by cluster
-- alias (with @"(local)"@ for the querying cluster). Each value carries
-- the connection state of that cluster.
newtype ResolveClusterResponse = ResolveClusterResponse
  { resolveClusterResponseEntries :: M.Map Text ResolveClusterInfo
  }
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)

resolveClusterResponseEntriesLens :: Lens' ResolveClusterResponse (M.Map Text ResolveClusterInfo)
resolveClusterResponseEntriesLens =
  lens resolveClusterResponseEntries (\x y -> x {resolveClusterResponseEntries = y})

-- | Per-cluster entry in a 'ResolveClusterResponse'. @connected@ and
-- @skip_unavailable@ are always present; the remaining fields are only
-- sent when an index expression was supplied (or, for @version@, when the
-- remote cluster is recent enough to report one).
data ResolveClusterInfo = ResolveClusterInfo
  { rciConnected :: Bool,
    rciSkipUnavailable :: Bool,
    rciMatchingIndices :: Maybe Bool,
    rciError :: Maybe Text,
    rciVersion :: Maybe ResolveClusterVersion
  }
  deriving stock (Eq, Show)

instance ToJSON ResolveClusterInfo where
  toJSON ResolveClusterInfo {..} =
    omitNulls
      [ "connected" .= rciConnected,
        "skip_unavailable" .= rciSkipUnavailable,
        "matching_indices" .= rciMatchingIndices,
        "error" .= rciError,
        "version" .= rciVersion
      ]

instance FromJSON ResolveClusterInfo where
  parseJSON (Object o) =
    ResolveClusterInfo
      <$> o .: "connected"
      <*> o .: "skip_unavailable"
      <*> o .:? "matching_indices"
      <*> o .:? "error"
      <*> o .:? "version"
  parseJSON x = typeMismatch "ResolveClusterInfo" x

rciConnectedLens :: Lens' ResolveClusterInfo Bool
rciConnectedLens = lens rciConnected (\x y -> x {rciConnected = y})

rciSkipUnavailableLens :: Lens' ResolveClusterInfo Bool
rciSkipUnavailableLens = lens rciSkipUnavailable (\x y -> x {rciSkipUnavailable = y})

rciMatchingIndicesLens :: Lens' ResolveClusterInfo (Maybe Bool)
rciMatchingIndicesLens = lens rciMatchingIndices (\x y -> x {rciMatchingIndices = y})

rciErrorLens :: Lens' ResolveClusterInfo (Maybe Text)
rciErrorLens = lens rciError (\x y -> x {rciError = y})

rciVersionLens :: Lens' ResolveClusterInfo (Maybe ResolveClusterVersion)
rciVersionLens = lens rciVersion (\x y -> x {rciVersion = y})

-- | @ElasticsearchVersionMinInfo@ object nested under @version@. All four
-- fields are required when the object is present, but the object itself is
-- optional (see 'rciVersion').
data ResolveClusterVersion = ResolveClusterVersion
  { rcvBuildFlavor :: Text,
    rcvMinimumIndexCompatibilityVersion :: Text,
    rcvMinimumWireCompatibilityVersion :: Text,
    rcvNumber :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON ResolveClusterVersion where
  toJSON ResolveClusterVersion {..} =
    object
      [ "build_flavor" .= rcvBuildFlavor,
        "minimum_index_compatibility_version" .= rcvMinimumIndexCompatibilityVersion,
        "minimum_wire_compatibility_version" .= rcvMinimumWireCompatibilityVersion,
        "number" .= rcvNumber
      ]

instance FromJSON ResolveClusterVersion where
  parseJSON (Object o) =
    ResolveClusterVersion
      <$> o .: "build_flavor"
      <*> o .: "minimum_index_compatibility_version"
      <*> o .: "minimum_wire_compatibility_version"
      <*> o .: "number"
  parseJSON x = typeMismatch "ResolveClusterVersion" x

rcvBuildFlavorLens :: Lens' ResolveClusterVersion Text
rcvBuildFlavorLens = lens rcvBuildFlavor (\x y -> x {rcvBuildFlavor = y})

rcvMinimumIndexCompatibilityVersionLens :: Lens' ResolveClusterVersion Text
rcvMinimumIndexCompatibilityVersionLens =
  lens rcvMinimumIndexCompatibilityVersion (\x y -> x {rcvMinimumIndexCompatibilityVersion = y})

rcvMinimumWireCompatibilityVersionLens :: Lens' ResolveClusterVersion Text
rcvMinimumWireCompatibilityVersionLens =
  lens rcvMinimumWireCompatibilityVersion (\x y -> x {rcvMinimumWireCompatibilityVersion = y})

rcvNumberLens :: Lens' ResolveClusterVersion Text
rcvNumberLens = lens rcvNumber (\x y -> x {rcvNumber = y})

-- | URI parameters accepted by @GET /_resolve/cluster[\/{name}]@. The
-- index-filtering parameters (@expand_wildcards@, @ignore_unavailable@,
-- @allow_no_indices@) are documented as valid only when an index
-- expression is supplied; @timeout@ applies to both forms. Every field is
-- optional so 'defaultResolveClusterOptions' renders to no query string.
--
-- @ignore_throttled@ is included for completeness but is marked
-- /deprecated/ in the Elasticsearch 9 docs
-- (<https://www.elastic.co/docs/reference/elasticsearch/apis/get-resolve-cluster>);
-- both the field and its lens carry a 'DEPRECATED' pragma. Avoid it in
-- new code.
data ResolveClusterOptions = ResolveClusterOptions
  { rcoExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    rcoIgnoreUnavailable :: Maybe Bool,
    rcoAllowNoIndices :: Maybe Bool,
    rcoIgnoreThrottled :: Maybe Bool,
    rcoTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

{-# DEPRECATED
  rcoIgnoreThrottled,
  rcoIgnoreThrottledLens
  "ignore_throttled is marked deprecated in the ES9 /_resolve/cluster docs; avoid it in new requests. See https://www.elastic.co/docs/reference/elasticsearch/apis/get-resolve-cluster"
  #-}

-- | 'ResolveClusterOptions' with every parameter set to 'Nothing'. Produces
-- no query string.
defaultResolveClusterOptions :: ResolveClusterOptions
defaultResolveClusterOptions =
  ResolveClusterOptions
    { rcoExpandWildcards = Nothing,
      rcoIgnoreUnavailable = Nothing,
      rcoAllowNoIndices = Nothing,
      rcoIgnoreThrottled = Nothing,
      rcoTimeout = Nothing
    }

rcoExpandWildcardsLens :: Lens' ResolveClusterOptions (Maybe (NonEmpty ExpandWildcards))
rcoExpandWildcardsLens = lens rcoExpandWildcards (\x y -> x {rcoExpandWildcards = y})

rcoIgnoreUnavailableLens :: Lens' ResolveClusterOptions (Maybe Bool)
rcoIgnoreUnavailableLens = lens rcoIgnoreUnavailable (\x y -> x {rcoIgnoreUnavailable = y})

rcoAllowNoIndicesLens :: Lens' ResolveClusterOptions (Maybe Bool)
rcoAllowNoIndicesLens = lens rcoAllowNoIndices (\x y -> x {rcoAllowNoIndices = y})

rcoIgnoreThrottledLens :: Lens' ResolveClusterOptions (Maybe Bool)
rcoIgnoreThrottledLens = lens rcoIgnoreThrottled (\x y -> x {rcoIgnoreThrottled = y})

rcoTimeoutLens :: Lens' ResolveClusterOptions (Maybe (TimeUnits, Word32))
rcoTimeoutLens = lens rcoTimeout (\x y -> x {rcoTimeout = y})

-- | Render 'ResolveClusterOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultResolveClusterOptions' produces an empty list.
resolveClusterOptionsParams :: ResolveClusterOptions -> [(Text, Maybe Text)]
resolveClusterOptionsParams opts =
  catMaybes
    [ ("expand_wildcards",) . Just . renderExpandWildcards <$> rcoExpandWildcards opts,
      ("ignore_unavailable",) . Just . renderBool <$> rcoIgnoreUnavailable opts,
      ("allow_no_indices",) . Just . renderBool <$> rcoAllowNoIndices opts,
      ("ignore_throttled",) . Just . renderBool <$> rcoIgnoreThrottled opts,
      ("timeout",) . Just . renderDuration <$> rcoTimeout opts
    ]
  where
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderBool True = "true"
    renderBool False = "false"
