{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.GraphExplore
--
-- Request and response types for the @POST /{index}/_graph/explore@
-- endpoint (X-Pack Graph), which surfaces significant term co-occurrences
-- in a result set, as a graph of vertices (terms) and connections
-- (co-occurrences between terms).
--
-- /Important caveat:/ the Graph API is a paid X-Pack feature
-- (platinum\/enterprise). On a basic-license cluster the endpoint
-- returns @403@ (@current license is non-compliant for [graph]@), so
-- the response shape modelled here is derived from the ES 7.17 docs
-- rather than observed on the wire. Callers should re-validate against
-- a cluster with an appropriate (trial or paid) license.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/graph-explore-api.html>.
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.GraphExplore
  ( -- * Response
    GraphExploreResponse (..),
    GraphVertex (..),
    GraphConnection (..),
    GraphVertexRef (..),

    -- * Request body
    GraphExploreRequest (..),
    defaultGraphExploreRequest,
    GraphExploreVertexSpec (..),
    defaultGraphExploreVertexSpec,
    GraphExploreConnectionSpec (..),
    defaultGraphExploreConnectionSpec,
    GraphExploreControls (..),
    defaultGraphExploreControls,

    -- * URI parameters
    GraphExploreOptions (..),
    defaultGraphExploreOptions,
    graphExploreOptionsParams,

    -- * Optics
    gerVerticesLens,
    gerConnectionsLens,
    gerFieldsLens,
    gerShardsLens,
    gvFieldLens,
    gvTermLens,
    gvWeightLens,
    gvDepthLens,
    gcSourceLens,
    gcTargetLens,
    gcWeightLens,
    gcDocCountLens,
    gcVerticesLens,
    gvrFieldLens,
    gvrTermLens,
    gvrDepthLens,
    gerQueryLens,
    gerVerticesSpecLens,
    gerConnectionsSpecLens,
    gerControlsLens,
    gevsFieldLens,
    gevsIncludeLens,
    gevsExcludeLens,
    gevsMinDocCountLens,
    gevsShardsLens,
    gecsVerticesLens,
    gecsSizeLens,
    gecsMinDocCountLens,
    gecUseSignificanceLens,
    gecSampleSizeLens,
    gecSampleDiversityLens,
    gecTimeoutLens,
    geoRoutingLens,
    geoTimeoutLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
  ( ShardResult,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query
  ( Query,
  )
import Optics.Lens

-- | Top-level response body of @POST /{index}/_graph/explore@. The
-- @vertices@ array contains one entry per selected term; @connections@
-- contains one entry per significant co-occurrence between two
-- vertices; @fields@ enumerates the fields that contributed vertices
-- (keyed by field name, value is the list of terms returned for that
-- field); @_shards@ is the canonical shard summary.
data GraphExploreResponse = GraphExploreResponse
  { -- | Per-vertex results, ordered by descending weight.
    gerVertices :: [GraphVertex],
    -- | Significant co-occurrences between vertex pairs.
    gerConnections :: [GraphConnection],
    -- | Map of field name to the terms returned for that field.
    gerFields :: KeyMap [Text],
    -- | Standard shard-level execution summary. 'Nothing' when the
    -- server omits it.
    gerShards :: Maybe ShardResult
  }
  deriving stock (Eq, Show)

instance FromJSON GraphExploreResponse where
  parseJSON = withObject "GraphExploreResponse" $ \o ->
    GraphExploreResponse
      <$> o .:? "vertices" .!= []
      <*> o .:? "connections" .!= []
      <*> o .:? "fields" .!= mempty
      <*> o .:? "_shards"

instance ToJSON GraphExploreResponse where
  toJSON GraphExploreResponse {..} =
    object $
      catMaybes
        [ Just ("vertices" .= gerVertices),
          Just ("connections" .= gerConnections),
          Just ("fields" .= gerFields),
          ("_shards" .=) <$> gerShards
        ]

-- | A vertex returned by the graph explorer: one term in one field,
-- with a server-assigned @weight@ (significance) and a @depth@ that
-- records how many hops from the seed query the term was discovered
-- at (0 for the initial sample).
data GraphVertex = GraphVertex
  { -- | Field name the term lives in.
    gvField :: Text,
    -- | The term value (raw, server-quoted for non-string fields).
    gvTerm :: Text,
    -- | Server-assigned significance score. Higher is more
    -- significant.
    gvWeight :: Maybe Double,
    -- | Hop distance from the seed query. 0 for the initial
    -- sample.
    gvDepth :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON GraphVertex where
  parseJSON = withObject "GraphVertex" $ \o ->
    GraphVertex
      <$> o .: "field"
      <*> o .: "term"
      <*> o .:? "weight"
      <*> o .:? "depth"

instance ToJSON GraphVertex where
  toJSON GraphVertex {..} =
    object $
      catMaybes
        [ Just ("field" .= gvField),
          Just ("term" .= gvTerm),
          ("weight" .=) <$> gvWeight,
          ("depth" .=) <$> gvDepth
        ]

-- | A connection between two vertices: the server reports that the
-- terms @source@ and @target@ co-occur in the sampled documents with
-- the given @weight@ (significance) and @doc_count@ (raw frequency).
data GraphConnection = GraphConnection
  { -- | Vertex the connection originates from.
    gcSource :: GraphVertexRef,
    -- | Vertex the connection points to.
    gcTarget :: GraphVertexRef,
    -- | Significance of the co-occurrence.
    gcWeight :: Maybe Double,
    -- | Raw co-occurrence count.
    gcDocCount :: Maybe Int,
    -- | Inner hop vertices the connection traverses (only populated
    -- for multi-hop queries, @depth > 1@).
    gcVertices :: Maybe [GraphVertexRef]
  }
  deriving stock (Eq, Show)

instance FromJSON GraphConnection where
  parseJSON = withObject "GraphConnection" $ \o ->
    GraphConnection
      <$> o .: "source"
      <*> o .: "target"
      <*> o .:? "weight"
      <*> o .:? "doc_count"
      <*> o .:? "vertices"

instance ToJSON GraphConnection where
  toJSON GraphConnection {..} =
    object $
      catMaybes
        [ Just ("source" .= gcSource),
          Just ("target" .= gcTarget),
          ("weight" .=) <$> gcWeight,
          ("doc_count" .=) <$> gcDocCount,
          ("vertices" .=) <$> gcVertices
        ]

-- | Lightweight reference to a vertex inside a 'GraphConnection':
-- the (field, term) pair plus the hop @depth@ at which the vertex was
-- discovered. The full weight is omitted because the @vertices@ array
-- already carries it.
data GraphVertexRef = GraphVertexRef
  { -- | Field name.
    gvrField :: Text,
    -- | Term value.
    gvrTerm :: Text,
    -- | Hop distance from the seed query.
    gvrDepth :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON GraphVertexRef where
  parseJSON = withObject "GraphVertexRef" $ \o ->
    GraphVertexRef
      <$> o .: "field"
      <*> o .: "term"
      <*> o .:? "depth"

instance ToJSON GraphVertexRef where
  toJSON GraphVertexRef {..} =
    object $
      catMaybes
        [ Just ("field" .= gvrField),
          Just ("term" .= gvrTerm),
          ("depth" .=) <$> gvrDepth
        ]

-- Lenses for GraphExploreResponse

gerVerticesLens :: Lens' GraphExploreResponse [GraphVertex]
gerVerticesLens = lens gerVertices (\x y -> x {gerVertices = y})

gerConnectionsLens :: Lens' GraphExploreResponse [GraphConnection]
gerConnectionsLens =
  lens gerConnections (\x y -> x {gerConnections = y})

gerFieldsLens :: Lens' GraphExploreResponse (KeyMap [Text])
gerFieldsLens = lens gerFields (\x y -> x {gerFields = y})

gerShardsLens :: Lens' GraphExploreResponse (Maybe ShardResult)
gerShardsLens = lens gerShards (\x y -> x {gerShards = y})

-- Lenses for GraphVertex

gvFieldLens :: Lens' GraphVertex Text
gvFieldLens = lens gvField (\x y -> x {gvField = y})

gvTermLens :: Lens' GraphVertex Text
gvTermLens = lens gvTerm (\x y -> x {gvTerm = y})

gvWeightLens :: Lens' GraphVertex (Maybe Double)
gvWeightLens = lens gvWeight (\x y -> x {gvWeight = y})

gvDepthLens :: Lens' GraphVertex (Maybe Int)
gvDepthLens = lens gvDepth (\x y -> x {gvDepth = y})

-- Lenses for GraphConnection

gcSourceLens :: Lens' GraphConnection GraphVertexRef
gcSourceLens = lens gcSource (\x y -> x {gcSource = y})

gcTargetLens :: Lens' GraphConnection GraphVertexRef
gcTargetLens = lens gcTarget (\x y -> x {gcTarget = y})

gcWeightLens :: Lens' GraphConnection (Maybe Double)
gcWeightLens = lens gcWeight (\x y -> x {gcWeight = y})

gcDocCountLens :: Lens' GraphConnection (Maybe Int)
gcDocCountLens = lens gcDocCount (\x y -> x {gcDocCount = y})

gcVerticesLens :: Lens' GraphConnection (Maybe [GraphVertexRef])
gcVerticesLens = lens gcVertices (\x y -> x {gcVertices = y})

-- Lenses for GraphVertexRef

gvrFieldLens :: Lens' GraphVertexRef Text
gvrFieldLens = lens gvrField (\x y -> x {gvrField = y})

gvrTermLens :: Lens' GraphVertexRef Text
gvrTermLens = lens gvrTerm (\x y -> x {gvrTerm = y})

gvrDepthLens :: Lens' GraphVertexRef (Maybe Int)
gvrDepthLens = lens gvrDepth (\x y -> x {gvrDepth = y})

-- | Body of @POST /{index}/_graph/explore@. The @query@ seeds the
-- initial sample; @vertices@ declares which fields to explore;
-- @connections@ optionally restricts the explored co-occurrences; and
-- @controls@ tunes the sampling (significance, sample size, etc.).
data GraphExploreRequest = GraphExploreRequest
  { -- | Seed query for the initial sample.
    gerQuery :: Query,
    -- | Which fields to explore and how.
    gerVerticesSpec :: [GraphExploreVertexSpec],
    -- | Optional restriction on which co-occurrences to surface.
    gerConnectionsSpec :: Maybe GraphExploreConnectionSpec,
    -- | Sampling knobs. 'Nothing' uses the server defaults.
    gerControls :: Maybe GraphExploreControls
  }
  deriving stock (Eq, Show)

instance ToJSON GraphExploreRequest where
  toJSON GraphExploreRequest {..} =
    object $
      catMaybes
        [ Just ("query" .= gerQuery),
          if null gerVerticesSpec
            then Nothing
            else Just ("vertices" .= gerVerticesSpec),
          ("connections" .=) <$> gerConnectionsSpec,
          ("controls" .=) <$> gerControls
        ]

-- Lenses for GraphExploreRequest

gerQueryLens :: Lens' GraphExploreRequest Query
gerQueryLens = lens gerQuery (\x y -> x {gerQuery = y})

gerVerticesSpecLens :: Lens' GraphExploreRequest [GraphExploreVertexSpec]
gerVerticesSpecLens =
  lens gerVerticesSpec (\x y -> x {gerVerticesSpec = y})

gerConnectionsSpecLens ::
  Lens' GraphExploreRequest (Maybe GraphExploreConnectionSpec)
gerConnectionsSpecLens =
  lens gerConnectionsSpec (\x y -> x {gerConnectionsSpec = y})

gerControlsLens :: Lens' GraphExploreRequest (Maybe GraphExploreControls)
gerControlsLens = lens gerControls (\x y -> x {gerControls = y})

-- | Per-field exploration directive inside a 'GraphExploreRequest'.
-- The @field@ is required; everything else is an optional filter on
-- which terms are eligible as vertices.
data GraphExploreVertexSpec = GraphExploreVertexSpec
  { -- | Field to explore.
    gevsField :: Text,
    -- | Only terms matching this query are eligible.
    gevsInclude :: Maybe Query,
    -- | Terms matching this query are never returned.
    gevsExclude :: Maybe Query,
    -- | Minimum co-occurrence count for a term to be returned.
    gevsMinDocCount :: Maybe Int,
    -- | Shard sample size (per shard).
    gevsShards :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON GraphExploreVertexSpec where
  toJSON GraphExploreVertexSpec {..} =
    object $
      catMaybes
        [ Just ("field" .= gevsField),
          ("include" .=) <$> gevsInclude,
          ("exclude" .=) <$> gevsExclude,
          ("min_doc_count" .=) <$> gevsMinDocCount,
          ("shards" .=) <$> gevsShards
        ]

-- | 'GraphExploreVertexSpec' carrying only the required @field@.
defaultGraphExploreVertexSpec :: Text -> GraphExploreVertexSpec
defaultGraphExploreVertexSpec field =
  GraphExploreVertexSpec
    { gevsField = field,
      gevsInclude = Nothing,
      gevsExclude = Nothing,
      gevsMinDocCount = Nothing,
      gevsShards = Nothing
    }

-- Lenses for GraphExploreVertexSpec

gevsFieldLens :: Lens' GraphExploreVertexSpec Text
gevsFieldLens = lens gevsField (\x y -> x {gevsField = y})

gevsIncludeLens :: Lens' GraphExploreVertexSpec (Maybe Query)
gevsIncludeLens = lens gevsInclude (\x y -> x {gevsInclude = y})

gevsExcludeLens :: Lens' GraphExploreVertexSpec (Maybe Query)
gevsExcludeLens = lens gevsExclude (\x y -> x {gevsExclude = y})

gevsMinDocCountLens :: Lens' GraphExploreVertexSpec (Maybe Int)
gevsMinDocCountLens =
  lens gevsMinDocCount (\x y -> x {gevsMinDocCount = y})

gevsShardsLens :: Lens' GraphExploreVertexSpec (Maybe Int)
gevsShardsLens = lens gevsShards (\x y -> x {gevsShards = y})

-- | Optional @connections@ directive inside a
-- 'GraphExploreRequest'. Restricts which vertex co-occurrences the
-- server explores beyond the initial sample.
data GraphExploreConnectionSpec = GraphExploreConnectionSpec
  { -- | Per-field exploration directive applied to sampled
    -- co-occurrences.
    gecsVertices :: Maybe [GraphExploreVertexSpec],
    -- | Maximum number of co-occurrences to surface.
    gecsSize :: Maybe Int,
    -- | Minimum co-occurrence count for a connection to be returned.
    gecsMinDocCount :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON GraphExploreConnectionSpec where
  toJSON GraphExploreConnectionSpec {..} =
    object $
      catMaybes
        [ ("vertices" .=) <$> gecsVertices,
          ("size" .=) <$> gecsSize,
          ("min_doc_count" .=) <$> gecsMinDocCount
        ]

-- | 'GraphExploreConnectionSpec' with every optional field
-- 'Nothing'.
defaultGraphExploreConnectionSpec :: GraphExploreConnectionSpec
defaultGraphExploreConnectionSpec =
  GraphExploreConnectionSpec
    { gecsVertices = Nothing,
      gecsSize = Nothing,
      gecsMinDocCount = Nothing
    }

-- Lenses for GraphExploreConnectionSpec

gecsVerticesLens ::
  Lens' GraphExploreConnectionSpec (Maybe [GraphExploreVertexSpec])
gecsVerticesLens =
  lens gecsVertices (\x y -> x {gecsVertices = y})

gecsSizeLens :: Lens' GraphExploreConnectionSpec (Maybe Int)
gecsSizeLens = lens gecsSize (\x y -> x {gecsSize = y})

gecsMinDocCountLens :: Lens' GraphExploreConnectionSpec (Maybe Int)
gecsMinDocCountLens =
  lens gecsMinDocCount (\x y -> x {gecsMinDocCount = y})

-- | The @controls@ object inside a 'GraphExploreRequest'. Tunes the
-- significance and sampling behaviour.
data GraphExploreControls = GraphExploreControls
  { -- | Whether to use the significance heuristic (default @True@).
    gecUseSignificance :: Maybe Bool,
    -- | Number of documents sampled per hop (default 100, server
    -- capped).
    gecSampleSize :: Maybe Int,
    -- | Diversity filter applied to the sample. 'Value' because the
    -- shape is a query clause, which is already covered by 'Query'
    -- but the docs model it as a nested @{field, max_docs_per_value}@
    -- object; modelling that nested shape is left to the caller.
    gecSampleDiversity :: Maybe Value,
    -- | Per-hop timeout.
    gecTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON GraphExploreControls where
  toJSON GraphExploreControls {..} =
    object $
      catMaybes
        [ ("use_significance" .=) <$> gecUseSignificance,
          ("sample_size" .=) <$> gecSampleSize,
          ("sample_diversity" .=) <$> gecSampleDiversity,
          ("timeout" .=) <$> gecTimeout
        ]

-- | 'GraphExploreControls' with every field 'Nothing', which
-- delegates to the server defaults.
defaultGraphExploreControls :: GraphExploreControls
defaultGraphExploreControls =
  GraphExploreControls
    { gecUseSignificance = Nothing,
      gecSampleSize = Nothing,
      gecSampleDiversity = Nothing,
      gecTimeout = Nothing
    }

-- Lenses for GraphExploreControls

gecUseSignificanceLens :: Lens' GraphExploreControls (Maybe Bool)
gecUseSignificanceLens =
  lens gecUseSignificance (\x y -> x {gecUseSignificance = y})

gecSampleSizeLens :: Lens' GraphExploreControls (Maybe Int)
gecSampleSizeLens = lens gecSampleSize (\x y -> x {gecSampleSize = y})

gecSampleDiversityLens :: Lens' GraphExploreControls (Maybe Value)
gecSampleDiversityLens =
  lens gecSampleDiversity (\x y -> x {gecSampleDiversity = y})

gecTimeoutLens :: Lens' GraphExploreControls (Maybe Text)
gecTimeoutLens = lens gecTimeout (\x y -> x {gecTimeout = y})

-- | 'GraphExploreRequest' carrying only the seed @query@ and a single
-- 'GraphExploreVertexSpec' for @field@. The @connections@ and
-- @controls@ sections are omitted, letting the server apply its
-- defaults.
defaultGraphExploreRequest :: Query -> Text -> GraphExploreRequest
defaultGraphExploreRequest seedQuery field =
  GraphExploreRequest
    { gerQuery = seedQuery,
      gerVerticesSpec = [defaultGraphExploreVertexSpec field],
      gerConnectionsSpec = Nothing,
      gerControls = Nothing
    }

-- | URI parameters accepted by @POST /{index}/_graph/explore@.
data GraphExploreOptions = GraphExploreOptions
  { -- | @routing@ — custom routing value.
    geoRouting :: Maybe Text,
    -- | @timeout@ — overall request timeout.
    geoTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'GraphExploreOptions' with every field 'Nothing'.
defaultGraphExploreOptions :: GraphExploreOptions
defaultGraphExploreOptions =
  GraphExploreOptions
    { geoRouting = Nothing,
      geoTimeout = Nothing
    }

-- | Render 'GraphExploreOptions' as a @(key, value)@ list suitable
-- for 'withQueries'.
graphExploreOptionsParams :: GraphExploreOptions -> [(Text, Maybe Text)]
graphExploreOptionsParams GraphExploreOptions {..} =
  catMaybes
    [ ("routing",) . Just <$> geoRouting,
      ("timeout",) . Just <$> geoTimeout
    ]

-- Lenses for GraphExploreOptions

geoRoutingLens :: Lens' GraphExploreOptions (Maybe Text)
geoRoutingLens = lens geoRouting (\x y -> x {geoRouting = y})

geoTimeoutLens :: Lens' GraphExploreOptions (Maybe Text)
geoTimeoutLens = lens geoTimeout (\x y -> x {geoTimeout = y})
