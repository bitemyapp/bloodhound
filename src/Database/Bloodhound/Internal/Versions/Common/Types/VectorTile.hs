{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.VectorTile
--
-- Path-parameter and URI-parameter types for the
-- @GET \/{index}\\/_mvt\/{field}\/{zoom}\/{x}\/{y}@ endpoint (also reachable
-- via @POST@), which renders the results of a geospatial search as a
-- binary Mapbox Vector Tile (MVT, encoded as a Google Protobuf).
--
-- The endpoint was added in Elasticsearch 7.15.0 and is also available
-- in OpenSearch (which forked from ES 7.10 but later back-ported the
-- endpoint). The wire format is identical across backends, so the
-- request builder lives in the Common layer and is re-exported by the
-- per-backend client modules.
--
-- The response body is /binary/ (protobuf). It is returned verbatim as
-- a lazy 'Data.ByteString.Lazy.ByteString' by
-- 'Database.Bloodhound.Common.Requests.searchVectorTile'; callers are
-- responsible for decoding the protobuf with a library such as
-- @vector-tile@.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-vector-tile-api.html>
-- and
-- <https://docs.opensearch.org/latest/search-plugins/search-vector-tile-api/>.
module Database.Bloodhound.Internal.Versions.Common.Types.VectorTile
  ( -- * Path parameters
    TileZoom (..),
    TileX (..),
    TileY (..),

    -- * URI parameters
    VectorTileOptions (..),
    defaultVectorTileOptions,
    vectorTileOptionsParams,
    VectorTileGridAgg (..),
    VectorTileGridType (..),
    VectorTileTrackTotalHits (..),

    -- * Optics
    vtoExactBoundsLens,
    vtoExtentLens,
    vtoGridAggLens,
    vtoGridPrecisionLens,
    vtoGridTypeLens,
    vtoSizeLens,
    vtoTrackTotalHitsLens,
    vtoWithLabelsLens,
  )
where

import Data.Aeson
  ( FromJSON (..),
    ToJSON (..),
  )
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Word (Word, Word8)
import Database.Bloodhound.Internal.Utils.Imports (showText)
import Optics.Lens

-- | Zoom level of the target tile. Elasticsearch constrains @zoom@ to
-- the inclusive range @[0, 29]@; the constructor does /not/ enforce
-- this bounds check — an out-of-range value surfaces as a server error
-- (HTTP 400) rather than a client-side exception.
newtype TileZoom = TileZoom {unTileZoom :: Word}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON, Enum, Num, Real, Integral)

-- | @x@ coordinate of the target tile. Must satisfy
-- @0 <= x < 2^zoom@; an out-of-range value surfaces as a server error.
newtype TileX = TileX {unTileX :: Word}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON, Enum, Num, Real, Integral)

-- | @y@ coordinate of the target tile. Must satisfy
-- @0 <= y < 2^zoom@; an out-of-range value surfaces as a server error.
newtype TileY = TileY {unTileY :: Word}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON, Enum, Num, Real, Integral)

-- | Selects the grid aggregation used to build the @aggs@ layer of the
-- vector tile. Renders as the @grid_agg@ query parameter (and the
-- @grid_agg@ body field). The two backends agree on the wire values.
data VectorTileGridAgg
  = -- | @geotile@ — rectangular grid (default when @grid_agg@ is implied
    -- by the presence of @grid_precision@).
    VectorTileGridAggGeotile
  | -- | @geohex@ — H3 hexagonal grid (ES 7.16+).
    VectorTileGridAggGeohex
  deriving stock (Eq, Show)

instance ToJSON VectorTileGridAgg where
  toJSON VectorTileGridAggGeotile = "geotile"
  toJSON VectorTileGridAggGeohex = "geohex"

instance FromJSON VectorTileGridAgg where
  parseJSON "geotile" = pure VectorTileGridAggGeotile
  parseJSON "geohex" = pure VectorTileGridAggGeohex
  parseJSON v = fail ("Unknown grid_agg: " <> show v)

-- | Shape of the feature emitted per grid cell in the @aggs@ layer.
-- Renders as the @grid_type@ query parameter (and the @grid_type@ body
-- field).
data VectorTileGridType
  = -- | @grid@ — one polygon feature per cell (the full cell area).
    VectorTileGridTypeGrid
  | -- | @point@ — one point feature per cell (a representative point).
    VectorTileGridTypePoint
  | -- | @centroid@ — one point feature per cell (the cell centroid).
    VectorTileGridTypeCentroid
  deriving stock (Eq, Show)

instance ToJSON VectorTileGridType where
  toJSON VectorTileGridTypeGrid = "grid"
  toJSON VectorTileGridTypePoint = "point"
  toJSON VectorTileGridTypeCentroid = "centroid"

instance FromJSON VectorTileGridType where
  parseJSON "grid" = pure VectorTileGridTypeGrid
  parseJSON "point" = pure VectorTileGridTypePoint
  parseJSON "centroid" = pure VectorTileGridTypeCentroid
  parseJSON v = fail ("Unknown grid_type: " <> show v)

-- | @track_total_hits@ for the MVT endpoint. The wire shape accepts a
-- boolean (count all hits accurately vs. skip counting) or an integer
-- (count accurately up to a cap). This dedicated sum type renders as
-- the @?track_total_hits=...@ URI parameter; it is intentionally not
-- shared with
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Search.TrackTotalHits'
-- because that type carries JSON encoding
-- ('ToJSON'\/'FromJSON') and an 'Int' payload, whereas the URI form
-- needs @"true"@\/@"false"@\/@N@ strings and a non-negative 'Word'.
data VectorTileTrackTotalHits
  = -- | @true@ — count every matching hit accurately.
    VectorTileTrackTotalHitsAll
  | -- | @false@ — skip hit counting entirely.
    VectorTileTrackTotalHitsOff
  | -- | @N@ — count accurately up to @N@ hits.
    VectorTileTrackTotalHitsUpTo Word
  deriving stock (Eq, Show)

-- | Optional URI parameters accepted by the
-- @\/{index}\/_mvt\/{field}\/{zoom}\/{x}\/{y}@ endpoint.
--
-- Every parameter here has a counterpart in the JSON body. When both
-- are supplied, the URI parameter takes precedence per the ES docs.
-- 'defaultVectorTileOptions' produces no URI parameters, so
-- 'Database.Bloodhound.Common.Requests.searchVectorTile' (which uses
-- the default) relies entirely on the server's body defaults for
-- @buffer@, @extent@, @grid_precision@, @grid_type@, @exact_bounds@,
-- @size@ and @track_total_hits@.
data VectorTileOptions = VectorTileOptions
  { -- | @exact_bounds@ — when @True@, the @meta@ layer uses the
    -- @geo_bounds@ aggregation bbox; otherwise it uses the tile bbox.
    vtoExactBounds :: Maybe Bool,
    -- | @extent@ — tile side size in pixels. Server body default is
    -- @4096@; the URI parameter has no stated default and overrides
    -- the body value when set.
    vtoExtent :: Maybe Word,
    -- | @grid_agg@ — selects the grid aggregation (@geotile@ or
    -- @geohex@). When omitted at both URI and body level, no @aggs@
    -- layer is emitted unless @vtoGridPrecision@ implies one.
    vtoGridAgg :: Maybe VectorTileGridAgg,
    -- | @grid_precision@ — additional zoom levels in the @aggs@ layer,
    -- in the inclusive range @[0, 8]@. @0@ produces no @aggs@ layer.
    -- Server body default is @8@; the URI parameter overrides it when
    -- set.
    vtoGridPrecision :: Maybe Word8,
    -- | @grid_type@ — shape of the features emitted in the @aggs@
    -- layer (@grid@, @point@, or @centroid@).
    vtoGridType :: Maybe VectorTileGridType,
    -- | @size@ — maximum number of features in the @hits@ layer, in
    -- the inclusive range @[0, 10000]@. @0@ produces no @hits@ layer.
    -- Server body default is @10000@; the URI parameter overrides it
    -- when set.
    vtoSize :: Maybe Word,
    -- | @track_total_hits@ — see 'VectorTileTrackTotalHits'.
    vtoTrackTotalHits :: Maybe VectorTileTrackTotalHits,
    -- | @with_labels@ — when @True@, add label-position point features
    -- (ES-only; OpenSearch ignores the parameter).
    vtoWithLabels :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | The zero-parameter form: every field is 'Nothing', so
-- 'vectorTileOptionsParams' renders the empty list and the request
-- relies entirely on server-side defaults.
defaultVectorTileOptions :: VectorTileOptions
defaultVectorTileOptions =
  VectorTileOptions
    { vtoExactBounds = Nothing,
      vtoExtent = Nothing,
      vtoGridAgg = Nothing,
      vtoGridPrecision = Nothing,
      vtoGridType = Nothing,
      vtoSize = Nothing,
      vtoTrackTotalHits = Nothing,
      vtoWithLabels = Nothing
    }

-- | Render 'VectorTileOptions' as the URI query-parameter list expected
-- by the MVT endpoint. 'Nothing' fields are omitted so that
-- 'defaultVectorTileOptions' produces the empty list (byte-for-byte
-- identical to a request with no query string).
vectorTileOptionsParams :: VectorTileOptions -> [(Text, Maybe Text)]
vectorTileOptionsParams VectorTileOptions {..} =
  catMaybes
    [ ("exact_bounds",) . Just . boolQP <$> vtoExactBounds,
      ("extent",) . Just . showText <$> vtoExtent,
      ("grid_agg",) . Just . gridAggText <$> vtoGridAgg,
      ("grid_precision",) . Just . showText <$> vtoGridPrecision,
      ("grid_type",) . Just . gridTypeText <$> vtoGridType,
      ("size",) . Just . showText <$> vtoSize,
      ("track_total_hits",) . Just . trackTotalHitsText <$> vtoTrackTotalHits,
      ("with_labels",) . Just . boolQP <$> vtoWithLabels
    ]
  where
    boolQP True = "true"
    boolQP False = "false"
    gridAggText VectorTileGridAggGeotile = "geotile"
    gridAggText VectorTileGridAggGeohex = "geohex"
    gridTypeText VectorTileGridTypeGrid = "grid"
    gridTypeText VectorTileGridTypePoint = "point"
    gridTypeText VectorTileGridTypeCentroid = "centroid"
    trackTotalHitsText VectorTileTrackTotalHitsAll = "true"
    trackTotalHitsText VectorTileTrackTotalHitsOff = "false"
    trackTotalHitsText (VectorTileTrackTotalHitsUpTo n) = showText n

vtoExactBoundsLens :: Lens' VectorTileOptions (Maybe Bool)
vtoExactBoundsLens =
  lens vtoExactBounds (\x y -> x {vtoExactBounds = y})

vtoExtentLens :: Lens' VectorTileOptions (Maybe Word)
vtoExtentLens =
  lens vtoExtent (\x y -> x {vtoExtent = y})

vtoGridAggLens :: Lens' VectorTileOptions (Maybe VectorTileGridAgg)
vtoGridAggLens =
  lens vtoGridAgg (\x y -> x {vtoGridAgg = y})

vtoGridPrecisionLens :: Lens' VectorTileOptions (Maybe Word8)
vtoGridPrecisionLens =
  lens vtoGridPrecision (\x y -> x {vtoGridPrecision = y})

vtoGridTypeLens :: Lens' VectorTileOptions (Maybe VectorTileGridType)
vtoGridTypeLens =
  lens vtoGridType (\x y -> x {vtoGridType = y})

vtoSizeLens :: Lens' VectorTileOptions (Maybe Word)
vtoSizeLens =
  lens vtoSize (\x y -> x {vtoSize = y})

vtoTrackTotalHitsLens ::
  Lens' VectorTileOptions (Maybe VectorTileTrackTotalHits)
vtoTrackTotalHitsLens =
  lens vtoTrackTotalHits (\x y -> x {vtoTrackTotalHits = y})

vtoWithLabelsLens :: Lens' VectorTileOptions (Maybe Bool)
vtoWithLabelsLens =
  lens vtoWithLabels (\x y -> x {vtoWithLabels = y})
