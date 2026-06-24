{-# LANGUAGE OverloadedStrings #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Sort where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query

-- | 'SortMode' prescribes how to handle sorting array/multi-valued fields.
--
-- http://www.elastic.co/guide/en/elasticsearch/reference/current/search-request-sort.html#_sort_mode_option
data SortMode
  = SortMin
  | SortMax
  | SortSum
  | SortAvg
  | SortMedian
  deriving stock (Eq, Show)

instance ToJSON SortMode where
  toJSON SortMin = String "min"
  toJSON SortMax = String "max"
  toJSON SortSum = String "sum"
  toJSON SortAvg = String "avg"
  toJSON SortMedian = String "median"

-- | 'mkSort' defaults everything but the 'FieldName' and the 'SortOrder' so
--   that you can concisely describe the usual kind of 'SortSpec's you want.
mkSort :: FieldName -> SortOrder -> DefaultSort
mkSort fieldName sOrder = DefaultSort fieldName sOrder Nothing Nothing Nothing Nothing

-- | 'mkGeoDistanceSort' defaults everything but the 'SortOrder' and the
--   'GeoPoint' so the common geo sort is as concise as 'mkSort'. Use the
--   record update syntax to set @distance_type@/@mode@/@ignore_unmapped@/@nested@.
mkGeoDistanceSort :: SortOrder -> GeoPoint -> GeoDistanceSort
mkGeoDistanceSort order geoPoint =
  GeoDistanceSort
    { gdsSortOrder = order,
      gdsGeoPoint = geoPoint,
      gdsDistanceUnit = Nothing,
      gdsDistanceType = Nothing,
      gdsSortMode = Nothing,
      gdsIgnoreUnmapped = Nothing,
      gdsNested = Nothing
    }

-- | 'Sort' is a synonym for a list of 'SortSpec's. Sort behavior is order
--   dependent with later sorts acting as tie-breakers for earlier sorts.
type Sort = [SortSpec]

-- | The two main kinds of 'SortSpec' are 'DefaultSortSpec' and
--   'GeoDistanceSortSpec'. The latter wraps a 'GeoDistanceSort' to express
--   "nearness" to a single geographical point as a sort specification.
--
-- <http://www.elastic.co/guide/en/elasticsearch/reference/current/search-request-sort.html#search-request-sort>
data SortSpec
  = DefaultSortSpec DefaultSort
  | GeoDistanceSortSpec GeoDistanceSort
  deriving stock (Eq, Show)

instance ToJSON SortSpec where
  toJSON
    ( DefaultSortSpec
        ( DefaultSort
            (FieldName dsSortFieldName)
            dsSortOrder
            dsIgnoreUnmapped
            dsSortMode
            dsMissingSort
            dsNestedSort
          )
      ) =
      object [fromText dsSortFieldName .= omitNulls base]
      where
        base =
          [ "order" .= dsSortOrder,
            "unmapped_type" .= dsIgnoreUnmapped,
            "mode" .= dsSortMode,
            "missing" .= dsMissingSort,
            "nested" .= dsNestedSort
          ]
  toJSON (GeoDistanceSortSpec gds) =
    object ["_geo_distance" .= omitNulls body]
    where
      GeoPoint (FieldName field) gdsLatLon = gdsGeoPoint gds
      body =
        [ fromText field .= gdsLatLon,
          "order" .= gdsSortOrder gds,
          "unit" .= gdsDistanceUnit gds,
          "distance_type" .= gdsDistanceType gds,
          "mode" .= gdsSortMode gds,
          "ignore_unmapped" .= gdsIgnoreUnmapped gds,
          "nested" .= gdsNested gds
        ]

-- | 'DefaultSort' is usually the kind of 'SortSpec' you'll want. There's a
--   'mkSort' convenience function for when you want to specify only the most
--   common parameters.
--
--   The @ignoreUnmapped@, when @Just@, sets the elastic @unmapped_type@
--   (a field-type name string such as @\"long\"@ or @\"keyword\"@).
--
--   The @nestedSort@ field replaces the legacy @nestedFilter@. Elasticsearch
--   7.0 removed the flat @nested_filter@\/@nested_path@\/@nested_offset@ keys
--   in favour of the @nested@ object modelled by 'NestedSortValue'.
--
-- <http://www.elastic.co/guide/en/elasticsearch/reference/current/search-request-sort.html#search-request-sort>
data DefaultSort = DefaultSort
  { sortFieldName :: FieldName,
    sortOrder :: SortOrder,
    -- default False
    ignoreUnmapped :: Maybe Text,
    sortMode :: Maybe SortMode,
    missingSort :: Maybe SortMissingValue,
    nestedSort :: Maybe NestedSortValue
  }
  deriving stock (Eq, Show)

defaultSortFieldNameLens :: Lens' DefaultSort FieldName
defaultSortFieldNameLens = lens sortFieldName (\x y -> x {sortFieldName = y})

defaultSortOrderLens :: Lens' DefaultSort SortOrder
defaultSortOrderLens = lens sortOrder (\x y -> x {sortOrder = y})

defaultSortIgnoreUnmappedLens :: Lens' DefaultSort (Maybe Text)
defaultSortIgnoreUnmappedLens = lens ignoreUnmapped (\x y -> x {ignoreUnmapped = y})

defaultSortSortModeLens :: Lens' DefaultSort (Maybe SortMode)
defaultSortSortModeLens = lens sortMode (\x y -> x {sortMode = y})

defaultSortMissingSortLens :: Lens' DefaultSort (Maybe SortMissingValue)
defaultSortMissingSortLens = lens missingSort (\x y -> x {missingSort = y})

defaultSortNestedSortLens :: Lens' DefaultSort (Maybe NestedSortValue)
defaultSortNestedSortLens = lens nestedSort (\x y -> x {nestedSort = y})

-- | 'GeoDistanceSort' expresses "nearness" to a single geographical point as
--   a sort specification. Serialized under the @_geo_distance@ key per the
--   Elasticsearch sort spec. The 'GeoPoint' carries both the geo field name
--   and the 'LatLon' reference point. The @distance_type@/@mode@/@unit@/@ignore_unmapped@/@nested@
--   fields are optional and dropped from the wire when 'Nothing'.
--
-- <http://www.elastic.co/guide/en/elasticsearch/reference/current/search-request-sort.html#geo-distance-sorting>
data GeoDistanceSort = GeoDistanceSort
  { gdsSortOrder :: SortOrder,
    gdsGeoPoint :: GeoPoint,
    gdsDistanceUnit :: Maybe DistanceUnit,
    gdsDistanceType :: Maybe DistanceType,
    gdsSortMode :: Maybe SortMode,
    gdsIgnoreUnmapped :: Maybe Bool,
    gdsNested :: Maybe NestedSortValue
  }
  deriving stock (Eq, Show)

geoDistanceSortSortOrderLens :: Lens' GeoDistanceSort SortOrder
geoDistanceSortSortOrderLens = lens gdsSortOrder (\x y -> x {gdsSortOrder = y})

geoDistanceSortGeoPointLens :: Lens' GeoDistanceSort GeoPoint
geoDistanceSortGeoPointLens = lens gdsGeoPoint (\x y -> x {gdsGeoPoint = y})

geoDistanceSortDistanceUnitLens :: Lens' GeoDistanceSort (Maybe DistanceUnit)
geoDistanceSortDistanceUnitLens = lens gdsDistanceUnit (\x y -> x {gdsDistanceUnit = y})

geoDistanceSortDistanceTypeLens :: Lens' GeoDistanceSort (Maybe DistanceType)
geoDistanceSortDistanceTypeLens = lens gdsDistanceType (\x y -> x {gdsDistanceType = y})

geoDistanceSortSortModeLens :: Lens' GeoDistanceSort (Maybe SortMode)
geoDistanceSortSortModeLens = lens gdsSortMode (\x y -> x {gdsSortMode = y})

geoDistanceSortIgnoreUnmappedLens :: Lens' GeoDistanceSort (Maybe Bool)
geoDistanceSortIgnoreUnmappedLens = lens gdsIgnoreUnmapped (\x y -> x {gdsIgnoreUnmapped = y})

geoDistanceSortNestedLens :: Lens' GeoDistanceSort (Maybe NestedSortValue)
geoDistanceSortNestedLens = lens gdsNested (\x y -> x {gdsNested = y})

-- | 'NestedSortValue' mirrors the ES @_types.NestedSortValue@ shape, used by
--   the @nested@ option of both 'DefaultSort' and 'GeoDistanceSort'. It
--   replaced the flat @nested_filter@/@nested_path@/@nested_offset@ keys
--   removed in Elasticsearch 7.0.
--
-- <http://www.elastic.co/guide/en/elasticsearch/reference/current/search-request-sort.html#sort-nested-objects>
data NestedSortValue = NestedSortValue
  { nestedSortPath :: FieldName,
    nestedSortFilter :: Maybe Filter,
    nestedSortMaxChildren :: Maybe Int,
    nestedSortNested :: Maybe NestedSortValue
  }
  deriving stock (Eq, Show)

instance ToJSON NestedSortValue where
  toJSON (NestedSortValue nsPath nsFilter nsMaxChildren nsNested) =
    omitNulls
      [ "path" .= nsPath,
        "filter" .= nsFilter,
        "max_children" .= nsMaxChildren,
        "nested" .= nsNested
      ]

nestedSortValuePathLens :: Lens' NestedSortValue FieldName
nestedSortValuePathLens = lens nestedSortPath (\x y -> x {nestedSortPath = y})

nestedSortValueFilterLens :: Lens' NestedSortValue (Maybe Filter)
nestedSortValueFilterLens = lens nestedSortFilter (\x y -> x {nestedSortFilter = y})

nestedSortValueMaxChildrenLens :: Lens' NestedSortValue (Maybe Int)
nestedSortValueMaxChildrenLens = lens nestedSortMaxChildren (\x y -> x {nestedSortMaxChildren = y})

nestedSortValueNestedLens :: Lens' NestedSortValue (Maybe NestedSortValue)
nestedSortValueNestedLens = lens nestedSortNested (\x y -> x {nestedSortNested = y})

-- | 'SortOrder' is 'Ascending' or 'Descending', as you might expect. These get
--   encoded into "asc" or "desc" when turned into JSON.
--
-- <http://www.elastic.co/guide/en/elasticsearch/reference/current/search-request-sort.html#search-request-sort>
data SortOrder
  = Ascending
  | Descending
  deriving stock (Eq, Show)

instance ToJSON SortOrder where
  toJSON Ascending = String "asc"
  toJSON Descending = String "desc"

-- | 'Missing' prescribes how to handle missing fields. A missing field can be
--   sorted last, first, or using a custom value as a substitute.
--
-- <http://www.elastic.co/guide/en/elasticsearch/reference/current/search-request-sort.html#_missing_values>
data SortMissingValue
  = LastMissing
  | FirstMissing
  | CustomMissing Text
  deriving stock (Eq, Show)

instance ToJSON SortMissingValue where
  toJSON LastMissing = String "_last"
  toJSON FirstMissing = String "_first"
  toJSON (CustomMissing txt) = String txt
