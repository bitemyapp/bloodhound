{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.Cat
-- Copyright : (C) 2014, 2018 Chris Allen
-- License : BSD-style (see the file LICENSE)
-- Maintainer : Chris Allen <cma@bitemyapp.com>
-- Stability : provisional
-- Portability : GHC
--
-- Types for the @_cat\/indices@ endpoint — both the URI parameters
-- accepted by @GET /_cat/indices@ (and the per-index @/<index>/_cat/indices@
-- form) and the structured row returned when @format=json@ is set.
--
-- The cat APIs are documented as \"human consumption\" endpoints, but
-- @format=json@ makes them machine-readable. ES renders every column
-- (including numerics) as a JSON string, e.g.
--
-- @
-- [{\"health\":\"green\",\"status\":\"open\",\"index\":\"logs\",\"uuid\":\"x\",\"pri\":\"1\",\"rep\":\"1\",\"docs.count\":\"42\",\"docs.deleted\":\"0\",\"store.size\":\"5kb\",\"pri.store.size\":\"5kb\"}]
-- @
--
-- The parsers below tolerate both string and native JSON scalars so
-- callers do not have to care which renderer the server picked.
module Database.Bloodhound.Internal.Versions.Common.Types.Cat
  ( -- * @_cat\/indices@ URI parameters
    CatIndicesOptions (..),
    defaultCatIndicesOptions,
    catIndicesOptionsParams,

    -- ** Parameter renderers
    catBytesSizeText,
    catHealthFilterText,
    catIndicesColumnText,
    catSortSpecText,

    -- ** Optics
    catoBytesLens,
    catoColumnsLens,
    catoExpandWildcardsLens,
    catoHealthLens,
    catoHelpLens,
    catoIncludeUnloadedSegmentsLens,
    catoLocalLens,
    catoMasterTimeoutLens,
    catoPriLens,
    catoSortLens,
    catoVerboseLens,

    -- ** @_cat\/indices@ URI parameter types
    CatBytesSize (..),
    CatHealthFilter (..),
    CatIndicesColumn (..),
    CatSortSpec (..),
    CatSortDirection (..),

    -- * @_cat\/indices@ response row
    CatIndicesRow (..),
    CatIndexHealth (..),
    CatIndexStatus (..),
    catIndexHealthText,
    catIndexStatusText,
    catSizeInBytes,

    -- ** Optics
    cirDatasetLens,
    cirDocsCountLens,
    cirDocsDeletedLens,
    cirHealthLens,
    cirIndexLens,
    cirOtherLens,
    cirPrimaryShardsLens,
    cirPrimaryStoreSizeLens,
    cirReplicaCountLens,
    cirStatusLens,
    cirStoreSizeLens,
    cirUuidLens,

    -- * @_cat\/aliases@ URI parameters
    CatAliasesOptions (..),
    defaultCatAliasesOptions,
    catAliasesOptionsParams,

    -- ** Parameter renderers
    catAliasesColumnText,
    catAliasesSortSpecText,

    -- ** Optics
    caaColumnsLens,
    caaExpandWildcardsLens,
    caaHelpLens,
    caaLocalLens,
    caaMasterTimeoutLens,
    caaSortLens,
    caaVerboseLens,

    -- ** @_cat\/aliases@ URI parameter types
    CatAliasesColumn (..),
    CatAliasesSortSpec (..),

    -- * @_cat\/aliases@ response row
    CatAliasesRow (..),
    catAliasesIsWriteIndexFromText,
    catAliasesIsWriteIndexToText,

    -- ** Optics
    carAliasLens,
    carFilterLens,
    carIndexLens,
    carIsWriteIndexLens,
    carOtherLens,
    carRoutingIndexLens,
    carRoutingSearchLens,

    -- * @_cat\/allocation@ URI parameters
    CatAllocationOptions (..),
    defaultCatAllocationOptions,
    catAllocationOptionsParams,

    -- ** Parameter renderers
    catAllocationColumnText,
    catAllocationSortSpecText,

    -- ** Optics
    caloBytesLens,
    caloColumnsLens,
    caloExpandWildcardsLens,
    caloHelpLens,
    caloLocalLens,
    caloMasterTimeoutLens,
    caloSortLens,
    caloVerboseLens,

    -- ** @_cat\/allocation@ URI parameter types
    CatAllocationColumn (..),
    CatAllocationSortSpec (..),

    -- * @_cat\/allocation@ response row
    CatAllocationRow (..),
    CatShardsUndesired (..),
    catShardsUndesiredFromText,
    catShardsUndesiredToText,

    -- ** Optics
    calrDiskAvailLens,
    calrDiskIndicesLens,
    calrDiskIndicesForecastLens,
    calrDiskPercentLens,
    calrDiskTotalLens,
    calrDiskUsedLens,
    calrHostLens,
    calrIpLens,
    calrNodeLens,
    calrNodeRoleLens,
    calrOtherLens,
    calrShardsLens,
    calrShardsUndesiredLens,
    calrWriteLoadForecastLens,
  )
where

import Data.Aeson
import Data.Aeson.Types (Parser, typeMismatch)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Maybe (catMaybes)
import Data.Scientific (floatingOrInteger)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports (parseReadText, readMay, showText)
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( Bytes (..),
    TimeUnits,
    timeUnitsSuffix,
  )
import Optics.Lens

-- | Byte-size unit accepted by the @bytes@ query parameter of the cat
-- APIs and appearing as the suffix of columns like @store.size@. Both
-- base-10 (@b@, @k@, @m@, @g@, @t@, @p@) and base-2 (@kb@, @mb@, @gb@,
-- @tb@, @pb@) forms are accepted. The choice only affects how the
-- server /renders/ sizes; it does not affect the underlying byte count.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat.html#cat-bytes>
-- and <https://docs.opensearch.org/latest/api-reference/cat/index/>.
data CatBytesSize
  = CatBytesBytes
  | CatBytesK
  | CatBytesKb
  | CatBytesM
  | CatBytesMb
  | CatBytesG
  | CatBytesGb
  | CatBytesT
  | CatBytesTb
  | CatBytesP
  | CatBytesPb
  deriving stock (Eq, Show)

-- | Wire string for the @bytes@ URI parameter. Single source of truth
-- used by both 'catIndicesOptionsParams' and the response parser.
catBytesSizeText :: CatBytesSize -> Text
catBytesSizeText CatBytesBytes = "b"
catBytesSizeText CatBytesK = "k"
catBytesSizeText CatBytesKb = "kb"
catBytesSizeText CatBytesM = "m"
catBytesSizeText CatBytesMb = "mb"
catBytesSizeText CatBytesG = "g"
catBytesSizeText CatBytesGb = "gb"
catBytesSizeText CatBytesT = "t"
catBytesSizeText CatBytesTb = "tb"
catBytesSizeText CatBytesP = "p"
catBytesSizeText CatBytesPb = "pb"

-- | Parse a 'CatBytesSize' from the unit suffix of a cat size string
-- (e.g. @"kb"@ pulled out of @"5kb"@). The empty suffix and @"b"@ both
-- map to 'CatBytesBytes' — cat emits a bare number when @bytes=b@ is
-- requested, or the @b@ suffix when the humanised form happens to land
-- on whole bytes.
catBytesSizeFromSuffix :: Text -> Maybe CatBytesSize
catBytesSizeFromSuffix "" = Just CatBytesBytes
catBytesSizeFromSuffix "b" = Just CatBytesBytes
catBytesSizeFromSuffix "k" = Just CatBytesK
catBytesSizeFromSuffix "kb" = Just CatBytesKb
catBytesSizeFromSuffix "m" = Just CatBytesM
catBytesSizeFromSuffix "mb" = Just CatBytesMb
catBytesSizeFromSuffix "g" = Just CatBytesG
catBytesSizeFromSuffix "gb" = Just CatBytesGb
catBytesSizeFromSuffix "t" = Just CatBytesT
catBytesSizeFromSuffix "tb" = Just CatBytesTb
catBytesSizeFromSuffix "p" = Just CatBytesP
catBytesSizeFromSuffix "pb" = Just CatBytesPb
catBytesSizeFromSuffix _ = Nothing

-- | The @health@ URI parameter of @_cat\/indices@ restricts the result
-- set to indices with the matching health bucket.
data CatHealthFilter
  = CatHealthFilterGreen
  | CatHealthFilterYellow
  | CatHealthFilterRed
  deriving stock (Eq, Show)

catHealthFilterText :: CatHealthFilter -> Text
catHealthFilterText CatHealthFilterGreen = "green"
catHealthFilterText CatHealthFilterYellow = "yellow"
catHealthFilterText CatHealthFilterRed = "red"

-- | Per-index @health@ column of @_cat\/indices@. Distinct from
-- 'CatHealthFilter' to keep the response and request types
-- independently evolvable.
--
-- Mirrors 'Database.Bloodhound.Internal.Versions.Common.Types.Cluster.ClusterHealthStatus':
-- an unknown value (e.g. a future bucket the server starts emitting)
-- fails the whole row's parser rather than being silently dropped.
data CatIndexHealth
  = CatIndexHealthGreen
  | CatIndexHealthYellow
  | CatIndexHealthRed
  deriving stock (Eq, Show)

catIndexHealthText :: CatIndexHealth -> Text
catIndexHealthText CatIndexHealthGreen = "green"
catIndexHealthText CatIndexHealthYellow = "yellow"
catIndexHealthText CatIndexHealthRed = "red"

catIndexHealthFromText :: Text -> Maybe CatIndexHealth
catIndexHealthFromText "green" = Just CatIndexHealthGreen
catIndexHealthFromText "yellow" = Just CatIndexHealthYellow
catIndexHealthFromText "red" = Just CatIndexHealthRed
catIndexHealthFromText _ = Nothing

-- | Per-index @status@ column of @_cat\/indices@. ES only documents
-- @open@ and @closed@, but newer versions emit other states for hidden
-- flavors; those are preserved verbatim via 'CatIndexStatusOther'.
data CatIndexStatus
  = CatIndexStatusOpen
  | CatIndexStatusClosed
  | CatIndexStatusOther Text
  deriving stock (Eq, Show)

catIndexStatusText :: CatIndexStatus -> Text
catIndexStatusText CatIndexStatusOpen = "open"
catIndexStatusText CatIndexStatusClosed = "closed"
catIndexStatusText (CatIndexStatusOther t) = t

catIndexStatusFromText :: Text -> Maybe CatIndexStatus
catIndexStatusFromText "open" = Just CatIndexStatusOpen
catIndexStatusFromText "closed" = Just CatIndexStatusClosed
catIndexStatusFromText t = Just (CatIndexStatusOther t)

-- | A column accepted by the @h@ (header) URI parameter of the cat
-- endpoints. Every documented @_cat\/indices@ column is enumerated;
-- anything else is captured verbatim by 'CatIndicesColumnOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-indices.html>
data CatIndicesColumn
  = CatColHealth
  | CatColStatus
  | CatColIndex
  | CatColUuid
  | CatColPri
  | CatColRep
  | CatColDocsCount
  | CatColDocsDeleted
  | CatColStoreSize
  | CatColPriStoreSize
  | CatColDataset
  | CatColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatIndicesColumn'. Used by 'catIndicesOptionsParams'
-- to render the @h@ parameter and by 'CatSortSpec' to render the @s@
-- parameter.
catIndicesColumnText :: CatIndicesColumn -> Text
catIndicesColumnText CatColHealth = "health"
catIndicesColumnText CatColStatus = "status"
catIndicesColumnText CatColIndex = "index"
catIndicesColumnText CatColUuid = "uuid"
catIndicesColumnText CatColPri = "pri"
catIndicesColumnText CatColRep = "rep"
catIndicesColumnText CatColDocsCount = "docs.count"
catIndicesColumnText CatColDocsDeleted = "docs.deleted"
catIndicesColumnText CatColStoreSize = "store.size"
catIndicesColumnText CatColPriStoreSize = "pri.store.size"
catIndicesColumnText CatColDataset = "dataset"
catIndicesColumnText (CatColOther t) = t

-- | Direction accepted by the @s@ (sort) URI parameter of the cat
-- endpoints.
data CatSortDirection
  = CatSortAsc
  | CatSortDesc
  deriving stock (Eq, Show)

catSortDirectionText :: CatSortDirection -> Text
catSortDirectionText CatSortAsc = "asc"
catSortDirectionText CatSortDesc = "desc"

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter.
-- ES accepts a bare column (server-default direction) or an explicit
-- column-direction pair.
data CatSortSpec = CatSortSpec
  { catSortSpecColumn :: CatIndicesColumn,
    catSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatSortSpec' as @\<column\>@ or @\<column\>:\<direction\>@.
catSortSpecText :: CatSortSpec -> Text
catSortSpecText (CatSortSpec col mDir) =
  case mDir of
    Nothing -> catIndicesColumnText col
    Just dir -> catIndicesColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/indices@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-indices.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-indices/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatIndicesOptions' to
-- reproduce the legacy behaviour (no parameters besides @format=json@).
--
-- Durations are modelled as a @(unit, magnitude)@ pair, matching the
-- @time-units@ grammar shared with
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Cluster.ClusterHealthOptions'.
data CatIndicesOptions = CatIndicesOptions
  { -- | Display byte sizes in the requested unit. Affects the rendering
    -- of @store.size@ / @pri.store.size@.
    catoBytes :: Maybe CatBytesSize,
    -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    catoColumns :: Maybe (NonEmpty CatIndicesColumn),
    -- | Wildcard expansion control, reused from
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards.ExpandWildcards'.
    catoExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | Filter the result set to indices matching the given health bucket.
    catoHealth :: Maybe CatHealthFilter,
    -- | Return the help table instead of data. Informational only.
    catoHelp :: Maybe Bool,
    -- | Include unloaded segments in the response (slower; the
    -- server-side default is @false@).
    catoIncludeUnloadedSegments :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    catoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    catoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Restrict the response to primary shards only.
    catoPri :: Maybe Bool,
    -- | Comma-separated sort specifiers (the @s@ parameter).
    catoSort :: Maybe (NonEmpty CatSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    catoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatIndicesOptions' with every parameter set to 'Nothing'. Combined
-- with @format=json@ always being added by 'catIndicesOptionsParams',
-- the resulting request is byte-identical (modulo the cleaner
-- @/_cat\/indices?format=json@ URL) to the legacy 'catIndices' call.
defaultCatIndicesOptions :: CatIndicesOptions
defaultCatIndicesOptions =
  CatIndicesOptions
    { catoBytes = Nothing,
      catoColumns = Nothing,
      catoExpandWildcards = Nothing,
      catoHealth = Nothing,
      catoHelp = Nothing,
      catoIncludeUnloadedSegments = Nothing,
      catoLocal = Nothing,
      catoMasterTimeout = Nothing,
      catoPri = Nothing,
      catoSort = Nothing,
      catoVerbose = Nothing
    }

catoBytesLens :: Lens' CatIndicesOptions (Maybe CatBytesSize)
catoBytesLens = lens catoBytes (\x y -> x {catoBytes = y})

catoColumnsLens :: Lens' CatIndicesOptions (Maybe (NonEmpty CatIndicesColumn))
catoColumnsLens = lens catoColumns (\x y -> x {catoColumns = y})

catoExpandWildcardsLens :: Lens' CatIndicesOptions (Maybe (NonEmpty ExpandWildcards))
catoExpandWildcardsLens = lens catoExpandWildcards (\x y -> x {catoExpandWildcards = y})

catoHealthLens :: Lens' CatIndicesOptions (Maybe CatHealthFilter)
catoHealthLens = lens catoHealth (\x y -> x {catoHealth = y})

catoHelpLens :: Lens' CatIndicesOptions (Maybe Bool)
catoHelpLens = lens catoHelp (\x y -> x {catoHelp = y})

catoIncludeUnloadedSegmentsLens :: Lens' CatIndicesOptions (Maybe Bool)
catoIncludeUnloadedSegmentsLens = lens catoIncludeUnloadedSegments (\x y -> x {catoIncludeUnloadedSegments = y})

catoLocalLens :: Lens' CatIndicesOptions (Maybe Bool)
catoLocalLens = lens catoLocal (\x y -> x {catoLocal = y})

catoMasterTimeoutLens :: Lens' CatIndicesOptions (Maybe (TimeUnits, Word32))
catoMasterTimeoutLens = lens catoMasterTimeout (\x y -> x {catoMasterTimeout = y})

catoPriLens :: Lens' CatIndicesOptions (Maybe Bool)
catoPriLens = lens catoPri (\x y -> x {catoPri = y})

catoSortLens :: Lens' CatIndicesOptions (Maybe (NonEmpty CatSortSpec))
catoSortLens = lens catoSort (\x y -> x {catoSort = y})

catoVerboseLens :: Lens' CatIndicesOptions (Maybe Bool)
catoVerboseLens = lens catoVerbose (\x y -> x {catoVerbose = y})

-- | Render 'CatIndicesOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatIndicesOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catIndicesOptionsParams :: CatIndicesOptions -> [(Text, Maybe Text)]
catIndicesOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("bytes",) . Just . catBytesSizeText <$> catoBytes opts,
        ("h",) . Just . renderColumns <$> catoColumns opts,
        ("expand_wildcards",) . Just . renderExpandWildcards <$> catoExpandWildcards opts,
        ("health",) . Just . catHealthFilterText <$> catoHealth opts,
        ("help",) . Just . boolQP <$> catoHelp opts,
        ("include_unloaded_segments",) . Just . boolQP <$> catoIncludeUnloadedSegments opts,
        ("local",) . Just . boolQP <$> catoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> catoMasterTimeout opts,
        ("pri",) . Just . boolQP <$> catoPri opts,
        ("s",) . Just . renderSort <$> catoSort opts,
        ("v",) . Just . boolQP <$> catoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catIndicesColumnText . toList
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderSort = T.intercalate "," . map catSortSpecText . toList

-- | Structured row of @GET /_cat\/indices?format=json@. Every default
-- column documented by ES is typed; anything the server adds in future
-- (or that surfaces under non-default options) is preserved verbatim in
-- 'cirOther'.
--
-- All fields except 'cirIndex' are 'Maybe' because:
--
-- * the @h@ URI parameter lets the caller request a strict subset of
--   columns;
-- * ES omits some columns (notably @health@, @dataset@) on versions or
--   index flavors that don't track them.
data CatIndicesRow = CatIndicesRow
  { cirHealth :: Maybe CatIndexHealth,
    cirStatus :: Maybe CatIndexStatus,
    cirIndex :: IndexName,
    cirUuid :: Maybe Text,
    cirPrimaryShards :: Maybe Word32,
    cirReplicaCount :: Maybe Word32,
    cirDocsCount :: Maybe Int64,
    cirDocsDeleted :: Maybe Int64,
    -- | The @store.size@ column parsed into a magnitude\/unit pair. The
    -- magnitude is the integer part of what the server emits (cat
    -- normally returns whole numbers, but fractional values can appear
    -- when @bytes@ is not set and the humanised form rounds to e.g.
    -- @5.2kb@). The unit is the suffix; a bare number is reported as
    -- 'CatBytesBytes'.
    cirStoreSize :: Maybe (Bytes, CatBytesSize),
    cirPrimaryStoreSize :: Maybe (Bytes, CatBytesSize),
    -- | @dataset@ column — present for TSVS-backed data streams on
    -- ES 7.13+, absent on most indices.
    cirDataset :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors the @*Other@ pattern established by
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.ClusterStats.ClusterStatsIndices'.
    cirOther :: Value
  }
  deriving stock (Eq, Show)

cirHealthLens :: Lens' CatIndicesRow (Maybe CatIndexHealth)
cirHealthLens = lens cirHealth (\x y -> x {cirHealth = y})

cirStatusLens :: Lens' CatIndicesRow (Maybe CatIndexStatus)
cirStatusLens = lens cirStatus (\x y -> x {cirStatus = y})

cirIndexLens :: Lens' CatIndicesRow IndexName
cirIndexLens = lens cirIndex (\x y -> x {cirIndex = y})

cirUuidLens :: Lens' CatIndicesRow (Maybe Text)
cirUuidLens = lens cirUuid (\x y -> x {cirUuid = y})

cirPrimaryShardsLens :: Lens' CatIndicesRow (Maybe Word32)
cirPrimaryShardsLens = lens cirPrimaryShards (\x y -> x {cirPrimaryShards = y})

cirReplicaCountLens :: Lens' CatIndicesRow (Maybe Word32)
cirReplicaCountLens = lens cirReplicaCount (\x y -> x {cirReplicaCount = y})

cirDocsCountLens :: Lens' CatIndicesRow (Maybe Int64)
cirDocsCountLens = lens cirDocsCount (\x y -> x {cirDocsCount = y})

cirDocsDeletedLens :: Lens' CatIndicesRow (Maybe Int64)
cirDocsDeletedLens = lens cirDocsDeleted (\x y -> x {cirDocsDeleted = y})

cirStoreSizeLens :: Lens' CatIndicesRow (Maybe (Bytes, CatBytesSize))
cirStoreSizeLens = lens cirStoreSize (\x y -> x {cirStoreSize = y})

cirPrimaryStoreSizeLens :: Lens' CatIndicesRow (Maybe (Bytes, CatBytesSize))
cirPrimaryStoreSizeLens = lens cirPrimaryStoreSize (\x y -> x {cirPrimaryStoreSize = y})

cirDatasetLens :: Lens' CatIndicesRow (Maybe Text)
cirDatasetLens = lens cirDataset (\x y -> x {cirDataset = y})

cirOtherLens :: Lens' CatIndicesRow Value
cirOtherLens = lens cirOther (\x y -> x {cirOther = y})

instance FromJSON CatIndicesRow where
  parseJSON = withObject "CatIndicesRow" $ \o ->
    CatIndicesRow
      <$> (o .:? "health" >>= traverse parseHealth)
      <*> (o .:? "status" >>= traverse parseStatus)
      <*> o .: "index"
      <*> o .:? "uuid"
      <*> (o .:? "pri" >>= traverse parseWord32)
      <*> (o .:? "rep" >>= traverse parseWord32)
      <*> (o .:? "docs.count" >>= traverse parseInt64)
      <*> (o .:? "docs.deleted" >>= traverse parseInt64)
      <*> (o .:? "store.size" >>= traverse parseSize)
      <*> (o .:? "pri.store.size" >>= traverse parseSize)
      <*> o .:? "dataset"
      <*> pure (Object o)
    where
      parseHealth t = maybe (fail "invalid cat health") pure (catIndexHealthFromText t)
      parseStatus t = case catIndexStatusFromText t of
        Just s -> pure s
        Nothing -> fail ("invalid cat status: " <> T.unpack t)
      parseWord32 = parseAsString "Word32" parseReadText
      parseInt64 = parseAsString "Int64" parseReadText
      parseSize = parseAsString "store.size" parseCatSize

-- | Accept either a JSON string (the cat wire format — always used by
-- ES) or, defensively, a native JSON number (some OpenSearch builds
-- emit native numerics for some columns). The numeric path round-trips
-- through the supplied text parser: integer-valued 'Scientific's are
-- printed without a trailing @.0@ (so @42@ survives a round trip
-- through 'parseReadText' into 'Word32'\/'Int64'), while genuinely
-- fractional values keep their fractional text form.
parseAsString :: Text -> (Text -> Parser a) -> Value -> Parser a
parseAsString lbl f = go
  where
    go (String t) = f t
    go (Number n) = case floatingOrInteger n :: Either Double Integer of
      Right i -> f (showText i)
      Left d -> f (showText d)
    go v = typeMismatch (T.unpack lbl) v

-- | Convert a cat size pair (magnitude in the rendered unit, the unit
-- itself) into an actual byte count. Cat renders sizes in the unit
-- requested by the @bytes@ URI parameter (or a server-chosen
-- humanised unit when @bytes@ is unset), so the 'Bytes' component of
-- 'cirStoreSize' is /not/ directly comparable to a 'Bytes' produced by
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Units.gigabytes'
-- et al. Use this helper to normalise.
--
-- Both base-10 (@k@, @m@, @g@, ...) and base-2 (@kb@, @mb@, ...) units
-- are handled, matching the
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat.html#cat-bytes ES docs>.
catSizeInBytes :: (Bytes, CatBytesSize) -> Bytes
catSizeInBytes (Bytes n, unit) = Bytes (n * multiplier unit)
  where
    multiplier CatBytesBytes = 1
    multiplier CatBytesK = 1000
    multiplier CatBytesKb = 1024
    multiplier CatBytesM = 1000 * 1000
    multiplier CatBytesMb = 1024 * 1024
    multiplier CatBytesG = 1000 * 1000 * 1000
    multiplier CatBytesGb = 1024 * 1024 * 1024
    multiplier CatBytesT = 1000 * 1000 * 1000 * 1000
    multiplier CatBytesTb = 1024 * 1024 * 1024 * 1024
    multiplier CatBytesP = 1000 * 1000 * 1000 * 1000 * 1000
    multiplier CatBytesPb = 1024 * 1024 * 1024 * 1024 * 1024

-- | Tolerant parser for a @(magnitude, unit)@ pair as emitted by cat
-- (e.g. @"5kb"@, @"208b"@, @"208"@, @"5.2gb"@). Fractional magnitudes
-- are rounded to the nearest whole byte via the 'Bytes' newtype.
parseCatSize :: Text -> Parser (Bytes, CatBytesSize)
parseCatSize raw =
  case reads (T.unpack raw) :: [(Double, String)] of
    ((n, unitSuffix) : _) ->
      case catBytesSizeFromSuffix (T.pack unitSuffix) of
        Just unit -> pure (Bytes (round n), unit)
        Nothing ->
          fail ("unrecognised byte-size unit in " <> show raw)
    [] -> fail ("could not parse byte-size value " <> show raw)

-- =========================================================================
-- @_cat\/aliases@
-- =========================================================================
--
-- The @_cat\/aliases@ endpoint lists the cluster's index aliases. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-aliases.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-aliases/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including the
-- boolean @is_write_index@ — is rendered as a JSON string when
-- @format=json@ is set, with @"-"@ used as the cat sentinel for
-- \"not applicable\" (no write index). The parsers below tolerate
-- both the string form and a native JSON scalar, matching the
-- defensive parity established by 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/aliases@. Every documented column is enumerated; anything
-- else is captured verbatim by 'CatAliasColOther'.
data CatAliasesColumn
  = CatAliasColAlias
  | CatAliasColIndex
  | CatAliasColFilter
  | CatAliasColRoutingIndex
  | CatAliasColRoutingSearch
  | CatAliasColIsWriteIndex
  | CatAliasColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatAliasesColumn'. Used by
-- 'catAliasesOptionsParams' (for the @h@ parameter) and by
-- 'catAliasesSortSpecText' (for the @s@ parameter).
catAliasesColumnText :: CatAliasesColumn -> Text
catAliasesColumnText CatAliasColAlias = "alias"
catAliasesColumnText CatAliasColIndex = "index"
catAliasesColumnText CatAliasColFilter = "filter"
catAliasesColumnText CatAliasColRoutingIndex = "routing.index"
catAliasesColumnText CatAliasColRoutingSearch = "routing.search"
catAliasesColumnText CatAliasColIsWriteIndex = "is_write_index"
catAliasesColumnText (CatAliasColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/aliases@. Structurally identical to 'CatSortSpec' but tied
-- to 'CatAliasesColumn' so the indices and aliases column spaces can
-- evolve independently.
data CatAliasesSortSpec = CatAliasesSortSpec
  { catAliasesSortSpecColumn :: CatAliasesColumn,
    catAliasesSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatAliasesSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catAliasesSortSpecText :: CatAliasesSortSpec -> Text
catAliasesSortSpecText (CatAliasesSortSpec col mDir) =
  case mDir of
    Nothing -> catAliasesColumnText col
    Just dir -> catAliasesColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/aliases@. A subset of
-- 'CatIndicesOptions' — @_cat\/aliases@ has no byte-sized columns,
-- no health bucket, and no primary-shard toggle, so those fields are
-- absent. Every parameter documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-aliases.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-aliases/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatAliasesOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
data CatAliasesOptions = CatAliasesOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    caaColumns :: Maybe (NonEmpty CatAliasesColumn),
    -- | Wildcard expansion control, reused from
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards.ExpandWildcards'.
    caaExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | Return the help table instead of data. Informational only.
    caaHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    caaLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    caaMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    caaSort :: Maybe (NonEmpty CatAliasesSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    caaVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatAliasesOptions' with every parameter set to 'Nothing'. Combined
-- with @format=json@ always being added by 'catAliasesOptionsParams',
-- the resulting request is byte-identical (modulo the cleaner
-- @/_cat\/aliases?format=json@ URL) to a no-parameter call.
defaultCatAliasesOptions :: CatAliasesOptions
defaultCatAliasesOptions =
  CatAliasesOptions
    { caaColumns = Nothing,
      caaExpandWildcards = Nothing,
      caaHelp = Nothing,
      caaLocal = Nothing,
      caaMasterTimeout = Nothing,
      caaSort = Nothing,
      caaVerbose = Nothing
    }

caaColumnsLens :: Lens' CatAliasesOptions (Maybe (NonEmpty CatAliasesColumn))
caaColumnsLens = lens caaColumns (\x y -> x {caaColumns = y})

caaExpandWildcardsLens :: Lens' CatAliasesOptions (Maybe (NonEmpty ExpandWildcards))
caaExpandWildcardsLens = lens caaExpandWildcards (\x y -> x {caaExpandWildcards = y})

caaHelpLens :: Lens' CatAliasesOptions (Maybe Bool)
caaHelpLens = lens caaHelp (\x y -> x {caaHelp = y})

caaLocalLens :: Lens' CatAliasesOptions (Maybe Bool)
caaLocalLens = lens caaLocal (\x y -> x {caaLocal = y})

caaMasterTimeoutLens :: Lens' CatAliasesOptions (Maybe (TimeUnits, Word32))
caaMasterTimeoutLens = lens caaMasterTimeout (\x y -> x {caaMasterTimeout = y})

caaSortLens :: Lens' CatAliasesOptions (Maybe (NonEmpty CatAliasesSortSpec))
caaSortLens = lens caaSort (\x y -> x {caaSort = y})

caaVerboseLens :: Lens' CatAliasesOptions (Maybe Bool)
caaVerboseLens = lens caaVerbose (\x y -> x {caaVerbose = y})

-- | Render 'CatAliasesOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatAliasesOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catAliasesOptionsParams :: CatAliasesOptions -> [(Text, Maybe Text)]
catAliasesOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> caaColumns opts,
        ("expand_wildcards",) . Just . renderExpandWildcards <$> caaExpandWildcards opts,
        ("help",) . Just . boolQP <$> caaHelp opts,
        ("local",) . Just . boolQP <$> caaLocal opts,
        ("master_timeout",) . Just . renderDuration <$> caaMasterTimeout opts,
        ("s",) . Just . renderSort <$> caaSort opts,
        ("v",) . Just . boolQP <$> caaVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catAliasesColumnText . toList
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderSort = T.intercalate "," . map catAliasesSortSpecText . toList

-- | Structured row of @GET /_cat\/aliases?format=json@. The @alias@
-- and @index@ columns are always present and therefore strict; every
-- other documented column is 'Maybe' because the @h@ URI parameter
-- lets the caller request a strict subset, and because some columns
-- are omitted under cluster configurations that don't track them.
-- Anything the server adds in future (or that surfaces under
-- non-default options) is preserved verbatim in 'carOther'.
data CatAliasesRow = CatAliasesRow
  { carAlias :: IndexName,
    carIndex :: IndexName,
    -- | The @filter@ column. Cat emits @"*-*"@ when no filter is
    -- attached to the alias; that sentinel is preserved verbatim so
    -- callers can distinguish it from a real query body.
    carFilter :: Maybe Text,
    carRoutingIndex :: Maybe Text,
    carRoutingSearch :: Maybe Text,
    -- | The @is_write_index@ column. Cat emits @"-"@ when the value
    -- is not applicable (no write index); that sentinel is decoded
    -- as 'Nothing'. @"true"@\/@"false"@ (and, defensively, native
    -- JSON booleans emitted by some OpenSearch builds) decode to
    -- 'Just' 'True'\/'False'.
    carIsWriteIndex :: Maybe Bool,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther'.
    carOther :: Value
  }
  deriving stock (Eq, Show)

carAliasLens :: Lens' CatAliasesRow IndexName
carAliasLens = lens carAlias (\x y -> x {carAlias = y})

carIndexLens :: Lens' CatAliasesRow IndexName
carIndexLens = lens carIndex (\x y -> x {carIndex = y})

carFilterLens :: Lens' CatAliasesRow (Maybe Text)
carFilterLens = lens carFilter (\x y -> x {carFilter = y})

carRoutingIndexLens :: Lens' CatAliasesRow (Maybe Text)
carRoutingIndexLens = lens carRoutingIndex (\x y -> x {carRoutingIndex = y})

carRoutingSearchLens :: Lens' CatAliasesRow (Maybe Text)
carRoutingSearchLens = lens carRoutingSearch (\x y -> x {carRoutingSearch = y})

carIsWriteIndexLens :: Lens' CatAliasesRow (Maybe Bool)
carIsWriteIndexLens = lens carIsWriteIndex (\x y -> x {carIsWriteIndex = y})

carOtherLens :: Lens' CatAliasesRow Value
carOtherLens = lens carOther (\x y -> x {carOther = y})

-- | Parse the @is_write_index@ wire string. @"-"@ is the cat sentinel
-- for \"not applicable\" and decodes to 'Nothing'; @"true"@\/@"false"@
-- decode to 'Just'. Unknown strings fail the parser, matching the
-- defensive-strict precedent of 'catIndexHealthFromText' (a future
-- server-emitted value should surface as a parse failure rather than
-- a silent drop).
catAliasesIsWriteIndexFromText :: Text -> Maybe (Maybe Bool)
catAliasesIsWriteIndexFromText "-" = Just Nothing
catAliasesIsWriteIndexFromText "true" = Just (Just True)
catAliasesIsWriteIndexFromText "false" = Just (Just False)
catAliasesIsWriteIndexFromText _ = Nothing

-- | Inverse of 'catAliasesIsWriteIndexFromText', useful for golden
-- tests and round-trip assertions.
catAliasesIsWriteIndexToText :: Maybe Bool -> Text
catAliasesIsWriteIndexToText Nothing = "-"
catAliasesIsWriteIndexToText (Just True) = "true"
catAliasesIsWriteIndexToText (Just False) = "false"

instance FromJSON CatAliasesRow where
  parseJSON = withObject "CatAliasesRow" $ \o ->
    CatAliasesRow
      <$> o .: "alias"
      <*> o .: "index"
      <*> o .:? "filter"
      <*> o .:? "routing.index"
      <*> o .:? "routing.search"
      <*> (o .:? "is_write_index" >>= maybe (pure Nothing) parseIsWriteIndex)
      <*> pure (Object o)
    where
      -- Cat emits @is_write_index@ as a JSON string (@"-"@, @"true"@,
      -- @"false"@). Some OpenSearch builds emit a native JSON boolean
      -- instead; tolerate both so callers do not have to care which
      -- renderer the server picked (same defensive shape as the
      -- numeric-column path of 'CatIndicesRow').
      parseIsWriteIndex (Bool b) = pure (Just b)
      parseIsWriteIndex v = parseAsString "is_write_index" go v
      go t = case catAliasesIsWriteIndexFromText t of
        Just mb -> pure mb
        Nothing -> fail ("invalid cat is_write_index: " <> T.unpack t)

-- =========================================================================
-- @_cat\/allocation@
-- =========================================================================
--
-- The @_cat\/allocation@ endpoint lists the allocation of disk space for
-- indexes and the number of shards on each data node. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-allocation.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-allocation/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including
-- numerics — is rendered as a JSON string when @format=json@ is set,
-- with @"-1"@ used as the cat sentinel for the @shards.undesired@
-- column when the desired-balance allocator is not in use. The parsers
-- below tolerate both the string form and a native JSON scalar,
-- matching the defensive parity established by 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/allocation@. Every documented column is enumerated;
-- anything else is captured verbatim by 'CatAllocColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-allocation.html>
data CatAllocationColumn
  = CatAllocColShards
  | CatAllocColShardsUndesired
  | CatAllocColWriteLoadForecast
  | CatAllocColDiskIndicesForecast
  | CatAllocColDiskIndices
  | CatAllocColDiskUsed
  | CatAllocColDiskAvail
  | CatAllocColDiskTotal
  | CatAllocColDiskPercent
  | CatAllocColHost
  | CatAllocColIp
  | CatAllocColNode
  | CatAllocColNodeRole
  | CatAllocColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatAllocationColumn'. Used by
-- 'catAllocationOptionsParams' (for the @h@ parameter) and by
-- 'catAllocationSortSpecText' (for the @s@ parameter). Only the
-- canonical column names are enumerated here; cat also accepts a long
-- list of short aliases (e.g. @s@ for @shards@, @di@ for @disk.indices@,
-- @du@ for @disk.used@, @dp@ for @disk.percent@, @n@ for @node@, @r@
-- for @node.role@, and several others — see @GET /_cat\/allocation?help@
-- for the full alias table) which callers can pass verbatim via
-- 'CatAllocColOther'.
catAllocationColumnText :: CatAllocationColumn -> Text
catAllocationColumnText CatAllocColShards = "shards"
catAllocationColumnText CatAllocColShardsUndesired = "shards.undesired"
catAllocationColumnText CatAllocColWriteLoadForecast = "write_load.forecast"
catAllocationColumnText CatAllocColDiskIndicesForecast = "disk.indices.forecast"
catAllocationColumnText CatAllocColDiskIndices = "disk.indices"
catAllocationColumnText CatAllocColDiskUsed = "disk.used"
catAllocationColumnText CatAllocColDiskAvail = "disk.avail"
catAllocationColumnText CatAllocColDiskTotal = "disk.total"
catAllocationColumnText CatAllocColDiskPercent = "disk.percent"
catAllocationColumnText CatAllocColHost = "host"
catAllocationColumnText CatAllocColIp = "ip"
catAllocationColumnText CatAllocColNode = "node"
catAllocationColumnText CatAllocColNodeRole = "node.role"
catAllocationColumnText (CatAllocColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/allocation@. Structurally identical to 'CatSortSpec' but
-- tied to 'CatAllocationColumn' so the column spaces can evolve
-- independently.
data CatAllocationSortSpec = CatAllocationSortSpec
  { catAllocationSortSpecColumn :: CatAllocationColumn,
    catAllocationSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatAllocationSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catAllocationSortSpecText :: CatAllocationSortSpec -> Text
catAllocationSortSpecText (CatAllocationSortSpec col mDir) =
  case mDir of
    Nothing -> catAllocationColumnText col
    Just dir -> catAllocationColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/allocation@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-allocation.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-allocation/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatAllocationOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions' and 'CatAliasesOptions', the renderer below emits
-- @master_timeout@ for every backend (OS still accepts it as a
-- deprecated alias). A future bead may grow a per-backend override if
-- OS ever drops the alias.
data CatAllocationOptions = CatAllocationOptions
  { -- | Display byte sizes in the requested unit. Affects the rendering
    -- of @disk.indices@, @disk.used@, @disk.avail@, @disk.total@ and
    -- the forecast variants.
    caloBytes :: Maybe CatBytesSize,
    -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    caloColumns :: Maybe (NonEmpty CatAllocationColumn),
    -- | Wildcard expansion control, reused from
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards.ExpandWildcards'.
    caloExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | Return the help table instead of data. Informational only.
    caloHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    caloLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    caloMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    caloSort :: Maybe (NonEmpty CatAllocationSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    caloVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatAllocationOptions' with every parameter set to 'Nothing'.
-- Combined with @format=json@ always being added by
-- 'catAllocationOptionsParams', the resulting request is byte-identical
-- (modulo the cleaner @/_cat\/allocation?format=json@ URL) to a
-- no-parameter call.
defaultCatAllocationOptions :: CatAllocationOptions
defaultCatAllocationOptions =
  CatAllocationOptions
    { caloBytes = Nothing,
      caloColumns = Nothing,
      caloExpandWildcards = Nothing,
      caloHelp = Nothing,
      caloLocal = Nothing,
      caloMasterTimeout = Nothing,
      caloSort = Nothing,
      caloVerbose = Nothing
    }

caloBytesLens :: Lens' CatAllocationOptions (Maybe CatBytesSize)
caloBytesLens = lens caloBytes (\x y -> x {caloBytes = y})

caloColumnsLens :: Lens' CatAllocationOptions (Maybe (NonEmpty CatAllocationColumn))
caloColumnsLens = lens caloColumns (\x y -> x {caloColumns = y})

caloExpandWildcardsLens :: Lens' CatAllocationOptions (Maybe (NonEmpty ExpandWildcards))
caloExpandWildcardsLens = lens caloExpandWildcards (\x y -> x {caloExpandWildcards = y})

caloHelpLens :: Lens' CatAllocationOptions (Maybe Bool)
caloHelpLens = lens caloHelp (\x y -> x {caloHelp = y})

caloLocalLens :: Lens' CatAllocationOptions (Maybe Bool)
caloLocalLens = lens caloLocal (\x y -> x {caloLocal = y})

caloMasterTimeoutLens :: Lens' CatAllocationOptions (Maybe (TimeUnits, Word32))
caloMasterTimeoutLens = lens caloMasterTimeout (\x y -> x {caloMasterTimeout = y})

caloSortLens :: Lens' CatAllocationOptions (Maybe (NonEmpty CatAllocationSortSpec))
caloSortLens = lens caloSort (\x y -> x {caloSort = y})

caloVerboseLens :: Lens' CatAllocationOptions (Maybe Bool)
caloVerboseLens = lens caloVerbose (\x y -> x {caloVerbose = y})

-- | Render 'CatAllocationOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatAllocationOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catAllocationOptionsParams :: CatAllocationOptions -> [(Text, Maybe Text)]
catAllocationOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("bytes",) . Just . catBytesSizeText <$> caloBytes opts,
        ("h",) . Just . renderColumns <$> caloColumns opts,
        ("expand_wildcards",) . Just . renderExpandWildcards <$> caloExpandWildcards opts,
        ("help",) . Just . boolQP <$> caloHelp opts,
        ("local",) . Just . boolQP <$> caloLocal opts,
        ("master_timeout",) . Just . renderDuration <$> caloMasterTimeout opts,
        ("s",) . Just . renderSort <$> caloSort opts,
        ("v",) . Just . boolQP <$> caloVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catAllocationColumnText . toList
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderSort = T.intercalate "," . map catAllocationSortSpecText . toList

-- | The @shards.undesired@ column of @_cat\/allocation@. ES emits the
-- sentinel @"-1"@ when the desired-balance allocator is /not/ in use
-- (the column is meaningless in that case); a non-negative integer
-- otherwise. The sentinel is preserved distinctly via
-- 'CatShardsUndesiredNotApplicable' so callers can tell the two cases
-- apart without inspecting the raw text. Mirrors the
-- 'catAliasesIsWriteIndexFromText' precedent.
data CatShardsUndesired
  = CatShardsUndesiredCount Word32
  | CatShardsUndesiredNotApplicable
  deriving stock (Eq, Show)

-- | Parse a 'CatShardsUndesired' from its wire string. @"-1"@ maps to
-- 'CatShardsUndesiredNotApplicable'; any other non-negative integer
-- maps to 'CatShardsUndesiredCount'. Returns 'Nothing' on negative
-- values (other than the @-1@ sentinel) or non-numeric input, matching
-- the defensive-strict convention of 'catIndexHealthFromText'.
catShardsUndesiredFromText :: Text -> Maybe CatShardsUndesired
catShardsUndesiredFromText "-1" = Just CatShardsUndesiredNotApplicable
catShardsUndesiredFromText t =
  case readMay (T.unpack t) :: Maybe Integer of
    Just n
      | n >= 0 && n <= fromIntegral (maxBound :: Word32) ->
          Just (CatShardsUndesiredCount (fromIntegral n))
      | otherwise -> Nothing
    Nothing -> Nothing

-- | Inverse of 'catShardsUndesiredFromText', useful for golden tests
-- and round-trip assertions.
catShardsUndesiredToText :: CatShardsUndesired -> Text
catShardsUndesiredToText CatShardsUndesiredNotApplicable = "-1"
catShardsUndesiredToText (CatShardsUndesiredCount n) = showText n

-- | Structured row of @GET /_cat\/allocation?format=json@. Every
-- default column documented by ES is typed; anything the server adds
-- in future (or that surfaces under non-default options) is preserved
-- verbatim in 'calrOther'.
--
-- All fields except 'calrNode' are 'Maybe' because:
--
-- * the @h@ URI parameter lets the caller request a strict subset of
--   columns;
-- * OS omits the ES-only forecast\/undesired\/node-role columns;
-- * the @UNASSIGNED@ pseudo-node row that ES emits for unassigned
--   shards leaves the disk columns as @null@.
data CatAllocationRow = CatAllocationRow
  { -- | @shards@ — number of primary and replica shards assigned to the
    -- node.
    calrShards :: Maybe Word32,
    -- | @shards.undesired@ — the @-1@ sentinel is decoded distinctly.
    calrShardsUndesired :: Maybe CatShardsUndesired,
    -- | @write_load.forecast@ — a plain 'Double' (the wire form is a
    -- stringified decimal, e.g. @"0.0"@). ES-only; absent on OS.
    calrWriteLoadForecast :: Maybe Double,
    -- | @disk.indices.forecast@ — byte-size pair. ES-only.
    calrDiskIndicesForecast :: Maybe (Bytes, CatBytesSize),
    -- | @disk.indices@ — byte-size pair. ES docs note this
    -- double-counts hard-linked files (shrink\/split\/clone).
    calrDiskIndices :: Maybe (Bytes, CatBytesSize),
    -- | @disk.used@ — byte-size pair, total disk in use on the node.
    calrDiskUsed :: Maybe (Bytes, CatBytesSize),
    -- | @disk.avail@ — byte-size pair, free disk space.
    calrDiskAvail :: Maybe (Bytes, CatBytesSize),
    -- | @disk.total@ — byte-size pair, total disk capacity.
    calrDiskTotal :: Maybe (Bytes, CatBytesSize),
    -- | @disk.percent@ — integer percentage @0..100@ (@disk.used\/disk.total@).
    calrDiskPercent :: Maybe Word32,
    -- | @host@ — network host of the node.
    calrHost :: Maybe Text,
    -- | @ip@ — IP address (and historically port) of the node.
    calrIp :: Maybe Text,
    -- | @node@ — the node name (always present, the only strict field).
    calrNode :: Text,
    -- | @node.role@ — compact role string (e.g. @"himrst"@). ES-only on
    -- the wire; absent on OS.
    calrNodeRole :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'carOther'.
    calrOther :: Value
  }
  deriving stock (Eq, Show)

calrShardsLens :: Lens' CatAllocationRow (Maybe Word32)
calrShardsLens = lens calrShards (\x y -> x {calrShards = y})

calrShardsUndesiredLens :: Lens' CatAllocationRow (Maybe CatShardsUndesired)
calrShardsUndesiredLens = lens calrShardsUndesired (\x y -> x {calrShardsUndesired = y})

calrWriteLoadForecastLens :: Lens' CatAllocationRow (Maybe Double)
calrWriteLoadForecastLens = lens calrWriteLoadForecast (\x y -> x {calrWriteLoadForecast = y})

calrDiskIndicesForecastLens :: Lens' CatAllocationRow (Maybe (Bytes, CatBytesSize))
calrDiskIndicesForecastLens = lens calrDiskIndicesForecast (\x y -> x {calrDiskIndicesForecast = y})

calrDiskIndicesLens :: Lens' CatAllocationRow (Maybe (Bytes, CatBytesSize))
calrDiskIndicesLens = lens calrDiskIndices (\x y -> x {calrDiskIndices = y})

calrDiskUsedLens :: Lens' CatAllocationRow (Maybe (Bytes, CatBytesSize))
calrDiskUsedLens = lens calrDiskUsed (\x y -> x {calrDiskUsed = y})

calrDiskAvailLens :: Lens' CatAllocationRow (Maybe (Bytes, CatBytesSize))
calrDiskAvailLens = lens calrDiskAvail (\x y -> x {calrDiskAvail = y})

calrDiskTotalLens :: Lens' CatAllocationRow (Maybe (Bytes, CatBytesSize))
calrDiskTotalLens = lens calrDiskTotal (\x y -> x {calrDiskTotal = y})

calrDiskPercentLens :: Lens' CatAllocationRow (Maybe Word32)
calrDiskPercentLens = lens calrDiskPercent (\x y -> x {calrDiskPercent = y})

calrHostLens :: Lens' CatAllocationRow (Maybe Text)
calrHostLens = lens calrHost (\x y -> x {calrHost = y})

calrIpLens :: Lens' CatAllocationRow (Maybe Text)
calrIpLens = lens calrIp (\x y -> x {calrIp = y})

calrNodeLens :: Lens' CatAllocationRow Text
calrNodeLens = lens calrNode (\x y -> x {calrNode = y})

calrNodeRoleLens :: Lens' CatAllocationRow (Maybe Text)
calrNodeRoleLens = lens calrNodeRole (\x y -> x {calrNodeRole = y})

calrOtherLens :: Lens' CatAllocationRow Value
calrOtherLens = lens calrOther (\x y -> x {calrOther = y})

instance FromJSON CatAllocationRow where
  parseJSON = withObject "CatAllocationRow" $ \o ->
    CatAllocationRow
      <$> (o .:? "shards" >>= traverse parseWord32)
      <*> (o .:? "shards.undesired" >>= traverse parseShardsUndesired)
      <*> (o .:? "write_load.forecast" >>= traverse parseDouble)
      <*> (o .:? "disk.indices.forecast" >>= traverse parseSize)
      <*> (o .:? "disk.indices" >>= traverse parseSize)
      <*> (o .:? "disk.used" >>= traverse parseSize)
      <*> (o .:? "disk.avail" >>= traverse parseSize)
      <*> (o .:? "disk.total" >>= traverse parseSize)
      <*> (o .:? "disk.percent" >>= traverse parseWord32)
      <*> o .:? "host"
      <*> o .:? "ip"
      <*> o .: "node"
      <*> o .:? "node.role"
      <*> pure (Object o)
    where
      parseWord32 = parseAsString "Word32" parseReadText
      parseDouble = parseAsString "Double" parseReadText
      parseSize = parseAsString "disk size" parseCatSize
      parseShardsUndesired = parseAsString "shards.undesired" goShardsUndesired
      goShardsUndesired t =
        case catShardsUndesiredFromText t of
          Just x -> pure x
          Nothing -> fail ("invalid cat shards.undesired: " <> T.unpack t)
