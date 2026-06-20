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
  ( -- * URI parameters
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

    -- * URI parameter types
    CatBytesSize (..),
    CatHealthFilter (..),
    CatIndicesColumn (..),
    CatSortSpec (..),
    CatSortDirection (..),

    -- * Response row
    CatIndicesRow (..),
    CatIndexHealth (..),
    CatIndexStatus (..),
    catIndexHealthText,
    catIndexStatusText,
    catSizeInBytes,

    -- ** Response optics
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
import Database.Bloodhound.Internal.Utils.Imports (parseReadText, showText)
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
