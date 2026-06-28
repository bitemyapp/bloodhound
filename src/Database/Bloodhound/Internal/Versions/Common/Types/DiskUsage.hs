{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.DiskUsage
-- License : BSD-style (see the file LICENSE)
--
-- Types for the @POST \/{target}/_disk_usage@ endpoint, shared by
-- Elasticsearch (7.x\/8.x\/9.x). This is an ES feature (core since
-- 7.15, technical preview); OpenSearch does not implement it, so calls
-- against an OpenSearch cluster will fail at runtime — the types are
-- still hosted under @Common@ to match the project's SLM\/Validate
-- precedent. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-disk-usage.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.DiskUsage
  ( -- * Response types
    DiskUsageResponse (..),
    DiskUsageIndex (..),
    DiskUsageFieldBreakdown (..),
    DiskUsageInvertedIndex (..),

    -- * URI parameters
    DiskUsageOptions (..),
    defaultDiskUsageOptions,
    diskUsageOptionsParams,

    -- * Optics
    durShardsLens,
    durIndicesLens,
    duiStoreSizeLens,
    duiStoreSizeInBytesLens,
    duiAllFieldsLens,
    duiFieldsLens,
    dufbTotalLens,
    dufbTotalInBytesLens,
    dufbInvertedIndexLens,
    dufbStoredFieldsLens,
    dufbStoredFieldsInBytesLens,
    dufbDocValuesLens,
    dufbDocValuesInBytesLens,
    dufbPointsLens,
    dufbPointsInBytesLens,
    dufbNormsLens,
    dufbNormsInBytesLens,
    dufbTermVectorsLens,
    dufbTermVectorsInBytesLens,
    duiiTotalLens,
    duiiTotalInBytesLens,
    duoRunExpensiveTasksLens,
    duoFlushLens,
    duoAllowNoIndicesLens,
    duoExpandWildcardsLens,
    duoIgnoreUnavailableLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
  ( ShardResult,
  )

-- | Top-level response of @POST \/{target}/_disk_usage@. The response
-- is an object with a @_shards@ summary plus one top-level key per
-- concrete index that was analysed; because index names are not
-- statically known, the per-index payload is collected into a 'KeyMap'.
data DiskUsageResponse = DiskUsageResponse
  { -- | Shard-level execution summary (the canonical @_shards@ envelope).
    durShards :: ShardResult,
    -- | One entry per analysed index, keyed by index name. Built by
    -- collecting every top-level key other than @_shards@; a literal
    -- index named @_shards@ would therefore be silently dropped, but
    -- ES forbids such names so this is impossible in practice.
    durIndices :: KeyMap DiskUsageIndex
  }
  deriving stock (Eq, Show)

instance FromJSON DiskUsageResponse where
  parseJSON = withObject "DiskUsageResponse" $ \o -> do
    shards <- o .: "_shards"
    -- Everything except @_shards@ is the per-index payload.
    indices <- traverse parseJSON (KM.delete "_shards" o)
    pure $ DiskUsageResponse shards indices

instance ToJSON DiskUsageResponse where
  toJSON DiskUsageResponse {..} =
    Object $ KM.insert "_shards" (toJSON durShards) (toJSON <$> durIndices)

-- | The per-index payload: human-readable and byte-precise store sizes,
-- an @all_fields@ aggregate breakdown, and a @fields@ map of per-field
-- breakdowns.
data DiskUsageIndex = DiskUsageIndex
  { -- | @store_size@ — human-readable store size of the analysed shards.
    duiStoreSize :: Maybe Text,
    -- | @store_size_in_bytes@ — byte-precise store size.
    duiStoreSizeInBytes :: Maybe Int,
    -- | @all_fields@ — aggregate breakdown across every field.
    duiAllFields :: Maybe DiskUsageFieldBreakdown,
    -- | @fields@ — per-field breakdowns, keyed by field name (which may
    -- include a multi-field suffix such as @message.keyword@).
    duiFields :: Maybe (KeyMap DiskUsageFieldBreakdown)
  }
  deriving stock (Eq, Show)

instance FromJSON DiskUsageIndex where
  parseJSON = withObject "DiskUsageIndex" $ \o ->
    DiskUsageIndex
      <$> o .:? "store_size"
      <*> o .:? "store_size_in_bytes"
      <*> o .:? "all_fields"
      <*> o .:? "fields"

instance ToJSON DiskUsageIndex where
  toJSON DiskUsageIndex {..} =
    object $
      catMaybes
        [ ("store_size" .=) <$> duiStoreSize,
          ("store_size_in_bytes" .=) <$> duiStoreSizeInBytes,
          ("all_fields" .=) <$> duiAllFields,
          ("fields" .=) <$> duiFields
        ]

-- | Breakdown of the disk usage of a single field (or the
-- @all_fields@ aggregate). Each structural component (@stored_fields@,
-- @doc_values@, @points@, @norms@, @term_vectors@) is reported as a
-- human-readable size plus a byte count; @inverted_index@ additionally
-- nests its own @{total, total_in_bytes}@ object. All fields are
-- 'Maybe' because the server omits a component when the field does not
-- use that structure (e.g. @doc_values@ is absent for @keyword@
-- fields).
data DiskUsageFieldBreakdown = DiskUsageFieldBreakdown
  { dufbTotal :: Maybe Text,
    dufbTotalInBytes :: Maybe Int,
    dufbInvertedIndex :: Maybe DiskUsageInvertedIndex,
    dufbStoredFields :: Maybe Text,
    dufbStoredFieldsInBytes :: Maybe Int,
    dufbDocValues :: Maybe Text,
    dufbDocValuesInBytes :: Maybe Int,
    dufbPoints :: Maybe Text,
    dufbPointsInBytes :: Maybe Int,
    dufbNorms :: Maybe Text,
    dufbNormsInBytes :: Maybe Int,
    dufbTermVectors :: Maybe Text,
    dufbTermVectorsInBytes :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON DiskUsageFieldBreakdown where
  parseJSON = withObject "DiskUsageFieldBreakdown" $ \o ->
    DiskUsageFieldBreakdown
      <$> o .:? "total"
      <*> o .:? "total_in_bytes"
      <*> o .:? "inverted_index"
      <*> o .:? "stored_fields"
      <*> o .:? "stored_fields_in_bytes"
      <*> o .:? "doc_values"
      <*> o .:? "doc_values_in_bytes"
      <*> o .:? "points"
      <*> o .:? "points_in_bytes"
      <*> o .:? "norms"
      <*> o .:? "norms_in_bytes"
      <*> o .:? "term_vectors"
      <*> o .:? "term_vectors_in_bytes"

instance ToJSON DiskUsageFieldBreakdown where
  toJSON DiskUsageFieldBreakdown {..} =
    object $
      catMaybes
        [ ("total" .=) <$> dufbTotal,
          ("total_in_bytes" .=) <$> dufbTotalInBytes,
          ("inverted_index" .=) <$> dufbInvertedIndex,
          ("stored_fields" .=) <$> dufbStoredFields,
          ("stored_fields_in_bytes" .=) <$> dufbStoredFieldsInBytes,
          ("doc_values" .=) <$> dufbDocValues,
          ("doc_values_in_bytes" .=) <$> dufbDocValuesInBytes,
          ("points" .=) <$> dufbPoints,
          ("points_in_bytes" .=) <$> dufbPointsInBytes,
          ("norms" .=) <$> dufbNorms,
          ("norms_in_bytes" .=) <$> dufbNormsInBytes,
          ("term_vectors" .=) <$> dufbTermVectors,
          ("term_vectors_in_bytes" .=) <$> dufbTermVectorsInBytes
        ]

-- | The nested @inverted_index@ object inside a
-- 'DiskUsageFieldBreakdown': its own human-readable and byte-precise
-- totals.
data DiskUsageInvertedIndex = DiskUsageInvertedIndex
  { duiiTotal :: Maybe Text,
    duiiTotalInBytes :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON DiskUsageInvertedIndex where
  parseJSON = withObject "DiskUsageInvertedIndex" $ \o ->
    DiskUsageInvertedIndex
      <$> o .:? "total"
      <*> o .:? "total_in_bytes"

instance ToJSON DiskUsageInvertedIndex where
  toJSON DiskUsageInvertedIndex {..} =
    object $
      catMaybes
        [ ("total" .=) <$> duiiTotal,
          ("total_in_bytes" .=) <$> duiiTotalInBytes
        ]

-- Lenses for DiskUsageResponse

durShardsLens :: Lens' DiskUsageResponse ShardResult
durShardsLens = lens durShards (\x y -> x {durShards = y})

durIndicesLens :: Lens' DiskUsageResponse (KeyMap DiskUsageIndex)
durIndicesLens = lens durIndices (\x y -> x {durIndices = y})

-- Lenses for DiskUsageIndex

duiStoreSizeLens :: Lens' DiskUsageIndex (Maybe Text)
duiStoreSizeLens = lens duiStoreSize (\x y -> x {duiStoreSize = y})

duiStoreSizeInBytesLens :: Lens' DiskUsageIndex (Maybe Int)
duiStoreSizeInBytesLens =
  lens duiStoreSizeInBytes (\x y -> x {duiStoreSizeInBytes = y})

duiAllFieldsLens :: Lens' DiskUsageIndex (Maybe DiskUsageFieldBreakdown)
duiAllFieldsLens = lens duiAllFields (\x y -> x {duiAllFields = y})

duiFieldsLens ::
  Lens' DiskUsageIndex (Maybe (KeyMap DiskUsageFieldBreakdown))
duiFieldsLens = lens duiFields (\x y -> x {duiFields = y})

-- Lenses for DiskUsageFieldBreakdown

dufbTotalLens :: Lens' DiskUsageFieldBreakdown (Maybe Text)
dufbTotalLens = lens dufbTotal (\x y -> x {dufbTotal = y})

dufbTotalInBytesLens :: Lens' DiskUsageFieldBreakdown (Maybe Int)
dufbTotalInBytesLens = lens dufbTotalInBytes (\x y -> x {dufbTotalInBytes = y})

dufbInvertedIndexLens ::
  Lens' DiskUsageFieldBreakdown (Maybe DiskUsageInvertedIndex)
dufbInvertedIndexLens =
  lens dufbInvertedIndex (\x y -> x {dufbInvertedIndex = y})

dufbStoredFieldsLens :: Lens' DiskUsageFieldBreakdown (Maybe Text)
dufbStoredFieldsLens = lens dufbStoredFields (\x y -> x {dufbStoredFields = y})

dufbStoredFieldsInBytesLens :: Lens' DiskUsageFieldBreakdown (Maybe Int)
dufbStoredFieldsInBytesLens =
  lens dufbStoredFieldsInBytes (\x y -> x {dufbStoredFieldsInBytes = y})

dufbDocValuesLens :: Lens' DiskUsageFieldBreakdown (Maybe Text)
dufbDocValuesLens = lens dufbDocValues (\x y -> x {dufbDocValues = y})

dufbDocValuesInBytesLens :: Lens' DiskUsageFieldBreakdown (Maybe Int)
dufbDocValuesInBytesLens =
  lens dufbDocValuesInBytes (\x y -> x {dufbDocValuesInBytes = y})

dufbPointsLens :: Lens' DiskUsageFieldBreakdown (Maybe Text)
dufbPointsLens = lens dufbPoints (\x y -> x {dufbPoints = y})

dufbPointsInBytesLens :: Lens' DiskUsageFieldBreakdown (Maybe Int)
dufbPointsInBytesLens =
  lens dufbPointsInBytes (\x y -> x {dufbPointsInBytes = y})

dufbNormsLens :: Lens' DiskUsageFieldBreakdown (Maybe Text)
dufbNormsLens = lens dufbNorms (\x y -> x {dufbNorms = y})

dufbNormsInBytesLens :: Lens' DiskUsageFieldBreakdown (Maybe Int)
dufbNormsInBytesLens = lens dufbNormsInBytes (\x y -> x {dufbNormsInBytes = y})

dufbTermVectorsLens :: Lens' DiskUsageFieldBreakdown (Maybe Text)
dufbTermVectorsLens = lens dufbTermVectors (\x y -> x {dufbTermVectors = y})

dufbTermVectorsInBytesLens :: Lens' DiskUsageFieldBreakdown (Maybe Int)
dufbTermVectorsInBytesLens =
  lens dufbTermVectorsInBytes (\x y -> x {dufbTermVectorsInBytes = y})

-- Lenses for DiskUsageInvertedIndex

duiiTotalLens :: Lens' DiskUsageInvertedIndex (Maybe Text)
duiiTotalLens = lens duiiTotal (\x y -> x {duiiTotal = y})

duiiTotalInBytesLens :: Lens' DiskUsageInvertedIndex (Maybe Int)
duiiTotalInBytesLens = lens duiiTotalInBytes (\x y -> x {duiiTotalInBytes = y})

-- | URI parameters accepted by @POST \/{target}/_disk_usage@. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-disk-usage.html>.
--
-- Note that @run_expensive_tasks@ is /required/ by the API (the call is
-- rejected without @run_expensive_tasks=true@); it is therefore a plain
-- 'Bool' rather than 'Maybe', and 'defaultDiskUsageOptions' sets it to
-- @True@ so that the parameterless 'diskUsage' works out of the box.
--
-- Although the ES 7.17 docs list @wait_for_active_shards@ for this
-- endpoint, ES 7.17.25 actually rejects it with @400 contains
-- unrecognized parameter: [wait_for_active_shards]@, so it is /not/
-- modelled here. The remaining parameters — @flush@,
-- @ignore_unavailable@, @allow_no_indices@ and @expand_wildcards@ —
-- were live-verified accepted against ES 7.17.25.
data DiskUsageOptions = DiskUsageOptions
  { -- | @run_expensive_tasks@ (required) — must be @True@ for the API
    -- to perform the analysis. Defaults to @True@ in
    -- 'defaultDiskUsageOptions'.
    duoRunExpensiveTasks :: Bool,
    -- | @flush@ — perform a flush before analysis. Defaults to @True@
    -- on the server when omitted.
    duoFlush :: Maybe Bool,
    -- | @ignore_unavailable@ — error on missing\/closed indices.
    duoIgnoreUnavailable :: Maybe Bool,
    -- | @allow_no_indices@ — short-circuit if no concrete index matches.
    duoAllowNoIndices :: Maybe Bool,
    -- | @expand_wildcards@ — wildcard-pattern expansion policy.
    duoExpandWildcards :: Maybe (NonEmpty ExpandWildcards)
  }
  deriving stock (Eq, Show)

-- | 'DiskUsageOptions' with @run_expensive_tasks@ set to @True@ and
-- every other parameter @Nothing@. Unlike most @default*Options@ in
-- this module, this /does/ emit a query string
-- (@?run_expensive_tasks=true@) because the parameter is required by
-- the API.
defaultDiskUsageOptions :: DiskUsageOptions
defaultDiskUsageOptions =
  DiskUsageOptions
    { duoRunExpensiveTasks = True,
      duoFlush = Nothing,
      duoIgnoreUnavailable = Nothing,
      duoAllowNoIndices = Nothing,
      duoExpandWildcards = Nothing
    }

-- | Render a 'DiskUsageOptions' record as a @(key, value)@ list
-- suitable for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'.
-- 'Nothing' fields are omitted, but @run_expensive_tasks@ is always
-- rendered (it is required).
diskUsageOptionsParams :: DiskUsageOptions -> [(Text, Maybe Text)]
diskUsageOptionsParams DiskUsageOptions {..} =
  ("run_expensive_tasks", Just (boolText duoRunExpensiveTasks))
    : catMaybes
      [ ("flush",) . Just . boolText <$> duoFlush,
        ("ignore_unavailable",) . Just . boolText <$> duoIgnoreUnavailable,
        ("allow_no_indices",) . Just . boolText <$> duoAllowNoIndices,
        ("expand_wildcards",) . Just . renderExpandWildcards <$> duoExpandWildcards
      ]
  where
    boolText True = "true"
    boolText False = "false"
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList

-- Lenses for DiskUsageOptions

duoRunExpensiveTasksLens :: Lens' DiskUsageOptions Bool
duoRunExpensiveTasksLens =
  lens duoRunExpensiveTasks (\x y -> x {duoRunExpensiveTasks = y})

duoFlushLens :: Lens' DiskUsageOptions (Maybe Bool)
duoFlushLens = lens duoFlush (\x y -> x {duoFlush = y})

duoIgnoreUnavailableLens :: Lens' DiskUsageOptions (Maybe Bool)
duoIgnoreUnavailableLens =
  lens duoIgnoreUnavailable (\x y -> x {duoIgnoreUnavailable = y})

duoAllowNoIndicesLens :: Lens' DiskUsageOptions (Maybe Bool)
duoAllowNoIndicesLens =
  lens duoAllowNoIndices (\x y -> x {duoAllowNoIndices = y})

duoExpandWildcardsLens ::
  Lens' DiskUsageOptions (Maybe (NonEmpty ExpandWildcards))
duoExpandWildcardsLens =
  lens duoExpandWildcards (\x y -> x {duoExpandWildcards = y})
