{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.FieldUsageStats
-- License : BSD-style (see the file LICENSE)
--
-- Types for the @GET \/{index}/_field_usage_stats@ endpoint. This is an
-- ES feature (technical preview); OpenSearch does not implement it, so
-- calls against an OpenSearch cluster will fail at runtime — the types
-- are still hosted under @Common@ to match the project's SLM\/Validate
-- precedent. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/field-usage-stats.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.FieldUsageStats
  ( -- * Response types
    FieldUsageStatsResponse (..),
    FieldUsageStatsIndex (..),
    FieldUsageShard (..),
    FieldUsageRouting (..),
    FieldUsageStats (..),
    FieldUsageBreakdown (..),
    FieldUsageInvertedIndex (..),

    -- * URI parameters
    FieldUsageStatsOptions (..),
    defaultFieldUsageStatsOptions,
    fieldUsageStatsOptionsParams,

    -- * Optics
    fusrShardsLens,
    fusrIndicesLens,
    fusiShardsLens,
    fusTrackingIdLens,
    fusTrackingStartedAtMillisLens,
    fusRoutingLens,
    fusStatsLens,
    furStateLens,
    furPrimaryLens,
    furNodeLens,
    furRelocatingNodeLens,
    fustatAllFieldsLens,
    fustatFieldsLens,
    fubAnyLens,
    fubInvertedIndexLens,
    fubStoredFieldsLens,
    fubDocValuesLens,
    fubPointsLens,
    fubNormsLens,
    fubTermVectorsLens,
    fuiiTermsLens,
    fuiiPostingsLens,
    fuiiProximityLens,
    fuiiPositionsLens,
    fuiiTermFrequenciesLens,
    fuiiOffsetsLens,
    fuiiPayloadsLens,
    fusoIgnoreUnavailableLens,
    fusoAllowNoIndicesLens,
    fusoExpandWildcardsLens,
    fusoFieldsLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.Aeson.KeyMap as KM
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
  ( ShardResult,
  )

-- | Top-level response of @GET \/{index}/_field_usage_stats@. As with
-- the disk-usage response, the payload is an object with a @_shards@
-- summary plus one top-level key per index, collected into a 'KeyMap'.
data FieldUsageStatsResponse = FieldUsageStatsResponse
  { fusrShards :: ShardResult,
    -- | One entry per index, keyed by index name. Built by collecting
    -- every top-level key other than @_shards@; a literal index named
    -- @_shards@ would therefore be silently dropped, but ES forbids
    -- such names so this is impossible in practice.
    fusrIndices :: KeyMap FieldUsageStatsIndex
  }
  deriving stock (Eq, Show)

instance FromJSON FieldUsageStatsResponse where
  parseJSON = withObject "FieldUsageStatsResponse" $ \o -> do
    shards <- o .: "_shards"
    indices <- traverse parseJSON (KM.delete "_shards" o)
    pure $ FieldUsageStatsResponse shards indices

instance ToJSON FieldUsageStatsResponse where
  toJSON FieldUsageStatsResponse {..} =
    Object $ KM.insert "_shards" (toJSON fusrShards) (toJSON <$> fusrIndices)

-- | Per-index payload: a @shards@ array of 'FieldUsageShard'.
newtype FieldUsageStatsIndex = FieldUsageStatsIndex
  { fusiShards :: [FieldUsageShard]
  }
  deriving stock (Eq, Show)

instance FromJSON FieldUsageStatsIndex where
  parseJSON = withObject "FieldUsageStatsIndex" $ \o ->
    FieldUsageStatsIndex
      <$> o
        .:? "shards"
        .!= []

instance ToJSON FieldUsageStatsIndex where
  toJSON (FieldUsageStatsIndex shards) =
    object ["shards" .= shards]

-- | One shard entry within the @shards@ array. Carries the tracking
-- id, the tracking start time, the shard routing, and the aggregate
-- field-usage @stats@.
data FieldUsageShard = FieldUsageShard
  { fusTrackingId :: Maybe Text,
    fusTrackingStartedAtMillis :: Maybe Int,
    fusRouting :: Maybe FieldUsageRouting,
    fusStats :: Maybe FieldUsageStats
  }
  deriving stock (Eq, Show)

instance FromJSON FieldUsageShard where
  parseJSON = withObject "FieldUsageShard" $ \o ->
    FieldUsageShard
      <$> o .:? "tracking_id"
      <*> o .:? "tracking_started_at_millis"
      <*> o .:? "routing"
      <*> o .:? "stats"

instance ToJSON FieldUsageShard where
  toJSON FieldUsageShard {..} =
    object $
      catMaybes
        [ ("tracking_id" .=) <$> fusTrackingId,
          ("tracking_started_at_millis" .=) <$> fusTrackingStartedAtMillis,
          ("routing" .=) <$> fusRouting,
          ("stats" .=) <$> fusStats
        ]

-- | The @routing@ object: shard placement metadata.
data FieldUsageRouting = FieldUsageRouting
  { furState :: Maybe Text,
    furPrimary :: Maybe Bool,
    furNode :: Maybe Text,
    furRelocatingNode :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON FieldUsageRouting where
  parseJSON = withObject "FieldUsageRouting" $ \o ->
    FieldUsageRouting
      <$> o .:? "state"
      <*> o .:? "primary"
      <*> o .:? "node"
      <*> o .:? "relocating_node"

instance ToJSON FieldUsageRouting where
  toJSON FieldUsageRouting {..} =
    object $
      catMaybes
        [ ("state" .=) <$> furState,
          ("primary" .=) <$> furPrimary,
          ("node" .=) <$> furNode,
          ("relocating_node" .=) <$> furRelocatingNode
        ]

-- | The @stats@ object: an @all_fields@ aggregate breakdown plus a
-- per-field map.
data FieldUsageStats = FieldUsageStats
  { fustatAllFields :: Maybe FieldUsageBreakdown,
    fustatFields :: Maybe (KeyMap FieldUsageBreakdown)
  }
  deriving stock (Eq, Show)

instance FromJSON FieldUsageStats where
  parseJSON = withObject "FieldUsageStats" $ \o ->
    FieldUsageStats
      <$> o .:? "all_fields"
      <*> o .:? "fields"

instance ToJSON FieldUsageStats where
  toJSON FieldUsageStats {..} =
    object $
      catMaybes
        [ ("all_fields" .=) <$> fustatAllFields,
          ("fields" .=) <$> fustatFields
        ]

-- | Per-field (or @all_fields@) usage breakdown. @any@ counts any kind
-- of use; the remaining fields count use of a specific structure.
data FieldUsageBreakdown = FieldUsageBreakdown
  { fubAny :: Maybe Int,
    fubInvertedIndex :: Maybe FieldUsageInvertedIndex,
    fubStoredFields :: Maybe Int,
    fubDocValues :: Maybe Int,
    fubPoints :: Maybe Int,
    fubNorms :: Maybe Int,
    fubTermVectors :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON FieldUsageBreakdown where
  parseJSON = withObject "FieldUsageBreakdown" $ \o ->
    FieldUsageBreakdown
      <$> o .:? "any"
      <*> o .:? "inverted_index"
      <*> o .:? "stored_fields"
      <*> o .:? "doc_values"
      <*> o .:? "points"
      <*> o .:? "norms"
      <*> o .:? "term_vectors"

instance ToJSON FieldUsageBreakdown where
  toJSON FieldUsageBreakdown {..} =
    object $
      catMaybes
        [ ("any" .=) <$> fubAny,
          ("inverted_index" .=) <$> fubInvertedIndex,
          ("stored_fields" .=) <$> fubStoredFields,
          ("doc_values" .=) <$> fubDocValues,
          ("points" .=) <$> fubPoints,
          ("norms" .=) <$> fubNorms,
          ("term_vectors" .=) <$> fubTermVectors
        ]

-- | The nested @inverted_index@ object inside a 'FieldUsageBreakdown'.
data FieldUsageInvertedIndex = FieldUsageInvertedIndex
  { fuiiTerms :: Maybe Int,
    fuiiPostings :: Maybe Int,
    fuiiProximity :: Maybe Int,
    fuiiPositions :: Maybe Int,
    fuiiTermFrequencies :: Maybe Int,
    fuiiOffsets :: Maybe Int,
    fuiiPayloads :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON FieldUsageInvertedIndex where
  parseJSON = withObject "FieldUsageInvertedIndex" $ \o ->
    FieldUsageInvertedIndex
      <$> o .:? "terms"
      <*> o .:? "postings"
      <*> o .:? "proximity"
      <*> o .:? "positions"
      <*> o .:? "term_frequencies"
      <*> o .:? "offsets"
      <*> o .:? "payloads"

instance ToJSON FieldUsageInvertedIndex where
  toJSON FieldUsageInvertedIndex {..} =
    object $
      catMaybes
        [ ("terms" .=) <$> fuiiTerms,
          ("postings" .=) <$> fuiiPostings,
          ("proximity" .=) <$> fuiiProximity,
          ("positions" .=) <$> fuiiPositions,
          ("term_frequencies" .=) <$> fuiiTermFrequencies,
          ("offsets" .=) <$> fuiiOffsets,
          ("payloads" .=) <$> fuiiPayloads
        ]

-- Lenses

fusrShardsLens :: Lens' FieldUsageStatsResponse ShardResult
fusrShardsLens = lens fusrShards (\x y -> x {fusrShards = y})

fusrIndicesLens :: Lens' FieldUsageStatsResponse (KeyMap FieldUsageStatsIndex)
fusrIndicesLens = lens fusrIndices (\x y -> x {fusrIndices = y})

fusiShardsLens :: Lens' FieldUsageStatsIndex [FieldUsageShard]
fusiShardsLens = lens fusiShards (\x y -> x {fusiShards = y})

fusTrackingIdLens :: Lens' FieldUsageShard (Maybe Text)
fusTrackingIdLens = lens fusTrackingId (\x y -> x {fusTrackingId = y})

fusTrackingStartedAtMillisLens :: Lens' FieldUsageShard (Maybe Int)
fusTrackingStartedAtMillisLens =
  lens fusTrackingStartedAtMillis (\x y -> x {fusTrackingStartedAtMillis = y})

fusRoutingLens :: Lens' FieldUsageShard (Maybe FieldUsageRouting)
fusRoutingLens = lens fusRouting (\x y -> x {fusRouting = y})

fusStatsLens :: Lens' FieldUsageShard (Maybe FieldUsageStats)
fusStatsLens = lens fusStats (\x y -> x {fusStats = y})

furStateLens :: Lens' FieldUsageRouting (Maybe Text)
furStateLens = lens furState (\x y -> x {furState = y})

furPrimaryLens :: Lens' FieldUsageRouting (Maybe Bool)
furPrimaryLens = lens furPrimary (\x y -> x {furPrimary = y})

furNodeLens :: Lens' FieldUsageRouting (Maybe Text)
furNodeLens = lens furNode (\x y -> x {furNode = y})

furRelocatingNodeLens :: Lens' FieldUsageRouting (Maybe Text)
furRelocatingNodeLens = lens furRelocatingNode (\x y -> x {furRelocatingNode = y})

fustatAllFieldsLens :: Lens' FieldUsageStats (Maybe FieldUsageBreakdown)
fustatAllFieldsLens = lens fustatAllFields (\x y -> x {fustatAllFields = y})

fustatFieldsLens ::
  Lens' FieldUsageStats (Maybe (KeyMap FieldUsageBreakdown))
fustatFieldsLens = lens fustatFields (\x y -> x {fustatFields = y})

fubAnyLens :: Lens' FieldUsageBreakdown (Maybe Int)
fubAnyLens = lens fubAny (\x y -> x {fubAny = y})

fubInvertedIndexLens :: Lens' FieldUsageBreakdown (Maybe FieldUsageInvertedIndex)
fubInvertedIndexLens = lens fubInvertedIndex (\x y -> x {fubInvertedIndex = y})

fubStoredFieldsLens :: Lens' FieldUsageBreakdown (Maybe Int)
fubStoredFieldsLens = lens fubStoredFields (\x y -> x {fubStoredFields = y})

fubDocValuesLens :: Lens' FieldUsageBreakdown (Maybe Int)
fubDocValuesLens = lens fubDocValues (\x y -> x {fubDocValues = y})

fubPointsLens :: Lens' FieldUsageBreakdown (Maybe Int)
fubPointsLens = lens fubPoints (\x y -> x {fubPoints = y})

fubNormsLens :: Lens' FieldUsageBreakdown (Maybe Int)
fubNormsLens = lens fubNorms (\x y -> x {fubNorms = y})

fubTermVectorsLens :: Lens' FieldUsageBreakdown (Maybe Int)
fubTermVectorsLens = lens fubTermVectors (\x y -> x {fubTermVectors = y})

fuiiTermsLens :: Lens' FieldUsageInvertedIndex (Maybe Int)
fuiiTermsLens = lens fuiiTerms (\x y -> x {fuiiTerms = y})

fuiiPostingsLens :: Lens' FieldUsageInvertedIndex (Maybe Int)
fuiiPostingsLens = lens fuiiPostings (\x y -> x {fuiiPostings = y})

fuiiProximityLens :: Lens' FieldUsageInvertedIndex (Maybe Int)
fuiiProximityLens = lens fuiiProximity (\x y -> x {fuiiProximity = y})

fuiiPositionsLens :: Lens' FieldUsageInvertedIndex (Maybe Int)
fuiiPositionsLens = lens fuiiPositions (\x y -> x {fuiiPositions = y})

fuiiTermFrequenciesLens :: Lens' FieldUsageInvertedIndex (Maybe Int)
fuiiTermFrequenciesLens =
  lens fuiiTermFrequencies (\x y -> x {fuiiTermFrequencies = y})

fuiiOffsetsLens :: Lens' FieldUsageInvertedIndex (Maybe Int)
fuiiOffsetsLens = lens fuiiOffsets (\x y -> x {fuiiOffsets = y})

fuiiPayloadsLens :: Lens' FieldUsageInvertedIndex (Maybe Int)
fuiiPayloadsLens = lens fuiiPayloads (\x y -> x {fuiiPayloads = y})

-- | URI parameters accepted by @GET \/{index}/_field_usage_stats@. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/field-usage-stats.html>.
-- Every field is 'Maybe'; 'defaultFieldUsageStatsOptions' leaves them
-- all @Nothing@, which emits no query string.
--
-- Although the ES 7.17 docs list @wait_for_active_shards@,
-- @master_timeout@ and @timeout@ for this endpoint, ES 7.17.25 actually
-- rejects all three with @400 contains unrecognized parameters:
-- [master_timeout], [timeout], [wait_for_active_shards]@, so they are
-- /not/ modelled here. The remaining parameters — @fields@,
-- @expand_wildcards@, @ignore_unavailable@ and @allow_no_indices@ —
-- were live-verified accepted against ES 7.17.25.
data FieldUsageStatsOptions = FieldUsageStatsOptions
  { fusoIgnoreUnavailable :: Maybe Bool,
    fusoAllowNoIndices :: Maybe Bool,
    fusoExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    fusoFields :: Maybe (NonEmpty Text)
  }
  deriving stock (Eq, Show)

-- | 'FieldUsageStatsOptions' with every field @Nothing@. Emits an empty
-- query string, preserving the wire behaviour of the parameterless
-- @GET \/{index}/_field_usage_stats@.
defaultFieldUsageStatsOptions :: FieldUsageStatsOptions
defaultFieldUsageStatsOptions =
  FieldUsageStatsOptions
    { fusoIgnoreUnavailable = Nothing,
      fusoAllowNoIndices = Nothing,
      fusoExpandWildcards = Nothing,
      fusoFields = Nothing
    }

-- | Render a 'FieldUsageStatsOptions' record as a @(key, value)@ list
-- suitable for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'.
-- 'Nothing' fields are omitted, so 'defaultFieldUsageStatsOptions'
-- produces an empty list (and therefore no query string).
fieldUsageStatsOptionsParams ::
  FieldUsageStatsOptions ->
  [(Text, Maybe Text)]
fieldUsageStatsOptionsParams FieldUsageStatsOptions {..} =
  catMaybes
    [ ("ignore_unavailable",) . Just . boolText <$> fusoIgnoreUnavailable,
      ("allow_no_indices",) . Just . boolText <$> fusoAllowNoIndices,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> fusoExpandWildcards,
      ("fields",) . Just . renderFields <$> fusoFields
    ]
  where
    boolText True = "true"
    boolText False = "false"
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderFields = T.intercalate "," . toList

-- Options lenses

fusoIgnoreUnavailableLens :: Lens' FieldUsageStatsOptions (Maybe Bool)
fusoIgnoreUnavailableLens =
  lens fusoIgnoreUnavailable (\x y -> x {fusoIgnoreUnavailable = y})

fusoAllowNoIndicesLens :: Lens' FieldUsageStatsOptions (Maybe Bool)
fusoAllowNoIndicesLens =
  lens fusoAllowNoIndices (\x y -> x {fusoAllowNoIndices = y})

fusoExpandWildcardsLens ::
  Lens' FieldUsageStatsOptions (Maybe (NonEmpty ExpandWildcards))
fusoExpandWildcardsLens =
  lens fusoExpandWildcards (\x y -> x {fusoExpandWildcards = y})

fusoFieldsLens :: Lens' FieldUsageStatsOptions (Maybe (NonEmpty Text))
fusoFieldsLens = lens fusoFields (\x y -> x {fusoFields = y})
