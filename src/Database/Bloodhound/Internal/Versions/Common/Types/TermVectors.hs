{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.TermVectors
--
-- Request and response types for the
-- @POST \/{index}\\/_termvectors\\/\\{id}@ endpoint, which returns
-- information and statistics about the terms in the fields of a
-- particular document.
--
-- The endpoint is documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-termvectors.html>
-- (Elasticsearch) and
-- <https://docs.opensearch.org/latest/api-reference/document-apis/term-vectors/>
-- (OpenSearch). Both backends share the same wire shape, so this
-- module lives in the Common layer and is re-exported by every
-- version-specific client.
--
-- The companion @POST \\_mtermvectors@ (multi term vectors) endpoint
-- is tracked separately; this module only covers the single-document
-- variant. The @per_field_analyzer@ request field and the
-- URI-level parameters (@routing@, @preference@, @realtime@,
-- @version@, @version_type@) are intentionally not exposed here —
-- callers can add a @…With@ variant in a follow-up if needed.
module Database.Bloodhound.Internal.Versions.Common.Types.TermVectors
  ( -- * Request
    TermVectorsRequest (..),
    defaultTermVectorsRequest,
    TermVectorsFilter (..),
    defaultTermVectorsFilter,

    -- * Request optics
    termVectorsRequestFieldsLens,
    termVectorsRequestOffsetsLens,
    termVectorsRequestPositionsLens,
    termVectorsRequestTermStatisticsLens,
    termVectorsRequestFieldStatisticsLens,
    termVectorsRequestPayloadLens,
    termVectorsRequestFilterLens,
    termVectorsFilterMaxNumTermsLens,
    termVectorsFilterMinTermFreqLens,
    termVectorsFilterMaxTermFreqLens,
    termVectorsFilterMinDocFreqLens,
    termVectorsFilterMaxDocFreqLens,

    -- * Response
    TermVectors (..),
    FieldTermVectors (..),
    FieldStatistics (..),
    TermVectorStats (..),
    TermVectorToken (..),

    -- * Response optics
    termVectorsIndexLens,
    termVectorsIdLens,
    termVectorsVersionLens,
    termVectorsFoundLens,
    termVectorsTookLens,
    termVectorsFieldVectorsLens,
    fieldTermVectorsFieldStatisticsLens,
    fieldTermVectorsTermsLens,
    fieldStatisticsDocCountLens,
    fieldStatisticsSumDocFreqLens,
    fieldStatisticsSumTotalTermFreqLens,
    termVectorStatsTermFreqLens,
    termVectorStatsDocFreqLens,
    termVectorStatsTotalTermFreqLens,
    termVectorStatsTokensLens,
    termVectorTokenPositionLens,
    termVectorTokenStartOffsetLens,
    termVectorTokenEndOffsetLens,
    termVectorTokenPayloadLens,
  )
where

import Data.Aeson
import Data.HashMap.Strict (HashMap)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( DocId (..),
    FieldName (..),
  )
import Optics.Lens

-- | Body for @POST \/{index}\\/_termvectors\\/{id}@. Every field is
-- 'Maybe'; 'defaultTermVectorsRequest' leaves them all 'Nothing' so
-- the server falls back to its documented defaults
-- (@offsets=true@, @positions=true@, @field_statistics=true@,
-- @term_statistics=false@, @payload=true@, no @fields@ filter).
--
-- Note that the server defaults are not echoed back by the encoder:
-- a 'Nothing' field is simply omitted, producing the same wire shape
-- as a request with no body at all when no field is set.
data TermVectorsRequest = TermVectorsRequest
  { termVectorsRequestFields :: Maybe [FieldName],
    termVectorsRequestOffsets :: Maybe Bool,
    termVectorsRequestPositions :: Maybe Bool,
    termVectorsRequestTermStatistics :: Maybe Bool,
    termVectorsRequestFieldStatistics :: Maybe Bool,
    termVectorsRequestPayload :: Maybe Bool,
    termVectorsRequestFilter :: Maybe TermVectorsFilter
  }
  deriving stock (Eq, Show)

-- | 'TermVectorsRequest' with every field set to 'Nothing'. Sending
-- this to the server reproduces the legacy parameterless behaviour of
-- the endpoint.
defaultTermVectorsRequest :: TermVectorsRequest
defaultTermVectorsRequest =
  TermVectorsRequest
    { termVectorsRequestFields = Nothing,
      termVectorsRequestOffsets = Nothing,
      termVectorsRequestPositions = Nothing,
      termVectorsRequestTermStatistics = Nothing,
      termVectorsRequestFieldStatistics = Nothing,
      termVectorsRequestPayload = Nothing,
      termVectorsRequestFilter = Nothing
    }

instance ToJSON TermVectorsRequest where
  toJSON req =
    object $
      catMaybes
        [ ("fields" .=) <$> termVectorsRequestFields req,
          ("offsets" .=) <$> termVectorsRequestOffsets req,
          ("positions" .=) <$> termVectorsRequestPositions req,
          ("term_statistics" .=) <$> termVectorsRequestTermStatistics req,
          ("field_statistics" .=) <$> termVectorsRequestFieldStatistics req,
          ("payload" .=) <$> termVectorsRequestPayload req,
          ("filter" .=) <$> termVectorsRequestFilter req
        ]

-- | Optional filter applied to the terms returned. Every field
-- corresponds to a constraint documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-termvectors.html#docs-termvectors-api-request-body>.
-- All fields are 'Maybe' to mirror the request-shape convention used
-- elsewhere in this package.
data TermVectorsFilter = TermVectorsFilter
  { termVectorsFilterMaxNumTerms :: Maybe Int,
    termVectorsFilterMinTermFreq :: Maybe Int,
    termVectorsFilterMaxTermFreq :: Maybe Int,
    termVectorsFilterMinDocFreq :: Maybe Int,
    termVectorsFilterMaxDocFreq :: Maybe Int
  }
  deriving stock (Eq, Show)

-- | 'TermVectorsFilter' with every threshold set to 'Nothing'.
defaultTermVectorsFilter :: TermVectorsFilter
defaultTermVectorsFilter =
  TermVectorsFilter
    { termVectorsFilterMaxNumTerms = Nothing,
      termVectorsFilterMinTermFreq = Nothing,
      termVectorsFilterMaxTermFreq = Nothing,
      termVectorsFilterMinDocFreq = Nothing,
      termVectorsFilterMaxDocFreq = Nothing
    }

instance ToJSON TermVectorsFilter where
  toJSON f =
    object $
      catMaybes
        [ ("max_num_terms" .=) <$> termVectorsFilterMaxNumTerms f,
          ("min_term_freq" .=) <$> termVectorsFilterMinTermFreq f,
          ("max_term_freq" .=) <$> termVectorsFilterMaxTermFreq f,
          ("min_doc_freq" .=) <$> termVectorsFilterMinDocFreq f,
          ("max_doc_freq" .=) <$> termVectorsFilterMaxDocFreq f
        ]

-- | Lenses for 'TermVectorsRequest'.
termVectorsRequestFieldsLens :: Lens' TermVectorsRequest (Maybe [FieldName])
termVectorsRequestFieldsLens = lens termVectorsRequestFields (\x y -> x {termVectorsRequestFields = y})

termVectorsRequestOffsetsLens :: Lens' TermVectorsRequest (Maybe Bool)
termVectorsRequestOffsetsLens = lens termVectorsRequestOffsets (\x y -> x {termVectorsRequestOffsets = y})

termVectorsRequestPositionsLens :: Lens' TermVectorsRequest (Maybe Bool)
termVectorsRequestPositionsLens = lens termVectorsRequestPositions (\x y -> x {termVectorsRequestPositions = y})

termVectorsRequestTermStatisticsLens :: Lens' TermVectorsRequest (Maybe Bool)
termVectorsRequestTermStatisticsLens =
  lens termVectorsRequestTermStatistics (\x y -> x {termVectorsRequestTermStatistics = y})

termVectorsRequestFieldStatisticsLens :: Lens' TermVectorsRequest (Maybe Bool)
termVectorsRequestFieldStatisticsLens =
  lens termVectorsRequestFieldStatistics (\x y -> x {termVectorsRequestFieldStatistics = y})

termVectorsRequestPayloadLens :: Lens' TermVectorsRequest (Maybe Bool)
termVectorsRequestPayloadLens = lens termVectorsRequestPayload (\x y -> x {termVectorsRequestPayload = y})

termVectorsRequestFilterLens :: Lens' TermVectorsRequest (Maybe TermVectorsFilter)
termVectorsRequestFilterLens = lens termVectorsRequestFilter (\x y -> x {termVectorsRequestFilter = y})

-- | Lenses for 'TermVectorsFilter'.
termVectorsFilterMaxNumTermsLens :: Lens' TermVectorsFilter (Maybe Int)
termVectorsFilterMaxNumTermsLens =
  lens termVectorsFilterMaxNumTerms (\x y -> x {termVectorsFilterMaxNumTerms = y})

termVectorsFilterMinTermFreqLens :: Lens' TermVectorsFilter (Maybe Int)
termVectorsFilterMinTermFreqLens =
  lens termVectorsFilterMinTermFreq (\x y -> x {termVectorsFilterMinTermFreq = y})

termVectorsFilterMaxTermFreqLens :: Lens' TermVectorsFilter (Maybe Int)
termVectorsFilterMaxTermFreqLens =
  lens termVectorsFilterMaxTermFreq (\x y -> x {termVectorsFilterMaxTermFreq = y})

termVectorsFilterMinDocFreqLens :: Lens' TermVectorsFilter (Maybe Int)
termVectorsFilterMinDocFreqLens =
  lens termVectorsFilterMinDocFreq (\x y -> x {termVectorsFilterMinDocFreq = y})

termVectorsFilterMaxDocFreqLens :: Lens' TermVectorsFilter (Maybe Int)
termVectorsFilterMaxDocFreqLens =
  lens termVectorsFilterMaxDocFreq (\x y -> x {termVectorsFilterMaxDocFreq = y})

-- | Response body for @POST \/{index}\\/_termvectors\\/{id}@.
--
-- The @_index@ and @_id@ fields are kept as raw 'Text' (matching the
-- 'Database.Bloodhound.Internal.Client.BHRequest.EsResult' wrapper)
-- rather than parsed into 'Database.Bloodhound.Internal.Versions.Common.Types.Newtypes.IndexName',
-- so that unusual system-index names that fail the
-- 'IndexName' validator do not cause the whole response to be
-- rejected.
data TermVectors = TermVectors
  { termVectorsIndex :: Text,
    termVectorsId :: DocId,
    termVectorsVersion :: Maybe Int,
    termVectorsFound :: Bool,
    termVectorsTook :: Maybe Int,
    termVectorsFieldVectors :: HashMap FieldName FieldTermVectors
  }
  deriving stock (Eq, Show)

instance FromJSON TermVectors where
  parseJSON =
    withObject "TermVectors" $ \o -> do
      termVectorsIndex <- o .: "_index"
      termVectorsId <- o .: "_id"
      termVectorsVersion <- o .:? "_version"
      termVectorsFound <- o .:? "found" .!= False
      termVectorsTook <- o .:? "took"
      termVectorsFieldVectors <- o .:? "term_vectors" .!= mempty
      pure TermVectors {..}

-- | Per-field term-vector block. The @field_statistics@ object is
-- only present when the request asked for it
-- ('termVectorsRequestFieldStatistics' = @Just True@); @terms@ is
-- always present when the field exists in the document, and is empty
-- if the field has no indexed terms.
data FieldTermVectors = FieldTermVectors
  { fieldTermVectorsFieldStatistics :: Maybe FieldStatistics,
    fieldTermVectorsTerms :: HashMap Text TermVectorStats
  }
  deriving stock (Eq, Show)

instance FromJSON FieldTermVectors where
  parseJSON =
    withObject "FieldTermVectors" $ \o -> do
      fieldTermVectorsFieldStatistics <- o .:? "field_statistics"
      fieldTermVectorsTerms <- o .:? "terms" .!= mempty
      pure FieldTermVectors {..}

-- | Aggregate statistics for a field, reported when
-- 'termVectorsRequestFieldStatistics' is @Just True@.
data FieldStatistics = FieldStatistics
  { fieldStatisticsDocCount :: Maybe Int,
    fieldStatisticsSumDocFreq :: Maybe Int,
    fieldStatisticsSumTotalTermFreq :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON FieldStatistics where
  parseJSON =
    withObject "FieldStatistics" $ \o -> do
      fieldStatisticsDocCount <- o .:? "doc_count"
      fieldStatisticsSumDocFreq <- o .:? "sum_doc_freq"
      fieldStatisticsSumTotalTermFreq <- o .:? "sum_ttf"
      pure FieldStatistics {..}

-- | Statistics for a single term, keyed by the term text in
-- 'fieldTermVectorsTerms'. @doc_freq@ and @ttf@ are only present when
-- 'termVectorsRequestTermStatistics' is @Just True@.
data TermVectorStats = TermVectorStats
  { termVectorStatsTermFreq :: Maybe Int,
    termVectorStatsDocFreq :: Maybe Int,
    termVectorStatsTotalTermFreq :: Maybe Int,
    termVectorStatsTokens :: [TermVectorToken]
  }
  deriving stock (Eq, Show)

instance FromJSON TermVectorStats where
  parseJSON =
    withObject "TermVectorStats" $ \o -> do
      termVectorStatsTermFreq <- o .:? "term_freq"
      termVectorStatsDocFreq <- o .:? "doc_freq"
      termVectorStatsTotalTermFreq <- o .:? "ttf"
      termVectorStatsTokens <- o .:? "tokens" .!= []
      pure TermVectorStats {..}

-- | A single token occurrence of a term. @position@, @start_offset@,
-- @end_offset@ are present when the request enabled
-- @positions@\/@offsets@ respectively; @payload@ is present when
-- @payloads@ are enabled and the token carries one.
data TermVectorToken = TermVectorToken
  { termVectorTokenPosition :: Maybe Int,
    termVectorTokenStartOffset :: Maybe Int,
    termVectorTokenEndOffset :: Maybe Int,
    termVectorTokenPayload :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON TermVectorToken where
  parseJSON =
    withObject "TermVectorToken" $ \o -> do
      termVectorTokenPosition <- o .:? "position"
      termVectorTokenStartOffset <- o .:? "start_offset"
      termVectorTokenEndOffset <- o .:? "end_offset"
      termVectorTokenPayload <- o .:? "payload"
      pure TermVectorToken {..}

-- | Lenses for 'TermVectors'.
termVectorsIndexLens :: Lens' TermVectors Text
termVectorsIndexLens = lens termVectorsIndex (\x y -> x {termVectorsIndex = y})

termVectorsIdLens :: Lens' TermVectors DocId
termVectorsIdLens = lens termVectorsId (\x y -> x {termVectorsId = y})

termVectorsVersionLens :: Lens' TermVectors (Maybe Int)
termVectorsVersionLens = lens termVectorsVersion (\x y -> x {termVectorsVersion = y})

termVectorsFoundLens :: Lens' TermVectors Bool
termVectorsFoundLens = lens termVectorsFound (\x y -> x {termVectorsFound = y})

termVectorsTookLens :: Lens' TermVectors (Maybe Int)
termVectorsTookLens = lens termVectorsTook (\x y -> x {termVectorsTook = y})

termVectorsFieldVectorsLens :: Lens' TermVectors (HashMap FieldName FieldTermVectors)
termVectorsFieldVectorsLens =
  lens termVectorsFieldVectors (\x y -> x {termVectorsFieldVectors = y})

-- | Lenses for 'FieldTermVectors'.
fieldTermVectorsFieldStatisticsLens :: Lens' FieldTermVectors (Maybe FieldStatistics)
fieldTermVectorsFieldStatisticsLens =
  lens fieldTermVectorsFieldStatistics (\x y -> x {fieldTermVectorsFieldStatistics = y})

fieldTermVectorsTermsLens :: Lens' FieldTermVectors (HashMap Text TermVectorStats)
fieldTermVectorsTermsLens =
  lens fieldTermVectorsTerms (\x y -> x {fieldTermVectorsTerms = y})

-- | Lenses for 'FieldStatistics'.
fieldStatisticsDocCountLens :: Lens' FieldStatistics (Maybe Int)
fieldStatisticsDocCountLens =
  lens fieldStatisticsDocCount (\x y -> x {fieldStatisticsDocCount = y})

fieldStatisticsSumDocFreqLens :: Lens' FieldStatistics (Maybe Int)
fieldStatisticsSumDocFreqLens =
  lens fieldStatisticsSumDocFreq (\x y -> x {fieldStatisticsSumDocFreq = y})

fieldStatisticsSumTotalTermFreqLens :: Lens' FieldStatistics (Maybe Int)
fieldStatisticsSumTotalTermFreqLens =
  lens fieldStatisticsSumTotalTermFreq (\x y -> x {fieldStatisticsSumTotalTermFreq = y})

-- | Lenses for 'TermVectorStats'.
termVectorStatsTermFreqLens :: Lens' TermVectorStats (Maybe Int)
termVectorStatsTermFreqLens =
  lens termVectorStatsTermFreq (\x y -> x {termVectorStatsTermFreq = y})

termVectorStatsDocFreqLens :: Lens' TermVectorStats (Maybe Int)
termVectorStatsDocFreqLens =
  lens termVectorStatsDocFreq (\x y -> x {termVectorStatsDocFreq = y})

termVectorStatsTotalTermFreqLens :: Lens' TermVectorStats (Maybe Int)
termVectorStatsTotalTermFreqLens =
  lens termVectorStatsTotalTermFreq (\x y -> x {termVectorStatsTotalTermFreq = y})

termVectorStatsTokensLens :: Lens' TermVectorStats [TermVectorToken]
termVectorStatsTokensLens =
  lens termVectorStatsTokens (\x y -> x {termVectorStatsTokens = y})

-- | Lenses for 'TermVectorToken'.
termVectorTokenPositionLens :: Lens' TermVectorToken (Maybe Int)
termVectorTokenPositionLens =
  lens termVectorTokenPosition (\x y -> x {termVectorTokenPosition = y})

termVectorTokenStartOffsetLens :: Lens' TermVectorToken (Maybe Int)
termVectorTokenStartOffsetLens =
  lens termVectorTokenStartOffset (\x y -> x {termVectorTokenStartOffset = y})

termVectorTokenEndOffsetLens :: Lens' TermVectorToken (Maybe Int)
termVectorTokenEndOffsetLens =
  lens termVectorTokenEndOffset (\x y -> x {termVectorTokenEndOffset = y})

termVectorTokenPayloadLens :: Lens' TermVectorToken (Maybe Text)
termVectorTokenPayloadLens =
  lens termVectorTokenPayload (\x y -> x {termVectorTokenPayload = y})
