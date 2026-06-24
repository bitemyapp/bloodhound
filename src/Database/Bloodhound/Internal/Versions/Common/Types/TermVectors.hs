{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.TermVectors
--
-- Request and response types for the
-- @POST \/{index}\/_termvectors\/{id}@ endpoint, which returns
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
-- The companion @POST \/_mtermvectors@ (multi term vectors) endpoint
-- is also covered by this module — see 'MultiTermVectorsDoc',
-- 'MultiTermVectors', and 'MultiTermVectorsResponse'. The
-- @per_field_analyzer@ request field is the only documented body
-- field not yet modelled here.
--
-- The URI-level parameters (@routing@, @preference@, @realtime@,
-- @version@, @version_type@) are carried by 'TermVectorsOptions' and
-- surfaced through the @...With@ request builders
-- ('Database.Bloodhound.Common.Requests.getTermVectorsWith',
-- 'Database.Bloodhound.Common.Requests.getMultiTermVectorsWith',
-- 'Database.Bloodhound.Common.Requests.getMultiTermVectorsByIndexWith').
module Database.Bloodhound.Internal.Versions.Common.Types.TermVectors
  ( -- * Single-document request
    TermVectorsRequest (..),
    defaultTermVectorsRequest,
    TermVectorsFilter (..),
    defaultTermVectorsFilter,

    -- * Single-document request optics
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

    -- * URI options
    TermVectorsOptions (..),
    defaultTermVectorsOptions,
    termVectorsOptionsParams,

    -- * URI options optics
    tvoPreferenceLens,
    tvoRealtimeLens,
    tvoRoutingLens,
    tvoVersionLens,
    tvoVersionTypeLens,

    -- * Multi-document request
    MultiTermVectorsDoc (..),
    mkMultiTermVectorsDoc,
    MultiTermVectors (..),
    MultiTermVectorsResponse (..),

    -- * Multi-document request optics
    multiTermVectorsDocIndexLens,
    multiTermVectorsDocIdLens,
    multiTermVectorsDocFieldsLens,
    multiTermVectorsDocOffsetsLens,
    multiTermVectorsDocPositionsLens,
    multiTermVectorsDocTermStatisticsLens,
    multiTermVectorsDocFieldStatisticsLens,
    multiTermVectorsDocPayloadLens,
    multiTermVectorsDocFilterLens,
    multiTermVectorsDocsLens,
    multiTermVectorsResponseDocsLens,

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
import Data.Aeson.Types (Pair)
import Data.HashMap.Strict (HashMap)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Word (Word64)
import Database.Bloodhound.Internal.Utils.Imports
  ( Lens',
    lens,
    showText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( DocId (..),
    FieldName (..),
    IndexName (..),
  )
import Database.Bloodhound.Internal.Versions.Common.Types.VersionType
  ( VersionType,
    renderVersionType,
  )
import Optics.Lens

-- | Body for @POST \/{index}\/_termvectors\/{id}@. Every field is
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
      termVectorsParamPairs
        (termVectorsRequestFields req)
        (termVectorsRequestOffsets req)
        (termVectorsRequestPositions req)
        (termVectorsRequestTermStatistics req)
        (termVectorsRequestFieldStatistics req)
        (termVectorsRequestPayload req)
        (termVectorsRequestFilter req)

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

-- * URI options

--

-- $termVectorsOptions
--
-- The @POST \/{index}\/_termvectors\/{id}@ and @POST \/_mtermvectors@
-- endpoints accept a small set of URI-level parameters documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-termvectors.html docs-termvectors>
-- and
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-multi-termvectors.html docs-multi-termvectors>:
-- @preference@, @realtime@, @routing@, @version@, and @version_type@.
-- These select the shard, freshness window, and optimistic-concurrency
-- contract for the lookup; they are distinct from the request-body
-- fields modelled on 'TermVectorsRequest' / 'MultiTermVectorsDoc'
-- (which shape the per-document term-vector output itself).

-- | URI parameters of the @POST \/{index}\/_termvectors\/{id}@,
-- @POST \/_mtermvectors@, and @POST \/{index}\/_mtermvectors@
-- endpoints. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-termvectors.html docs-termvectors>.
--
-- Every field is 'Maybe'; 'defaultTermVectorsOptions' leaves them all
-- @Nothing@ so the legacy parameterless 'Database.Bloodhound.Common.Requests.getTermVectors'
-- \/ 'Database.Bloodhound.Common.Requests.getMultiTermVectors' entry
-- points remain byte-for-byte identical on the wire, and
-- 'termVectorsOptionsParams' drops @Nothing@ fields via 'catMaybes'.
data TermVectorsOptions = TermVectorsOptions
  { -- | @preference@ — shard/route preference, e.g. @"_local"@.
    tvoPreference :: Maybe Text,
    -- | @realtime@ — when @Just False@, fetch term vectors from the
    -- index rather than the translog (realtime). The server's default
    -- is @true@ when the parameter is omitted (as
    -- 'defaultTermVectorsOptions' does).
    tvoRealtime :: Maybe Bool,
    -- | @routing@ — target shard routing value. Must match the value
    -- used at index time for routed documents.
    tvoRouting :: Maybe Text,
    -- | @version@ — report term vectors only if the document's current
    -- version matches. Typically combined with
    -- 'tvoVersionType' = external.
    tvoVersion :: Maybe Word64,
    -- | @version_type@ — how to interpret 'tvoVersion'. See the
    -- 'VersionType' renderer for the accepted values.
    tvoVersionType :: Maybe VersionType
  }
  deriving stock (Eq, Show)

-- | 'TermVectorsOptions' with every field @Nothing@. Emits an empty
-- query string, preserving the wire behaviour of the legacy
-- parameterless 'Database.Bloodhound.Common.Requests.getTermVectors'
-- \/ 'Database.Bloodhound.Common.Requests.getMultiTermVectors' /
-- 'Database.Bloodhound.Common.Requests.getMultiTermVectorsByIndex'.
defaultTermVectorsOptions :: TermVectorsOptions
defaultTermVectorsOptions =
  TermVectorsOptions
    { tvoPreference = Nothing,
      tvoRealtime = Nothing,
      tvoRouting = Nothing,
      tvoVersion = Nothing,
      tvoVersionType = Nothing
    }

-- | Render a 'TermVectorsOptions' record as a @key=value@ list for
-- 'Database.Bloodhound.Internal.Client.BHRequest.withQueries'.
-- @Nothing@ fields are omitted; the order of the list is stable but
-- unspecified.
termVectorsOptionsParams :: TermVectorsOptions -> [(Text, Maybe Text)]
termVectorsOptionsParams TermVectorsOptions {..} =
  catMaybes
    [ ("preference",) . Just <$> tvoPreference,
      ("realtime",) . Just . boolText <$> tvoRealtime,
      ("routing",) . Just <$> tvoRouting,
      ("version",) . Just . showText <$> tvoVersion,
      ("version_type",) . Just . renderVersionType <$> tvoVersionType
    ]

tvoPreferenceLens :: Lens' TermVectorsOptions (Maybe Text)
tvoPreferenceLens = lens tvoPreference (\x y -> x {tvoPreference = y})

tvoRealtimeLens :: Lens' TermVectorsOptions (Maybe Bool)
tvoRealtimeLens = lens tvoRealtime (\x y -> x {tvoRealtime = y})

tvoRoutingLens :: Lens' TermVectorsOptions (Maybe Text)
tvoRoutingLens = lens tvoRouting (\x y -> x {tvoRouting = y})

tvoVersionLens :: Lens' TermVectorsOptions (Maybe Word64)
tvoVersionLens = lens tvoVersion (\x y -> x {tvoVersion = y})

tvoVersionTypeLens :: Lens' TermVectorsOptions (Maybe VersionType)
tvoVersionTypeLens = lens tvoVersionType (\x y -> x {tvoVersionType = y})

-- | Render a 'Bool' as the wire @true@/@false@ string.
boolText :: Bool -> Text
boolText True = "true"
boolText False = "false"

-- * Multi-document request

--

-- $multiDoc
--
-- The @POST \/_mtermvectors@ endpoint takes a body of the shape
-- @{"docs": [...]}@ where each entry mirrors the single-document
-- request body but adds @_index@ and @_id@ selectors. When the index
-- is supplied in the URL path (@POST \/{index}\/_mtermvectors@),
-- the per-doc @_index@ may be omitted.
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/docs-multi-termvectors.html>
-- and
-- <https://docs.opensearch.org/latest/api-reference/document-apis/multi-term-vectors/>.

-- | One document entry in a 'MultiTermVectors' body. Fields mirror
-- 'TermVectorsRequest' so each document can override the
-- @fields@\/@offsets@\/@positions@\/@term_statistics@\/
-- @field_statistics@\/@payload@\/@filter@ knobs independently.
-- 'multiTermVectorsDocIndex' is only required when the index is not
-- already in the URL path (i.e. when calling
-- 'Database.Bloodhound.Common.Requests.getMultiTermVectors' rather
-- than the by-index variant).
data MultiTermVectorsDoc = MultiTermVectorsDoc
  { multiTermVectorsDocIndex :: Maybe IndexName,
    multiTermVectorsDocId :: DocId,
    multiTermVectorsDocFields :: Maybe [FieldName],
    multiTermVectorsDocOffsets :: Maybe Bool,
    multiTermVectorsDocPositions :: Maybe Bool,
    multiTermVectorsDocTermStatistics :: Maybe Bool,
    multiTermVectorsDocFieldStatistics :: Maybe Bool,
    multiTermVectorsDocPayload :: Maybe Bool,
    multiTermVectorsDocFilter :: Maybe TermVectorsFilter
  }
  deriving stock (Eq, Show)

-- | Construct a 'MultiTermVectorsDoc' from just its id, with no
-- @_index@ and no per-doc parameter overrides. The most common case
-- when targeting a single index via the URL-path variant
-- ('Database.Bloodhound.Common.Requests.getMultiTermVectorsByIndex').
mkMultiTermVectorsDoc :: DocId -> MultiTermVectorsDoc
mkMultiTermVectorsDoc docId =
  MultiTermVectorsDoc
    { multiTermVectorsDocIndex = Nothing,
      multiTermVectorsDocId = docId,
      multiTermVectorsDocFields = Nothing,
      multiTermVectorsDocOffsets = Nothing,
      multiTermVectorsDocPositions = Nothing,
      multiTermVectorsDocTermStatistics = Nothing,
      multiTermVectorsDocFieldStatistics = Nothing,
      multiTermVectorsDocPayload = Nothing,
      multiTermVectorsDocFilter = Nothing
    }

-- | Lenses for 'MultiTermVectorsDoc'.
multiTermVectorsDocIndexLens :: Lens' MultiTermVectorsDoc (Maybe IndexName)
multiTermVectorsDocIndexLens =
  lens multiTermVectorsDocIndex (\x y -> x {multiTermVectorsDocIndex = y})

multiTermVectorsDocIdLens :: Lens' MultiTermVectorsDoc DocId
multiTermVectorsDocIdLens =
  lens multiTermVectorsDocId (\x y -> x {multiTermVectorsDocId = y})

multiTermVectorsDocFieldsLens :: Lens' MultiTermVectorsDoc (Maybe [FieldName])
multiTermVectorsDocFieldsLens =
  lens multiTermVectorsDocFields (\x y -> x {multiTermVectorsDocFields = y})

multiTermVectorsDocOffsetsLens :: Lens' MultiTermVectorsDoc (Maybe Bool)
multiTermVectorsDocOffsetsLens =
  lens multiTermVectorsDocOffsets (\x y -> x {multiTermVectorsDocOffsets = y})

multiTermVectorsDocPositionsLens :: Lens' MultiTermVectorsDoc (Maybe Bool)
multiTermVectorsDocPositionsLens =
  lens multiTermVectorsDocPositions (\x y -> x {multiTermVectorsDocPositions = y})

multiTermVectorsDocTermStatisticsLens :: Lens' MultiTermVectorsDoc (Maybe Bool)
multiTermVectorsDocTermStatisticsLens =
  lens multiTermVectorsDocTermStatistics (\x y -> x {multiTermVectorsDocTermStatistics = y})

multiTermVectorsDocFieldStatisticsLens :: Lens' MultiTermVectorsDoc (Maybe Bool)
multiTermVectorsDocFieldStatisticsLens =
  lens multiTermVectorsDocFieldStatistics (\x y -> x {multiTermVectorsDocFieldStatistics = y})

multiTermVectorsDocPayloadLens :: Lens' MultiTermVectorsDoc (Maybe Bool)
multiTermVectorsDocPayloadLens =
  lens multiTermVectorsDocPayload (\x y -> x {multiTermVectorsDocPayload = y})

multiTermVectorsDocFilterLens :: Lens' MultiTermVectorsDoc (Maybe TermVectorsFilter)
multiTermVectorsDocFilterLens =
  lens multiTermVectorsDocFilter (\x y -> x {multiTermVectorsDocFilter = y})

-- | Helper used by both 'TermVectorsRequest' and 'MultiTermVectorsDoc'
-- encoders. Returns the JSON pairs for the seven shared request-body
-- fields, omitting any field set to 'Nothing' so the server falls
-- back to its documented defaults.
termVectorsParamPairs ::
  Maybe [FieldName] ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe TermVectorsFilter ->
  [Pair]
termVectorsParamPairs fields offsets positions termStats fieldStats payload filt =
  catMaybes
    [ ("fields" .=) <$> fields,
      ("offsets" .=) <$> offsets,
      ("positions" .=) <$> positions,
      ("term_statistics" .=) <$> termStats,
      ("field_statistics" .=) <$> fieldStats,
      ("payload" .=) <$> payload,
      ("filter" .=) <$> filt
    ]

instance ToJSON MultiTermVectorsDoc where
  toJSON MultiTermVectorsDoc {..} =
    object $
      case multiTermVectorsDocIndex of
        Just idx -> basePairs <> ["_index" .= idx]
        Nothing -> basePairs
    where
      basePairs =
        ["_id" .= multiTermVectorsDocId]
          <> termVectorsParamPairs
            multiTermVectorsDocFields
            multiTermVectorsDocOffsets
            multiTermVectorsDocPositions
            multiTermVectorsDocTermStatistics
            multiTermVectorsDocFieldStatistics
            multiTermVectorsDocPayload
            multiTermVectorsDocFilter

-- | Body for @POST \/_mtermvectors@ and @POST \/{index}\/_mtermvectors@.
-- Wraps a list of 'MultiTermVectorsDoc' entries and encodes as
-- @{"docs": [...]}@.
newtype MultiTermVectors = MultiTermVectors
  { multiTermVectorsDocs :: [MultiTermVectorsDoc]
  }
  deriving stock (Eq, Show)

multiTermVectorsDocsLens :: Lens' MultiTermVectors [MultiTermVectorsDoc]
multiTermVectorsDocsLens =
  lens multiTermVectorsDocs (\x y -> x {multiTermVectorsDocs = y})

instance ToJSON MultiTermVectors where
  toJSON MultiTermVectors {..} = object ["docs" .= multiTermVectorsDocs]

-- | Response body for @POST \/_mtermvectors@. The server returns one
-- 'TermVectors' entry per requested document, in request order,
-- wrapped in a @{"docs": [...]}@ envelope.
newtype MultiTermVectorsResponse = MultiTermVectorsResponse
  { multiTermVectorsResponseDocs :: [TermVectors]
  }
  deriving stock (Eq, Show)

multiTermVectorsResponseDocsLens :: Lens' MultiTermVectorsResponse [TermVectors]
multiTermVectorsResponseDocsLens =
  lens multiTermVectorsResponseDocs (\x y -> x {multiTermVectorsResponseDocs = y})

instance FromJSON MultiTermVectorsResponse where
  parseJSON =
    withObject "MultiTermVectorsResponse" $ \o -> do
      docs <- o .: "docs"
      MultiTermVectorsResponse <$> mapM parseJSON docs

-- | Response body for @POST \/{index}\/_termvectors\/{id}@.
--
-- The @_index@ and @_id@ fields are kept as raw 'Text' (matching the
-- 'Database.Bloodhound.Internal.Client.BHRequest.EsResult' wrapper)
-- rather than parsed into 'Database.Bloodhound.Internal.Versions.Common.Types.Newtypes.IndexName',
-- so that unusual system-index names that fail the
-- 'IndexName' validator do not cause the whole response to be
-- rejected. The spec marks @_id@ as optional on this response;
-- 'termVectorsId' therefore defaults to @'DocId' ""@ when the server
-- omits it (rather than failing the decode or exposing a 'Maybe').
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
      termVectorsId <- o .:? "_id" .!= DocId ""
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
