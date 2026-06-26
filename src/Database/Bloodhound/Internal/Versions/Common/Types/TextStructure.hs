{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.TextStructure
--
-- Request and response types for the @/_text_structure@ family of
-- endpoints, which inspect a sample of plain-text / NDJSON data and
-- infer its structure (format, charset, delimiter, column names,
-- suggested ES mappings and ingest pipeline, per-field stats).
--
-- The REST surface is identical across Elasticsearch 7.17, 8.x and 9.x,
-- so the types live in the Common layer and are re-exported by every ES
-- client module. The feature is ES-only (it shipped under the X-Pack
-- flag in older 7.x releases and is part of the @text_structure@ module
-- on the basic / free license tier on 7.17+); calls against an
-- OpenSearch cluster will fail at runtime.
--
-- This module hosts the response shape shared by 'findStructure',
-- @find_field_structure@ and @find_message_structure@
-- ('FindStructureResponse'), the @find_structure@ URI parameters
-- ('FindStructureOptions'), and the dedicated request \/ response types
-- for @test_grok_pattern@ ('TestGrokPatternRequest' /
-- 'TestGrokPatternResponse'). Unlike most JSON-bodied endpoints, the
-- @find_structure@ /request/ body is a raw plain-text or NDJSON stream
-- (the sample to analyse), not a JSON value; the builders thread it
-- through as a lazy 'L.ByteString' and never call 'encode' on it. The
-- /response/ is a normal JSON object in every case.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/text-structure-apis.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.TextStructure
  ( -- * find_structure / find_field_structure / find_message_structure response
    FindStructureResponse (..),
    FindStructureFieldStats (..),
    FindStructureTopHit (..),

    -- * find_structure URI parameters
    FindStructureOptions (..),
    defaultFindStructureOptions,
    findStructureOptionsParams,

    -- * find_message_structure request body
    FindMessageStructureRequest (..),

    -- * find_message_structure URI parameters
    FindMessageStructureOptions (..),
    defaultFindMessageStructureOptions,
    findMessageStructureOptionsParams,

    -- * find_field_structure URI parameters
    FindFieldStructureOptions (..),
    defaultFindFieldStructureOptions,
    findFieldStructureOptionsParams,

    -- * test_grok_pattern request body and response
    TestGrokPatternRequest (..),
    TestGrokPatternResponse (..),
    TestGrokPatternOptions (..),
    defaultTestGrokPatternOptions,
    testGrokPatternOptionsParams,

    -- * Optics
    fsrNumLinesAnalyzedLens,
    fsrNumMessagesAnalyzedLens,
    fsrSampleStartLens,
    fsrCharsetLens,
    fsrHasByteOrderMarkerLens,
    fsrFormatLens,
    fsrNeedClientTimezoneLens,
    fsrColumnNamesLens,
    fsrHasHeaderRowLens,
    fsrDelimiterLens,
    fsrQuoteLens,
    fsrExcludeLinesPatternLens,
    fsrGrokPatternLens,
    fsrMappingsLens,
    fsrIngestPipelineLens,
    fsrFieldStatsLens,
    fsrExplanationLens,
    fssCountLens,
    fssCardinalityLens,
    fssMinValueLens,
    fssMaxValueLens,
    fssMeanValueLens,
    fssMedianValueLens,
    fssTopHitsLens,
    fthValueLens,
    fthCountLens,
    fsoCharsetLens,
    fsoColumnNamesLens,
    fsoDelimiterLens,
    fsoExplainLens,
    fsoFormatLens,
    fsoGrokPatternLens,
    fsoHasHeaderRowLens,
    fsoLinesToSampleLens,
    fsoMaxColumnsPerLineLens,
    fsoMaxSampleSizeBytesLens,
    fsoOverrideLens,
    fsoPreferIndentedLens,
    fsoQuoteLens,
    fsoShouldTrimFieldsLens,
    fsoSkipLinesLens,
    fsoTimestampFieldLens,
    fsoTimestampFormatLens,
    fmsrMessagesLens,
    fmsoCharsetLens,
    fmsoColumnNamesLens,
    fmsoDelimiterLens,
    fmsoExplainLens,
    fmsoFormatLens,
    fmsoGrokPatternLens,
    fmsoQuoteLens,
    fmsoShouldTrimFieldsLens,
    fmsoEcsCompatibilityLens,
    fmsoTimestampFieldLens,
    fmsoTimestampFormatLens,
    ffsoIndexLens,
    ffsoFieldLens,
    ffsoDocumentsToSampleLens,
    ffsoColumnNamesLens,
    ffsoDelimiterLens,
    ffsoQuoteLens,
    ffsoShouldTrimFieldsLens,
    ffsoFormatLens,
    ffsoEcsCompatibilityLens,
    ffsoGrokPatternLens,
    ffsoTimestampFieldLens,
    ffsoTimestampFormatLens,
    ffsoExplainLens,
    ffsoTimeoutLens,
    tgprGrokPatternLens,
    tgprTextLens,
    tgprMatchesLens,
    tgpoEcsCompatibilityLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Optics.Lens

-- | Top-level response body of @POST /_text_structure/find_structure@.
-- Captured live against ES 7.17.25 (basic license) on 2026-06-26. The
-- server always emits the format-classification fields
-- ('fsrNumLinesAnalyzed', 'fsrCharset', 'fsrFormat', ...); the
-- format-specific fields ('fsrColumnNames', 'fsrDelimiter',
-- 'fsrGrokPattern', ...) are present only when the inferred format
-- makes them meaningful (e.g. 'fsrColumnNames' is set for @delimited@
-- output, 'fsrGrokPattern' for @semi_structured_text@). The
-- 'fsrExplanation' array is populated only when the request opts into
-- @explain=true@.
data FindStructureResponse = FindStructureResponse
  { -- | Number of lines of the sample that the server actually looked
    -- at. Capped by 'fsoLinesToSample' / 'fsoMaxSampleSizeBytes' when
    -- set on the request.
    fsrNumLinesAnalyzed :: Maybe Int,
    -- | Number of messages analysed. For multi-line formats the server
    -- collapses line groups into a single message, so this is less
    -- than or equal to 'fsrNumLinesAnalyzed'.
    fsrNumMessagesAnalyzed :: Maybe Int,
    -- | Verbatim prefix of the sample that was classified (the server
    -- returns the first few hundred bytes so the caller can correlate
    -- the result with the input).
    fsrSampleStart :: Maybe Text,
    -- | Inferred character encoding, e.g. @"UTF-8"@.
    fsrCharset :: Maybe Text,
    -- | Whether the sample begins with a UTF byte-order marker.
    fsrHasByteOrderMarker :: Maybe Bool,
    -- | Inferred high-level format: @"delimited"@, @"ndjson"@,
    -- @"xml"@, @"semi_structured_text"@.
    fsrFormat :: Maybe Text,
    -- | Whether the server needs the client timezone to interpret
    -- timestamp fields whose format omits the offset.
    fsrNeedClientTimezone :: Maybe Bool,
    -- | @column_names@ — header row for @delimited@ output. Present
    -- only when the server detected (or was told via
    -- 'fsoColumnNames') a header.
    fsrColumnNames :: Maybe [Text],
    -- | @has_header_row@ — present only for @delimited@ output.
    fsrHasHeaderRow :: Maybe Bool,
    -- | @delimiter@ — present only for @delimited@ output.
    fsrDelimiter :: Maybe Text,
    -- | @quote@ — present only for @delimited@ output that uses a
    -- quote character.
    fsrQuote :: Maybe Text,
    -- | @exclude_lines_pattern@ — regex of lines to skip (e.g. the
    -- detected header on @delimited@ output).
    fsrExcludeLinesPattern :: Maybe Text,
    -- | @grok_pattern@ — present only for @semi_structured_text@
    -- output.
    fsrGrokPattern :: Maybe Text,
    -- | @mappings@ — suggested ES index mappings ('Value' because the
    -- shape is the free-form mapping object also accepted by
    -- @PUT /{index}/_mapping@).
    fsrMappings :: Maybe Value,
    -- | @ingest_pipeline@ — suggested ES ingest pipeline ('Value' for
    -- the same reason).
    fsrIngestPipeline :: Maybe Value,
    -- | @field_stats@ — per-field summary statistics, keyed by column
    -- name. Present when the format is @delimited@ or @ndjson@ and
    -- the sample was large enough to compute stats.
    fsrFieldStats :: Maybe (KeyMap FindStructureFieldStats),
    -- | @explanation@ — array of human-readable diagnostic strings
    -- produced by the classifier. Present only when the request set
    -- 'fsoExplain' to @Just True@.
    fsrExplanation :: Maybe [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON FindStructureResponse where
  parseJSON = withObject "FindStructureResponse" $ \o ->
    FindStructureResponse
      <$> o .:? "num_lines_analyzed"
      <*> o .:? "num_messages_analyzed"
      <*> o .:? "sample_start"
      <*> o .:? "charset"
      <*> o .:? "has_byte_order_marker"
      <*> o .:? "format"
      <*> o .:? "need_client_timezone"
      <*> o .:? "column_names"
      <*> o .:? "has_header_row"
      <*> o .:? "delimiter"
      <*> o .:? "quote"
      <*> o .:? "exclude_lines_pattern"
      <*> o .:? "grok_pattern"
      <*> o .:? "mappings"
      <*> o .:? "ingest_pipeline"
      <*> o .:? "field_stats"
      <*> o .:? "explanation"

instance ToJSON FindStructureResponse where
  toJSON FindStructureResponse {..} =
    object $
      catMaybes
        [ ("num_lines_analyzed" .=) <$> fsrNumLinesAnalyzed,
          ("num_messages_analyzed" .=) <$> fsrNumMessagesAnalyzed,
          ("sample_start" .=) <$> fsrSampleStart,
          ("charset" .=) <$> fsrCharset,
          ("has_byte_order_marker" .=) <$> fsrHasByteOrderMarker,
          ("format" .=) <$> fsrFormat,
          ("need_client_timezone" .=) <$> fsrNeedClientTimezone,
          ("column_names" .=) <$> fsrColumnNames,
          ("has_header_row" .=) <$> fsrHasHeaderRow,
          ("delimiter" .=) <$> fsrDelimiter,
          ("quote" .=) <$> fsrQuote,
          ("exclude_lines_pattern" .=) <$> fsrExcludeLinesPattern,
          ("grok_pattern" .=) <$> fsrGrokPattern,
          ("mappings" .=) <$> fsrMappings,
          ("ingest_pipeline" .=) <$> fsrIngestPipeline,
          ("field_stats" .=) <$> fsrFieldStats,
          ("explanation" .=) <$> fsrExplanation
        ]

-- | Per-field statistics returned under @field_stats@. The numeric
-- aggregates ('fssMinValue' etc.) are modelled as 'Value' because the
-- server emits them as JSON numbers for numeric/date columns and as
-- JSON strings for non-numeric columns; narrowing to 'Scientific'
-- would force a runtime parse failure on the latter. Callers that
-- know the column is numeric can use 'Data.Aeson.fromJSON' on the
-- 'Value' to recover a 'Scientific' or 'Double'.
data FindStructureFieldStats = FindStructureFieldStats
  { fssCount :: Maybe Int,
    fssCardinality :: Maybe Int,
    -- | @min_value@ — minimum value (numeric columns emit a JSON
    -- number, non-numeric a JSON string). 'Value' covers both.
    fssMinValue :: Maybe Value,
    -- | @max_value@ — maximum value. Same polymorphism as
    -- 'fssMinValue'.
    fssMaxValue :: Maybe Value,
    -- | @mean_value@ — arithmetic mean of numeric values. Absent for
    -- non-numeric columns; when present, usually a JSON number.
    fssMeanValue :: Maybe Value,
    -- | @median_value@ — median of numeric values. Absent for
    -- non-numeric columns; when present, usually a JSON number.
    fssMedianValue :: Maybe Value,
    -- | @top_hits@ — most frequent values, ordered by descending
    -- @count@. Server-capped (default 10).
    fssTopHits :: Maybe [FindStructureTopHit]
  }
  deriving stock (Eq, Show)

instance FromJSON FindStructureFieldStats where
  parseJSON = withObject "FindStructureFieldStats" $ \o ->
    FindStructureFieldStats
      <$> o .:? "count"
      <*> o .:? "cardinality"
      <*> o .:? "min_value"
      <*> o .:? "max_value"
      <*> o .:? "mean_value"
      <*> o .:? "median_value"
      <*> o .:? "top_hits"

instance ToJSON FindStructureFieldStats where
  toJSON FindStructureFieldStats {..} =
    object $
      catMaybes
        [ ("count" .=) <$> fssCount,
          ("cardinality" .=) <$> fssCardinality,
          ("min_value" .=) <$> fssMinValue,
          ("max_value" .=) <$> fssMaxValue,
          ("mean_value" .=) <$> fssMeanValue,
          ("median_value" .=) <$> fssMedianValue,
          ("top_hits" .=) <$> fssTopHits
        ]

-- | One entry of the @top_hits@ array inside a
-- 'FindStructureFieldStats'. The @value@ field is 'Value' (not
-- 'Scientific') because the server emits the original field value
-- verbatim: JSON numbers for numeric columns, JSON strings for
-- keyword/text columns, JSON booleans for boolean columns. A narrower
-- type would force a parse failure on the common case of non-numeric
-- data.
data FindStructureTopHit = FindStructureTopHit
  { -- | @value@ — the field value, exactly as the server emits it.
    fthValue :: Value,
    -- | @count@ — how often @value@ occurred in the sample.
    fthCount :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON FindStructureTopHit where
  parseJSON = withObject "FindStructureTopHit" $ \o ->
    FindStructureTopHit
      <$> o .: "value"
      <*> o .: "count"

instance ToJSON FindStructureTopHit where
  toJSON FindStructureTopHit {..} =
    object
      [ "value" .= fthValue,
        "count" .= fthCount
      ]

-- Lenses for FindStructureResponse

fsrNumLinesAnalyzedLens :: Lens' FindStructureResponse (Maybe Int)
fsrNumLinesAnalyzedLens =
  lens fsrNumLinesAnalyzed (\x y -> x {fsrNumLinesAnalyzed = y})

fsrNumMessagesAnalyzedLens :: Lens' FindStructureResponse (Maybe Int)
fsrNumMessagesAnalyzedLens =
  lens fsrNumMessagesAnalyzed (\x y -> x {fsrNumMessagesAnalyzed = y})

fsrSampleStartLens :: Lens' FindStructureResponse (Maybe Text)
fsrSampleStartLens =
  lens fsrSampleStart (\x y -> x {fsrSampleStart = y})

fsrCharsetLens :: Lens' FindStructureResponse (Maybe Text)
fsrCharsetLens = lens fsrCharset (\x y -> x {fsrCharset = y})

fsrHasByteOrderMarkerLens :: Lens' FindStructureResponse (Maybe Bool)
fsrHasByteOrderMarkerLens =
  lens fsrHasByteOrderMarker (\x y -> x {fsrHasByteOrderMarker = y})

fsrFormatLens :: Lens' FindStructureResponse (Maybe Text)
fsrFormatLens = lens fsrFormat (\x y -> x {fsrFormat = y})

fsrNeedClientTimezoneLens :: Lens' FindStructureResponse (Maybe Bool)
fsrNeedClientTimezoneLens =
  lens fsrNeedClientTimezone (\x y -> x {fsrNeedClientTimezone = y})

fsrColumnNamesLens :: Lens' FindStructureResponse (Maybe [Text])
fsrColumnNamesLens =
  lens fsrColumnNames (\x y -> x {fsrColumnNames = y})

fsrHasHeaderRowLens :: Lens' FindStructureResponse (Maybe Bool)
fsrHasHeaderRowLens =
  lens fsrHasHeaderRow (\x y -> x {fsrHasHeaderRow = y})

fsrDelimiterLens :: Lens' FindStructureResponse (Maybe Text)
fsrDelimiterLens = lens fsrDelimiter (\x y -> x {fsrDelimiter = y})

fsrQuoteLens :: Lens' FindStructureResponse (Maybe Text)
fsrQuoteLens = lens fsrQuote (\x y -> x {fsrQuote = y})

fsrExcludeLinesPatternLens :: Lens' FindStructureResponse (Maybe Text)
fsrExcludeLinesPatternLens =
  lens fsrExcludeLinesPattern (\x y -> x {fsrExcludeLinesPattern = y})

fsrGrokPatternLens :: Lens' FindStructureResponse (Maybe Text)
fsrGrokPatternLens =
  lens fsrGrokPattern (\x y -> x {fsrGrokPattern = y})

fsrMappingsLens :: Lens' FindStructureResponse (Maybe Value)
fsrMappingsLens = lens fsrMappings (\x y -> x {fsrMappings = y})

fsrIngestPipelineLens :: Lens' FindStructureResponse (Maybe Value)
fsrIngestPipelineLens =
  lens fsrIngestPipeline (\x y -> x {fsrIngestPipeline = y})

fsrFieldStatsLens ::
  Lens' FindStructureResponse (Maybe (KeyMap FindStructureFieldStats))
fsrFieldStatsLens =
  lens fsrFieldStats (\x y -> x {fsrFieldStats = y})

fsrExplanationLens :: Lens' FindStructureResponse (Maybe [Text])
fsrExplanationLens =
  lens fsrExplanation (\x y -> x {fsrExplanation = y})

-- Lenses for FindStructureFieldStats

fssCountLens :: Lens' FindStructureFieldStats (Maybe Int)
fssCountLens = lens fssCount (\x y -> x {fssCount = y})

fssCardinalityLens :: Lens' FindStructureFieldStats (Maybe Int)
fssCardinalityLens =
  lens fssCardinality (\x y -> x {fssCardinality = y})

fssMinValueLens :: Lens' FindStructureFieldStats (Maybe Value)
fssMinValueLens =
  lens fssMinValue (\x y -> x {fssMinValue = y})

fssMaxValueLens :: Lens' FindStructureFieldStats (Maybe Value)
fssMaxValueLens =
  lens fssMaxValue (\x y -> x {fssMaxValue = y})

fssMeanValueLens :: Lens' FindStructureFieldStats (Maybe Value)
fssMeanValueLens =
  lens fssMeanValue (\x y -> x {fssMeanValue = y})

fssMedianValueLens :: Lens' FindStructureFieldStats (Maybe Value)
fssMedianValueLens =
  lens fssMedianValue (\x y -> x {fssMedianValue = y})

fssTopHitsLens :: Lens' FindStructureFieldStats (Maybe [FindStructureTopHit])
fssTopHitsLens =
  lens fssTopHits (\x y -> x {fssTopHits = y})

-- Lenses for FindStructureTopHit

fthValueLens :: Lens' FindStructureTopHit Value
fthValueLens = lens fthValue (\x y -> x {fthValue = y})

fthCountLens :: Lens' FindStructureTopHit Int
fthCountLens = lens fthCount (\x y -> x {fthCount = y})

-- | URI parameters accepted by @POST /_text_structure/find_structure@.
-- Every field is 'Maybe'; 'defaultFindStructureOptions' emits no query
-- string at all, which delegates every inference to the server.
--
-- The @column_names@, @delimiter@, @has_header_row@, @format@,
-- @grok_pattern@ and @timestamp_field@ parameters are /overrides/: the
-- server applies them verbatim instead of inferring the corresponding
-- property from the sample. @override@ must be @Just True@ for the
-- server to honour an override that contradicts the inferred structure.
data FindStructureOptions = FindStructureOptions
  { -- | @charset@ — override the inferred character encoding.
    fsoCharset :: Maybe Text,
    -- | @column_names@ — override the inferred (or absent) header.
    fsoColumnNames :: Maybe [Text],
    -- | @delimiter@ — override the inferred delimiter (single character).
    fsoDelimiter :: Maybe Text,
    -- | @explain@ — when @Just True@, populate 'fsrExplanation' with the
    -- classifier's diagnostic trace.
    fsoExplain :: Maybe Bool,
    -- | @format@ — override the inferred high-level format.
    fsoFormat :: Maybe Text,
    -- | @grok_pattern@ — override the inferred grok pattern
    -- (@semi_structured_text@ only).
    fsoGrokPattern :: Maybe Text,
    -- | @has_header_row@ — override the inferred header presence
    -- (@delimited@ only).
    fsoHasHeaderRow :: Maybe Bool,
    -- | @lines_to_sample@ — cap on the number of lines to inspect.
    fsoLinesToSample :: Maybe Int,
    -- | @max_columns_per_line@ — refuse to classify a line with more
    -- columns than this (treats it as malformed).
    fsoMaxColumnsPerLine :: Maybe Int,
    -- | @max_sample_size_bytes@ — cap on the byte size of the inspected
    -- prefix.
    fsoMaxSampleSizeBytes :: Maybe Int,
    -- | @override@ — when @Just True@, accept overrides that contradict
    -- the inferred structure.
    fsoOverride :: Maybe Bool,
    -- | @prefer_indented@ — when @Just True@, group multi-line log
    -- records by indentation.
    fsoPreferIndented :: Maybe Bool,
    -- | @quote@ — override the inferred quote character (@delimited@
    -- only).
    fsoQuote :: Maybe Text,
    -- | @should_trim_fields@ — when @Just True@, trim whitespace around
    -- delimited field values.
    fsoShouldTrimFields :: Maybe Bool,
    -- | @skip_lines@ — number of leading lines to skip before
    -- classification (typically a shebang or comment block).
    fsoSkipLines :: Maybe Int,
    -- | @timestamp_field@ — name of the field to treat as the event
    -- timestamp.
    fsoTimestampField :: Maybe Text,
    -- | @timestamp_format@ — format string matching
    -- 'fsoTimestampField' values.
    fsoTimestampFormat :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'FindStructureOptions' with every parameter set to 'Nothing'. The
-- server infers everything from the sample.
defaultFindStructureOptions :: FindStructureOptions
defaultFindStructureOptions =
  FindStructureOptions
    { fsoCharset = Nothing,
      fsoColumnNames = Nothing,
      fsoDelimiter = Nothing,
      fsoExplain = Nothing,
      fsoFormat = Nothing,
      fsoGrokPattern = Nothing,
      fsoHasHeaderRow = Nothing,
      fsoLinesToSample = Nothing,
      fsoMaxColumnsPerLine = Nothing,
      fsoMaxSampleSizeBytes = Nothing,
      fsoOverride = Nothing,
      fsoPreferIndented = Nothing,
      fsoQuote = Nothing,
      fsoShouldTrimFields = Nothing,
      fsoSkipLines = Nothing,
      fsoTimestampField = Nothing,
      fsoTimestampFormat = Nothing
    }

-- | Render 'FindStructureOptions' as a @(key, value)@ list suitable
-- for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultFindStructureOptions' produces an empty list (and therefore
-- no query string).
findStructureOptionsParams :: FindStructureOptions -> [(Text, Maybe Text)]
findStructureOptionsParams FindStructureOptions {..} =
  catMaybes
    [ ("charset",) . Just <$> fsoCharset,
      ("column_names",) . Just . renderList <$> fsoColumnNames,
      ("delimiter",) . Just <$> fsoDelimiter,
      ("explain",) . Just . boolText <$> fsoExplain,
      ("format",) . Just <$> fsoFormat,
      ("grok_pattern",) . Just <$> fsoGrokPattern,
      ("has_header_row",) . Just . boolText <$> fsoHasHeaderRow,
      ("lines_to_sample",) . Just . T.pack . show <$> fsoLinesToSample,
      ("max_columns_per_line",) . Just . T.pack . show <$> fsoMaxColumnsPerLine,
      ("max_sample_size_bytes",) . Just . T.pack . show <$> fsoMaxSampleSizeBytes,
      ("override",) . Just . boolText <$> fsoOverride,
      ("prefer_indented",) . Just . boolText <$> fsoPreferIndented,
      ("quote",) . Just <$> fsoQuote,
      ("should_trim_fields",) . Just . boolText <$> fsoShouldTrimFields,
      ("skip_lines",) . Just . T.pack . show <$> fsoSkipLines,
      ("timestamp_field",) . Just <$> fsoTimestampField,
      ("timestamp_format",) . Just <$> fsoTimestampFormat
    ]
  where
    boolText True = "true"
    boolText False = "false"
    renderList = T.intercalate ","

-- Lenses for FindStructureOptions

fsoCharsetLens :: Lens' FindStructureOptions (Maybe Text)
fsoCharsetLens = lens fsoCharset (\x y -> x {fsoCharset = y})

fsoColumnNamesLens :: Lens' FindStructureOptions (Maybe [Text])
fsoColumnNamesLens =
  lens fsoColumnNames (\x y -> x {fsoColumnNames = y})

fsoDelimiterLens :: Lens' FindStructureOptions (Maybe Text)
fsoDelimiterLens = lens fsoDelimiter (\x y -> x {fsoDelimiter = y})

fsoExplainLens :: Lens' FindStructureOptions (Maybe Bool)
fsoExplainLens = lens fsoExplain (\x y -> x {fsoExplain = y})

fsoFormatLens :: Lens' FindStructureOptions (Maybe Text)
fsoFormatLens = lens fsoFormat (\x y -> x {fsoFormat = y})

fsoGrokPatternLens :: Lens' FindStructureOptions (Maybe Text)
fsoGrokPatternLens =
  lens fsoGrokPattern (\x y -> x {fsoGrokPattern = y})

fsoHasHeaderRowLens :: Lens' FindStructureOptions (Maybe Bool)
fsoHasHeaderRowLens =
  lens fsoHasHeaderRow (\x y -> x {fsoHasHeaderRow = y})

fsoLinesToSampleLens :: Lens' FindStructureOptions (Maybe Int)
fsoLinesToSampleLens =
  lens fsoLinesToSample (\x y -> x {fsoLinesToSample = y})

fsoMaxColumnsPerLineLens :: Lens' FindStructureOptions (Maybe Int)
fsoMaxColumnsPerLineLens =
  lens fsoMaxColumnsPerLine (\x y -> x {fsoMaxColumnsPerLine = y})

fsoMaxSampleSizeBytesLens :: Lens' FindStructureOptions (Maybe Int)
fsoMaxSampleSizeBytesLens =
  lens fsoMaxSampleSizeBytes (\x y -> x {fsoMaxSampleSizeBytes = y})

fsoOverrideLens :: Lens' FindStructureOptions (Maybe Bool)
fsoOverrideLens = lens fsoOverride (\x y -> x {fsoOverride = y})

fsoPreferIndentedLens :: Lens' FindStructureOptions (Maybe Bool)
fsoPreferIndentedLens =
  lens fsoPreferIndented (\x y -> x {fsoPreferIndented = y})

fsoQuoteLens :: Lens' FindStructureOptions (Maybe Text)
fsoQuoteLens = lens fsoQuote (\x y -> x {fsoQuote = y})

fsoShouldTrimFieldsLens :: Lens' FindStructureOptions (Maybe Bool)
fsoShouldTrimFieldsLens =
  lens fsoShouldTrimFields (\x y -> x {fsoShouldTrimFields = y})

fsoSkipLinesLens :: Lens' FindStructureOptions (Maybe Int)
fsoSkipLinesLens = lens fsoSkipLines (\x y -> x {fsoSkipLines = y})

fsoTimestampFieldLens :: Lens' FindStructureOptions (Maybe Text)
fsoTimestampFieldLens =
  lens fsoTimestampField (\x y -> x {fsoTimestampField = y})

fsoTimestampFormatLens :: Lens' FindStructureOptions (Maybe Text)
fsoTimestampFormatLens =
  lens fsoTimestampFormat (\x y -> x {fsoTimestampFormat = y})

------------------------------------------------------------------------------
-- find_message_structure
------------------------------------------------------------------------------

-- | Request body of @POST /_text_structure/find_message_structure@
-- (ES 7.16+, shared across 7.x\/8.x\/9.x). Unlike 'findStructure', whose
-- body is a raw text stream, this endpoint takes a JSON object whose
-- single @messages@ field is the array of log message strings to
-- classify. The response reuses 'FindStructureResponse' (the classifier
-- output is shape-compatible with @find_structure@'s).
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/find-message-structure.html>.
newtype FindMessageStructureRequest = FindMessageStructureRequest
  { fmsrMessages :: [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON FindMessageStructureRequest where
  toJSON FindMessageStructureRequest {..} =
    object ["messages" .= fmsrMessages]

instance FromJSON FindMessageStructureRequest where
  parseJSON = withObject "FindMessageStructureRequest" $ \o ->
    FindMessageStructureRequest <$> o .:? "messages" .!= []

fmsrMessagesLens :: Lens' FindMessageStructureRequest [Text]
fmsrMessagesLens =
  lens fmsrMessages (\x y -> x {fmsrMessages = y})

-- | URI parameters accepted by
-- @POST /_text_structure/find_message_structure@. This is the
-- message-classifier subset of 'FindStructureOptions': the
-- @lines_to_sample@ \/ @max_sample_size_bytes@ \/ @skip_lines@ \/ override
-- parameters do not apply (the input is an explicit message list, not a
-- byte stream), but the format, delimiter, quote, grok, timestamp and
-- @explain@ overrides do. Every field is 'Maybe';
-- 'defaultFindMessageStructureOptions' emits no query string.
data FindMessageStructureOptions = FindMessageStructureOptions
  { fmsoCharset :: Maybe Text,
    fmsoColumnNames :: Maybe [Text],
    fmsoDelimiter :: Maybe Text,
    fmsoExplain :: Maybe Bool,
    fmsoFormat :: Maybe Text,
    fmsoGrokPattern :: Maybe Text,
    fmsoQuote :: Maybe Text,
    fmsoShouldTrimFields :: Maybe Bool,
    fmsoEcsCompatibility :: Maybe Text,
    fmsoTimestampField :: Maybe Text,
    fmsoTimestampFormat :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultFindMessageStructureOptions :: FindMessageStructureOptions
defaultFindMessageStructureOptions =
  FindMessageStructureOptions
    { fmsoCharset = Nothing,
      fmsoColumnNames = Nothing,
      fmsoDelimiter = Nothing,
      fmsoExplain = Nothing,
      fmsoFormat = Nothing,
      fmsoGrokPattern = Nothing,
      fmsoQuote = Nothing,
      fmsoShouldTrimFields = Nothing,
      fmsoEcsCompatibility = Nothing,
      fmsoTimestampField = Nothing,
      fmsoTimestampFormat = Nothing
    }

findMessageStructureOptionsParams ::
  FindMessageStructureOptions -> [(Text, Maybe Text)]
findMessageStructureOptionsParams FindMessageStructureOptions {..} =
  catMaybes
    [ ("charset",) . Just <$> fmsoCharset,
      ("column_names",) . Just . renderList <$> fmsoColumnNames,
      ("delimiter",) . Just <$> fmsoDelimiter,
      ("explain",) . Just . boolText <$> fmsoExplain,
      ("format",) . Just <$> fmsoFormat,
      ("grok_pattern",) . Just <$> fmsoGrokPattern,
      ("quote",) . Just <$> fmsoQuote,
      ("should_trim_fields",) . Just . boolText <$> fmsoShouldTrimFields,
      ("ecs_compatibility",) . Just <$> fmsoEcsCompatibility,
      ("timestamp_field",) . Just <$> fmsoTimestampField,
      ("timestamp_format",) . Just <$> fmsoTimestampFormat
    ]
  where
    boolText True = "true"
    boolText False = "false"
    renderList = T.intercalate ","

fmsoCharsetLens :: Lens' FindMessageStructureOptions (Maybe Text)
fmsoCharsetLens = lens fmsoCharset (\x y -> x {fmsoCharset = y})

fmsoColumnNamesLens :: Lens' FindMessageStructureOptions (Maybe [Text])
fmsoColumnNamesLens =
  lens fmsoColumnNames (\x y -> x {fmsoColumnNames = y})

fmsoDelimiterLens :: Lens' FindMessageStructureOptions (Maybe Text)
fmsoDelimiterLens = lens fmsoDelimiter (\x y -> x {fmsoDelimiter = y})

fmsoExplainLens :: Lens' FindMessageStructureOptions (Maybe Bool)
fmsoExplainLens = lens fmsoExplain (\x y -> x {fmsoExplain = y})

fmsoFormatLens :: Lens' FindMessageStructureOptions (Maybe Text)
fmsoFormatLens = lens fmsoFormat (\x y -> x {fmsoFormat = y})

fmsoGrokPatternLens :: Lens' FindMessageStructureOptions (Maybe Text)
fmsoGrokPatternLens =
  lens fmsoGrokPattern (\x y -> x {fmsoGrokPattern = y})

fmsoQuoteLens :: Lens' FindMessageStructureOptions (Maybe Text)
fmsoQuoteLens = lens fmsoQuote (\x y -> x {fmsoQuote = y})

fmsoShouldTrimFieldsLens ::
  Lens' FindMessageStructureOptions (Maybe Bool)
fmsoShouldTrimFieldsLens =
  lens fmsoShouldTrimFields (\x y -> x {fmsoShouldTrimFields = y})

fmsoEcsCompatibilityLens :: Lens' FindMessageStructureOptions (Maybe Text)
fmsoEcsCompatibilityLens =
  lens fmsoEcsCompatibility (\x y -> x {fmsoEcsCompatibility = y})

fmsoTimestampFieldLens :: Lens' FindMessageStructureOptions (Maybe Text)
fmsoTimestampFieldLens =
  lens fmsoTimestampField (\x y -> x {fmsoTimestampField = y})

fmsoTimestampFormatLens :: Lens' FindMessageStructureOptions (Maybe Text)
fmsoTimestampFormatLens =
  lens fmsoTimestampFormat (\x y -> x {fmsoTimestampFormat = y})

------------------------------------------------------------------------------
-- find_field_structure
------------------------------------------------------------------------------

-- | URI parameters accepted by
-- @GET /_text_structure/find_field_structure@ (ES 7.16+, shared across
-- 7.x\/8.x\/9.x). Unlike the POST variants, the input is not a body but
-- a reference to an existing @index@ \/ @field@ whose stored values the
-- server samples and classifies; both are therefore required path\/query
-- inputs. The remaining fields are the same classifier overrides as
-- 'FindMessageStructureOptions' plus a @documents_to_sample@ cap and a
-- @timeout@.
data FindFieldStructureOptions = FindFieldStructureOptions
  { ffsoIndex :: Maybe Text,
    ffsoField :: Maybe Text,
    ffsoDocumentsToSample :: Maybe Int,
    ffsoColumnNames :: Maybe [Text],
    ffsoDelimiter :: Maybe Text,
    ffsoQuote :: Maybe Text,
    ffsoShouldTrimFields :: Maybe Bool,
    ffsoFormat :: Maybe Text,
    ffsoEcsCompatibility :: Maybe Text,
    ffsoGrokPattern :: Maybe Text,
    ffsoTimestampField :: Maybe Text,
    ffsoTimestampFormat :: Maybe Text,
    ffsoExplain :: Maybe Bool,
    ffsoTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultFindFieldStructureOptions :: FindFieldStructureOptions
defaultFindFieldStructureOptions =
  FindFieldStructureOptions
    { ffsoIndex = Nothing,
      ffsoField = Nothing,
      ffsoDocumentsToSample = Nothing,
      ffsoColumnNames = Nothing,
      ffsoDelimiter = Nothing,
      ffsoQuote = Nothing,
      ffsoShouldTrimFields = Nothing,
      ffsoFormat = Nothing,
      ffsoEcsCompatibility = Nothing,
      ffsoGrokPattern = Nothing,
      ffsoTimestampField = Nothing,
      ffsoTimestampFormat = Nothing,
      ffsoExplain = Nothing,
      ffsoTimeout = Nothing
    }

findFieldStructureOptionsParams ::
  FindFieldStructureOptions -> [(Text, Maybe Text)]
findFieldStructureOptionsParams FindFieldStructureOptions {..} =
  catMaybes
    [ ("index",) . Just <$> ffsoIndex,
      ("field",) . Just <$> ffsoField,
      ("documents_to_sample",) . Just . T.pack . show <$> ffsoDocumentsToSample,
      ("column_names",) . Just . renderList <$> ffsoColumnNames,
      ("delimiter",) . Just <$> ffsoDelimiter,
      ("quote",) . Just <$> ffsoQuote,
      ("should_trim_fields",) . Just . boolText <$> ffsoShouldTrimFields,
      ("format",) . Just <$> ffsoFormat,
      ("ecs_compatibility",) . Just <$> ffsoEcsCompatibility,
      ("grok_pattern",) . Just <$> ffsoGrokPattern,
      ("timestamp_field",) . Just <$> ffsoTimestampField,
      ("timestamp_format",) . Just <$> ffsoTimestampFormat,
      ("explain",) . Just . boolText <$> ffsoExplain,
      ("timeout",) . Just <$> ffsoTimeout
    ]
  where
    boolText True = "true"
    boolText False = "false"
    renderList = T.intercalate ","

ffsoIndexLens :: Lens' FindFieldStructureOptions (Maybe Text)
ffsoIndexLens = lens ffsoIndex (\x y -> x {ffsoIndex = y})

ffsoFieldLens :: Lens' FindFieldStructureOptions (Maybe Text)
ffsoFieldLens = lens ffsoField (\x y -> x {ffsoField = y})

ffsoDocumentsToSampleLens :: Lens' FindFieldStructureOptions (Maybe Int)
ffsoDocumentsToSampleLens =
  lens ffsoDocumentsToSample (\x y -> x {ffsoDocumentsToSample = y})

ffsoColumnNamesLens :: Lens' FindFieldStructureOptions (Maybe [Text])
ffsoColumnNamesLens =
  lens ffsoColumnNames (\x y -> x {ffsoColumnNames = y})

ffsoDelimiterLens :: Lens' FindFieldStructureOptions (Maybe Text)
ffsoDelimiterLens = lens ffsoDelimiter (\x y -> x {ffsoDelimiter = y})

ffsoQuoteLens :: Lens' FindFieldStructureOptions (Maybe Text)
ffsoQuoteLens = lens ffsoQuote (\x y -> x {ffsoQuote = y})

ffsoShouldTrimFieldsLens :: Lens' FindFieldStructureOptions (Maybe Bool)
ffsoShouldTrimFieldsLens =
  lens ffsoShouldTrimFields (\x y -> x {ffsoShouldTrimFields = y})

ffsoFormatLens :: Lens' FindFieldStructureOptions (Maybe Text)
ffsoFormatLens = lens ffsoFormat (\x y -> x {ffsoFormat = y})

ffsoEcsCompatibilityLens :: Lens' FindFieldStructureOptions (Maybe Text)
ffsoEcsCompatibilityLens =
  lens ffsoEcsCompatibility (\x y -> x {ffsoEcsCompatibility = y})

ffsoGrokPatternLens :: Lens' FindFieldStructureOptions (Maybe Text)
ffsoGrokPatternLens =
  lens ffsoGrokPattern (\x y -> x {ffsoGrokPattern = y})

ffsoTimestampFieldLens :: Lens' FindFieldStructureOptions (Maybe Text)
ffsoTimestampFieldLens =
  lens ffsoTimestampField (\x y -> x {ffsoTimestampField = y})

ffsoTimestampFormatLens :: Lens' FindFieldStructureOptions (Maybe Text)
ffsoTimestampFormatLens =
  lens ffsoTimestampFormat (\x y -> x {ffsoTimestampFormat = y})

ffsoExplainLens :: Lens' FindFieldStructureOptions (Maybe Bool)
ffsoExplainLens = lens ffsoExplain (\x y -> x {ffsoExplain = y})

ffsoTimeoutLens :: Lens' FindFieldStructureOptions (Maybe Text)
ffsoTimeoutLens = lens ffsoTimeout (\x y -> x {ffsoTimeout = y})

------------------------------------------------------------------------------
-- test_grok_pattern
------------------------------------------------------------------------------

-- | Request body of @POST /_text_structure/test_grok_pattern@
-- (ES 7.16+, shared across 7.x\/8.x\/9.x). The server compiles
-- @tgprGrokPattern@ and matches it against each entry of @tgprText@,
-- returning the per-input match offsets in 'TestGrokPatternResponse'.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/test-grok-pattern.html>.
data TestGrokPatternRequest = TestGrokPatternRequest
  { tgprGrokPattern :: Text,
    tgprText :: [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON TestGrokPatternRequest where
  toJSON TestGrokPatternRequest {..} =
    object
      [ "grok_pattern" .= tgprGrokPattern,
        "text" .= tgprText
      ]

instance FromJSON TestGrokPatternRequest where
  parseJSON = withObject "TestGrokPatternRequest" $ \o ->
    TestGrokPatternRequest
      <$> o .: "grok_pattern"
      <*> o .:? "text" .!= []

tgprGrokPatternLens :: Lens' TestGrokPatternRequest Text
tgprGrokPatternLens =
  lens tgprGrokPattern (\x y -> x {tgprGrokPattern = y})

tgprTextLens :: Lens' TestGrokPatternRequest [Text]
tgprTextLens = lens tgprText (\x y -> x {tgprText = y})

-- | Response body of @POST /_text_structure/test_grok_pattern@. The
-- @matches@ array has one element per input string in
-- 'tgprText'; each element is the server's match descriptor (a JSON
-- object mapping each named capture to its matched substring, plus
-- positional metadata). The element shape is intentionally opaque
-- ('Value') because it varies with the grok pattern's capture names and
-- is not worth modelling exhaustively.
data TestGrokPatternResponse = TestGrokPatternResponse
  { tgprMatches :: [Value]
  }
  deriving stock (Eq, Show)

instance ToJSON TestGrokPatternResponse where
  toJSON TestGrokPatternResponse {..} =
    object ["matches" .= tgprMatches]

instance FromJSON TestGrokPatternResponse where
  parseJSON = withObject "TestGrokPatternResponse" $ \o ->
    TestGrokPatternResponse <$> o .:? "matches" .!= []

tgprMatchesLens :: Lens' TestGrokPatternResponse [Value]
tgprMatchesLens = lens tgprMatches (\x y -> x {tgprMatches = y})

-- | URI parameters accepted by
-- @POST /_text_structure/test_grok_pattern@. The only documented
-- parameter is @ecs_compatibility@ (@disabled@ or @v1@), which selects
-- the Elastic Common Schema grok pattern set the server prepends to the
-- caller's pattern.
data TestGrokPatternOptions = TestGrokPatternOptions
  { tgpoEcsCompatibility :: Maybe Text
  }
  deriving stock (Eq, Show)

defaultTestGrokPatternOptions :: TestGrokPatternOptions
defaultTestGrokPatternOptions =
  TestGrokPatternOptions {tgpoEcsCompatibility = Nothing}

testGrokPatternOptionsParams ::
  TestGrokPatternOptions -> [(Text, Maybe Text)]
testGrokPatternOptionsParams TestGrokPatternOptions {..} =
  catMaybes
    [ ("ecs_compatibility",) . Just <$> tgpoEcsCompatibility
    ]

tgpoEcsCompatibilityLens :: Lens' TestGrokPatternOptions (Maybe Text)
tgpoEcsCompatibilityLens =
  lens tgpoEcsCompatibility (\x y -> x {tgpoEcsCompatibility = y})
