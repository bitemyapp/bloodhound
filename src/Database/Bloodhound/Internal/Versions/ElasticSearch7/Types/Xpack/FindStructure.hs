{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.FindStructure
--
-- Request and response types for the @POST /_text_structure/find_structure@
-- endpoint, which inspects a sample of plain-text / NDJSON data and infers
-- its structure (format, charset, delimiter, column names, suggested ES
-- mappings and ingest pipeline, per-field stats).
--
-- The endpoint lives under the X-Pack feature flag in older 7.x releases
-- but is part of the @text_structure@ module shipped with the basic
-- (free) license tier on ES 7.17, so calls against an OpenSearch cluster
-- will fail at runtime. The types are nevertheless hosted under the
-- ES7 @Xpack@ subtree because the feature is ES-only.
--
-- Unlike most JSON-bodied endpoints, the /request/ body is a raw
-- plain-text or NDJSON stream (the sample to analyse), not a JSON value.
-- The builder therefore threads the body through as a lazy
-- 'L.ByteString' and never calls 'encode' on it; the /response/ is a
-- normal JSON object.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/find-structure.html>.
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.FindStructure
  ( -- * Response
    FindStructureResponse (..),
    FindStructureFieldStats (..),
    FindStructureTopHit (..),

    -- * URI parameters
    FindStructureOptions (..),
    defaultFindStructureOptions,
    findStructureOptionsParams,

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
