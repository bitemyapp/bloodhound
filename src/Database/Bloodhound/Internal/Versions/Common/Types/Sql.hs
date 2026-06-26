{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Sql
-- Description : Types for the Elasticsearch X-Pack SQL API
--
-- Defines the request and response shapes for the ES X-Pack SQL endpoints
-- (under @\/_sql\/*@):
--
-- * @POST /_sql@ — 'SqlRequest' → 'SqlResponse'. Executes a SQL
--   statement and returns a JDBC-style rowset; the typed 'SqlResponse'
--   decodes the JSON-family response formats (@json@, @yaml@, @cbor@,
--   @smile@). The text-family formats (@csv@, @tsv@, @txt@) are
--   non-JSON and are documented in 'SqlFormat'; callers that need them
--   should bypass the typed response and issue a raw request.
-- * @POST /_sql/translate@ — 'SqlRequest' → DSL 'Value'. Returns the
--   Elasticsearch Query DSL that the SQL statement compiles to.
-- * @POST /_sql/explain@ — 'SqlRequest' → 'Value'. Returns the
--   computational detail (execution plan) for the SQL statement.
-- * @POST /_sql/close@ — 'SqlCursor' → 'SqlCloseResponse'. Releases a
--   paginated SQL cursor early.
--
-- The SQL REST API ships in the free (basic) X-Pack tier and is
-- available across ES 7.x\/8.x\/9.x with the same wire surface, which
-- is why these types live in the Common layer alongside SLM\/ILM\/Enrich.
-- OpenSearch exposes a separate @_plugins\/_sql@ plugin with a
-- different (though conceptually similar) shape, handled by
-- "Database.Bloodhound.Internal.Versions.OpenSearch1.Types.SQLPPL".
--
-- The 'SqlRequest' body mirrors the documented 7.17 fields and carries
-- every optional field as 'Maybe' for forward-compatibility — the
-- JSON-family response shape ('SqlResponse') does the same. The
-- @translate@ and @explain@ responses are intentionally modelled as
-- opaque 'Value's (matching the CCR module precedent for freeform DSL
-- payloads); a typed schema is tracked as a follow-up.
--
-- /Naming./ Record field accessors use short acronym prefixes
-- (@sreq@, @scol@, @sresp@) rather than the type-derived @sql*@ the
-- OpenSearch 'SQLRequest'\/'SQLColumn' fields already occupy — both
-- families are re-exported into the same client namespace, so the
-- disambiguation is load-bearing. The 'FieldLens'\/optics retain the
-- longer descriptive @sql*@ names (matching the
-- 'Fleet' module's @fgcr*@\/@fleetGlobalCheckpointsResponse*@ split).
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/sql-apis.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Sql
  ( -- * Identity
    SqlQuery (..),
    SqlCursor (..),

    -- * Request body
    SqlRequest (..),
    defaultSqlRequest,
    sqlRequestQueryLens,
    sqlRequestCursorLens,
    sqlRequestFetchSizeLens,
    sqlRequestFilterLens,
    sqlRequestColumnarLens,
    sqlRequestTimeZoneLens,
    sqlRequestParamsLens,
    sqlRequestRuntimeMappingsLens,
    sqlRequestPageTimeoutLens,
    sqlRequestRequestTimeoutLens,
    sqlRequestFieldMultiValueLeniencyLens,
    sqlRequestIndexIncludeFrozenLens,
    sqlRequestKeepAliveLens,
    sqlRequestKeepOnCompletionLens,
    sqlRequestWaitForCompletionTimeoutLens,
    sqlRequestCatalogLens,

    -- * Response
    SqlColumn (..),
    sqlColumnNameLens,
    sqlColumnTypeLens,
    SqlResponse (..),
    sqlResponseColumnsLens,
    sqlResponseRowsLens,
    sqlResponseCursorLens,
    sqlResponseIdLens,
    sqlResponseIsRunningLens,
    sqlResponseIsPartialLens,

    -- * Close cursor
    SqlCloseRequest (..),
    SqlCloseResponse (..),
    sqlCloseResponseSucceededLens,

    -- * Options
    SqlFormat (..),
    sqlFormatText,
    SqlOptions (..),
    defaultSqlOptions,
    sqlOptionsFormatLens,
    sqlOptionsDelimiterLens,
    sqlOptionsParams,
  )
where

import Data.Aeson
  ( FromJSON (..),
    ToJSON (..),
    Value,
    object,
    withObject,
    (.!=),
    (.:),
    (.:?),
    (.=),
  )
import Data.Aeson.KeyMap (KeyMap)
import Data.Maybe (catMaybes)
import Data.String (IsString)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens, omitNulls)

-- | A SQL statement to execute. Wraps 'Text' so it round-trips through
-- JSON as a bare string but is distinct at the Haskell type level from
-- 'SqlCursor', index names and other 'Text'-newtypes. The ES parser
-- accepts any ANSI-SQL dialect understood by X-Pack SQL.
newtype SqlQuery = SqlQuery {unSqlQuery :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | An opaque cursor token returned by 'SqlResponse' when the request
-- opts into pagination via a positive 'sreqFetchSize'. Pass it back
-- inside a 'SqlRequest' (or a 'SqlCloseRequest' to release early).
-- The token is server-generated (a @d:@-prefixed base64 blob on ES);
-- treat it as opaque. @unSqlCursor@ is distinct at the type level from
-- the OpenSearch plugin's @unSQLCursor@ (camelCase versus all-caps).
newtype SqlCursor = SqlCursor {unSqlCursor :: Text}
  deriving newtype (Eq, Show, Ord, IsString, ToJSON, FromJSON)

-- | Request body for @POST /_sql@, @POST /_sql/translate@ and
-- @POST /_sql/explain@. Only 'sreqQuery' is required for a fresh
-- query; when 'sreqCursor' is set the server only honours
-- 'sreqColumnar' and 'sreqTimeZone' and ignores the other fields. The
-- optional fields match the ES 7.17 documentation verbatim.
data SqlRequest = SqlRequest
  { sreqQuery :: Maybe SqlQuery,
    sreqCursor :: Maybe SqlCursor,
    sreqFetchSize :: Maybe Int,
    sreqFilter :: Maybe Value,
    sreqColumnar :: Maybe Bool,
    sreqTimeZone :: Maybe Text,
    sreqParams :: Maybe [Value],
    sreqRuntimeMappings :: Maybe (KeyMap Value),
    sreqPageTimeout :: Maybe Text,
    sreqRequestTimeout :: Maybe Text,
    sreqFieldMultiValueLeniency :: Maybe Bool,
    sreqIndexIncludeFrozen :: Maybe Bool,
    sreqKeepAlive :: Maybe Text,
    sreqKeepOnCompletion :: Maybe Bool,
    sreqWaitForCompletionTimeout :: Maybe Text,
    sreqCatalog :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | A 'SqlRequest' carrying only the required query. Every other field
-- is 'Nothing' and omitted from the encoded body.
defaultSqlRequest :: SqlQuery -> SqlRequest
defaultSqlRequest q =
  SqlRequest
    { sreqQuery = Just q,
      sreqCursor = Nothing,
      sreqFetchSize = Nothing,
      sreqFilter = Nothing,
      sreqColumnar = Nothing,
      sreqTimeZone = Nothing,
      sreqParams = Nothing,
      sreqRuntimeMappings = Nothing,
      sreqPageTimeout = Nothing,
      sreqRequestTimeout = Nothing,
      sreqFieldMultiValueLeniency = Nothing,
      sreqIndexIncludeFrozen = Nothing,
      sreqKeepAlive = Nothing,
      sreqKeepOnCompletion = Nothing,
      sreqWaitForCompletionTimeout = Nothing,
      sreqCatalog = Nothing
    }

instance ToJSON SqlRequest where
  toJSON SqlRequest {..} =
    omitNulls $
      catMaybes
        [ ("query" .=) <$> sreqQuery,
          ("cursor" .=) <$> sreqCursor,
          ("fetch_size" .=) <$> sreqFetchSize,
          ("filter" .=) <$> sreqFilter,
          ("columnar" .=) <$> sreqColumnar,
          ("time_zone" .=) <$> sreqTimeZone,
          ("params" .=) <$> sreqParams,
          ("runtime_mappings" .=) <$> sreqRuntimeMappings,
          ("page_timeout" .=) <$> sreqPageTimeout,
          ("request_timeout" .=) <$> sreqRequestTimeout,
          ("field_multi_value_leniency" .=) <$> sreqFieldMultiValueLeniency,
          ("index_include_frozen" .=) <$> sreqIndexIncludeFrozen,
          ("keep_alive" .=) <$> sreqKeepAlive,
          ("keep_on_completion" .=) <$> sreqKeepOnCompletion,
          ("wait_for_completion_timeout" .=) <$> sreqWaitForCompletionTimeout,
          ("catalog" .=) <$> sreqCatalog
        ]

instance FromJSON SqlRequest where
  parseJSON = withObject "SqlRequest" $ \v -> do
    sreqQuery <- v .:? "query"
    sreqCursor <- v .:? "cursor"
    sreqFetchSize <- v .:? "fetch_size"
    sreqFilter <- v .:? "filter"
    sreqColumnar <- v .:? "columnar"
    sreqTimeZone <- v .:? "time_zone"
    sreqParams <- v .:? "params"
    sreqRuntimeMappings <- v .:? "runtime_mappings"
    sreqPageTimeout <- v .:? "page_timeout"
    sreqRequestTimeout <- v .:? "request_timeout"
    sreqFieldMultiValueLeniency <- v .:? "field_multi_value_leniency"
    sreqIndexIncludeFrozen <- v .:? "index_include_frozen"
    sreqKeepAlive <- v .:? "keep_alive"
    sreqKeepOnCompletion <- v .:? "keep_on_completion"
    sreqWaitForCompletionTimeout <- v .:? "wait_for_completion_timeout"
    sreqCatalog <- v .:? "catalog"
    pure SqlRequest {..}

-- | A single column descriptor in a 'SqlResponse'. ES pairs each
-- column @name@ with a @type@ string drawn from the X-Pack SQL type
-- lattice (@boolean@, @byte@, @integer@, @keyword@, @text@, @date@,
-- @datetime@, @double@, @ip@, @geo_point@, @nested@, @object@, ...);
-- the literal is carried as 'Text' so unknown future types survive a
-- round-trip.
data SqlColumn = SqlColumn
  { scolName :: Text,
    scolType :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON SqlColumn where
  toJSON SqlColumn {..} =
    object
      [ "name" .= scolName,
        "type" .= scolType
      ]

instance FromJSON SqlColumn where
  parseJSON = withObject "SqlColumn" $ \v -> do
    scolName <- v .: "name"
    scolType <- v .: "type"
    pure SqlColumn {..}

-- | JSON-family response body of @POST /_sql@. The 'srespRows' matrix
-- is a list of rows, each a list of opaque JSON 'Value's (SQL values
-- are encoded with their native JSON representation — numbers,
-- strings, booleans, null, and arrays\/objects for @nested@\/@object@
-- columns). 'srespCursor' is present only when paginating (the server
-- omits it on the final page). The @id@, @is_running@ and @is_partial@
-- fields appear only on async \/ saved-sync responses.
--
-- /Columnar caveat./ When the request sets 'sreqColumnar' to 'True',
-- the server lays the data out per-column under a @values@ field
-- rather than per-row under @rows@. The typed decoder does not
-- transpose @values@ into 'srespRows' (it only reads @rows@), so a
-- columnar response will have 'srespRows' = @[]@. Callers that need
-- columnar data should keep 'sreqColumnar' at its default 'Nothing'
-- (the server treats absence as @false@) or decode the raw response
-- themselves.
data SqlResponse = SqlResponse
  { srespColumns :: Maybe [SqlColumn],
    srespRows :: [[Value]],
    srespCursor :: Maybe SqlCursor,
    srespId :: Maybe Text,
    srespIsRunning :: Maybe Bool,
    srespIsPartial :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance FromJSON SqlResponse where
  parseJSON = withObject "SqlResponse" $ \v -> do
    srespColumns <- v .:? "columns"
    srespRows <- v .:? "rows" .!= []
    srespCursor <- v .:? "cursor"
    srespId <- v .:? "id"
    srespIsRunning <- v .:? "is_running"
    srespIsPartial <- v .:? "is_partial"
    pure SqlResponse {..}

-- | Request body for @POST /_sql/close@. Carries the 'SqlCursor' to
-- release. The ES docs accept either @{\"cursor\": \"...\"}@ or a bare
-- cursor string; we always encode the object form (the documented
-- shape).
newtype SqlCloseRequest = SqlCloseRequest
  { unSqlCloseRequest :: SqlCursor
  }
  deriving stock (Eq, Show)

instance ToJSON SqlCloseRequest where
  toJSON (SqlCloseRequest c) =
    object ["cursor" .= c]

instance FromJSON SqlCloseRequest where
  parseJSON = withObject "SqlCloseRequest" $ \v ->
    SqlCloseRequest <$> v .: "cursor"

-- | Response body of @POST /_sql/close@. ES returns
-- @{\"succeeded\": true}@ on success and @{\"succeeded\": false,
-- \"error\": ...}@ on failure; the error object is not modelled —
-- 'StatusDependant' routing surfaces failures as 'EsError' before
-- this type is decoded.
newtype SqlCloseResponse = SqlCloseResponse
  { scloseSucceeded :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON SqlCloseResponse where
  parseJSON = withObject "SqlCloseResponse" $ \v ->
    SqlCloseResponse <$> v .: "succeeded"

-- | The @format@ query parameter accepted by @POST /_sql@. The
-- JSON-family formats ('SqlFormatJson', 'SqlFormatYaml',
-- 'SqlFormatCbor', 'SqlFormatSmile') all decode to the same
-- 'SqlResponse' shape via 'FromJSON'. The text-family formats
-- ('SqlFormatCsv', 'SqlFormatTsv', 'SqlFormatTxt') return non-JSON
-- bodies and will fail the typed 'SqlResponse' decoder — callers that
-- need them should bypass the typed request and issue a raw HTTP call.
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/sql-rest-format.html>.
data SqlFormat
  = SqlFormatJson
  | SqlFormatYaml
  | SqlFormatCbor
  | SqlFormatSmile
  | SqlFormatCsv
  | SqlFormatTsv
  | SqlFormatTxt
  deriving stock (Eq, Show, Enum, Bounded)

-- | The wire spelling ES expects for a 'SqlFormat' in the @format@
-- query parameter (or the @Accept@ header).
sqlFormatText :: SqlFormat -> Text
sqlFormatText = \case
  SqlFormatJson -> "json"
  SqlFormatYaml -> "yaml"
  SqlFormatCbor -> "cbor"
  SqlFormatSmile -> "smile"
  SqlFormatCsv -> "csv"
  SqlFormatTsv -> "tsv"
  SqlFormatTxt -> "txt"

-- | URI parameters accepted by @POST /_sql@. Both fields are optional
-- (the server defaults to the @json@ format and the @,@ delimiter).
-- 'defaultSqlOptions' reproduces the server defaults and encodes to no
-- query string. The @delimiter@ parameter is only honoured by ES when
-- the format is @csv@.
data SqlOptions = SqlOptions
  { soptsFormat :: Maybe SqlFormat,
    soptsDelimiter :: Maybe Char
  }
  deriving stock (Eq, Show)

-- | An empty options record — encodes to no query string, reproducing
-- the parameterless server-default call (JSON format, @,@ delimiter).
defaultSqlOptions :: SqlOptions
defaultSqlOptions =
  SqlOptions
    { soptsFormat = Nothing,
      soptsDelimiter = Nothing
    }

-- | Render a 'SqlOptions' as a @(key, value)@ list for 'withQueries'.
-- 'Nothing' fields are omitted.
sqlOptionsParams :: SqlOptions -> [(Text, Maybe Text)]
sqlOptionsParams SqlOptions {..} =
  catMaybes
    [ ("format",) . Just . sqlFormatText <$> soptsFormat,
      ("delimiter",) . Just . T.singleton <$> soptsDelimiter
    ]

------------------------------------------------------------------------------
-- Lenses
------------------------------------------------------------------------------

sqlRequestQueryLens :: Lens' SqlRequest (Maybe SqlQuery)
sqlRequestQueryLens =
  lens sreqQuery (\x y -> x {sreqQuery = y})

sqlRequestCursorLens :: Lens' SqlRequest (Maybe SqlCursor)
sqlRequestCursorLens =
  lens sreqCursor (\x y -> x {sreqCursor = y})

sqlRequestFetchSizeLens :: Lens' SqlRequest (Maybe Int)
sqlRequestFetchSizeLens =
  lens sreqFetchSize (\x y -> x {sreqFetchSize = y})

sqlRequestFilterLens :: Lens' SqlRequest (Maybe Value)
sqlRequestFilterLens =
  lens sreqFilter (\x y -> x {sreqFilter = y})

sqlRequestColumnarLens :: Lens' SqlRequest (Maybe Bool)
sqlRequestColumnarLens =
  lens sreqColumnar (\x y -> x {sreqColumnar = y})

sqlRequestTimeZoneLens :: Lens' SqlRequest (Maybe Text)
sqlRequestTimeZoneLens =
  lens sreqTimeZone (\x y -> x {sreqTimeZone = y})

sqlRequestParamsLens :: Lens' SqlRequest (Maybe [Value])
sqlRequestParamsLens =
  lens sreqParams (\x y -> x {sreqParams = y})

sqlRequestRuntimeMappingsLens :: Lens' SqlRequest (Maybe (KeyMap Value))
sqlRequestRuntimeMappingsLens =
  lens sreqRuntimeMappings (\x y -> x {sreqRuntimeMappings = y})

sqlRequestPageTimeoutLens :: Lens' SqlRequest (Maybe Text)
sqlRequestPageTimeoutLens =
  lens sreqPageTimeout (\x y -> x {sreqPageTimeout = y})

sqlRequestRequestTimeoutLens :: Lens' SqlRequest (Maybe Text)
sqlRequestRequestTimeoutLens =
  lens sreqRequestTimeout (\x y -> x {sreqRequestTimeout = y})

sqlRequestFieldMultiValueLeniencyLens :: Lens' SqlRequest (Maybe Bool)
sqlRequestFieldMultiValueLeniencyLens =
  lens
    sreqFieldMultiValueLeniency
    (\x y -> x {sreqFieldMultiValueLeniency = y})

sqlRequestIndexIncludeFrozenLens :: Lens' SqlRequest (Maybe Bool)
sqlRequestIndexIncludeFrozenLens =
  lens
    sreqIndexIncludeFrozen
    (\x y -> x {sreqIndexIncludeFrozen = y})

sqlRequestKeepAliveLens :: Lens' SqlRequest (Maybe Text)
sqlRequestKeepAliveLens =
  lens sreqKeepAlive (\x y -> x {sreqKeepAlive = y})

sqlRequestKeepOnCompletionLens :: Lens' SqlRequest (Maybe Bool)
sqlRequestKeepOnCompletionLens =
  lens sreqKeepOnCompletion (\x y -> x {sreqKeepOnCompletion = y})

sqlRequestWaitForCompletionTimeoutLens :: Lens' SqlRequest (Maybe Text)
sqlRequestWaitForCompletionTimeoutLens =
  lens
    sreqWaitForCompletionTimeout
    (\x y -> x {sreqWaitForCompletionTimeout = y})

sqlRequestCatalogLens :: Lens' SqlRequest (Maybe Text)
sqlRequestCatalogLens =
  lens sreqCatalog (\x y -> x {sreqCatalog = y})

sqlColumnNameLens :: Lens' SqlColumn Text
sqlColumnNameLens =
  lens scolName (\x y -> x {scolName = y})

sqlColumnTypeLens :: Lens' SqlColumn Text
sqlColumnTypeLens =
  lens scolType (\x y -> x {scolType = y})

sqlResponseColumnsLens :: Lens' SqlResponse (Maybe [SqlColumn])
sqlResponseColumnsLens =
  lens srespColumns (\x y -> x {srespColumns = y})

sqlResponseRowsLens :: Lens' SqlResponse [[Value]]
sqlResponseRowsLens =
  lens srespRows (\x y -> x {srespRows = y})

sqlResponseCursorLens :: Lens' SqlResponse (Maybe SqlCursor)
sqlResponseCursorLens =
  lens srespCursor (\x y -> x {srespCursor = y})

sqlResponseIdLens :: Lens' SqlResponse (Maybe Text)
sqlResponseIdLens =
  lens srespId (\x y -> x {srespId = y})

sqlResponseIsRunningLens :: Lens' SqlResponse (Maybe Bool)
sqlResponseIsRunningLens =
  lens srespIsRunning (\x y -> x {srespIsRunning = y})

sqlResponseIsPartialLens :: Lens' SqlResponse (Maybe Bool)
sqlResponseIsPartialLens =
  lens srespIsPartial (\x y -> x {srespIsPartial = y})

sqlCloseResponseSucceededLens :: Lens' SqlCloseResponse Bool
sqlCloseResponseSucceededLens =
  lens scloseSucceeded (\x y -> x {scloseSucceeded = y})

sqlOptionsFormatLens :: Lens' SqlOptions (Maybe SqlFormat)
sqlOptionsFormatLens =
  lens soptsFormat (\x y -> x {soptsFormat = y})

sqlOptionsDelimiterLens :: Lens' SqlOptions (Maybe Char)
sqlOptionsDelimiterLens =
  lens soptsDelimiter (\x y -> x {soptsDelimiter = y})
