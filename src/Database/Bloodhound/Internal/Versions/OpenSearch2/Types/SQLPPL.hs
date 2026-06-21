{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch2.Types.SQLPPL
  ( SQLRequest (..),
    PPLRequest (..),
    SQLParameter (..),
    SQLCursor (..),
    SQLCursorRequest (..),
    SQLColumn (..),
    SQLResult (..),
    PPLResult,
    SQLCloseResult (..),
  )
where

import Data.Aeson
  ( FromJSON (..),
    ToJSON (..),
    Value,
    object,
    withObject,
    (.:),
    (.:?),
    (.=),
  )
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (omitNulls)

-- $schema
--
-- The OpenSearch SQL and PPL query endpoints
-- (<https://docs.opensearch.org/latest/sql-and-ppl/sql-and-ppl-api/index/>)
-- share a single Query API surface that differs only by path
-- (@POST /_plugins/_sql@ versus @POST /_plugins/_ppl@) and by the dialect of
-- the @query@ string. The response shape (a JDBC-style rowset) is identical.
--
-- /Pagination/ is SQL-only: when the request body includes a positive
-- @fetch_size@, the first response carries a 'SQLCursor' and subsequent pages
-- are fetched by POSTing a 'SQLCursorRequest' body (@{"cursor": "..."}@) to
-- the same @/_plugins/_sql@ endpoint. A continuation response omits the
-- @schema@, @total@, @size@ and @status@ fields, so every field of 'SQLResult'
-- except @datarows@ is 'Maybe'. The cursor is opaque (a @d:@-prefixed
-- server-generated token); release it with @POST /_plugins/_sql/close@.
--
-- /Wire inconsistencies./ The plugin's response-field table documents the
-- row array as @data_rows@ and the HTTP status as a String; every JSON
-- example in the same docs uses @datarows@ and an integer (@200@). We trust
-- the wire (examples) over the prose: the field is @datarows@ and 'sqlResultStatus'
-- is 'Int'.
--
-- /Format./ This module models the default @jdbc@ response format (the only
-- format whose body is the JSON shape below). The @csv@, @raw@ and @json@
-- formats return non-JSON bodies and are out of scope; callers that need
-- them should bypass these types.

-- | Request body for @POST /_plugins/_sql@. Only 'sqlRequestQuery' is
-- required; the rest are optional. @fetch_size@ requires the @jdbc@
-- response format (the default) and triggers cursor pagination; a value of
-- @0@ falls back to non-paginated. @parameters@ carries prepared-statement
-- bind variables (shown in the plugin's @_explain@ examples though absent
-- from its field table).
data SQLRequest = SQLRequest
  { sqlRequestQuery :: Text,
    sqlRequestFilter :: Maybe Value,
    sqlRequestFetchSize :: Maybe Int,
    sqlRequestParameters :: Maybe [SQLParameter]
  }
  deriving stock (Eq, Show)

instance ToJSON SQLRequest where
  toJSON SQLRequest {..} =
    omitNulls
      [ "query" .= sqlRequestQuery,
        "filter" .= sqlRequestFilter,
        "fetch_size" .= sqlRequestFetchSize,
        "parameters" .= sqlRequestParameters
      ]

instance FromJSON SQLRequest where
  parseJSON = withObject "SQLRequest" $ \v -> do
    sqlRequestQuery <- v .: "query"
    sqlRequestFilter <- v .:? "filter"
    sqlRequestFetchSize <- v .:? "fetch_size"
    sqlRequestParameters <- v .:? "parameters"
    pure SQLRequest {..}

-- | Request body for @POST /_plugins/_ppl@. PPL does not support
-- @fetch_size@ / cursor pagination (the plugin documents @fetch_size@ as
-- SQL-only), so this record has no such field.
data PPLRequest = PPLRequest
  { pplRequestQuery :: Text,
    pplRequestFilter :: Maybe Value
  }
  deriving stock (Eq, Show)

instance ToJSON PPLRequest where
  toJSON PPLRequest {..} =
    omitNulls
      [ "query" .= pplRequestQuery,
        "filter" .= pplRequestFilter
      ]

instance FromJSON PPLRequest where
  parseJSON = withObject "PPLRequest" $ \v -> do
    pplRequestQuery <- v .: "query"
    pplRequestFilter <- v .:? "filter"
    pure PPLRequest {..}

-- | A prepared-statement bind variable, as documented by the plugin's
-- @_explain@ examples: @{"type": "integer", "value": 30}@. The @type@ field
-- uses an open vocabulary (@integer@, @string@, @long@, @boolean@, ...) so
-- it is kept as 'Text' rather than a closed enum.
data SQLParameter = SQLParameter
  { sqlParameterType :: Text,
    sqlParameterValue :: Value
  }
  deriving stock (Eq, Show)

instance ToJSON SQLParameter where
  toJSON SQLParameter {..} =
    object
      [ "type" .= sqlParameterType,
        "value" .= sqlParameterValue
      ]

instance FromJSON SQLParameter where
  parseJSON = withObject "SQLParameter" $ \v -> do
    sqlParameterType <- v .: "type"
    sqlParameterValue <- v .: "value"
    pure SQLParameter {..}

-- | An opaque pagination cursor returned by paginated SQL responses. The
-- wire value is a @d:@-prefixed base64 blob; treat it as opaque and send it
-- back verbatim via 'SQLCursorRequest' or @POST /_plugins/_sql/close@.
newtype SQLCursor = SQLCursor {unSQLCursor :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

-- | Request body for cursor continuation and close requests
-- (@{"cursor": "..."}@). The server rejects a body that carries both
-- @query@ and @cursor@, so this is a distinct type from 'SQLRequest'.
newtype SQLCursorRequest = SQLCursorRequest {sqlCursorRequestCursor :: SQLCursor}
  deriving stock (Eq, Show)

instance ToJSON SQLCursorRequest where
  toJSON SQLCursorRequest {..} =
    object ["cursor" .= sqlCursorRequestCursor]

instance FromJSON SQLCursorRequest where
  parseJSON = withObject "SQLCursorRequest" $ \v -> do
    sqlCursorRequestCursor <- v .: "cursor"
    pure SQLCursorRequest {..}

-- | One column descriptor from the 'SQLResult' @schema@ array. The @type@
-- field uses an open vocabulary (@long@, @text@, @double@, @boolean@,
-- @keyword@, ...) plus user-defined types via index mappings, so it is kept
-- as 'Text' rather than a closed enum.
data SQLColumn = SQLColumn
  { sqlColumnName :: Text,
    sqlColumnType :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON SQLColumn where
  parseJSON = withObject "SQLColumn" $ \v -> do
    sqlColumnName <- v .: "name"
    sqlColumnType <- v .: "type"
    pure SQLColumn {..}

instance ToJSON SQLColumn where
  toJSON SQLColumn {..} =
    object
      [ "name" .= sqlColumnName,
        "type" .= sqlColumnType
      ]

-- | Response of @POST /_plugins/_sql@ and @POST /_plugins/_ppl@. Only
-- 'sqlResultDatarows' is present on every response (initial, continuation,
-- and final page); @schema@, @total@, @size@ and @status@ are dropped on
-- cursor-continuation pages and are therefore 'Maybe'. @cursor@ is present
-- on every page except the last. Each row in @datarows@ is a heterogeneous
-- JSON array whose cells line up with 'sqlResultSchema'; cells are kept as
-- aeson 'Value's because the column type governs interpretation, not the
-- Haskell type.
data SQLResult = SQLResult
  { sqlResultSchema :: Maybe [SQLColumn],
    sqlResultDatarows :: [[Value]],
    sqlResultTotal :: Maybe Int,
    sqlResultSize :: Maybe Int,
    sqlResultStatus :: Maybe Int,
    sqlResultCursor :: Maybe SQLCursor
  }
  deriving stock (Eq, Show)

instance FromJSON SQLResult where
  parseJSON = withObject "SQLResult" $ \v -> do
    sqlResultSchema <- v .:? "schema"
    sqlResultDatarows <- v .: "datarows"
    sqlResultTotal <- v .:? "total"
    sqlResultSize <- v .:? "size"
    sqlResultStatus <- v .:? "status"
    sqlResultCursor <- v .:? "cursor"
    pure SQLResult {..}

instance ToJSON SQLResult where
  toJSON SQLResult {..} =
    omitNulls
      [ "schema" .= sqlResultSchema,
        "datarows" .= sqlResultDatarows,
        "total" .= sqlResultTotal,
        "size" .= sqlResultSize,
        "status" .= sqlResultStatus,
        "cursor" .= sqlResultCursor
      ]

-- | PPL uses the same response shape as SQL. The alias keeps the bead's
-- acceptance signature (@pplQuery :: ... -> m PPLResult@) self-documenting
-- without duplicating aeson instances.
type PPLResult = SQLResult

-- | Response of @POST /_plugins/_sql/close@. Always @{"succeeded": true}@ on
-- a successful cursor release.
newtype SQLCloseResult = SQLCloseResult
  { sqlCloseResultSucceeded :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON SQLCloseResult where
  parseJSON = withObject "SQLCloseResult" $ \v -> do
    sqlCloseResultSucceeded <- v .: "succeeded"
    pure SQLCloseResult {..}

instance ToJSON SQLCloseResult where
  toJSON SQLCloseResult {..} =
    object ["succeeded" .= sqlCloseResultSucceeded]
