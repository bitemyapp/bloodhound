{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.EsQueryLanguage
  ( ESQLRequest (..),
    ESQLResult (..),
    ESQLColumn (..),
    esqlQueryLens,
    esqlLocaleLens,
    esqlTimeZoneLens,
    esqlFieldMultiValueLeniencyLens,
    esqlFilterLens,
    esqlParamsLens,
    esqlIsRunningLens,
    esqlColumnsLens,
    esqlValuesLens,
    esqlTookLens,
    esqlTotalRowsLens,
    esqlColumnNameLens,
    esqlColumnTypeLens,
  )
where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Query (Filter)

-- | Request body for the ES|QL @POST /_query@ API (Elasticsearch 8.11+).
--
-- Only 'esqlQuery' is required; it holds the ES|QL pipe-language source
-- (e.g. @"FROM logs | LIMIT 10"@). Optional fields are forwarded verbatim
-- to the server and rendered as JSON @null@-dropped keys.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-rest.html>.
data ESQLRequest = ESQLRequest
  { esqlQuery :: Text,
    esqlLocale :: Maybe Text,
    esqlTimeZone :: Maybe Text,
    esqlFieldMultiValueLeniency :: Maybe Bool,
    esqlFilter :: Maybe Filter,
    esqlParams :: Maybe [Value]
  }
  deriving stock (Eq, Show)

instance ToJSON ESQLRequest where
  toJSON ESQLRequest {..} =
    omitNulls
      [ "query" .= esqlQuery,
        "locale" .= esqlLocale,
        "time_zone" .= esqlTimeZone,
        "field_multi_value_leniency" .= esqlFieldMultiValueLeniency,
        "filter" .= esqlFilter,
        "params" .= esqlParams
      ]

instance FromJSON ESQLRequest where
  parseJSON (Object o) =
    ESQLRequest
      <$> o .: "query"
      <*> o .:? "locale"
      <*> o .:? "time_zone"
      <*> o .:? "field_multi_value_leniency"
      <*> o .:? "filter"
      <*> o .:? "params"
  parseJSON x = typeMismatch "ESQLRequest" x

esqlQueryLens :: Lens' ESQLRequest Text
esqlQueryLens = lens esqlQuery (\x y -> x {esqlQuery = y})

esqlLocaleLens :: Lens' ESQLRequest (Maybe Text)
esqlLocaleLens = lens esqlLocale (\x y -> x {esqlLocale = y})

esqlTimeZoneLens :: Lens' ESQLRequest (Maybe Text)
esqlTimeZoneLens = lens esqlTimeZone (\x y -> x {esqlTimeZone = y})

esqlFieldMultiValueLeniencyLens :: Lens' ESQLRequest (Maybe Bool)
esqlFieldMultiValueLeniencyLens =
  lens esqlFieldMultiValueLeniency (\x y -> x {esqlFieldMultiValueLeniency = y})

esqlFilterLens :: Lens' ESQLRequest (Maybe Filter)
esqlFilterLens = lens esqlFilter (\x y -> x {esqlFilter = y})

esqlParamsLens :: Lens' ESQLRequest (Maybe [Value])
esqlParamsLens = lens esqlParams (\x y -> x {esqlParams = y})

-- | Column descriptor in an 'ESQLResult'. The server emits a @type@ string
-- such as @"long"@, @"keyword"@, @"text"@, @"double"@, @"date"@, etc.
data ESQLColumn = ESQLColumn
  { esqlColumnName :: Text,
    esqlColumnType :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON ESQLColumn where
  toJSON ESQLColumn {..} =
    object
      [ "name" .= esqlColumnName,
        "type" .= esqlColumnType
      ]

instance FromJSON ESQLColumn where
  parseJSON (Object o) =
    ESQLColumn
      <$> o .: "name"
      <*> o .: "type"
  parseJSON x = typeMismatch "ESQLColumn" x

esqlColumnNameLens :: Lens' ESQLColumn Text
esqlColumnNameLens = lens esqlColumnName (\x y -> x {esqlColumnName = y})

esqlColumnTypeLens :: Lens' ESQLColumn Text
esqlColumnTypeLens = lens esqlColumnType (\x y -> x {esqlColumnType = y})

-- | Response body for the ES|QL @POST /_query@ API.
--
-- The synchronous endpoint omits 'esqlIsRunning' and 'esqlTotalRows' (the
-- query is already complete and counted). The same record shape is reused by
-- the async @/_query/async@ endpoints (tracked in sibling beads), where
-- 'esqlIsRunning' may be @true@ and 'esqlColumns'/'esqlValues' absent until
-- completion.
data ESQLResult = ESQLResult
  { esqlIsRunning :: Maybe Bool,
    esqlColumns :: Maybe [ESQLColumn],
    esqlValues :: Maybe [[Value]],
    esqlTook :: Maybe Int,
    esqlTotalRows :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON ESQLResult where
  toJSON ESQLResult {..} =
    omitNulls
      [ "is_running" .= esqlIsRunning,
        "columns" .= esqlColumns,
        "values" .= esqlValues,
        "took" .= esqlTook,
        "total_rows" .= esqlTotalRows
      ]

instance FromJSON ESQLResult where
  parseJSON (Object o) =
    ESQLResult
      <$> o .:? "is_running"
      <*> o .:? "columns"
      <*> o .:? "values"
      <*> o .:? "took"
      <*> o .:? "total_rows"
  parseJSON x = typeMismatch "ESQLResult" x

esqlIsRunningLens :: Lens' ESQLResult (Maybe Bool)
esqlIsRunningLens = lens esqlIsRunning (\x y -> x {esqlIsRunning = y})

esqlColumnsLens :: Lens' ESQLResult (Maybe [ESQLColumn])
esqlColumnsLens = lens esqlColumns (\x y -> x {esqlColumns = y})

esqlValuesLens :: Lens' ESQLResult (Maybe [[Value]])
esqlValuesLens = lens esqlValues (\x y -> x {esqlValues = y})

esqlTookLens :: Lens' ESQLResult (Maybe Int)
esqlTookLens = lens esqlTook (\x y -> x {esqlTook = y})

esqlTotalRowsLens :: Lens' ESQLResult (Maybe Int)
esqlTotalRowsLens = lens esqlTotalRows (\x y -> x {esqlTotalRows = y})
