{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.DataStream
-- Description : Types for representing Elasticsearch Data Streams
--
-- Defines the request/response shapes for ES Data Streams ('DataStream',
-- 'DataStreamName', 'DataStreamStatus', 'DataStreamTimestampField',
-- 'DataStreamIndex', 'GetDataStreamsResponse'). 'DataStreamInfo' is a
-- type alias for 'DataStream' matching the naming used by the
-- @GET /_data_stream@ endpoint (see 'Database.Bloodhound.ElasticSearch7.Client.getDataStreams').
--
-- The wire format for Data Streams is identical across ES 7.x, 8.x and
-- 9.x, so these types are re-exported unchanged from
-- "Database.Bloodhound.ElasticSearch8.Types" and
-- "Database.Bloodhound.ElasticSearch9.Types". Full Data Streams API
-- coverage (PUT, POST, HEAD, DELETE, _stats, _migrate, _promote,
-- lifecycle) is tracked in bead @bloodhound-ief@.
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.DataStream
  ( DataStreamName (..),
    DataStream (..),
    DataStreamInfo,
    DataStreamStatus (..),
    DataStreamTimestampField (..),
    DataStreamIndex (..),
    GetDataStreamsResponse (..),
    dataStreamNameLens,
    dataStreamTimestampFieldLens,
    dataStreamIndicesLens,
    dataStreamGenerationLens,
    dataStreamStatusLens,
    dataStreamTemplateLens,
    dataStreamIlmPolicyLens,
    dataStreamHiddenLens,
  )
where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Indices (TemplateName)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes (IndexName)
import GHC.Generics

newtype DataStreamName = DataStreamName Text deriving newtype (Eq, Show, ToJSON, FromJSON)

data DataStreamStatus = Green | Yellow | Red
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamStatus where
  parseJSON = withText "DataStreamStatus" $ \t -> case t of
    "GREEN" -> return Green
    "YELLOW" -> return Yellow
    "RED" -> return Red
    _ -> fail "Invalid DataStreamStatus"

instance ToJSON DataStreamStatus where
  toJSON Green = "GREEN"
  toJSON Yellow = "YELLOW"
  toJSON Red = "RED"

newtype DataStreamTimestampField = DataStreamTimestampField
  { dataStreamTimestampFieldName :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamTimestampField where
  parseJSON = withObject "DataStreamTimestampField" $ \o ->
    DataStreamTimestampField <$> o .: "name"

instance ToJSON DataStreamTimestampField where
  toJSON (DataStreamTimestampField name) = object ["name" .= name]

data DataStreamIndex = DataStreamIndex
  { dataStreamIndexName :: IndexName,
    dataStreamIndexUuid :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStreamIndex where
  parseJSON = withObject "DataStreamIndex" $ \o ->
    DataStreamIndex
      <$> o .: "index_name"
      <*> o .: "index_uuid"

instance ToJSON DataStreamIndex where
  toJSON DataStreamIndex {..} =
    object
      [ "index_name" .= dataStreamIndexName,
        "index_uuid" .= dataStreamIndexUuid
      ]

data DataStream = DataStream
  { dataStreamName :: DataStreamName,
    dataStreamTimestampField :: DataStreamTimestampField,
    dataStreamIndices :: [DataStreamIndex],
    dataStreamGeneration :: Int,
    dataStreamStatus :: DataStreamStatus,
    dataStreamTemplate :: TemplateName,
    dataStreamIlmPolicy :: Maybe Text,
    dataStreamHidden :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON DataStream where
  parseJSON = withObject "DataStream" $ \o ->
    DataStream
      <$> o .: "name"
      <*> o .: "timestamp_field"
      <*> o .: "indices"
      <*> o .: "generation"
      <*> o .: "status"
      <*> o .: "template"
      <*> o .:? "ilm_policy"
      <*> o .: "hidden"

instance ToJSON DataStream where
  toJSON DataStream {..} =
    object
      [ "name" .= dataStreamName,
        "timestamp_field" .= dataStreamTimestampField,
        "indices" .= dataStreamIndices,
        "generation" .= dataStreamGeneration,
        "status" .= dataStreamStatus,
        "template" .= dataStreamTemplate,
        "ilm_policy" .= dataStreamIlmPolicy,
        "hidden" .= dataStreamHidden
      ]

-- | Convenience alias for 'DataStream' matching the @GET /_data_stream@
-- response vocabulary (each entry in the @data_streams@ array is an
-- \"info\" record for one stream). The two names refer to the same type
-- and are interchangeable.
type DataStreamInfo = DataStream

newtype GetDataStreamsResponse = GetDataStreamsResponse
  { dataStreams :: [DataStream]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON GetDataStreamsResponse where
  parseJSON = withObject "GetDataStreamsResponse" $ \o ->
    GetDataStreamsResponse <$> o .: "data_streams"

instance ToJSON GetDataStreamsResponse where
  toJSON (GetDataStreamsResponse streams) = object ["data_streams" .= streams]

-- Lenses

dataStreamNameLens :: Lens' DataStream DataStreamName
dataStreamNameLens = lens dataStreamName (\x y -> x {dataStreamName = y})

dataStreamTimestampFieldLens :: Lens' DataStream DataStreamTimestampField
dataStreamTimestampFieldLens = lens dataStreamTimestampField (\x y -> x {dataStreamTimestampField = y})

dataStreamIndicesLens :: Lens' DataStream [DataStreamIndex]
dataStreamIndicesLens = lens dataStreamIndices (\x y -> x {dataStreamIndices = y})

dataStreamGenerationLens :: Lens' DataStream Int
dataStreamGenerationLens = lens dataStreamGeneration (\x y -> x {dataStreamGeneration = y})

dataStreamStatusLens :: Lens' DataStream DataStreamStatus
dataStreamStatusLens = lens dataStreamStatus (\x y -> x {dataStreamStatus = y})

dataStreamTemplateLens :: Lens' DataStream TemplateName
dataStreamTemplateLens = lens dataStreamTemplate (\x y -> x {dataStreamTemplate = y})

dataStreamIlmPolicyLens :: Lens' DataStream (Maybe Text)
dataStreamIlmPolicyLens = lens dataStreamIlmPolicy (\x y -> x {dataStreamIlmPolicy = y})

dataStreamHiddenLens :: Lens' DataStream Bool
dataStreamHiddenLens = lens dataStreamHidden (\x y -> x {dataStreamHidden = y})
