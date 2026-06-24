{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch3.Types.KnnTrain
  ( KnnTrainingMethod (..),
    KnnTrainingRequest (..),
    KnnTrainResponse (..),
  )
where

import Data.Aeson
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Knn (OpenSearchKnnEngine)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( FieldName,
    IndexName,
  )

-- $schema
--
-- The k-NN plugin Train Model API
-- (<https://docs.opensearch.org/latest/vector-search/api/knn/#train-a-model>,
-- @POST /_plugins/_knn/models/{model_id}/_train@) trains a native library
-- model (FAISS IVF, IVF with PQ encoder, ...) from the vectors stored in a
-- @knn_vector@ field of a training index. Only methods that require training
-- are eligible; HNSW/Lucene do not. Training is asynchronous: the request
-- returns as soon as training is scheduled, carrying only the @model_id@;
-- the caller polls 'Database.Bloodhound.OpenSearch3.Client.getKnnModel' to
-- observe the @state@ transition from @training@ to @created@ (success) or
-- @failed@ (with the @error@ field populated).
--
-- The request body is a flat object with four required fields
-- (@training_index@, @training_field@, @dimension@, @method@) and four
-- optional fields (@space_type@, @max_training_vector_count@, @search_size@,
-- @description@). The @method@ sub-object reuses the standard k-NN method
-- schema (@name@, @engine@, @space_type@, @parameters@); its @parameters@
-- are deeply nested and engine-specific (e.g. @nlist@, an @encoder@ with
-- its own @parameters@), so they are kept as an opaque aeson 'Value' on the
-- Haskell side — the same passthrough strategy used for
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Knn.KnnInnerHits' and
-- @registerModelConnector@.

-- | The @method@ sub-object of 'KnnTrainingRequest'. Names the training
-- algorithm and its native engine; @parameters@ carries the deeply nested
-- engine-specific knobs (e.g. @{"nlist": 128, "encoder": {...}}@) and is
-- therefore kept as an opaque 'Value'. The @space_type@ may be set here or
-- at the top level of 'KnnTrainingRequest'; the two are alternative
-- locations for the same field.
data KnnTrainingMethod = KnnTrainingMethod
  { knnTrainingMethodName :: Text,
    knnTrainingMethodEngine :: OpenSearchKnnEngine,
    knnTrainingMethodSpaceType :: Maybe Text,
    knnTrainingMethodParameters :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON KnnTrainingMethod where
  parseJSON = withObject "KnnTrainingMethod" $ \v -> do
    knnTrainingMethodName <- v .: "name"
    knnTrainingMethodEngine <- v .: "engine"
    knnTrainingMethodSpaceType <- v .:? "space_type"
    knnTrainingMethodParameters <- v .:? "parameters"
    pure KnnTrainingMethod {..}

instance ToJSON KnnTrainingMethod where
  toJSON KnnTrainingMethod {..} =
    omitNulls
      [ "name" .= knnTrainingMethodName,
        "engine" .= knnTrainingMethodEngine,
        "space_type" .= knnTrainingMethodSpaceType,
        "parameters" .= knnTrainingMethodParameters
      ]

-- | Request body for @POST /_plugins/_knn/models/{model_id}/_train@. The
-- first four fields are required by the plugin and serialized unconditionally;
-- the remaining four are 'Maybe' and omitted by 'omitNulls' when 'Nothing'.
data KnnTrainingRequest = KnnTrainingRequest
  { knnTrainingRequestIndex :: IndexName,
    knnTrainingRequestField :: FieldName,
    knnTrainingRequestDimension :: Int,
    knnTrainingRequestMethod :: KnnTrainingMethod,
    knnTrainingRequestSpaceType :: Maybe Text,
    knnTrainingRequestMaxTrainingVectorCount :: Maybe Int,
    knnTrainingRequestSearchSize :: Maybe Int,
    knnTrainingRequestDescription :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON KnnTrainingRequest where
  parseJSON = withObject "KnnTrainingRequest" $ \v -> do
    knnTrainingRequestIndex <- v .: "training_index"
    knnTrainingRequestField <- v .: "training_field"
    knnTrainingRequestDimension <- v .: "dimension"
    knnTrainingRequestMethod <- v .: "method"
    knnTrainingRequestSpaceType <- v .:? "space_type"
    knnTrainingRequestMaxTrainingVectorCount <- v .:? "max_training_vector_count"
    knnTrainingRequestSearchSize <- v .:? "search_size"
    knnTrainingRequestDescription <- v .:? "description"
    pure KnnTrainingRequest {..}

instance ToJSON KnnTrainingRequest where
  toJSON KnnTrainingRequest {..} =
    omitNulls
      [ "training_index" .= knnTrainingRequestIndex,
        "training_field" .= knnTrainingRequestField,
        "dimension" .= knnTrainingRequestDimension,
        "method" .= knnTrainingRequestMethod,
        "space_type" .= knnTrainingRequestSpaceType,
        "max_training_vector_count" .= knnTrainingRequestMaxTrainingVectorCount,
        "search_size" .= knnTrainingRequestSearchSize,
        "description" .= knnTrainingRequestDescription
      ]

-- | Response of @POST /_plugins/_knn/models/{model_id}/_train@. The body is
-- a bare object echoing the model id under which training was scheduled.
-- The field is the only one the endpoint ever returns; to observe training
-- progress, poll @GET /_plugins/_knn/models/{model_id}@ (decoded as
-- 'Database.Bloodhound.Internal.Versions.OpenSearch3.Types.KnnModel.KnnModel').
newtype KnnTrainResponse = KnnTrainResponse
  { knnTrainResponseModelId :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON KnnTrainResponse where
  parseJSON = withObject "KnnTrainResponse" $ \v ->
    KnnTrainResponse <$> v .: "model_id"

instance ToJSON KnnTrainResponse where
  toJSON KnnTrainResponse {..} =
    object ["model_id" .= knnTrainResponseModelId]
