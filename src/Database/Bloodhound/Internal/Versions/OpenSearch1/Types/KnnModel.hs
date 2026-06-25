{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.OpenSearch1.Types.KnnModel
  ( KnnModelState (..),
    KnnModel (..),
    KnnDeleteModelResponse (..),
  )
where

import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Knn (OpenSearchKnnEngine)

-- $schema
--
-- The k-NN plugin Get Model API
-- (<https://docs.opensearch.org/1.3/search-plugins/knn/api/#get-model>,
-- @GET /_plugins/_knn/models/{model_id}@) returns a bare object describing a
-- trained model. Some native library index configurations (notably FAISS IVF
-- and HNSW with PQ) require a training step before indexing can begin; the
-- output of training is serialized into the @.opensearch-knn-models@ system
-- index and read back by this endpoint. The model endpoints were introduced
-- in OpenSearch 1.2.
--
-- Every field except @model_id@ is modelled as 'Maybe' for two reasons. First,
-- the @model_blob@ field is deliberately large (a base64 serialization of the
-- trained graph) and is routinely excluded with @?filter_path@ or
-- @_source_excludes=model_blob@, so a strict parse would reject the common
-- metadata-only read. Second, the same @filter_path@ mechanism lets a caller
-- request any subset of fields, so the parser must tolerate arbitrary
-- omissions (same defensive shape as 'ModelInfo').
--
-- The @engine@ field reuses the shared 'OpenSearchKnnEngine' type (also used
-- by index mappings and the search clause), so the wire vocabulary
-- (@faiss@, @nmslib@, @lucene@) is defined in one place.

-- | The lifecycle state of a k-NN model, as reported by the @state@ field of
-- 'KnnModel'. The k-NN plugin documents exactly three values; an unknown
-- value parse-fails so a future plugin release surfaces as a deliberate
-- error rather than a silent drop.
data KnnModelState
  = KnnModelStateCreated
  | KnnModelStateFailed
  | KnnModelStateTraining
  deriving stock (Eq, Show)

instance ToJSON KnnModelState where
  toJSON = \case
    KnnModelStateCreated -> "created"
    KnnModelStateFailed -> "failed"
    KnnModelStateTraining -> "training"

instance FromJSON KnnModelState where
  parseJSON = withText "KnnModelState" $ \case
    "created" -> pure KnnModelStateCreated
    "failed" -> pure KnnModelStateFailed
    "training" -> pure KnnModelStateTraining
    other -> fail ("Unknown KnnModelState: " <> T.unpack other)

-- | Response of @GET /_plugins/_knn/models/{model_id}@. The body is a bare
-- object (no envelope); the server returns every metadata field it has. See
-- the module docs for why every field except @model_id@ is 'Maybe'.
--
-- The @timestamp@ is the server-formatted creation time (e.g.
-- @2021-11-15T18:45:07.505369036Z@); it is kept as 'Text' rather than parsed
-- to a time type so the client does not couple to the plugin's sub-second
-- precision.
data KnnModel = KnnModel
  { knnModelModelId :: Text,
    knnModelModelBlob :: Maybe Text,
    knnModelState :: Maybe KnnModelState,
    knnModelTimestamp :: Maybe Text,
    knnModelDescription :: Maybe Text,
    knnModelError :: Maybe Text,
    knnModelSpaceType :: Maybe Text,
    knnModelDimension :: Maybe Int,
    knnModelEngine :: Maybe OpenSearchKnnEngine
  }
  deriving stock (Eq, Show)

instance FromJSON KnnModel where
  parseJSON = withObject "KnnModel" $ \v -> do
    knnModelModelId <- v .: "model_id"
    knnModelModelBlob <- v .:? "model_blob"
    knnModelState <- v .:? "state"
    knnModelTimestamp <- v .:? "timestamp"
    knnModelDescription <- v .:? "description"
    knnModelError <- v .:? "error"
    knnModelSpaceType <- v .:? "space_type"
    knnModelDimension <- v .:? "dimension"
    knnModelEngine <- v .:? "engine"
    pure KnnModel {..}

instance ToJSON KnnModel where
  toJSON KnnModel {..} =
    omitNulls
      [ "model_id" .= knnModelModelId,
        "model_blob" .= knnModelModelBlob,
        "state" .= knnModelState,
        "timestamp" .= knnModelTimestamp,
        "description" .= knnModelDescription,
        "error" .= knnModelError,
        "space_type" .= knnModelSpaceType,
        "dimension" .= knnModelDimension,
        "engine" .= knnModelEngine
      ]

-- | Response of @DELETE /_plugins/_knn/models/{model_id}@. Per the k-NN
-- plugin's @DeleteModelResponse@, the body is a bare object with two
-- fields: @model_id@ (echoing the id passed in the path) and @result@
-- (always @"deleted"@ for a successful delete). Note that this is NOT the
-- standard 'Acknowledged' envelope — the k-NN plugin returns a richer
-- response than the typical cluster-level ack, mirroring the shape of
-- 'KnnTrainResponse' rather than 'Acknowledged'.
--
-- The @result@ field is kept as 'Text' rather than a closed enum: the
-- plugin only emits @"deleted"@ today, but a future version could add
-- @"not_found"@ or similar, and an enum would force a parse failure in
-- that case.
--
-- /Note on the public docs:/ the k-NN API docs page
-- (<https://docs.opensearch.org/1.3/search-plugins/knn/api/#delete-model>)
-- shows the response as @{"model_id": ..., "acknowledged": true}@, which is
-- incorrect. The authoritative shape is the one emitted by the plugin's
-- @DeleteModelResponse@ serializer
-- (<https://github.com/opensearch-project/k-NN/blob/main/src/main/java/org/opensearch/knn/plugin/transport/DeleteModelResponse.java>),
-- i.e. @model_id@ + @result@. The type below follows the serializer, not the
-- docs.
data KnnDeleteModelResponse = KnnDeleteModelResponse
  { knnDeleteModelResponseModelId :: Text,
    knnDeleteModelResponseResult :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON KnnDeleteModelResponse where
  parseJSON = withObject "KnnDeleteModelResponse" $ \v -> do
    knnDeleteModelResponseModelId <- v .: "model_id"
    knnDeleteModelResponseResult <- v .: "result"
    pure KnnDeleteModelResponse {..}

instance ToJSON KnnDeleteModelResponse where
  toJSON KnnDeleteModelResponse {..} =
    object
      [ "model_id" .= knnDeleteModelResponseModelId,
        "result" .= knnDeleteModelResponseResult
      ]
