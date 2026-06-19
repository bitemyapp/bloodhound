{-# LANGUAGE OverloadedStrings #-}

-- | OpenSearch Neural Search query clause.
--
-- <https://docs.opensearch.org/latest/search-plugins/neural-search/#using-the-neural-query-clause>
--
-- Serialized as the query-clause body:
--
-- @
-- { "neural": { "<field>": { "query_text": "...", "model_id": "...", "k": 10 } } }
-- @
--
-- Or, for image embeddings:
--
-- @
-- { "neural": { "<image_field>": { "query_image": "base64...", "model_id": "...", "k": 10 } } }
-- @
--
-- Or, for radial search (OpenSearch 2.13+), one of @min_score@ \/ @max_distance@
-- replaces @k@:
--
-- @
-- { "neural": { "<field>": { "query_text": "...", "model_id": "...", "min_score": 0.5 } } }
-- @
module Database.Bloodhound.Internal.Versions.Common.Types.Query.Neural
  ( NeuralQuery (..),
    NeuralQueryInput (..),
    NeuralQueryTermination (..),
    mkNeuralQuery,
    mkNeuralQueryByMaxDistance,
    mkNeuralQueryByMinScore,

    -- * Optics
    neuralFieldLens,
    neuralInputLens,
    neuralModelIdLens,
    neuralTerminationLens,
    neuralBoostLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import GHC.Generics

-- | The input to a 'NeuralQuery'. OpenSearch accepts exactly one of
-- @query_text@ (text embeddings) or @query_image@ (image embeddings, base64
-- encoded) per clause; the sum type makes that constraint unrepresentable
-- by construction on the encode path.
data NeuralQueryInput
  = NeuralTextInput Text
  | NeuralImageInput Text
  deriving stock (Eq, Show, Generic)

instance ToJSON NeuralQueryInput where
  toJSON (NeuralTextInput t) = object ["query_text" .= t]
  toJSON (NeuralImageInput t) = object ["query_image" .= t]

instance FromJSON NeuralQueryInput where
  parseJSON = withObject "NeuralQueryInput" $ \o ->
    (NeuralTextInput <$> o .: "query_text")
      <|> (NeuralImageInput <$> o .: "query_image")
      <|> fail "NeuralQueryInput: expected exactly one of query_text or query_image"

-- | Termination strategy for a 'NeuralQuery'. OpenSearch exposes three
-- mutually exclusive shapes:
--
-- * 'NeuralTerminationByK' — top-k nearest neighbours (the classic shape).
-- * 'NeuralTerminationByMaxDistance' — radial search in L2 \/ cosine space:
--   return every vector whose distance to the query embedding is
--   @<= max_distance@ (OpenSearch 2.13+).
-- * 'NeuralTerminationByMinScore' — radial search in inner product space:
--   return every vector whose similarity score is @>= min_score@
--   (OpenSearch 2.13+).
--
-- Sending more than one of these in the same clause fails at query time;
-- the sum type makes that constraint unrepresentable by construction.
data NeuralQueryTermination
  = NeuralTerminationByK Int
  | NeuralTerminationByMaxDistance Double
  | NeuralTerminationByMinScore Double
  deriving stock (Eq, Show, Generic)

instance ToJSON NeuralQueryTermination where
  toJSON (NeuralTerminationByK k) = object ["k" .= k]
  toJSON (NeuralTerminationByMaxDistance d) = object ["max_distance" .= d]
  toJSON (NeuralTerminationByMinScore s) = object ["min_score" .= s]

instance FromJSON NeuralQueryTermination where
  parseJSON = withObject "NeuralQueryTermination" $ \o ->
    (NeuralTerminationByK <$> o .: "k")
      <|> (NeuralTerminationByMaxDistance <$> o .: "max_distance")
      <|> (NeuralTerminationByMinScore <$> o .: "min_score")
      <|> fail
        "NeuralQueryTermination: expected exactly one of k, max_distance, min_score"

-- | OpenSearch @neural@ query clause, used inside the @\"query\"@ body of a
-- @POST \/{index}\/_search@ request. This is the recommended way to perform
-- neural search — as a query clause rather than via the
-- @_plugins\/_neural\/search@ endpoint wrapper.
--
-- The optional @filter@ field of the upstream OpenSearch API is not yet
-- modelled here because it would create a module import cycle with
-- "Database.Bloodhound.Internal.Versions.Common.Types.Query" (the @Filter@
-- newtype lives there and wraps @Query@). A follow-up bead can introduce
-- @filter@ by either extracting @Filter@ to a shared module or using an
-- @.hs-boot@ source import.
data NeuralQuery = NeuralQuery
  { neuralField :: FieldName,
    neuralInput :: NeuralQueryInput,
    neuralModelId :: Text,
    neuralTermination :: NeuralQueryTermination,
    neuralBoost :: Maybe Double
  }
  deriving stock (Eq, Show, Generic)

neuralFieldLens :: Lens' NeuralQuery FieldName
neuralFieldLens = lens neuralField (\x y -> x {neuralField = y})

neuralInputLens :: Lens' NeuralQuery NeuralQueryInput
neuralInputLens = lens neuralInput (\x y -> x {neuralInput = y})

neuralModelIdLens :: Lens' NeuralQuery Text
neuralModelIdLens = lens neuralModelId (\x y -> x {neuralModelId = y})

neuralTerminationLens :: Lens' NeuralQuery NeuralQueryTermination
neuralTerminationLens = lens neuralTermination (\x y -> x {neuralTermination = y})

neuralBoostLens :: Lens' NeuralQuery (Maybe Double)
neuralBoostLens = lens neuralBoost (\x y -> x {neuralBoost = y})

-- | Render the field name as an Aeson 'AK.Key' so it can be used as the
-- dict key under @neural@.
fieldNameKey :: FieldName -> AK.Key
fieldNameKey (FieldName t) = AK.fromText t

-- | Flatten a 'NeuralQueryInput' into the single Aeson pair that lives
-- alongside the other clause-body fields. Used by the 'NeuralQuery' ToJSON
-- instance so that @query_text@ \/ @query_image@ appear at the same level
-- as @model_id@, @k@, etc.
inputPair :: NeuralQueryInput -> (AK.Key, Value)
inputPair (NeuralTextInput t) = ("query_text", toJSON t)
inputPair (NeuralImageInput t) = ("query_image", toJSON t)

-- | Flatten a 'NeuralQueryTermination' into the single Aeson pair that
-- lives alongside the other clause-body fields.
terminationPair :: NeuralQueryTermination -> (AK.Key, Value)
terminationPair (NeuralTerminationByK k) = ("k", toJSON k)
terminationPair (NeuralTerminationByMaxDistance d) = ("max_distance", toJSON d)
terminationPair (NeuralTerminationByMinScore s) = ("min_score", toJSON s)

instance ToJSON NeuralQuery where
  toJSON (NeuralQuery field input modelId termination boost) =
    object
      [ "neural"
          .= object
            [ fieldNameKey field .= clauseBody
            ]
      ]
    where
      clauseBody =
        omitNulls
          [ inputPair input,
            "model_id" .= modelId,
            terminationPair termination,
            "boost" .= boost
          ]

instance FromJSON NeuralQuery where
  parseJSON = withObject "NeuralQuery" $ \obj -> do
    neuralObj <- obj .: "neural"
    case KM.toList neuralObj of
      [(fieldKey, clauseVal)] -> withClauseBody fieldKey clauseVal
      _ -> fail "NeuralQuery: expected a single-field neural object"
    where
      withClauseBody fieldKey clauseVal =
        withObject
          "NeuralQuery clause body"
          ( \clause -> do
              fieldInput <- parseJSON (Object clause)
              fieldModelId <- clause .: "model_id"
              fieldTermination <- parseJSON (Object clause)
              fieldBoost <- clause .:? "boost"
              return $
                NeuralQuery
                  (FieldName (AK.toText fieldKey))
                  fieldInput
                  fieldModelId
                  fieldTermination
                  fieldBoost
          )
          clauseVal

-- | Smart constructor for the k-based 'NeuralQuery' (the classic top-k
-- shape). Defaults every optional field to 'Nothing'.
mkNeuralQuery ::
  FieldName ->
  NeuralQueryInput ->
  Text ->
  Int ->
  NeuralQuery
mkNeuralQuery field input modelId k =
  NeuralQuery
    { neuralField = field,
      neuralInput = input,
      neuralModelId = modelId,
      neuralTermination = NeuralTerminationByK k,
      neuralBoost = Nothing
    }

-- | Smart constructor for the radial-search 'NeuralQuery' variant
-- (@max_distance@, L2 \/ cosine space). Defaults every optional field to
-- 'Nothing'. Mutually exclusive with k at the OpenSearch query level —
-- enforced here by the 'NeuralQueryTermination' sum.
mkNeuralQueryByMaxDistance ::
  FieldName ->
  NeuralQueryInput ->
  Text ->
  Double ->
  NeuralQuery
mkNeuralQueryByMaxDistance field input modelId maxDistance =
  NeuralQuery
    { neuralField = field,
      neuralInput = input,
      neuralModelId = modelId,
      neuralTermination = NeuralTerminationByMaxDistance maxDistance,
      neuralBoost = Nothing
    }

-- | Smart constructor for the radial-search 'NeuralQuery' variant
-- (@min_score@, inner product space). Defaults every optional field to
-- 'Nothing'. Mutually exclusive with k at the OpenSearch query level —
-- enforced here by the 'NeuralQueryTermination' sum.
mkNeuralQueryByMinScore ::
  FieldName ->
  NeuralQueryInput ->
  Text ->
  Double ->
  NeuralQuery
mkNeuralQueryByMinScore field input modelId minScore =
  NeuralQuery
    { neuralField = field,
      neuralInput = input,
      neuralModelId = modelId,
      neuralTermination = NeuralTerminationByMinScore minScore,
      neuralBoost = Nothing
    }
