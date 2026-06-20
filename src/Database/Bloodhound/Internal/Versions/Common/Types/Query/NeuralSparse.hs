{-# LANGUAGE OverloadedStrings #-}

-- | OpenSearch Neural Sparse Search query clause.
--
-- <https://docs.opensearch.org/latest/query-dsl/specialized/neural-sparse/>
--
-- Serialized as the query-clause body (text input, default analyzer):
--
-- @
-- { "neural_sparse": { "<field>": { "query_text": "..." } } }
-- @
--
-- Text input with an explicit sparse-encoding @model_id@:
--
-- @
-- { "neural_sparse": { "<field>": { "query_text": "...", "model_id": "..." } } }
-- @
--
-- Text input with a built-in analyzer (rank_features fields only):
--
-- @
-- { "neural_sparse": { "<field>": { "query_text": "...", "analyzer": "bert-uncased" } } }
-- @
--
-- Raw sparse-vector input (pre-encoded token weights):
--
-- @
-- { "neural_sparse": { "<field>": { "query_tokens": { "hello": 3.32, "world": 2.61 } } } }
-- @
--
-- Approximate nearest-neighbour (ANN) search on @sparse_vector@ fields
-- (OpenSearch 3.3+) adds a nested @method_parameters@ object:
--
-- @
-- { "neural_sparse": { "<field>": { "query_text": "...", "model_id": "...", "method_parameters": { "top_n": 10, "heap_factor": 1.0, "k": 10 } } } }
-- @
module Database.Bloodhound.Internal.Versions.Common.Types.Query.NeuralSparse
  ( NeuralSparseQuery (..),
    NeuralSparseInput (..),
    NeuralSparseModelSource (..),
    NeuralSparseMethodParameters (..),
    mkNeuralSparseQueryText,
    mkNeuralSparseQueryTextAnalyzer,
    mkNeuralSparseQueryTokens,
    mkNeuralSparseQueryTokensAnalyzer,

    -- * Optics
    neuralSparseFieldLens,
    neuralSparseInputLens,
    neuralSparseModelSourceLens,
    neuralSparseMethodParametersLens,
    neuralSparseMethodParametersTopNLens,
    neuralSparseMethodParametersHeapFactorLens,
    neuralSparseMethodParametersKLens,
  )
where

import Data.Aeson
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import GHC.Generics

-- | The input to a 'NeuralSparseQuery'. OpenSearch accepts exactly one of
-- @query_text@ (raw text, encoded server-side by the model \/ analyzer) or
-- @query_tokens@ (a pre-encoded sparse vector mapping token strings to
-- weights); the sum type makes that constraint unrepresentable by
-- construction on the encode path.
data NeuralSparseInput
  = NeuralSparseTextInput Text
  | NeuralSparseTokensInput (M.Map Text Double)
  deriving stock (Eq, Show, Generic)

instance ToJSON NeuralSparseInput where
  toJSON (NeuralSparseTextInput t) = object ["query_text" .= t]
  toJSON (NeuralSparseTokensInput ts) = object ["query_tokens" .= ts]

instance FromJSON NeuralSparseInput where
  parseJSON = withObject "NeuralSparseInput" $ \o ->
    (NeuralSparseTextInput <$> o .: "query_text")
      <|> (NeuralSparseTokensInput <$> o .: "query_tokens")
      <|> fail
        "NeuralSparseInput: expected exactly one of query_text or query_tokens"

-- | The model source for a 'NeuralSparseQuery' when the input is
-- 'NeuralSparseTextInput'. OpenSearch exposes two mutually exclusive shapes:
--
-- * 'NeuralSparseByModelId' — references a deployed sparse-encoding model
--   (or tokenizer, for doc-only mode). Valid on both @rank_features@ and
--   @sparse_vector@ fields.
-- * 'NeuralSparseByAnalyzer' — references one of the built-in DL model
--   analyzers (currently @bert-uncased@ or @mbert-uncased@). Valid only on
--   @rank_features@ fields.
--
-- When neither is supplied, OpenSearch defaults to the @bert-uncased@
-- analyzer; that default is represented at the type level by passing
-- 'Nothing' in 'neuralSparseModelSource'.
--
-- Sending both @model_id@ and @analyzer@ fails at query time; the sum type
-- makes that constraint unrepresentable by construction.
data NeuralSparseModelSource
  = NeuralSparseByModelId Text
  | NeuralSparseByAnalyzer Text
  deriving stock (Eq, Show, Generic)

instance ToJSON NeuralSparseModelSource where
  toJSON (NeuralSparseByModelId m) = object ["model_id" .= m]
  toJSON (NeuralSparseByAnalyzer a) = object ["analyzer" .= a]

instance FromJSON NeuralSparseModelSource where
  parseJSON = withObject "NeuralSparseModelSource" $ \o ->
    (NeuralSparseByModelId <$> o .: "model_id")
      <|> (NeuralSparseByAnalyzer <$> o .: "analyzer")
      <|> fail
        "NeuralSparseModelSource: expected exactly one of model_id or analyzer"

-- | Approximate-nearest-neighbour tuning parameters for searches on
-- @sparse_vector@ fields (OpenSearch 3.3+). All fields are optional; the
-- record is rendered as the nested @method_parameters@ object inside the
-- clause body.
--
-- Note: when every field is 'Nothing', the encoder still emits
-- @"method_parameters": {}@ because 'omitNulls' does not elide empty
-- objects. Prefer passing 'Nothing' at the 'NeuralSparseQuery' level
-- (`neuralSparseMethodParameters = Nothing`) in that case.
--
-- The @filter@ sub-field documented for @method_parameters.filter@ is not
-- modelled here because it would create a module import cycle with
-- "Database.Bloodhound.Internal.Versions.Common.Types.Query" (the @Filter@
-- newtype lives there and wraps @Query@). A follow-up bead can introduce
-- @filter@ by either extracting @Filter@ to a shared module or using an
-- @.hs-boot@ source import -- the same constraint that keeps the @filter@
-- field off 'Database.Bloodhound.Internal.Versions.Common.Types.Query.Neural.NeuralQuery'.
data NeuralSparseMethodParameters = NeuralSparseMethodParameters
  { neuralSparseMethodParametersTopN :: Maybe Int,
    neuralSparseMethodParametersHeapFactor :: Maybe Double,
    neuralSparseMethodParametersK :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON NeuralSparseMethodParameters where
  toJSON params =
    omitNulls
      [ "top_n" .= neuralSparseMethodParametersTopN params,
        "heap_factor" .= neuralSparseMethodParametersHeapFactor params,
        "k" .= neuralSparseMethodParametersK params
      ]

instance FromJSON NeuralSparseMethodParameters where
  parseJSON = withObject "NeuralSparseMethodParameters" $ \o ->
    NeuralSparseMethodParameters
      <$> o .:? "top_n"
      <*> o .:? "heap_factor"
      <*> o .:? "k"

-- | OpenSearch @neural_sparse@ query clause, used inside the @\"query\"@
-- body of a @POST \/{index}\/_search@ request. Targets either a
-- @rank_features@ field (the classic shape, introduced in OpenSearch 2.11)
-- or a @sparse_vector@ field (approximate nearest-neighbour search,
-- introduced in OpenSearch 3.3).
--
-- The deprecated @max_token_score@ parameter (a no-op since OpenSearch
-- 2.12) is intentionally not modelled.
data NeuralSparseQuery = NeuralSparseQuery
  { neuralSparseField :: FieldName,
    neuralSparseInput :: NeuralSparseInput,
    neuralSparseModelSource :: Maybe NeuralSparseModelSource,
    neuralSparseMethodParameters :: Maybe NeuralSparseMethodParameters
  }
  deriving stock (Eq, Show, Generic)

neuralSparseFieldLens :: Lens' NeuralSparseQuery FieldName
neuralSparseFieldLens = lens neuralSparseField (\x y -> x {neuralSparseField = y})

neuralSparseInputLens :: Lens' NeuralSparseQuery NeuralSparseInput
neuralSparseInputLens = lens neuralSparseInput (\x y -> x {neuralSparseInput = y})

neuralSparseModelSourceLens :: Lens' NeuralSparseQuery (Maybe NeuralSparseModelSource)
neuralSparseModelSourceLens =
  lens neuralSparseModelSource (\x y -> x {neuralSparseModelSource = y})

neuralSparseMethodParametersLens :: Lens' NeuralSparseQuery (Maybe NeuralSparseMethodParameters)
neuralSparseMethodParametersLens =
  lens
    neuralSparseMethodParameters
    (\x y -> x {neuralSparseMethodParameters = y})

neuralSparseMethodParametersTopNLens :: Lens' NeuralSparseMethodParameters (Maybe Int)
neuralSparseMethodParametersTopNLens =
  lens
    neuralSparseMethodParametersTopN
    (\x y -> x {neuralSparseMethodParametersTopN = y})

neuralSparseMethodParametersHeapFactorLens :: Lens' NeuralSparseMethodParameters (Maybe Double)
neuralSparseMethodParametersHeapFactorLens =
  lens
    neuralSparseMethodParametersHeapFactor
    (\x y -> x {neuralSparseMethodParametersHeapFactor = y})

neuralSparseMethodParametersKLens :: Lens' NeuralSparseMethodParameters (Maybe Int)
neuralSparseMethodParametersKLens =
  lens
    neuralSparseMethodParametersK
    (\x y -> x {neuralSparseMethodParametersK = y})

-- | Render the field name as an Aeson 'AK.Key' so it can be used as the
-- dict key under @neural_sparse@.
fieldNameKey :: FieldName -> AK.Key
fieldNameKey (FieldName t) = AK.fromText t

-- | Flatten a 'NeuralSparseInput' into the single Aeson pair that lives
-- alongside the other clause-body fields. Used by the 'NeuralSparseQuery'
-- ToJSON instance so that @query_text@ \/ @query_tokens@ appear at the same
-- level as @model_id@, @analyzer@, etc.
inputPair :: NeuralSparseInput -> (AK.Key, Value)
inputPair (NeuralSparseTextInput t) = ("query_text", toJSON t)
inputPair (NeuralSparseTokensInput ts) = ("query_tokens", toJSON ts)

-- | Flatten a 'NeuralSparseModelSource' into the single Aeson pair that
-- lives alongside the other clause-body fields.
modelSourcePair :: NeuralSparseModelSource -> (AK.Key, Value)
modelSourcePair (NeuralSparseByModelId m) = ("model_id", toJSON m)
modelSourcePair (NeuralSparseByAnalyzer a) = ("analyzer", toJSON a)

instance ToJSON NeuralSparseQuery where
  toJSON (NeuralSparseQuery field input modelSource methodParameters) =
    object
      [ "neural_sparse"
          .= object
            [ fieldNameKey field .= clauseBody
            ]
      ]
    where
      clauseBody =
        omitNulls $
          [ inputPair input
          ]
            ++ maybe [] (pure . modelSourcePair) modelSource
            ++ maybe [] (\mp -> ["method_parameters" .= mp]) methodParameters

instance FromJSON NeuralSparseQuery where
  parseJSON = withObject "NeuralSparseQuery" $ \obj -> do
    neuralObj <- obj .: "neural_sparse"
    case KM.toList neuralObj of
      [(fieldKey, clauseVal)] -> withClauseBody fieldKey clauseVal
      _ -> fail "NeuralSparseQuery: expected a single-field neural_sparse object"
    where
      withClauseBody fieldKey clauseVal =
        withObject
          "NeuralSparseQuery clause body"
          ( \clause -> do
              -- Input is required: one of query_text or query_tokens must be
              -- present, so a hard parse failure is appropriate.
              fieldInput <- parseJSON (Object clause)
              -- Model source is optional: absence of both model_id and
              -- analyzer means "use the default analyzer".
              let fieldModelSource = parseMaybe parseJSON (Object clause)
              fieldMethodParameters <- clause .:? "method_parameters"
              return $
                NeuralSparseQuery
                  (FieldName (AK.toText fieldKey))
                  fieldInput
                  fieldModelSource
                  fieldMethodParameters
          )
          clauseVal

-- | Smart constructor for the text-input, @model_id@-based shape. Targets
-- either @rank_features@ or @sparse_vector@ fields. Defaults every
-- optional field to 'Nothing'.
mkNeuralSparseQueryText ::
  FieldName ->
  Text ->
  Text ->
  NeuralSparseQuery
mkNeuralSparseQueryText field queryText modelId =
  NeuralSparseQuery
    { neuralSparseField = field,
      neuralSparseInput = NeuralSparseTextInput queryText,
      neuralSparseModelSource = Just (NeuralSparseByModelId modelId),
      neuralSparseMethodParameters = Nothing
    }

-- | Smart constructor for the text-input, built-in-analyzer shape. Valid
-- only on @rank_features@ fields; OpenSearch accepts @bert-uncased@ and
-- @mbert-uncased@. Defaults every optional field to 'Nothing'.
mkNeuralSparseQueryTextAnalyzer ::
  FieldName ->
  Text ->
  Text ->
  NeuralSparseQuery
mkNeuralSparseQueryTextAnalyzer field queryText analyzer =
  NeuralSparseQuery
    { neuralSparseField = field,
      neuralSparseInput = NeuralSparseTextInput queryText,
      neuralSparseModelSource = Just (NeuralSparseByAnalyzer analyzer),
      neuralSparseMethodParameters = Nothing
    }

-- | Smart constructor for the raw-tokens-input, @model_id@-based shape.
-- The token map is sent verbatim as @query_tokens@. Defaults every
-- optional field to 'Nothing'.
mkNeuralSparseQueryTokens ::
  FieldName ->
  M.Map Text Double ->
  Text ->
  NeuralSparseQuery
mkNeuralSparseQueryTokens field tokens modelId =
  NeuralSparseQuery
    { neuralSparseField = field,
      neuralSparseInput = NeuralSparseTokensInput tokens,
      neuralSparseModelSource = Just (NeuralSparseByModelId modelId),
      neuralSparseMethodParameters = Nothing
    }

-- | Smart constructor for the raw-tokens-input, built-in-analyzer shape.
-- Valid only on @rank_features@ fields. Defaults every optional field to
-- 'Nothing'.
--
-- Note: per the OpenSearch @neural_sparse@ documentation, @analyzer@ is
-- only meaningful when paired with 'NeuralSparseTextInput' (because raw
-- tokens are already encoded and do not need an analyzer pass). Combining
-- 'NeuralSparseTokensInput' with 'NeuralSparseByAnalyzer' is accepted by
-- this constructor but will be rejected by OpenSearch at query time --
-- prefer 'mkNeuralSparseQueryTokens' for the tokens-input shape.
mkNeuralSparseQueryTokensAnalyzer ::
  FieldName ->
  M.Map Text Double ->
  Text ->
  NeuralSparseQuery
mkNeuralSparseQueryTokensAnalyzer field tokens analyzer =
  NeuralSparseQuery
    { neuralSparseField = field,
      neuralSparseInput = NeuralSparseTokensInput tokens,
      neuralSparseModelSource = Just (NeuralSparseByAnalyzer analyzer),
      neuralSparseMethodParameters = Nothing
    }
