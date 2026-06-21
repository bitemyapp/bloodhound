{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.Explain
-- Copyright : (C) 2014, 2018 Chris Allen
-- License : BSD-style (see the file LICENSE)
-- Maintainer : Chris Allen <cma@bitemyapp.com>
-- Stability : provisional
-- Portability : GHC
--
-- Types for the @POST \/{index}\/_explain\/{id}@ endpoint, shared
-- verbatim by Elasticsearch (7.x\/8.x\/9.x) and OpenSearch
-- (1.x\/2.x\/3.x). See
--
--   * <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-explain.html ES _explain docs>
--   * <https://docs.opensearch.org/latest/api-reference/search-apis/explain/ OpenSearch _explain docs>
module Database.Bloodhound.Internal.Versions.Common.Types.Explain
  ( -- * Response types
    Explanation (..),
    ExplainResponse (..),

    -- * Request body
    ExplainQuery (..),

    -- * Optics
    explanationValueLens,
    explanationDescriptionLens,
    explanationDetailsLens,
    explainResponseIndexLens,
    explainResponseIdLens,
    explainResponseMatchedLens,
    explainResponseExplanationLens,
  )
where

import Data.Aeson
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( DocId (..),
    IndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Query
  ( Query,
  )

-- | Recursive score explanation returned by the @_explain@ endpoint.
-- Each node carries the @value@ this sub-clause contributed to the
-- overall score, a human-readable @description@ of how that value was
-- computed, and a (possibly empty) list of child 'Explanation's that
-- were combined to produce it. Leaves carry an empty
-- 'explanationDetails' list.
--
-- The shape is identical between Elasticsearch and OpenSearch and has
-- been stable since the earliest releases that ship the @_explain@
-- endpoint, so it lives in the Common layer and is re-exported by
-- every backend.
data Explanation = Explanation
  { -- | The numeric score contribution. The ES\/OS docs type this as
    -- a @number@; we model it as 'Double' to admit fractional scores.
    -- A value of @0.0@ does /not/ by itself mean "no match": check
    -- 'explainResponseMatched' for that.
    explanationValue :: Double,
    -- | Human-readable description of the scoring formula at this
    -- node. The exact text is server-defined and may change between
    -- versions; callers should treat it as diagnostic prose and not
    -- parse it programmatically.
    explanationDescription :: Text,
    -- | Child explanations combined by the parent. Empty for leaves.
    -- The combinator (sum, product, max, ...) is implicit and is
    -- described in 'explanationDescription'.
    explanationDetails :: [Explanation]
  }
  deriving stock (Eq, Show)

instance FromJSON Explanation where
  parseJSON = withObject "Explanation" $ \o ->
    Explanation
      <$> o
        .: "value"
      <*> o
        .: "description"
      <*> o
        .:? "details"
        .!= []

instance ToJSON Explanation where
  toJSON Explanation {..} =
    object
      [ "value" .= explanationValue,
        "description" .= explanationDescription,
        "details" .= explanationDetails
      ]

-- | Top-level wrapper of the @_explain@ response. The @matched@ flag
-- tells the caller whether the document matched the query at all:
-- when it did not, the server omits the @explanation@ field entirely
-- (hence 'explainResponseExplanation' is a 'Maybe'); when it did,
-- the server returns a recursive 'Explanation' describing how the
-- score was computed. Always inspect 'explainResponseMatched'
-- before reading 'explainResponseExplanation'.
data ExplainResponse = ExplainResponse
  { explainResponseIndex :: IndexName,
    explainResponseId :: DocId,
    explainResponseMatched :: Bool,
    -- | 'Nothing' when 'explainResponseMatched' is @False@ (the
    -- server omits the field entirely) or when the server sends
    -- @\"explanation\": null@. @Just@ an 'Explanation' on a
    -- matched document.
    explainResponseExplanation :: Maybe Explanation
  }
  deriving stock (Eq, Show)

instance FromJSON ExplainResponse where
  parseJSON = withObject "ExplainResponse" $ \o ->
    ExplainResponse
      <$> o
        .: "_index"
      <*> o
        .: "_id"
      <*> o
        .: "matched"
      <*> o
        .:? "explanation"

-- Lenses for Explanation

explanationValueLens :: Lens' Explanation Double
explanationValueLens = lens explanationValue (\x y -> x {explanationValue = y})

explanationDescriptionLens :: Lens' Explanation Text
explanationDescriptionLens =
  lens explanationDescription (\x y -> x {explanationDescription = y})

explanationDetailsLens :: Lens' Explanation [Explanation]
explanationDetailsLens = lens explanationDetails (\x y -> x {explanationDetails = y})

-- Lenses for ExplainResponse

explainResponseIndexLens :: Lens' ExplainResponse IndexName
explainResponseIndexLens =
  lens explainResponseIndex (\x y -> x {explainResponseIndex = y})

explainResponseIdLens :: Lens' ExplainResponse DocId
explainResponseIdLens =
  lens explainResponseId (\x y -> x {explainResponseId = y})

explainResponseMatchedLens :: Lens' ExplainResponse Bool
explainResponseMatchedLens =
  lens explainResponseMatched (\x y -> x {explainResponseMatched = y})

explainResponseExplanationLens :: Lens' ExplainResponse (Maybe Explanation)
explainResponseExplanationLens =
  lens explainResponseExplanation (\x y -> x {explainResponseExplanation = y})

-- | Request body of the @_explain@ endpoint: a 'Query' wrapped as
-- @{"query": ...}@. The server rejects the larger 'Search' body shape
-- (it does not accept @from@, @size@, @track_scores@, etc.), so the
-- request builder takes a 'Query' directly and wraps it in this
-- newtype. Mirrors
-- "Database.Bloodhound.Internal.Versions.Common.Types.Count".CountQuery.
newtype ExplainQuery = ExplainQuery {explainQuery :: Query}
  deriving stock (Eq, Show)

instance ToJSON ExplainQuery where
  toJSON (ExplainQuery q) = object ["query" .= q]
