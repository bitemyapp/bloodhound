{-# LANGUAGE OverloadedStrings #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Query.Fuzzy
  ( FuzzyQuery (..),

    -- * Optics
    fuzzyQueryFieldLens,
    fuzzyQueryValueLens,
    fuzzyQueryPrefixLengthLens,
    fuzzyQueryMaxExpansionsLens,
    fuzzyQueryFuzzinessLens,
    fuzzyQueryBoostLens,
    fuzzyQueryTranspositionsLens,
    fuzzyQueryRewriteLens,
    fuzzyQueryNameLens,
  )
where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query.Commons
import GHC.Generics

data FuzzyQuery = FuzzyQuery
  { fuzzyQueryField :: FieldName,
    fuzzyQueryValue :: Text,
    fuzzyQueryFuzziness :: Maybe Fuzziness,
    fuzzyQueryPrefixLength :: Maybe PrefixLength,
    fuzzyQueryMaxExpansions :: Maybe MaxExpansions,
    fuzzyQueryTranspositions :: Maybe Transpositions,
    fuzzyQueryRewrite :: Maybe Rewrite,
    fuzzyQueryName :: Maybe QueryName,
    fuzzyQueryBoost :: Maybe Boost
  }
  deriving stock (Eq, Show, Generic)

fuzzyQueryFieldLens :: Lens' FuzzyQuery FieldName
fuzzyQueryFieldLens = lens fuzzyQueryField (\x y -> x {fuzzyQueryField = y})

fuzzyQueryValueLens :: Lens' FuzzyQuery Text
fuzzyQueryValueLens = lens fuzzyQueryValue (\x y -> x {fuzzyQueryValue = y})

fuzzyQueryPrefixLengthLens :: Lens' FuzzyQuery (Maybe PrefixLength)
fuzzyQueryPrefixLengthLens = lens fuzzyQueryPrefixLength (\x y -> x {fuzzyQueryPrefixLength = y})

fuzzyQueryMaxExpansionsLens :: Lens' FuzzyQuery (Maybe MaxExpansions)
fuzzyQueryMaxExpansionsLens = lens fuzzyQueryMaxExpansions (\x y -> x {fuzzyQueryMaxExpansions = y})

fuzzyQueryFuzzinessLens :: Lens' FuzzyQuery (Maybe Fuzziness)
fuzzyQueryFuzzinessLens = lens fuzzyQueryFuzziness (\x y -> x {fuzzyQueryFuzziness = y})

fuzzyQueryBoostLens :: Lens' FuzzyQuery (Maybe Boost)
fuzzyQueryBoostLens = lens fuzzyQueryBoost (\x y -> x {fuzzyQueryBoost = y})

fuzzyQueryTranspositionsLens :: Lens' FuzzyQuery (Maybe Transpositions)
fuzzyQueryTranspositionsLens = lens fuzzyQueryTranspositions (\x y -> x {fuzzyQueryTranspositions = y})

fuzzyQueryRewriteLens :: Lens' FuzzyQuery (Maybe Rewrite)
fuzzyQueryRewriteLens = lens fuzzyQueryRewrite (\x y -> x {fuzzyQueryRewrite = y})

fuzzyQueryNameLens :: Lens' FuzzyQuery (Maybe QueryName)
fuzzyQueryNameLens = lens fuzzyQueryName (\x y -> x {fuzzyQueryName = y})

instance ToJSON FuzzyQuery where
  toJSON
    ( FuzzyQuery
        (FieldName fieldName)
        queryText
        fuzziness
        prefixLength
        maxEx
        transpositions
        rewrite
        name
        boost
      ) =
      object [fromText fieldName .= omitNulls base]
      where
        base =
          [ "value" .= queryText,
            "fuzziness" .= fuzziness,
            "prefix_length" .= prefixLength,
            "max_expansions" .= maxEx,
            "transpositions" .= transpositions,
            "rewrite" .= rewrite,
            "_name" .= name,
            "boost" .= boost
          ]

instance FromJSON FuzzyQuery where
  parseJSON = withObject "FuzzyQuery" parse
    where
      parse = fieldTagged $ \fn o ->
        FuzzyQuery fn
          <$> o .: "value"
          <*> o .:? "fuzziness"
          <*> o .:? "prefix_length"
          <*> o .:? "max_expansions"
          <*> o .:? "transpositions"
          <*> o .:? "rewrite"
          <*> o .:? "_name"
          <*> o .:? "boost"
