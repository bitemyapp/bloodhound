{-# LANGUAGE OverloadedStrings #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Query.Wildcard
  ( WildcardQuery (..),

    -- * Optics
    wildcardQueryFieldLens,
    wildcardQueryLens,
    wildcardQueryBoostLens,
    wildcardQueryCaseInsensitiveLens,
    wildcardQueryRewriteLens,
    wildcardQueryNameLens,
  )
where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query.Commons
import GHC.Generics

data WildcardQuery = WildcardQuery
  { wildcardQueryField :: FieldName,
    wildcardQuery :: Maybe Key,
    wildcardQueryCaseInsensitive :: Maybe CaseInsensitive,
    wildcardQueryRewrite :: Maybe Rewrite,
    wildcardQueryName :: Maybe QueryName,
    wildcardQueryBoost :: Maybe Boost
  }
  deriving stock (Eq, Show, Generic)

wildcardQueryFieldLens :: Lens' WildcardQuery FieldName
wildcardQueryFieldLens = lens wildcardQueryField (\x y -> x {wildcardQueryField = y})

wildcardQueryLens :: Lens' WildcardQuery (Maybe Key)
wildcardQueryLens = lens wildcardQuery (\x y -> x {wildcardQuery = y})

wildcardQueryBoostLens :: Lens' WildcardQuery (Maybe Boost)
wildcardQueryBoostLens = lens wildcardQueryBoost (\x y -> x {wildcardQueryBoost = y})

wildcardQueryCaseInsensitiveLens :: Lens' WildcardQuery (Maybe CaseInsensitive)
wildcardQueryCaseInsensitiveLens = lens wildcardQueryCaseInsensitive (\x y -> x {wildcardQueryCaseInsensitive = y})

wildcardQueryRewriteLens :: Lens' WildcardQuery (Maybe Rewrite)
wildcardQueryRewriteLens = lens wildcardQueryRewrite (\x y -> x {wildcardQueryRewrite = y})

wildcardQueryNameLens :: Lens' WildcardQuery (Maybe QueryName)
wildcardQueryNameLens = lens wildcardQueryName (\x y -> x {wildcardQueryName = y})

instance ToJSON WildcardQuery where
  toJSON
    ( WildcardQuery
        (FieldName wcQueryField)
        wcQueryQuery
        wcQueryCaseInsensitive
        wcQueryRewrite
        wcQueryName
        wcQueryBoost
      ) =
      object [fromText wcQueryField .= omitNulls base]
      where
        base =
          [ "value" .= wcQueryQuery,
            "case_insensitive" .= wcQueryCaseInsensitive,
            "rewrite" .= wcQueryRewrite,
            "_name" .= wcQueryName,
            "boost" .= wcQueryBoost
          ]

instance FromJSON WildcardQuery where
  parseJSON = withObject "WildcardQuery" parse
    where
      parse = fieldTagged $ \fn o ->
        WildcardQuery fn
          <$> o .:? "value"
          <*> o .:? "case_insensitive"
          <*> o .:? "rewrite"
          <*> o .:? "_name"
          <*> o .:? "boost"
