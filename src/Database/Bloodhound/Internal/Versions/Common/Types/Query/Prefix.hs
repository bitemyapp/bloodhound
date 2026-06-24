{-# LANGUAGE OverloadedStrings #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Query.Prefix
  ( PrefixQuery (..),

    -- * Optics
    prefixQueryFieldLens,
    prefixQueryPrefixValueLens,
    prefixQueryBoostLens,
    prefixQueryCaseInsensitiveLens,
    prefixQueryRewriteLens,
  )
where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query.Commons
import GHC.Generics

data PrefixQuery = PrefixQuery
  { prefixQueryField :: FieldName,
    prefixQueryPrefixValue :: Text,
    prefixQueryCaseInsensitive :: Maybe CaseInsensitive,
    prefixQueryRewrite :: Maybe Rewrite,
    prefixQueryBoost :: Maybe Boost
  }
  deriving stock (Eq, Show, Generic)

prefixQueryFieldLens :: Lens' PrefixQuery FieldName
prefixQueryFieldLens = lens prefixQueryField (\x y -> x {prefixQueryField = y})

prefixQueryPrefixValueLens :: Lens' PrefixQuery Text
prefixQueryPrefixValueLens = lens prefixQueryPrefixValue (\x y -> x {prefixQueryPrefixValue = y})

prefixQueryBoostLens :: Lens' PrefixQuery (Maybe Boost)
prefixQueryBoostLens = lens prefixQueryBoost (\x y -> x {prefixQueryBoost = y})

prefixQueryCaseInsensitiveLens :: Lens' PrefixQuery (Maybe CaseInsensitive)
prefixQueryCaseInsensitiveLens = lens prefixQueryCaseInsensitive (\x y -> x {prefixQueryCaseInsensitive = y})

prefixQueryRewriteLens :: Lens' PrefixQuery (Maybe Rewrite)
prefixQueryRewriteLens = lens prefixQueryRewrite (\x y -> x {prefixQueryRewrite = y})

instance ToJSON PrefixQuery where
  toJSON (PrefixQuery (FieldName fieldName) queryValue caseInsensitive rewrite boost) =
    object [fromText fieldName .= omitNulls base]
    where
      base =
        [ "value" .= queryValue,
          "case_insensitive" .= caseInsensitive,
          "rewrite" .= rewrite,
          "boost" .= boost
        ]

instance FromJSON PrefixQuery where
  parseJSON = withObject "PrefixQuery" parse
    where
      parse = fieldTagged $ \fn o ->
        PrefixQuery fn
          <$> o .: "value"
          <*> o .:? "case_insensitive"
          <*> o .:? "rewrite"
          <*> o .:? "boost"
