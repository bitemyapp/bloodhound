{-# LANGUAGE OverloadedStrings #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Query.Regexp
  ( Regexp (..),
    RegexpFlag (..),
    RegexpFlags (..),
    RegexpQuery (..),

    -- * Optics
    regexpQueryFieldLens,
    regexpQueryLens,
    regexpQueryFlagsLens,
    regexpQueryBoostLens,
    regexpQueryCaseInsensitiveLens,
    regexpQueryMaxDeterminizedStatesLens,
    regexpQueryRewriteLens,
  )
where

import qualified Data.Text as T
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query.Commons
import GHC.Generics

data RegexpQuery = RegexpQuery
  { regexpQueryField :: FieldName,
    regexpQuery :: Regexp,
    regexpQueryFlags :: Maybe RegexpFlags,
    regexpQueryCaseInsensitive :: Maybe CaseInsensitive,
    regexpQueryMaxDeterminizedStates :: Maybe MaxDeterminizedStates,
    regexpQueryRewrite :: Maybe Rewrite,
    regexpQueryBoost :: Maybe Boost
  }
  deriving stock (Eq, Show, Generic)

regexpQueryFieldLens :: Lens' RegexpQuery FieldName
regexpQueryFieldLens = lens regexpQueryField (\x y -> x {regexpQueryField = y})

regexpQueryLens :: Lens' RegexpQuery Regexp
regexpQueryLens = lens regexpQuery (\x y -> x {regexpQuery = y})

regexpQueryFlagsLens :: Lens' RegexpQuery (Maybe RegexpFlags)
regexpQueryFlagsLens = lens regexpQueryFlags (\x y -> x {regexpQueryFlags = y})

regexpQueryBoostLens :: Lens' RegexpQuery (Maybe Boost)
regexpQueryBoostLens = lens regexpQueryBoost (\x y -> x {regexpQueryBoost = y})

regexpQueryCaseInsensitiveLens :: Lens' RegexpQuery (Maybe CaseInsensitive)
regexpQueryCaseInsensitiveLens = lens regexpQueryCaseInsensitive (\x y -> x {regexpQueryCaseInsensitive = y})

regexpQueryMaxDeterminizedStatesLens :: Lens' RegexpQuery (Maybe MaxDeterminizedStates)
regexpQueryMaxDeterminizedStatesLens = lens regexpQueryMaxDeterminizedStates (\x y -> x {regexpQueryMaxDeterminizedStates = y})

regexpQueryRewriteLens :: Lens' RegexpQuery (Maybe Rewrite)
regexpQueryRewriteLens = lens regexpQueryRewrite (\x y -> x {regexpQueryRewrite = y})

instance ToJSON RegexpQuery where
  toJSON
    ( RegexpQuery
        (FieldName rqQueryField)
        (Regexp regexpQueryQuery)
        rqQueryFlags
        rqQueryCaseInsensitive
        rqQueryMaxDeterminizedStates
        rqQueryRewrite
        rqQueryBoost
      ) =
      object [fromText rqQueryField .= omitNulls base]
      where
        base =
          [ "value" .= regexpQueryQuery,
            "flags" .= rqQueryFlags,
            "case_insensitive" .= rqQueryCaseInsensitive,
            "max_determinized_states" .= rqQueryMaxDeterminizedStates,
            "rewrite" .= rqQueryRewrite,
            "boost" .= rqQueryBoost
          ]

instance FromJSON RegexpQuery where
  parseJSON = withObject "RegexpQuery" parse
    where
      parse = fieldTagged $ \fn o ->
        RegexpQuery fn
          <$> o .: "value"
          <*> o .:? "flags"
          <*> o .:? "case_insensitive"
          <*> o .:? "max_determinized_states"
          <*> o .:? "rewrite"
          <*> o .:? "boost"

newtype Regexp = Regexp Text deriving newtype (Eq, Show, FromJSON)

data RegexpFlags
  = AllRegexpFlags
  | NoRegexpFlags
  | SomeRegexpFlags (NonEmpty RegexpFlag)
  deriving stock (Eq, Show, Generic)

instance ToJSON RegexpFlags where
  toJSON AllRegexpFlags = String "ALL"
  toJSON NoRegexpFlags = String "NONE"
  toJSON (SomeRegexpFlags (h :| fs)) = String $ T.intercalate "|" flagStrs
    where
      flagStrs = map flagStr . nub $ h : fs
      flagStr AnyString = "ANYSTRING"
      flagStr Automaton = "AUTOMATON"
      flagStr Complement = "COMPLEMENT"
      flagStr Empty = "EMPTY"
      flagStr Intersection = "INTERSECTION"
      flagStr Interval = "INTERVAL"

instance FromJSON RegexpFlags where
  parseJSON = withText "RegexpFlags" parse
    where
      parse "ALL" = pure AllRegexpFlags
      parse "NONE" = pure NoRegexpFlags
      parse t = SomeRegexpFlags <$> parseNEJSON (String <$> T.splitOn "|" t)

data RegexpFlag
  = AnyString
  | Automaton
  | Complement
  | Empty
  | Intersection
  | Interval
  deriving stock (Eq, Show, Generic)

instance FromJSON RegexpFlag where
  parseJSON = withText "RegexpFlag" parse
    where
      parse "ANYSTRING" = pure AnyString
      parse "AUTOMATON" = pure Automaton
      parse "COMPLEMENT" = pure Complement
      parse "EMPTY" = pure Empty
      parse "INTERSECTION" = pure Intersection
      parse "INTERVAL" = pure Interval
      parse f = fail ("Unknown RegexpFlag: " <> show f)
