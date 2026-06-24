{-# LANGUAGE OverloadedStrings #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Query.Range
  ( GreaterThan (..),
    GreaterThanD (..),
    GreaterThanEq (..),
    GreaterThanEqD (..),
    LessThan (..),
    LessThanD (..),
    LessThanEq (..),
    LessThanEqD (..),
    RangeQuery (..),
    RangeRelation (..),
    RangeValue (..),
    RangeDateMathValue (..),
    mkRangeQuery,

    -- * Optics
    rangeQueryFieldLens,
    rangeQueryRangeLens,
    rangeQueryBoostLens,
    rangeQueryRelationLens,
    rangeQueryFormatLens,
    rangeQueryTimeZoneLens,
    rangeDateMathLtLens,
    rangeDateMathLteLens,
    rangeDateMathGtLens,
    rangeDateMathGteLens,
  )
where

import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Query.Commons
import GHC.Generics

data RangeQuery = RangeQuery
  { rangeQueryField :: FieldName,
    rangeQueryRange :: RangeValue,
    rangeQueryBoost :: Maybe Boost,
    rangeQueryRelation :: Maybe RangeRelation,
    rangeQueryFormat :: Maybe Format,
    rangeQueryTimeZone :: Maybe RangeTimeZone
  }
  deriving stock (Eq, Show, Generic)

rangeQueryFieldLens :: Lens' RangeQuery FieldName
rangeQueryFieldLens = lens rangeQueryField (\x y -> x {rangeQueryField = y})

rangeQueryRangeLens :: Lens' RangeQuery RangeValue
rangeQueryRangeLens = lens rangeQueryRange (\x y -> x {rangeQueryRange = y})

rangeQueryBoostLens :: Lens' RangeQuery (Maybe Boost)
rangeQueryBoostLens = lens rangeQueryBoost (\x y -> x {rangeQueryBoost = y})

rangeQueryRelationLens :: Lens' RangeQuery (Maybe RangeRelation)
rangeQueryRelationLens = lens rangeQueryRelation (\x y -> x {rangeQueryRelation = y})

rangeQueryFormatLens :: Lens' RangeQuery (Maybe Format)
rangeQueryFormatLens = lens rangeQueryFormat (\x y -> x {rangeQueryFormat = y})

rangeQueryTimeZoneLens :: Lens' RangeQuery (Maybe RangeTimeZone)
rangeQueryTimeZoneLens = lens rangeQueryTimeZone (\x y -> x {rangeQueryTimeZone = y})

instance ToJSON RangeQuery where
  toJSON (RangeQuery (FieldName fieldName) range boost relation format timeZone) =
    object [fromText fieldName .= object conjoined]
    where
      conjoined =
        rangeValueToPair range
          <> catMaybes
            [ ("boost" .=) <$> boost,
              ("relation" .=) <$> relation,
              ("format" .=) <$> format,
              ("time_zone" .=) <$> timeZone
            ]

instance FromJSON RangeQuery where
  parseJSON = withObject "RangeQuery" parse
    where
      parse = fieldTagged $ \fn o ->
        RangeQuery fn
          <$> parseJSON (Object o)
          <*> o .:? "boost"
          <*> o .:? "relation"
          <*> o .:? "format"
          <*> o .:? "time_zone"

mkRangeQuery :: FieldName -> RangeValue -> RangeQuery
mkRangeQuery f r = RangeQuery f r Nothing Nothing Nothing Nothing

-- | Indicates how a range query matches range terms for search. See the
--   @relation@ field of @range@ queries in the ES query DSL.
data RangeRelation
  = RangeRelationContains
  | RangeRelationWithin
  | RangeRelationIntersects
  deriving stock (Eq, Show, Generic)

instance ToJSON RangeRelation where
  toJSON RangeRelationContains = String "CONTAINS"
  toJSON RangeRelationWithin = String "WITHIN"
  toJSON RangeRelationIntersects = String "INTERSECTS"

instance FromJSON RangeRelation where
  parseJSON = withText "RangeRelation" parse
    where
      parse "CONTAINS" = pure RangeRelationContains
      parse "WITHIN" = pure RangeRelationWithin
      parse "INTERSECTS" = pure RangeRelationIntersects
      parse t = fail ("Unexpected RangeRelation: " <> show t)

newtype LessThan = LessThan Double deriving stock (Eq, Show, Generic)

newtype LessThanEq = LessThanEq Double deriving stock (Eq, Show, Generic)

newtype GreaterThan = GreaterThan Double deriving stock (Eq, Show, Generic)

newtype GreaterThanEq = GreaterThanEq Double deriving stock (Eq, Show, Generic)

newtype LessThanD = LessThanD UTCTime deriving stock (Eq, Show, Generic)

newtype LessThanEqD = LessThanEqD UTCTime deriving stock (Eq, Show, Generic)

newtype GreaterThanD = GreaterThanD UTCTime deriving stock (Eq, Show, Generic)

newtype GreaterThanEqD = GreaterThanEqD UTCTime deriving stock (Eq, Show, Generic)

data RangeValue
  = RangeDateLte LessThanEqD
  | RangeDateLt LessThanD
  | RangeDateGte GreaterThanEqD
  | RangeDateGt GreaterThanD
  | RangeDateGtLt GreaterThanD LessThanD
  | RangeDateGteLte GreaterThanEqD LessThanEqD
  | RangeDateGteLt GreaterThanEqD LessThanD
  | RangeDateGtLte GreaterThanD LessThanEqD
  | RangeDoubleLte LessThanEq
  | RangeDoubleLt LessThan
  | RangeDoubleGte GreaterThanEq
  | RangeDoubleGt GreaterThan
  | RangeDoubleGtLt GreaterThan LessThan
  | RangeDoubleGteLte GreaterThanEq LessThanEq
  | RangeDoubleGteLt GreaterThanEq LessThan
  | RangeDoubleGtLte GreaterThan LessThanEq
  | RangeDateMath RangeDateMathValue
  deriving stock (Eq, Show, Generic)

-- | A range over ES date-math string bounds (e.g. @"now-1d"@, @"now/d"@).
--   Each bound is optional, but at least one must be present when encoded;
--   the decoder rejects an all-'Nothing' body (matching the
--   @parseDate@\/@parseDouble@ fallthrough when no bound keys are present).
--   Bounds are 'DateMathString's carried opaquely — ES evaluates the
--   expression server-side. The 'RangeQuery'\'s 'rangeQueryFormat' and
--   'rangeQueryTimeZone' apply to these bounds just as they do to 'UTCTime'
--   bounds.
data RangeDateMathValue = RangeDateMathValue
  { rangeDateMathLt :: Maybe DateMathString,
    rangeDateMathLte :: Maybe DateMathString,
    rangeDateMathGt :: Maybe DateMathString,
    rangeDateMathGte :: Maybe DateMathString
  }
  deriving stock (Eq, Show, Generic)

rangeDateMathLtLens :: Lens' RangeDateMathValue (Maybe DateMathString)
rangeDateMathLtLens = lens rangeDateMathLt (\x y -> x {rangeDateMathLt = y})

rangeDateMathLteLens :: Lens' RangeDateMathValue (Maybe DateMathString)
rangeDateMathLteLens = lens rangeDateMathLte (\x y -> x {rangeDateMathLte = y})

rangeDateMathGtLens :: Lens' RangeDateMathValue (Maybe DateMathString)
rangeDateMathGtLens = lens rangeDateMathGt (\x y -> x {rangeDateMathGt = y})

rangeDateMathGteLens :: Lens' RangeDateMathValue (Maybe DateMathString)
rangeDateMathGteLens = lens rangeDateMathGte (\x y -> x {rangeDateMathGte = y})

parseRangeValue ::
  ( FromJSON t4,
    FromJSON t3,
    FromJSON t2,
    FromJSON t1
  ) =>
  (t3 -> t5) ->
  (t1 -> t6) ->
  (t4 -> t7) ->
  (t2 -> t8) ->
  (t5 -> t6 -> b) ->
  (t7 -> t6 -> b) ->
  (t5 -> t8 -> b) ->
  (t7 -> t8 -> b) ->
  (t5 -> b) ->
  (t6 -> b) ->
  (t7 -> b) ->
  (t8 -> b) ->
  Parser b ->
  Object ->
  Parser b
parseRangeValue
  mkGt
  mkLt
  mkGte
  mkLte
  fGtLt
  fGteLt
  fGtLte
  fGteLte
  fGt
  fLt
  fGte
  fLte
  nada
  o = do
    lt <- o .:? "lt"
    lte <- o .:? "lte"
    gt <- o .:? "gt"
    gte <- o .:? "gte"
    case (lt, lte, gt, gte) of
      (Just a, _, Just b, _) ->
        return (fGtLt (mkGt b) (mkLt a))
      (Just a, _, _, Just b) ->
        return (fGteLt (mkGte b) (mkLt a))
      (_, Just a, Just b, _) ->
        return (fGtLte (mkGt b) (mkLte a))
      (_, Just a, _, Just b) ->
        return (fGteLte (mkGte b) (mkLte a))
      (_, _, Just a, _) ->
        return (fGt (mkGt a))
      (Just a, _, _, _) ->
        return (fLt (mkLt a))
      (_, _, _, Just a) ->
        return (fGte (mkGte a))
      (_, Just a, _, _) ->
        return (fLte (mkLte a))
      (Nothing, Nothing, Nothing, Nothing) ->
        nada

instance FromJSON RangeValue where
  parseJSON = withObject "RangeValue" parse
    where
      parse o =
        parseDate o
          <|> parseDouble o
          <|> parseDateMath o
      parseDate o =
        parseRangeValue
          GreaterThanD
          LessThanD
          GreaterThanEqD
          LessThanEqD
          RangeDateGtLt
          RangeDateGteLt
          RangeDateGtLte
          RangeDateGteLte
          RangeDateGt
          RangeDateLt
          RangeDateGte
          RangeDateLte
          mzero
          o
      parseDouble o =
        parseRangeValue
          GreaterThan
          LessThan
          GreaterThanEq
          LessThanEq
          RangeDoubleGtLt
          RangeDoubleGteLt
          RangeDoubleGtLte
          RangeDoubleGteLte
          RangeDoubleGt
          RangeDoubleLt
          RangeDoubleGte
          RangeDoubleLte
          mzero
          o
      parseDateMath o = do
        lt <- o .:? "lt"
        lte <- o .:? "lte"
        gt <- o .:? "gt"
        gte <- o .:? "gte"
        if isNothing lt && isNothing lte && isNothing gt && isNothing gte
          then mzero
          else pure (RangeDateMath (RangeDateMathValue lt lte gt gte))

rangeValueToPair :: RangeValue -> [Pair]
rangeValueToPair rv = case rv of
  RangeDateLte (LessThanEqD t) -> ["lte" .= t]
  RangeDateGte (GreaterThanEqD t) -> ["gte" .= t]
  RangeDateLt (LessThanD t) -> ["lt" .= t]
  RangeDateGt (GreaterThanD t) -> ["gt" .= t]
  RangeDateGteLte (GreaterThanEqD l) (LessThanEqD g) -> ["gte" .= l, "lte" .= g]
  RangeDateGtLte (GreaterThanD l) (LessThanEqD g) -> ["gt" .= l, "lte" .= g]
  RangeDateGteLt (GreaterThanEqD l) (LessThanD g) -> ["gte" .= l, "lt" .= g]
  RangeDateGtLt (GreaterThanD l) (LessThanD g) -> ["gt" .= l, "lt" .= g]
  RangeDoubleLte (LessThanEq t) -> ["lte" .= t]
  RangeDoubleGte (GreaterThanEq t) -> ["gte" .= t]
  RangeDoubleLt (LessThan t) -> ["lt" .= t]
  RangeDoubleGt (GreaterThan t) -> ["gt" .= t]
  RangeDoubleGteLte (GreaterThanEq l) (LessThanEq g) -> ["gte" .= l, "lte" .= g]
  RangeDoubleGtLte (GreaterThan l) (LessThanEq g) -> ["gt" .= l, "lte" .= g]
  RangeDoubleGteLt (GreaterThanEq l) (LessThan g) -> ["gte" .= l, "lt" .= g]
  RangeDoubleGtLt (GreaterThan l) (LessThan g) -> ["gt" .= l, "lt" .= g]
  RangeDateMath (RangeDateMathValue lt lte gt gte) ->
    catMaybes
      [ ("lt" .=) <$> lt,
        ("lte" .=) <$> lte,
        ("gt" .=) <$> gt,
        ("gte" .=) <$> gte
      ]
