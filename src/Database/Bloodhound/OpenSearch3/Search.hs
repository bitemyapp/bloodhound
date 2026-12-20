{-# LANGUAGE OverloadedStrings #-}

-- | OpenSearch 3 search bodies that can also carry caller-supplied DSL.
-- The regular 'OS.Search' and 'OS.SearchResult' APIs remain available.
module Database.Bloodhound.OpenSearch3.Search
  ( BoolClauses (..),
    emptyBool,
    filtered,
    allOf,
    anyOf,
    queryBody,
    TermValue (..),
    term,
    insensitiveTerm,
    named,
    nested,
    KeyedFilters (..),
    UnifiedFragments (..),
    fragments,
    fieldSort,
    SearchMethod (..),
    searchBody,
    searchByIndex,
    initialScroll,
    SearchStatus (..),
    completeSearch,
    VersionedHit (..),
  )
where

import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Database.Bloodhound.OpenSearch3.Requests qualified as R
import Database.Bloodhound.OpenSearch3.Types qualified as OS

-- | Boolean composition of typed queries or previously encoded clauses.
data BoolClauses a = BoolClauses
  { must :: [a],
    mustNot :: [a],
    should :: [a],
    filters :: [a],
    minimumShouldMatch :: Maybe OS.MinimumMatch
  }
  deriving stock (Eq, Show)

emptyBool :: BoolClauses a
emptyBool = BoolClauses [] [] [] [] Nothing

instance (ToJSON a) => ToJSON (BoolClauses a) where
  toJSON b =
    object
      [ "bool"
          .= object
            ( ["must" .= must b | not (null (must b))]
                <> ["must_not" .= mustNot b | not (null (mustNot b))]
                <> ["should" .= should b | not (null (should b))]
                <> ["filter" .= filters b | not (null (filters b))]
                <> ["minimum_should_match" .= n | Just n <- [minimumShouldMatch b]]
            )
      ]

filtered, allOf, anyOf :: (ToJSON a) => [a] -> Value
filtered xs = toJSON emptyBool {filters = xs}
allOf xs = toJSON emptyBool {must = xs}
anyOf [] = toJSON OS.QueryMatchNoneQuery
anyOf xs = toJSON emptyBool {should = xs, minimumShouldMatch = Just (OS.MinimumMatch 1)}

queryBody :: (ToJSON a) => a -> Value
queryBody q = object ["query" .= q]

data TermValue = TextTerm Text | BooleanTerm Bool | IntegerTerm Integer
  deriving stock (Eq, Show)

instance ToJSON TermValue where
  toJSON (TextTerm t) = String t
  toJSON (BooleanTerm b) = Bool b
  toJSON (IntegerTerm n) = toJSON n

term :: Text -> TermValue -> Value
term field v = object ["term" .= object [Key.fromText field .= v]]

insensitiveTerm :: Text -> Text -> Value
insensitiveTerm field v = object ["term" .= object [Key.fromText field .= object ["value" .= v, "case_insensitive" .= True]]]

-- | Name an object-valued clause, for example a bool or nested query.
-- Reject shorthand and multi-key inputs instead of dropping options.
named :: (ToJSON a) => Text -> a -> Maybe Value
named label q = case toJSON q of
  Object o | [(k, Object body)] <- KM.toList o -> Just (object [k .= KM.insert "_name" (String label) body])
  _ -> Nothing

nested :: (ToJSON a) => Text -> Bool -> a -> Value
nested path ignoreUnmapped q = object ["nested" .= object ["path" .= path, "ignore_unmapped" .= ignoreUnmapped, "query" .= q]]

-- | A keyed filters bucket with optional sub-aggregations.
data KeyedFilters a = KeyedFilters (Map Text a) OS.Aggregations
  deriving stock (Eq, Show)

instance (ToJSON a) => ToJSON (KeyedFilters a) where
  toJSON (KeyedFilters clauses children) = object (["filters" .= object ["filters" .= clauses]] <> ["aggs" .= children | not (null children)])

-- | Fragment controls for the default unified highlighter. Each field may
-- override require_field_match independently of the global options.
data UnifiedFragments = UnifiedFragments
  { fragmentFields :: Map Text (Maybe Bool),
    fragmentSize :: Int,
    fragmentCount :: Int,
    fragmentTags :: Maybe (Text, Text),
    noMatchSize :: Maybe Int
  }
  deriving stock (Eq, Show)

fragments :: Map Text (Maybe Bool) -> Int -> Int -> UnifiedFragments
fragments fields size count = UnifiedFragments fields size count Nothing Nothing

instance ToJSON UnifiedFragments where
  toJSON f =
    object
      ( [ "fields" .= fmap field (fragmentFields f),
          "fragment_size" .= fragmentSize f,
          "number_of_fragments" .= fragmentCount f
        ]
          <> ["no_match_size" .= n | Just n <- [noMatchSize f]]
          <> maybe [] (\(l, r) -> ["pre_tags" .= [l], "post_tags" .= [r]]) (fragmentTags f)
      )
    where
      field flag = object ["require_field_match" .= b | Just b <- [flag]]

fieldSort :: [(Text, OS.SortOrder)] -> Value
fieldSort = toJSON . map (\(k, v) -> object [Key.fromText k .= v])

data SearchMethod = SearchGET | SearchPOST deriving stock (Eq, Show)

-- | Compose a search with additional top-level DSL fields. Explicit fields
-- win, including an explicit offset. Omit implicit defaults for scroll and
-- callers that distinguish absent keys from zero.
searchBody :: OS.Search -> Object -> Value
searchBody search extra = case toJSON search of
  Object fields -> Object (KM.union extra (strip "from" (Number 0) (strip "track_scores" (Bool False) fields)))
  v -> v
  where
    strip key def fields
      | KM.lookup key fields == Just def = KM.delete key fields
      | otherwise = fields

-- | Use an already composed search body, for example one returned by
-- 'searchBody'. GET requires a server that accepts request bodies.
searchByIndex :: (FromJSON a) => SearchMethod -> OS.IndexName -> OS.SearchOptions -> OS.SearchType -> Value -> OS.BHRequest OS.StatusDependant (OS.SearchResult a)
searchByIndex method index options kind body =
  OS.mkFullRequest verb endpoint (encode body)
  where
    verb = case method of SearchGET -> "GET"; SearchPOST -> "POST"
    endpoint = OS.mkEndpoint [OS.unIndexName index, "_search"] `OS.withQueries` R.searchOptionsParams options kind

-- | Start a scroll with the requested keep-alive and search options.
initialScroll :: (FromJSON a) => Text -> OS.IndexName -> OS.SearchOptions -> OS.Search -> OS.BHRequest OS.StatusDependant (OS.SearchResult a)
initialScroll duration index options search =
  let req = R.searchByIndexWith index options search
   in req {OS.bhRequestEndpoint = OS.bhRequestEndpoint req `OS.withQueries` [("scroll", Just duration)]}

-- | Decode independently of the hits so aggregation-only responses and
-- responses with filtered fields can use the same completeness checks.
data SearchStatus = SearchStatus
  {timedOut :: Bool, terminatedEarly :: Bool, totalShards :: Int, successfulShards :: Int, failedShards :: Int}
  deriving stock (Eq, Show)

instance FromJSON SearchStatus where
  parseJSON = withObject "SearchStatus" $ \o -> do
    if KM.member "error" o then fail "Search returned an error" else pure ()
    s <- o .: "_shards"
    SearchStatus <$> o .: "timed_out" <*> o .:? "terminated_early" .!= False <*> s .: "total" <*> s .: "successful" <*> s .: "failed"

completeSearch :: SearchStatus -> Bool
completeSearch s = not (timedOut s || terminatedEarly s) && totalShards s > 0 && successfulShards s == totalShards s && failedShards s == 0

-- | A hit requested with version=true. The source and ID are parameterised
-- so callers can require a particular document shape and ID representation.
data VersionedHit i a = VersionedHit
  {hitIndex :: Text, hitId :: i, hitVersion :: Int64, hitScore :: Maybe Double, hitSource :: a, hitHighlights :: KM.KeyMap [Text]}
  deriving stock (Eq, Show)

instance (FromJSON i, FromJSON a) => FromJSON (VersionedHit i a) where
  parseJSON = withObject "VersionedHit" $ \o -> do
    if KM.member "error" o then fail "Hit returned an error" else pure ()
    VersionedHit <$> o .: "_index" <*> o .: "_id" <*> o .: "_version" <*> o .:? "_score" <*> o .: "_source" <*> o .:? "highlight" .!= KM.empty
