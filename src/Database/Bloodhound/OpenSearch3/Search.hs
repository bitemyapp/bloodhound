{-# LANGUAGE OverloadedStrings #-}

-- | OpenSearch 3 search bodies that can also carry caller-supplied DSL.
-- The regular 'OS.Search' and 'OS.SearchResult' APIs remain available.
module Database.Bloodhound.OpenSearch3.Search
  ( BoolClauses (..),
    emptyBool,
    filtered,
    allOf,
    anyOf,
    queryOnly,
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
    SearchStatus (..),
    completeSearch,
    VersionedHit (..),
    VersionedSearchResult (..),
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
--
-- @since 1.1.0.0
data BoolClauses a = BoolClauses
  { must :: [a],
    mustNot :: [a],
    should :: [a],
    filters :: [a],
    minimumShouldMatch :: Maybe OS.MinimumMatch
  }
  deriving stock (Eq, Show)

-- | @since 1.1.0.0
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

-- | @bool.filter@ clause holding the given clauses.
--
-- @since 1.1.0.0
filtered :: (ToJSON a) => [a] -> Value
filtered xs = toJSON emptyBool {filters = xs}

-- | @bool.must@ clause holding the given clauses.
--
-- @since 1.1.0.0
allOf :: (ToJSON a) => [a] -> Value
allOf xs = toJSON emptyBool {must = xs}

-- | @bool.should@ clause requiring at least one match; the empty list is
-- @match_none@.
--
-- @since 1.1.0.0
anyOf :: (ToJSON a) => [a] -> Value
anyOf [] = toJSON OS.QueryMatchNoneQuery
anyOf xs = toJSON emptyBool {should = xs, minimumShouldMatch = Just (OS.MinimumMatch 1)}

-- | Wrap a query in a top-level @query@ key.
--
-- @since 1.1.0.0
queryOnly :: (ToJSON a) => a -> Value
queryOnly q = object ["query" .= q]

-- | A term lookup value. 'RawTerm' is encoded verbatim.
--
-- @since 1.1.0.0
data TermValue = TextTerm Text | BooleanTerm Bool | IntegerTerm Integer | RawTerm Value
  deriving stock (Eq, Show)

instance ToJSON TermValue where
  toJSON (TextTerm t) = String t
  toJSON (BooleanTerm b) = Bool b
  toJSON (IntegerTerm n) = toJSON n
  toJSON (RawTerm v) = v

-- | @term@ lookup with the exact value.
--
-- @since 1.1.0.0
term :: Text -> TermValue -> Value
term field v = object ["term" .= object [Key.fromText field .= v]]

-- | @term@ lookup with @case_insensitive@ (OpenSearch 2.10+).
--
-- @since 1.1.0.0
insensitiveTerm :: Text -> Text -> Value
insensitiveTerm field v = object ["term" .= object [Key.fromText field .= object ["value" .= v, "case_insensitive" .= True]]]

-- | Name an object-valued clause, for example a bool or nested query.
-- Reject shorthand and multi-key inputs instead of dropping options.
--
-- @since 1.1.0.0
named :: (ToJSON a) => Text -> a -> Maybe Value
named label q = case toJSON q of
  Object o | [(k, Object body)] <- KM.toList o -> Just (object [k .= KM.insert "_name" (String label) body])
  _ -> Nothing

-- | @nested@ query on @path@.
--
-- @since 1.1.0.0
nested :: (ToJSON a) => Text -> Bool -> a -> Value
nested path ignoreUnmapped q = object ["nested" .= object ["path" .= path, "ignore_unmapped" .= ignoreUnmapped, "query" .= q]]

-- | A keyed @filters@ aggregation with optional sub-aggregations and an
-- optional catch-all bucket for documents matching none of the keyed filters.
--
-- @since 1.1.0.0
data KeyedFilters a = KeyedFilters
  { kfFilters :: Map Text a,
    kfAggregations :: OS.Aggregations,
    -- | @other_bucket@: add the catch-all bucket.
    kfOtherBucket :: Bool,
    -- | @other_bucket_key@: its key; server default @_other_@ when 'Nothing'.
    kfOtherBucketKey :: Maybe Text
  }
  deriving stock (Eq, Show)

instance (ToJSON a) => ToJSON (KeyedFilters a) where
  toJSON (KeyedFilters clauses children otherBucket otherKey) =
    object
      ( [ "filters"
            .= object
              ( ["filters" .= clauses]
                  <> ["other_bucket" .= True | otherBucket]
                  <> ["other_bucket_key" .= k | Just k <- [otherKey]]
              )
        ]
          <> ["aggs" .= children | not (null children)]
      )

-- | Fragment controls for the default unified highlighter. Each field may
-- override require_field_match independently of the global options.
--
-- @since 1.1.0.0
data UnifiedFragments = UnifiedFragments
  { ufFragmentFields :: Map Text (Maybe Bool),
    ufFragmentSize :: Int,
    ufFragmentCount :: Int,
    ufFragmentTags :: Maybe (Text, Text),
    ufNoMatchSize :: Maybe Int
  }
  deriving stock (Eq, Show)

-- | Highlight fields with a fragment size and a fragment count per field.
--
-- @since 1.1.0.0
fragments :: Map Text (Maybe Bool) -> Int -> Int -> UnifiedFragments
fragments fields size count = UnifiedFragments fields size count Nothing Nothing

instance ToJSON UnifiedFragments where
  toJSON f =
    object
      ( [ "fields" .= fmap field (ufFragmentFields f),
          "fragment_size" .= ufFragmentSize f,
          "number_of_fragments" .= ufFragmentCount f
        ]
          <> ["no_match_size" .= n | Just n <- [ufNoMatchSize f]]
          <> maybe [] (\(l, r) -> ["pre_tags" .= [l], "post_tags" .= [r]]) (ufFragmentTags f)
      )
    where
      field flag = object ["require_field_match" .= b | Just b <- [flag]]

-- | Sort specification on fields, in order of precedence.
--
-- @since 1.1.0.0
fieldSort :: [(Text, OS.SortOrder)] -> Value
fieldSort = toJSON . map (\(k, v) -> object [Key.fromText k .= v])

-- | HTTP method of a search.
--
-- @since 1.1.0.0
data SearchMethod = SearchGET | SearchPOST
  deriving stock (Eq, Show)

-- | Compose a search with additional top-level DSL fields. Explicit fields
-- win, including an explicit offset. A default @from@ of @0@ and
-- @track_scores@ of @false@ are omitted, for scroll and for callers that
-- distinguish absent keys from zero. 'OS.Search' cannot tell an explicit
-- @0@ or @False@ from its defaults, so those are stripped too; pass
-- @("from", Number 0)@ or @("track_scores", Bool False)@ in @extra@ to force
-- the key.
--
-- @since 1.1.0.0
searchBody :: OS.Search -> Object -> Value
searchBody search extra = case toJSON search of
  Object fields -> Object (KM.union extra (strip "from" (Number 0) (strip "track_scores" (Bool False) fields)))
  v -> v
  where
    strip key def fields
      | KM.lookup key fields == Just def = KM.delete key fields
      | otherwise = fields

-- | Send an already composed search body, for example one returned by
-- 'searchBody'. GET requires a server that accepts request bodies. The
-- response type is the caller's: 'OS.SearchResult' for plain searches,
-- 'VersionedSearchResult' when the body sets @version@ to @true@.
--
-- @since 1.1.0.0
searchByIndex :: (FromJSON r) => SearchMethod -> OS.IndexName -> OS.SearchOptions -> OS.SearchType -> Value -> OS.BHRequest OS.StatusDependant r
searchByIndex method index options kind body =
  OS.mkFullRequest verb endpoint (encode body)
  where
    verb = case method of SearchGET -> "GET"; SearchPOST -> "POST"
    endpoint = OS.mkEndpoint [OS.unIndexName index, "_search"] `OS.withQueries` R.searchOptionsParams options kind

-- | Shard and termination status of a search response, decoded independently
-- of the hits so aggregation-only responses and responses with filtered fields
-- can use the same completeness check.
--
-- @since 1.1.0.0
data SearchStatus = SearchStatus
  { ssTimedOut :: Bool,
    ssTerminatedEarly :: Bool,
    ssTotalShards :: Int,
    ssSuccessfulShards :: Int,
    -- | Shards removed by the can-match pre-filter. The server counts them
    -- in @total@, so they must count as complete here.
    ssSkippedShards :: Int,
    ssFailedShards :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON SearchStatus where
  parseJSON = withObject "SearchStatus" $ \o -> do
    if KM.member "error" o then fail "Search returned an error" else pure ()
    s <- o .: "_shards"
    SearchStatus
      <$> o .: "timed_out"
      <*> o .:? "terminated_early" .!= False
      <*> s .: "total"
      <*> s .: "successful"
      <*> s .:? "skipped" .!= 0
      <*> s .: "failed"

-- | True when nothing timed out or terminated early, no shard failed and none
-- was unallocated (unallocated shards count as neither successful nor failed).
-- Skipped shards passed the can-match pre-filter and count as complete.
--
-- @since 1.1.0.0
completeSearch :: SearchStatus -> Bool
completeSearch s =
  not (ssTimedOut s || ssTerminatedEarly s)
    && ssTotalShards s > 0
    && ssSuccessfulShards s + ssSkippedShards s == ssTotalShards s
    && ssFailedShards s == 0

-- | A hit requested with @version=true@ in the body. The source and ID are
-- parameterised so callers can require a particular document shape and ID
-- representation.
--
-- @since 1.1.0.0
data VersionedHit i a = VersionedHit
  { vhIndex :: Text,
    vhId :: i,
    vhVersion :: Int64,
    vhScore :: Maybe Double,
    vhSource :: a,
    vhHighlights :: KM.KeyMap [Text]
  }
  deriving stock (Eq, Show)

instance (FromJSON i, FromJSON a) => FromJSON (VersionedHit i a) where
  parseJSON = withObject "VersionedHit" $ \o ->
    VersionedHit
      <$> o .: "_index"
      <*> o .: "_id"
      <*> o .: "_version"
      <*> o .:? "_score"
      <*> o .: "_source"
      <*> o .:? "highlight" .!= KM.empty

-- | Envelope for a search sent with @version=true@ in the body.
--
-- @since 1.1.0.0
data VersionedSearchResult i a = VersionedSearchResult
  { vsStatus :: SearchStatus,
    vsTotal :: Maybe OS.HitsTotal,
    vsHits :: [VersionedHit i a]
  }
  deriving stock (Eq, Show)

instance (FromJSON i, FromJSON a) => FromJSON (VersionedSearchResult i a) where
  parseJSON = withObject "VersionedSearchResult" $ \o -> do
    status <- parseJSON (Object o)
    h <- o .: "hits"
    VersionedSearchResult status <$> h .:? "total" <*> h .: "hits"
