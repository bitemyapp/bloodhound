{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( From (..),
    Size (..),
    HitFields (..),
    Score,
    ShardId (..),
    DocId (..),
    FieldName (..),
    unFieldName,
    RelationName (..),
    QueryString (..),
    CacheName (..),
    CacheKey (..),
    Existence (..),
    NullValue (..),
    CutoffFrequency (..),
    Analyzer (..),
    MaxExpansions (..),
    Lenient (..),
    Tiebreaker (..),
    MinimumMatch (..),
    DisableCoord (..),
    IgnoreTermFrequency (..),
    MinimumTermFrequency (..),
    MaxQueryTerms (..),
    PrefixLength (..),
    PercentMatch (..),
    StopWord (..),
    QueryPath (..),
    AllowLeadingWildcard (..),
    EnablePositionIncrements (..),
    AnalyzeWildcard (..),
    MaxWordLength (..),
    MinWordLength (..),
    PhraseSlop (..),
    MinDocFrequency (..),
    MaxDocFrequency (..),
    AggregateParentScore (..),
    IgnoreUnmapped (..),
    MinChildren (..),
    MaxChildren (..),
    POSIXMS (..),
    Boost (..),
    BoostTerms (..),
    ReplicaCount (..),
    ShardCount (..),
    IndexName,
    unIndexName,
    mkIndexName,
    mkIndexNameSystem,
    qqIndexName,
    IndexAliasName (..),
    AliasName (..),
    aliasNameToIndexAliasName,
    indexAliasNameToAliasName,
    MaybeNA (..),
    SnapshotName (..),
    MS (..),
    unMS,
    TokenFilter (..),
    CharFilter (..),
    Missing (..),
    PrecisionThreshold (..),
    OnMissingValue (..),
    Keyed (..),
    Rewrite (..),
    QueryName (..),
    Format (..),
    RangeTimeZone (..),
    DateMathString (..),
    CaseInsensitive (..),
    Transpositions (..),
    MaxDeterminizedStates (..),
  )
where

import Control.Exception (throwIO)
import Data.ByteString qualified as BS
import Data.Char (isLetter, isLower)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Database.Bloodhound.Internal.Utils.Imports
import GHC.Generics
import Language.Haskell.TH
import Language.Haskell.TH.Quote

newtype From = From Int deriving newtype (Eq, Show, ToJSON, FromJSON)

newtype Size = Size Int deriving newtype (Eq, Show, ToJSON, FromJSON)

-- Used with scripts
newtype HitFields
  = HitFields (M.Map Text [Value])
  deriving newtype (Eq, Show)

instance FromJSON HitFields where
  parseJSON x =
    HitFields <$> parseJSON x

-- Slight misnomer.
type Score = Maybe Double

newtype ShardId = ShardId {shardId :: Int}
  deriving newtype (Eq, Show, FromJSON)

-- | 'DocId' is a generic wrapper value for expressing unique Document IDs.
--   Can be set by the user or created by ES itself. Often used in client
--   functions for poking at specific documents.
newtype DocId
  = DocId Text
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | 'FieldName' is used all over the place wherever a specific field within
--    a document needs to be specified, usually in 'Query's or 'Filter's.
newtype FieldName
  = FieldName Text
  deriving newtype (Eq, Read, Show, ToJSON, FromJSON, ToJSONKey, FromJSONKey, Hashable)

unFieldName :: FieldName -> Text
unFieldName (FieldName x) = x

-- | 'RelationName' describes a relation role between parend and child Documents
--    in a Join relarionship: https://www.elastic.co/guide/en/elasticsearch/reference/7.17/parent-join.html
newtype RelationName
  = RelationName Text
  deriving newtype (Eq, Read, Show, ToJSON, FromJSON)

-- | 'QueryString' is used to wrap query text bodies, be they human written or not.
newtype QueryString
  = QueryString Text
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- {-| 'Script' is often used in place of 'FieldName' to specify more
-- complex ways of extracting a value from a document.
-- -}
-- newtype Script =
--   Script { scriptText :: Text }
--   deriving newtype (Eq, Show)

-- | 'CacheName' is used in 'RegexpFilter' for describing the
--   'CacheKey' keyed caching behavior.
newtype CacheName
  = CacheName Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | 'CacheKey' is used in 'RegexpFilter' to key regex caching.
newtype CacheKey
  = CacheKey Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype Existence
  = Existence Bool
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype NullValue
  = NullValue Bool
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype CutoffFrequency
  = CutoffFrequency Double
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype Analyzer
  = Analyzer Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype MaxExpansions
  = MaxExpansions Int
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | 'Lenient', if set to true, will cause format based failures to be
--   ignored. I don't know what the bloody default is, Elasticsearch
--   documentation didn't say what it was. Let me know if you figure it out.
newtype Lenient
  = Lenient Bool
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype Tiebreaker
  = Tiebreaker Double
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | 'MinimumMatch' controls how many should clauses in the bool query should
--    match. Can be an absolute value (2) or a percentage (30%) or a
--    combination of both.
--    The current version only support absolute value.
newtype MinimumMatch
  = MinimumMatch Int
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype DisableCoord
  = DisableCoord Bool
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype IgnoreTermFrequency
  = IgnoreTermFrequency Bool
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype MinimumTermFrequency
  = MinimumTermFrequency Int
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype MaxQueryTerms
  = MaxQueryTerms Int
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | 'PrefixLength' is the prefix length used in queries, defaults to 0.
newtype PrefixLength
  = PrefixLength Int
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype PercentMatch
  = PercentMatch Double
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype StopWord
  = StopWord Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype QueryPath
  = QueryPath Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Allowing a wildcard at the beginning of a word (eg "*ing") is particularly
--   heavy, because all terms in the index need to be examined, just in case
--   they match. Leading wildcards can be disabled by setting
--   'AllowLeadingWildcard' to false.
newtype AllowLeadingWildcard
  = AllowLeadingWildcard Bool
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype EnablePositionIncrements
  = EnablePositionIncrements Bool
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | By default, wildcard terms in a query are not analyzed.
--   Setting 'AnalyzeWildcard' to true enables best-effort analysis.
newtype AnalyzeWildcard = AnalyzeWildcard Bool deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype MaxWordLength = MaxWordLength Int deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype MinWordLength = MinWordLength Int deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | 'PhraseSlop' sets the default slop for phrases, 0 means exact
--    phrase matches. Default is 0.
newtype PhraseSlop = PhraseSlop Int deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype MinDocFrequency = MinDocFrequency Int deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype MaxDocFrequency = MaxDocFrequency Int deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Indicates whether the relevance score of a matching parent document is aggregated into its child documents.
newtype AggregateParentScore = AggregateParentScore Bool deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Indicates whether to ignore an unmapped parent_type and not return any documents instead of an error.
newtype IgnoreUnmapped = IgnoreUnmapped Bool deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Maximum number of child documents that match the query allowed for a returned parent document.
--   If the parent document exceeds this limit, it is excluded from the search results.
newtype MinChildren = MinChildren Int deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Minimum number of child documents that match the query required to match the query for a returned parent document.
--   If the parent document does not meet this limit, it is excluded from the search results.
newtype MaxChildren = MaxChildren Int deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Newtype wrapper to parse ES's concerning tendency to in some APIs return a floating point number of milliseconds since epoch ಠ_ಠ
newtype POSIXMS = POSIXMS {posixMS :: UTCTime}
  deriving stock (Eq, Show)

instance ToJSON POSIXMS where
  toJSON (POSIXMS t) = toJSON t

instance FromJSON POSIXMS where
  parseJSON = withScientific "POSIXMS" (return . parse)
    where
      parse n =
        let n' = truncate n :: Integer
         in POSIXMS (posixSecondsToUTCTime (fromInteger (n' `div` 1000)))

newtype Boost
  = Boost Double
  deriving newtype (Eq, Show, ToJSON, FromJSON)

newtype BoostTerms
  = BoostTerms Double
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | 'ReplicaCount' is part of 'IndexSettings'
newtype ReplicaCount
  = ReplicaCount Int
  deriving newtype (Eq, Show, ToJSON)

-- | 'ShardCount' is part of 'IndexSettings'
newtype ShardCount
  = ShardCount Int
  deriving newtype (Eq, Show, ToJSON)

-- This insanity is because ES *sometimes* returns Replica/Shard counts as strings
instance FromJSON ReplicaCount where
  parseJSON v =
    parseAsInt v
      <|> parseAsString v
    where
      parseAsInt = fmap ReplicaCount . parseJSON
      parseAsString = withText "ReplicaCount" (fmap ReplicaCount . parseReadText)

instance FromJSON ShardCount where
  parseJSON v =
    parseAsInt v
      <|> parseAsString v
    where
      parseAsInt = fmap ShardCount . parseJSON
      parseAsString = withText "ShardCount" (fmap ShardCount . parseReadText)

-- | 'IndexName' is used to describe which index to query/create/delete
newtype IndexName
  = IndexName Text
  deriving stock (Eq, Ord, Show, Generic)
  deriving newtype (Hashable, Semigroup, ToJSON, ToJSONKey, FromJSONKey)

instance FromJSON IndexName where
  parseJSON x =
    parseJSON x >>= either (fail . T.unpack) return . mkIndexNameSystem

unIndexName :: IndexName -> Text
unIndexName (IndexName x) = x

-- | Build an 'IndexName' from 'Text', enforcing the Elasticsearch
-- naming rules: lowercase, no @\\\/*?\"\<\>| ,#:@, no leading @-+_+.\@,
-- no @.\@ or @..\@, at most 255 UTF-8 bytes. Returns the (human-readable)
-- failing rule as a 'Text' on the left.
--
-- The smart constructor is deliberately strict: wildcard patterns
-- (@*@, @?@) and comma-separated lists are rejected because they are
-- not valid /index names/ — they are valid /index targets/ for
-- read-side endpoints only. When the caller needs one of those (e.g.
-- @\"logs-*\"@ for a point-in-time or resolve-index call), use an
-- 'Database.Bloodhound.Internal.Versions.Common.Types.IndexPattern'
-- built via
-- 'Database.Bloodhound.Internal.Versions.Common.Types.mkIndexPattern'
-- together with the @...With@ variant that accepts it (such as
-- 'Database.Bloodhound.Common.Requests.openPointInTimeWith' or
-- 'Database.Bloodhound.Common.Requests.resolveIndex').
mkIndexName :: Text -> Either Text IndexName
mkIndexName name = do
  let check explanation p = if p then Right () else Left explanation
  check "Is empty" $ not $ T.null name
  check "Is longer than 255 bytes" $ BS.length (T.encodeUtf8 name) < 256
  check "Contains uppercase letter(s)" $ T.all (\x -> not (isLetter x) || isLower x) name
  check "Includes [\\/*?\"<>| ,#:]" $ T.all (flip notElem ("\\/*?\"<>| ,#:" :: String)) name
  check "Is (.|..)" $ notElem name [".", ".."]
  check "Starts with [-_+.]" $ maybe False (flip notElem ("-_+." :: String) . fst) $ T.uncons name
  return $ IndexName name

-- | 'mkIndexNameSystem' is like 'mkIndexName' but permits a leading
-- @.\@ (and the literal names @.\@ and @..\@), for hidden system indices
-- such as @.kibana@. The same wildcard\/comma caveat applies: a system
-- /pattern/ target (e.g. @.logs-*@) must be expressed as an
-- 'Database.Bloodhound.Internal.Versions.Common.Types.IndexPattern'
-- via
-- 'Database.Bloodhound.Internal.Versions.Common.Types.mkIndexPattern',
-- not via this constructor.
mkIndexNameSystem :: Text -> Either Text IndexName
mkIndexNameSystem name = do
  let check explanation p = if p then Right () else Left explanation
  check "Is empty" $ not $ T.null name
  check "Is longer than 255 bytes" $ BS.length (T.encodeUtf8 name) < 256
  check "Contains uppercase letter(s)" $ T.all (\x -> not (isLetter x) || isLower x) name
  check "Includes [\\/*?\"<>| ,#:]" $ T.all (flip notElem ("\\/*?\"<>| ,#:" :: String)) name
  check "Starts with [-_+]" $ maybe False (flip notElem ("-_+" :: String) . fst) $ T.uncons name
  return $ IndexName name

qqIndexName :: QuasiQuoter
qqIndexName =
  QuasiQuoter
    { quoteExp = \str -> do
        loc <- location
        IndexName n <- runIO $ parseIO mkIndexName loc str
        pure $ AppE (ConE 'IndexName) (LitE (StringL $ T.unpack n)),
      quotePat = undefined,
      quoteType = undefined,
      quoteDec = undefined
    }
  where
    parseIO :: (Text -> Either Text a) -> Loc -> String -> IO a
    parseIO p loc str =
      case p $ T.pack str of
        Left err ->
          throwIO $
            userError $
              mconcat
                [ "'",
                  str,
                  "'",
                  " is not a valid IndexName ",
                  "(",
                  T.unpack err,
                  ")",
                  " at ",
                  loc_filename loc,
                  ":",
                  show (loc_start loc),
                  "-",
                  show (loc_start loc)
                ]
        Right a ->
          return a

newtype IndexAliasName = IndexAliasName {indexAliasName :: IndexName}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | A bare alias name, used as a filter on the read-side alias
-- endpoints (e.g. @GET /{index}/_alias\/{name}@). Unlike
-- 'IndexAliasName' — which is the type carried by every write-side
-- alias operation ('createIndexAlias', 'deleteIndexAlias',
-- 'updateIndexAliases', ...) — 'AliasName' is only ever used to narrow
-- a lookup, never to identify an alias for mutation. The two types are
-- structurally identical (both wrap an 'IndexName') so
-- 'aliasNameToIndexAliasName' is a zero-cost conversion.
newtype AliasName = AliasName {aliasName :: IndexName}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Convert an 'AliasName' into the equivalent 'IndexAliasName', for
-- callers that read with 'getIndexAlias' and then mutate via the
-- write-side alias API.
aliasNameToIndexAliasName :: AliasName -> IndexAliasName
aliasNameToIndexAliasName (AliasName n) = IndexAliasName n

-- | The inverse of 'aliasNameToIndexAliasName': convert a write-side
-- 'IndexAliasName' (e.g. returned by 'indexAliasSummaryAlias') into
-- the 'AliasName' filter expected by 'getIndexAlias'.
indexAliasNameToAliasName :: IndexAliasName -> AliasName
indexAliasNameToAliasName (IndexAliasName n) = AliasName n

newtype MaybeNA a = MaybeNA {unMaybeNA :: Maybe a}
  deriving newtype (Eq, Show, Functor, Applicative, Monad)

instance (FromJSON a) => FromJSON (MaybeNA a) where
  parseJSON (String "NA") = pure $ MaybeNA Nothing
  parseJSON o = MaybeNA . Just <$> parseJSON o

newtype SnapshotName = SnapshotName {snapshotName :: Text}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Milliseconds
newtype MS = MS NominalDiffTime

-- keeps the unexported constructor warnings at bay
unMS :: MS -> NominalDiffTime
unMS (MS t) = t

instance FromJSON MS where
  parseJSON = withScientific "MS" (return . MS . parse)
    where
      parse n = fromInteger (truncate n * 1000)

newtype TokenFilter
  = TokenFilter Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype CharFilter
  = CharFilter Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype Missing
  = Missing Int
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype PrecisionThreshold
  = PrecisionThreshold Int
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype OnMissingValue
  = OnMissingValue Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

newtype Keyed
  = Keyed Bool
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Multi-term query rewrite strategy for fuzzy/regexp/prefix/wildcard
--   queries (e.g. @constant_score@, @scoring_boolean@,
--   @top_terms_N@, @top_terms_boost_N@,
--   @top_terms_blended_freqs_N@).
newtype Rewrite = Rewrite Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Name used to identify a query in the search response (the @_name@
--   field in the ES query DSL).
newtype QueryName = QueryName Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Date format pattern for range queries (e.g. @"yyyy-MM-dd"@).
newtype Format = Format Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Time zone (e.g. @"UTC"@ or @"+01:00"@) for date range queries. Named
--   'RangeTimeZone' to avoid clashing with 'Data.Time.LocalTime.TimeZone'.
newtype RangeTimeZone = RangeTimeZone Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | An Elasticsearch date-math string used as a range-query bound
--   (e.g. @"now-1d"@, @"now/d"@, @"2020-01-01||+1d"@). Carried opaquely:
--   ES evaluates the expression server-side, so the library does not
--   parse or interpret it. See
--   <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/common-options.html#date-math>.
--
--   Note: do not wrap a plain ISO-8601 timestamp in this newtype — the
--   'RangeValue' decoder tries 'UTCTime' before date-math, so an ISO value
--   carried here round-trips back as a 'RangeDate*' constructor, not
--   'RangeDateMath'. Use the typed date constructors for ISO timestamps.
newtype DateMathString = DateMathString Text
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Case-insensitive flag for term-level queries (regexp/wildcard/prefix).
newtype CaseInsensitive = CaseInsensitive Bool
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Whether edit-distance calculations include transpositions for fuzzy
--   queries.
newtype Transpositions = Transpositions Bool
  deriving newtype (Eq, Show, FromJSON, ToJSON)

-- | Maximum number of automaton states that a regexp query is allowed
--   to compile.
newtype MaxDeterminizedStates = MaxDeterminizedStates Int
  deriving newtype (Eq, Show, FromJSON, ToJSON)
