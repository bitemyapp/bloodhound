{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.QueryRules
  ( -- * Identity
    RulesetId (..),
    unRulesetId,
    RuleId (..),
    unRuleId,

    -- * Ruleset body
    QueryRuleset (..),
    Rule (..),
    RuleType (..),
    ruleTypeToText,
    ruleTypeFromText,
    Criterion (..),
    PinnedDoc (..),
    PinnedActions (..),

    -- * GET response
    QueryRulesetInfo (..),

    -- * PUT response
    QueryRulesetPutResponse (..),
    queryRulesetPutResponseResultLens,

    -- * Test request body
    QueryRulesetTest (..),

    -- * Test response
    QueryRulesetTestResponse (..),
    QueryRulesetTestMatchedRule (..),

    -- * Lenses
    rulesetIdLens,
    ruleIdLens,
    queryRulesetRulesLens,
    ruleRuleIdLens,
    ruleTypeLens,
    ruleCriteriaLens,
    ruleActionsLens,
    rulePriorityLens,
    pinnedDocIndexLens,
    pinnedDocIdLens,
    pinnedActionsDocsLens,
    pinnedActionsIdsLens,
    queryRulesetInfoIdLens,
    queryRulesetInfoRulesLens,
    queryRulesetPutResponseResultLens,
    queryRulesetTestMatchCriteriaLens,
    queryRulesetTestResponseTotalLens,
    queryRulesetTestResponseMatchedLens,
    queryRulesetTestMatchedRuleRulesetIdLens,
    queryRulesetTestMatchedRuleRuleIdLens,
  )
where

import Data.Aeson
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.String (IsString)
import Database.Bloodhound.Internal.Utils.Imports

-- | The @{ruleset_id}@ path segment of
-- @\/_query_rules\/{ruleset_id}@ and the matching top-level key of the
-- @GET@ response. Unlike 'IndexName', this is a plain opaque
-- identifier with no validation rules.
newtype RulesetId = RulesetId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unRulesetId :: RulesetId -> Text
unRulesetId (RulesetId x) = x

rulesetIdLens :: Lens' RulesetId Text
rulesetIdLens = lens unRulesetId (\_ y -> RulesetId y)

-- | The @rule_id@ of an individual rule within a 'QueryRuleset'. Plain
-- opaque identifier.
newtype RuleId = RuleId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unRuleId :: RuleId -> Text
unRuleId (RuleId x) = x

ruleIdLens :: Lens' RuleId Text
ruleIdLens = lens unRuleId (\_ y -> RuleId y)

-- | The top-level request body of @PUT \/_query_rules\/{ruleset_id}@
-- and the @rules@ sub-array of the @GET@ response. A ruleset is an
-- ordered list of 'Rule's; Elasticsearch evaluates them top-down and
-- applies the actions of the first matching rule.
newtype QueryRuleset = QueryRuleset
  { qrRules :: [Rule]
  }
  deriving stock (Eq, Show)

instance ToJSON QueryRuleset where
  toJSON QueryRuleset {..} =
    object ["rules" .= qrRules]

instance FromJSON QueryRuleset where
  parseJSON = withObject "QueryRuleset" $ \o ->
    QueryRuleset <$> o .: "rules"

queryRulesetRulesLens :: Lens' QueryRuleset [Rule]
queryRulesetRulesLens = lens qrRules (\x y -> x {qrRules = y})

-- | The @type@ discriminant of a rule.
--
-- @pinned@: promote documents to the top of the result list (the
-- @docs@ and @ids@ actions).
--
-- @exclude@: exclude documents from the result list entirely
-- (Elasticsearch 8.10+).
--
-- 'OtherRuleType' is the forward-compatibility escape hatch.
data RuleType
  = PinnedRuleType
  | ExcludeRuleType
  | OtherRuleType Text
  deriving stock (Eq, Show)

ruleTypeToText :: RuleType -> Text
ruleTypeToText = \case
  PinnedRuleType -> "pinned"
  ExcludeRuleType -> "exclude"
  OtherRuleType t -> t

ruleTypeFromText :: Text -> RuleType
ruleTypeFromText t
  | t == "pinned" = PinnedRuleType
  | t == "exclude" = ExcludeRuleType
  | otherwise = OtherRuleType t

instance ToJSON RuleType where
  toJSON = String . ruleTypeToText

instance FromJSON RuleType where
  parseJSON = withText "RuleType" (pure . ruleTypeFromText)

-- | A single rule within a 'QueryRuleset'.
--
-- 'rPriority' is the optional @priority@ field: when two rules both
-- match, the lower-priority rule wins. It is omitted from the wire when
-- 'Nothing' and decodes to 'Nothing' when the server omits it (older
-- ES versions).
data Rule = Rule
  { rRuleId :: RuleId,
    rType :: RuleType,
    rCriteria :: [Criterion],
    rActions :: PinnedActions,
    rPriority :: Maybe Int
  }
  deriving stock (Eq, Show)

instance ToJSON Rule where
  toJSON Rule {..} =
    object $
      [ "rule_id" .= rRuleId,
        "type" .= rType,
        "criteria" .= rCriteria,
        "actions" .= rActions
      ]
        ++ [ "priority" .= p
             | Just p <- [rPriority]
           ]

instance FromJSON Rule where
  parseJSON = withObject "Rule" $ \o ->
    Rule
      <$> o .: "rule_id"
      <*> o .: "type"
      <*> o .: "criteria"
      <*> o .: "actions"
      <*> o .:? "priority"

ruleRuleIdLens :: Lens' Rule RuleId
ruleRuleIdLens = lens rRuleId (\x y -> x {rRuleId = y})

ruleTypeLens :: Lens' Rule RuleType
ruleTypeLens = lens rType (\x y -> x {rType = y})

ruleCriteriaLens :: Lens' Rule [Criterion]
ruleCriteriaLens = lens rCriteria (\x y -> x {rCriteria = y})

ruleActionsLens :: Lens' Rule PinnedActions
ruleActionsLens = lens rActions (\x y -> x {rActions = y})

rulePriorityLens :: Lens' Rule (Maybe Int)
rulePriorityLens = lens rPriority (\x y -> x {rPriority = y})

-- | One entry in a rule's @criteria@ list. A rule matches when /all/
-- of its criteria match the search request context.
--
-- The Elasticsearch wire shape is
-- @{"type": <tag>, "metadata": <context_key>, "values": [...]}@, with
-- @always@ and @global@ as the only variants that omit @metadata@ and
-- @values@. (@global@ is the GA name for @always@; it is kept as a
-- distinct constructor so that round-tripping preserves the exact tag
-- the server sent.) Each typed variant below maps directly to one
-- @type@ tag; the 'GenericCriterion' escape hatch preserves any future
-- criterion shape this binding does not yet model.
data Criterion
  = AlwaysCriterion
  | GlobalCriterion
  | ExactCriterion Text (NonEmpty Value)
  | FuzzyCriterion Text (NonEmpty Value)
  | ContainsCriterion Text (NonEmpty Value)
  | PrefixCriterion Text (NonEmpty Value)
  | SuffixCriterion Text (NonEmpty Value)
  | GreaterThanCriterion Text Value
  | GreaterThanEqualCriterion Text Value
  | LessThanCriterion Text Value
  | LessThanEqualCriterion Text Value
  | GenericCriterion Value
  deriving stock (Eq, Show)

instance ToJSON Criterion where
  toJSON = \case
    AlwaysCriterion ->
      object ["type" .= ("always" :: Text)]
    GlobalCriterion ->
      object ["type" .= ("global" :: Text)]
    ExactCriterion md vals ->
      criterionObject "exact" md (toList vals)
    FuzzyCriterion md vals ->
      criterionObject "fuzzy" md (toList vals)
    ContainsCriterion md vals ->
      criterionObject "contains" md (toList vals)
    PrefixCriterion md vals ->
      criterionObject "prefix" md (toList vals)
    SuffixCriterion md vals ->
      criterionObject "suffix" md (toList vals)
    GreaterThanCriterion md v ->
      criterionObject "gt" md [v]
    GreaterThanEqualCriterion md v ->
      criterionObject "gte" md [v]
    LessThanCriterion md v ->
      criterionObject "lt" md [v]
    LessThanEqualCriterion md v ->
      criterionObject "lte" md [v]
    GenericCriterion v -> v

criterionObject :: Text -> Text -> [Value] -> Value
criterionObject ty metadata values =
  object
    [ "type" .= ty,
      "metadata" .= metadata,
      "values" .= values
    ]

instance FromJSON Criterion where
  parseJSON = withObject "Criterion" $ \o -> do
    ty <- typeName o
    case ty of
      "always" -> pure AlwaysCriterion
      "global" -> pure GlobalCriterion
      "exact" -> ExactCriterion <$> o .: "metadata" <*> valuesNE o
      "fuzzy" -> FuzzyCriterion <$> o .: "metadata" <*> valuesNE o
      "contains" -> ContainsCriterion <$> o .: "metadata" <*> valuesNE o
      "prefix" -> PrefixCriterion <$> o .: "metadata" <*> valuesNE o
      "suffix" -> SuffixCriterion <$> o .: "metadata" <*> valuesNE o
      "gt" -> GreaterThanCriterion <$> o .: "metadata" <*> singleValue o
      "gte" -> GreaterThanEqualCriterion <$> o .: "metadata" <*> singleValue o
      "lt" -> LessThanCriterion <$> o .: "metadata" <*> singleValue o
      "lte" -> LessThanEqualCriterion <$> o .: "metadata" <*> singleValue o
      _ -> pure (GenericCriterion (Object o))
    where
      typeName obj = (obj .: "type") :: Parser Text
      valuesNE obj = do
        vs <- (obj .: "values") :: Parser [Value]
        case vs of
          [] -> fail "Criterion: \"values\" array is empty"
          (x : xs) -> pure (x :| xs)
      singleValue obj = do
        vs <- (obj .: "values") :: Parser [Value]
        case vs of
          [v] -> pure v
          [] -> fail "Criterion: \"values\" array is empty (expected exactly one)"
          _ -> fail "Criterion: \"values\" array has multiple entries (expected exactly one)"

-- | A pinned-doc reference: either @{"_index": ..., "_id": ...}@ or
-- the bare @{"_id": ...}@ form. The @_index@ is optional because ES
-- accepts a bare @_id@ when the rule's caller knows the index from
-- the search context.
data PinnedDoc = PinnedDoc
  { pdIndex :: Maybe Text,
    pdId :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON PinnedDoc where
  toJSON PinnedDoc {..} =
    omitNulls
      [ "_index" .= pdIndex,
        "_id" .= pdId
      ]

instance FromJSON PinnedDoc where
  parseJSON = withObject "PinnedDoc" $ \o ->
    PinnedDoc
      <$> o .:? "_index"
      <*> o .: "_id"

pinnedDocIndexLens :: Lens' PinnedDoc (Maybe Text)
pinnedDocIndexLens = lens pdIndex (\x y -> x {pdIndex = y})

pinnedDocIdLens :: Lens' PinnedDoc Text
pinnedDocIdLens = lens pdId (\x y -> x {pdId = y})

-- | @actions@ payload of a rule. Exactly one of @docs@ or @ids@
-- should be non-empty for a valid rule (Elasticsearch validates this
-- server-side).
data PinnedActions = PinnedActions
  { paDocs :: [PinnedDoc],
    paIds :: [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON PinnedActions where
  toJSON PinnedActions {..} =
    omitNulls
      [ "docs" .= paDocs,
        "ids" .= paIds
      ]

instance FromJSON PinnedActions where
  parseJSON = withObject "PinnedActions" $ \o ->
    PinnedActions
      <$> o .:? "docs" .!= []
      <*> o .:? "ids" .!= []

pinnedActionsDocsLens :: Lens' PinnedActions [PinnedDoc]
pinnedActionsDocsLens = lens paDocs (\x y -> x {paDocs = y})

pinnedActionsIdsLens :: Lens' PinnedActions [Text]
pinnedActionsIdsLens = lens paIds (\x y -> x {paIds = y})

-- | Wrapper returned by @GET \/_query_rules\/{ruleset_id}@. The
-- Elasticsearch response shape is the flat object
-- @{"ruleset_id": "...", "rules": [...]}@ — the same shape as the
-- PUT body plus the path-echoed @ruleset_id@.
data QueryRulesetInfo = QueryRulesetInfo
  { qriId :: RulesetId,
    qriRules :: [Rule]
  }
  deriving stock (Eq, Show)

instance ToJSON QueryRulesetInfo where
  toJSON QueryRulesetInfo {..} =
    object
      [ "ruleset_id" .= qriId,
        "rules" .= qriRules
      ]

instance FromJSON QueryRulesetInfo where
  parseJSON = withObject "QueryRulesetInfo" $ \o ->
    QueryRulesetInfo
      <$> o .: "ruleset_id"
      <*> o .: "rules"

queryRulesetInfoIdLens :: Lens' QueryRulesetInfo RulesetId
queryRulesetInfoIdLens = lens qriId (\x y -> x {qriId = y})

queryRulesetInfoRulesLens :: Lens' QueryRulesetInfo [Rule]
queryRulesetInfoRulesLens = lens qriRules (\x y -> x {qriRules = y})

-- | Response body of @PUT \/_query_rules\/{ruleset_id}@. The server
-- echoes @{"result": "created"}@ or @{"result": "updated"}@ depending
-- on whether the ruleset was newly created or overwrote an existing
-- one. Unlike many other PUT endpoints in Elasticsearch, this one
-- does /not/ return an @acknowledged@ flag.
newtype QueryRulesetPutResponse = QueryRulesetPutResponse
  { qrprResult :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON QueryRulesetPutResponse where
  toJSON QueryRulesetPutResponse {..} =
    object ["result" .= qrprResult]

instance FromJSON QueryRulesetPutResponse where
  parseJSON = withObject "QueryRulesetPutResponse" $ \o ->
    QueryRulesetPutResponse <$> o .: "result"

queryRulesetPutResponseResultLens :: Lens' QueryRulesetPutResponse Text
queryRulesetPutResponseResultLens =
  lens qrprResult (\x y -> x {qrprResult = y})

-- | Request body of @POST \/_query_rules\/{ruleset_id}\/_test@
-- (Elasticsearch 8.10+). The @match_criteria@ map carries the
-- hypothetical search-request metadata that the ruleset's
-- @criteria.metadata@ keys are evaluated against. Keys are arbitrary
-- metadata field names (e.g. @"user_query"@, @"user_country"@); values
-- are any JSON the corresponding 'Criterion' variant expects (most
-- often strings, but the wire schema is intentionally free-form).
newtype QueryRulesetTest = QueryRulesetTest
  { qrtMatchCriteria :: Map Text Value
  }
  deriving stock (Eq, Show)

instance ToJSON QueryRulesetTest where
  toJSON QueryRulesetTest {..} =
    object ["match_criteria" .= qrtMatchCriteria]

instance FromJSON QueryRulesetTest where
  parseJSON = withObject "QueryRulesetTest" $ \o ->
    QueryRulesetTest <$> o .: "match_criteria"

queryRulesetTestMatchCriteriaLens :: Lens' QueryRulesetTest (Map Text Value)
queryRulesetTestMatchCriteriaLens =
  lens qrtMatchCriteria (\x y -> x {qrtMatchCriteria = y})

-- | One entry in the @matched_rules@ array of a
-- 'QueryRulesetTestResponse'. Elasticsearch echoes back the
-- @ruleset_id@ (the path-echoed ruleset that owned the match) and the
-- @rule_id@ of the individual rule that fired. The response does /not/
-- include the rule's @actions@, @ids@, or @docs@ — only the
-- identifiers.
data QueryRulesetTestMatchedRule = QueryRulesetTestMatchedRule
  { qrtmrRulesetId :: RulesetId,
    qrtmrRuleId :: RuleId
  }
  deriving stock (Eq, Show)

instance ToJSON QueryRulesetTestMatchedRule where
  toJSON QueryRulesetTestMatchedRule {..} =
    object
      [ "ruleset_id" .= qrtmrRulesetId,
        "rule_id" .= qrtmrRuleId
      ]

instance FromJSON QueryRulesetTestMatchedRule where
  parseJSON = withObject "QueryRulesetTestMatchedRule" $ \o ->
    QueryRulesetTestMatchedRule
      <$> o .: "ruleset_id"
      <*> o .: "rule_id"

queryRulesetTestMatchedRuleRulesetIdLens ::
  Lens' QueryRulesetTestMatchedRule RulesetId
queryRulesetTestMatchedRuleRulesetIdLens =
  lens qrtmrRulesetId (\x y -> x {qrtmrRulesetId = y})

queryRulesetTestMatchedRuleRuleIdLens ::
  Lens' QueryRulesetTestMatchedRule RuleId
queryRulesetTestMatchedRuleRuleIdLens =
  lens qrtmrRuleId (\x y -> x {qrtmrRuleId = y})

-- | Response body of @POST \/_query_rules\/{ruleset_id}\/_test@
-- (Elasticsearch 8.10+). The server evaluates the supplied
-- 'QueryRulesetTest' match criteria against every rule in the stored
-- ruleset and returns how many matched ('qrtTotal') plus the
-- identifying pair of each match ('qrtMatched').
data QueryRulesetTestResponse = QueryRulesetTestResponse
  { qrtTotal :: Int,
    qrtMatched :: [QueryRulesetTestMatchedRule]
  }
  deriving stock (Eq, Show)

instance ToJSON QueryRulesetTestResponse where
  toJSON QueryRulesetTestResponse {..} =
    object
      [ "total_matched_rules" .= qrtTotal,
        "matched_rules" .= qrtMatched
      ]

instance FromJSON QueryRulesetTestResponse where
  parseJSON = withObject "QueryRulesetTestResponse" $ \o ->
    QueryRulesetTestResponse
      <$> o .: "total_matched_rules"
      <*> o .: "matched_rules"

queryRulesetTestResponseTotalLens :: Lens' QueryRulesetTestResponse Int
queryRulesetTestResponseTotalLens =
  lens qrtTotal (\x y -> x {qrtTotal = y})

queryRulesetTestResponseMatchedLens ::
  Lens' QueryRulesetTestResponse [QueryRulesetTestMatchedRule]
queryRulesetTestResponseMatchedLens =
  lens qrtMatched (\x y -> x {qrtMatched = y})
