{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.Synonyms
  ( -- * Identity
    SynonymsSetId (..),
    unSynonymsSetId,

    -- * Rule
    SynonymRule (..),

    -- * PUT request body
    SynonymsSet (..),

    -- * GET response
    SynonymsSetInfo (..),

    -- * PUT response
    SynonymsSetPutResponse (..),
    synonymsSetPutResponseAcknowledgedLens,
    synonymsSetPutResponseResultLens,

    -- * GET query parameters
    SynonymsGetOptions (..),
    defaultSynonymsGetOptions,
    synonymsGetOptionsParams,
    synonymsGetOptionsFromLens,
    synonymsGetOptionsSizeLens,

    -- * Lenses
    synonymsSetIdLens,
    synonymRuleIdLens,
    synonymRuleSynonymsLens,
    synonymsSetRulesLens,
    synonymsSetInfoCountLens,
    synonymsSetInfoRulesLens,
  )
where

import Data.Aeson
import Data.Maybe (catMaybes)
import Data.String (IsString)
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports

-- | The @<synonyms_set>@ path segment of
-- @\/_synonyms\/<synonyms_set>@. Unlike 'IndexName', this is a plain
-- opaque identifier with no validation rules; it is used both as the
-- URL path component and (unlike query rules) is /not/ echoed verbatim
-- in the GET response body, which instead returns the rule list.
newtype SynonymsSetId = SynonymsSetId Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unSynonymsSetId :: SynonymsSetId -> Text
unSynonymsSetId (SynonymsSetId x) = x

synonymsSetIdLens :: Lens' SynonymsSetId Text
synonymsSetIdLens = lens unSynonymsSetId (\_ y -> SynonymsSetId y)

-- | A single synonym rule, used both inside the 'SynonymsSet' PUT body
-- and the 'SynonymsSetInfo' GET response. The wire shape is
-- @{"id": "...", "synonyms": "..."}@.
--
-- 'srId' is 'Maybe' because it is /optional/ on the PUT request body
-- (Elasticsearch assigns an identifier automatically when omitted) but
-- /always/ present on the GET response (the server fills in the
-- assigned id). Encoding omits @id@ when 'Nothing' so a caller can let
-- the server mint ids; decoding tolerates its absence.
data SynonymRule = SynonymRule
  { srId :: Maybe Text,
    srSynonyms :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON SynonymRule where
  toJSON SynonymRule {..} =
    omitNulls
      [ "id" .= srId,
        "synonyms" .= srSynonyms
      ]

instance FromJSON SynonymRule where
  parseJSON = withObject "SynonymRule" $ \o ->
    SynonymRule
      <$> o .:? "id"
      <*> o .: "synonyms"

synonymRuleIdLens :: Lens' SynonymRule (Maybe Text)
synonymRuleIdLens = lens srId (\x y -> x {srId = y})

synonymRuleSynonymsLens :: Lens' SynonymRule Text
synonymRuleSynonymsLens = lens srSynonyms (\x y -> x {srSynonyms = y})

-- | The top-level request body of
-- @PUT \/_synonyms\/<synonyms_set>@ (Elasticsearch 8.10+). The body
-- is a single object with a @synonyms_set@ key whose value is the
-- ordered list of 'SynonymRule's. (Note the wire key is the same
-- spelling as the path-identifier concept but is an /array/ here.)
--
-- For the exact shape see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/put-synonyms-set.html>.
newtype SynonymsSet = SynonymsSet
  { ssRules :: [SynonymRule]
  }
  deriving stock (Eq, Show)

instance ToJSON SynonymsSet where
  toJSON SynonymsSet {..} =
    object ["synonyms_set" .= ssRules]

instance FromJSON SynonymsSet where
  parseJSON = withObject "SynonymsSet" $ \o ->
    SynonymsSet <$> o .:? "synonyms_set" .!= []

synonymsSetRulesLens :: Lens' SynonymsSet [SynonymRule]
synonymsSetRulesLens = lens ssRules (\x y -> x {ssRules = y})

-- | Response body of @GET \/_synonyms\/<synonyms_set>@
-- (Elasticsearch 8.10+). The server returns the total @count@ of
-- synonym rules in the set plus the @synonyms_set@ array of
-- 'SynonymRule's, paginated by the GET 'SynonymsGetOptions'
-- (@from@ \/ @size@, which default to @0@ and @10@ server-side).
--
-- Both fields are parsed with a default (@0@ and @[]@ respectively) so
-- that a server response omitting either key does not fail the decode.
--
-- For the exact shape see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/get-synonyms-set.html>.
data SynonymsSetInfo = SynonymsSetInfo
  { ssiCount :: Word,
    ssiRules :: [SynonymRule]
  }
  deriving stock (Eq, Show)

instance ToJSON SynonymsSetInfo where
  toJSON SynonymsSetInfo {..} =
    object
      [ "count" .= ssiCount,
        "synonyms_set" .= ssiRules
      ]

instance FromJSON SynonymsSetInfo where
  parseJSON = withObject "SynonymsSetInfo" $ \o ->
    SynonymsSetInfo
      <$> o .:? "count" .!= 0
      <*> o .:? "synonyms_set" .!= []

synonymsSetInfoCountLens :: Lens' SynonymsSetInfo Word
synonymsSetInfoCountLens = lens ssiCount (\x y -> x {ssiCount = y})

synonymsSetInfoRulesLens :: Lens' SynonymsSetInfo [SynonymRule]
synonymsSetInfoRulesLens = lens ssiRules (\x y -> x {ssiRules = y})

-- | Response body of @PUT \/_synonyms\/<synonyms_set>@
-- (Elasticsearch 8.10+). Both fields are optional and modelled as
-- 'Maybe' because the server's response shape varies: a plain create
-- returns @{"acknowledged": true}@, while an update that triggers
-- analyzer reloading returns @{"result": "updated",
-- "reload_analyzers_details": {...}}@ (the reload details are not
-- modelled here). Treating both as 'Maybe' lets one type decode every
-- variant the server emits.
data SynonymsSetPutResponse = SynonymsSetPutResponse
  { ssprAcknowledged :: Maybe Bool,
    ssprResult :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON SynonymsSetPutResponse where
  toJSON SynonymsSetPutResponse {..} =
    omitNulls
      [ "acknowledged" .= ssprAcknowledged,
        "result" .= ssprResult
      ]

instance FromJSON SynonymsSetPutResponse where
  parseJSON = withObject "SynonymsSetPutResponse" $ \o ->
    SynonymsSetPutResponse
      <$> o .:? "acknowledged"
      <*> o .:? "result"

synonymsSetPutResponseAcknowledgedLens :: Lens' SynonymsSetPutResponse (Maybe Bool)
synonymsSetPutResponseAcknowledgedLens =
  lens ssprAcknowledged (\x y -> x {ssprAcknowledged = y})

synonymsSetPutResponseResultLens :: Lens' SynonymsSetPutResponse (Maybe Text)
synonymsSetPutResponseResultLens =
  lens ssprResult (\x y -> x {ssprResult = y})

-- | Optional URI query parameters for
-- @GET \/_synonyms\/<synonyms_set>@, matching the two parameters
-- documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/8.17/get-synonyms-set.html>:
--
-- [@sgoFrom@] @from@ — the starting offset of synonym rules to
--   retrieve (defaults to @0@ server-side).
-- [@sgoSize@] @size@ — the maximum number of synonym rules to
--   retrieve (defaults to @10@ server-side).
--
-- 'defaultSynonymsGetOptions' renders no query string, so a GET made
-- with it relies on the server-side defaults.
data SynonymsGetOptions = SynonymsGetOptions
  { sgoFrom :: Maybe Word,
    sgoSize :: Maybe Word
  }
  deriving stock (Eq, Show)

-- | 'SynonymsGetOptions' with both fields set to 'Nothing'. Renders no
-- query parameters.
defaultSynonymsGetOptions :: SynonymsGetOptions
defaultSynonymsGetOptions =
  SynonymsGetOptions
    { sgoFrom = Nothing,
      sgoSize = Nothing
    }

synonymsGetOptionsFromLens :: Lens' SynonymsGetOptions (Maybe Word)
synonymsGetOptionsFromLens =
  lens sgoFrom (\x y -> x {sgoFrom = y})

synonymsGetOptionsSizeLens :: Lens' SynonymsGetOptions (Maybe Word)
synonymsGetOptionsSizeLens =
  lens sgoSize (\x y -> x {sgoSize = y})

-- | Render 'SynonymsGetOptions' as a list of @(key, value)@ query
-- parameters suitable for 'withQueries'. 'Nothing' fields are omitted,
-- so 'defaultSynonymsGetOptions' produces @[]@. Numeric fields render
-- as their decimal representation (without a trailing @.0@, since they
-- are 'Word').
synonymsGetOptionsParams :: SynonymsGetOptions -> [(Text, Maybe Text)]
synonymsGetOptionsParams opts =
  catMaybes
    [ ("from",) . Just . showText <$> sgoFrom opts,
      ("size",) . Just . showText <$> sgoSize opts
    ]
