{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.SearchApplications
  ( -- * Identity
    SearchApplicationName (..),
    unSearchApplicationName,

    -- * Template script
    SearchApplicationScriptBody (..),
    SearchApplicationTemplateScript (..),

    -- * Template
    SearchApplicationTemplate (..),

    -- * Request body
    SearchApplication (..),

    -- * GET response
    SearchApplicationInfo (..),

    -- * PUT response
    SearchApplicationPutResponse (..),
    searchApplicationPutResponseResultLens,

    -- * PUT query parameters
    SearchApplicationPutOptions (..),
    defaultSearchApplicationPutOptions,
    searchApplicationPutOptionsCreateLens,

    -- * POST /_search query parameters
    SearchApplicationOptions (..),
    defaultSearchApplicationOptions,
    searchApplicationOptionsParams,
    searchApplicationOptionsTypedKeysLens,

    -- * POST /_search request body
    SearchApplicationSearchParams (..),

    -- * GET (list) query parameters
    SearchApplicationListOptions (..),
    defaultSearchApplicationListOptions,
    searchApplicationListOptionsParams,
    searchApplicationListOptionsQLens,
    searchApplicationListOptionsFromLens,
    searchApplicationListOptionsSizeLens,

    -- * GET (list) response
    SearchApplicationListResponse (..),
    searchApplicationListResponseCountLens,
    searchApplicationListResponseResultsLens,

    -- * Lenses
    searchApplicationNameLens,
    searchApplicationTemplateScriptBodyLens,
    searchApplicationTemplateScriptParamsLens,
    searchApplicationTemplateScriptLangLens,
    searchApplicationTemplateScriptOptionsLens,
    searchApplicationTemplateScriptLens,
    searchApplicationIndicesLens,
    searchApplicationAnalyticsCollectionNameLens,
    searchApplicationTemplateLens,
    searchApplicationInfoNameLens,
    searchApplicationInfoIndicesLens,
    searchApplicationInfoAnalyticsCollectionNameLens,
    searchApplicationInfoTemplateLens,
    searchApplicationInfoUpdatedAtMillisLens,
    searchApplicationSearchParamsParamsLens,
  )
where

import Data.Aeson
import Data.String (IsString)
import Data.Word (Word, Word64)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes (IndexName)
import Database.Bloodhound.Internal.Versions.Common.Types.Script (ScriptLanguage)

-- | The @{name}@ path segment of @\/_application\/search_application\/{name}@. Plain opaque
-- identifier with no validation rules.
newtype SearchApplicationName = SearchApplicationName Text
  deriving stock (Eq, Show, Ord)
  deriving newtype (Hashable, IsString, ToJSON, FromJSON)

unSearchApplicationName :: SearchApplicationName -> Text
unSearchApplicationName (SearchApplicationName x) = x

searchApplicationNameLens :: Lens' SearchApplicationName Text
searchApplicationNameLens =
  lens unSearchApplicationName (\_ y -> SearchApplicationName y)

-- | The polymorphic @source@ \/ @id@ field of a
-- 'SearchApplicationTemplateScript'. Elasticsearch accepts one of three
-- shapes for the body of a search-application template script:
--
-- [@InlineStringSource@] @\{"source": "<mustache string>"\}@ — a
--   mustache template rendered with the per-request params.
-- [@InlineObjectSource@] @\{"source": \{...\}\}@ — an inline
--   'SearchRequestBody' object. Kept as raw 'Value' so this binding
--   does not have to model every field the search body accepts.
-- [@StoredScriptId@] @\{"id": "<stored script id>"\}@ — a reference to
--   a stored script (created via @POST \/_scripts\/{id}@).
--
-- The three arms are mutually exclusive on the wire.
data SearchApplicationScriptBody
  = InlineStringSource Text
  | InlineObjectSource Value
  | StoredScriptId Text
  deriving stock (Eq, Show)

instance ToJSON SearchApplicationScriptBody where
  toJSON = \case
    InlineStringSource src -> object ["source" .= src]
    InlineObjectSource src -> object ["source" .= src]
    StoredScriptId sid -> object ["id" .= sid]

instance FromJSON SearchApplicationScriptBody where
  parseJSON = withObject "SearchApplicationScriptBody" $ \o -> do
    mSource <- o .:? "source"
    mId <- o .:? "id"
    case (mSource, mId) of
      (Just (String s), Nothing) -> pure (InlineStringSource s)
      (Just v@(Object _), Nothing) -> pure (InlineObjectSource v)
      (Just other, Nothing) ->
        fail $
          "SearchApplicationScriptBody: \"source\" must be a String or Object, got: "
            <> show other
      (Nothing, Just sid) -> pure (StoredScriptId sid)
      (Just _, Just _) ->
        fail "SearchApplicationScriptBody: both \"source\" and \"id\" present"
      (Nothing, Nothing) ->
        fail "SearchApplicationScriptBody: missing both \"source\" and \"id\""

-- | The @script@ object of a 'SearchApplicationTemplate'. The body of a
-- search application template is an Elasticsearch "script" in the sense
-- of the stored / inline script APIs: it carries a 'SearchApplicationScriptBody'
-- (inline source, inline object, or stored id) alongside optional
-- default @params@, @lang@ and @options@.
--
-- 'ScriptLanguage' is reused from
-- "Database.Bloodhound.Internal.Versions.Common.Types.Script" to keep
-- the script-language type unified across the binding.
data SearchApplicationTemplateScript = SearchApplicationTemplateScript
  { satsScriptBody :: SearchApplicationScriptBody,
    satsParams :: Maybe Object,
    satsLang :: Maybe ScriptLanguage,
    satsOptions :: Maybe Object
  }
  deriving stock (Eq, Show)

instance ToJSON SearchApplicationTemplateScript where
  toJSON SearchApplicationTemplateScript {..} =
    case satsScriptBody of
      InlineStringSource src ->
        omitNulls
          [ "source" .= src,
            "params" .= satsParams,
            "lang" .= satsLang,
            "options" .= satsOptions
          ]
      InlineObjectSource src ->
        omitNulls
          [ "source" .= src,
            "params" .= satsParams,
            "lang" .= satsLang,
            "options" .= satsOptions
          ]
      StoredScriptId sid ->
        omitNulls
          [ "id" .= sid,
            "params" .= satsParams,
            "lang" .= satsLang,
            "options" .= satsOptions
          ]

instance FromJSON SearchApplicationTemplateScript where
  parseJSON = withObject "SearchApplicationTemplateScript" $ \o -> do
    body <- parseJSON (Object o)
    SearchApplicationTemplateScript body
      <$> o .:? "params"
      <*> o .:? "lang"
      <*> o .:? "options"

searchApplicationTemplateScriptBodyLens :: Lens' SearchApplicationTemplateScript SearchApplicationScriptBody
searchApplicationTemplateScriptBodyLens =
  lens satsScriptBody (\x y -> x {satsScriptBody = y})

searchApplicationTemplateScriptParamsLens :: Lens' SearchApplicationTemplateScript (Maybe Object)
searchApplicationTemplateScriptParamsLens =
  lens satsParams (\x y -> x {satsParams = y})

searchApplicationTemplateScriptLangLens :: Lens' SearchApplicationTemplateScript (Maybe ScriptLanguage)
searchApplicationTemplateScriptLangLens =
  lens satsLang (\x y -> x {satsLang = y})

searchApplicationTemplateScriptOptionsLens :: Lens' SearchApplicationTemplateScript (Maybe Object)
searchApplicationTemplateScriptOptionsLens =
  lens satsOptions (\x y -> x {satsOptions = y})

-- | The @template@ object of a 'SearchApplication'. Wraps the required
-- 'SearchApplicationTemplateScript'. The Elasticsearch
-- @search_application._types.SearchApplicationTemplate@ spec carries
-- only the @script@ key on the wire; the phantom @dictionary@ field the
-- binding previously modelled is gone — the server rejects any
-- non-empty value there.
newtype SearchApplicationTemplate = SearchApplicationTemplate
  { satScript :: SearchApplicationTemplateScript
  }
  deriving newtype (Eq, Show)

instance ToJSON SearchApplicationTemplate where
  toJSON (SearchApplicationTemplate script) =
    object ["script" .= script]

instance FromJSON SearchApplicationTemplate where
  parseJSON = withObject "SearchApplicationTemplate" $ \o ->
    SearchApplicationTemplate <$> o .: "script"

searchApplicationTemplateScriptLens :: Lens' SearchApplicationTemplate SearchApplicationTemplateScript
searchApplicationTemplateScriptLens =
  lens satScript (\_ y -> SearchApplicationTemplate y)

-- | The request body of @PUT \/_application\/search_application\/{name}@. @indices@ is
-- required by Elasticsearch (the search application targets one or more
-- indices); the analytics collection name and template are optional.
data SearchApplication = SearchApplication
  { saIndices :: NonEmpty IndexName,
    saAnalyticsCollectionName :: Maybe Text,
    saTemplate :: Maybe SearchApplicationTemplate
  }
  deriving stock (Eq, Show)

instance ToJSON SearchApplication where
  toJSON SearchApplication {..} =
    omitNulls
      [ "indices" .= toList saIndices,
        "analytics_collection_name" .= saAnalyticsCollectionName,
        "template" .= saTemplate
      ]

instance FromJSON SearchApplication where
  parseJSON = withObject "SearchApplication" $ \o -> do
    indices <- o .: "indices"
    case indices of
      [] -> fail "SearchApplication: \"indices\" array is empty"
      (x : xs) ->
        SearchApplication (x :| xs)
          <$> o .:? "analytics_collection_name"
          <*> o .:? "template"

searchApplicationIndicesLens :: Lens' SearchApplication (NonEmpty IndexName)
searchApplicationIndicesLens =
  lens saIndices (\x y -> x {saIndices = y})

searchApplicationAnalyticsCollectionNameLens :: Lens' SearchApplication (Maybe Text)
searchApplicationAnalyticsCollectionNameLens =
  lens saAnalyticsCollectionName (\x y -> x {saAnalyticsCollectionName = y})

searchApplicationTemplateLens :: Lens' SearchApplication (Maybe SearchApplicationTemplate)
searchApplicationTemplateLens =
  lens saTemplate (\x y -> x {saTemplate = y})

-- | Wrapper returned by @GET \/_application\/search_application\/{name}@. The shape mirrors
-- 'SearchApplication' plus the path-echoed @name@ and an optional
-- @updated_at_millis@ timestamp.
data SearchApplicationInfo = SearchApplicationInfo
  { saiName :: SearchApplicationName,
    saiIndices :: [IndexName],
    saiAnalyticsCollectionName :: Maybe Text,
    saiTemplate :: Maybe SearchApplicationTemplate,
    saiUpdatedAtMillis :: Maybe Word64
  }
  deriving stock (Eq, Show)

instance ToJSON SearchApplicationInfo where
  toJSON SearchApplicationInfo {..} =
    omitNulls
      [ "name" .= saiName,
        "indices" .= saiIndices,
        "analytics_collection_name" .= saiAnalyticsCollectionName,
        "template" .= saiTemplate,
        "updated_at_millis" .= saiUpdatedAtMillis
      ]

instance FromJSON SearchApplicationInfo where
  parseJSON = withObject "SearchApplicationInfo" $ \o ->
    SearchApplicationInfo
      <$> o .: "name"
      <*> o .:? "indices" .!= []
      <*> o .:? "analytics_collection_name"
      <*> o .:? "template"
      <*> o .:? "updated_at_millis"

searchApplicationInfoNameLens :: Lens' SearchApplicationInfo SearchApplicationName
searchApplicationInfoNameLens =
  lens saiName (\x y -> x {saiName = y})

searchApplicationInfoIndicesLens :: Lens' SearchApplicationInfo [IndexName]
searchApplicationInfoIndicesLens =
  lens saiIndices (\x y -> x {saiIndices = y})

searchApplicationInfoAnalyticsCollectionNameLens :: Lens' SearchApplicationInfo (Maybe Text)
searchApplicationInfoAnalyticsCollectionNameLens =
  lens saiAnalyticsCollectionName (\x y -> x {saiAnalyticsCollectionName = y})

searchApplicationInfoTemplateLens :: Lens' SearchApplicationInfo (Maybe SearchApplicationTemplate)
searchApplicationInfoTemplateLens =
  lens saiTemplate (\x y -> x {saiTemplate = y})

searchApplicationInfoUpdatedAtMillisLens :: Lens' SearchApplicationInfo (Maybe Word64)
searchApplicationInfoUpdatedAtMillisLens =
  lens saiUpdatedAtMillis (\x y -> x {saiUpdatedAtMillis = y})

-- | Response body of @PUT \/_application\/search_application\/{name}@. Mirrors the
-- 'Database.Bloodhound.Internal.Versions.ElasticSearch8.Types.QueryRules.QueryRulesetPutResponse'
-- shape: the server echoes @{\"result\": \"created\"}@ or
-- @{\"result\": \"updated\"}@ depending on whether the search
-- application was newly created or overwrote an existing one. The
-- Elasticsearch enum also lists @deleted@, @not_found@ and @noop@ for
-- other endpoints in the family, so we keep the field as an opaque
-- 'Text'.
newtype SearchApplicationPutResponse = SearchApplicationPutResponse
  { saprResult :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON SearchApplicationPutResponse where
  toJSON SearchApplicationPutResponse {..} =
    object ["result" .= saprResult]

instance FromJSON SearchApplicationPutResponse where
  parseJSON = withObject "SearchApplicationPutResponse" $ \o ->
    SearchApplicationPutResponse <$> o .: "result"

searchApplicationPutResponseResultLens :: Lens' SearchApplicationPutResponse Text
searchApplicationPutResponseResultLens =
  lens saprResult (\x y -> x {saprResult = y})

-- | Optional URI query parameters for
-- @PUT \/_application\/search_application\/{name}@.
-- Currently carries only the @create@ flag documented at
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v8/operation/operation-search-application-put>:
-- when @'Just' 'True'@ the request is rejected if the search application
-- already exists (i.e. it can only create, not replace or update).
-- 'defaultSearchApplicationPutOptions' renders no query string, so
-- 'putSearchApplicationWith' with it is byte-for-byte identical to
-- 'putSearchApplication'.
data SearchApplicationPutOptions = SearchApplicationPutOptions
  { sapoCreate :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'SearchApplicationPutOptions' with every field set to 'Nothing'.
-- Renders no query parameters.
defaultSearchApplicationPutOptions :: SearchApplicationPutOptions
defaultSearchApplicationPutOptions =
  SearchApplicationPutOptions {sapoCreate = Nothing}

searchApplicationPutOptionsCreateLens :: Lens' SearchApplicationPutOptions (Maybe Bool)
searchApplicationPutOptionsCreateLens =
  lens sapoCreate (\x y -> x {sapoCreate = y})

-- | Optional URI query parameters for
-- @POST \/_application\/search_application\/{name}\/_search@.
-- Currently carries only the @typed_keys@ parameter documented at
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v8/operation/operation-search-application-search>:
-- when @'Just' 'True'@ the response returns aggregation names prefixed with
-- their type (e.g. @aggregations#terms@). 'defaultSearchApplicationOptions'
-- renders no query string, so 'searchApplicationWith' with it is byte-for-byte
-- identical to 'searchApplication'.
data SearchApplicationOptions = SearchApplicationOptions
  { saoTypedKeys :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'SearchApplicationOptions' with every field set to 'Nothing'.
-- Renders no query parameters.
defaultSearchApplicationOptions :: SearchApplicationOptions
defaultSearchApplicationOptions =
  SearchApplicationOptions {saoTypedKeys = Nothing}

searchApplicationOptionsTypedKeysLens :: Lens' SearchApplicationOptions (Maybe Bool)
searchApplicationOptionsTypedKeysLens =
  lens saoTypedKeys (\x y -> x {saoTypedKeys = y})

-- | Render 'SearchApplicationOptions' as a list of @(key, value)@ query
-- parameters suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultSearchApplicationOptions' produces @[]@. Booleans render as the
-- strings @"true"@\/@"false"@.
searchApplicationOptionsParams :: SearchApplicationOptions -> [(Text, Maybe Text)]
searchApplicationOptionsParams opts =
  catMaybes
    [ ("typed_keys",) . Just . boolQP <$> saoTypedKeys opts
    ]
  where
    boolQP True = "true"
    boolQP False = "false"

-- | Request body of @POST \/_application\/search_application\/{name}\/_search@. The body is
-- optional (an empty POST runs the search application's template with
-- its default params); when present, it carries a single @params@
-- object whose keys override the template's defaults for this request.
newtype SearchApplicationSearchParams = SearchApplicationSearchParams
  { saspParams :: Maybe Object
  }
  deriving stock (Eq, Show)

instance ToJSON SearchApplicationSearchParams where
  toJSON SearchApplicationSearchParams {..} =
    omitNulls ["params" .= saspParams]

instance FromJSON SearchApplicationSearchParams where
  parseJSON = withObject "SearchApplicationSearchParams" $ \o ->
    SearchApplicationSearchParams <$> o .:? "params"

searchApplicationSearchParamsParamsLens :: Lens' SearchApplicationSearchParams (Maybe Object)
searchApplicationSearchParamsParamsLens =
  lens saspParams (\x y -> x {saspParams = y})

-- | Optional URI query parameters for
-- @GET \/_application\/search_application@ (the list endpoint).
-- Carries the three parameters documented at
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v8/operation/operation-search-application-list>:
--
-- [@saloQ@] @q@ — a Lucene query-string filter on the search-application
--   names (e.g. @"app*"@).
-- [@saloFrom@] @from@ — the starting offset of the first result.
-- [@saloSize@] @size@ — the maximum number of results to return.
--
-- 'defaultSearchApplicationListOptions' renders no query string, so
-- 'listSearchApplicationsWith' with it is byte-for-byte identical to
-- 'listSearchApplications'.
data SearchApplicationListOptions = SearchApplicationListOptions
  { saloQ :: Maybe Text,
    saloFrom :: Maybe Word,
    saloSize :: Maybe Word
  }
  deriving stock (Eq, Show)

-- | 'SearchApplicationListOptions' with every field set to 'Nothing'.
-- Renders no query parameters.
defaultSearchApplicationListOptions :: SearchApplicationListOptions
defaultSearchApplicationListOptions =
  SearchApplicationListOptions
    { saloQ = Nothing,
      saloFrom = Nothing,
      saloSize = Nothing
    }

searchApplicationListOptionsQLens :: Lens' SearchApplicationListOptions (Maybe Text)
searchApplicationListOptionsQLens =
  lens saloQ (\x y -> x {saloQ = y})

searchApplicationListOptionsFromLens :: Lens' SearchApplicationListOptions (Maybe Word)
searchApplicationListOptionsFromLens =
  lens saloFrom (\x y -> x {saloFrom = y})

searchApplicationListOptionsSizeLens :: Lens' SearchApplicationListOptions (Maybe Word)
searchApplicationListOptionsSizeLens =
  lens saloSize (\x y -> x {saloSize = y})

-- | Render 'SearchApplicationListOptions' as a list of @(key, value)@
-- query parameters suitable for 'withQueries'. 'Nothing' fields are
-- omitted, so 'defaultSearchApplicationListOptions' produces @[]@.
-- Numeric fields render as their decimal representation (without a
-- trailing @.0@, since they are 'Word').
searchApplicationListOptionsParams :: SearchApplicationListOptions -> [(Text, Maybe Text)]
searchApplicationListOptionsParams opts =
  catMaybes
    [ ("q",) . Just <$> saloQ opts,
      ("from",) . Just . showText <$> saloFrom opts,
      ("size",) . Just . showText <$> saloSize opts
    ]

-- | Response body of @GET \/_application\/search_application@ (the list
-- endpoint). The server returns a @count@ of matching search
-- applications plus a @results@ array. Each 'SearchApplicationInfo'
-- element reuses the 'getSearchApplication' single-get shape: the list
-- endpoint typically emits only @name@ and @updated_at_millis@ per item,
-- but the OpenAPI schema permits the full 'SearchApplicationInfo' field
-- set, and 'SearchApplicationInfo''s 'FromJSON' defaults the absent
-- optional fields — so a single type covers both the per-item and
-- single-get responses.
data SearchApplicationListResponse = SearchApplicationListResponse
  { salrCount :: Word,
    salrResults :: [SearchApplicationInfo]
  }
  deriving stock (Eq, Show)

instance ToJSON SearchApplicationListResponse where
  toJSON SearchApplicationListResponse {..} =
    object
      [ "count" .= salrCount,
        "results" .= salrResults
      ]

instance FromJSON SearchApplicationListResponse where
  parseJSON = withObject "SearchApplicationListResponse" $ \o ->
    SearchApplicationListResponse
      <$> o .:? "count" .!= 0
      <*> o .:? "results" .!= []

searchApplicationListResponseCountLens :: Lens' SearchApplicationListResponse Word
searchApplicationListResponseCountLens =
  lens salrCount (\x y -> x {salrCount = y})

searchApplicationListResponseResultsLens :: Lens' SearchApplicationListResponse [SearchApplicationInfo]
searchApplicationListResponseResultsLens =
  lens salrResults (\x y -> x {salrResults = y})
