{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.ScriptLanguages
-- License : BSD-style (see the file LICENSE)
--
-- Types for the @GET /_script_language@ endpoint, which lists the
-- script languages the cluster supports and, per language, the
-- execution contexts in which each may run. The endpoint is shared by
-- Elasticsearch (7.x\/8.x\/9.x) and OpenSearch (2.x\/3.x); it takes no
-- path arguments and no query parameters, and carries no request body.
--
-- Note: on OpenSearch 1.3 this endpoint returns HTTP 500 (a server
-- bug); callers targeting a 1.3 cluster should be prepared for
-- failure. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/painless-api-reference.html ES Painless API reference>.
module Database.Bloodhound.Internal.Versions.Common.Types.ScriptLanguages
  ( -- * Response types
    ScriptLanguagesResponse (..),
    ScriptLanguageContext (..),

    -- * Optics
    slrTypesAllowedLens,
    slrLanguageContextsLens,
    slcLanguageLens,
    slcContextsLens,
  )
where

import Data.Aeson
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)
import Database.Bloodhound.Internal.Versions.Common.Types.Script
  ( ScriptLanguage,
  )

-- | Top-level response of @GET /_script_language@.
--
-- The @types_allowed@ array lists the script source forms the cluster
-- accepts (in practice always @["inline", "stored"]@); the
-- @language_contexts@ array has one entry per supported language, each
-- naming the execution contexts in which that language may run.
data ScriptLanguagesResponse = ScriptLanguagesResponse
  { -- | Script source forms accepted by the cluster, e.g.
    -- @["inline", "stored"]@.
    slrTypesAllowed :: [Text],
    -- | One entry per supported language (@expression@, @mustache@,
    -- @painless@) with its permitted execution contexts.
    slrLanguageContexts :: [ScriptLanguageContext]
  }
  deriving stock (Eq, Show)

instance FromJSON ScriptLanguagesResponse where
  parseJSON = withObject "ScriptLanguagesResponse" $ \o ->
    ScriptLanguagesResponse
      <$> o
        .:? "types_allowed"
        .!= []
      <*> o
        .:? "language_contexts"
        .!= []

instance ToJSON ScriptLanguagesResponse where
  toJSON ScriptLanguagesResponse {..} =
    object
      [ "types_allowed" .= slrTypesAllowed,
        "language_contexts" .= slrLanguageContexts
      ]

-- | One element of the @language_contexts@ array: a supported language
-- and the execution contexts in which it may run. The 'slcLanguage'
-- values (@expression@, @mustache@, @painless@) match the @lang@ field
-- of 'Database.Bloodhound.Internal.Versions.Common.Types.Script.Script',
-- so the existing 'ScriptLanguage' newtype is reused for coherence.
data ScriptLanguageContext = ScriptLanguageContext
  { -- | Language identifier, e.g. @painless@. Reuses the 'ScriptLanguage'
    -- newtype shared with the script APIs.
    slcLanguage :: ScriptLanguage,
    -- | Execution contexts in which the language may run, e.g.
    -- @["aggs", "field", "score", "update"]@ for @painless@.
    slcContexts :: [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON ScriptLanguageContext where
  parseJSON = withObject "ScriptLanguageContext" $ \o ->
    ScriptLanguageContext
      <$> o
        .: "language"
      <*> o
        .:? "contexts"
        .!= []

instance ToJSON ScriptLanguageContext where
  toJSON ScriptLanguageContext {..} =
    object ["language" .= slcLanguage, "contexts" .= slcContexts]

-- Lenses for ScriptLanguagesResponse

slrTypesAllowedLens :: Lens' ScriptLanguagesResponse [Text]
slrTypesAllowedLens =
  lens slrTypesAllowed (\x y -> x {slrTypesAllowed = y})

slrLanguageContextsLens :: Lens' ScriptLanguagesResponse [ScriptLanguageContext]
slrLanguageContextsLens =
  lens slrLanguageContexts (\x y -> x {slrLanguageContexts = y})

-- Lenses for ScriptLanguageContext

slcLanguageLens :: Lens' ScriptLanguageContext ScriptLanguage
slcLanguageLens =
  lens slcLanguage (\x y -> x {slcLanguage = y})

slcContextsLens :: Lens' ScriptLanguageContext [Text]
slcContextsLens =
  lens slcContexts (\x y -> x {slcContexts = y})
