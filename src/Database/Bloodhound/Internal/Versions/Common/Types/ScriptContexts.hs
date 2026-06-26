{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.ScriptContexts
-- License : BSD-style (see the file LICENSE)
--
-- Types for the @GET /_script_context@ endpoint, which lists the
-- Painless \/ expression execution contexts the cluster knows about
-- along with the methods (and their parameter signatures) each context
-- exposes. The endpoint is shared verbatim by Elasticsearch
-- (7.x\/8.x\/9.x) and OpenSearch (1.x\/2.x\/3.x); it takes no path
-- arguments and no query parameters, and carries no request body. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/painless-api-reference.html ES Painless API reference>
-- (the @/_script_context@ endpoint is undocumented on the 7.17 docs
-- site — @painless-contexts.html@ returns 404 — but is served by live
-- 7.17.25, 8.x and 9.x clusters).
module Database.Bloodhound.Internal.Versions.Common.Types.ScriptContexts
  ( -- * Response types
    ScriptContextsResponse (..),
    ScriptContextInfo (..),
    ScriptContextMethod (..),
    ScriptContextParam (..),

    -- * Optics
    scrContextsLens,
    sciNameLens,
    sciMethodsLens,
    scmNameLens,
    scmReturnTypeLens,
    scmParamsLens,
    scpNameLens,
    scpTypeLens,
  )
where

import Data.Aeson
import Data.Text (Text)
import Database.Bloodhound.Internal.Utils.Imports (Lens', lens)

-- | Top-level response of @GET /_script_context@. The @contexts@ array
-- has one entry per execution context the server's script engines
-- expose (e.g. @aggs@, @filter@, @score@, @update@, @painless_test@).
-- The list is server-defined and varies across versions and installed
-- plugins; treat it as a diagnostic catalogue rather than a stable
-- enumeration.
data ScriptContextsResponse = ScriptContextsResponse
  { -- | Every script execution context known to the cluster, with its
    -- method catalogue.
    scrContexts :: [ScriptContextInfo]
  }
  deriving stock (Eq, Show)

instance FromJSON ScriptContextsResponse where
  parseJSON = withObject "ScriptContextsResponse" $ \o ->
    ScriptContextsResponse
      <$> o
        .:? "contexts"
        .!= []

instance ToJSON ScriptContextsResponse where
  toJSON ScriptContextsResponse {..} =
    object ["contexts" .= scrContexts]

-- | One element of the @contexts@ array: a named execution context and
-- the methods available to scripts running in it.
data ScriptContextInfo = ScriptContextInfo
  { -- | Context name, e.g. @aggs@, @filter@, @score@, @update@.
    sciName :: Text,
    -- | Methods the context exposes to scripts. Every context lists at
    -- least @execute@; richer contexts (@aggs@, @field@) surface
    -- additional accessors such as @getDoc@, @getParams@, @get_score@.
    sciMethods :: [ScriptContextMethod]
  }
  deriving stock (Eq, Show)

instance FromJSON ScriptContextInfo where
  parseJSON = withObject "ScriptContextInfo" $ \o ->
    ScriptContextInfo
      <$> o
        .: "name"
      <*> o
        .:? "methods"
        .!= []

instance ToJSON ScriptContextInfo where
  toJSON ScriptContextInfo {..} =
    object ["name" .= sciName, "methods" .= sciMethods]

-- | One method exposed by a 'ScriptContextInfo'. The 'scmReturnType'
-- and 'scpType' values are fully-qualified JVM type names (e.g.
-- @java.util.Map@, @org.elasticsearch.analysis.common.AnalysisPredicateScript$Token@);
-- they are opaque transport strings intended for diagnostic display,
-- not stable across versions.
data ScriptContextMethod = ScriptContextMethod
  { -- | Method name, e.g. @execute@, @getDoc@, @getParams@, @get_score@.
    scmName :: Text,
    -- | Fully-qualified JVM return type of the method.
    scmReturnType :: Text,
    -- | Formal parameters of the method. Most contexts surface
    -- zero-argument methods; a handful (e.g. the @analysis@ context's
    -- @execute@) take parameters.
    scmParams :: [ScriptContextParam]
  }
  deriving stock (Eq, Show)

instance FromJSON ScriptContextMethod where
  parseJSON = withObject "ScriptContextMethod" $ \o ->
    ScriptContextMethod
      <$> o
        .: "name"
      <*> o
        .: "return_type"
      <*> o
        .:? "params"
        .!= []

instance ToJSON ScriptContextMethod where
  toJSON ScriptContextMethod {..} =
    object
      [ "name" .= scmName,
        "return_type" .= scmReturnType,
        "params" .= scmParams
      ]

-- | One formal parameter of a 'ScriptContextMethod'. Both fields are
-- present whenever the parameter exists.
data ScriptContextParam = ScriptContextParam
  { -- | Parameter name, e.g. @token@.
    scpName :: Text,
    -- | Fully-qualified JVM type of the parameter. The JSON key is
    -- @type@; the field is named 'scpType' because @type@ is a Haskell
    -- keyword and cannot be used as a record selector.
    scpType :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON ScriptContextParam where
  parseJSON = withObject "ScriptContextParam" $ \o ->
    ScriptContextParam
      <$> o
        .: "name"
      <*> o
        .: "type"

instance ToJSON ScriptContextParam where
  toJSON ScriptContextParam {..} =
    object ["name" .= scpName, "type" .= scpType]

-- Lenses for ScriptContextsResponse

scrContextsLens :: Lens' ScriptContextsResponse [ScriptContextInfo]
scrContextsLens =
  lens scrContexts (\x y -> x {scrContexts = y})

-- Lenses for ScriptContextInfo

sciNameLens :: Lens' ScriptContextInfo Text
sciNameLens = lens sciName (\x y -> x {sciName = y})

sciMethodsLens :: Lens' ScriptContextInfo [ScriptContextMethod]
sciMethodsLens =
  lens sciMethods (\x y -> x {sciMethods = y})

-- Lenses for ScriptContextMethod

scmNameLens :: Lens' ScriptContextMethod Text
scmNameLens = lens scmName (\x y -> x {scmName = y})

scmReturnTypeLens :: Lens' ScriptContextMethod Text
scmReturnTypeLens =
  lens scmReturnType (\x y -> x {scmReturnType = y})

scmParamsLens :: Lens' ScriptContextMethod [ScriptContextParam]
scmParamsLens =
  lens scmParams (\x y -> x {scmParams = y})

-- Lenses for ScriptContextParam

scpNameLens :: Lens' ScriptContextParam Text
scpNameLens = lens scpName (\x y -> x {scpName = y})

scpTypeLens :: Lens' ScriptContextParam Text
scpTypeLens = lens scpType (\x y -> x {scpType = y})
