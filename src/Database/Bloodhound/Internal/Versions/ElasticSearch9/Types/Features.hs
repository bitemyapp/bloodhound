{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.Features
-- Description : Types for the ES9 @/_features@ endpoints
--
-- Request option and response shapes for the Elasticsearch
-- @/_features@ endpoints:
--
-- * @GET /_features@ (features-get-features) — 'FeaturesResponse' with a
--   list of installed features (@name@ + @description@).
-- * @POST /_features/_reset@ (features-reset-features) —
--   'ResetFeaturesResponse' with the per-feature reset outcome.
--
-- The @GET@ response is unambiguously an array of
-- @{"name", "description"}@ objects. The @POST@ response is shape-ambiguous:
-- the OpenAPI schema reuses the same @{"name", "description"}@ item, but the
-- documented response example returns @{"feature_name", "status"}@ objects.
-- 'ResetFeaturesItem' therefore decodes /both/ shapes, populating whichever
-- fields the server sends.
--
-- Both endpoints are documented as experimental and intended for
-- development\/testing rather than production clusters.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-features-get-features>
-- and
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-features-reset-features>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.Features
  ( -- * GET /_features
    Feature (..),
    FeaturesResponse (..),

    -- * POST /_features/_reset
    ResetFeaturesItem (..),
    ResetFeaturesResponse (..),

    -- * Options
    FeaturesOptions (..),
    defaultFeaturesOptions,
    featuresOptionsParams,

    -- * Optics
    featureNameLens,
    featureDescriptionLens,
    featuresResponseFeaturesLens,
    rfiFeatureNameLens,
    rfiStatusLens,
    rfiNameLens,
    rfiDescriptionLens,
    resetFeaturesResponseFeaturesLens,
    foMasterTimeoutLens,
  )
where

import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Units

-- | A single feature as returned by @GET /_features@. Both fields are
-- required by the schema.
data Feature = Feature
  { featureName :: Text,
    featureDescription :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON Feature where
  toJSON Feature {..} =
    object
      [ "name" .= featureName,
        "description" .= featureDescription
      ]

instance FromJSON Feature where
  parseJSON (Object o) =
    Feature
      <$> o .: "name"
      <*> o .: "description"
  parseJSON x = typeMismatch "Feature" x

featureNameLens :: Lens' Feature Text
featureNameLens = lens featureName (\x y -> x {featureName = y})

featureDescriptionLens :: Lens' Feature Text
featureDescriptionLens = lens featureDescription (\x y -> x {featureDescription = y})

-- | Top-level response of @GET /_features@.
newtype FeaturesResponse = FeaturesResponse
  { featuresResponseFeatures :: [Feature]
  }
  deriving stock (Eq, Show)

instance ToJSON FeaturesResponse where
  toJSON FeaturesResponse {..} =
    object ["features" .= featuresResponseFeatures]

instance FromJSON FeaturesResponse where
  parseJSON (Object o) =
    FeaturesResponse <$> o .: "features"
  parseJSON x = typeMismatch "FeaturesResponse" x

featuresResponseFeaturesLens :: Lens' FeaturesResponse [Feature]
featuresResponseFeaturesLens =
  lens featuresResponseFeatures (\x y -> x {featuresResponseFeatures = y})

-- | A single item in the @POST /_features/_reset@ response. The schema
-- declares @name@\/@description@ (shared with 'Feature'), but the
-- documented example returns @feature_name@\/@status@; every field is
-- optional so either shape decodes.
data ResetFeaturesItem = ResetFeaturesItem
  { rfiFeatureName :: Maybe Text,
    rfiStatus :: Maybe Text,
    rfiName :: Maybe Text,
    rfiDescription :: Maybe Text
  }
  deriving stock (Eq, Show)

instance ToJSON ResetFeaturesItem where
  toJSON ResetFeaturesItem {..} =
    omitNulls
      [ "feature_name" .= rfiFeatureName,
        "status" .= rfiStatus,
        "name" .= rfiName,
        "description" .= rfiDescription
      ]

instance FromJSON ResetFeaturesItem where
  parseJSON (Object o) =
    ResetFeaturesItem
      <$> o .:? "feature_name"
      <*> o .:? "status"
      <*> o .:? "name"
      <*> o .:? "description"
  parseJSON x = typeMismatch "ResetFeaturesItem" x

rfiFeatureNameLens :: Lens' ResetFeaturesItem (Maybe Text)
rfiFeatureNameLens = lens rfiFeatureName (\x y -> x {rfiFeatureName = y})

rfiStatusLens :: Lens' ResetFeaturesItem (Maybe Text)
rfiStatusLens = lens rfiStatus (\x y -> x {rfiStatus = y})

rfiNameLens :: Lens' ResetFeaturesItem (Maybe Text)
rfiNameLens = lens rfiName (\x y -> x {rfiName = y})

rfiDescriptionLens :: Lens' ResetFeaturesItem (Maybe Text)
rfiDescriptionLens = lens rfiDescription (\x y -> x {rfiDescription = y})

-- | Top-level response of @POST /_features/_reset@.
newtype ResetFeaturesResponse = ResetFeaturesResponse
  { resetFeaturesResponseFeatures :: [ResetFeaturesItem]
  }
  deriving stock (Eq, Show)

instance ToJSON ResetFeaturesResponse where
  toJSON ResetFeaturesResponse {..} =
    object ["features" .= resetFeaturesResponseFeatures]

instance FromJSON ResetFeaturesResponse where
  parseJSON (Object o) =
    ResetFeaturesResponse <$> o .: "features"
  parseJSON x = typeMismatch "ResetFeaturesResponse" x

resetFeaturesResponseFeaturesLens :: Lens' ResetFeaturesResponse [ResetFeaturesItem]
resetFeaturesResponseFeaturesLens =
  lens resetFeaturesResponseFeatures (\x y -> x {resetFeaturesResponseFeatures = y})

-- | URI parameters accepted by both @/_features@ endpoints: only
-- @master_timeout@ (the period to wait for a connection to the master
-- node). Optional, so 'defaultFeaturesOptions' renders to no query string.
--
-- The @POST /_features/_reset@ operation additionally documents a
-- @timeout@ query parameter (operation timeout, default @30s@). It is
-- intentionally /not/ modelled here, because 'FeaturesOptions' is shared
-- with @GET /_features@ — which does not accept @timeout@ — and emitting
-- it on a GET would be invalid. This mirrors the selective-param
-- modelling precedent elsewhere in the codebase.
newtype FeaturesOptions = FeaturesOptions
  { foMasterTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'FeaturesOptions' with @master_timeout@ set to 'Nothing'. Produces no
-- query string.
defaultFeaturesOptions :: FeaturesOptions
defaultFeaturesOptions =
  FeaturesOptions {foMasterTimeout = Nothing}

-- | Render 'FeaturesOptions' as a list of @(key, value)@ pairs suitable for
-- 'withQueries'. 'Nothing' is omitted.
featuresOptionsParams :: FeaturesOptions -> [(Text, Maybe Text)]
featuresOptionsParams opts =
  catMaybes
    [ ("master_timeout",) . Just . renderDuration <$> foMasterTimeout opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u

foMasterTimeoutLens :: Lens' FeaturesOptions (Maybe (TimeUnits, Word32))
foMasterTimeoutLens = lens foMasterTimeout (\x y -> x {foMasterTimeout = y})
