{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.XpackUsage
--
-- Response type for @GET /_xpack/usage@, which reports per-feature
-- availability and adoption statistics for the cluster's X-Pack
-- surface (security, ml, sql, watcher, data_tiers, ...).
--
-- The endpoint is part of the @_xpack@ management API and works under
-- the free basic license: paid features simply report
-- @available: false@. The response is /large/ (tens of KB) and
-- /heterogeneous/ — each of the ~22 top-level feature keys carries a
-- different per-feature payload (e.g. @data_tiers@ has per-tier shard
-- counts, @ml@ has job/datafeed counts, @security@ has
-- roles/users/realms). Rather than commit to one record shape per
-- feature, this module exposes a typed envelope
-- @{available, enabled}@ plus the raw feature-specific payload as
-- 'Value'; callers narrow the 'Value' for the feature they care about.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/info-api.html>
-- (Get X-Pack usage stats).
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.XpackUsage
  ( -- * Response
    XpackUsageResponse (..),
    XpackFeatureUsage (..),

    -- * URI parameters
    XpackUsageOptions (..),
    defaultXpackUsageOptions,
    xpackUsageOptionsParams,

    -- * Optics
    xurFeaturesLens,
    xfuAvailableLens,
    xfuEnabledLens,
    xfuRawLens,
    xuoMasterTimeoutLens,
  )
where

import Data.Aeson
import Data.Aeson.KeyMap (KeyMap)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Optics.Lens

-- | Top-level response body of @GET /_xpack/usage@. The server returns
-- one top-level object whose keys are feature names (@graph@, @ml@,
-- @security@, ...) and whose values are per-feature objects. The
-- per-feature shape is heterogeneous; this module captures the
-- common @{available, enabled, ...}@ envelope and exposes the rest
-- as 'XpackFeatureUsage'\'s 'xfuRaw' field.
newtype XpackUsageResponse = XpackUsageResponse
  { xurFeatures :: KeyMap XpackFeatureUsage
  }
  deriving stock (Eq, Show)

instance FromJSON XpackUsageResponse where
  parseJSON (Object o) =
    pure . XpackUsageResponse =<< traverse parseJSON o
  parseJSON _ = fail "XpackUsageResponse: expected an object"

instance ToJSON XpackUsageResponse where
  toJSON (XpackUsageResponse features) =
    Object (toJSON <$> features)

-- | Per-feature entry inside 'XpackUsageResponse'. Every feature
-- object on the wire starts with @available@ and @enabled@ booleans;
-- the remainder of the object is feature-specific (and frequently
-- large), captured verbatim under 'xfuRaw' so callers can decode
-- only the feature they care about.
data XpackFeatureUsage = XpackFeatureUsage
  { -- | @available@ — whether the feature's license preconditions are
    -- met on this cluster (@True@ for free features, @False@ for
    -- paid-only features on a basic license).
    xfuAvailable :: Bool,
    -- | @enabled@ — whether the feature is turned on in the cluster
    -- configuration (an @available: false@ feature may still report
    -- @enabled: true@ if the operator has set the relevant
    -- @xpack.<feature>.enabled@ setting).
    xfuEnabled :: Bool,
    -- | The full original feature object (including @available@ and
    -- @enabled@). Use this to recover fields this module does not
    -- model, e.g. the @data_tiers.data_warm.shard_count@ nested path.
    xfuRaw :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON XpackFeatureUsage where
  parseJSON = withObject "XpackFeatureUsage" $ \o ->
    XpackFeatureUsage
      <$> o .:? "available" .!= False
      <*> o .:? "enabled" .!= False
      <*> pure (Object o)

instance ToJSON XpackFeatureUsage where
  toJSON XpackFeatureUsage {..} = xfuRaw

-- Lenses for XpackUsageResponse

xurFeaturesLens :: Lens' XpackUsageResponse (KeyMap XpackFeatureUsage)
xurFeaturesLens = lens xurFeatures (\x y -> x {xurFeatures = y})

-- Lenses for XpackFeatureUsage

xfuAvailableLens :: Lens' XpackFeatureUsage Bool
xfuAvailableLens = lens xfuAvailable (\x y -> x {xfuAvailable = y})

xfuEnabledLens :: Lens' XpackFeatureUsage Bool
xfuEnabledLens = lens xfuEnabled (\x y -> x {xfuEnabled = y})

xfuRawLens :: Lens' XpackFeatureUsage Value
xfuRawLens = lens xfuRaw (\x y -> x {xfuRaw = y})

-- | URI parameters accepted by @GET /_xpack/usage@.
newtype XpackUsageOptions = XpackUsageOptions
  { -- | @master_timeout@ — how long to wait for the master node. The
    -- 7.17 docs list this parameter; the server accepts it on
    -- basic-license 7.17.25.
    xuoMasterTimeout :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'XpackUsageOptions' with @master_timeout@ set to 'Nothing', which
-- delegates to the server default.
defaultXpackUsageOptions :: XpackUsageOptions
defaultXpackUsageOptions = XpackUsageOptions {xuoMasterTimeout = Nothing}

-- | Render 'XpackUsageOptions' as a @(key, value)@ list suitable for
-- 'withQueries'.
xpackUsageOptionsParams :: XpackUsageOptions -> [(Text, Maybe Text)]
xpackUsageOptionsParams XpackUsageOptions {..} =
  catMaybes
    [ ("master_timeout",) . Just <$> xuoMasterTimeout
    ]

-- Lenses for XpackUsageOptions

xuoMasterTimeoutLens :: Lens' XpackUsageOptions (Maybe Text)
xuoMasterTimeoutLens =
  lens xuoMasterTimeout (\x y -> x {xuoMasterTimeout = y})
