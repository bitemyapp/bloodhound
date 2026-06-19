{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.Common.Types.ClusterSettings
  ( -- * Cluster settings response
    ClusterSettings (..),

    -- * Cluster settings GET options
    ClusterSettingsOptions (..),
    defaultClusterSettingsOptions,
    clusterSettingsOptionsParams,

    -- * Cluster settings update body
    ClusterSettingsUpdate (..),
    defaultClusterSettingsUpdate,

    -- * Cluster settings update options
    ClusterSettingsUpdateOptions (..),
    defaultClusterSettingsUpdateOptions,
    clusterSettingsUpdateOptionsParams,

    -- * Optics
    clusterSettingsPersistentLens,
    clusterSettingsTransientLens,
    clusterSettingsDefaultsLens,
    csoFlatSettingsLens,
    csoMasterTimeoutLens,
    csoIncludeDefaultsLens,
    clusterSettingsUpdatePersistentLens,
    clusterSettingsUpdateTransientLens,
    csuoFlatSettingsLens,
    csuoMasterTimeoutLens,
  )
where

import Data.Aeson
import Data.HashMap.Strict (HashMap)
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Units (TimeUnits, timeUnitsSuffix)

-- | Response body for @GET /_cluster/settings@. Carries the cluster-wide
-- settings split between the two writeable layers — @persistent@ (stored
-- in the cluster state, survives full restarts) and @transient@ (also
-- stored in the cluster state but cleared on a full restart) — and, when
-- the request was issued with @include_defaults=true@, a third @defaults@
-- layer containing the built-in values.
--
-- Each layer is exposed as an opaque 'HashMap' of JSON 'Value's. With
-- @flat_settings=false@ (the default) the keys form a nested object tree
-- (e.g. @cluster.routing.allocation.disk.watermark.low@ is a deeply
-- nested object); with @flat_settings=true@ the same data is returned as
-- a flat map of dotted keys to scalar values. Both shapes decode into
-- the same 'HashMap' representation — callers that want typed access to
-- individual settings should reach for the @UpdatableIndexSetting@ type
-- (for writes) or decode the relevant sub-object themselves.
--
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-get-settings.html>)
data ClusterSettings = ClusterSettings
  { clusterSettingsPersistent :: HashMap Text Value,
    clusterSettingsTransient :: HashMap Text Value,
    clusterSettingsDefaults :: Maybe (HashMap Text Value)
  }
  deriving stock (Eq, Show)

clusterSettingsPersistentLens :: Lens' ClusterSettings (HashMap Text Value)
clusterSettingsPersistentLens = lens clusterSettingsPersistent (\x y -> x {clusterSettingsPersistent = y})

clusterSettingsTransientLens :: Lens' ClusterSettings (HashMap Text Value)
clusterSettingsTransientLens = lens clusterSettingsTransient (\x y -> x {clusterSettingsTransient = y})

clusterSettingsDefaultsLens :: Lens' ClusterSettings (Maybe (HashMap Text Value))
clusterSettingsDefaultsLens = lens clusterSettingsDefaults (\x y -> x {clusterSettingsDefaults = y})

instance FromJSON ClusterSettings where
  parseJSON = withObject "ClusterSettings" $ \o ->
    ClusterSettings
      <$> o .:? "persistent" .!= mempty
      <*> o .:? "transient" .!= mempty
      <*> o .:? "defaults"

instance ToJSON ClusterSettings where
  toJSON ClusterSettings {..} =
    object $
      [ "persistent" .= clusterSettingsPersistent,
        "transient" .= clusterSettingsTransient
      ]
        ++ [ "defaults" .= defaults
             | Just defaults <- [clusterSettingsDefaults]
           ]

-- | The URI parameters accepted by @GET /_cluster/settings@ that are
-- modelled here: @flat_settings@ (render the settings as a flat @a.b.c@
-- map instead of a nested object tree), @master_timeout@ (the pre-7.16
-- alias of @cluster_manager_timeout@, still accepted by every supported
-- backend) and @include_defaults@ (also return the built-in default
-- values in a separate @defaults@ layer). A couple of rarely-needed
-- parameters (@timeout@, @include_type_name@ on ES ≤ 7.x) are not
-- modelled. Every field is optional so
-- 'defaultClusterSettingsOptions' renders to no parameters at all —
-- byte-for-byte identical to a parameterless call.
data ClusterSettingsOptions = ClusterSettingsOptions
  { csoFlatSettings :: Maybe Bool,
    csoMasterTimeout :: Maybe (TimeUnits, Word32),
    csoIncludeDefaults :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'ClusterSettingsOptions' with every parameter set to 'Nothing'.
-- Produces no query string, so @'getClusterSettingsWith'
-- 'defaultClusterSettingsOptions'@ emits a request identical to
-- 'getClusterSettings'.
defaultClusterSettingsOptions :: ClusterSettingsOptions
defaultClusterSettingsOptions =
  ClusterSettingsOptions
    { csoFlatSettings = Nothing,
      csoMasterTimeout = Nothing,
      csoIncludeDefaults = Nothing
    }

csoFlatSettingsLens :: Lens' ClusterSettingsOptions (Maybe Bool)
csoFlatSettingsLens = lens csoFlatSettings (\x y -> x {csoFlatSettings = y})

csoMasterTimeoutLens :: Lens' ClusterSettingsOptions (Maybe (TimeUnits, Word32))
csoMasterTimeoutLens = lens csoMasterTimeout (\x y -> x {csoMasterTimeout = y})

csoIncludeDefaultsLens :: Lens' ClusterSettingsOptions (Maybe Bool)
csoIncludeDefaultsLens = lens csoIncludeDefaults (\x y -> x {csoIncludeDefaults = y})

-- | Render 'ClusterSettingsOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultClusterSettingsOptions' produces an empty list (and therefore
-- no query string).
clusterSettingsOptionsParams :: ClusterSettingsOptions -> [(Text, Maybe Text)]
clusterSettingsOptionsParams opts =
  catMaybes
    [ ("flat_settings",) . Just . renderBool <$> csoFlatSettings opts,
      ("master_timeout",) . Just . renderDuration <$> csoMasterTimeout opts,
      ("include_defaults",) . Just . renderBool <$> csoIncludeDefaults opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderBool True = "true"
    renderBool False = "false"

-- | Request body for @PUT /_cluster/settings@. Mirrors the writeable
-- layers of 'ClusterSettings' — @persistent@ (stored in the cluster
-- state, survives full restarts) and @transient@ (cleared on a full
-- restart) — but drops the read-only @defaults@ layer. Each layer is an
-- opaque 'HashMap' of JSON 'Value's; assign 'Null' to a key to clear it.
--
-- Both fields are 'Maybe' so a caller can express \"leave this layer
-- untouched\": 'Nothing' omits the key from the body entirely, while
-- 'Just' a (possibly empty) map emits it. 'defaultClusterSettingsUpdate'
-- therefore renders to the empty object @{}@, which Elasticsearch
-- accepts as a no-op.
--
-- /Note:/ there is intentionally no 'FromJSON' instance — the
-- @GET /_cluster/settings@ response should be decoded into
-- 'ClusterSettings', which models the additional @defaults@ layer.
--
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/current/cluster-update-settings.html>)
data ClusterSettingsUpdate = ClusterSettingsUpdate
  { clusterSettingsUpdatePersistent :: Maybe (HashMap Text Value),
    clusterSettingsUpdateTransient :: Maybe (HashMap Text Value)
  }
  deriving stock (Eq, Show)

-- | 'ClusterSettingsUpdate' with both layers set to 'Nothing'. Renders
-- to the empty object @{}@, leaving every cluster setting untouched.
defaultClusterSettingsUpdate :: ClusterSettingsUpdate
defaultClusterSettingsUpdate =
  ClusterSettingsUpdate
    { clusterSettingsUpdatePersistent = Nothing,
      clusterSettingsUpdateTransient = Nothing
    }

clusterSettingsUpdatePersistentLens :: Lens' ClusterSettingsUpdate (Maybe (HashMap Text Value))
clusterSettingsUpdatePersistentLens =
  lens clusterSettingsUpdatePersistent (\x y -> x {clusterSettingsUpdatePersistent = y})

clusterSettingsUpdateTransientLens :: Lens' ClusterSettingsUpdate (Maybe (HashMap Text Value))
clusterSettingsUpdateTransientLens =
  lens clusterSettingsUpdateTransient (\x y -> x {clusterSettingsUpdateTransient = y})

instance ToJSON ClusterSettingsUpdate where
  toJSON ClusterSettingsUpdate {..} =
    object $
      catMaybes
        [ ("persistent" .=) <$> clusterSettingsUpdatePersistent,
          ("transient" .=) <$> clusterSettingsUpdateTransient
        ]

-- | The URI parameters accepted by @PUT /_cluster/settings@ that are
-- modelled here: @flat_settings@ (store the update as a flat @a.b.c@
-- map rather than a nested object tree) and @master_timeout@ (the
-- pre-7.16 alias of @cluster_manager_timeout@, still accepted by every
-- supported backend). The @GET@-only @include_defaults@ parameter does
-- not apply on writes and is therefore absent. Every field is optional
-- so 'defaultClusterSettingsUpdateOptions' renders to no parameters at
-- all — byte-for-byte identical to a parameterless call.
data ClusterSettingsUpdateOptions = ClusterSettingsUpdateOptions
  { csuoFlatSettings :: Maybe Bool,
    csuoMasterTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'ClusterSettingsUpdateOptions' with every parameter set to
-- 'Nothing'. Produces no query string, so @'updateClusterSettingsWith'
-- 'defaultClusterSettingsUpdateOptions'@ emits a request identical to
-- 'updateClusterSettings'.
defaultClusterSettingsUpdateOptions :: ClusterSettingsUpdateOptions
defaultClusterSettingsUpdateOptions =
  ClusterSettingsUpdateOptions
    { csuoFlatSettings = Nothing,
      csuoMasterTimeout = Nothing
    }

csuoFlatSettingsLens :: Lens' ClusterSettingsUpdateOptions (Maybe Bool)
csuoFlatSettingsLens = lens csuoFlatSettings (\x y -> x {csuoFlatSettings = y})

csuoMasterTimeoutLens :: Lens' ClusterSettingsUpdateOptions (Maybe (TimeUnits, Word32))
csuoMasterTimeoutLens = lens csuoMasterTimeout (\x y -> x {csuoMasterTimeout = y})

-- | Render 'ClusterSettingsUpdateOptions' as a list of @(key, value)@
-- pairs suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultClusterSettingsUpdateOptions' produces an empty list (and
-- therefore no query string).
clusterSettingsUpdateOptionsParams :: ClusterSettingsUpdateOptions -> [(Text, Maybe Text)]
clusterSettingsUpdateOptionsParams opts =
  catMaybes
    [ ("flat_settings",) . Just . renderBool <$> csuoFlatSettings opts,
      ("master_timeout",) . Just . renderDuration <$> csuoMasterTimeout opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderBool True = "true"
    renderBool False = "false"
