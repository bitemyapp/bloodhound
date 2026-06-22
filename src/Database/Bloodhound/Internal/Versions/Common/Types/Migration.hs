{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.Migration
-- Description : Types for the Elasticsearch Migration Assistance API
--
-- Defines the request and response shapes for the ES Migration API, used
-- when planning a major-version upgrade:
--
-- * @GET /_migration/deprecations@ (and @GET /{index}/_migration/deprecations@)
--   — 'MigrationDeprecations' response.
-- * @GET /_migration/system_features@ — 'FeatureUpgradeStatus' response.
-- * @POST /_migration/system_features@ — no body (returns 'Acknowledged').
--
-- The deprecations endpoint shipped in Elasticsearch 6.1 and the
-- system_features endpoints in 7.16; both are stable across ES 7.x, 8.x
-- and 9.x, which is why these types live in the Common layer. The wire
-- shape is the same @none\/info\/warning\/critical@ level enum reused at
-- every nesting level (cluster, node, ml, per-index, per-data-stream,
-- per-template and per-ILM-policy).
--
-- The deprecations response has seven top-level sections: three are flat
-- lists ('migrationDeprecationsClusterSettings', 'migrationDeprecationsNodeSettings',
-- 'migrationDeprecationsMlSettings') and four are JSON objects keyed by
-- the index\/data-stream\/template\/policy name (decoded as a 'Map' to
-- tolerate names — e.g. @logs:apache@ — that 'IndexName' would reject).
--
-- @POST /_migration/system_features@ returns the bare
-- @{"acknowledged":true}@ body; the existing 'Acknowledged' type from
-- "Database.Bloodhound.Internal.Client.BHRequest" handles it directly, so
-- no request-specific type is defined here.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/migration-api.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.Migration
  ( -- * Deprecations endpoint
    DeprecationLevel (..),
    Deprecation (..),
    MigrationDeprecations (..),

    -- * Feature upgrade endpoint
    FeatureMigrationStatus (..),
    FeatureUpgradeIndex (..),
    FeatureUpgradeInfo (..),
    FeatureUpgradeStatus (..),

    -- * Optics
    deprecationLevelLens,
    deprecationMessageLens,
    deprecationUrlLens,
    deprecationDetailsLens,
    deprecationResolveDuringRollingUpgradeLens,
    deprecationMetaLens,
    migrationDeprecationsClusterSettingsLens,
    migrationDeprecationsNodeSettingsLens,
    migrationDeprecationsMlSettingsLens,
    migrationDeprecationsIndexSettingsLens,
    migrationDeprecationsDataStreamsLens,
    migrationDeprecationsTemplatesLens,
    migrationDeprecationsILMPoliciesLens,
    featureUpgradeIndexIndexLens,
    featureUpgradeIndexVersionLens,
    featureUpgradeIndexFailureCauseLens,
    featureUpgradeInfoFeatureNameLens,
    featureUpgradeInfoMinimumIndexVersionLens,
    featureUpgradeInfoMigrationStatusLens,
    featureUpgradeInfoIndicesLens,
    featureUpgradeStatusMigrationStatusLens,
    featureUpgradeStatusFeaturesLens,
  )
where

import Data.Aeson
import Data.Map.Strict (Map)
import Database.Bloodhound.Internal.Utils.Imports

-- | Severity of a single deprecation warning, returned in the @level@
-- field of every 'Deprecation'. The enum is stable since the endpoint
-- shipped in ES 6.1; an unknown value fails to decode (a new level would
-- warrant a deliberate constructor addition here).
data DeprecationLevel
  = DeprecationLevelNone
  | DeprecationLevelInfo
  | DeprecationLevelWarning
  | DeprecationLevelCritical
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON DeprecationLevel where
  toJSON DeprecationLevelNone = String "none"
  toJSON DeprecationLevelInfo = String "info"
  toJSON DeprecationLevelWarning = String "warning"
  toJSON DeprecationLevelCritical = String "critical"

instance FromJSON DeprecationLevel where
  parseJSON = withText "DeprecationLevel" parseLevel
    where
      parseLevel "none" = pure DeprecationLevelNone
      parseLevel "info" = pure DeprecationLevelInfo
      parseLevel "warning" = pure DeprecationLevelWarning
      parseLevel "critical" = pure DeprecationLevelCritical
      parseLevel other =
        fail ("unknown deprecation level: " <> show other)

-- | A single deprecation warning. Reused at every nesting level of
-- 'MigrationDeprecations' (cluster settings, node settings, ML settings,
-- per-index, per-data-stream, per-template and per-ILM-policy). The
-- @url@ field links to the relevant breaking-changes section of the ES
-- documentation; @details@ is a human-readable description of @why@ the
-- warning applies to @this@ cluster.
--
-- The ES schema marks @resolve_during_rolling_upgrade@ as required, but
-- the official response example omits it; the decoder therefore accepts
-- its absence (defaulting to 'Nothing') so real-world responses parse
-- cleanly. @_meta@ is an opaque free-form object and is likewise
-- optional.
data Deprecation = Deprecation
  { deprecationLevel :: DeprecationLevel,
    deprecationMessage :: Text,
    deprecationUrl :: Text,
    deprecationDetails :: Maybe Text,
    deprecationResolveDuringRollingUpgrade :: Maybe Bool,
    deprecationMeta :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON Deprecation where
  parseJSON = withObject "Deprecation" $ \o -> do
    deprecationLevel <- o .: "level"
    deprecationMessage <- o .: "message"
    deprecationUrl <- o .: "url"
    deprecationDetails <- o .:? "details"
    deprecationResolveDuringRollingUpgrade <- o .:? "resolve_during_rolling_upgrade"
    deprecationMeta <- o .:? "_meta"
    return Deprecation {..}

instance ToJSON Deprecation where
  toJSON Deprecation {..} =
    omitNulls $
      catMaybes
        [ Just ("level" .= deprecationLevel),
          Just ("message" .= deprecationMessage),
          Just ("url" .= deprecationUrl),
          fmap ("details" .=) deprecationDetails,
          fmap ("resolve_during_rolling_upgrade" .=) deprecationResolveDuringRollingUpgrade,
          fmap ("_meta" .=) deprecationMeta
        ]

-- | Response body of @GET /_migration/deprecations@. The seven top-level
-- sections correspond to the categories ES checks when planning an
-- upgrade:
--
-- * @cluster_settings@, @node_settings@, @ml_settings@ — flat lists of
--   'Deprecation' (cluster-wide or node-wide warnings).
-- * @index_settings@, @data_streams@, @templates@, @ilm_policies@ —
--   'Map's keyed by the index\/data-stream\/template\/policy name. The
--   key type is 'Text' (not 'IndexName') because ES emits names verbatim
--   and some real-world names — e.g. @logs:apache@ — would fail
--   'IndexName's validation.
--
-- All sections are tolerated as 'Nothing' when absent so the decoder
-- survives older ES versions that emit a subset of the keys.
data MigrationDeprecations = MigrationDeprecations
  { migrationDeprecationsClusterSettings :: Maybe [Deprecation],
    migrationDeprecationsNodeSettings :: Maybe [Deprecation],
    migrationDeprecationsMlSettings :: Maybe [Deprecation],
    migrationDeprecationsIndexSettings :: Maybe (Map Text [Deprecation]),
    migrationDeprecationsDataStreams :: Maybe (Map Text [Deprecation]),
    migrationDeprecationsTemplates :: Maybe (Map Text [Deprecation]),
    migrationDeprecationsILMPolicies :: Maybe (Map Text [Deprecation])
  }
  deriving stock (Eq, Show)

instance FromJSON MigrationDeprecations where
  parseJSON = withObject "MigrationDeprecations" $ \o -> do
    migrationDeprecationsClusterSettings <- o .:? "cluster_settings"
    migrationDeprecationsNodeSettings <- o .:? "node_settings"
    migrationDeprecationsMlSettings <- o .:? "ml_settings"
    migrationDeprecationsIndexSettings <- o .:? "index_settings"
    migrationDeprecationsDataStreams <- o .:? "data_streams"
    migrationDeprecationsTemplates <- o .:? "templates"
    migrationDeprecationsILMPolicies <- o .:? "ilm_policies"
    return MigrationDeprecations {..}

instance ToJSON MigrationDeprecations where
  toJSON MigrationDeprecations {..} =
    omitNulls $
      catMaybes
        [ fmap ("cluster_settings" .=) migrationDeprecationsClusterSettings,
          fmap ("node_settings" .=) migrationDeprecationsNodeSettings,
          fmap ("ml_settings" .=) migrationDeprecationsMlSettings,
          fmap ("index_settings" .=) migrationDeprecationsIndexSettings,
          fmap ("data_streams" .=) migrationDeprecationsDataStreams,
          fmap ("templates" .=) migrationDeprecationsTemplates,
          fmap ("ilm_policies" .=) migrationDeprecationsILMPolicies
        ]

-- | Migration status of a single feature or of the cluster as a whole,
-- returned in the @migration_status@ field of 'FeatureUpgradeStatus' and
-- each 'FeatureUpgradeInfo'. The four values are: no migration needed,
-- migration needed before upgrade, migration in progress, or migration
-- errored.
data FeatureMigrationStatus
  = FeatureMigrationStatusNoMigrationNeeded
  | FeatureMigrationStatusMigrationNeeded
  | FeatureMigrationStatusInProgress
  | FeatureMigrationStatusError
  deriving stock (Eq, Show, Ord, Bounded, Enum)

instance ToJSON FeatureMigrationStatus where
  toJSON FeatureMigrationStatusNoMigrationNeeded = String "NO_MIGRATION_NEEDED"
  toJSON FeatureMigrationStatusMigrationNeeded = String "MIGRATION_NEEDED"
  toJSON FeatureMigrationStatusInProgress = String "IN_PROGRESS"
  toJSON FeatureMigrationStatusError = String "ERROR"

instance FromJSON FeatureMigrationStatus where
  parseJSON = withText "FeatureMigrationStatus" parseStatus
    where
      parseStatus "NO_MIGRATION_NEEDED" = pure FeatureMigrationStatusNoMigrationNeeded
      parseStatus "MIGRATION_NEEDED" = pure FeatureMigrationStatusMigrationNeeded
      parseStatus "IN_PROGRESS" = pure FeatureMigrationStatusInProgress
      parseStatus "ERROR" = pure FeatureMigrationStatusError
      parseStatus other =
        fail ("unknown feature migration status: " <> show other)

-- | One entry of 'FeatureUpgradeInfo's @indices@ list: an index that
-- still needs its feature version bumped. @failure_cause@ is opaque on
-- the wire (the ES schema does not enumerate its inner fields); it is
-- surfaced as a 'Value' for the caller to inspect.
data FeatureUpgradeIndex = FeatureUpgradeIndex
  { featureUpgradeIndexIndex :: Text,
    featureUpgradeIndexVersion :: Text,
    featureUpgradeIndexFailureCause :: Maybe Value
  }
  deriving stock (Eq, Show)

instance FromJSON FeatureUpgradeIndex where
  parseJSON = withObject "FeatureUpgradeIndex" $ \o -> do
    featureUpgradeIndexIndex <- o .: "index"
    featureUpgradeIndexVersion <- o .: "version"
    featureUpgradeIndexFailureCause <- o .:? "failure_cause"
    return FeatureUpgradeIndex {..}

instance ToJSON FeatureUpgradeIndex where
  toJSON FeatureUpgradeIndex {..} =
    omitNulls $
      catMaybes
        [ Just ("index" .= featureUpgradeIndexIndex),
          Just ("version" .= featureUpgradeIndexVersion),
          fmap ("failure_cause" .=) featureUpgradeIndexFailureCause
        ]

-- | A single feature in the @GET /_migration/system_features@ response.
-- @minimum_index_version@ is the lowest feature-revision index version
-- currently stored on the cluster (as a string); the cluster-wide
-- 'FeatureUpgradeStatus' rolls every feature up into a single
-- 'featureUpgradeStatusMigrationStatus'.
data FeatureUpgradeInfo = FeatureUpgradeInfo
  { featureUpgradeInfoFeatureName :: Text,
    featureUpgradeInfoMinimumIndexVersion :: Text,
    featureUpgradeInfoMigrationStatus :: FeatureMigrationStatus,
    featureUpgradeInfoIndices :: [FeatureUpgradeIndex]
  }
  deriving stock (Eq, Show)

instance FromJSON FeatureUpgradeInfo where
  parseJSON = withObject "FeatureUpgradeInfo" $ \o -> do
    featureUpgradeInfoFeatureName <- o .: "feature_name"
    featureUpgradeInfoMinimumIndexVersion <- o .: "minimum_index_version"
    featureUpgradeInfoMigrationStatus <- o .: "migration_status"
    featureUpgradeInfoIndices <- o .:? "indices" .!= []
    return FeatureUpgradeInfo {..}

instance ToJSON FeatureUpgradeInfo where
  toJSON FeatureUpgradeInfo {..} =
    omitNulls $
      catMaybes
        [ Just ("feature_name" .= featureUpgradeInfoFeatureName),
          Just ("minimum_index_version" .= featureUpgradeInfoMinimumIndexVersion),
          Just ("migration_status" .= featureUpgradeInfoMigrationStatus),
          if null featureUpgradeInfoIndices
            then Nothing
            else Just ("indices" .= featureUpgradeInfoIndices)
        ]

-- | Response body of @GET /_migration/system_features@. The top-level
-- @migration_status@ rolls every feature's individual status into a
-- single cluster-wide verdict: if any feature needs migration the
-- cluster reports 'FeatureMigrationStatusMigrationNeeded' (or
-- 'FeatureMigrationStatusInProgress' / 'FeatureMigrationStatusError'
-- once the matching POST has been kicked off).
data FeatureUpgradeStatus = FeatureUpgradeStatus
  { featureUpgradeStatusMigrationStatus :: FeatureMigrationStatus,
    featureUpgradeStatusFeatures :: [FeatureUpgradeInfo]
  }
  deriving stock (Eq, Show)

instance FromJSON FeatureUpgradeStatus where
  parseJSON = withObject "FeatureUpgradeStatus" $ \o -> do
    featureUpgradeStatusMigrationStatus <- o .: "migration_status"
    featureUpgradeStatusFeatures <- o .:? "features" .!= []
    return FeatureUpgradeStatus {..}

instance ToJSON FeatureUpgradeStatus where
  toJSON FeatureUpgradeStatus {..} =
    omitNulls $
      catMaybes
        [ Just ("migration_status" .= featureUpgradeStatusMigrationStatus),
          if null featureUpgradeStatusFeatures
            then Nothing
            else Just ("features" .= featureUpgradeStatusFeatures)
        ]

-- Lenses

deprecationLevelLens :: Lens' Deprecation DeprecationLevel
deprecationLevelLens =
  lens deprecationLevel (\x y -> x {deprecationLevel = y})

deprecationMessageLens :: Lens' Deprecation Text
deprecationMessageLens =
  lens deprecationMessage (\x y -> x {deprecationMessage = y})

deprecationUrlLens :: Lens' Deprecation Text
deprecationUrlLens =
  lens deprecationUrl (\x y -> x {deprecationUrl = y})

deprecationDetailsLens :: Lens' Deprecation (Maybe Text)
deprecationDetailsLens =
  lens deprecationDetails (\x y -> x {deprecationDetails = y})

deprecationResolveDuringRollingUpgradeLens :: Lens' Deprecation (Maybe Bool)
deprecationResolveDuringRollingUpgradeLens =
  lens deprecationResolveDuringRollingUpgrade (\x y -> x {deprecationResolveDuringRollingUpgrade = y})

deprecationMetaLens :: Lens' Deprecation (Maybe Value)
deprecationMetaLens =
  lens deprecationMeta (\x y -> x {deprecationMeta = y})

migrationDeprecationsClusterSettingsLens :: Lens' MigrationDeprecations (Maybe [Deprecation])
migrationDeprecationsClusterSettingsLens =
  lens migrationDeprecationsClusterSettings (\x y -> x {migrationDeprecationsClusterSettings = y})

migrationDeprecationsNodeSettingsLens :: Lens' MigrationDeprecations (Maybe [Deprecation])
migrationDeprecationsNodeSettingsLens =
  lens migrationDeprecationsNodeSettings (\x y -> x {migrationDeprecationsNodeSettings = y})

migrationDeprecationsMlSettingsLens :: Lens' MigrationDeprecations (Maybe [Deprecation])
migrationDeprecationsMlSettingsLens =
  lens migrationDeprecationsMlSettings (\x y -> x {migrationDeprecationsMlSettings = y})

migrationDeprecationsIndexSettingsLens :: Lens' MigrationDeprecations (Maybe (Map Text [Deprecation]))
migrationDeprecationsIndexSettingsLens =
  lens migrationDeprecationsIndexSettings (\x y -> x {migrationDeprecationsIndexSettings = y})

migrationDeprecationsDataStreamsLens :: Lens' MigrationDeprecations (Maybe (Map Text [Deprecation]))
migrationDeprecationsDataStreamsLens =
  lens migrationDeprecationsDataStreams (\x y -> x {migrationDeprecationsDataStreams = y})

migrationDeprecationsTemplatesLens :: Lens' MigrationDeprecations (Maybe (Map Text [Deprecation]))
migrationDeprecationsTemplatesLens =
  lens migrationDeprecationsTemplates (\x y -> x {migrationDeprecationsTemplates = y})

migrationDeprecationsILMPoliciesLens :: Lens' MigrationDeprecations (Maybe (Map Text [Deprecation]))
migrationDeprecationsILMPoliciesLens =
  lens migrationDeprecationsILMPolicies (\x y -> x {migrationDeprecationsILMPolicies = y})

featureUpgradeIndexIndexLens :: Lens' FeatureUpgradeIndex Text
featureUpgradeIndexIndexLens =
  lens featureUpgradeIndexIndex (\x y -> x {featureUpgradeIndexIndex = y})

featureUpgradeIndexVersionLens :: Lens' FeatureUpgradeIndex Text
featureUpgradeIndexVersionLens =
  lens featureUpgradeIndexVersion (\x y -> x {featureUpgradeIndexVersion = y})

featureUpgradeIndexFailureCauseLens :: Lens' FeatureUpgradeIndex (Maybe Value)
featureUpgradeIndexFailureCauseLens =
  lens featureUpgradeIndexFailureCause (\x y -> x {featureUpgradeIndexFailureCause = y})

featureUpgradeInfoFeatureNameLens :: Lens' FeatureUpgradeInfo Text
featureUpgradeInfoFeatureNameLens =
  lens featureUpgradeInfoFeatureName (\x y -> x {featureUpgradeInfoFeatureName = y})

featureUpgradeInfoMinimumIndexVersionLens :: Lens' FeatureUpgradeInfo Text
featureUpgradeInfoMinimumIndexVersionLens =
  lens featureUpgradeInfoMinimumIndexVersion (\x y -> x {featureUpgradeInfoMinimumIndexVersion = y})

featureUpgradeInfoMigrationStatusLens :: Lens' FeatureUpgradeInfo FeatureMigrationStatus
featureUpgradeInfoMigrationStatusLens =
  lens featureUpgradeInfoMigrationStatus (\x y -> x {featureUpgradeInfoMigrationStatus = y})

featureUpgradeInfoIndicesLens :: Lens' FeatureUpgradeInfo [FeatureUpgradeIndex]
featureUpgradeInfoIndicesLens =
  lens featureUpgradeInfoIndices (\x y -> x {featureUpgradeInfoIndices = y})

featureUpgradeStatusMigrationStatusLens :: Lens' FeatureUpgradeStatus FeatureMigrationStatus
featureUpgradeStatusMigrationStatusLens =
  lens featureUpgradeStatusMigrationStatus (\x y -> x {featureUpgradeStatusMigrationStatus = y})

featureUpgradeStatusFeaturesLens :: Lens' FeatureUpgradeStatus [FeatureUpgradeInfo]
featureUpgradeStatusFeaturesLens =
  lens featureUpgradeStatusFeatures (\x y -> x {featureUpgradeStatusFeatures = y})
