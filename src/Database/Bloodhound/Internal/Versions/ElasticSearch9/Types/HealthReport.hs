{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.HealthReport
-- Description : Types for the ES9 @GET /_health_report@ endpoint
--
-- Request option and response shapes for the Elasticsearch
-- @GET /_health_report[\/{feature}]@ endpoint (health-report), which
-- returns a high-level health summary of the cluster broken down by
-- /indicator/ (@master_is_stable@, @shards_availability@, @disk@,
-- @ilm@, ...). Each indicator carries a 'HealthReportStatus' colour, a
-- human-readable @symptom@, and optional @impacts@\/@diagnosis@ arrays
-- describing what is wrong and how to fix it.
--
-- The indicator subtypes each add their own @details@ object; because
-- those are subtype-specific and evolve between ES releases, the
-- 'HealthIndicator' record captures the fields common to every subtype
-- and funnels everything else into an 'hiOther' catch-all, so the same
-- parser tolerates new indicator types without failing.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-health-report>.
module Database.Bloodhound.Internal.Versions.ElasticSearch9.Types.HealthReport
  ( -- * Response
    HealthReport (..),
    HealthReportStatus (..),
    healthReportStatusToText,
    healthReportStatusFromText,
    HealthIndicator (..),
    HealthImpact (..),
    HealthDiagnosis (..),
    DiagnosisAffectedResources (..),

    -- * Options
    HealthReportOptions (..),
    defaultHealthReportOptions,
    healthReportOptionsParams,

    -- * Optics
    hrClusterNameLens,
    hrStatusLens,
    hrIndicatorsLens,
    hiStatusLens,
    hiSymptomLens,
    hiImpactsLens,
    hiDiagnosisLens,
    hiOtherLens,
    himpDescriptionLens,
    himpIdLens,
    himpImpactAreasLens,
    himpSeverityLens,
    hdiagIdLens,
    hdiagActionLens,
    hdiagCauseLens,
    hdiagHelpUrlLens,
    hdiagAffectedResourcesLens,
    darIndicesLens,
    darNodesLens,
    darSlmPoliciesLens,
    darFeatureStatesLens,
    darSnapshotRepositoriesLens,
    hroVerboseLens,
    hroSizeLens,
    hroTimeoutLens,
  )
where

import Data.Aeson.KeyMap qualified as X
import Data.Map.Strict qualified as M
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Versions.Common.Types.Units

-- | Health colour used both at the top level ('hrStatus') and per
-- indicator ('hiStatus'). @unavailable@ means the indicator could not be
-- computed; @unknown@ means it has not yet been determined.
data HealthReportStatus
  = HealthReportStatusGreen
  | HealthReportStatusYellow
  | HealthReportStatusRed
  | HealthReportStatusUnknown
  | HealthReportStatusUnavailable
  deriving stock (Eq, Show, Bounded, Enum)

-- | Wire rendering of a 'HealthReportStatus'.
healthReportStatusToText :: HealthReportStatus -> Text
healthReportStatusToText HealthReportStatusGreen = "green"
healthReportStatusToText HealthReportStatusYellow = "yellow"
healthReportStatusToText HealthReportStatusRed = "red"
healthReportStatusToText HealthReportStatusUnknown = "unknown"
healthReportStatusToText HealthReportStatusUnavailable = "unavailable"

-- | Inverse of 'healthReportStatusToText'.
healthReportStatusFromText :: Text -> Maybe HealthReportStatus
healthReportStatusFromText "green" = Just HealthReportStatusGreen
healthReportStatusFromText "yellow" = Just HealthReportStatusYellow
healthReportStatusFromText "red" = Just HealthReportStatusRed
healthReportStatusFromText "unknown" = Just HealthReportStatusUnknown
healthReportStatusFromText "unavailable" = Just HealthReportStatusUnavailable
healthReportStatusFromText _ = Nothing

instance ToJSON HealthReportStatus where
  toJSON = String . healthReportStatusToText

instance FromJSON HealthReportStatus where
  parseJSON (String t) = maybe (fail "invalid HealthReportStatus") pure (healthReportStatusFromText t)
  parseJSON x = typeMismatch "HealthReportStatus" x

-- | Top-level response of @GET /_health_report@. @cluster_name@ and the
-- @indicators@ map are always present; the top-level @status@ (the
-- cluster-wide rollup) is optional.
data HealthReport = HealthReport
  { hrClusterName :: Text,
    hrStatus :: Maybe HealthReportStatus,
    hrIndicators :: M.Map Text HealthIndicator
  }
  deriving stock (Eq, Show)

instance ToJSON HealthReport where
  toJSON HealthReport {..} =
    omitNulls
      [ "cluster_name" .= hrClusterName,
        "status" .= hrStatus,
        "indicators" .= hrIndicators
      ]

instance FromJSON HealthReport where
  parseJSON (Object o) =
    HealthReport
      <$> o .: "cluster_name"
      <*> o .:? "status"
      <*> o .: "indicators"
  parseJSON x = typeMismatch "HealthReport" x

hrClusterNameLens :: Lens' HealthReport Text
hrClusterNameLens = lens hrClusterName (\x y -> x {hrClusterName = y})

hrStatusLens :: Lens' HealthReport (Maybe HealthReportStatus)
hrStatusLens = lens hrStatus (\x y -> x {hrStatus = y})

hrIndicatorsLens :: Lens' HealthReport (M.Map Text HealthIndicator)
hrIndicatorsLens = lens hrIndicators (\x y -> x {hrIndicators = y})

-- | A single health indicator. @status@ and @symptom@ are common to every
-- indicator subtype; @impacts@ and @diagnosis@ are present when the
-- indicator is not green. 'hiOther' captures every additional field the
-- server attaches (notably the subtype-specific @details@ object), so new
-- or indicator-specific fields survive a round trip.
data HealthIndicator = HealthIndicator
  { hiStatus :: HealthReportStatus,
    hiSymptom :: Text,
    hiImpacts :: Maybe [HealthImpact],
    hiDiagnosis :: Maybe [HealthDiagnosis],
    hiOther :: Maybe Object
  }
  deriving stock (Eq, Show)

indicatorKeys :: [Key]
indicatorKeys = ["status", "symptom", "impacts", "diagnosis"]

instance ToJSON HealthIndicator where
  toJSON HealthIndicator {..} =
    Object (X.union known other')
    where
      known =
        X.fromList $
          catMaybes
            [ Just ("status" .= hiStatus),
              Just ("symptom" .= hiSymptom),
              ("impacts" .=) <$> hiImpacts,
              ("diagnosis" .=) <$> hiDiagnosis
            ]
      other' = maybe mempty id hiOther

instance FromJSON HealthIndicator where
  parseJSON (Object o) = do
    hiStatus <- o .: "status"
    hiSymptom <- o .: "symptom"
    hiImpacts <- o .:? "impacts"
    hiDiagnosis <- o .:? "diagnosis"
    let remainder = deleteSeveral indicatorKeys o
        hiOther = if X.null remainder then Nothing else Just remainder
    pure HealthIndicator {..}
  parseJSON x = typeMismatch "HealthIndicator" x

hiStatusLens :: Lens' HealthIndicator HealthReportStatus
hiStatusLens = lens hiStatus (\x y -> x {hiStatus = y})

hiSymptomLens :: Lens' HealthIndicator Text
hiSymptomLens = lens hiSymptom (\x y -> x {hiSymptom = y})

hiImpactsLens :: Lens' HealthIndicator (Maybe [HealthImpact])
hiImpactsLens = lens hiImpacts (\x y -> x {hiImpacts = y})

hiDiagnosisLens :: Lens' HealthIndicator (Maybe [HealthDiagnosis])
hiDiagnosisLens = lens hiDiagnosis (\x y -> x {hiDiagnosis = y})

hiOtherLens :: Lens' HealthIndicator (Maybe Object)
hiOtherLens = lens hiOther (\x y -> x {hiOther = y})

-- | One consequence of an unhealthy indicator. @severity@ is a numeric
-- scale; @impact_areas@ are free-form strings drawn from a documented
-- enum (@search@, @ingest@, @backup@, @deployment_management@).
data HealthImpact = HealthImpact
  { himpDescription :: Text,
    himpId :: Text,
    himpImpactAreas :: [Text],
    himpSeverity :: Int
  }
  deriving stock (Eq, Show)

instance ToJSON HealthImpact where
  toJSON HealthImpact {..} =
    object
      [ "description" .= himpDescription,
        "id" .= himpId,
        "impact_areas" .= himpImpactAreas,
        "severity" .= himpSeverity
      ]

instance FromJSON HealthImpact where
  parseJSON (Object o) =
    HealthImpact
      <$> o .: "description"
      <*> o .: "id"
      <*> o .:? "impact_areas" .!= []
      <*> o .: "severity"
  parseJSON x = typeMismatch "HealthImpact" x

himpDescriptionLens :: Lens' HealthImpact Text
himpDescriptionLens = lens himpDescription (\x y -> x {himpDescription = y})

himpIdLens :: Lens' HealthImpact Text
himpIdLens = lens himpId (\x y -> x {himpId = y})

himpImpactAreasLens :: Lens' HealthImpact [Text]
himpImpactAreasLens = lens himpImpactAreas (\x y -> x {himpImpactAreas = y})

himpSeverityLens :: Lens' HealthImpact Int
himpSeverityLens = lens himpSeverity (\x y -> x {himpSeverity = y})

-- | One root-cause analysis for an indicator, with suggested remediation.
data HealthDiagnosis = HealthDiagnosis
  { hdiagId :: Text,
    hdiagAction :: Text,
    hdiagCause :: Text,
    hdiagHelpUrl :: Text,
    hdiagAffectedResources :: Maybe DiagnosisAffectedResources
  }
  deriving stock (Eq, Show)

instance ToJSON HealthDiagnosis where
  toJSON HealthDiagnosis {..} =
    omitNulls
      [ "id" .= hdiagId,
        "action" .= hdiagAction,
        "cause" .= hdiagCause,
        "help_url" .= hdiagHelpUrl,
        "affected_resources" .= hdiagAffectedResources
      ]

instance FromJSON HealthDiagnosis where
  parseJSON (Object o) =
    HealthDiagnosis
      <$> o .: "id"
      <*> o .: "action"
      <*> o .: "cause"
      <*> o .: "help_url"
      <*> o .:? "affected_resources"
  parseJSON x = typeMismatch "HealthDiagnosis" x

hdiagIdLens :: Lens' HealthDiagnosis Text
hdiagIdLens = lens hdiagId (\x y -> x {hdiagId = y})

hdiagActionLens :: Lens' HealthDiagnosis Text
hdiagActionLens = lens hdiagAction (\x y -> x {hdiagAction = y})

hdiagCauseLens :: Lens' HealthDiagnosis Text
hdiagCauseLens = lens hdiagCause (\x y -> x {hdiagCause = y})

hdiagHelpUrlLens :: Lens' HealthDiagnosis Text
hdiagHelpUrlLens = lens hdiagHelpUrl (\x y -> x {hdiagHelpUrl = y})

hdiagAffectedResourcesLens :: Lens' HealthDiagnosis (Maybe DiagnosisAffectedResources)
hdiagAffectedResourcesLens =
  lens hdiagAffectedResources (\x y -> x {hdiagAffectedResources = y})

-- | Resources named by a 'HealthDiagnosis'. Every field is optional; the
-- server only populates the ones relevant to the diagnosis.
data DiagnosisAffectedResources = DiagnosisAffectedResources
  { darIndices :: Maybe [Text],
    darNodes :: Maybe [Value],
    darSlmPolicies :: Maybe [Text],
    darFeatureStates :: Maybe [Text],
    darSnapshotRepositories :: Maybe [Text]
  }
  deriving stock (Eq, Show)

instance ToJSON DiagnosisAffectedResources where
  toJSON DiagnosisAffectedResources {..} =
    omitNulls
      [ "indices" .= darIndices,
        "nodes" .= darNodes,
        "slm_policies" .= darSlmPolicies,
        "feature_states" .= darFeatureStates,
        "snapshot_repositories" .= darSnapshotRepositories
      ]

instance FromJSON DiagnosisAffectedResources where
  parseJSON (Object o) =
    DiagnosisAffectedResources
      <$> o .:? "indices"
      <*> o .:? "nodes"
      <*> o .:? "slm_policies"
      <*> o .:? "feature_states"
      <*> o .:? "snapshot_repositories"
  parseJSON x = typeMismatch "DiagnosisAffectedResources" x

darIndicesLens :: Lens' DiagnosisAffectedResources (Maybe [Text])
darIndicesLens = lens darIndices (\x y -> x {darIndices = y})

darNodesLens :: Lens' DiagnosisAffectedResources (Maybe [Value])
darNodesLens = lens darNodes (\x y -> x {darNodes = y})

darSlmPoliciesLens :: Lens' DiagnosisAffectedResources (Maybe [Text])
darSlmPoliciesLens = lens darSlmPolicies (\x y -> x {darSlmPolicies = y})

darFeatureStatesLens :: Lens' DiagnosisAffectedResources (Maybe [Text])
darFeatureStatesLens = lens darFeatureStates (\x y -> x {darFeatureStates = y})

darSnapshotRepositoriesLens :: Lens' DiagnosisAffectedResources (Maybe [Text])
darSnapshotRepositoriesLens =
  lens darSnapshotRepositories (\x y -> x {darSnapshotRepositories = y})

-- | URI parameters accepted by @GET /_health_report[\/{feature}]@. @verbose@
-- enables more expensive root-cause analysis (set @False@ when polling);
-- @size@ caps the number of affected resources returned; @timeout@ bounds
-- the operation. Every field is optional so
-- 'defaultHealthReportOptions' renders to no query string.
data HealthReportOptions = HealthReportOptions
  { hroVerbose :: Maybe Bool,
    hroSize :: Maybe Int,
    hroTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'HealthReportOptions' with every parameter set to 'Nothing'. Produces
-- no query string.
defaultHealthReportOptions :: HealthReportOptions
defaultHealthReportOptions =
  HealthReportOptions
    { hroVerbose = Nothing,
      hroSize = Nothing,
      hroTimeout = Nothing
    }

-- | Render 'HealthReportOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted.
healthReportOptionsParams :: HealthReportOptions -> [(Text, Maybe Text)]
healthReportOptionsParams opts =
  catMaybes
    [ ("verbose",) . Just . renderBool <$> hroVerbose opts,
      ("size",) . Just . showText <$> hroSize opts,
      ("timeout",) . Just . renderDuration <$> hroTimeout opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderBool True = "true"
    renderBool False = "false"

hroVerboseLens :: Lens' HealthReportOptions (Maybe Bool)
hroVerboseLens = lens hroVerbose (\x y -> x {hroVerbose = y})

hroSizeLens :: Lens' HealthReportOptions (Maybe Int)
hroSizeLens = lens hroSize (\x y -> x {hroSize = y})

hroTimeoutLens :: Lens' HealthReportOptions (Maybe (TimeUnits, Word32))
hroTimeoutLens = lens hroTimeout (\x y -> x {hroTimeout = y})
