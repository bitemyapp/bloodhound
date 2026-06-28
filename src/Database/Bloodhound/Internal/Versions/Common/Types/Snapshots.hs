{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Snapshots
  ( CreateSnapshotResponse (..),
    FsSnapshotRepo (..),
    GenericSnapshotRepo (..),
    GenericSnapshotRepoSettings (..),
    RRGroupRefNum (..),
    RestoreIndexSettings (..),
    RestoreRenamePattern (..),
    RestoreRenameToken (..),
    SnapshotCleanupResult (..),
    SnapshotCloneSettings (..),
    SnapshotCreateSettings (..),
    SnapshotFeatureState (..),
    SnapshotFileCounts (..),
    SnapshotInfo (..),
    SnapshotIndexStatus (..),
    SnapshotNodeVerification (..),
    SnapshotPattern (..),
    SnapshotRepo (..),
    SnapshotRepoConversionError (..),
    SnapshotRepoName (..),
    SnapshotRepoPattern (..),
    SnapshotRepoSelection (..),
    SnapshotRepoType (..),
    SnapshotRepoTimeoutOptions (..),
    SnapshotRepoUpdateSettings (..),
    SnapshotResponse (..),
    SnapshotRestoreSettings (..),
    SnapshotSelection (..),
    SnapshotSelectionOptions (..),
    SnapshotMasterTimeoutOptions (..),
    SnapshotRepoGetOptions (..),
    SnapshotShardFailure (..),
    SnapshotShardStage (..),
    SnapshotShardStats (..),
    SnapshotShardStatus (..),
    SnapshotSortField (..),
    SnapshotSortOrder (..),
    SnapshotState (..),
    SnapshotStats (..),
    SnapshotStatus (..),
    SnapshotStatusOptions (..),
    SnapshotVerification (..),
    defaultSnapshotCreateSettings,
    defaultSnapshotCloneSettings,
    defaultSnapshotRepoUpdateSettings,
    defaultSnapshotRepoTimeoutOptions,
    defaultSnapshotRepoGetOptions,
    defaultSnapshotStatusOptions,
    defaultSnapshotRestoreSettings,
    defaultSnapshotSelectionOptions,
    defaultSnapshotMasterTimeoutOptions,
    mkRRGroupRefNum,
    renderSnapshotSortField,
    renderSnapshotSortOrder,

    -- * Optics
    snapshotRepoNameLens,
    genericSnapshotRepoNameLens,
    genericSnapshotRepoTypeLens,
    genericSnapshotRepoSettingsLens,
    snapshotRepoTypeLens,
    genericSnapshotRepoSettingsObjectLens,
    snapshotNodeVerificationsLens,
    snapshotNodeVerificationFullIdLens,
    snapshotNodeVerificationNodeNameLens,
    snapshotRestoreSettingsWaitForCompletionLens,
    snapshotRestoreSettingsIndicesLens,
    snapshotRestoreSettingsIgnoreUnavailableLens,
    snapshotRestoreSettingsIncludeGlobalStateLens,
    snapshotRestoreSettingsRenamePatternLens,
    snapshotRestoreSettingsRenameReplacementLens,
    snapshotRestoreSettingsPartialLens,
    snapshotRestoreSettingsIncludeAliasesLens,
    snapshotRestoreSettingsIndexSettingsOverridesLens,
    snapshotRestoreSettingsIgnoreIndexSettingsLens,
    snapshotRestoreSettingsMasterTimeoutLens,
    snapshotRepoUpdateSettingsUpdateVerifyLens,
    snapshotRepoUpdateSettingsMasterTimeoutLens,
    snapshotRepoUpdateSettingsTimeoutLens,
    fsSnapshotRepoNameLens,
    fsSnapshotRepoLocationLens,
    fsSnapshotRepoCompressMetadataLens,
    fsSnapshotRepoChunkSizeLens,
    fsSnapshotRepoMaxRestoreBytesPerSecLens,
    fsSnapshotRepoMaxSnapshotBytesPerSecLens,
    snapshotCreateSettingsWaitForCompletionLens,
    snapshotCreateSettingsIndicesLens,
    snapshotCreateSettingsIgnoreUnavailableLens,
    snapshotCreateSettingsIncludeGlobalStateLens,
    snapshotCreateSettingsPartialLens,
    snapshotCreateSettingsMasterTimeoutLens,
    snapshotCreateSettingsMetadataLens,
    snapshotCreateSettingsFeatureStatesLens,
    snapshotInfoShardsLens,
    snapshotInfoFailuresLens,
    snapshotInfoDurationLens,
    snapshotInfoEndTimeLens,
    snapshotInfoStartTimeLens,
    snapshotInfoStateLens,
    snapshotInfoIndicesLens,
    snapshotInfoNameLens,
    snapshotInfoUuidLens,
    snapshotInfoVersionIdLens,
    snapshotInfoVersionLens,
    snapshotInfoIncludeGlobalStateLens,
    snapshotInfoMetadataLens,
    snapshotInfoDataStreamsLens,
    snapshotInfoFeatureStatesLens,
    snapshotFeatureStateNameLens,
    snapshotFeatureStateIndicesLens,
    snapshotShardFailureIndexLens,
    snapshotShardFailureNodeIdLens,
    snapshotShardFailureReasonLens,
    snapshotShardFailureShardIdLens,
    snapshotCleanupDeletedBytesLens,
    snapshotCleanupDeletedBlobsLens,
    snapshotCloneSettingsIndicesLens,
    snapshotCloneSettingsMasterTimeoutLens,
    snapshotFileCountsFileCountLens,
    snapshotFileCountsSizeInBytesLens,
    snapshotShardStatsInitializingLens,
    snapshotShardStatsStartedLens,
    snapshotShardStatsFinalizingLens,
    snapshotShardStatsDoneLens,
    snapshotShardStatsFailedLens,
    snapshotShardStatsTotalLens,
    snapshotStatsIncrementalLens,
    snapshotStatsTotalLens,
    snapshotStatsProcessedLens,
    snapshotStatsStartTimeLens,
    snapshotStatsTimeLens,
    snapshotShardStatusStageLens,
    snapshotShardStatusStatsLens,
    snapshotShardStatusNodeLens,
    snapshotShardStatusReasonLens,
    snapshotShardStatusDescriptionLens,
    snapshotIndexStatusShardStatsLens,
    snapshotIndexStatusStatsLens,
    snapshotIndexStatusShardsLens,
    snapshotStatusSnapshotLens,
    snapshotStatusRepositoryLens,
    snapshotStatusUuidLens,
    snapshotStatusStateLens,
    snapshotStatusIncludeGlobalStateLens,
    snapshotStatusShardsStatsLens,
    snapshotStatusStatsLens,
    snapshotStatusIndicesLens,
    restoreRenamePatternLens,
    restoreIndexSettingsOverrideReplicasLens,
    ssoMasterTimeoutLens,
    ssoVerboseLens,
    ssoIndexDetailsLens,
    ssoIncludeRepositoryLens,
    ssoSortLens,
    ssoOrderLens,
    ssoSizeLens,
    ssoOffsetLens,
    ssoAfterLens,
    ssoFromSortValueLens,
    ssoIgnoreUnavailableSnapshotsLens,
    ssoIndexNamesLens,
    ssoSlmPolicyFilterLens,
    smtoMasterTimeoutLens,
    srtoMasterTimeoutLens,
    srtoTimeoutLens,
    srgoLocalLens,
    srgoMasterTimeoutLens,
    sstoIgnoreUnavailableLens,
    sstoMasterTimeoutLens,
  )
where

import Control.Monad.Catch
import Data.Aeson.Key qualified as X
import Data.Aeson.KeyMap qualified as X
import Data.HashMap.Strict qualified as HM
import Data.Text qualified as T
import Data.Word (Word32)
import Database.Bloodhound.Internal.Client.BHRequest (Acknowledged (..))
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Utils.StringlyTyped
import Database.Bloodhound.Internal.Versions.Common.Types.Indices
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
import Database.Bloodhound.Internal.Versions.Common.Types.Units
import GHC.Generics

data SnapshotRepoSelection
  = SnapshotRepoList (NonEmpty SnapshotRepoPattern)
  | AllSnapshotRepos
  deriving stock (Eq, Show)

-- | Either specifies an exact repo name or one with globs in it,
-- e.g. @RepoPattern "foo*"@ __NOTE__: Patterns are not supported on ES < 1.7
data SnapshotRepoPattern
  = ExactRepo SnapshotRepoName
  | RepoPattern Text
  deriving stock (Eq, Show)

-- | The unique name of a snapshot repository.
newtype SnapshotRepoName = SnapshotRepoName {snapshotRepoName :: Text}
  deriving newtype (Eq, Ord, Show, ToJSON, FromJSON)

snapshotRepoNameLens :: Lens' SnapshotRepoName Text
snapshotRepoNameLens = lens snapshotRepoName (\x y -> x {snapshotRepoName = y})

-- | A generic representation of a snapshot repo. This is what gets
-- sent to and parsed from the server. For repo types enabled by
-- plugins that aren't exported by this library, consider making a
-- custom type which implements 'SnapshotRepo'. If it is a common repo
-- type, consider submitting a pull request to have it included in the
-- library proper
data GenericSnapshotRepo = GenericSnapshotRepo
  { gSnapshotRepoName :: SnapshotRepoName,
    gSnapshotRepoType :: SnapshotRepoType,
    gSnapshotRepoSettings :: GenericSnapshotRepoSettings
  }
  deriving stock (Eq, Show)

instance SnapshotRepo GenericSnapshotRepo where
  toGSnapshotRepo = id
  fromGSnapshotRepo = Right

genericSnapshotRepoNameLens :: Lens' GenericSnapshotRepo SnapshotRepoName
genericSnapshotRepoNameLens = lens gSnapshotRepoName (\x y -> x {gSnapshotRepoName = y})

genericSnapshotRepoTypeLens :: Lens' GenericSnapshotRepo SnapshotRepoType
genericSnapshotRepoTypeLens = lens gSnapshotRepoType (\x y -> x {gSnapshotRepoType = y})

genericSnapshotRepoSettingsLens :: Lens' GenericSnapshotRepo GenericSnapshotRepoSettings
genericSnapshotRepoSettingsLens = lens gSnapshotRepoSettings (\x y -> x {gSnapshotRepoSettings = y})

newtype SnapshotRepoType = SnapshotRepoType {snapshotRepoType :: Text}
  deriving newtype (Eq, Ord, Show, ToJSON, FromJSON)

snapshotRepoTypeLens :: Lens' SnapshotRepoType Text
snapshotRepoTypeLens = lens snapshotRepoType (\x y -> x {snapshotRepoType = y})

-- | Opaque representation of snapshot repo settings. Instances of
-- 'SnapshotRepo' will produce this.
newtype GenericSnapshotRepoSettings = GenericSnapshotRepoSettings {gSnapshotRepoSettingsObject :: Object}
  deriving newtype (Eq, Show, ToJSON)

-- Regardless of whether you send strongly typed json, my version of
-- ES sends back stringly typed json in the settings, e.g. booleans
-- as strings, so we'll try to convert them.
instance FromJSON GenericSnapshotRepoSettings where
  parseJSON = fmap (GenericSnapshotRepoSettings . fmap unStringlyTypeJSON) . parseJSON

genericSnapshotRepoSettingsObjectLens :: Lens' GenericSnapshotRepoSettings Object
genericSnapshotRepoSettingsObjectLens = lens gSnapshotRepoSettingsObject (\x y -> x {gSnapshotRepoSettingsObject = y})

-- | The result of running 'verifySnapshotRepo'.
newtype SnapshotVerification = SnapshotVerification
  { snapshotNodeVerifications :: [SnapshotNodeVerification]
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotVerification where
  parseJSON = withObject "SnapshotVerification" parse
    where
      parse o = do
        o2 <- o .: "nodes"
        SnapshotVerification <$> mapM (uncurry parse') (HM.toList o2)
      parse' rawFullId = withObject "SnapshotNodeVerification" $ \o ->
        SnapshotNodeVerification (FullNodeId rawFullId) <$> o .: "name"

snapshotNodeVerificationsLens :: Lens' SnapshotVerification [SnapshotNodeVerification]
snapshotNodeVerificationsLens = lens snapshotNodeVerifications (\x y -> x {snapshotNodeVerifications = y})

-- | A node that has verified a snapshot
data SnapshotNodeVerification = SnapshotNodeVerification
  { snvFullId :: FullNodeId,
    snvNodeName :: NodeName
  }
  deriving stock (Eq, Show)

snapshotNodeVerificationFullIdLens :: Lens' SnapshotNodeVerification FullNodeId
snapshotNodeVerificationFullIdLens = lens snvFullId (\x y -> x {snvFullId = y})

snapshotNodeVerificationNodeNameLens :: Lens' SnapshotNodeVerification NodeName
snapshotNodeVerificationNodeNameLens = lens snvNodeName (\x y -> x {snvNodeName = y})

data SnapshotState
  = SnapshotInit
  | SnapshotStarted
  | SnapshotSuccess
  | SnapshotFailed
  | SnapshotAborted
  | SnapshotMissing
  | SnapshotWaiting
  deriving stock (Eq, Show)

instance FromJSON SnapshotState where
  parseJSON = withText "SnapshotState" parse
    where
      parse "INIT" = return SnapshotInit
      parse "STARTED" = return SnapshotStarted
      parse "SUCCESS" = return SnapshotSuccess
      parse "FAILED" = return SnapshotFailed
      parse "ABORTED" = return SnapshotAborted
      parse "MISSING" = return SnapshotMissing
      parse "WAITING" = return SnapshotWaiting
      parse t = fail ("Invalid snapshot state " <> T.unpack t)

data SnapshotRestoreSettings = SnapshotRestoreSettings
  { -- | Should the API call return immediately after initializing
    -- the restore or wait until completed? Note that if this is
    -- enabled, it could wait a long time, so you should adjust your
    -- 'ManagerSettings' accordingly to set long timeouts or
    -- explicitly handle timeouts.
    snapRestoreWaitForCompletion :: Bool,
    -- | Nothing will restore all indices in the snapshot. Just [] is
    -- permissable and will essentially be a no-op restore.
    snapRestoreIndices :: Maybe IndexSelection,
    -- | If set to True, any indices that do not exist will be ignored
    -- during snapshot rather than failing the restore.
    snapRestoreIgnoreUnavailable :: Bool,
    -- | If set to false, will ignore any global state in the snapshot
    -- and will not restore it.
    snapRestoreIncludeGlobalState :: Bool,
    -- | A regex pattern for matching indices. Used with
    -- 'snapRestoreRenameReplacement', the restore can reference the
    -- matched index and create a new index name upon restore.
    snapRestoreRenamePattern :: Maybe RestoreRenamePattern,
    -- | Expression of how index renames should be constructed.
    snapRestoreRenameReplacement :: Maybe (NonEmpty RestoreRenameToken),
    -- | If some indices fail to restore, should the process proceed?
    snapRestorePartial :: Bool,
    -- | Should the restore also restore the aliases captured in the
    -- snapshot.
    snapRestoreIncludeAliases :: Bool,
    -- | Settings to apply during the restore process. __NOTE:__ This
    -- option is not supported in ES < 1.5 and should be set to
    -- Nothing in that case.
    snapRestoreIndexSettingsOverrides :: Maybe RestoreIndexSettings,
    -- | This type could be more rich but it isn't clear which
    -- settings are allowed to be ignored during restore, so we're
    -- going with including this feature in a basic form rather than
    -- omitting it. One example here would be
    -- "index.refresh_interval". Any setting specified here will
    -- revert back to the server default during the restore process.
    snapRestoreIgnoreIndexSettings :: Maybe (NonEmpty Text),
    -- | @master_timeout@ URI parameter, the time to wait for the
    -- master node to process the request. Rendered via
    -- 'timeUnitsSuffix' (e.g. @('TimeUnitSeconds', 30)@ -> @30s@).
    -- 'Nothing' (the default) omits the parameter.
    snapRestoreMasterTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

snapshotRestoreSettingsWaitForCompletionLens :: Lens' SnapshotRestoreSettings Bool
snapshotRestoreSettingsWaitForCompletionLens = lens snapRestoreWaitForCompletion (\x y -> x {snapRestoreWaitForCompletion = y})

snapshotRestoreSettingsIndicesLens :: Lens' SnapshotRestoreSettings (Maybe IndexSelection)
snapshotRestoreSettingsIndicesLens = lens snapRestoreIndices (\x y -> x {snapRestoreIndices = y})

snapshotRestoreSettingsIgnoreUnavailableLens :: Lens' SnapshotRestoreSettings Bool
snapshotRestoreSettingsIgnoreUnavailableLens = lens snapRestoreIgnoreUnavailable (\x y -> x {snapRestoreIgnoreUnavailable = y})

snapshotRestoreSettingsIncludeGlobalStateLens :: Lens' SnapshotRestoreSettings Bool
snapshotRestoreSettingsIncludeGlobalStateLens = lens snapRestoreIncludeGlobalState (\x y -> x {snapRestoreIncludeGlobalState = y})

snapshotRestoreSettingsRenamePatternLens :: Lens' SnapshotRestoreSettings (Maybe RestoreRenamePattern)
snapshotRestoreSettingsRenamePatternLens = lens snapRestoreRenamePattern (\x y -> x {snapRestoreRenamePattern = y})

snapshotRestoreSettingsRenameReplacementLens :: Lens' SnapshotRestoreSettings (Maybe (NonEmpty RestoreRenameToken))
snapshotRestoreSettingsRenameReplacementLens = lens snapRestoreRenameReplacement (\x y -> x {snapRestoreRenameReplacement = y})

snapshotRestoreSettingsPartialLens :: Lens' SnapshotRestoreSettings Bool
snapshotRestoreSettingsPartialLens = lens snapRestorePartial (\x y -> x {snapRestorePartial = y})

snapshotRestoreSettingsIncludeAliasesLens :: Lens' SnapshotRestoreSettings Bool
snapshotRestoreSettingsIncludeAliasesLens = lens snapRestoreIncludeAliases (\x y -> x {snapRestoreIncludeAliases = y})

snapshotRestoreSettingsIndexSettingsOverridesLens :: Lens' SnapshotRestoreSettings (Maybe RestoreIndexSettings)
snapshotRestoreSettingsIndexSettingsOverridesLens = lens snapRestoreIndexSettingsOverrides (\x y -> x {snapRestoreIndexSettingsOverrides = y})

snapshotRestoreSettingsIgnoreIndexSettingsLens :: Lens' SnapshotRestoreSettings (Maybe (NonEmpty Text))
snapshotRestoreSettingsIgnoreIndexSettingsLens = lens snapRestoreIgnoreIndexSettings (\x y -> x {snapRestoreIgnoreIndexSettings = y})

snapshotRestoreSettingsMasterTimeoutLens :: Lens' SnapshotRestoreSettings (Maybe (TimeUnits, Word32))
snapshotRestoreSettingsMasterTimeoutLens = lens snapRestoreMasterTimeout (\x y -> x {snapRestoreMasterTimeout = y})

data SnapshotRepoUpdateSettings = SnapshotRepoUpdateSettings
  { -- | After creation/update, synchronously check that nodes can
    -- write to this repo. Defaults to True. You may use False if you
    -- need a faster response and plan on verifying manually later
    -- with 'verifySnapshotRepo'.
    repoUpdateVerify :: Bool,
    -- | @master_timeout@ URI parameter, the time to wait for the
    -- master node to process the request. Rendered via
    -- 'timeUnitsSuffix' (e.g. @('TimeUnitSeconds', 30)@ -> @30s@).
    -- 'Nothing' (the default) omits the parameter.
    repoUpdateMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | @timeout@ URI parameter, the time to wait for the operation
    -- to complete. Rendered via 'timeUnitsSuffix' (e.g.
    -- @('TimeUnitSeconds', 30)@ -> @30s@). 'Nothing' (the default)
    -- omits the parameter.
    repoUpdateTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

snapshotRepoUpdateSettingsUpdateVerifyLens :: Lens' SnapshotRepoUpdateSettings Bool
snapshotRepoUpdateSettingsUpdateVerifyLens = lens repoUpdateVerify (\x y -> x {repoUpdateVerify = y})

snapshotRepoUpdateSettingsMasterTimeoutLens :: Lens' SnapshotRepoUpdateSettings (Maybe (TimeUnits, Word32))
snapshotRepoUpdateSettingsMasterTimeoutLens = lens repoUpdateMasterTimeout (\x y -> x {repoUpdateMasterTimeout = y})

snapshotRepoUpdateSettingsTimeoutLens :: Lens' SnapshotRepoUpdateSettings (Maybe (TimeUnits, Word32))
snapshotRepoUpdateSettingsTimeoutLens = lens repoUpdateTimeout (\x y -> x {repoUpdateTimeout = y})

-- | Reasonable defaults for repo creation/update
--
-- * repoUpdateVerify True
-- * repoUpdateMasterTimeout Nothing
-- * repoUpdateTimeout Nothing
defaultSnapshotRepoUpdateSettings :: SnapshotRepoUpdateSettings
defaultSnapshotRepoUpdateSettings =
  SnapshotRepoUpdateSettings
    { repoUpdateVerify = True,
      repoUpdateMasterTimeout = Nothing,
      repoUpdateTimeout = Nothing
    }

-- | A filesystem-based snapshot repo that ships with
-- Elasticsearch. This is an instance of 'SnapshotRepo' so it can be
-- used with 'updateSnapshotRepo'
data FsSnapshotRepo = FsSnapshotRepo
  { fsrName :: SnapshotRepoName,
    fsrLocation :: FilePath,
    fsrCompressMetadata :: Bool,
    -- | Size by which to split large files during snapshotting.
    fsrChunkSize :: Maybe Bytes,
    -- | Throttle node restore rate. If not supplied, defaults to 40mb/sec
    fsrMaxRestoreBytesPerSec :: Maybe Bytes,
    -- | Throttle node snapshot rate. If not supplied, defaults to 40mb/sec
    fsrMaxSnapshotBytesPerSec :: Maybe Bytes
  }
  deriving stock (Eq, Show, Generic)

instance SnapshotRepo FsSnapshotRepo where
  toGSnapshotRepo FsSnapshotRepo {..} =
    GenericSnapshotRepo fsrName fsRepoType (GenericSnapshotRepoSettings settings)
    where
      settings =
        X.fromList $
          [ X.fromText "location" .= fsrLocation,
            X.fromText "compress" .= fsrCompressMetadata
          ]
            ++ optionalPairs
      optionalPairs =
        catMaybes
          [ ("chunk_size" .=) <$> fsrChunkSize,
            ("max_restore_bytes_per_sec" .=) <$> fsrMaxRestoreBytesPerSec,
            ("max_snapshot_bytes_per_sec" .=) <$> fsrMaxSnapshotBytesPerSec
          ]
  fromGSnapshotRepo GenericSnapshotRepo {..}
    | gSnapshotRepoType == fsRepoType = do
        let o = gSnapshotRepoSettingsObject gSnapshotRepoSettings
        parseRepo $
          FsSnapshotRepo gSnapshotRepoName
            <$> o
              .: "location"
            <*> o
              .:? "compress"
              .!= False
            <*> o
              .:? "chunk_size"
            <*> o
              .:? "max_restore_bytes_per_sec"
            <*> o
              .:? "max_snapshot_bytes_per_sec"
    | otherwise = Left (RepoTypeMismatch fsRepoType gSnapshotRepoType)

fsSnapshotRepoNameLens :: Lens' FsSnapshotRepo SnapshotRepoName
fsSnapshotRepoNameLens = lens fsrName (\x y -> x {fsrName = y})

fsSnapshotRepoLocationLens :: Lens' FsSnapshotRepo FilePath
fsSnapshotRepoLocationLens = lens fsrLocation (\x y -> x {fsrLocation = y})

fsSnapshotRepoCompressMetadataLens :: Lens' FsSnapshotRepo Bool
fsSnapshotRepoCompressMetadataLens = lens fsrCompressMetadata (\x y -> x {fsrCompressMetadata = y})

fsSnapshotRepoChunkSizeLens :: Lens' FsSnapshotRepo (Maybe Bytes)
fsSnapshotRepoChunkSizeLens = lens fsrChunkSize (\x y -> x {fsrChunkSize = y})

fsSnapshotRepoMaxRestoreBytesPerSecLens :: Lens' FsSnapshotRepo (Maybe Bytes)
fsSnapshotRepoMaxRestoreBytesPerSecLens = lens fsrMaxRestoreBytesPerSec (\x y -> x {fsrMaxRestoreBytesPerSec = y})

fsSnapshotRepoMaxSnapshotBytesPerSecLens :: Lens' FsSnapshotRepo (Maybe Bytes)
fsSnapshotRepoMaxSnapshotBytesPerSecLens = lens fsrMaxSnapshotBytesPerSec (\x y -> x {fsrMaxSnapshotBytesPerSec = y})

parseRepo :: Parser a -> Either SnapshotRepoConversionError a
parseRepo parser = case parseEither (const parser) () of
  Left e -> Left (OtherRepoConversionError (T.pack e))
  Right a -> Right a

fsRepoType :: SnapshotRepoType
fsRepoType = SnapshotRepoType "fs"

-- | Law: fromGSnapshotRepo (toGSnapshotRepo r) == Right r
class SnapshotRepo r where
  toGSnapshotRepo :: r -> GenericSnapshotRepo
  fromGSnapshotRepo :: GenericSnapshotRepo -> Either SnapshotRepoConversionError r

data SnapshotRepoConversionError
  = -- | Expected type and actual type
    RepoTypeMismatch SnapshotRepoType SnapshotRepoType
  | OtherRepoConversionError Text
  deriving stock (Eq, Show)

instance Exception SnapshotRepoConversionError

data SnapshotCreateSettings = SnapshotCreateSettings
  { -- | Should the API call return immediately after initializing
    -- the snapshot or wait until completed? Note that if this is
    -- enabled it could wait a long time, so you should adjust your
    -- 'ManagerSettings' accordingly to set long timeouts or
    -- explicitly handle timeouts.
    snapWaitForCompletion :: Bool,
    -- | Nothing will snapshot all indices. Just [] is permissable and
    -- will essentially be a no-op snapshot.
    snapIndices :: Maybe IndexSelection,
    -- | If set to True, any matched indices that don't exist will be
    -- ignored. Otherwise it will be an error and fail.
    snapIgnoreUnavailable :: Bool,
    snapIncludeGlobalState :: Bool,
    -- | If some indices failed to snapshot (e.g. if not all primary
    -- shards are available), should the process proceed?
    snapPartial :: Bool,
    -- | @master_timeout@ URI parameter, the time to wait for the
    -- master node to process the request. Rendered via
    -- 'timeUnitsSuffix' (e.g. @('TimeUnitSeconds', 30)@ -> @30s@).
    -- 'Nothing' (the default) omits the parameter.
    snapMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Arbitrary user-supplied metadata attached to the snapshot
    -- (ES 7.10+), rendered verbatim as a JSON object. 'Nothing' (the
    -- default) omits the field. Keys with a null value are not
    -- permitted by the server; an empty object @{}@ is allowed.
    snapMetadata :: Maybe Object,
    -- | The feature states to include in the snapshot (ES 7.12+), as
    -- a non-empty list of feature names (e.g. @["data_streams",
    -- "templates"]@). The special token @"all"@ captures every
    -- feature state and @"none"@ captures none. 'Nothing' (the
    -- default) lets the server pick its default (currently
    -- @["none"]@ for a snapshot that names specific indices).
    snapFeatureStates :: Maybe (NonEmpty Text)
  }
  deriving stock (Eq, Show)

snapshotCreateSettingsWaitForCompletionLens :: Lens' SnapshotCreateSettings Bool
snapshotCreateSettingsWaitForCompletionLens = lens snapWaitForCompletion (\x y -> x {snapWaitForCompletion = y})

snapshotCreateSettingsIndicesLens :: Lens' SnapshotCreateSettings (Maybe IndexSelection)
snapshotCreateSettingsIndicesLens = lens snapIndices (\x y -> x {snapIndices = y})

snapshotCreateSettingsIgnoreUnavailableLens :: Lens' SnapshotCreateSettings Bool
snapshotCreateSettingsIgnoreUnavailableLens = lens snapIgnoreUnavailable (\x y -> x {snapIgnoreUnavailable = y})

snapshotCreateSettingsIncludeGlobalStateLens :: Lens' SnapshotCreateSettings Bool
snapshotCreateSettingsIncludeGlobalStateLens = lens snapIncludeGlobalState (\x y -> x {snapIncludeGlobalState = y})

snapshotCreateSettingsPartialLens :: Lens' SnapshotCreateSettings Bool
snapshotCreateSettingsPartialLens = lens snapPartial (\x y -> x {snapPartial = y})

snapshotCreateSettingsMasterTimeoutLens :: Lens' SnapshotCreateSettings (Maybe (TimeUnits, Word32))
snapshotCreateSettingsMasterTimeoutLens = lens snapMasterTimeout (\x y -> x {snapMasterTimeout = y})

snapshotCreateSettingsMetadataLens :: Lens' SnapshotCreateSettings (Maybe Object)
snapshotCreateSettingsMetadataLens = lens snapMetadata (\x y -> x {snapMetadata = y})

snapshotCreateSettingsFeatureStatesLens :: Lens' SnapshotCreateSettings (Maybe (NonEmpty Text))
snapshotCreateSettingsFeatureStatesLens = lens snapFeatureStates (\x y -> x {snapFeatureStates = y})

-- | Reasonable defaults for snapshot creation
--
-- * snapWaitForCompletion False
-- * snapIndices Nothing
-- * snapIgnoreUnavailable False
-- * snapIncludeGlobalState True
-- * snapPartial False
-- * snapMasterTimeout Nothing
-- * snapMetadata Nothing
-- * snapFeatureStates Nothing
defaultSnapshotCreateSettings :: SnapshotCreateSettings
defaultSnapshotCreateSettings =
  SnapshotCreateSettings
    { snapWaitForCompletion = False,
      snapIndices = Nothing,
      snapIgnoreUnavailable = False,
      snapIncludeGlobalState = True,
      snapPartial = False,
      snapMasterTimeout = Nothing,
      snapMetadata = Nothing,
      snapFeatureStates = Nothing
    }

data SnapshotSelection
  = SnapshotList (NonEmpty SnapshotPattern)
  | AllSnapshots
  deriving stock (Eq, Show)

-- | Either specifies an exact snapshot name or one with globs in it,
-- e.g. @SnapPattern "foo*"@ __NOTE__: Patterns are not supported on
-- ES < 1.7
data SnapshotPattern
  = ExactSnap SnapshotName
  | SnapPattern Text
  deriving stock (Eq, Show)

-- | General information about the state of a snapshot. Has some
-- redundancies with 'SnapshotStatus'. The fields
-- 'snapInfoVersionId', 'snapInfoVersion', 'snapInfoIncludeGlobalState',
-- 'snapInfoMetadata', 'snapInfoDataStreams' and 'snapInfoFeatureStates'
-- are optional: they are present in modern (ES 7+\/OS) responses but
-- absent from older servers, so they are parsed with '.:?' and default
-- to 'Nothing' on older servers (where the keys are absent). On modern
-- servers the keys are present (possibly as empty arrays, decoding to
-- 'Just []') and parse to 'Just'. 'snapInfoDataStreams' (@data_streams@,
-- ES 7.x+) is the list of data-stream names captured;
-- 'snapInfoFeatureStates' (@feature_states@, ES 7.12+) is the list of
-- 'SnapshotFeatureState' records (feature name + owned indices) captured.
data SnapshotInfo = SnapshotInfo
  { snapInfoShards :: ShardResult,
    snapInfoFailures :: [SnapshotShardFailure],
    snapInfoDuration :: NominalDiffTime,
    snapInfoEndTime :: UTCTime,
    snapInfoStartTime :: UTCTime,
    snapInfoState :: SnapshotState,
    snapInfoIndices :: [IndexName],
    snapInfoName :: SnapshotName,
    -- | Server-assigned UUID of the snapshot (@uuid@). Always present
    -- on modern servers (ES 5.x+/OpenSearch); parsed leniently as
    -- 'Nothing' when absent so older payloads still decode. Distinct
    -- from 'snapInfoName': the name is the user-supplied identifier
    -- passed at creation time, while the UUID is assigned by the
    -- server and used for cross-cluster references.
    snapInfoUuid :: Maybe Text,
    -- | Numeric ID of the Elasticsearch version that took the
    -- snapshot, encoded as
    -- @major * 100000 + minor * 1000 + patch@ (e.g. @8170000@ for
    -- version @"8.17.0"@ — the display form of the same value is in
    -- 'snapInfoVersion'). Absent on older servers.
    snapInfoVersionId :: Maybe Int,
    -- | Display version string of the node that took the snapshot,
    -- e.g. @"7.17.0"@. Absent on older servers.
    snapInfoVersion :: Maybe Text,
    -- | Whether global state was included when the snapshot was
    -- taken. Absent on older servers.
    snapInfoIncludeGlobalState :: Maybe Bool,
    -- | Arbitrary user-supplied metadata attached to the snapshot,
    -- preserved verbatim. Absent on older servers and on snapshots
    -- created without metadata.
    snapInfoMetadata :: Maybe Object,
    -- | Data-stream names captured by the snapshot (@data_streams@).
    -- ES 7.x+; absent (and 'Nothing') on older servers, present
    -- (possibly @[]@) on modern ones even when the snapshot captures
    -- no data stream.
    snapInfoDataStreams :: Maybe [Text],
    -- | Feature states captured by the snapshot (@feature_states@).
    -- ES 7.12+; absent (and 'Nothing') on older servers, present
    -- (possibly @[]@) on modern ones even when no feature state is
    -- captured. Each entry is a 'SnapshotFeatureState' (feature name
    -- + owned indices).
    snapInfoFeatureStates :: Maybe [SnapshotFeatureState]
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotInfo where
  parseJSON = withObject "SnapshotInfo" parse
    where
      parse o =
        SnapshotInfo
          <$> o
            .: "shards"
          <*> o
            .: "failures"
          <*> (unMS <$> o .: "duration_in_millis")
          <*> (posixMS <$> o .: "end_time_in_millis")
          <*> (posixMS <$> o .: "start_time_in_millis")
          <*> o
            .: "state"
          <*> o
            .: "indices"
          <*> o
            .: "snapshot"
          <*> o
            .:? "uuid"
          <*> o
            .:? "version_id"
          <*> o
            .:? "version"
          <*> o
            .:? "include_global_state"
          <*> o
            .:? "metadata"
          <*> o
            .:? "data_streams"
          <*> o
            .:? "feature_states"

snapshotInfoShardsLens :: Lens' SnapshotInfo ShardResult
snapshotInfoShardsLens = lens snapInfoShards (\x y -> x {snapInfoShards = y})

snapshotInfoFailuresLens :: Lens' SnapshotInfo [SnapshotShardFailure]
snapshotInfoFailuresLens = lens snapInfoFailures (\x y -> x {snapInfoFailures = y})

snapshotInfoDurationLens :: Lens' SnapshotInfo NominalDiffTime
snapshotInfoDurationLens = lens snapInfoDuration (\x y -> x {snapInfoDuration = y})

snapshotInfoEndTimeLens :: Lens' SnapshotInfo UTCTime
snapshotInfoEndTimeLens = lens snapInfoEndTime (\x y -> x {snapInfoEndTime = y})

snapshotInfoStartTimeLens :: Lens' SnapshotInfo UTCTime
snapshotInfoStartTimeLens = lens snapInfoStartTime (\x y -> x {snapInfoStartTime = y})

snapshotInfoStateLens :: Lens' SnapshotInfo SnapshotState
snapshotInfoStateLens = lens snapInfoState (\x y -> x {snapInfoState = y})

snapshotInfoIndicesLens :: Lens' SnapshotInfo [IndexName]
snapshotInfoIndicesLens = lens snapInfoIndices (\x y -> x {snapInfoIndices = y})

snapshotInfoNameLens :: Lens' SnapshotInfo SnapshotName
snapshotInfoNameLens = lens snapInfoName (\x y -> x {snapInfoName = y})

snapshotInfoUuidLens :: Lens' SnapshotInfo (Maybe Text)
snapshotInfoUuidLens = lens snapInfoUuid (\x y -> x {snapInfoUuid = y})

snapshotInfoVersionIdLens :: Lens' SnapshotInfo (Maybe Int)
snapshotInfoVersionIdLens = lens snapInfoVersionId (\x y -> x {snapInfoVersionId = y})

snapshotInfoVersionLens :: Lens' SnapshotInfo (Maybe Text)
snapshotInfoVersionLens = lens snapInfoVersion (\x y -> x {snapInfoVersion = y})

snapshotInfoIncludeGlobalStateLens :: Lens' SnapshotInfo (Maybe Bool)
snapshotInfoIncludeGlobalStateLens = lens snapInfoIncludeGlobalState (\x y -> x {snapInfoIncludeGlobalState = y})

snapshotInfoMetadataLens :: Lens' SnapshotInfo (Maybe Object)
snapshotInfoMetadataLens = lens snapInfoMetadata (\x y -> x {snapInfoMetadata = y})

snapshotInfoDataStreamsLens :: Lens' SnapshotInfo (Maybe [Text])
snapshotInfoDataStreamsLens = lens snapInfoDataStreams (\x y -> x {snapInfoDataStreams = y})

snapshotInfoFeatureStatesLens :: Lens' SnapshotInfo (Maybe [SnapshotFeatureState])
snapshotInfoFeatureStatesLens = lens snapInfoFeatureStates (\x y -> x {snapInfoFeatureStates = y})

-- | Wrapper for the @{"snapshot": <SnapshotInfo>}@ payload returned
-- by create-snapshot when @wait_for_completion=true@. The inner
-- object has the same shape as 'SnapshotInfo', so this just unwraps
-- the single @"snapshot"@ key.
newtype SnapshotResponse = SnapshotResponse
  { snapshotResponseSnapshot :: SnapshotInfo
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotResponse where
  parseJSON = withObject "SnapshotResponse" $ \o ->
    SnapshotResponse <$> o .: "snapshot"

-- | Response of 'Database.Bloodhound.Common.Requests.createSnapshot'.
-- The Elasticsearch create-snapshot API returns one of two response
-- shapes depending on the 'snapWaitForCompletion' setting:
--
--   * @wait_for_completion=false@ (the default): @{"acknowledged": <bool>}@,
--     decoded to 'CreateSnapshotAcknowledged'.
--   * @wait_for_completion=true@: a full snapshot object
--     @{"snapshot": {…}}@, decoded to 'CreateSnapshotCompleted'.
--
-- The 'FromJSON' instance branches on the JSON shape (presence of the
-- @"acknowledged"@ vs @"snapshot"@ key), so it decodes correctly
-- whichever value of 'snapWaitForCompletion' the caller selected and
-- is robust even if the flag and the returned shape ever disagree.
data CreateSnapshotResponse
  = CreateSnapshotAcknowledged Acknowledged
  | CreateSnapshotCompleted SnapshotResponse
  deriving stock (Eq, Show)

instance FromJSON CreateSnapshotResponse where
  parseJSON = withObject "CreateSnapshotResponse" $ \o ->
    case X.lookup "snapshot" o of
      Just _ -> CreateSnapshotCompleted <$> parseJSON (Object o)
      Nothing ->
        case X.lookup "acknowledged" o of
          Just _ -> CreateSnapshotAcknowledged <$> parseJSON (Object o)
          Nothing ->
            fail $
              "CreateSnapshotResponse: expected an \"acknowledged\" or \"snapshot\" field, got keys: "
                <> show (X.keys o)

-- | One feature state captured by a snapshot — an entry of the
-- @feature_states@ array on 'SnapshotInfo' (ES 7.12+). The
-- @feature_name@ identifies the feature (e.g. @"geoip"@,
-- @"kibana"@, @"async_search"@); @indices@ lists the internal
-- indices the feature owns that were included in the snapshot
-- (e.g. @[".geoip_databases"]@).
data SnapshotFeatureState = SnapshotFeatureState
  { snapshotFeatureStateName :: Text,
    snapshotFeatureStateIndices :: [IndexName]
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotFeatureState where
  parseJSON = withObject "SnapshotFeatureState" parse
    where
      parse o =
        SnapshotFeatureState
          <$> o
            .: "feature_name"
          <*> o
            .: "indices"

snapshotFeatureStateNameLens :: Lens' SnapshotFeatureState Text
snapshotFeatureStateNameLens = lens snapshotFeatureStateName (\x y -> x {snapshotFeatureStateName = y})

snapshotFeatureStateIndicesLens :: Lens' SnapshotFeatureState [IndexName]
snapshotFeatureStateIndicesLens = lens snapshotFeatureStateIndices (\x y -> x {snapshotFeatureStateIndices = y})

-- | Sort order for 'GET /_snapshot/{repo}/{snapshots}'. Matches the
-- values documented by Elasticsearch and OpenSearch for the @sort@
-- query parameter.
data SnapshotSortField
  = SortSnapshotByStartTime
  | -- | Deprecated by Elasticsearch; prefer 'SortSnapshotByStartTime'.
    SortSnapshotByDuration
  | SortSnapshotByName
  | SortSnapshotByRepository
  | SortSnapshotByIndices
  deriving stock (Eq, Show)

-- | Render a 'SnapshotSortField' as the wire string expected by the
-- @sort@ parameter.
renderSnapshotSortField :: SnapshotSortField -> Text
renderSnapshotSortField SortSnapshotByStartTime = "start_time"
renderSnapshotSortField SortSnapshotByDuration = "duration"
renderSnapshotSortField SortSnapshotByName = "name"
renderSnapshotSortField SortSnapshotByRepository = "repository"
renderSnapshotSortField SortSnapshotByIndices = "indices"

-- | Sort direction for the @order@ query parameter of
-- 'GET /_snapshot/{repo}/{snapshots}'. Matches the @asc@\/@desc@
-- values documented by Elasticsearch and OpenSearch.
data SnapshotSortOrder
  = SortOrderAsc
  | SortOrderDesc
  deriving stock (Eq, Show)

-- | Render a 'SnapshotSortOrder' as the wire string expected by the
-- @order@ parameter.
renderSnapshotSortOrder :: SnapshotSortOrder -> Text
renderSnapshotSortOrder SortOrderAsc = "asc"
renderSnapshotSortOrder SortOrderDesc = "desc"

-- | Optional URI parameters accepted by @GET /_snapshot\/{repo}\/{snapshots}@:
-- @master_timeout@, @verbose@, @index_details@, @include_repository@,
-- @sort@, @size@, @offset@, @after@, @from_sort_value@, @order@,
-- @ignore_unavailable@, @index_names@ and @slm_policy_filter@. Every
-- field is optional, so 'defaultSnapshotSelectionOptions' renders to
-- no parameters at all — byte-for-byte identical to a parameterless
-- 'getSnapshots' call.
--
-- /Backend coverage:/ Elasticsearch accepts the full parameter set.
-- OpenSearch only honours @master_timeout@, @verbose@ and
-- @ignore_unavailable@; the paging\/sorting parameters (@sort@,
-- @order@, @size@, @offset@, @after@, @from_sort_value@,
-- @index_names@, @slm_policy_filter@) are Elasticsearch-specific and
-- will be rejected by an OpenSearch cluster if set.
data SnapshotSelectionOptions = SnapshotSelectionOptions
  { ssoMasterTimeout :: Maybe (TimeUnits, Word32),
    ssoVerbose :: Maybe Bool,
    ssoIndexDetails :: Maybe Bool,
    ssoIncludeRepository :: Maybe Bool,
    ssoSort :: Maybe SnapshotSortField,
    -- | Sort direction. Ignored by the server unless 'ssoSort' is also set.
    ssoOrder :: Maybe SnapshotSortOrder,
    ssoSize :: Maybe Word32,
    ssoOffset :: Maybe Word32,
    ssoAfter :: Maybe Text,
    ssoFromSortValue :: Maybe Text,
    ssoIgnoreUnavailableSnapshots :: Maybe Bool,
    -- | Elasticsearch 8.x and later only. Setting this against an
    -- Elasticsearch 7.x cluster (or any OpenSearch version) is
    -- rejected with an HTTP 400.
    ssoIndexNames :: Maybe Bool,
    ssoSlmPolicyFilter :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'SnapshotSelectionOptions' with every parameter set to 'Nothing'.
-- Produces no query string, so 'getSnapshotsWith' with this value
-- emits a request identical to 'getSnapshots'.
defaultSnapshotSelectionOptions :: SnapshotSelectionOptions
defaultSnapshotSelectionOptions =
  SnapshotSelectionOptions
    { ssoMasterTimeout = Nothing,
      ssoVerbose = Nothing,
      ssoIndexDetails = Nothing,
      ssoIncludeRepository = Nothing,
      ssoSort = Nothing,
      ssoOrder = Nothing,
      ssoSize = Nothing,
      ssoOffset = Nothing,
      ssoAfter = Nothing,
      ssoFromSortValue = Nothing,
      ssoIgnoreUnavailableSnapshots = Nothing,
      ssoIndexNames = Nothing,
      ssoSlmPolicyFilter = Nothing
    }

ssoMasterTimeoutLens :: Lens' SnapshotSelectionOptions (Maybe (TimeUnits, Word32))
ssoMasterTimeoutLens = lens ssoMasterTimeout (\x y -> x {ssoMasterTimeout = y})

ssoVerboseLens :: Lens' SnapshotSelectionOptions (Maybe Bool)
ssoVerboseLens = lens ssoVerbose (\x y -> x {ssoVerbose = y})

ssoIndexDetailsLens :: Lens' SnapshotSelectionOptions (Maybe Bool)
ssoIndexDetailsLens = lens ssoIndexDetails (\x y -> x {ssoIndexDetails = y})

ssoIncludeRepositoryLens :: Lens' SnapshotSelectionOptions (Maybe Bool)
ssoIncludeRepositoryLens = lens ssoIncludeRepository (\x y -> x {ssoIncludeRepository = y})

ssoSortLens :: Lens' SnapshotSelectionOptions (Maybe SnapshotSortField)
ssoSortLens = lens ssoSort (\x y -> x {ssoSort = y})

ssoOrderLens :: Lens' SnapshotSelectionOptions (Maybe SnapshotSortOrder)
ssoOrderLens = lens ssoOrder (\x y -> x {ssoOrder = y})

ssoSizeLens :: Lens' SnapshotSelectionOptions (Maybe Word32)
ssoSizeLens = lens ssoSize (\x y -> x {ssoSize = y})

ssoOffsetLens :: Lens' SnapshotSelectionOptions (Maybe Word32)
ssoOffsetLens = lens ssoOffset (\x y -> x {ssoOffset = y})

ssoAfterLens :: Lens' SnapshotSelectionOptions (Maybe Text)
ssoAfterLens = lens ssoAfter (\x y -> x {ssoAfter = y})

ssoFromSortValueLens :: Lens' SnapshotSelectionOptions (Maybe Text)
ssoFromSortValueLens = lens ssoFromSortValue (\x y -> x {ssoFromSortValue = y})

ssoIgnoreUnavailableSnapshotsLens :: Lens' SnapshotSelectionOptions (Maybe Bool)
ssoIgnoreUnavailableSnapshotsLens = lens ssoIgnoreUnavailableSnapshots (\x y -> x {ssoIgnoreUnavailableSnapshots = y})

ssoIndexNamesLens :: Lens' SnapshotSelectionOptions (Maybe Bool)
ssoIndexNamesLens = lens ssoIndexNames (\x y -> x {ssoIndexNames = y})

ssoSlmPolicyFilterLens :: Lens' SnapshotSelectionOptions (Maybe Text)
ssoSlmPolicyFilterLens = lens ssoSlmPolicyFilter (\x y -> x {ssoSlmPolicyFilter = y})

-- | Optional URI parameters for the snapshot endpoints that expose
-- only @master_timeout@:
--
-- * 'Requests.cleanupSnapshotRepoWith' (POST /_snapshot/{repository}/_cleanup)
-- * 'Requests.deleteSnapshotWith' (DELETE /_snapshot/{repository}/{snapshot})
--
-- The other snapshot endpoints take additional documented params and
-- therefore have their own options records:
-- 'SnapshotRepoTimeoutOptions' (verify \/ delete repo),
-- 'SnapshotRepoGetOptions' (get repo) and 'SnapshotStatusOptions'
-- (get status).
--
-- Every field is optional, so 'defaultSnapshotMasterTimeoutOptions'
-- renders to no parameters at all — byte-for-byte identical to the
-- parameterless plain variant of each endpoint.
data SnapshotMasterTimeoutOptions = SnapshotMasterTimeoutOptions
  { smtoMasterTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'SnapshotMasterTimeoutOptions' with every parameter set to
-- 'Nothing'. Produces no query string.
defaultSnapshotMasterTimeoutOptions :: SnapshotMasterTimeoutOptions
defaultSnapshotMasterTimeoutOptions =
  SnapshotMasterTimeoutOptions
    { smtoMasterTimeout = Nothing
    }

smtoMasterTimeoutLens :: Lens' SnapshotMasterTimeoutOptions (Maybe (TimeUnits, Word32))
smtoMasterTimeoutLens = lens smtoMasterTimeout (\x y -> x {smtoMasterTimeout = y})

-- | Optional URI parameters for the snapshot-repository endpoints that
-- expose @master_timeout@ and @timeout@:
--
-- * 'Requests.verifySnapshotRepoWith' (POST /_snapshot/{repository}/_verify)
-- * 'Requests.deleteSnapshotRepoWith' (DELETE /_snapshot/{repository})
--
-- Every field is optional, so 'defaultSnapshotRepoTimeoutOptions'
-- renders to no parameters at all — byte-for-byte identical to the
-- parameterless plain variant of each endpoint.
data SnapshotRepoTimeoutOptions = SnapshotRepoTimeoutOptions
  { srtoMasterTimeout :: Maybe (TimeUnits, Word32),
    srtoTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'SnapshotRepoTimeoutOptions' with every parameter set to
-- 'Nothing'. Produces no query string.
defaultSnapshotRepoTimeoutOptions :: SnapshotRepoTimeoutOptions
defaultSnapshotRepoTimeoutOptions =
  SnapshotRepoTimeoutOptions
    { srtoMasterTimeout = Nothing,
      srtoTimeout = Nothing
    }

srtoMasterTimeoutLens :: Lens' SnapshotRepoTimeoutOptions (Maybe (TimeUnits, Word32))
srtoMasterTimeoutLens = lens srtoMasterTimeout (\x y -> x {srtoMasterTimeout = y})

srtoTimeoutLens :: Lens' SnapshotRepoTimeoutOptions (Maybe (TimeUnits, Word32))
srtoTimeoutLens = lens srtoTimeout (\x y -> x {srtoTimeout = y})

-- | Optional URI parameters for 'Requests.getSnapshotReposWith'
-- (GET /_snapshot, GET /_snapshot/{repository}), which exposes
-- @master_timeout@ and @local@. The @local@ boolean returns only the
-- local cluster's snapshot repository information, ignoring remote
-- cluster repositories.
--
-- Every field is optional, so 'defaultSnapshotRepoGetOptions'
-- renders to no parameters at all — byte-for-byte identical to
-- 'getSnapshotRepos'.
data SnapshotRepoGetOptions = SnapshotRepoGetOptions
  { srgoLocal :: Maybe Bool,
    srgoMasterTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'SnapshotRepoGetOptions' with every parameter set to 'Nothing'.
-- Produces no query string.
defaultSnapshotRepoGetOptions :: SnapshotRepoGetOptions
defaultSnapshotRepoGetOptions =
  SnapshotRepoGetOptions
    { srgoLocal = Nothing,
      srgoMasterTimeout = Nothing
    }

srgoLocalLens :: Lens' SnapshotRepoGetOptions (Maybe Bool)
srgoLocalLens = lens srgoLocal (\x y -> x {srgoLocal = y})

srgoMasterTimeoutLens :: Lens' SnapshotRepoGetOptions (Maybe (TimeUnits, Word32))
srgoMasterTimeoutLens = lens srgoMasterTimeout (\x y -> x {srgoMasterTimeout = y})

-- | Optional URI parameters for 'Requests.getSnapshotStatusWith'
-- (GET /_snapshot/{repository}/{snapshot}/_status), which exposes
-- @master_timeout@ and @ignore_unavailable@.
--
-- Every field is optional, so 'defaultSnapshotStatusOptions'
-- renders to no parameters at all — byte-for-byte identical to
-- 'getSnapshotStatus'.
data SnapshotStatusOptions = SnapshotStatusOptions
  { sstoIgnoreUnavailable :: Maybe Bool,
    sstoMasterTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'SnapshotStatusOptions' with every parameter set to 'Nothing'.
-- Produces no query string.
defaultSnapshotStatusOptions :: SnapshotStatusOptions
defaultSnapshotStatusOptions =
  SnapshotStatusOptions
    { sstoIgnoreUnavailable = Nothing,
      sstoMasterTimeout = Nothing
    }

sstoIgnoreUnavailableLens :: Lens' SnapshotStatusOptions (Maybe Bool)
sstoIgnoreUnavailableLens = lens sstoIgnoreUnavailable (\x y -> x {sstoIgnoreUnavailable = y})

sstoMasterTimeoutLens :: Lens' SnapshotStatusOptions (Maybe (TimeUnits, Word32))
sstoMasterTimeoutLens = lens sstoMasterTimeout (\x y -> x {sstoMasterTimeout = y})

data SnapshotShardFailure = SnapshotShardFailure
  { snapShardFailureIndex :: IndexName,
    snapShardFailureNodeId :: Maybe NodeName, -- I'm not 100% sure this isn't actually 'FullNodeId'
    snapShardFailureReason :: Text,
    snapShardFailureShardId :: ShardId
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotShardFailure where
  parseJSON = withObject "SnapshotShardFailure" parse
    where
      parse o =
        SnapshotShardFailure
          <$> o
            .: "index"
          <*> o
            .:? "node_id"
          <*> o
            .: "reason"
          <*> o
            .: "shard_id"

snapshotShardFailureIndexLens :: Lens' SnapshotShardFailure IndexName
snapshotShardFailureIndexLens = lens snapShardFailureIndex (\x y -> x {snapShardFailureIndex = y})

snapshotShardFailureNodeIdLens :: Lens' SnapshotShardFailure (Maybe NodeName)
snapshotShardFailureNodeIdLens = lens snapShardFailureNodeId (\x y -> x {snapShardFailureNodeId = y})

snapshotShardFailureReasonLens :: Lens' SnapshotShardFailure Text
snapshotShardFailureReasonLens = lens snapShardFailureReason (\x y -> x {snapShardFailureReason = y})

snapshotShardFailureShardIdLens :: Lens' SnapshotShardFailure ShardId
snapshotShardFailureShardIdLens = lens snapShardFailureShardId (\x y -> x {snapShardFailureShardId = y})

-- | Regex-stype pattern, e.g. "index_(.+)" to match index names
newtype RestoreRenamePattern = RestoreRenamePattern {rrPattern :: Text}
  deriving newtype (Eq, Ord, Show, ToJSON)

restoreRenamePatternLens :: Lens' RestoreRenamePattern Text
restoreRenamePatternLens = lens rrPattern (\x y -> x {rrPattern = y})

-- | A single token in a index renaming scheme for a restore. These
-- are concatenated into a string before being sent to
-- Elasticsearch. Check out these Java
-- <https://docs.oracle.com/javase/7/docs/api/java/util/regex/Matcher.html docs> to find out more if you're into that sort of thing.
data RestoreRenameToken
  = -- | Just a literal string of characters
    RRTLit Text
  | -- | Equivalent to $0. The entire matched pattern, not any subgroup
    RRSubWholeMatch
  | -- | A specific reference to a group number
    RRSubGroup RRGroupRefNum
  deriving stock (Eq, Show)

-- | A group number for regex matching. Only values from 1-9 are
-- supported. Construct with 'mkRRGroupRefNum'
newtype RRGroupRefNum = RRGroupRefNum {rrGroupRefNum :: Int}
  deriving stock (Eq, Ord, Show)

instance Bounded RRGroupRefNum where
  minBound = RRGroupRefNum 1
  maxBound = RRGroupRefNum 9

-- | Only allows valid group number references (1-9).
mkRRGroupRefNum :: Int -> Maybe RRGroupRefNum
mkRRGroupRefNum i
  | i >= rrGroupRefNum minBound
      && i <= rrGroupRefNum maxBound =
      Just $ RRGroupRefNum i
  | otherwise = Nothing

-- | Reasonable defaults for snapshot restores
--
-- * snapRestoreWaitForCompletion False
-- * snapRestoreIndices Nothing
-- * snapRestoreIgnoreUnavailable False
-- * snapRestoreIncludeGlobalState True
-- * snapRestoreRenamePattern Nothing
-- * snapRestoreRenameReplacement Nothing
-- * snapRestorePartial False
-- * snapRestoreIncludeAliases True
-- * snapRestoreIndexSettingsOverrides Nothing
-- * snapRestoreIgnoreIndexSettings Nothing
-- * snapRestoreMasterTimeout Nothing
defaultSnapshotRestoreSettings :: SnapshotRestoreSettings
defaultSnapshotRestoreSettings =
  SnapshotRestoreSettings
    { snapRestoreWaitForCompletion = False,
      snapRestoreIndices = Nothing,
      snapRestoreIgnoreUnavailable = False,
      snapRestoreIncludeGlobalState = True,
      snapRestoreRenamePattern = Nothing,
      snapRestoreRenameReplacement = Nothing,
      snapRestorePartial = False,
      snapRestoreIncludeAliases = True,
      snapRestoreIndexSettingsOverrides = Nothing,
      snapRestoreIgnoreIndexSettings = Nothing,
      snapRestoreMasterTimeout = Nothing
    }

-- | Index settings that can be overridden. The docs only mention you
-- can update number of replicas, but there may be more. You
-- definitely cannot override shard count.
newtype RestoreIndexSettings = RestoreIndexSettings
  { restoreOverrideReplicas :: Maybe ReplicaCount
  }
  deriving stock (Eq, Show)

instance ToJSON RestoreIndexSettings where
  toJSON RestoreIndexSettings {..} = object prs
    where
      prs = catMaybes [("index.number_of_replicas" .=) <$> restoreOverrideReplicas]

restoreIndexSettingsOverrideReplicasLens :: Lens' RestoreIndexSettings (Maybe ReplicaCount)
restoreIndexSettingsOverrideReplicasLens = lens restoreOverrideReplicas (\x y -> x {restoreOverrideReplicas = y})

-- ----------------------------------------------------------------------------
-- Snapshot repository cleanup (POST /_snapshot/{repository}/_cleanup)
-- ----------------------------------------------------------------------------

-- | Result of running 'Requests.cleanupSnapshotRepo'. Wraps the
-- @results@ object returned by @POST /_snapshot/{repository}/_cleanup@,
-- which reports the volume of stale data removed from the repository
-- (bytes freed and blobs deleted). Field types mirror 'SnapshotFileCounts'
-- (plain 'Int') for consistency with the rest of this module.
data SnapshotCleanupResult = SnapshotCleanupResult
  { snapshotCleanupDeletedBytes :: Int,
    snapshotCleanupDeletedBlobs :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotCleanupResult where
  parseJSON = withObject "SnapshotCleanupResult" parse
    where
      parse o = do
        results <- o .: "results"
        SnapshotCleanupResult
          <$> results
            .: "deleted_bytes"
          <*> results
            .: "deleted_blobs"

snapshotCleanupDeletedBytesLens :: Lens' SnapshotCleanupResult Int
snapshotCleanupDeletedBytesLens =
  lens snapshotCleanupDeletedBytes (\x y -> x {snapshotCleanupDeletedBytes = y})

snapshotCleanupDeletedBlobsLens :: Lens' SnapshotCleanupResult Int
snapshotCleanupDeletedBlobsLens =
  lens snapshotCleanupDeletedBlobs (\x y -> x {snapshotCleanupDeletedBlobs = y})

-- ----------------------------------------------------------------------------
-- Snapshot clone (POST /_snapshot/{repository}/{snapshot}/_clone)
-- ----------------------------------------------------------------------------

-- | Settings for 'Requests.cloneSnapshot'. The @target@ snapshot name
-- is supplied as a separate positional argument to 'cloneSnapshot'
-- (matching the source name), so this record carries only the optional
-- body\/query parameters of the endpoint:
--
-- * 'snapCloneIndices' — @Nothing@ (the default) clones every index
--   in the source snapshot; @'Just' sel@ restricts the clone to the
--   indices matched by 'IndexSelection' (rendered comma-separated,
--   mirroring 'SnapshotCreateSettings').
-- * 'snapCloneMasterTimeout' — @master_timeout@ URI parameter,
--   rendered via 'timeUnitsSuffix' (e.g. @('TimeUnitSeconds', 30)@ ->
--   @30s@). 'Nothing' (the default) omits the parameter.
data SnapshotCloneSettings = SnapshotCloneSettings
  { snapCloneIndices :: Maybe IndexSelection,
    snapCloneMasterTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

snapshotCloneSettingsIndicesLens :: Lens' SnapshotCloneSettings (Maybe IndexSelection)
snapshotCloneSettingsIndicesLens =
  lens snapCloneIndices (\x y -> x {snapCloneIndices = y})

snapshotCloneSettingsMasterTimeoutLens :: Lens' SnapshotCloneSettings (Maybe (TimeUnits, Word32))
snapshotCloneSettingsMasterTimeoutLens =
  lens snapCloneMasterTimeout (\x y -> x {snapCloneMasterTimeout = y})

-- | Reasonable defaults for snapshot cloning:
--
-- * snapCloneIndices Nothing
-- * snapCloneMasterTimeout Nothing
defaultSnapshotCloneSettings :: SnapshotCloneSettings
defaultSnapshotCloneSettings =
  SnapshotCloneSettings
    { snapCloneIndices = Nothing,
      snapCloneMasterTimeout = Nothing
    }

-- ----------------------------------------------------------------------------
-- Snapshot status (GET /_snapshot/{repository}/{snapshot}/_status)
-- ----------------------------------------------------------------------------

-- | File count and total size for a snapshot, shard, or index. Appears in
-- 'SnapshotStats' under @incremental@, @total@, and @processed@.
data SnapshotFileCounts = SnapshotFileCounts
  { sfcFileCount :: Int,
    sfcSizeInBytes :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotFileCounts where
  parseJSON = withObject "SnapshotFileCounts" parse
    where
      parse o =
        SnapshotFileCounts
          <$> o
            .: "file_count"
          <*> o
            .: "size_in_bytes"

snapshotFileCountsFileCountLens :: Lens' SnapshotFileCounts Int
snapshotFileCountsFileCountLens = lens sfcFileCount (\x y -> x {sfcFileCount = y})

snapshotFileCountsSizeInBytesLens :: Lens' SnapshotFileCounts Int
snapshotFileCountsSizeInBytesLens = lens sfcSizeInBytes (\x y -> x {sfcSizeInBytes = y})

-- | Counts of shards in each stage of the snapshot process. Present at
-- the snapshot, per-index, and (when summed) per-shard level.
data SnapshotShardStats = SnapshotShardStats
  { snapShardStatsInitializing :: Int,
    snapShardStatsStarted :: Int,
    snapShardStatsFinalizing :: Int,
    snapShardStatsDone :: Int,
    snapShardStatsFailed :: Int,
    snapShardStatsTotal :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotShardStats where
  parseJSON = withObject "SnapshotShardStats" parse
    where
      parse o =
        SnapshotShardStats
          <$> o
            .: "initializing"
          <*> o
            .: "started"
          <*> o
            .: "finalizing"
          <*> o
            .: "done"
          <*> o
            .: "failed"
          <*> o
            .: "total"

snapshotShardStatsInitializingLens :: Lens' SnapshotShardStats Int
snapshotShardStatsInitializingLens = lens snapShardStatsInitializing (\x y -> x {snapShardStatsInitializing = y})

snapshotShardStatsStartedLens :: Lens' SnapshotShardStats Int
snapshotShardStatsStartedLens = lens snapShardStatsStarted (\x y -> x {snapShardStatsStarted = y})

snapshotShardStatsFinalizingLens :: Lens' SnapshotShardStats Int
snapshotShardStatsFinalizingLens = lens snapShardStatsFinalizing (\x y -> x {snapShardStatsFinalizing = y})

snapshotShardStatsDoneLens :: Lens' SnapshotShardStats Int
snapshotShardStatsDoneLens = lens snapShardStatsDone (\x y -> x {snapShardStatsDone = y})

snapshotShardStatsFailedLens :: Lens' SnapshotShardStats Int
snapshotShardStatsFailedLens = lens snapShardStatsFailed (\x y -> x {snapShardStatsFailed = y})

snapshotShardStatsTotalLens :: Lens' SnapshotShardStats Int
snapshotShardStatsTotalLens = lens snapShardStatsTotal (\x y -> x {snapShardStatsTotal = y})

-- | File/size bookkeeping for a snapshot, index, or shard. @processed@
-- is only present while the snapshot is running.
data SnapshotStats = SnapshotStats
  { ssStatsIncremental :: Maybe SnapshotFileCounts,
    ssStatsTotal :: Maybe SnapshotFileCounts,
    ssStatsProcessed :: Maybe SnapshotFileCounts,
    ssStatsStartTime :: Maybe UTCTime,
    ssStatsTime :: Maybe NominalDiffTime
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotStats where
  parseJSON = withObject "SnapshotStats" parse
    where
      parse o =
        SnapshotStats
          <$> o
            .:? "incremental"
          <*> o
            .:? "total"
          <*> o
            .:? "processed"
          <*> (fmap posixMS <$> o .:? "start_time_in_millis")
          <*> (fmap unMS <$> o .:? "time_in_millis")

snapshotStatsIncrementalLens :: Lens' SnapshotStats (Maybe SnapshotFileCounts)
snapshotStatsIncrementalLens = lens ssStatsIncremental (\x y -> x {ssStatsIncremental = y})

snapshotStatsTotalLens :: Lens' SnapshotStats (Maybe SnapshotFileCounts)
snapshotStatsTotalLens = lens ssStatsTotal (\x y -> x {ssStatsTotal = y})

snapshotStatsProcessedLens :: Lens' SnapshotStats (Maybe SnapshotFileCounts)
snapshotStatsProcessedLens = lens ssStatsProcessed (\x y -> x {ssStatsProcessed = y})

snapshotStatsStartTimeLens :: Lens' SnapshotStats (Maybe UTCTime)
snapshotStatsStartTimeLens = lens ssStatsStartTime (\x y -> x {ssStatsStartTime = y})

snapshotStatsTimeLens :: Lens' SnapshotStats (Maybe NominalDiffTime)
snapshotStatsTimeLens = lens ssStatsTime (\x y -> x {ssStatsTime = y})

-- | Stage of an individual shard snapshot. Reported in
-- 'SnapshotShardStatus'. Note that the failed-stage token is @FAILURE@,
-- which differs from the top-level 'SnapshotState' (where the failed
-- state is @FAILED@).
data SnapshotShardStage
  = ShardSnapshotDone
  | ShardSnapshotStarted
  | ShardSnapshotInit
  | ShardSnapshotFinalize
  | ShardSnapshotFailure
  deriving stock (Eq, Show)

instance FromJSON SnapshotShardStage where
  parseJSON = withText "SnapshotShardStage" parse
    where
      parse "DONE" = return ShardSnapshotDone
      parse "STARTED" = return ShardSnapshotStarted
      parse "INIT" = return ShardSnapshotInit
      parse "FINALIZE" = return ShardSnapshotFinalize
      parse "FAILURE" = return ShardSnapshotFailure
      parse t = fail ("Invalid snapshot shard stage " <> T.unpack t)

-- | Per-shard status inside 'SnapshotIndexStatus'. @snapShardStatusNode@
-- is the node ID running the shard snapshot; @snapShardStatusReason@ is
-- set when the shard failed; @snapShardStatusDescription@ is set when
-- the shard's stats are missing (typically because the node left the
-- cluster mid-snapshot).
data SnapshotShardStatus = SnapshotShardStatus
  { snapShardStatusStage :: SnapshotShardStage,
    snapShardStatusStats :: Maybe SnapshotStats,
    snapShardStatusNode :: Maybe FullNodeId,
    snapShardStatusReason :: Maybe Text,
    snapShardStatusDescription :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotShardStatus where
  parseJSON = withObject "SnapshotShardStatus" parse
    where
      parse o =
        SnapshotShardStatus
          <$> o
            .: "stage"
          <*> o
            .:? "stats"
          <*> (fmap FullNodeId <$> o .:? "node")
          <*> o
            .:? "reason"
          <*> o
            .:? "description"

snapshotShardStatusStageLens :: Lens' SnapshotShardStatus SnapshotShardStage
snapshotShardStatusStageLens = lens snapShardStatusStage (\x y -> x {snapShardStatusStage = y})

snapshotShardStatusStatsLens :: Lens' SnapshotShardStatus (Maybe SnapshotStats)
snapshotShardStatusStatsLens = lens snapShardStatusStats (\x y -> x {snapShardStatusStats = y})

snapshotShardStatusNodeLens :: Lens' SnapshotShardStatus (Maybe FullNodeId)
snapshotShardStatusNodeLens = lens snapShardStatusNode (\x y -> x {snapShardStatusNode = y})

snapshotShardStatusReasonLens :: Lens' SnapshotShardStatus (Maybe Text)
snapshotShardStatusReasonLens = lens snapShardStatusReason (\x y -> x {snapShardStatusReason = y})

snapshotShardStatusDescriptionLens :: Lens' SnapshotShardStatus (Maybe Text)
snapshotShardStatusDescriptionLens = lens snapShardStatusDescription (\x y -> x {snapShardStatusDescription = y})

-- | Per-index status inside 'SnapshotStatus'. @sisShards@ is keyed by
-- shard ID (an unparsed 'Text' since ES encodes shard numbers as JSON
-- object keys).
data SnapshotIndexStatus = SnapshotIndexStatus
  { sisShardStats :: SnapshotShardStats,
    sisStats :: Maybe SnapshotStats,
    sisShards :: HM.HashMap Text SnapshotShardStatus
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotIndexStatus where
  parseJSON = withObject "SnapshotIndexStatus" parse
    where
      parse o =
        SnapshotIndexStatus
          <$> o
            .: "shards_stats"
          <*> o
            .:? "stats"
          <*> o
            .:? "shards"
            .!= mempty

snapshotIndexStatusShardStatsLens :: Lens' SnapshotIndexStatus SnapshotShardStats
snapshotIndexStatusShardStatsLens = lens sisShardStats (\x y -> x {sisShardStats = y})

snapshotIndexStatusStatsLens :: Lens' SnapshotIndexStatus (Maybe SnapshotStats)
snapshotIndexStatusStatsLens = lens sisStats (\x y -> x {sisStats = y})

snapshotIndexStatusShardsLens :: Lens' SnapshotIndexStatus (HM.HashMap Text SnapshotShardStatus)
snapshotIndexStatusShardsLens = lens sisShards (\x y -> x {sisShards = y})

-- | Detailed status of a snapshot as returned by
-- @GET /_snapshot/{repository}/{snapshot}/_status@. Carries shard-level
-- progress (files snapshotted, sizes, stages) needed to monitor
-- non-blocking snapshot workflows. Has some overlap with 'SnapshotInfo'
-- but the @/_status@ endpoint is the canonical source for in-flight
-- snapshots.
data SnapshotStatus = SnapshotStatus
  { snapshotStatusSnapshot :: SnapshotName,
    snapshotStatusRepository :: SnapshotRepoName,
    snapshotStatusUuid :: Text,
    snapshotStatusState :: SnapshotState,
    snapshotStatusIncludeGlobalState :: Bool,
    snapshotStatusShardsStats :: SnapshotShardStats,
    snapshotStatusStats :: Maybe SnapshotStats,
    snapshotStatusIndices :: HM.HashMap Text SnapshotIndexStatus
  }
  deriving stock (Eq, Show)

instance FromJSON SnapshotStatus where
  parseJSON = withObject "SnapshotStatus" parse
    where
      parse o =
        SnapshotStatus
          <$> o
            .: "snapshot"
          <*> o
            .: "repository"
          <*> o
            .: "uuid"
          <*> o
            .: "state"
          <*> o
            .:? "include_global_state"
            .!= False
          <*> o
            .: "shards_stats"
          <*> o
            .:? "stats"
          <*> o
            .:? "indices"
            .!= mempty

snapshotStatusSnapshotLens :: Lens' SnapshotStatus SnapshotName
snapshotStatusSnapshotLens = lens snapshotStatusSnapshot (\x y -> x {snapshotStatusSnapshot = y})

snapshotStatusRepositoryLens :: Lens' SnapshotStatus SnapshotRepoName
snapshotStatusRepositoryLens = lens snapshotStatusRepository (\x y -> x {snapshotStatusRepository = y})

snapshotStatusUuidLens :: Lens' SnapshotStatus Text
snapshotStatusUuidLens = lens snapshotStatusUuid (\x y -> x {snapshotStatusUuid = y})

snapshotStatusStateLens :: Lens' SnapshotStatus SnapshotState
snapshotStatusStateLens = lens snapshotStatusState (\x y -> x {snapshotStatusState = y})

snapshotStatusIncludeGlobalStateLens :: Lens' SnapshotStatus Bool
snapshotStatusIncludeGlobalStateLens =
  lens
    snapshotStatusIncludeGlobalState
    (\x y -> x {snapshotStatusIncludeGlobalState = y})

snapshotStatusShardsStatsLens :: Lens' SnapshotStatus SnapshotShardStats
snapshotStatusShardsStatsLens =
  lens
    snapshotStatusShardsStats
    (\x y -> x {snapshotStatusShardsStats = y})

snapshotStatusStatsLens :: Lens' SnapshotStatus (Maybe SnapshotStats)
snapshotStatusStatsLens = lens snapshotStatusStats (\x y -> x {snapshotStatusStats = y})

snapshotStatusIndicesLens :: Lens' SnapshotStatus (HM.HashMap Text SnapshotIndexStatus)
snapshotStatusIndicesLens = lens snapshotStatusIndices (\x y -> x {snapshotStatusIndices = y})
