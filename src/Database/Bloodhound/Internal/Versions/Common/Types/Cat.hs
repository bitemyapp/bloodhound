{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.Cat
-- Copyright : (C) 2014, 2018 Chris Allen
-- License : BSD-style (see the file LICENSE)
-- Maintainer : Chris Allen <cma@bitemyapp.com>
-- Stability : provisional
-- Portability : GHC
--
-- Types for the @_cat\/indices@ endpoint — both the URI parameters
-- accepted by @GET /_cat/indices@ (and the per-index @/<index>/_cat/indices@
-- form) and the structured row returned when @format=json@ is set.
--
-- The cat APIs are documented as \"human consumption\" endpoints, but
-- @format=json@ makes them machine-readable. ES renders every column
-- (including numerics) as a JSON string, e.g.
--
-- @
-- [{\"health\":\"green\",\"status\":\"open\",\"index\":\"logs\",\"uuid\":\"x\",\"pri\":\"1\",\"rep\":\"1\",\"docs.count\":\"42\",\"docs.deleted\":\"0\",\"store.size\":\"5kb\",\"pri.store.size\":\"5kb\"}]
-- @
--
-- The parsers below tolerate both string and native JSON scalars so
-- callers do not have to care which renderer the server picked.
module Database.Bloodhound.Internal.Versions.Common.Types.Cat
  ( -- * @_cat\/indices@ URI parameters
    CatIndicesOptions (..),
    defaultCatIndicesOptions,
    catIndicesOptionsParams,

    -- ** Parameter renderers
    catBytesSizeText,
    catHealthFilterText,
    catIndicesColumnText,
    catSortSpecText,

    -- ** Optics
    catoBytesLens,
    catoColumnsLens,
    catoExpandWildcardsLens,
    catoHealthLens,
    catoHelpLens,
    catoIncludeUnloadedSegmentsLens,
    catoLocalLens,
    catoMasterTimeoutLens,
    catoPriLens,
    catoSortLens,
    catoVerboseLens,

    -- ** @_cat\/indices@ URI parameter types
    CatBytesSize (..),
    CatHealthFilter (..),
    CatIndicesColumn (..),
    CatSortSpec (..),
    CatSortDirection (..),

    -- * @_cat\/indices@ response row
    CatIndicesRow (..),
    CatIndexHealth (..),
    CatIndexStatus (..),
    catIndexHealthText,
    catIndexStatusText,
    catSizeInBytes,

    -- ** Optics
    cirDatasetLens,
    cirDocsCountLens,
    cirDocsDeletedLens,
    cirHealthLens,
    cirIndexLens,
    cirOtherLens,
    cirPrimaryShardsLens,
    cirPrimaryStoreSizeLens,
    cirReplicaCountLens,
    cirStatusLens,
    cirStoreSizeLens,
    cirUuidLens,

    -- * @_cat\/aliases@ URI parameters
    CatAliasesOptions (..),
    defaultCatAliasesOptions,
    catAliasesOptionsParams,

    -- ** Parameter renderers
    catAliasesColumnText,
    catAliasesSortSpecText,

    -- ** Optics
    caaColumnsLens,
    caaExpandWildcardsLens,
    caaHelpLens,
    caaLocalLens,
    caaMasterTimeoutLens,
    caaSortLens,
    caaVerboseLens,

    -- ** @_cat\/aliases@ URI parameter types
    CatAliasesColumn (..),
    CatAliasesSortSpec (..),

    -- * @_cat\/aliases@ response row
    CatAliasesRow (..),
    catAliasesIsWriteIndexFromText,
    catAliasesIsWriteIndexToText,

    -- ** Optics
    carAliasLens,
    carFilterLens,
    carIndexLens,
    carIsWriteIndexLens,
    carOtherLens,
    carRoutingIndexLens,
    carRoutingSearchLens,

    -- * @_cat\/allocation@ URI parameters
    CatAllocationOptions (..),
    defaultCatAllocationOptions,
    catAllocationOptionsParams,

    -- ** Parameter renderers
    catAllocationColumnText,
    catAllocationSortSpecText,

    -- ** Optics
    caloBytesLens,
    caloColumnsLens,
    caloExpandWildcardsLens,
    caloHelpLens,
    caloLocalLens,
    caloMasterTimeoutLens,
    caloSortLens,
    caloVerboseLens,

    -- ** @_cat\/allocation@ URI parameter types
    CatAllocationColumn (..),
    CatAllocationSortSpec (..),

    -- * @_cat\/allocation@ response row
    CatAllocationRow (..),
    CatShardsUndesired (..),
    catShardsUndesiredFromText,
    catShardsUndesiredToText,

    -- ** Optics
    calrDiskAvailLens,
    calrDiskIndicesLens,
    calrDiskIndicesForecastLens,
    calrDiskPercentLens,
    calrDiskTotalLens,
    calrDiskUsedLens,
    calrHostLens,
    calrIpLens,
    calrNodeLens,
    calrNodeRoleLens,
    calrOtherLens,
    calrShardsLens,
    calrShardsUndesiredLens,
    calrWriteLoadForecastLens,

    -- * @_cat\/fielddata@ URI parameters
    CatFielddataOptions (..),
    defaultCatFielddataOptions,
    catFielddataOptionsParams,

    -- ** Parameter renderers
    catFielddataColumnText,
    catFielddataSortSpecText,

    -- ** Optics
    cfdoBytesLens,
    cfdoColumnsLens,
    cfdoHelpLens,
    cfdoLocalLens,
    cfdoMasterTimeoutLens,
    cfdoSortLens,
    cfdoVerboseLens,

    -- ** @_cat\/fielddata@ URI parameter types
    CatFielddataColumn (..),
    CatFielddataSortSpec (..),

    -- * @_cat\/fielddata@ response row
    CatFielddataRow (..),

    -- ** Optics
    cfdrFieldLens,
    cfdrHostLens,
    cfdrIdLens,
    cfdrIpLens,
    cfdrNodeLens,
    cfdrOtherLens,
    cfdrSizeLens,

    -- * @_cat\/nodeattrs@ URI parameters
    CatNodeattrsOptions (..),
    defaultCatNodeattrsOptions,
    catNodeattrsOptionsParams,

    -- ** Parameter renderers
    catNodeattrsColumnText,
    catNodeattrsSortSpecText,

    -- ** Optics
    cnaoColumnsLens,
    cnaoHelpLens,
    cnaoLocalLens,
    cnaoMasterTimeoutLens,
    cnaoSortLens,
    cnaoVerboseLens,

    -- ** @_cat\/nodeattrs@ URI parameter types
    CatNodeattrsColumn (..),
    CatNodeattrsSortSpec (..),

    -- * @_cat\/nodeattrs@ response row
    CatNodeattrsRow (..),

    -- ** Optics
    cnarAttrLens,
    cnarHostLens,
    cnarIdLens,
    cnarIpLens,
    cnarNodeLens,
    cnarOtherLens,
    cnarPidLens,
    cnarPortLens,
    cnarValueLens,

    -- * @_cat\/repositories@ URI parameters
    CatRepositoriesOptions (..),
    defaultCatRepositoriesOptions,
    catRepositoriesOptionsParams,

    -- ** Parameter renderers
    catRepositoriesColumnText,
    catRepositoriesSortSpecText,

    -- ** Optics
    creoColumnsLens,
    creoHelpLens,
    creoLocalLens,
    creoMasterTimeoutLens,
    creoSortLens,
    creoVerboseLens,

    -- ** @_cat\/repositories@ URI parameter types
    CatRepositoriesColumn (..),
    CatRepositoriesSortSpec (..),

    -- * @_cat\/repositories@ response row
    CatRepositoriesRow (..),

    -- ** Optics
    crrIdLens,
    crrOtherLens,
    crrTypeLens,

    -- * @_cat\/shards@ URI parameters
    CatShardsOptions (..),
    defaultCatShardsOptions,
    catShardsOptionsParams,

    -- ** Parameter renderers
    catShardsColumnText,
    catShardsSortSpecText,

    -- ** Optics
    cshoBytesLens,
    cshoColumnsLens,
    cshoHelpLens,
    cshoLocalLens,
    cshoMasterTimeoutLens,
    cshoSortLens,
    cshoTimeLens,
    cshoVerboseLens,

    -- ** @_cat\/shards@ URI parameter types
    CatShardsColumn (..),
    CatShardsSortSpec (..),

    -- * @_cat\/shards@ response row
    CatShardsRow (..),

    -- ** Optics
    csrDatasetLens,
    csrDocsLens,
    csrIndexLens,
    csrNodeLens,
    csrOtherLens,
    csrPrirepLens,
    csrShardLens,
    csrStateLens,
    csrStoreLens,

    -- * @_cat\/tasks@ URI parameters
    CatTasksOptions (..),
    defaultCatTasksOptions,
    catTasksOptionsParams,

    -- ** Parameter renderers
    catTasksColumnText,
    catTasksSortSpecText,

    -- ** Optics
    cttoActionsLens,
    cttoColumnsLens,
    cttoDetailedLens,
    cttoHelpLens,
    cttoLocalLens,
    cttoMasterTimeoutLens,
    cttoNodesLens,
    cttoParentTaskIdLens,
    cttoSortLens,
    cttoVerboseLens,

    -- ** @_cat\/tasks@ URI parameter types
    CatTasksColumn (..),
    CatTasksSortSpec (..),

    -- * @_cat\/tasks@ response row
    CatTasksRow (..),

    -- ** Optics
    ctrrActionLens,
    ctrrDescriptionLens,
    ctrrIdLens,
    ctrrIpLens,
    ctrrNodeLens,
    ctrrNodeIdLens,
    ctrrOtherLens,
    ctrrParentTaskIdLens,
    ctrrPortLens,
    ctrrRunningTimeLens,
    ctrrRunningTimeNsLens,
    ctrrStartTimeLens,
    ctrrTaskIdLens,
    ctrrTimestampLens,
    ctrrTypeLens,
    ctrrVersionLens,
    ctrrXOpaqueIdLens,

    -- * @_cat\/snapshots@ URI parameters
    CatSnapshotsOptions (..),
    defaultCatSnapshotsOptions,
    catSnapshotsOptionsParams,

    -- ** Parameter renderers
    catSnapshotsColumnText,
    catSnapshotsSortSpecText,

    -- ** Optics
    csnoColumnsLens,
    csnoHelpLens,
    csnoIgnoreUnavailableLens,
    csnoLocalLens,
    csnoMasterTimeoutLens,
    csnoSortLens,
    csnoVerboseLens,

    -- ** @_cat\/snapshots@ URI parameter types
    CatSnapshotsColumn (..),
    CatSnapshotsSortSpec (..),

    -- * @_cat\/snapshots@ response row
    CatSnapshotsRow (..),

    -- ** Optics
    csnrDurationLens,
    csnrEndEpochLens,
    csnrEndTimeLens,
    csnrFailedShardsLens,
    csnrIdLens,
    csnrIndicesLens,
    csnrOtherLens,
    csnrReasonLens,
    csnrRepositoryLens,
    csnrStartEpochLens,
    csnrStartTimeLens,
    csnrStatusLens,
    csnrSuccessfulShardsLens,
    csnrTotalShardsLens,

    -- * @_cat\/nodes@ URI parameters
    CatNodesOptions (..),
    defaultCatNodesOptions,
    catNodesOptionsParams,

    -- ** Parameter renderers
    catNodesColumnText,
    catNodesSortSpecText,

    -- ** Optics
    cnoBytesLens,
    cnoColumnsLens,
    cnoHelpLens,
    cnoLocalLens,
    cnoMasterTimeoutLens,
    cnoSortLens,
    cnoTimeLens,
    cnoVerboseLens,

    -- ** @_cat\/nodes@ URI parameter types
    CatNodesColumn (..),
    CatNodesSortSpec (..),

    -- * @_cat\/nodes@ response row
    CatNodesRow (..),
    CatNodesMaster (..),
    catNodesMasterFromText,
    catNodesMasterToText,

    -- ** Optics
    cnrCpuLens,
    cnrDiskAvailLens,
    cnrDiskTotalLens,
    cnrDiskUsedLens,
    cnrDiskUsedPercentLens,
    cnrFileDescCurrentLens,
    cnrFileDescMaxLens,
    cnrFileDescPercentLens,
    cnrHeapCurrentLens,
    cnrHeapMaxLens,
    cnrHeapPercentLens,
    cnrHostLens,
    cnrIdLens,
    cnrIpLens,
    cnrLoad15mLens,
    cnrLoad1mLens,
    cnrLoad5mLens,
    cnrMasterLens,
    cnrNameLens,
    cnrNodeRoleLens,
    cnrOtherLens,
    cnrPidLens,
    cnrPortLens,
    cnrRamCurrentLens,
    cnrRamMaxLens,
    cnrRamPercentLens,

    -- * @_cat\/count@ URI parameters
    CatCountOptions (..),
    defaultCatCountOptions,
    catCountOptionsParams,

    -- ** Parameter renderers
    catCountColumnText,

    -- ** Optics
    ccoColumnsLens,
    ccoHelpLens,
    ccoLocalLens,
    ccoMasterTimeoutLens,
    ccoVerboseLens,

    -- ** @_cat\/count@ URI parameter types
    CatCountColumn (..),

    -- * @_cat\/count@ response row
    CatCountRow (..),

    -- ** Optics
    ccrCountLens,
    ccrEpochLens,
    ccrOtherLens,
    ccrTimestampLens,

    -- * @_cat\/master@ URI parameters
    CatMasterOptions (..),
    defaultCatMasterOptions,
    catMasterOptionsParams,

    -- ** Parameter renderers
    catMasterColumnText,

    -- ** Optics
    cmoColumnsLens,
    cmoHelpLens,
    cmoLocalLens,
    cmoMasterTimeoutLens,
    cmoVerboseLens,

    -- ** @_cat\/master@ URI parameter types
    CatMasterColumn (..),

    -- * @_cat\/master@ response row
    CatMasterRow (..),

    -- ** Optics
    cmrHostLens,
    cmrIdLens,
    cmrIpLens,
    cmrNodeLens,
    cmrOtherLens,

    -- * @_cat\/health@ URI parameters
    CatHealthOptions (..),
    defaultCatHealthOptions,
    catHealthOptionsParams,

    -- ** Parameter renderers
    catHealthColumnText,
    catHealthStatusFromText,
    catHealthStatusText,

    -- ** Optics
    chtoColumnsLens,
    chtoHelpLens,
    chtoLocalLens,
    chtoMasterTimeoutLens,
    chtoTsLens,
    chtoVerboseLens,

    -- ** @_cat\/health@ URI parameter types
    CatHealthColumn (..),
    CatHealthStatus (..),

    -- * @_cat\/health@ response row
    CatHealthRow (..),

    -- ** Optics
    chrActiveShardsPercentLens,
    chrClusterLens,
    chrEpochLens,
    chrInitLens,
    chrMaxTaskWaitTimeLens,
    chrNodeDataLens,
    chrNodeTotalLens,
    chrOtherLens,
    chrPendingTasksLens,
    chrPriLens,
    chrReloLens,
    chrShardsLens,
    chrStatusLens,
    chrTimestampLens,
    chrUnassignLens,

    -- * @_cat\/pending_tasks@ URI parameters
    CatPendingTasksOptions (..),
    defaultCatPendingTasksOptions,
    catPendingTasksOptionsParams,

    -- ** Parameter renderers
    catPendingTasksColumnText,

    -- ** Optics
    cptoColumnsLens,
    cptoHelpLens,
    cptoLocalLens,
    cptoMasterTimeoutLens,
    cptoVerboseLens,

    -- ** @_cat\/pending_tasks@ URI parameter types
    CatPendingTasksColumn (..),

    -- * @_cat\/pending_tasks@ response row
    CatPendingTasksRow (..),

    -- ** Optics
    cptrInsertOrderLens,
    cptrOtherLens,
    cptrPriorityLens,
    cptrSourceLens,
    cptrTimeInQueueLens,

    -- * @_cat\/plugins@ URI parameters
    CatPluginsOptions (..),
    defaultCatPluginsOptions,
    catPluginsOptionsParams,

    -- ** Parameter renderers
    catPluginsColumnText,

    -- ** Optics
    cpoColumnsLens,
    cpoHelpLens,
    cpoLocalLens,
    cpoMasterTimeoutLens,
    cpoVerboseLens,

    -- ** @_cat\/plugins@ URI parameter types
    CatPluginsColumn (..),

    -- * @_cat\/plugins@ response row
    CatPluginsRow (..),

    -- ** Optics
    cprComponentLens,
    cprDescriptionLens,
    cprIdLens,
    cprNameLens,
    cprOtherLens,
    cprTypeLens,
    cprVersionLens,

    -- * @_cat\/templates@ URI parameters
    CatTemplatesOptions (..),
    defaultCatTemplatesOptions,
    catTemplatesOptionsParams,

    -- ** Parameter renderers
    catTemplatesColumnText,

    -- ** Optics
    ctmoColumnsLens,
    ctmoHelpLens,
    ctmoLocalLens,
    ctmoMasterTimeoutLens,
    ctmoVerboseLens,

    -- ** @_cat\/templates@ URI parameter types
    CatTemplatesColumn (..),

    -- * @_cat\/templates@ response row
    CatTemplatesRow (..),

    -- ** Optics
    ctprComposedOfLens,
    ctprIndexPatternsLens,
    ctprNameLens,
    ctprOrderLens,
    ctprOtherLens,
    ctprVersionLens,

    -- * @_cat\/thread_pool@ URI parameters
    CatThreadPoolOptions (..),
    defaultCatThreadPoolOptions,
    catThreadPoolOptionsParams,

    -- ** Parameter renderers
    catThreadPoolColumnText,

    -- ** Optics
    ctpoColumnsLens,
    ctpoHelpLens,
    ctpoLocalLens,
    ctpoMasterTimeoutLens,
    ctpoVerboseLens,

    -- ** @_cat\/thread_pool@ URI parameter types
    CatThreadPoolColumn (..),

    -- * @_cat\/thread_pool@ response row
    CatThreadPoolRow (..),

    -- ** Optics
    ctprlActiveLens,
    ctprlCompletedLens,
    ctprlCoreLens,
    ctprlEphemeralNodeIdLens,
    ctprlHostLens,
    ctprlIpLens,
    ctprlKeepAliveLens,
    ctprlLargestLens,
    ctprlMaxLens,
    ctprlNameLens,
    ctprlNodeIdLens,
    ctprlNodeNameLens,
    ctprlOtherLens,
    ctprlPidLens,
    ctprlPoolSizeLens,
    ctprlPortLens,
    ctprlQueueLens,
    ctprlQueueSizeLens,
    ctprlRejectedLens,
    ctprlSizeLens,
    ctprlTypeLens,

    -- * @_cat\/segments@ URI parameters
    CatSegmentsOptions (..),
    defaultCatSegmentsOptions,
    catSegmentsOptionsParams,

    -- ** Parameter renderers
    catSegmentsColumnText,
    catSegmentsSortSpecText,

    -- ** Optics
    csgoBytesLens,
    csgoColumnsLens,
    csgoHelpLens,
    csgoLocalLens,
    csgoMasterTimeoutLens,
    csgoSortLens,
    csgoVerboseLens,

    -- ** @_cat\/segments@ URI parameter types
    CatSegmentsColumn (..),
    CatSegmentsSortSpec (..),

    -- * @_cat\/segments@ response row
    CatSegmentsRow (..),

    -- ** Optics
    cserCommittedLens,
    cserCompoundLens,
    cserDocsCountLens,
    cserDocsDeletedLens,
    cserGenerationLens,
    cserIdLens,
    cserIndexLens,
    cserIpLens,
    cserOtherLens,
    cserPrirepLens,
    cserSearchableLens,
    cserSegmentLens,
    cserShardLens,
    cserSizeLens,
    cserSizeMemoryLens,
    cserVersionLens,

    -- * @_cat\/recovery@ URI parameters
    CatRecoveryOptions (..),
    defaultCatRecoveryOptions,
    catRecoveryOptionsParams,

    -- ** Parameter renderers
    catRecoveryColumnText,
    catRecoverySortSpecText,

    -- ** Optics
    cryoActiveOnlyLens,
    cryoBytesLens,
    cryoColumnsLens,
    cryoDetailedLens,
    cryoHelpLens,
    cryoLocalLens,
    cryoMasterTimeoutLens,
    cryoSortLens,
    cryoVerboseLens,

    -- ** @_cat\/recovery@ URI parameter types
    CatRecoveryColumn (..),
    CatRecoverySortSpec (..),

    -- * @_cat\/recovery@ response row
    CatRecoveryRow (..),

    -- ** Optics
    cryrBytesLens,
    cryrBytesPercentLens,
    cryrBytesRecoveredLens,
    cryrBytesTotalLens,
    cryrFilesLens,
    cryrFilesPercentLens,
    cryrFilesRecoveredLens,
    cryrFilesTotalLens,
    cryrIndexLens,
    cryrOtherLens,
    cryrRepositoryLens,
    cryrShardLens,
    cryrSnapshotLens,
    cryrSourceHostLens,
    cryrSourceNodeLens,
    cryrStageLens,
    cryrStartTimeLens,
    cryrStartTimeMillisLens,
    cryrStopTimeLens,
    cryrStopTimeMillisLens,
    cryrTargetHostLens,
    cryrTargetNodeLens,
    cryrTimeLens,
    cryrTranslogOpsLens,
    cryrTranslogOpsPercentLens,
    cryrTranslogOpsRecoveredLens,
    cryrTypeLens,

    -- * @_cat\/component_templates@ URI parameters
    CatComponentTemplatesOptions (..),
    defaultCatComponentTemplatesOptions,
    catComponentTemplatesOptionsParams,

    -- ** Parameter renderers
    catComponentTemplatesColumnText,

    -- ** Optics
    cctoColumnsLens,
    cctoHelpLens,
    cctoLocalLens,
    cctoMasterTimeoutLens,
    cctoSortLens,
    cctoVerboseLens,

    -- ** @_cat\/component_templates@ URI parameter types
    CatComponentTemplatesColumn (..),

    -- * @_cat\/component_templates@ response row
    CatComponentTemplatesRow (..),

    -- ** Optics
    cctrAliasCountLens,
    cctrIncludedInLens,
    cctrMappingCountLens,
    cctrMetadataCountLens,
    cctrNameLens,
    cctrOtherLens,
    cctrSettingsCountLens,
    cctrVersionLens,

    -- * @_cat\/circuit_breaker@ URI parameters
    CatCircuitBreakersOptions (..),
    defaultCatCircuitBreakersOptions,
    catCircuitBreakersOptionsParams,

    -- ** Parameter renderers
    catCircuitBreakersColumnText,

    -- ** Optics
    ccboColumnsLens,
    ccboHelpLens,
    ccboLocalLens,
    ccboMasterTimeoutLens,
    ccboSortLens,
    ccboVerboseLens,

    -- ** @_cat\/circuit_breaker@ URI parameter types
    CatCircuitBreakersColumn (..),

    -- * @_cat\/circuit_breaker@ response row
    CatCircuitBreakersRow (..),

    -- ** Optics
    ccbrBreakerLens,
    ccbrEstimatedBytesLens,
    ccbrEstimatedLens,
    ccbrLimitBytesLens,
    ccbrLimitLens,
    ccbrNodeIdLens,
    ccbrNodeNameLens,
    ccbrOtherLens,
    ccbrOverheadLens,
    ccbrTrippedLens,

    -- * @_cat\/ml\/anomaly_detectors@ URI parameters
    CatMlJobsOptions (..),
    defaultCatMlJobsOptions,
    catMlJobsOptionsParams,

    -- ** Parameter renderers
    catMlJobsColumnText,

    -- ** Optics
    cmjoAllowNoMatchLens,
    cmjoColumnsLens,
    cmjoHelpLens,
    cmjoSortLens,
    cmjoVerboseLens,

    -- ** @_cat\/ml\/anomaly_detectors@ URI parameter types
    CatMlJobsColumn (..),

    -- * @_cat\/ml\/anomaly_detectors@ response row
    CatMlJobsRow (..),

    -- ** Optics
    cmjrAssignmentExplanationLens,
    cmjrBucketsCountLens,
    cmjrDataInputBytesLens,
    cmjrDataProcessedRecordsLens,
    cmjrFailureReasonLens,
    cmjrIdLens,
    cmjrModelBytesLens,
    cmjrModelMemoryLimitLens,
    cmjrModelMemoryStatusLens,
    cmjrNodeAddressLens,
    cmjrNodeEphemeralIdLens,
    cmjrNodeIdLens,
    cmjrNodeNameLens,
    cmjrOpenedTimeLens,
    cmjrOtherLens,
    cmjrStateLens,

    -- * @_cat\/ml\/data_frame\/analytics@ URI parameters
    CatMlDataFrameAnalyticsOptions (..),
    defaultCatMlDataFrameAnalyticsOptions,
    catMlDataFrameAnalyticsOptionsParams,

    -- ** Parameter renderers
    catMlDataFrameAnalyticsColumnText,

    -- ** Optics
    cmfaoAllowNoMatchLens,
    cmfaoColumnsLens,
    cmfaoHelpLens,
    cmfaoSortLens,
    cmfaoVerboseLens,

    -- ** @_cat\/ml\/data_frame\/analytics@ URI parameter types
    CatMlDataFrameAnalyticsColumn (..),

    -- * @_cat\/ml\/data_frame\/analytics@ response row
    CatMlDataFrameAnalyticsRow (..),

    -- ** Optics
    cmfaAssignmentExplanationLens,
    cmfaCreateTimeLens,
    cmfaDescriptionLens,
    cmfaDestIndexLens,
    cmfaFailureReasonLens,
    cmfaIdLens,
    cmfaModelMemoryLimitLens,
    cmfaNodeAddressLens,
    cmfaNodeEphemeralIdLens,
    cmfaNodeIdLens,
    cmfaNodeNameLens,
    cmfaOtherLens,
    cmfaProgressLens,
    cmfaSourceIndexLens,
    cmfaStateLens,
    cmfaTypeLens,
    cmfaVersionLens,

    -- * @_cat\/ml\/datafeeds@ URI parameters
    CatMlDatafeedsOptions (..),
    defaultCatMlDatafeedsOptions,
    catMlDatafeedsOptionsParams,

    -- ** Parameter renderers
    catMlDatafeedsColumnText,

    -- ** Optics
    cmdfoAllowNoMatchLens,
    cmdfoColumnsLens,
    cmdfoHelpLens,
    cmdfoSortLens,
    cmdfoVerboseLens,

    -- ** @_cat\/ml\/datafeeds@ URI parameter types
    CatMlDatafeedsColumn (..),

    -- * @_cat\/ml\/datafeeds@ response row
    CatMlDatafeedsRow (..),

    -- ** Optics
    cmdfAssignmentExplanationLens,
    cmdfBucketsCountLens,
    cmdfIdLens,
    cmdfNodeAddressLens,
    cmdfNodeEphemeralIdLens,
    cmdfNodeIdLens,
    cmdfNodeNameLens,
    cmdfOtherLens,
    cmdfSearchBucketAvgLens,
    cmdfSearchCountLens,
    cmdfSearchExpAvgHourLens,
    cmdfSearchTimeLens,
    cmdfStateLens,

    -- * @_cat\/ml\/trained_models@ URI parameters
    CatMlTrainedModelsOptions (..),
    defaultCatMlTrainedModelsOptions,
    catMlTrainedModelsOptionsParams,

    -- ** Parameter renderers
    catMlTrainedModelsColumnText,

    -- ** Optics
    cmtoAllowNoMatchLens,
    cmtoColumnsLens,
    cmtoFromLens,
    cmtoHelpLens,
    cmtoSizeLens,
    cmtoSortLens,
    cmtoVerboseLens,

    -- ** @_cat\/ml\/trained_models@ URI parameter types
    CatMlTrainedModelsColumn (..),

    -- * @_cat\/ml\/trained_models@ response row
    CatMlTrainedModelsRow (..),

    -- ** Optics
    ctmrCreateTimeLens,
    ctmrCreatedByLens,
    ctmrDataFrameAnalysisLens,
    ctmrDataFrameCreateTimeLens,
    ctmrDataFrameIdLens,
    ctmrDataFrameSourceIndexLens,
    ctmrDescriptionLens,
    ctmrHeapSizeLens,
    ctmrIdLens,
    ctmrIngestCountLens,
    ctmrIngestCurrentLens,
    ctmrIngestFailedLens,
    ctmrIngestPipelinesLens,
    ctmrIngestTimeLens,
    ctmrLicenseLens,
    ctmrOperationsLens,
    ctmrOtherLens,
    ctmrTypeLens,
    ctmrVersionLens,

    -- * @_cat\/transforms@ URI parameters
    CatTransformsOptions (..),
    defaultCatTransformsOptions,
    catTransformsOptionsParams,

    -- ** Parameter renderers
    catTransformsColumnText,

    -- ** Optics
    ctxoAllowNoMatchLens,
    ctxoColumnsLens,
    ctxoFromLens,
    ctxoHelpLens,
    ctxoSizeLens,
    ctxoSortLens,
    ctxoVerboseLens,

    -- ** @_cat\/transforms@ URI parameter types
    CatTransformsColumn (..),

    -- * @_cat\/transforms@ response row
    CatTransformsRow (..),

    -- ** Optics
    ctxrChangesLastDetectionTimeLens,
    ctxrCheckpointDurationTimeExpAvgLens,
    ctxrCheckpointLens,
    ctxrCheckpointProgressLens,
    ctxrCreateTimeLens,
    ctxrDeleteTimeLens,
    ctxrDescriptionLens,
    ctxrDestIndexLens,
    ctxrDocsPerSecondLens,
    ctxrDocumentsDeletedLens,
    ctxrDocumentsIndexedLens,
    ctxrDocumentsProcessedLens,
    ctxrDocumentsProcessedExpAvgLens,
    ctxrFrequencyLens,
    ctxrIdLens,
    ctxrIndexedDocumentsExpAvgLens,
    ctxrIndexFailureLens,
    ctxrIndexTimeLens,
    ctxrIndexTotalLens,
    ctxrLastSearchTimeLens,
    ctxrMaxPageSearchSizeLens,
    ctxrOtherLens,
    ctxrPagesProcessedLens,
    ctxrPipelineLens,
    ctxrProcessingTimeLens,
    ctxrReasonLens,
    ctxrSearchFailureLens,
    ctxrSearchTimeLens,
    ctxrSearchTotalLens,
    ctxrSourceIndexLens,
    ctxrStateLens,
    ctxrTransformTypeLens,
    ctxrTriggerCountLens,
    ctxrVersionLens,
  )
where

import Data.Aeson
import Data.Aeson.Types (Parser, typeMismatch)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty, toList)
import Data.Maybe (catMaybes)
import Data.Scientific (floatingOrInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports (parseReadText, readMay, showText)
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
  ( IndexName,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
  ( FullNodeId,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.PendingTask
  ( PendingTaskPriority,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( Bytes (..),
    TimeUnits,
    timeUnitsSuffix,
  )
import Optics.Lens

-- | Byte-size unit accepted by the @bytes@ query parameter of the cat
-- APIs and appearing as the suffix of columns like @store.size@. Both
-- base-10 (@b@, @k@, @m@, @g@, @t@, @p@) and base-2 (@kb@, @mb@, @gb@,
-- @tb@, @pb@) forms are accepted. The choice only affects how the
-- server /renders/ sizes; it does not affect the underlying byte count.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat.html#cat-bytes>
-- and <https://docs.opensearch.org/latest/api-reference/cat/index/>.
data CatBytesSize
  = CatBytesBytes
  | CatBytesK
  | CatBytesKb
  | CatBytesM
  | CatBytesMb
  | CatBytesG
  | CatBytesGb
  | CatBytesT
  | CatBytesTb
  | CatBytesP
  | CatBytesPb
  deriving stock (Eq, Show)

-- | Wire string for the @bytes@ URI parameter. Single source of truth
-- used by both 'catIndicesOptionsParams' and the response parser.
catBytesSizeText :: CatBytesSize -> Text
catBytesSizeText CatBytesBytes = "b"
catBytesSizeText CatBytesK = "k"
catBytesSizeText CatBytesKb = "kb"
catBytesSizeText CatBytesM = "m"
catBytesSizeText CatBytesMb = "mb"
catBytesSizeText CatBytesG = "g"
catBytesSizeText CatBytesGb = "gb"
catBytesSizeText CatBytesT = "t"
catBytesSizeText CatBytesTb = "tb"
catBytesSizeText CatBytesP = "p"
catBytesSizeText CatBytesPb = "pb"

-- | Parse a 'CatBytesSize' from the unit suffix of a cat size string
-- (e.g. @"kb"@ pulled out of @"5kb"@). The empty suffix and @"b"@ both
-- map to 'CatBytesBytes' — cat emits a bare number when @bytes=b@ is
-- requested, or the @b@ suffix when the humanised form happens to land
-- on whole bytes.
catBytesSizeFromSuffix :: Text -> Maybe CatBytesSize
catBytesSizeFromSuffix "" = Just CatBytesBytes
catBytesSizeFromSuffix "b" = Just CatBytesBytes
catBytesSizeFromSuffix "k" = Just CatBytesK
catBytesSizeFromSuffix "kb" = Just CatBytesKb
catBytesSizeFromSuffix "m" = Just CatBytesM
catBytesSizeFromSuffix "mb" = Just CatBytesMb
catBytesSizeFromSuffix "g" = Just CatBytesG
catBytesSizeFromSuffix "gb" = Just CatBytesGb
catBytesSizeFromSuffix "t" = Just CatBytesT
catBytesSizeFromSuffix "tb" = Just CatBytesTb
catBytesSizeFromSuffix "p" = Just CatBytesP
catBytesSizeFromSuffix "pb" = Just CatBytesPb
catBytesSizeFromSuffix _ = Nothing

-- | The @health@ URI parameter of @_cat\/indices@ restricts the result
-- set to indices with the matching health bucket.
data CatHealthFilter
  = CatHealthFilterGreen
  | CatHealthFilterYellow
  | CatHealthFilterRed
  deriving stock (Eq, Show)

catHealthFilterText :: CatHealthFilter -> Text
catHealthFilterText CatHealthFilterGreen = "green"
catHealthFilterText CatHealthFilterYellow = "yellow"
catHealthFilterText CatHealthFilterRed = "red"

-- | Per-index @health@ column of @_cat\/indices@. Distinct from
-- 'CatHealthFilter' to keep the response and request types
-- independently evolvable.
--
-- Mirrors 'Database.Bloodhound.Internal.Versions.Common.Types.Cluster.ClusterHealthStatus':
-- an unknown value (e.g. a future bucket the server starts emitting)
-- fails the whole row's parser rather than being silently dropped.
data CatIndexHealth
  = CatIndexHealthGreen
  | CatIndexHealthYellow
  | CatIndexHealthRed
  deriving stock (Eq, Show)

catIndexHealthText :: CatIndexHealth -> Text
catIndexHealthText CatIndexHealthGreen = "green"
catIndexHealthText CatIndexHealthYellow = "yellow"
catIndexHealthText CatIndexHealthRed = "red"

catIndexHealthFromText :: Text -> Maybe CatIndexHealth
catIndexHealthFromText "green" = Just CatIndexHealthGreen
catIndexHealthFromText "yellow" = Just CatIndexHealthYellow
catIndexHealthFromText "red" = Just CatIndexHealthRed
catIndexHealthFromText _ = Nothing

-- | Per-index @status@ column of @_cat\/indices@. ES only documents
-- @open@ and @closed@, but newer versions emit other states for hidden
-- flavors; those are preserved verbatim via 'CatIndexStatusOther'.
data CatIndexStatus
  = CatIndexStatusOpen
  | CatIndexStatusClosed
  | CatIndexStatusOther Text
  deriving stock (Eq, Show)

catIndexStatusText :: CatIndexStatus -> Text
catIndexStatusText CatIndexStatusOpen = "open"
catIndexStatusText CatIndexStatusClosed = "closed"
catIndexStatusText (CatIndexStatusOther t) = t

catIndexStatusFromText :: Text -> Maybe CatIndexStatus
catIndexStatusFromText "open" = Just CatIndexStatusOpen
catIndexStatusFromText "closed" = Just CatIndexStatusClosed
catIndexStatusFromText t = Just (CatIndexStatusOther t)

-- | A column accepted by the @h@ (header) URI parameter of the cat
-- endpoints. Every documented @_cat\/indices@ column is enumerated;
-- anything else is captured verbatim by 'CatIndicesColumnOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-indices.html>
data CatIndicesColumn
  = CatColHealth
  | CatColStatus
  | CatColIndex
  | CatColUuid
  | CatColPri
  | CatColRep
  | CatColDocsCount
  | CatColDocsDeleted
  | CatColStoreSize
  | CatColPriStoreSize
  | CatColDataset
  | CatColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatIndicesColumn'. Used by 'catIndicesOptionsParams'
-- to render the @h@ parameter and by 'CatSortSpec' to render the @s@
-- parameter.
catIndicesColumnText :: CatIndicesColumn -> Text
catIndicesColumnText CatColHealth = "health"
catIndicesColumnText CatColStatus = "status"
catIndicesColumnText CatColIndex = "index"
catIndicesColumnText CatColUuid = "uuid"
catIndicesColumnText CatColPri = "pri"
catIndicesColumnText CatColRep = "rep"
catIndicesColumnText CatColDocsCount = "docs.count"
catIndicesColumnText CatColDocsDeleted = "docs.deleted"
catIndicesColumnText CatColStoreSize = "store.size"
catIndicesColumnText CatColPriStoreSize = "pri.store.size"
catIndicesColumnText CatColDataset = "dataset"
catIndicesColumnText (CatColOther t) = t

-- | Direction accepted by the @s@ (sort) URI parameter of the cat
-- endpoints.
data CatSortDirection
  = CatSortAsc
  | CatSortDesc
  deriving stock (Eq, Show)

catSortDirectionText :: CatSortDirection -> Text
catSortDirectionText CatSortAsc = "asc"
catSortDirectionText CatSortDesc = "desc"

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter.
-- ES accepts a bare column (server-default direction) or an explicit
-- column-direction pair.
data CatSortSpec = CatSortSpec
  { catSortSpecColumn :: CatIndicesColumn,
    catSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatSortSpec' as @\<column\>@ or @\<column\>:\<direction\>@.
catSortSpecText :: CatSortSpec -> Text
catSortSpecText (CatSortSpec col mDir) =
  case mDir of
    Nothing -> catIndicesColumnText col
    Just dir -> catIndicesColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/indices@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-indices.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-indices/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatIndicesOptions' to
-- reproduce the legacy behaviour (no parameters besides @format=json@).
--
-- Durations are modelled as a @(unit, magnitude)@ pair, matching the
-- @time-units@ grammar shared with
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Cluster.ClusterHealthOptions'.
data CatIndicesOptions = CatIndicesOptions
  { -- | Display byte sizes in the requested unit. Affects the rendering
    -- of @store.size@ / @pri.store.size@.
    catoBytes :: Maybe CatBytesSize,
    -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    catoColumns :: Maybe (NonEmpty CatIndicesColumn),
    -- | Wildcard expansion control, reused from
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards.ExpandWildcards'.
    catoExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | Filter the result set to indices matching the given health bucket.
    catoHealth :: Maybe CatHealthFilter,
    -- | Return the help table instead of data. Informational only.
    catoHelp :: Maybe Bool,
    -- | Include unloaded segments in the response (slower; the
    -- server-side default is @false@).
    catoIncludeUnloadedSegments :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    catoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    catoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Restrict the response to primary shards only.
    catoPri :: Maybe Bool,
    -- | Comma-separated sort specifiers (the @s@ parameter).
    catoSort :: Maybe (NonEmpty CatSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    catoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatIndicesOptions' with every parameter set to 'Nothing'. Combined
-- with @format=json@ always being added by 'catIndicesOptionsParams',
-- the resulting request is byte-identical (modulo the cleaner
-- @/_cat\/indices?format=json@ URL) to the legacy 'catIndices' call.
defaultCatIndicesOptions :: CatIndicesOptions
defaultCatIndicesOptions =
  CatIndicesOptions
    { catoBytes = Nothing,
      catoColumns = Nothing,
      catoExpandWildcards = Nothing,
      catoHealth = Nothing,
      catoHelp = Nothing,
      catoIncludeUnloadedSegments = Nothing,
      catoLocal = Nothing,
      catoMasterTimeout = Nothing,
      catoPri = Nothing,
      catoSort = Nothing,
      catoVerbose = Nothing
    }

catoBytesLens :: Lens' CatIndicesOptions (Maybe CatBytesSize)
catoBytesLens = lens catoBytes (\x y -> x {catoBytes = y})

catoColumnsLens :: Lens' CatIndicesOptions (Maybe (NonEmpty CatIndicesColumn))
catoColumnsLens = lens catoColumns (\x y -> x {catoColumns = y})

catoExpandWildcardsLens :: Lens' CatIndicesOptions (Maybe (NonEmpty ExpandWildcards))
catoExpandWildcardsLens = lens catoExpandWildcards (\x y -> x {catoExpandWildcards = y})

catoHealthLens :: Lens' CatIndicesOptions (Maybe CatHealthFilter)
catoHealthLens = lens catoHealth (\x y -> x {catoHealth = y})

catoHelpLens :: Lens' CatIndicesOptions (Maybe Bool)
catoHelpLens = lens catoHelp (\x y -> x {catoHelp = y})

catoIncludeUnloadedSegmentsLens :: Lens' CatIndicesOptions (Maybe Bool)
catoIncludeUnloadedSegmentsLens = lens catoIncludeUnloadedSegments (\x y -> x {catoIncludeUnloadedSegments = y})

catoLocalLens :: Lens' CatIndicesOptions (Maybe Bool)
catoLocalLens = lens catoLocal (\x y -> x {catoLocal = y})

catoMasterTimeoutLens :: Lens' CatIndicesOptions (Maybe (TimeUnits, Word32))
catoMasterTimeoutLens = lens catoMasterTimeout (\x y -> x {catoMasterTimeout = y})

catoPriLens :: Lens' CatIndicesOptions (Maybe Bool)
catoPriLens = lens catoPri (\x y -> x {catoPri = y})

catoSortLens :: Lens' CatIndicesOptions (Maybe (NonEmpty CatSortSpec))
catoSortLens = lens catoSort (\x y -> x {catoSort = y})

catoVerboseLens :: Lens' CatIndicesOptions (Maybe Bool)
catoVerboseLens = lens catoVerbose (\x y -> x {catoVerbose = y})

-- | Render 'CatIndicesOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatIndicesOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catIndicesOptionsParams :: CatIndicesOptions -> [(Text, Maybe Text)]
catIndicesOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("bytes",) . Just . catBytesSizeText <$> catoBytes opts,
        ("h",) . Just . renderColumns <$> catoColumns opts,
        ("expand_wildcards",) . Just . renderExpandWildcards <$> catoExpandWildcards opts,
        ("health",) . Just . catHealthFilterText <$> catoHealth opts,
        ("help",) . Just . boolQP <$> catoHelp opts,
        ("include_unloaded_segments",) . Just . boolQP <$> catoIncludeUnloadedSegments opts,
        ("local",) . Just . boolQP <$> catoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> catoMasterTimeout opts,
        ("pri",) . Just . boolQP <$> catoPri opts,
        ("s",) . Just . renderSort <$> catoSort opts,
        ("v",) . Just . boolQP <$> catoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catIndicesColumnText . toList
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderSort = T.intercalate "," . map catSortSpecText . toList

-- | Structured row of @GET /_cat\/indices?format=json@. Every default
-- column documented by ES is typed; anything the server adds in future
-- (or that surfaces under non-default options) is preserved verbatim in
-- 'cirOther'.
--
-- All fields except 'cirIndex' are 'Maybe' because:
--
-- * the @h@ URI parameter lets the caller request a strict subset of
--   columns;
-- * ES omits some columns (notably @health@, @dataset@) on versions or
--   index flavors that don't track them.
data CatIndicesRow = CatIndicesRow
  { cirHealth :: Maybe CatIndexHealth,
    cirStatus :: Maybe CatIndexStatus,
    cirIndex :: IndexName,
    cirUuid :: Maybe Text,
    cirPrimaryShards :: Maybe Word32,
    cirReplicaCount :: Maybe Word32,
    cirDocsCount :: Maybe Int64,
    cirDocsDeleted :: Maybe Int64,
    -- | The @store.size@ column parsed into a magnitude\/unit pair. The
    -- magnitude is the integer part of what the server emits (cat
    -- normally returns whole numbers, but fractional values can appear
    -- when @bytes@ is not set and the humanised form rounds to e.g.
    -- @5.2kb@). The unit is the suffix; a bare number is reported as
    -- 'CatBytesBytes'.
    cirStoreSize :: Maybe (Bytes, CatBytesSize),
    cirPrimaryStoreSize :: Maybe (Bytes, CatBytesSize),
    -- | @dataset@ column — present for TSVS-backed data streams on
    -- ES 7.13+, absent on most indices.
    cirDataset :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors the @*Other@ pattern established by
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.ClusterStats.ClusterStatsIndices'.
    cirOther :: Value
  }
  deriving stock (Eq, Show)

cirHealthLens :: Lens' CatIndicesRow (Maybe CatIndexHealth)
cirHealthLens = lens cirHealth (\x y -> x {cirHealth = y})

cirStatusLens :: Lens' CatIndicesRow (Maybe CatIndexStatus)
cirStatusLens = lens cirStatus (\x y -> x {cirStatus = y})

cirIndexLens :: Lens' CatIndicesRow IndexName
cirIndexLens = lens cirIndex (\x y -> x {cirIndex = y})

cirUuidLens :: Lens' CatIndicesRow (Maybe Text)
cirUuidLens = lens cirUuid (\x y -> x {cirUuid = y})

cirPrimaryShardsLens :: Lens' CatIndicesRow (Maybe Word32)
cirPrimaryShardsLens = lens cirPrimaryShards (\x y -> x {cirPrimaryShards = y})

cirReplicaCountLens :: Lens' CatIndicesRow (Maybe Word32)
cirReplicaCountLens = lens cirReplicaCount (\x y -> x {cirReplicaCount = y})

cirDocsCountLens :: Lens' CatIndicesRow (Maybe Int64)
cirDocsCountLens = lens cirDocsCount (\x y -> x {cirDocsCount = y})

cirDocsDeletedLens :: Lens' CatIndicesRow (Maybe Int64)
cirDocsDeletedLens = lens cirDocsDeleted (\x y -> x {cirDocsDeleted = y})

cirStoreSizeLens :: Lens' CatIndicesRow (Maybe (Bytes, CatBytesSize))
cirStoreSizeLens = lens cirStoreSize (\x y -> x {cirStoreSize = y})

cirPrimaryStoreSizeLens :: Lens' CatIndicesRow (Maybe (Bytes, CatBytesSize))
cirPrimaryStoreSizeLens = lens cirPrimaryStoreSize (\x y -> x {cirPrimaryStoreSize = y})

cirDatasetLens :: Lens' CatIndicesRow (Maybe Text)
cirDatasetLens = lens cirDataset (\x y -> x {cirDataset = y})

cirOtherLens :: Lens' CatIndicesRow Value
cirOtherLens = lens cirOther (\x y -> x {cirOther = y})

instance FromJSON CatIndicesRow where
  parseJSON = withObject "CatIndicesRow" $ \o ->
    CatIndicesRow
      <$> (o .:? "health" >>= traverse parseHealth)
      <*> (o .:? "status" >>= traverse parseStatus)
      <*> o .: "index"
      <*> o .:? "uuid"
      <*> (o .:? "pri" >>= traverse parseWord32)
      <*> (o .:? "rep" >>= traverse parseWord32)
      <*> (o .:? "docs.count" >>= traverse parseInt64)
      <*> (o .:? "docs.deleted" >>= traverse parseInt64)
      <*> (o .:? "store.size" >>= traverse parseSize)
      <*> (o .:? "pri.store.size" >>= traverse parseSize)
      <*> o .:? "dataset"
      <*> pure (Object o)
    where
      parseHealth t = maybe (fail "invalid cat health") pure (catIndexHealthFromText t)
      parseStatus t = case catIndexStatusFromText t of
        Just s -> pure s
        Nothing -> fail ("invalid cat status: " <> T.unpack t)
      parseWord32 = parseAsString "Word32" parseReadText
      parseInt64 = parseAsString "Int64" parseReadText
      parseSize = parseAsString "store.size" parseCatSize

-- | Accept either a JSON string (the cat wire format — always used by
-- ES) or, defensively, a native JSON number (some OpenSearch builds
-- emit native numerics for some columns). The numeric path round-trips
-- through the supplied text parser: integer-valued 'Scientific's are
-- printed without a trailing @.0@ (so @42@ survives a round trip
-- through 'parseReadText' into 'Word32'\/'Int64'), while genuinely
-- fractional values keep their fractional text form.
parseAsString :: Text -> (Text -> Parser a) -> Value -> Parser a
parseAsString lbl f = go
  where
    go (String t) = f t
    go (Number n) = case floatingOrInteger n :: Either Double Integer of
      Right i -> f (showText i)
      Left d -> f (showText d)
    go v = typeMismatch (T.unpack lbl) v

-- | Accept either a JSON string (@\"true\"@\/@\"false\"@, the cat wire
-- format) or, defensively, a native JSON 'Bool'. Used by cat endpoints
-- whose columns include boolean flags (e.g. @_cat\/segments@).
parseCatBool :: Value -> Parser Bool
parseCatBool (String t) = case T.toLower t of
  "true" -> pure True
  "false" -> pure False
  _ -> fail ("invalid cat bool: " <> T.unpack t)
parseCatBool (Bool b) = pure b
parseCatBool v = typeMismatch "Bool" v

-- | Convert a cat size pair (magnitude in the rendered unit, the unit
-- itself) into an actual byte count. Cat renders sizes in the unit
-- requested by the @bytes@ URI parameter (or a server-chosen
-- humanised unit when @bytes@ is unset), so the 'Bytes' component of
-- 'cirStoreSize' is /not/ directly comparable to a 'Bytes' produced by
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Units.gigabytes'
-- et al. Use this helper to normalise.
--
-- Both base-10 (@k@, @m@, @g@, ...) and base-2 (@kb@, @mb@, ...) units
-- are handled, matching the
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat.html#cat-bytes ES docs>.
catSizeInBytes :: (Bytes, CatBytesSize) -> Bytes
catSizeInBytes (Bytes n, unit) = Bytes (n * multiplier unit)
  where
    multiplier CatBytesBytes = 1
    multiplier CatBytesK = 1000
    multiplier CatBytesKb = 1024
    multiplier CatBytesM = 1000 * 1000
    multiplier CatBytesMb = 1024 * 1024
    multiplier CatBytesG = 1000 * 1000 * 1000
    multiplier CatBytesGb = 1024 * 1024 * 1024
    multiplier CatBytesT = 1000 * 1000 * 1000 * 1000
    multiplier CatBytesTb = 1024 * 1024 * 1024 * 1024
    multiplier CatBytesP = 1000 * 1000 * 1000 * 1000 * 1000
    multiplier CatBytesPb = 1024 * 1024 * 1024 * 1024 * 1024

-- | Tolerant parser for a @(magnitude, unit)@ pair as emitted by cat
-- (e.g. @"5kb"@, @"208b"@, @"208"@, @"5.2gb"@). Fractional magnitudes
-- are rounded to the nearest whole byte via the 'Bytes' newtype.
parseCatSize :: Text -> Parser (Bytes, CatBytesSize)
parseCatSize raw =
  case reads (T.unpack raw) :: [(Double, String)] of
    ((n, unitSuffix) : _) ->
      case catBytesSizeFromSuffix (T.pack unitSuffix) of
        Just unit -> pure (Bytes (round n), unit)
        Nothing ->
          fail ("unrecognised byte-size unit in " <> show raw)
    [] -> fail ("could not parse byte-size value " <> show raw)

-- =========================================================================
-- @_cat\/aliases@
-- =========================================================================
--
-- The @_cat\/aliases@ endpoint lists the cluster's index aliases. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-aliases.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-aliases/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including the
-- boolean @is_write_index@ — is rendered as a JSON string when
-- @format=json@ is set, with @"-"@ used as the cat sentinel for
-- \"not applicable\" (no write index). The parsers below tolerate
-- both the string form and a native JSON scalar, matching the
-- defensive parity established by 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/aliases@. Every documented column is enumerated; anything
-- else is captured verbatim by 'CatAliasColOther'.
data CatAliasesColumn
  = CatAliasColAlias
  | CatAliasColIndex
  | CatAliasColFilter
  | CatAliasColRoutingIndex
  | CatAliasColRoutingSearch
  | CatAliasColIsWriteIndex
  | CatAliasColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatAliasesColumn'. Used by
-- 'catAliasesOptionsParams' (for the @h@ parameter) and by
-- 'catAliasesSortSpecText' (for the @s@ parameter).
catAliasesColumnText :: CatAliasesColumn -> Text
catAliasesColumnText CatAliasColAlias = "alias"
catAliasesColumnText CatAliasColIndex = "index"
catAliasesColumnText CatAliasColFilter = "filter"
catAliasesColumnText CatAliasColRoutingIndex = "routing.index"
catAliasesColumnText CatAliasColRoutingSearch = "routing.search"
catAliasesColumnText CatAliasColIsWriteIndex = "is_write_index"
catAliasesColumnText (CatAliasColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/aliases@. Structurally identical to 'CatSortSpec' but tied
-- to 'CatAliasesColumn' so the indices and aliases column spaces can
-- evolve independently.
data CatAliasesSortSpec = CatAliasesSortSpec
  { catAliasesSortSpecColumn :: CatAliasesColumn,
    catAliasesSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatAliasesSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catAliasesSortSpecText :: CatAliasesSortSpec -> Text
catAliasesSortSpecText (CatAliasesSortSpec col mDir) =
  case mDir of
    Nothing -> catAliasesColumnText col
    Just dir -> catAliasesColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/aliases@. A subset of
-- 'CatIndicesOptions' — @_cat\/aliases@ has no byte-sized columns,
-- no health bucket, and no primary-shard toggle, so those fields are
-- absent. Every parameter documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-aliases.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-aliases/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatAliasesOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
data CatAliasesOptions = CatAliasesOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    caaColumns :: Maybe (NonEmpty CatAliasesColumn),
    -- | Wildcard expansion control, reused from
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards.ExpandWildcards'.
    caaExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | Return the help table instead of data. Informational only.
    caaHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    caaLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    caaMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    caaSort :: Maybe (NonEmpty CatAliasesSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    caaVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatAliasesOptions' with every parameter set to 'Nothing'. Combined
-- with @format=json@ always being added by 'catAliasesOptionsParams',
-- the resulting request is byte-identical (modulo the cleaner
-- @/_cat\/aliases?format=json@ URL) to a no-parameter call.
defaultCatAliasesOptions :: CatAliasesOptions
defaultCatAliasesOptions =
  CatAliasesOptions
    { caaColumns = Nothing,
      caaExpandWildcards = Nothing,
      caaHelp = Nothing,
      caaLocal = Nothing,
      caaMasterTimeout = Nothing,
      caaSort = Nothing,
      caaVerbose = Nothing
    }

caaColumnsLens :: Lens' CatAliasesOptions (Maybe (NonEmpty CatAliasesColumn))
caaColumnsLens = lens caaColumns (\x y -> x {caaColumns = y})

caaExpandWildcardsLens :: Lens' CatAliasesOptions (Maybe (NonEmpty ExpandWildcards))
caaExpandWildcardsLens = lens caaExpandWildcards (\x y -> x {caaExpandWildcards = y})

caaHelpLens :: Lens' CatAliasesOptions (Maybe Bool)
caaHelpLens = lens caaHelp (\x y -> x {caaHelp = y})

caaLocalLens :: Lens' CatAliasesOptions (Maybe Bool)
caaLocalLens = lens caaLocal (\x y -> x {caaLocal = y})

caaMasterTimeoutLens :: Lens' CatAliasesOptions (Maybe (TimeUnits, Word32))
caaMasterTimeoutLens = lens caaMasterTimeout (\x y -> x {caaMasterTimeout = y})

caaSortLens :: Lens' CatAliasesOptions (Maybe (NonEmpty CatAliasesSortSpec))
caaSortLens = lens caaSort (\x y -> x {caaSort = y})

caaVerboseLens :: Lens' CatAliasesOptions (Maybe Bool)
caaVerboseLens = lens caaVerbose (\x y -> x {caaVerbose = y})

-- | Render 'CatAliasesOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatAliasesOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catAliasesOptionsParams :: CatAliasesOptions -> [(Text, Maybe Text)]
catAliasesOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> caaColumns opts,
        ("expand_wildcards",) . Just . renderExpandWildcards <$> caaExpandWildcards opts,
        ("help",) . Just . boolQP <$> caaHelp opts,
        ("local",) . Just . boolQP <$> caaLocal opts,
        ("master_timeout",) . Just . renderDuration <$> caaMasterTimeout opts,
        ("s",) . Just . renderSort <$> caaSort opts,
        ("v",) . Just . boolQP <$> caaVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catAliasesColumnText . toList
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderSort = T.intercalate "," . map catAliasesSortSpecText . toList

-- | Structured row of @GET /_cat\/aliases?format=json@. The @alias@
-- and @index@ columns are always present and therefore strict; every
-- other documented column is 'Maybe' because the @h@ URI parameter
-- lets the caller request a strict subset, and because some columns
-- are omitted under cluster configurations that don't track them.
-- Anything the server adds in future (or that surfaces under
-- non-default options) is preserved verbatim in 'carOther'.
data CatAliasesRow = CatAliasesRow
  { carAlias :: IndexName,
    carIndex :: IndexName,
    -- | The @filter@ column. Cat emits @"*-*"@ when no filter is
    -- attached to the alias; that sentinel is preserved verbatim so
    -- callers can distinguish it from a real query body.
    carFilter :: Maybe Text,
    carRoutingIndex :: Maybe Text,
    carRoutingSearch :: Maybe Text,
    -- | The @is_write_index@ column. Cat emits @"-"@ when the value
    -- is not applicable (no write index); that sentinel is decoded
    -- as 'Nothing'. @"true"@\/@"false"@ (and, defensively, native
    -- JSON booleans emitted by some OpenSearch builds) decode to
    -- 'Just' 'True'\/'False'.
    carIsWriteIndex :: Maybe Bool,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther'.
    carOther :: Value
  }
  deriving stock (Eq, Show)

carAliasLens :: Lens' CatAliasesRow IndexName
carAliasLens = lens carAlias (\x y -> x {carAlias = y})

carIndexLens :: Lens' CatAliasesRow IndexName
carIndexLens = lens carIndex (\x y -> x {carIndex = y})

carFilterLens :: Lens' CatAliasesRow (Maybe Text)
carFilterLens = lens carFilter (\x y -> x {carFilter = y})

carRoutingIndexLens :: Lens' CatAliasesRow (Maybe Text)
carRoutingIndexLens = lens carRoutingIndex (\x y -> x {carRoutingIndex = y})

carRoutingSearchLens :: Lens' CatAliasesRow (Maybe Text)
carRoutingSearchLens = lens carRoutingSearch (\x y -> x {carRoutingSearch = y})

carIsWriteIndexLens :: Lens' CatAliasesRow (Maybe Bool)
carIsWriteIndexLens = lens carIsWriteIndex (\x y -> x {carIsWriteIndex = y})

carOtherLens :: Lens' CatAliasesRow Value
carOtherLens = lens carOther (\x y -> x {carOther = y})

-- | Parse the @is_write_index@ wire string. @"-"@ is the cat sentinel
-- for \"not applicable\" and decodes to 'Nothing'; @"true"@\/@"false"@
-- decode to 'Just'. Unknown strings fail the parser, matching the
-- defensive-strict precedent of 'catIndexHealthFromText' (a future
-- server-emitted value should surface as a parse failure rather than
-- a silent drop).
catAliasesIsWriteIndexFromText :: Text -> Maybe (Maybe Bool)
catAliasesIsWriteIndexFromText "-" = Just Nothing
catAliasesIsWriteIndexFromText "true" = Just (Just True)
catAliasesIsWriteIndexFromText "false" = Just (Just False)
catAliasesIsWriteIndexFromText _ = Nothing

-- | Inverse of 'catAliasesIsWriteIndexFromText', useful for golden
-- tests and round-trip assertions.
catAliasesIsWriteIndexToText :: Maybe Bool -> Text
catAliasesIsWriteIndexToText Nothing = "-"
catAliasesIsWriteIndexToText (Just True) = "true"
catAliasesIsWriteIndexToText (Just False) = "false"

instance FromJSON CatAliasesRow where
  parseJSON = withObject "CatAliasesRow" $ \o ->
    CatAliasesRow
      <$> o .: "alias"
      <*> o .: "index"
      <*> o .:? "filter"
      <*> o .:? "routing.index"
      <*> o .:? "routing.search"
      <*> (o .:? "is_write_index" >>= maybe (pure Nothing) parseIsWriteIndex)
      <*> pure (Object o)
    where
      -- Cat emits @is_write_index@ as a JSON string (@"-"@, @"true"@,
      -- @"false"@). Some OpenSearch builds emit a native JSON boolean
      -- instead; tolerate both so callers do not have to care which
      -- renderer the server picked (same defensive shape as the
      -- numeric-column path of 'CatIndicesRow').
      parseIsWriteIndex (Bool b) = pure (Just b)
      parseIsWriteIndex v = parseAsString "is_write_index" go v
      go t = case catAliasesIsWriteIndexFromText t of
        Just mb -> pure mb
        Nothing -> fail ("invalid cat is_write_index: " <> T.unpack t)

-- =========================================================================
-- @_cat\/allocation@
-- =========================================================================
--
-- The @_cat\/allocation@ endpoint lists the allocation of disk space for
-- indexes and the number of shards on each data node. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-allocation.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-allocation/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including
-- numerics — is rendered as a JSON string when @format=json@ is set,
-- with @"-1"@ used as the cat sentinel for the @shards.undesired@
-- column when the desired-balance allocator is not in use. The parsers
-- below tolerate both the string form and a native JSON scalar,
-- matching the defensive parity established by 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/allocation@. Every documented column is enumerated;
-- anything else is captured verbatim by 'CatAllocColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-allocation.html>
data CatAllocationColumn
  = CatAllocColShards
  | CatAllocColShardsUndesired
  | CatAllocColWriteLoadForecast
  | CatAllocColDiskIndicesForecast
  | CatAllocColDiskIndices
  | CatAllocColDiskUsed
  | CatAllocColDiskAvail
  | CatAllocColDiskTotal
  | CatAllocColDiskPercent
  | CatAllocColHost
  | CatAllocColIp
  | CatAllocColNode
  | CatAllocColNodeRole
  | CatAllocColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatAllocationColumn'. Used by
-- 'catAllocationOptionsParams' (for the @h@ parameter) and by
-- 'catAllocationSortSpecText' (for the @s@ parameter). Only the
-- canonical column names are enumerated here; cat also accepts a long
-- list of short aliases (e.g. @s@ for @shards@, @di@ for @disk.indices@,
-- @du@ for @disk.used@, @dp@ for @disk.percent@, @n@ for @node@, @r@
-- for @node.role@, and several others — see @GET /_cat\/allocation?help@
-- for the full alias table) which callers can pass verbatim via
-- 'CatAllocColOther'.
catAllocationColumnText :: CatAllocationColumn -> Text
catAllocationColumnText CatAllocColShards = "shards"
catAllocationColumnText CatAllocColShardsUndesired = "shards.undesired"
catAllocationColumnText CatAllocColWriteLoadForecast = "write_load.forecast"
catAllocationColumnText CatAllocColDiskIndicesForecast = "disk.indices.forecast"
catAllocationColumnText CatAllocColDiskIndices = "disk.indices"
catAllocationColumnText CatAllocColDiskUsed = "disk.used"
catAllocationColumnText CatAllocColDiskAvail = "disk.avail"
catAllocationColumnText CatAllocColDiskTotal = "disk.total"
catAllocationColumnText CatAllocColDiskPercent = "disk.percent"
catAllocationColumnText CatAllocColHost = "host"
catAllocationColumnText CatAllocColIp = "ip"
catAllocationColumnText CatAllocColNode = "node"
catAllocationColumnText CatAllocColNodeRole = "node.role"
catAllocationColumnText (CatAllocColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/allocation@. Structurally identical to 'CatSortSpec' but
-- tied to 'CatAllocationColumn' so the column spaces can evolve
-- independently.
data CatAllocationSortSpec = CatAllocationSortSpec
  { catAllocationSortSpecColumn :: CatAllocationColumn,
    catAllocationSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatAllocationSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catAllocationSortSpecText :: CatAllocationSortSpec -> Text
catAllocationSortSpecText (CatAllocationSortSpec col mDir) =
  case mDir of
    Nothing -> catAllocationColumnText col
    Just dir -> catAllocationColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/allocation@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-allocation.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-allocation/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatAllocationOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions' and 'CatAliasesOptions', the renderer below emits
-- @master_timeout@ for every backend (OS still accepts it as a
-- deprecated alias). A future bead may grow a per-backend override if
-- OS ever drops the alias.
data CatAllocationOptions = CatAllocationOptions
  { -- | Display byte sizes in the requested unit. Affects the rendering
    -- of @disk.indices@, @disk.used@, @disk.avail@, @disk.total@ and
    -- the forecast variants.
    caloBytes :: Maybe CatBytesSize,
    -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    caloColumns :: Maybe (NonEmpty CatAllocationColumn),
    -- | Wildcard expansion control, reused from
    -- 'Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards.ExpandWildcards'.
    caloExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    -- | Return the help table instead of data. Informational only.
    caloHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    caloLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    caloMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    caloSort :: Maybe (NonEmpty CatAllocationSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    caloVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatAllocationOptions' with every parameter set to 'Nothing'.
-- Combined with @format=json@ always being added by
-- 'catAllocationOptionsParams', the resulting request is byte-identical
-- (modulo the cleaner @/_cat\/allocation?format=json@ URL) to a
-- no-parameter call.
defaultCatAllocationOptions :: CatAllocationOptions
defaultCatAllocationOptions =
  CatAllocationOptions
    { caloBytes = Nothing,
      caloColumns = Nothing,
      caloExpandWildcards = Nothing,
      caloHelp = Nothing,
      caloLocal = Nothing,
      caloMasterTimeout = Nothing,
      caloSort = Nothing,
      caloVerbose = Nothing
    }

caloBytesLens :: Lens' CatAllocationOptions (Maybe CatBytesSize)
caloBytesLens = lens caloBytes (\x y -> x {caloBytes = y})

caloColumnsLens :: Lens' CatAllocationOptions (Maybe (NonEmpty CatAllocationColumn))
caloColumnsLens = lens caloColumns (\x y -> x {caloColumns = y})

caloExpandWildcardsLens :: Lens' CatAllocationOptions (Maybe (NonEmpty ExpandWildcards))
caloExpandWildcardsLens = lens caloExpandWildcards (\x y -> x {caloExpandWildcards = y})

caloHelpLens :: Lens' CatAllocationOptions (Maybe Bool)
caloHelpLens = lens caloHelp (\x y -> x {caloHelp = y})

caloLocalLens :: Lens' CatAllocationOptions (Maybe Bool)
caloLocalLens = lens caloLocal (\x y -> x {caloLocal = y})

caloMasterTimeoutLens :: Lens' CatAllocationOptions (Maybe (TimeUnits, Word32))
caloMasterTimeoutLens = lens caloMasterTimeout (\x y -> x {caloMasterTimeout = y})

caloSortLens :: Lens' CatAllocationOptions (Maybe (NonEmpty CatAllocationSortSpec))
caloSortLens = lens caloSort (\x y -> x {caloSort = y})

caloVerboseLens :: Lens' CatAllocationOptions (Maybe Bool)
caloVerboseLens = lens caloVerbose (\x y -> x {caloVerbose = y})

-- | Render 'CatAllocationOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatAllocationOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catAllocationOptionsParams :: CatAllocationOptions -> [(Text, Maybe Text)]
catAllocationOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("bytes",) . Just . catBytesSizeText <$> caloBytes opts,
        ("h",) . Just . renderColumns <$> caloColumns opts,
        ("expand_wildcards",) . Just . renderExpandWildcards <$> caloExpandWildcards opts,
        ("help",) . Just . boolQP <$> caloHelp opts,
        ("local",) . Just . boolQP <$> caloLocal opts,
        ("master_timeout",) . Just . renderDuration <$> caloMasterTimeout opts,
        ("s",) . Just . renderSort <$> caloSort opts,
        ("v",) . Just . boolQP <$> caloVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catAllocationColumnText . toList
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderSort = T.intercalate "," . map catAllocationSortSpecText . toList

-- | The @shards.undesired@ column of @_cat\/allocation@. ES emits the
-- sentinel @"-1"@ when the desired-balance allocator is /not/ in use
-- (the column is meaningless in that case); a non-negative integer
-- otherwise. The sentinel is preserved distinctly via
-- 'CatShardsUndesiredNotApplicable' so callers can tell the two cases
-- apart without inspecting the raw text. Mirrors the
-- 'catAliasesIsWriteIndexFromText' precedent.
data CatShardsUndesired
  = CatShardsUndesiredCount Word32
  | CatShardsUndesiredNotApplicable
  deriving stock (Eq, Show)

-- | Parse a 'CatShardsUndesired' from its wire string. @"-1"@ maps to
-- 'CatShardsUndesiredNotApplicable'; any other non-negative integer
-- maps to 'CatShardsUndesiredCount'. Returns 'Nothing' on negative
-- values (other than the @-1@ sentinel) or non-numeric input, matching
-- the defensive-strict convention of 'catIndexHealthFromText'.
catShardsUndesiredFromText :: Text -> Maybe CatShardsUndesired
catShardsUndesiredFromText "-1" = Just CatShardsUndesiredNotApplicable
catShardsUndesiredFromText t =
  case readMay (T.unpack t) :: Maybe Integer of
    Just n
      | n >= 0 && n <= fromIntegral (maxBound :: Word32) ->
          Just (CatShardsUndesiredCount (fromIntegral n))
      | otherwise -> Nothing
    Nothing -> Nothing

-- | Inverse of 'catShardsUndesiredFromText', useful for golden tests
-- and round-trip assertions.
catShardsUndesiredToText :: CatShardsUndesired -> Text
catShardsUndesiredToText CatShardsUndesiredNotApplicable = "-1"
catShardsUndesiredToText (CatShardsUndesiredCount n) = showText n

-- | Structured row of @GET /_cat\/allocation?format=json@. Every
-- default column documented by ES is typed; anything the server adds
-- in future (or that surfaces under non-default options) is preserved
-- verbatim in 'calrOther'.
--
-- All fields except 'calrNode' are 'Maybe' because:
--
-- * the @h@ URI parameter lets the caller request a strict subset of
--   columns;
-- * OS omits the ES-only forecast\/undesired\/node-role columns;
-- * the @UNASSIGNED@ pseudo-node row that ES emits for unassigned
--   shards leaves the disk columns as @null@.
data CatAllocationRow = CatAllocationRow
  { -- | @shards@ — number of primary and replica shards assigned to the
    -- node.
    calrShards :: Maybe Word32,
    -- | @shards.undesired@ — the @-1@ sentinel is decoded distinctly.
    calrShardsUndesired :: Maybe CatShardsUndesired,
    -- | @write_load.forecast@ — a plain 'Double' (the wire form is a
    -- stringified decimal, e.g. @"0.0"@). ES-only; absent on OS.
    calrWriteLoadForecast :: Maybe Double,
    -- | @disk.indices.forecast@ — byte-size pair. ES-only.
    calrDiskIndicesForecast :: Maybe (Bytes, CatBytesSize),
    -- | @disk.indices@ — byte-size pair. ES docs note this
    -- double-counts hard-linked files (shrink\/split\/clone).
    calrDiskIndices :: Maybe (Bytes, CatBytesSize),
    -- | @disk.used@ — byte-size pair, total disk in use on the node.
    calrDiskUsed :: Maybe (Bytes, CatBytesSize),
    -- | @disk.avail@ — byte-size pair, free disk space.
    calrDiskAvail :: Maybe (Bytes, CatBytesSize),
    -- | @disk.total@ — byte-size pair, total disk capacity.
    calrDiskTotal :: Maybe (Bytes, CatBytesSize),
    -- | @disk.percent@ — integer percentage @0..100@ (@disk.used\/disk.total@).
    calrDiskPercent :: Maybe Word32,
    -- | @host@ — network host of the node.
    calrHost :: Maybe Text,
    -- | @ip@ — IP address (and historically port) of the node.
    calrIp :: Maybe Text,
    -- | @node@ — the node name (always present, the only strict field).
    calrNode :: Text,
    -- | @node.role@ — compact role string (e.g. @"himrst"@). ES-only on
    -- the wire; absent on OS.
    calrNodeRole :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'carOther'.
    calrOther :: Value
  }
  deriving stock (Eq, Show)

calrShardsLens :: Lens' CatAllocationRow (Maybe Word32)
calrShardsLens = lens calrShards (\x y -> x {calrShards = y})

calrShardsUndesiredLens :: Lens' CatAllocationRow (Maybe CatShardsUndesired)
calrShardsUndesiredLens = lens calrShardsUndesired (\x y -> x {calrShardsUndesired = y})

calrWriteLoadForecastLens :: Lens' CatAllocationRow (Maybe Double)
calrWriteLoadForecastLens = lens calrWriteLoadForecast (\x y -> x {calrWriteLoadForecast = y})

calrDiskIndicesForecastLens :: Lens' CatAllocationRow (Maybe (Bytes, CatBytesSize))
calrDiskIndicesForecastLens = lens calrDiskIndicesForecast (\x y -> x {calrDiskIndicesForecast = y})

calrDiskIndicesLens :: Lens' CatAllocationRow (Maybe (Bytes, CatBytesSize))
calrDiskIndicesLens = lens calrDiskIndices (\x y -> x {calrDiskIndices = y})

calrDiskUsedLens :: Lens' CatAllocationRow (Maybe (Bytes, CatBytesSize))
calrDiskUsedLens = lens calrDiskUsed (\x y -> x {calrDiskUsed = y})

calrDiskAvailLens :: Lens' CatAllocationRow (Maybe (Bytes, CatBytesSize))
calrDiskAvailLens = lens calrDiskAvail (\x y -> x {calrDiskAvail = y})

calrDiskTotalLens :: Lens' CatAllocationRow (Maybe (Bytes, CatBytesSize))
calrDiskTotalLens = lens calrDiskTotal (\x y -> x {calrDiskTotal = y})

calrDiskPercentLens :: Lens' CatAllocationRow (Maybe Word32)
calrDiskPercentLens = lens calrDiskPercent (\x y -> x {calrDiskPercent = y})

calrHostLens :: Lens' CatAllocationRow (Maybe Text)
calrHostLens = lens calrHost (\x y -> x {calrHost = y})

calrIpLens :: Lens' CatAllocationRow (Maybe Text)
calrIpLens = lens calrIp (\x y -> x {calrIp = y})

calrNodeLens :: Lens' CatAllocationRow Text
calrNodeLens = lens calrNode (\x y -> x {calrNode = y})

calrNodeRoleLens :: Lens' CatAllocationRow (Maybe Text)
calrNodeRoleLens = lens calrNodeRole (\x y -> x {calrNodeRole = y})

calrOtherLens :: Lens' CatAllocationRow Value
calrOtherLens = lens calrOther (\x y -> x {calrOther = y})

instance FromJSON CatAllocationRow where
  parseJSON = withObject "CatAllocationRow" $ \o ->
    CatAllocationRow
      <$> (o .:? "shards" >>= traverse parseWord32)
      <*> (o .:? "shards.undesired" >>= traverse parseShardsUndesired)
      <*> (o .:? "write_load.forecast" >>= traverse parseDouble)
      <*> (o .:? "disk.indices.forecast" >>= traverse parseSize)
      <*> (o .:? "disk.indices" >>= traverse parseSize)
      <*> (o .:? "disk.used" >>= traverse parseSize)
      <*> (o .:? "disk.avail" >>= traverse parseSize)
      <*> (o .:? "disk.total" >>= traverse parseSize)
      <*> (o .:? "disk.percent" >>= traverse parseWord32)
      <*> o .:? "host"
      <*> o .:? "ip"
      <*> o .: "node"
      <*> o .:? "node.role"
      <*> pure (Object o)
    where
      parseWord32 = parseAsString "Word32" parseReadText
      parseDouble = parseAsString "Double" parseReadText
      parseSize = parseAsString "disk size" parseCatSize
      parseShardsUndesired = parseAsString "shards.undesired" goShardsUndesired
      goShardsUndesired t =
        case catShardsUndesiredFromText t of
          Just x -> pure x
          Nothing -> fail ("invalid cat shards.undesired: " <> T.unpack t)

-- =========================================================================
-- @_cat\/count@
-- =========================================================================
--
-- The @_cat\/count@ endpoint reports the document count for the whole
-- cluster (or for one index when @/<index>@ is appended). See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-count.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-count/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including the
-- @epoch@, @timestamp@ and @count@ numerics — is rendered as a JSON
-- string when @format=json@ is set. The parsers below tolerate both the
-- string form and a native JSON scalar, matching the defensive parity
-- established by 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) URI parameter of
-- @_cat\/count@. Every documented column is enumerated; anything else
-- is captured verbatim by 'CatCountColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-count.html>
data CatCountColumn
  = CatCountColEpoch
  | CatCountColTimestamp
  | CatCountColCount
  | CatCountColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatCountColumn'. Used by 'catCountOptionsParams'
-- (for the @h@ parameter). Only the canonical column names are
-- enumerated here; cat also accepts short aliases (e.g. @t@ for
-- @timestamp@) which callers can pass verbatim via 'CatCountColOther'.
catCountColumnText :: CatCountColumn -> Text
catCountColumnText CatCountColEpoch = "epoch"
catCountColumnText CatCountColTimestamp = "timestamp"
catCountColumnText CatCountColCount = "count"
catCountColumnText (CatCountColOther t) = t

-- | URI parameters accepted by @GET /_cat\/count@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-count.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-count/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatCountOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions', the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias). A future
-- bead may grow a per-backend override if OS ever drops the alias.
data CatCountOptions = CatCountOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    ccoColumns :: Maybe (NonEmpty CatCountColumn),
    -- | Return the help table instead of data. Informational only.
    ccoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    ccoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    ccoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    ccoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatCountOptions' with every parameter set to 'Nothing'. Combined
-- with @format=json@ always being added by 'catCountOptionsParams', the
-- resulting request is byte-identical (modulo the cleaner
-- @/_cat\/count?format=json@ URL) to a no-parameter call.
defaultCatCountOptions :: CatCountOptions
defaultCatCountOptions =
  CatCountOptions
    { ccoColumns = Nothing,
      ccoHelp = Nothing,
      ccoLocal = Nothing,
      ccoMasterTimeout = Nothing,
      ccoVerbose = Nothing
    }

ccoColumnsLens :: Lens' CatCountOptions (Maybe (NonEmpty CatCountColumn))
ccoColumnsLens = lens ccoColumns (\x y -> x {ccoColumns = y})

ccoHelpLens :: Lens' CatCountOptions (Maybe Bool)
ccoHelpLens = lens ccoHelp (\x y -> x {ccoHelp = y})

ccoLocalLens :: Lens' CatCountOptions (Maybe Bool)
ccoLocalLens = lens ccoLocal (\x y -> x {ccoLocal = y})

ccoMasterTimeoutLens :: Lens' CatCountOptions (Maybe (TimeUnits, Word32))
ccoMasterTimeoutLens = lens ccoMasterTimeout (\x y -> x {ccoMasterTimeout = y})

ccoVerboseLens :: Lens' CatCountOptions (Maybe Bool)
ccoVerboseLens = lens ccoVerbose (\x y -> x {ccoVerbose = y})

-- | Render 'CatCountOptions' as a list of @(key, value)@ pairs suitable
-- for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatCountOptions' emits only the always-required @format=json@
-- entry. The order is stable but /unspecified/; callers should treat
-- the result as a set.
catCountOptionsParams :: CatCountOptions -> [(Text, Maybe Text)]
catCountOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> ccoColumns opts,
        ("help",) . Just . boolQP <$> ccoHelp opts,
        ("local",) . Just . boolQP <$> ccoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> ccoMasterTimeout opts,
        ("v",) . Just . boolQP <$> ccoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catCountColumnText . toList

-- | Structured row of @GET /_cat\/count?format=json@. Every default
-- column documented by ES is typed; anything the server adds in future
-- (or that surfaces under non-default options) is preserved verbatim in
-- 'ccrOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns.
data CatCountRow = CatCountRow
  { -- | @epoch@ — seconds since the Unix epoch.
    ccrEpoch :: Maybe Int64,
    -- | @timestamp@ — @HH:MM:SS@ wall-clock time.
    ccrTimestamp :: Maybe Text,
    -- | @count@ — the document count.
    ccrCount :: Maybe Int64,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther'.
    ccrOther :: Value
  }
  deriving stock (Eq, Show)

ccrEpochLens :: Lens' CatCountRow (Maybe Int64)
ccrEpochLens = lens ccrEpoch (\x y -> x {ccrEpoch = y})

ccrTimestampLens :: Lens' CatCountRow (Maybe Text)
ccrTimestampLens = lens ccrTimestamp (\x y -> x {ccrTimestamp = y})

ccrCountLens :: Lens' CatCountRow (Maybe Int64)
ccrCountLens = lens ccrCount (\x y -> x {ccrCount = y})

ccrOtherLens :: Lens' CatCountRow Value
ccrOtherLens = lens ccrOther (\x y -> x {ccrOther = y})

instance FromJSON CatCountRow where
  parseJSON = withObject "CatCountRow" $ \o ->
    CatCountRow
      <$> (o .:? "epoch" >>= traverse parseInt64)
      <*> o .:? "timestamp"
      <*> (o .:? "count" >>= traverse parseInt64)
      <*> pure (Object o)
    where
      parseInt64 = parseAsString "Int64" parseReadText

-- =========================================================================
-- @_cat\/master@
-- =========================================================================
--
-- The @_cat\/master@ endpoint reports the identity of the elected
-- master node. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-master.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-master/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell is rendered as a
-- JSON string when @format=json@ is set. The parsers below tolerate
-- both the string form and a native JSON scalar, matching the defensive
-- parity established by 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) URI parameter of
-- @_cat\/master@. Every documented column is enumerated; anything else
-- is captured verbatim by 'CatMasterColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-master.html>
data CatMasterColumn
  = CatMasterColId
  | CatMasterColHost
  | CatMasterColIp
  | CatMasterColNode
  | CatMasterColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatMasterColumn'. Used by 'catMasterOptionsParams'
-- (for the @h@ parameter).
catMasterColumnText :: CatMasterColumn -> Text
catMasterColumnText CatMasterColId = "id"
catMasterColumnText CatMasterColHost = "host"
catMasterColumnText CatMasterColIp = "ip"
catMasterColumnText CatMasterColNode = "node"
catMasterColumnText (CatMasterColOther t) = t

-- | URI parameters accepted by @GET /_cat\/master@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-master.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-master/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatMasterOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions', the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias). A future
-- bead may grow a per-backend override if OS ever drops the alias.
data CatMasterOptions = CatMasterOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    cmoColumns :: Maybe (NonEmpty CatMasterColumn),
    -- | Return the help table instead of data. Informational only.
    cmoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    cmoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    cmoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    cmoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatMasterOptions' with every parameter set to 'Nothing'.
defaultCatMasterOptions :: CatMasterOptions
defaultCatMasterOptions =
  CatMasterOptions
    { cmoColumns = Nothing,
      cmoHelp = Nothing,
      cmoLocal = Nothing,
      cmoMasterTimeout = Nothing,
      cmoVerbose = Nothing
    }

cmoColumnsLens :: Lens' CatMasterOptions (Maybe (NonEmpty CatMasterColumn))
cmoColumnsLens = lens cmoColumns (\x y -> x {cmoColumns = y})

cmoHelpLens :: Lens' CatMasterOptions (Maybe Bool)
cmoHelpLens = lens cmoHelp (\x y -> x {cmoHelp = y})

cmoLocalLens :: Lens' CatMasterOptions (Maybe Bool)
cmoLocalLens = lens cmoLocal (\x y -> x {cmoLocal = y})

cmoMasterTimeoutLens :: Lens' CatMasterOptions (Maybe (TimeUnits, Word32))
cmoMasterTimeoutLens = lens cmoMasterTimeout (\x y -> x {cmoMasterTimeout = y})

cmoVerboseLens :: Lens' CatMasterOptions (Maybe Bool)
cmoVerboseLens = lens cmoVerbose (\x y -> x {cmoVerbose = y})

-- | Render 'CatMasterOptions' as a list of @(key, value)@ pairs suitable
-- for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatMasterOptions' emits only the always-required @format=json@
-- entry.
catMasterOptionsParams :: CatMasterOptions -> [(Text, Maybe Text)]
catMasterOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> cmoColumns opts,
        ("help",) . Just . boolQP <$> cmoHelp opts,
        ("local",) . Just . boolQP <$> cmoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> cmoMasterTimeout opts,
        ("v",) . Just . boolQP <$> cmoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catMasterColumnText . toList

-- | Structured row of @GET /_cat\/master?format=json@. Every default
-- column documented by ES is typed; anything the server adds in future
-- (or that surfaces under non-default options) is preserved verbatim in
-- 'cmrOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns.
data CatMasterRow = CatMasterRow
  { -- | @id@ — the node id of the elected master.
    cmrId :: Maybe FullNodeId,
    -- | @host@ — network host of the master node.
    cmrHost :: Maybe Text,
    -- | @ip@ — IP address of the master node.
    cmrIp :: Maybe Text,
    -- | @node@ — the node name of the master.
    cmrNode :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther'.
    cmrOther :: Value
  }
  deriving stock (Eq, Show)

cmrIdLens :: Lens' CatMasterRow (Maybe FullNodeId)
cmrIdLens = lens cmrId (\x y -> x {cmrId = y})

cmrHostLens :: Lens' CatMasterRow (Maybe Text)
cmrHostLens = lens cmrHost (\x y -> x {cmrHost = y})

cmrIpLens :: Lens' CatMasterRow (Maybe Text)
cmrIpLens = lens cmrIp (\x y -> x {cmrIp = y})

cmrNodeLens :: Lens' CatMasterRow (Maybe Text)
cmrNodeLens = lens cmrNode (\x y -> x {cmrNode = y})

cmrOtherLens :: Lens' CatMasterRow Value
cmrOtherLens = lens cmrOther (\x y -> x {cmrOther = y})

instance FromJSON CatMasterRow where
  parseJSON = withObject "CatMasterRow" $ \o ->
    CatMasterRow
      <$> o .:? "id"
      <*> o .:? "host"
      <*> o .:? "ip"
      <*> o .:? "node"
      <*> pure (Object o)

-- =========================================================================
-- @_cat\/health@
-- =========================================================================
--
-- The @_cat\/health@ endpoint reports a one-row-per-snapshot summary of
-- cluster health. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-health.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-health/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including the
-- many numerics — is rendered as a JSON string when @format=json@ is
-- set. The parsers below tolerate both the string form and a native
-- JSON scalar, matching the defensive parity established by
-- 'CatIndicesRow'.

-- | Per-row @status@ column of @_cat\/health@. Distinct from
-- 'CatHealthFilter' (which is a request-side filter on @_cat\/indices@)
-- and from 'CatIndexHealth' to keep the response and request types
-- independently evolvable. An unknown value fails the row's parser
-- rather than being silently dropped, mirroring 'catIndexHealthFromText'.
data CatHealthStatus
  = CatHealthStatusGreen
  | CatHealthStatusYellow
  | CatHealthStatusRed
  deriving stock (Eq, Show)

catHealthStatusText :: CatHealthStatus -> Text
catHealthStatusText CatHealthStatusGreen = "green"
catHealthStatusText CatHealthStatusYellow = "yellow"
catHealthStatusText CatHealthStatusRed = "red"

catHealthStatusFromText :: Text -> Maybe CatHealthStatus
catHealthStatusFromText "green" = Just CatHealthStatusGreen
catHealthStatusFromText "yellow" = Just CatHealthStatusYellow
catHealthStatusFromText "red" = Just CatHealthStatusRed
catHealthStatusFromText _ = Nothing

-- | A column accepted by the @h@ (header) URI parameter of
-- @_cat\/health@. Every documented column is enumerated; anything else
-- is captured verbatim by 'CatHealthColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-health.html>
data CatHealthColumn
  = CatHealthColEpoch
  | CatHealthColTimestamp
  | CatHealthColCluster
  | CatHealthColStatus
  | CatHealthColNodeTotal
  | CatHealthColNodeData
  | CatHealthColShards
  | CatHealthColPri
  | CatHealthColRelo
  | CatHealthColInit
  | CatHealthColUnassign
  | CatHealthColPendingTasks
  | CatHealthColMaxTaskWaitTime
  | CatHealthColActiveShardsPercent
  | CatHealthColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatHealthColumn'. Used by 'catHealthOptionsParams'
-- (for the @h@ parameter). Note the canonical name of the @relo@ column
-- is @relo@ (not @reloc@).
catHealthColumnText :: CatHealthColumn -> Text
catHealthColumnText CatHealthColEpoch = "epoch"
catHealthColumnText CatHealthColTimestamp = "timestamp"
catHealthColumnText CatHealthColCluster = "cluster"
catHealthColumnText CatHealthColStatus = "status"
catHealthColumnText CatHealthColNodeTotal = "node.total"
catHealthColumnText CatHealthColNodeData = "node.data"
catHealthColumnText CatHealthColShards = "shards"
catHealthColumnText CatHealthColPri = "pri"
catHealthColumnText CatHealthColRelo = "relo"
catHealthColumnText CatHealthColInit = "init"
catHealthColumnText CatHealthColUnassign = "unassign"
catHealthColumnText CatHealthColPendingTasks = "pending_tasks"
catHealthColumnText CatHealthColMaxTaskWaitTime = "max_task_wait_time"
catHealthColumnText CatHealthColActiveShardsPercent = "active_shards_percent"
catHealthColumnText (CatHealthColOther t) = t

-- | URI parameters accepted by @GET /_cat\/health@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-health.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-health/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatHealthOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions', the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias). A future
-- bead may grow a per-backend override if OS ever drops the alias.
data CatHealthOptions = CatHealthOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    chtoColumns :: Maybe (NonEmpty CatHealthColumn),
    -- | Return the help table instead of data. Informational only.
    chtoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    chtoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    chtoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Show\/hide the @timestamp@ column (the @ts@ parameter).
    chtoTs :: Maybe Bool,
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    chtoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatHealthOptions' with every parameter set to 'Nothing'.
defaultCatHealthOptions :: CatHealthOptions
defaultCatHealthOptions =
  CatHealthOptions
    { chtoColumns = Nothing,
      chtoHelp = Nothing,
      chtoLocal = Nothing,
      chtoMasterTimeout = Nothing,
      chtoTs = Nothing,
      chtoVerbose = Nothing
    }

chtoColumnsLens :: Lens' CatHealthOptions (Maybe (NonEmpty CatHealthColumn))
chtoColumnsLens = lens chtoColumns (\x y -> x {chtoColumns = y})

chtoHelpLens :: Lens' CatHealthOptions (Maybe Bool)
chtoHelpLens = lens chtoHelp (\x y -> x {chtoHelp = y})

chtoLocalLens :: Lens' CatHealthOptions (Maybe Bool)
chtoLocalLens = lens chtoLocal (\x y -> x {chtoLocal = y})

chtoMasterTimeoutLens :: Lens' CatHealthOptions (Maybe (TimeUnits, Word32))
chtoMasterTimeoutLens = lens chtoMasterTimeout (\x y -> x {chtoMasterTimeout = y})

chtoTsLens :: Lens' CatHealthOptions (Maybe Bool)
chtoTsLens = lens chtoTs (\x y -> x {chtoTs = y})

chtoVerboseLens :: Lens' CatHealthOptions (Maybe Bool)
chtoVerboseLens = lens chtoVerbose (\x y -> x {chtoVerbose = y})

-- | Render 'CatHealthOptions' as a list of @(key, value)@ pairs suitable
-- for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatHealthOptions' emits only the always-required @format=json@
-- entry.
catHealthOptionsParams :: CatHealthOptions -> [(Text, Maybe Text)]
catHealthOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> chtoColumns opts,
        ("help",) . Just . boolQP <$> chtoHelp opts,
        ("local",) . Just . boolQP <$> chtoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> chtoMasterTimeout opts,
        ("ts",) . Just . boolQP <$> chtoTs opts,
        ("v",) . Just . boolQP <$> chtoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catHealthColumnText . toList

-- | Structured row of @GET /_cat\/health?format=json@. Every default
-- column documented by ES is typed; anything the server adds in future
-- (or that surfaces under non-default options) is preserved verbatim in
-- 'chrOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns. The @max_task_wait_time@ column
-- is kept as plain 'Text' because cat emits the literal @"-"@ sentinel
-- when no task is waiting.
data CatHealthRow = CatHealthRow
  { -- | @epoch@ — seconds since the Unix epoch.
    chrEpoch :: Maybe Int64,
    -- | @timestamp@ — @HH:MM:SS@ wall-clock time.
    chrTimestamp :: Maybe Text,
    -- | @cluster@ — cluster name.
    chrCluster :: Maybe Text,
    -- | @status@ — coarse health bucket.
    chrStatus :: Maybe CatHealthStatus,
    -- | @node.total@ — total number of nodes.
    chrNodeTotal :: Maybe Word32,
    -- | @node.data@ — number of data nodes.
    chrNodeData :: Maybe Word32,
    -- | @shards@ — total shard count.
    chrShards :: Maybe Word32,
    -- | @pri@ — primary shard count.
    chrPri :: Maybe Word32,
    -- | @relo@ — number of relocating shards.
    chrRelo :: Maybe Word32,
    -- | @init@ — number of initializing shards.
    chrInit :: Maybe Word32,
    -- | @unassign@ — number of unassigned shards.
    chrUnassign :: Maybe Word32,
    -- | @pending_tasks@ — number of pending cluster tasks.
    chrPendingTasks :: Maybe Word32,
    -- | @max_task_wait_time@ — wait time of the longest-pending task
    -- (cat emits @"-"@ when nothing is waiting).
    chrMaxTaskWaitTime :: Maybe Text,
    -- | @active_shards_percent@ — percentage of active shards, rendered
    -- by cat as e.g. @"100.0%"@.
    chrActiveShardsPercent :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther'.
    chrOther :: Value
  }
  deriving stock (Eq, Show)

chrEpochLens :: Lens' CatHealthRow (Maybe Int64)
chrEpochLens = lens chrEpoch (\x y -> x {chrEpoch = y})

chrTimestampLens :: Lens' CatHealthRow (Maybe Text)
chrTimestampLens = lens chrTimestamp (\x y -> x {chrTimestamp = y})

chrClusterLens :: Lens' CatHealthRow (Maybe Text)
chrClusterLens = lens chrCluster (\x y -> x {chrCluster = y})

chrStatusLens :: Lens' CatHealthRow (Maybe CatHealthStatus)
chrStatusLens = lens chrStatus (\x y -> x {chrStatus = y})

chrNodeTotalLens :: Lens' CatHealthRow (Maybe Word32)
chrNodeTotalLens = lens chrNodeTotal (\x y -> x {chrNodeTotal = y})

chrNodeDataLens :: Lens' CatHealthRow (Maybe Word32)
chrNodeDataLens = lens chrNodeData (\x y -> x {chrNodeData = y})

chrShardsLens :: Lens' CatHealthRow (Maybe Word32)
chrShardsLens = lens chrShards (\x y -> x {chrShards = y})

chrPriLens :: Lens' CatHealthRow (Maybe Word32)
chrPriLens = lens chrPri (\x y -> x {chrPri = y})

chrReloLens :: Lens' CatHealthRow (Maybe Word32)
chrReloLens = lens chrRelo (\x y -> x {chrRelo = y})

chrInitLens :: Lens' CatHealthRow (Maybe Word32)
chrInitLens = lens chrInit (\x y -> x {chrInit = y})

chrUnassignLens :: Lens' CatHealthRow (Maybe Word32)
chrUnassignLens = lens chrUnassign (\x y -> x {chrUnassign = y})

chrPendingTasksLens :: Lens' CatHealthRow (Maybe Word32)
chrPendingTasksLens = lens chrPendingTasks (\x y -> x {chrPendingTasks = y})

chrMaxTaskWaitTimeLens :: Lens' CatHealthRow (Maybe Text)
chrMaxTaskWaitTimeLens = lens chrMaxTaskWaitTime (\x y -> x {chrMaxTaskWaitTime = y})

chrActiveShardsPercentLens :: Lens' CatHealthRow (Maybe Text)
chrActiveShardsPercentLens = lens chrActiveShardsPercent (\x y -> x {chrActiveShardsPercent = y})

chrOtherLens :: Lens' CatHealthRow Value
chrOtherLens = lens chrOther (\x y -> x {chrOther = y})

instance FromJSON CatHealthRow where
  parseJSON = withObject "CatHealthRow" $ \o ->
    CatHealthRow
      <$> (o .:? "epoch" >>= traverse parseInt64)
      <*> o .:? "timestamp"
      <*> o .:? "cluster"
      <*> (o .:? "status" >>= traverse parseStatus)
      <*> (o .:? "node.total" >>= traverse parseWord32)
      <*> (o .:? "node.data" >>= traverse parseWord32)
      <*> (o .:? "shards" >>= traverse parseWord32)
      <*> (o .:? "pri" >>= traverse parseWord32)
      <*> (o .:? "relo" >>= traverse parseWord32)
      <*> (o .:? "init" >>= traverse parseWord32)
      <*> (o .:? "unassign" >>= traverse parseWord32)
      <*> (o .:? "pending_tasks" >>= traverse parseWord32)
      <*> o .:? "max_task_wait_time"
      <*> o .:? "active_shards_percent"
      <*> pure (Object o)
    where
      parseWord32 = parseAsString "Word32" parseReadText
      parseInt64 = parseAsString "Int64" parseReadText
      parseStatus = parseAsString "CatHealthStatus" goStatus
      goStatus t =
        case catHealthStatusFromText t of
          Just x -> pure x
          Nothing -> fail ("invalid cat health status: " <> T.unpack t)

-- =========================================================================
-- @_cat\/pending_tasks@
-- =========================================================================
--
-- The @_cat\/pending_tasks@ endpoint lists the cluster-level tasks
-- waiting to be executed. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-pending-tasks.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-pending-tasks/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell is rendered as a
-- JSON string when @format=json@ is set. The @priority@ column reuses
-- the 'PendingTaskPriority' sum type (whose 'FromJSON' already matches
-- the upper-case wire string). The result list is empty when the
-- cluster is idle.

-- | A column accepted by the @h@ (header) URI parameter of
-- @_cat\/pending_tasks@. Every documented column is enumerated;
-- anything else is captured verbatim by 'CatPendingTasksColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-pending-tasks.html>
data CatPendingTasksColumn
  = CatPendingTasksColInsertOrder
  | CatPendingTasksColTimeInQueue
  | CatPendingTasksColPriority
  | CatPendingTasksColSource
  | CatPendingTasksColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatPendingTasksColumn'. Used by
-- 'catPendingTasksOptionsParams' (for the @h@ parameter).
catPendingTasksColumnText :: CatPendingTasksColumn -> Text
catPendingTasksColumnText CatPendingTasksColInsertOrder = "insertOrder"
catPendingTasksColumnText CatPendingTasksColTimeInQueue = "timeInQueue"
catPendingTasksColumnText CatPendingTasksColPriority = "priority"
catPendingTasksColumnText CatPendingTasksColSource = "source"
catPendingTasksColumnText (CatPendingTasksColOther t) = t

-- | URI parameters accepted by @GET /_cat\/pending_tasks@. Every
-- parameter documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-pending-tasks.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-pending-tasks/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatPendingTasksOptions'
-- to reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions', the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias). A future
-- bead may grow a per-backend override if OS ever drops the alias.
data CatPendingTasksOptions = CatPendingTasksOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    cptoColumns :: Maybe (NonEmpty CatPendingTasksColumn),
    -- | Return the help table instead of data. Informational only.
    cptoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    cptoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    cptoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    cptoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatPendingTasksOptions' with every parameter set to 'Nothing'.
defaultCatPendingTasksOptions :: CatPendingTasksOptions
defaultCatPendingTasksOptions =
  CatPendingTasksOptions
    { cptoColumns = Nothing,
      cptoHelp = Nothing,
      cptoLocal = Nothing,
      cptoMasterTimeout = Nothing,
      cptoVerbose = Nothing
    }

cptoColumnsLens :: Lens' CatPendingTasksOptions (Maybe (NonEmpty CatPendingTasksColumn))
cptoColumnsLens = lens cptoColumns (\x y -> x {cptoColumns = y})

cptoHelpLens :: Lens' CatPendingTasksOptions (Maybe Bool)
cptoHelpLens = lens cptoHelp (\x y -> x {cptoHelp = y})

cptoLocalLens :: Lens' CatPendingTasksOptions (Maybe Bool)
cptoLocalLens = lens cptoLocal (\x y -> x {cptoLocal = y})

cptoMasterTimeoutLens :: Lens' CatPendingTasksOptions (Maybe (TimeUnits, Word32))
cptoMasterTimeoutLens = lens cptoMasterTimeout (\x y -> x {cptoMasterTimeout = y})

cptoVerboseLens :: Lens' CatPendingTasksOptions (Maybe Bool)
cptoVerboseLens = lens cptoVerbose (\x y -> x {cptoVerbose = y})

-- | Render 'CatPendingTasksOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatPendingTasksOptions' emits only the always-required
-- @format=json@ entry.
catPendingTasksOptionsParams :: CatPendingTasksOptions -> [(Text, Maybe Text)]
catPendingTasksOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> cptoColumns opts,
        ("help",) . Just . boolQP <$> cptoHelp opts,
        ("local",) . Just . boolQP <$> cptoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> cptoMasterTimeout opts,
        ("v",) . Just . boolQP <$> cptoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catPendingTasksColumnText . toList

-- | Structured row of @GET /_cat\/pending_tasks?format=json@. Every
-- default column documented by ES is typed; anything the server adds in
-- future (or that surfaces under non-default options) is preserved
-- verbatim in 'cptrOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns.
data CatPendingTasksRow = CatPendingTasksRow
  { -- | @insertOrder@ — the insertion order of the task.
    cptrInsertOrder :: Maybe Word32,
    -- | @timeInQueue@ — how long the task has been queued (e.g.
    -- @"500ms"@, @"1s"@).
    cptrTimeInQueue :: Maybe Text,
    -- | @priority@ — the task priority. Reuses 'PendingTaskPriority',
    -- whose 'FromJSON' matches the upper-case wire string directly.
    cptrPriority :: Maybe PendingTaskPriority,
    -- | @source@ — a human-readable description of the task source.
    cptrSource :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther'.
    cptrOther :: Value
  }
  deriving stock (Eq, Show)

cptrInsertOrderLens :: Lens' CatPendingTasksRow (Maybe Word32)
cptrInsertOrderLens = lens cptrInsertOrder (\x y -> x {cptrInsertOrder = y})

cptrTimeInQueueLens :: Lens' CatPendingTasksRow (Maybe Text)
cptrTimeInQueueLens = lens cptrTimeInQueue (\x y -> x {cptrTimeInQueue = y})

cptrPriorityLens :: Lens' CatPendingTasksRow (Maybe PendingTaskPriority)
cptrPriorityLens = lens cptrPriority (\x y -> x {cptrPriority = y})

cptrSourceLens :: Lens' CatPendingTasksRow (Maybe Text)
cptrSourceLens = lens cptrSource (\x y -> x {cptrSource = y})

cptrOtherLens :: Lens' CatPendingTasksRow Value
cptrOtherLens = lens cptrOther (\x y -> x {cptrOther = y})

instance FromJSON CatPendingTasksRow where
  parseJSON = withObject "CatPendingTasksRow" $ \o ->
    CatPendingTasksRow
      <$> (o .:? "insertOrder" >>= traverse parseWord32)
      <*> o .:? "timeInQueue"
      <*> o .:? "priority"
      <*> o .:? "source"
      <*> pure (Object o)
    where
      parseWord32 = parseAsString "Word32" parseReadText

-- =========================================================================
-- @_cat\/plugins@
-- =========================================================================
--
-- The @_cat\/plugins@ endpoint lists the plugins installed on each
-- node. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-plugins.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-plugins/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell is rendered as a
-- JSON string when @format=json@ is set. The result list is empty on a
-- cluster with no plugins installed.

-- | A column accepted by the @h@ (header) URI parameter of
-- @_cat\/plugins@. Every documented column is enumerated; anything else
-- is captured verbatim by 'CatPluginsColOther'. The @type@ column is
-- ES-only on newer versions and absent on OS.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-plugins.html>
data CatPluginsColumn
  = CatPluginsColId
  | CatPluginsColName
  | CatPluginsColComponent
  | CatPluginsColVersion
  | CatPluginsColDescription
  | CatPluginsColType
  | CatPluginsColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatPluginsColumn'. Used by
-- 'catPluginsOptionsParams' (for the @h@ parameter).
catPluginsColumnText :: CatPluginsColumn -> Text
catPluginsColumnText CatPluginsColId = "id"
catPluginsColumnText CatPluginsColName = "name"
catPluginsColumnText CatPluginsColComponent = "component"
catPluginsColumnText CatPluginsColVersion = "version"
catPluginsColumnText CatPluginsColDescription = "description"
catPluginsColumnText CatPluginsColType = "type"
catPluginsColumnText (CatPluginsColOther t) = t

-- | URI parameters accepted by @GET /_cat\/plugins@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-plugins.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-plugins/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatPluginsOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions', the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias). A future
-- bead may grow a per-backend override if OS ever drops the alias.
data CatPluginsOptions = CatPluginsOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    cpoColumns :: Maybe (NonEmpty CatPluginsColumn),
    -- | Return the help table instead of data. Informational only.
    cpoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    cpoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    cpoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    cpoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatPluginsOptions' with every parameter set to 'Nothing'.
defaultCatPluginsOptions :: CatPluginsOptions
defaultCatPluginsOptions =
  CatPluginsOptions
    { cpoColumns = Nothing,
      cpoHelp = Nothing,
      cpoLocal = Nothing,
      cpoMasterTimeout = Nothing,
      cpoVerbose = Nothing
    }

cpoColumnsLens :: Lens' CatPluginsOptions (Maybe (NonEmpty CatPluginsColumn))
cpoColumnsLens = lens cpoColumns (\x y -> x {cpoColumns = y})

cpoHelpLens :: Lens' CatPluginsOptions (Maybe Bool)
cpoHelpLens = lens cpoHelp (\x y -> x {cpoHelp = y})

cpoLocalLens :: Lens' CatPluginsOptions (Maybe Bool)
cpoLocalLens = lens cpoLocal (\x y -> x {cpoLocal = y})

cpoMasterTimeoutLens :: Lens' CatPluginsOptions (Maybe (TimeUnits, Word32))
cpoMasterTimeoutLens = lens cpoMasterTimeout (\x y -> x {cpoMasterTimeout = y})

cpoVerboseLens :: Lens' CatPluginsOptions (Maybe Bool)
cpoVerboseLens = lens cpoVerbose (\x y -> x {cpoVerbose = y})

-- | Render 'CatPluginsOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatPluginsOptions' emits only the always-required
-- @format=json@ entry.
catPluginsOptionsParams :: CatPluginsOptions -> [(Text, Maybe Text)]
catPluginsOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> cpoColumns opts,
        ("help",) . Just . boolQP <$> cpoHelp opts,
        ("local",) . Just . boolQP <$> cpoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> cpoMasterTimeout opts,
        ("v",) . Just . boolQP <$> cpoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catPluginsColumnText . toList

-- | Structured row of @GET /_cat\/plugins?format=json@. Every default
-- column documented by ES is typed; anything the server adds in future
-- (or that surfaces under non-default options) is preserved verbatim in
-- 'cprOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns, and the @type@ column is absent
-- on some backends.
data CatPluginsRow = CatPluginsRow
  { -- | @id@ — the node id running the plugin.
    cprId :: Maybe FullNodeId,
    -- | @name@ — the node name running the plugin.
    cprName :: Maybe Text,
    -- | @component@ — the plugin component name.
    cprComponent :: Maybe Text,
    -- | @version@ — the plugin version.
    cprVersion :: Maybe Text,
    -- | @description@ — the plugin description.
    cprDescription :: Maybe Text,
    -- | @type@ — the plugin type (ES-only on newer versions).
    cprType :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther'.
    cprOther :: Value
  }
  deriving stock (Eq, Show)

cprIdLens :: Lens' CatPluginsRow (Maybe FullNodeId)
cprIdLens = lens cprId (\x y -> x {cprId = y})

cprNameLens :: Lens' CatPluginsRow (Maybe Text)
cprNameLens = lens cprName (\x y -> x {cprName = y})

cprComponentLens :: Lens' CatPluginsRow (Maybe Text)
cprComponentLens = lens cprComponent (\x y -> x {cprComponent = y})

cprVersionLens :: Lens' CatPluginsRow (Maybe Text)
cprVersionLens = lens cprVersion (\x y -> x {cprVersion = y})

cprDescriptionLens :: Lens' CatPluginsRow (Maybe Text)
cprDescriptionLens = lens cprDescription (\x y -> x {cprDescription = y})

cprTypeLens :: Lens' CatPluginsRow (Maybe Text)
cprTypeLens = lens cprType (\x y -> x {cprType = y})

cprOtherLens :: Lens' CatPluginsRow Value
cprOtherLens = lens cprOther (\x y -> x {cprOther = y})

instance FromJSON CatPluginsRow where
  parseJSON = withObject "CatPluginsRow" $ \o ->
    CatPluginsRow
      <$> o .:? "id"
      <*> o .:? "name"
      <*> o .:? "component"
      <*> o .:? "version"
      <*> o .:? "description"
      <*> o .:? "type"
      <*> pure (Object o)

-- =========================================================================
-- @_cat\/templates@
-- =========================================================================
--
-- The @_cat\/templates@ endpoint lists the cluster's index templates.
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-templates.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-templates/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including the
-- @order@ and @version@ numerics — is rendered as a JSON string when
-- @format=json@ is set. The @index_patterns@ and @composed_of@ columns
-- are rendered as /stringified/ lists (e.g. @"[a, b]"@, or @""@\/"@"[]"
-- when empty) and are kept here as plain 'Text' rather than parsed
-- collections, matching the cat wire shape. The parsers below tolerate
-- both the string form and a native JSON scalar for the numeric
-- columns, matching the defensive parity established by 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) URI parameter of
-- @_cat\/templates@. Every documented column is enumerated; anything
-- else is captured verbatim by 'CatTemplatesColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-templates.html>
data CatTemplatesColumn
  = CatTemplatesColName
  | CatTemplatesColIndexPatterns
  | CatTemplatesColOrder
  | CatTemplatesColVersion
  | CatTemplatesColComposedOf
  | CatTemplatesColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatTemplatesColumn'. Used by
-- 'catTemplatesOptionsParams' (for the @h@ parameter).
catTemplatesColumnText :: CatTemplatesColumn -> Text
catTemplatesColumnText CatTemplatesColName = "name"
catTemplatesColumnText CatTemplatesColIndexPatterns = "index_patterns"
catTemplatesColumnText CatTemplatesColOrder = "order"
catTemplatesColumnText CatTemplatesColVersion = "version"
catTemplatesColumnText CatTemplatesColComposedOf = "composed_of"
catTemplatesColumnText (CatTemplatesColOther t) = t

-- | URI parameters accepted by @GET /_cat\/templates@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-templates.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-templates/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatTemplatesOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions', the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias). A future
-- bead may grow a per-backend override if OS ever drops the alias.
data CatTemplatesOptions = CatTemplatesOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    ctmoColumns :: Maybe (NonEmpty CatTemplatesColumn),
    -- | Return the help table instead of data. Informational only.
    ctmoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    ctmoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    ctmoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    ctmoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatTemplatesOptions' with every parameter set to 'Nothing'.
defaultCatTemplatesOptions :: CatTemplatesOptions
defaultCatTemplatesOptions =
  CatTemplatesOptions
    { ctmoColumns = Nothing,
      ctmoHelp = Nothing,
      ctmoLocal = Nothing,
      ctmoMasterTimeout = Nothing,
      ctmoVerbose = Nothing
    }

ctmoColumnsLens :: Lens' CatTemplatesOptions (Maybe (NonEmpty CatTemplatesColumn))
ctmoColumnsLens = lens ctmoColumns (\x y -> x {ctmoColumns = y})

ctmoHelpLens :: Lens' CatTemplatesOptions (Maybe Bool)
ctmoHelpLens = lens ctmoHelp (\x y -> x {ctmoHelp = y})

ctmoLocalLens :: Lens' CatTemplatesOptions (Maybe Bool)
ctmoLocalLens = lens ctmoLocal (\x y -> x {ctmoLocal = y})

ctmoMasterTimeoutLens :: Lens' CatTemplatesOptions (Maybe (TimeUnits, Word32))
ctmoMasterTimeoutLens = lens ctmoMasterTimeout (\x y -> x {ctmoMasterTimeout = y})

ctmoVerboseLens :: Lens' CatTemplatesOptions (Maybe Bool)
ctmoVerboseLens = lens ctmoVerbose (\x y -> x {ctmoVerbose = y})

-- | Render 'CatTemplatesOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatTemplatesOptions' emits only the always-required
-- @format=json@ entry.
catTemplatesOptionsParams :: CatTemplatesOptions -> [(Text, Maybe Text)]
catTemplatesOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> ctmoColumns opts,
        ("help",) . Just . boolQP <$> ctmoHelp opts,
        ("local",) . Just . boolQP <$> ctmoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> ctmoMasterTimeout opts,
        ("v",) . Just . boolQP <$> ctmoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catTemplatesColumnText . toList

-- | Structured row of @GET /_cat\/templates?format=json@. Every
-- default column documented by ES is typed; anything the server adds in
-- future (or that surfaces under non-default options) is preserved
-- verbatim in 'ctprOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns.
data CatTemplatesRow = CatTemplatesRow
  { -- | @name@ — the template name.
    ctprName :: Maybe Text,
    -- | @index_patterns@ — stringified list of index patterns (e.g.
    -- @"[logs-*]"@), kept verbatim as cat renders it.
    ctprIndexPatterns :: Maybe Text,
    -- | @order@ — template order.
    ctprOrder :: Maybe Int64,
    -- | @version@ — template version.
    ctprVersion :: Maybe Int64,
    -- | @composed_of@ — stringified list of component templates, kept
    -- verbatim as cat renders it (empty string when none).
    ctprComposedOf :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther'.
    ctprOther :: Value
  }
  deriving stock (Eq, Show)

ctprNameLens :: Lens' CatTemplatesRow (Maybe Text)
ctprNameLens = lens ctprName (\x y -> x {ctprName = y})

ctprIndexPatternsLens :: Lens' CatTemplatesRow (Maybe Text)
ctprIndexPatternsLens = lens ctprIndexPatterns (\x y -> x {ctprIndexPatterns = y})

ctprOrderLens :: Lens' CatTemplatesRow (Maybe Int64)
ctprOrderLens = lens ctprOrder (\x y -> x {ctprOrder = y})

ctprVersionLens :: Lens' CatTemplatesRow (Maybe Int64)
ctprVersionLens = lens ctprVersion (\x y -> x {ctprVersion = y})

ctprComposedOfLens :: Lens' CatTemplatesRow (Maybe Text)
ctprComposedOfLens = lens ctprComposedOf (\x y -> x {ctprComposedOf = y})

ctprOtherLens :: Lens' CatTemplatesRow Value
ctprOtherLens = lens ctprOther (\x y -> x {ctprOther = y})

instance FromJSON CatTemplatesRow where
  parseJSON = withObject "CatTemplatesRow" $ \o ->
    CatTemplatesRow
      <$> o .:? "name"
      <*> o .:? "index_patterns"
      <*> (o .:? "order" >>= traverse parseInt64)
      <*> (o .:? "version" >>= traverse parseInt64)
      <*> o .:? "composed_of"
      <*> pure (Object o)
    where
      parseInt64 = parseAsString "Int64" parseReadText

-- =========================================================================
-- @_cat\/thread_pool@
-- =========================================================================
--
-- The @_cat\/thread_pool@ endpoint lists the thread pools of each node.
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-thread-pool.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-thread-pool/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including all
-- the integer counters — is rendered as a JSON string when
-- @format=json@ is set, with @null@ used for the @core@, @max@ and
-- @keep_alive@ columns when the pool type is not @fixed@. The parsers
-- below tolerate both the string form and a native JSON scalar,
-- matching the defensive parity established by 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) URI parameter of
-- @_cat\/thread_pool@. Every documented column is enumerated; anything
-- else is captured verbatim by 'CatThreadPoolColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-thread-pool.html>
data CatThreadPoolColumn
  = CatThreadPoolColNodeName
  | CatThreadPoolColNodeId
  | CatThreadPoolColEphemeralNodeId
  | CatThreadPoolColPid
  | CatThreadPoolColHost
  | CatThreadPoolColIp
  | CatThreadPoolColPort
  | CatThreadPoolColName
  | CatThreadPoolColType
  | CatThreadPoolColActive
  | CatThreadPoolColPoolSize
  | CatThreadPoolColQueue
  | CatThreadPoolColQueueSize
  | CatThreadPoolColRejected
  | CatThreadPoolColLargest
  | CatThreadPoolColCompleted
  | CatThreadPoolColCore
  | CatThreadPoolColMax
  | CatThreadPoolColSize
  | CatThreadPoolColKeepAlive
  | CatThreadPoolColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatThreadPoolColumn'. Used by
-- 'catThreadPoolOptionsParams' (for the @h@ parameter).
catThreadPoolColumnText :: CatThreadPoolColumn -> Text
catThreadPoolColumnText CatThreadPoolColNodeName = "node_name"
catThreadPoolColumnText CatThreadPoolColNodeId = "node_id"
catThreadPoolColumnText CatThreadPoolColEphemeralNodeId = "ephemeral_node_id"
catThreadPoolColumnText CatThreadPoolColPid = "pid"
catThreadPoolColumnText CatThreadPoolColHost = "host"
catThreadPoolColumnText CatThreadPoolColIp = "ip"
catThreadPoolColumnText CatThreadPoolColPort = "port"
catThreadPoolColumnText CatThreadPoolColName = "name"
catThreadPoolColumnText CatThreadPoolColType = "type"
catThreadPoolColumnText CatThreadPoolColActive = "active"
catThreadPoolColumnText CatThreadPoolColPoolSize = "pool_size"
catThreadPoolColumnText CatThreadPoolColQueue = "queue"
catThreadPoolColumnText CatThreadPoolColQueueSize = "queue_size"
catThreadPoolColumnText CatThreadPoolColRejected = "rejected"
catThreadPoolColumnText CatThreadPoolColLargest = "largest"
catThreadPoolColumnText CatThreadPoolColCompleted = "completed"
catThreadPoolColumnText CatThreadPoolColCore = "core"
catThreadPoolColumnText CatThreadPoolColMax = "max"
catThreadPoolColumnText CatThreadPoolColSize = "size"
catThreadPoolColumnText CatThreadPoolColKeepAlive = "keep_alive"
catThreadPoolColumnText (CatThreadPoolColOther t) = t

-- | URI parameters accepted by @GET /_cat\/thread_pool@. Every
-- parameter documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-thread-pool.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-thread-pool/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatThreadPoolOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions', the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias). A future
-- bead may grow a per-backend override if OS ever drops the alias.
data CatThreadPoolOptions = CatThreadPoolOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    ctpoColumns :: Maybe (NonEmpty CatThreadPoolColumn),
    -- | Return the help table instead of data. Informational only.
    ctpoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    ctpoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    ctpoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    ctpoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatThreadPoolOptions' with every parameter set to 'Nothing'.
defaultCatThreadPoolOptions :: CatThreadPoolOptions
defaultCatThreadPoolOptions =
  CatThreadPoolOptions
    { ctpoColumns = Nothing,
      ctpoHelp = Nothing,
      ctpoLocal = Nothing,
      ctpoMasterTimeout = Nothing,
      ctpoVerbose = Nothing
    }

ctpoColumnsLens :: Lens' CatThreadPoolOptions (Maybe (NonEmpty CatThreadPoolColumn))
ctpoColumnsLens = lens ctpoColumns (\x y -> x {ctpoColumns = y})

ctpoHelpLens :: Lens' CatThreadPoolOptions (Maybe Bool)
ctpoHelpLens = lens ctpoHelp (\x y -> x {ctpoHelp = y})

ctpoLocalLens :: Lens' CatThreadPoolOptions (Maybe Bool)
ctpoLocalLens = lens ctpoLocal (\x y -> x {ctpoLocal = y})

ctpoMasterTimeoutLens :: Lens' CatThreadPoolOptions (Maybe (TimeUnits, Word32))
ctpoMasterTimeoutLens = lens ctpoMasterTimeout (\x y -> x {ctpoMasterTimeout = y})

ctpoVerboseLens :: Lens' CatThreadPoolOptions (Maybe Bool)
ctpoVerboseLens = lens ctpoVerbose (\x y -> x {ctpoVerbose = y})

-- | Render 'CatThreadPoolOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatThreadPoolOptions' emits only the always-required
-- @format=json@ entry.
catThreadPoolOptionsParams :: CatThreadPoolOptions -> [(Text, Maybe Text)]
catThreadPoolOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> ctpoColumns opts,
        ("help",) . Just . boolQP <$> ctpoHelp opts,
        ("local",) . Just . boolQP <$> ctpoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> ctpoMasterTimeout opts,
        ("v",) . Just . boolQP <$> ctpoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catThreadPoolColumnText . toList

-- | Structured row of @GET /_cat\/thread_pool?format=json@. Every
-- default column documented by ES is typed; anything the server adds in
-- future (or that surfaces under non-default options) is preserved
-- verbatim in 'ctprlOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns, and the @core@, @max@ and
-- @keep_alive@ columns are emitted as @null@ for non-@fixed@ pool types.
data CatThreadPoolRow = CatThreadPoolRow
  { -- | @node_name@ — the node name.
    ctprlNodeName :: Maybe Text,
    -- | @node_id@ — the stable node id.
    ctprlNodeId :: Maybe Text,
    -- | @ephemeral_node_id@ — the ephemeral node id.
    ctprlEphemeralNodeId :: Maybe Text,
    -- | @pid@ — the OS process id.
    ctprlPid :: Maybe Word32,
    -- | @host@ — network host of the node.
    ctprlHost :: Maybe Text,
    -- | @ip@ — IP address of the node.
    ctprlIp :: Maybe Text,
    -- | @port@ — the transport port.
    ctprlPort :: Maybe Word32,
    -- | @name@ — the thread pool name (e.g. @analyze@, @search@).
    ctprlName :: Maybe Text,
    -- | @type@ — the thread pool type (e.g. @fixed@, @scaling@).
    ctprlType :: Maybe Text,
    -- | @active@ — number of active threads.
    ctprlActive :: Maybe Word32,
    -- | @pool_size@ — number of threads in the pool.
    ctprlPoolSize :: Maybe Word32,
    -- | @queue@ — number of tasks in the queue.
    ctprlQueue :: Maybe Word32,
    -- | @queue_size@ — maximum queue size.
    ctprlQueueSize :: Maybe Word32,
    -- | @rejected@ — number of rejected tasks.
    ctprlRejected :: Maybe Word32,
    -- | @largest@ — largest number of threads ever observed.
    ctprlLargest :: Maybe Word32,
    -- | @completed@ — number of completed tasks.
    ctprlCompleted :: Maybe Word32,
    -- | @core@ — core pool size (@null@ for non-scaling types).
    ctprlCore :: Maybe Word32,
    -- | @max@ — maximum pool size (@null@ for non-scaling types).
    ctprlMax :: Maybe Word32,
    -- | @size@ — current pool size.
    ctprlSize :: Maybe Word32,
    -- | @keep_alive@ — keep-alive duration string (@null@ for fixed).
    ctprlKeepAlive :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther'.
    ctprlOther :: Value
  }
  deriving stock (Eq, Show)

ctprlNodeNameLens :: Lens' CatThreadPoolRow (Maybe Text)
ctprlNodeNameLens = lens ctprlNodeName (\x y -> x {ctprlNodeName = y})

ctprlNodeIdLens :: Lens' CatThreadPoolRow (Maybe Text)
ctprlNodeIdLens = lens ctprlNodeId (\x y -> x {ctprlNodeId = y})

ctprlEphemeralNodeIdLens :: Lens' CatThreadPoolRow (Maybe Text)
ctprlEphemeralNodeIdLens = lens ctprlEphemeralNodeId (\x y -> x {ctprlEphemeralNodeId = y})

ctprlPidLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlPidLens = lens ctprlPid (\x y -> x {ctprlPid = y})

ctprlHostLens :: Lens' CatThreadPoolRow (Maybe Text)
ctprlHostLens = lens ctprlHost (\x y -> x {ctprlHost = y})

ctprlIpLens :: Lens' CatThreadPoolRow (Maybe Text)
ctprlIpLens = lens ctprlIp (\x y -> x {ctprlIp = y})

ctprlPortLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlPortLens = lens ctprlPort (\x y -> x {ctprlPort = y})

ctprlNameLens :: Lens' CatThreadPoolRow (Maybe Text)
ctprlNameLens = lens ctprlName (\x y -> x {ctprlName = y})

ctprlTypeLens :: Lens' CatThreadPoolRow (Maybe Text)
ctprlTypeLens = lens ctprlType (\x y -> x {ctprlType = y})

ctprlActiveLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlActiveLens = lens ctprlActive (\x y -> x {ctprlActive = y})

ctprlPoolSizeLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlPoolSizeLens = lens ctprlPoolSize (\x y -> x {ctprlPoolSize = y})

ctprlQueueLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlQueueLens = lens ctprlQueue (\x y -> x {ctprlQueue = y})

ctprlQueueSizeLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlQueueSizeLens = lens ctprlQueueSize (\x y -> x {ctprlQueueSize = y})

ctprlRejectedLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlRejectedLens = lens ctprlRejected (\x y -> x {ctprlRejected = y})

ctprlLargestLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlLargestLens = lens ctprlLargest (\x y -> x {ctprlLargest = y})

ctprlCompletedLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlCompletedLens = lens ctprlCompleted (\x y -> x {ctprlCompleted = y})

ctprlCoreLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlCoreLens = lens ctprlCore (\x y -> x {ctprlCore = y})

ctprlMaxLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlMaxLens = lens ctprlMax (\x y -> x {ctprlMax = y})

ctprlSizeLens :: Lens' CatThreadPoolRow (Maybe Word32)
ctprlSizeLens = lens ctprlSize (\x y -> x {ctprlSize = y})

ctprlKeepAliveLens :: Lens' CatThreadPoolRow (Maybe Text)
ctprlKeepAliveLens = lens ctprlKeepAlive (\x y -> x {ctprlKeepAlive = y})

ctprlOtherLens :: Lens' CatThreadPoolRow Value
ctprlOtherLens = lens ctprlOther (\x y -> x {ctprlOther = y})

instance FromJSON CatThreadPoolRow where
  parseJSON = withObject "CatThreadPoolRow" $ \o ->
    CatThreadPoolRow
      <$> o .:? "node_name"
      <*> o .:? "node_id"
      <*> o .:? "ephemeral_node_id"
      <*> (o .:? "pid" >>= traverse parseWord32)
      <*> o .:? "host"
      <*> o .:? "ip"
      <*> (o .:? "port" >>= traverse parseWord32)
      <*> o .:? "name"
      <*> o .:? "type"
      <*> (o .:? "active" >>= traverse parseWord32)
      <*> (o .:? "pool_size" >>= traverse parseWord32)
      <*> (o .:? "queue" >>= traverse parseWord32)
      <*> (o .:? "queue_size" >>= traverse parseWord32)
      <*> (o .:? "rejected" >>= traverse parseWord32)
      <*> (o .:? "largest" >>= traverse parseWord32)
      <*> (o .:? "completed" >>= traverse parseWord32)
      <*> (o .:? "core" >>= traverse parseWord32)
      <*> (o .:? "max" >>= traverse parseWord32)
      <*> (o .:? "size" >>= traverse parseWord32)
      <*> o .:? "keep_alive"
      <*> pure (Object o)
    where
      parseWord32 = parseAsString "Word32" parseReadText

-- =========================================================================
-- @_cat\/fielddata@
-- =========================================================================
--
-- The @_cat\/fielddata@ endpoint lists the amount of heap memory
-- currently used by the field data cache, per field per node. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-fielddata.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-fielddata/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including the
-- numeric @size@ — is rendered as a JSON string when @format=json@ is
-- set (e.g. @"5kb"@). The parsers below tolerate both the string form
-- and a native JSON scalar, matching the defensive parity established
-- by 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/fielddata@. Every documented column is enumerated; anything
-- else is captured verbatim by 'CatFielddataColOther'.
data CatFielddataColumn
  = CatFielddataColId
  | CatFielddataColHost
  | CatFielddataColIp
  | CatFielddataColNode
  | CatFielddataColField
  | CatFielddataColSize
  | CatFielddataColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatFielddataColumn'. Used by
-- 'catFielddataOptionsParams' (for the @h@ parameter) and by
-- 'catFielddataSortSpecText' (for the @s@ parameter).
catFielddataColumnText :: CatFielddataColumn -> Text
catFielddataColumnText CatFielddataColId = "id"
catFielddataColumnText CatFielddataColHost = "host"
catFielddataColumnText CatFielddataColIp = "ip"
catFielddataColumnText CatFielddataColNode = "node"
catFielddataColumnText CatFielddataColField = "field"
catFielddataColumnText CatFielddataColSize = "size"
catFielddataColumnText (CatFielddataColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/fielddata@. Structurally identical to 'CatSortSpec' but tied
-- to 'CatFielddataColumn' so the column spaces can evolve independently.
data CatFielddataSortSpec = CatFielddataSortSpec
  { catFielddataSortSpecColumn :: CatFielddataColumn,
    catFielddataSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatFielddataSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catFielddataSortSpecText :: CatFielddataSortSpec -> Text
catFielddataSortSpecText (CatFielddataSortSpec col mDir) =
  case mDir of
    Nothing -> catFielddataColumnText col
    Just dir -> catFielddataColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/fielddata@. A subset of
-- 'CatAllocationOptions' — @_cat\/fielddata@ is not index-scoped, so it
-- has no wildcard-expansion parameter. Every parameter documented by
-- both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-fielddata.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-fielddata/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatFielddataOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
data CatFielddataOptions = CatFielddataOptions
  { -- | Display the @size@ byte value in the requested unit.
    cfdoBytes :: Maybe CatBytesSize,
    -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    cfdoColumns :: Maybe (NonEmpty CatFielddataColumn),
    -- | Return the help table instead of data. Informational only.
    cfdoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    cfdoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    cfdoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    cfdoSort :: Maybe (NonEmpty CatFielddataSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    cfdoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatFielddataOptions' with every parameter set to 'Nothing'.
-- Combined with @format=json@ always being added by
-- 'catFielddataOptionsParams', the resulting request is byte-identical
-- (modulo the cleaner @/_cat\/fielddata?format=json@ URL) to a
-- no-parameter call.
defaultCatFielddataOptions :: CatFielddataOptions
defaultCatFielddataOptions =
  CatFielddataOptions
    { cfdoBytes = Nothing,
      cfdoColumns = Nothing,
      cfdoHelp = Nothing,
      cfdoLocal = Nothing,
      cfdoMasterTimeout = Nothing,
      cfdoSort = Nothing,
      cfdoVerbose = Nothing
    }

cfdoBytesLens :: Lens' CatFielddataOptions (Maybe CatBytesSize)
cfdoBytesLens = lens cfdoBytes (\x y -> x {cfdoBytes = y})

cfdoColumnsLens :: Lens' CatFielddataOptions (Maybe (NonEmpty CatFielddataColumn))
cfdoColumnsLens = lens cfdoColumns (\x y -> x {cfdoColumns = y})

cfdoHelpLens :: Lens' CatFielddataOptions (Maybe Bool)
cfdoHelpLens = lens cfdoHelp (\x y -> x {cfdoHelp = y})

cfdoLocalLens :: Lens' CatFielddataOptions (Maybe Bool)
cfdoLocalLens = lens cfdoLocal (\x y -> x {cfdoLocal = y})

cfdoMasterTimeoutLens :: Lens' CatFielddataOptions (Maybe (TimeUnits, Word32))
cfdoMasterTimeoutLens = lens cfdoMasterTimeout (\x y -> x {cfdoMasterTimeout = y})

cfdoSortLens :: Lens' CatFielddataOptions (Maybe (NonEmpty CatFielddataSortSpec))
cfdoSortLens = lens cfdoSort (\x y -> x {cfdoSort = y})

cfdoVerboseLens :: Lens' CatFielddataOptions (Maybe Bool)
cfdoVerboseLens = lens cfdoVerbose (\x y -> x {cfdoVerbose = y})

-- | Render 'CatFielddataOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatFielddataOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catFielddataOptionsParams :: CatFielddataOptions -> [(Text, Maybe Text)]
catFielddataOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("bytes",) . Just . catBytesSizeText <$> cfdoBytes opts,
        ("h",) . Just . renderColumns <$> cfdoColumns opts,
        ("help",) . Just . boolQP <$> cfdoHelp opts,
        ("local",) . Just . boolQP <$> cfdoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> cfdoMasterTimeout opts,
        ("s",) . Just . renderSort <$> cfdoSort opts,
        ("v",) . Just . boolQP <$> cfdoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catFielddataColumnText . toList
    renderSort = T.intercalate "," . map catFielddataSortSpecText . toList

-- | Structured row of @GET /_cat\/fielddata?format=json@. The @node@
-- and @field@ columns are always present and therefore strict; every
-- other documented column is 'Maybe' because the @h@ URI parameter lets
-- the caller request a strict subset, and because some columns are
-- omitted under cluster configurations that don't track them. The
-- @size@ column is decoded into a @(magnitude, unit)@ pair via
-- 'parseCatSize'; use 'catSizeInBytes' to normalise it to an actual
-- byte count. Anything the server adds in future is preserved verbatim
-- in 'cfdrOther'.
data CatFielddataRow = CatFielddataRow
  { -- | @id@ — the unique node id.
    cfdrId :: Maybe Text,
    -- | @host@ — network host of the node.
    cfdrHost :: Maybe Text,
    -- | @ip@ — IP address of the node.
    cfdrIp :: Maybe Text,
    -- | @node@ — the node name (always present).
    cfdrNode :: Text,
    -- | @field@ — the field name (always present).
    cfdrField :: Text,
    -- | @size@ — heap memory used by the field's fielddata cache,
    -- rendered by the server in the unit requested by @bytes@ (or a
    -- server-chosen humanised unit when @bytes@ is unset).
    cfdrSize :: Maybe (Bytes, CatBytesSize),
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'carOther' / 'calrOther'.
    cfdrOther :: Value
  }
  deriving stock (Eq, Show)

cfdrIdLens :: Lens' CatFielddataRow (Maybe Text)
cfdrIdLens = lens cfdrId (\x y -> x {cfdrId = y})

cfdrHostLens :: Lens' CatFielddataRow (Maybe Text)
cfdrHostLens = lens cfdrHost (\x y -> x {cfdrHost = y})

cfdrIpLens :: Lens' CatFielddataRow (Maybe Text)
cfdrIpLens = lens cfdrIp (\x y -> x {cfdrIp = y})

cfdrNodeLens :: Lens' CatFielddataRow Text
cfdrNodeLens = lens cfdrNode (\x y -> x {cfdrNode = y})

cfdrFieldLens :: Lens' CatFielddataRow Text
cfdrFieldLens = lens cfdrField (\x y -> x {cfdrField = y})

cfdrSizeLens :: Lens' CatFielddataRow (Maybe (Bytes, CatBytesSize))
cfdrSizeLens = lens cfdrSize (\x y -> x {cfdrSize = y})

cfdrOtherLens :: Lens' CatFielddataRow Value
cfdrOtherLens = lens cfdrOther (\x y -> x {cfdrOther = y})

instance FromJSON CatFielddataRow where
  parseJSON = withObject "CatFielddataRow" $ \o ->
    CatFielddataRow
      <$> o .:? "id"
      <*> o .:? "host"
      <*> o .:? "ip"
      <*> o .: "node"
      <*> o .: "field"
      <*> (o .:? "size" >>= traverse parseSize)
      <*> pure (Object o)
    where
      parseSize = parseAsString "size" parseCatSize

-- =========================================================================
-- @_cat\/nodeattrs@
-- =========================================================================
--
-- The @_cat\/nodeattrs@ endpoint lists custom node attributes (the
-- attributes that drive shard-allocation filtering, e.g.
-- @box_type@). See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-nodeattrs.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-nodeattrs/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including the
-- numeric @pid@ and @port@ — is rendered as a JSON string when
-- @format=json@ is set. The parsers below tolerate both the string form
-- and a native JSON scalar, matching the defensive parity established by
-- 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/nodeattrs@. Every documented column is enumerated; anything
-- else is captured verbatim by 'CatNodeattrsColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-nodeattrs.html>
data CatNodeattrsColumn
  = CatNodeattrsColNode
  | CatNodeattrsColId
  | CatNodeattrsColPid
  | CatNodeattrsColHost
  | CatNodeattrsColIp
  | CatNodeattrsColPort
  | CatNodeattrsColAttr
  | CatNodeattrsColValue
  | CatNodeattrsColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatNodeattrsColumn'. Used by
-- 'catNodeattrsOptionsParams' (for the @h@ parameter) and by
-- 'catNodeattrsSortSpecText' (for the @s@ parameter). Only the
-- canonical column names are enumerated here; cat also accepts short
-- aliases (e.g. @n@ for @node@, @i@ for @ip@, @po@ for @port@, and the
-- dotted aliases @attr.name@ \/ @attr.value@ — see
-- @GET /_cat\/nodeattrs?help@ for the full alias table) which callers
-- can pass verbatim via 'CatNodeattrsColOther'.
catNodeattrsColumnText :: CatNodeattrsColumn -> Text
catNodeattrsColumnText CatNodeattrsColNode = "node"
catNodeattrsColumnText CatNodeattrsColId = "id"
catNodeattrsColumnText CatNodeattrsColPid = "pid"
catNodeattrsColumnText CatNodeattrsColHost = "host"
catNodeattrsColumnText CatNodeattrsColIp = "ip"
catNodeattrsColumnText CatNodeattrsColPort = "port"
catNodeattrsColumnText CatNodeattrsColAttr = "attr"
catNodeattrsColumnText CatNodeattrsColValue = "value"
catNodeattrsColumnText (CatNodeattrsColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/nodeattrs@. Structurally identical to 'CatSortSpec' but
-- tied to 'CatNodeattrsColumn' so the column spaces can evolve
-- independently.
data CatNodeattrsSortSpec = CatNodeattrsSortSpec
  { catNodeattrsSortSpecColumn :: CatNodeattrsColumn,
    catNodeattrsSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatNodeattrsSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catNodeattrsSortSpecText :: CatNodeattrsSortSpec -> Text
catNodeattrsSortSpecText (CatNodeattrsSortSpec col mDir) =
  case mDir of
    Nothing -> catNodeattrsColumnText col
    Just dir -> catNodeattrsColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/nodeattrs@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-nodeattrs.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-nodeattrs/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatNodeattrsOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions' and 'CatAliasesOptions', the renderer below emits
-- @master_timeout@ for every backend (OS still accepts it as a
-- deprecated alias). A future bead may grow a per-backend override if
-- OS ever drops the alias.
data CatNodeattrsOptions = CatNodeattrsOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set (@node, host, ip,
    -- attr, value@) is decided by the server when this is 'Nothing'.
    cnaoColumns :: Maybe (NonEmpty CatNodeattrsColumn),
    -- | Return the help table instead of data. Informational only.
    cnaoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    cnaoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    cnaoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    cnaoSort :: Maybe (NonEmpty CatNodeattrsSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    cnaoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatNodeattrsOptions' with every parameter set to 'Nothing'.
-- Combined with @format=json@ always being added by
-- 'catNodeattrsOptionsParams', the resulting request is byte-identical
-- (modulo the cleaner @/_cat\/nodeattrs?format=json@ URL) to a
-- no-parameter call.
defaultCatNodeattrsOptions :: CatNodeattrsOptions
defaultCatNodeattrsOptions =
  CatNodeattrsOptions
    { cnaoColumns = Nothing,
      cnaoHelp = Nothing,
      cnaoLocal = Nothing,
      cnaoMasterTimeout = Nothing,
      cnaoSort = Nothing,
      cnaoVerbose = Nothing
    }

cnaoColumnsLens :: Lens' CatNodeattrsOptions (Maybe (NonEmpty CatNodeattrsColumn))
cnaoColumnsLens = lens cnaoColumns (\x y -> x {cnaoColumns = y})

cnaoHelpLens :: Lens' CatNodeattrsOptions (Maybe Bool)
cnaoHelpLens = lens cnaoHelp (\x y -> x {cnaoHelp = y})

cnaoLocalLens :: Lens' CatNodeattrsOptions (Maybe Bool)
cnaoLocalLens = lens cnaoLocal (\x y -> x {cnaoLocal = y})

cnaoMasterTimeoutLens :: Lens' CatNodeattrsOptions (Maybe (TimeUnits, Word32))
cnaoMasterTimeoutLens = lens cnaoMasterTimeout (\x y -> x {cnaoMasterTimeout = y})

cnaoSortLens :: Lens' CatNodeattrsOptions (Maybe (NonEmpty CatNodeattrsSortSpec))
cnaoSortLens = lens cnaoSort (\x y -> x {cnaoSort = y})

cnaoVerboseLens :: Lens' CatNodeattrsOptions (Maybe Bool)
cnaoVerboseLens = lens cnaoVerbose (\x y -> x {cnaoVerbose = y})

-- | Render 'CatNodeattrsOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatNodeattrsOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catNodeattrsOptionsParams :: CatNodeattrsOptions -> [(Text, Maybe Text)]
catNodeattrsOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> cnaoColumns opts,
        ("help",) . Just . boolQP <$> cnaoHelp opts,
        ("local",) . Just . boolQP <$> cnaoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> cnaoMasterTimeout opts,
        ("s",) . Just . renderSort <$> cnaoSort opts,
        ("v",) . Just . boolQP <$> cnaoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catNodeattrsColumnText . toList
    renderSort = T.intercalate "," . map catNodeattrsSortSpecText . toList

-- | Structured row of @GET /_cat\/nodeattrs?format=json@. Every
-- documented column is typed as 'Maybe'; anything the server adds in
-- future (or that surfaces under non-default options) is preserved
-- verbatim in 'cnarOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns, and because the default column
-- set (@node, host, ip, attr, value@) omits @id@, @pid@ and @port@ —
-- those only appear when explicitly requested via @h@.
data CatNodeattrsRow = CatNodeattrsRow
  { -- | @node@ — the node name.
    cnarNode :: Maybe Text,
    -- | @id@ — the unique node identifier.
    cnarId :: Maybe Text,
    -- | @pid@ — the operating-system process identifier.
    cnarPid :: Maybe Word32,
    -- | @host@ — network host of the node.
    cnarHost :: Maybe Text,
    -- | @ip@ — IP address of the node.
    cnarIp :: Maybe Text,
    -- | @port@ — bound transport port.
    cnarPort :: Maybe Word32,
    -- | @attr@ — the custom attribute name (e.g. @box_type@).
    cnarAttr :: Maybe Text,
    -- | @value@ — the custom attribute value.
    cnarValue :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther' / 'cfdrOther'.
    cnarOther :: Value
  }
  deriving stock (Eq, Show)

cnarNodeLens :: Lens' CatNodeattrsRow (Maybe Text)
cnarNodeLens = lens cnarNode (\x y -> x {cnarNode = y})

cnarIdLens :: Lens' CatNodeattrsRow (Maybe Text)
cnarIdLens = lens cnarId (\x y -> x {cnarId = y})

cnarPidLens :: Lens' CatNodeattrsRow (Maybe Word32)
cnarPidLens = lens cnarPid (\x y -> x {cnarPid = y})

cnarHostLens :: Lens' CatNodeattrsRow (Maybe Text)
cnarHostLens = lens cnarHost (\x y -> x {cnarHost = y})

cnarIpLens :: Lens' CatNodeattrsRow (Maybe Text)
cnarIpLens = lens cnarIp (\x y -> x {cnarIp = y})

cnarPortLens :: Lens' CatNodeattrsRow (Maybe Word32)
cnarPortLens = lens cnarPort (\x y -> x {cnarPort = y})

cnarAttrLens :: Lens' CatNodeattrsRow (Maybe Text)
cnarAttrLens = lens cnarAttr (\x y -> x {cnarAttr = y})

cnarValueLens :: Lens' CatNodeattrsRow (Maybe Text)
cnarValueLens = lens cnarValue (\x y -> x {cnarValue = y})

cnarOtherLens :: Lens' CatNodeattrsRow Value
cnarOtherLens = lens cnarOther (\x y -> x {cnarOther = y})

instance FromJSON CatNodeattrsRow where
  parseJSON = withObject "CatNodeattrsRow" $ \o ->
    CatNodeattrsRow
      <$> o .:? "node"
      <*> o .:? "id"
      <*> (o .:? "pid" >>= traverse parseWord32)
      <*> o .:? "host"
      <*> o .:? "ip"
      <*> (o .:? "port" >>= traverse parseWord32)
      <*> o .:? "attr"
      <*> o .:? "value"
      <*> pure (Object o)
    where
      parseWord32 = parseAsString "Word32" parseReadText

-- =========================================================================
-- @_cat\/repositories@
-- =========================================================================
--
-- The @_cat\/repositories@ endpoint lists snapshot repositories
-- registered on the cluster. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-repositories.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-repositories/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell is rendered as a
-- JSON string when @format=json@ is set. The parsers below tolerate
-- both the string form and a native JSON scalar (no numerics appear in
-- the default column set, but the @h@ parameter can pull in future
-- numeric columns), matching the defensive parity established by
-- 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/repositories@. Every documented column is enumerated;
-- anything else is captured verbatim by 'CatRepositoriesColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-repositories.html>
data CatRepositoriesColumn
  = CatRepositoriesColId
  | CatRepositoriesColType
  | CatRepositoriesColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatRepositoriesColumn'. Used by
-- 'catRepositoriesOptionsParams' (for the @h@ parameter) and by
-- 'catRepositoriesSortSpecText' (for the @s@ parameter). Only the
-- canonical column names are enumerated here; cat also accepts short
-- aliases which callers can pass verbatim via 'CatRepositoriesColOther'.
catRepositoriesColumnText :: CatRepositoriesColumn -> Text
catRepositoriesColumnText CatRepositoriesColId = "id"
catRepositoriesColumnText CatRepositoriesColType = "type"
catRepositoriesColumnText (CatRepositoriesColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/repositories@. Structurally identical to 'CatSortSpec' but
-- tied to 'CatRepositoriesColumn' so the column spaces can evolve
-- independently.
data CatRepositoriesSortSpec = CatRepositoriesSortSpec
  { catRepositoriesSortSpecColumn :: CatRepositoriesColumn,
    catRepositoriesSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatRepositoriesSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catRepositoriesSortSpecText :: CatRepositoriesSortSpec -> Text
catRepositoriesSortSpecText (CatRepositoriesSortSpec col mDir) =
  case mDir of
    Nothing -> catRepositoriesColumnText col
    Just dir -> catRepositoriesColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/repositories@. Every
-- parameter documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-repositories.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-repositories/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatRepositoriesOptions'
-- to reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions' and 'CatAliasesOptions', the renderer below emits
-- @master_timeout@ for every backend (OS still accepts it as a
-- deprecated alias). A future bead may grow a per-backend override if
-- OS ever drops the alias.
data CatRepositoriesOptions = CatRepositoriesOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set (@id, type@) is
    -- decided by the server when this is 'Nothing'.
    creoColumns :: Maybe (NonEmpty CatRepositoriesColumn),
    -- | Return the help table instead of data. Informational only.
    creoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    creoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    creoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    creoSort :: Maybe (NonEmpty CatRepositoriesSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    creoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatRepositoriesOptions' with every parameter set to 'Nothing'.
-- Combined with @format=json@ always being added by
-- 'catRepositoriesOptionsParams', the resulting request is byte-identical
-- (modulo the cleaner @/_cat\/repositories?format=json@ URL) to a
-- no-parameter call.
defaultCatRepositoriesOptions :: CatRepositoriesOptions
defaultCatRepositoriesOptions =
  CatRepositoriesOptions
    { creoColumns = Nothing,
      creoHelp = Nothing,
      creoLocal = Nothing,
      creoMasterTimeout = Nothing,
      creoSort = Nothing,
      creoVerbose = Nothing
    }

creoColumnsLens :: Lens' CatRepositoriesOptions (Maybe (NonEmpty CatRepositoriesColumn))
creoColumnsLens = lens creoColumns (\x y -> x {creoColumns = y})

creoHelpLens :: Lens' CatRepositoriesOptions (Maybe Bool)
creoHelpLens = lens creoHelp (\x y -> x {creoHelp = y})

creoLocalLens :: Lens' CatRepositoriesOptions (Maybe Bool)
creoLocalLens = lens creoLocal (\x y -> x {creoLocal = y})

creoMasterTimeoutLens :: Lens' CatRepositoriesOptions (Maybe (TimeUnits, Word32))
creoMasterTimeoutLens = lens creoMasterTimeout (\x y -> x {creoMasterTimeout = y})

creoSortLens :: Lens' CatRepositoriesOptions (Maybe (NonEmpty CatRepositoriesSortSpec))
creoSortLens = lens creoSort (\x y -> x {creoSort = y})

creoVerboseLens :: Lens' CatRepositoriesOptions (Maybe Bool)
creoVerboseLens = lens creoVerbose (\x y -> x {creoVerbose = y})

-- | Render 'CatRepositoriesOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatRepositoriesOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catRepositoriesOptionsParams :: CatRepositoriesOptions -> [(Text, Maybe Text)]
catRepositoriesOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> creoColumns opts,
        ("help",) . Just . boolQP <$> creoHelp opts,
        ("local",) . Just . boolQP <$> creoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> creoMasterTimeout opts,
        ("s",) . Just . renderSort <$> creoSort opts,
        ("v",) . Just . boolQP <$> creoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catRepositoriesColumnText . toList
    renderSort = T.intercalate "," . map catRepositoriesSortSpecText . toList

-- | Structured row of @GET /_cat\/repositories?format=json@. Every
-- documented column is typed; anything the server adds in future (or
-- that surfaces under non-default options) is preserved verbatim in
-- 'crrOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns.
data CatRepositoriesRow = CatRepositoriesRow
  { -- | @id@ — the unique repository identifier.
    crrId :: Maybe Text,
    -- | @type@ — the repository type (e.g. @fs@, @s3@, @gcs@).
    crrType :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther' / 'cnarOther'.
    crrOther :: Value
  }
  deriving stock (Eq, Show)

crrIdLens :: Lens' CatRepositoriesRow (Maybe Text)
crrIdLens = lens crrId (\x y -> x {crrId = y})

crrTypeLens :: Lens' CatRepositoriesRow (Maybe Text)
crrTypeLens = lens crrType (\x y -> x {crrType = y})

crrOtherLens :: Lens' CatRepositoriesRow Value
crrOtherLens = lens crrOther (\x y -> x {crrOther = y})

instance FromJSON CatRepositoriesRow where
  parseJSON = withObject "CatRepositoriesRow" $ \o ->
    CatRepositoriesRow
      <$> o .:? "id"
      <*> o .:? "type"
      <*> pure (Object o)

-- =========================================================================
-- @_cat\/shards@
-- =========================================================================
--
-- The @_cat\/shards@ endpoint lists the state of every primary and
-- replica shard in the cluster, optionally narrowed to a single index
-- (or index pattern) via @GET /_cat\/shards\/<index>@. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-shards.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-shards/ OS>.
--
-- The wire shape follows the rest of the cat family: every cell —
-- including numerics — is rendered as a JSON string when
-- @format=json@ is set, with @"-"@ used as the sentinel for \"not
-- applicable\" (e.g. the @node@ column of an unassigned shard). The
-- parsers below reuse the tolerant helpers ('parseAsString',
-- 'parseCatSize') established by 'CatIndicesRow' so that callers do
-- not have to care which renderer the server picked.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/shards@. The default column set emitted by ES is
-- @index, shard, prirep, state, docs, store, dataset, node@ (the
-- @dataset@ column is ES 8+ only); OpenSearch emits the same minus
-- @dataset@. Additional documented columns (e.g. @ip@, @sync_id@,
-- @unassigned.reason@, @recoverysource.type@) are not enumerated here
-- but can be passed through verbatim via 'CatShardsColOther'.
data CatShardsColumn
  = CatShardsColIndex
  | CatShardsColShard
  | CatShardsColPrirep
  | CatShardsColState
  | CatShardsColDocs
  | CatShardsColStore
  | CatShardsColDataset
  | CatShardsColNode
  | CatShardsColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatShardsColumn'. Used by
-- 'catShardsOptionsParams' (for the @h@ parameter) and by
-- 'catShardsSortSpecText' (for the @s@ parameter). Only the canonical
-- column names are enumerated here; cat also accepts short aliases
-- which callers can pass verbatim via 'CatShardsColOther'.
catShardsColumnText :: CatShardsColumn -> Text
catShardsColumnText CatShardsColIndex = "index"
catShardsColumnText CatShardsColShard = "shard"
catShardsColumnText CatShardsColPrirep = "prirep"
catShardsColumnText CatShardsColState = "state"
catShardsColumnText CatShardsColDocs = "docs"
catShardsColumnText CatShardsColStore = "store"
catShardsColumnText CatShardsColDataset = "dataset"
catShardsColumnText CatShardsColNode = "node"
catShardsColumnText (CatShardsColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/shards@. Structurally identical to 'CatSortSpec' but tied
-- to 'CatShardsColumn' so the column spaces can evolve independently.
data CatShardsSortSpec = CatShardsSortSpec
  { catShardsSortSpecColumn :: CatShardsColumn,
    catShardsSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatShardsSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catShardsSortSpecText :: CatShardsSortSpec -> Text
catShardsSortSpecText (CatShardsSortSpec col mDir) =
  case mDir of
    Nothing -> catShardsColumnText col
    Just dir -> catShardsColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/shards@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-shards.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-shards/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatShardsOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions' and 'CatRepositoriesOptions', the renderer below
-- emits @master_timeout@ for every backend (OS still accepts it as a
-- deprecated alias).
data CatShardsOptions = CatShardsOptions
  { -- | Unit used to render byte-sized columns (the @bytes@ parameter),
    -- e.g. @'CatBytesKb'@. Affects only display; the underlying byte
    -- count is unaffected. See 'CatBytesSize'.
    cshoBytes :: Maybe CatBytesSize,
    -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    cshoColumns :: Maybe (NonEmpty CatShardsColumn),
    -- | Return the help table instead of data. Informational only.
    cshoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    cshoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    cshoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    cshoSort :: Maybe (NonEmpty CatShardsSortSpec),
    -- | Unit used to render time-valued columns (the @time@ parameter),
    -- e.g. @('TimeUnitSeconds', 5)@ renders as @5s@.
    cshoTime :: Maybe (TimeUnits, Word32),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    cshoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatShardsOptions' with every parameter set to 'Nothing'. Combined
-- with @format=json@ always being added by 'catShardsOptionsParams',
-- the resulting request is byte-identical (modulo the cleaner
-- @/_cat\/shards?format=json@ URL) to a no-parameter call.
defaultCatShardsOptions :: CatShardsOptions
defaultCatShardsOptions =
  CatShardsOptions
    { cshoBytes = Nothing,
      cshoColumns = Nothing,
      cshoHelp = Nothing,
      cshoLocal = Nothing,
      cshoMasterTimeout = Nothing,
      cshoSort = Nothing,
      cshoTime = Nothing,
      cshoVerbose = Nothing
    }

cshoBytesLens :: Lens' CatShardsOptions (Maybe CatBytesSize)
cshoBytesLens = lens cshoBytes (\x y -> x {cshoBytes = y})

cshoColumnsLens :: Lens' CatShardsOptions (Maybe (NonEmpty CatShardsColumn))
cshoColumnsLens = lens cshoColumns (\x y -> x {cshoColumns = y})

cshoHelpLens :: Lens' CatShardsOptions (Maybe Bool)
cshoHelpLens = lens cshoHelp (\x y -> x {cshoHelp = y})

cshoLocalLens :: Lens' CatShardsOptions (Maybe Bool)
cshoLocalLens = lens cshoLocal (\x y -> x {cshoLocal = y})

cshoMasterTimeoutLens :: Lens' CatShardsOptions (Maybe (TimeUnits, Word32))
cshoMasterTimeoutLens = lens cshoMasterTimeout (\x y -> x {cshoMasterTimeout = y})

cshoSortLens :: Lens' CatShardsOptions (Maybe (NonEmpty CatShardsSortSpec))
cshoSortLens = lens cshoSort (\x y -> x {cshoSort = y})

cshoTimeLens :: Lens' CatShardsOptions (Maybe (TimeUnits, Word32))
cshoTimeLens = lens cshoTime (\x y -> x {cshoTime = y})

cshoVerboseLens :: Lens' CatShardsOptions (Maybe Bool)
cshoVerboseLens = lens cshoVerbose (\x y -> x {cshoVerbose = y})

-- | Render 'CatShardsOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatShardsOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catShardsOptionsParams :: CatShardsOptions -> [(Text, Maybe Text)]
catShardsOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("bytes",) . Just . catBytesSizeText <$> cshoBytes opts,
        ("h",) . Just . renderColumns <$> cshoColumns opts,
        ("help",) . Just . boolQP <$> cshoHelp opts,
        ("local",) . Just . boolQP <$> cshoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> cshoMasterTimeout opts,
        ("s",) . Just . renderSort <$> cshoSort opts,
        ("time",) . Just . renderDuration <$> cshoTime opts,
        ("v",) . Just . boolQP <$> cshoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catShardsColumnText . toList
    renderSort = T.intercalate "," . map catShardsSortSpecText . toList

-- | Structured row of @GET /_cat\/shards?format=json@. Every default
-- column is typed; anything the server adds in future (or that
-- surfaces under non-default options) is preserved verbatim in
-- 'csrOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns, and because unassigned shards
-- emit @"-"@ sentinels for columns like @node@ that do not apply.
data CatShardsRow = CatShardsRow
  { -- | @index@ — the name of the index the shard belongs to.
    csrIndex :: Maybe Text,
    -- | @shard@ — the shard number (a non-negative integer).
    csrShard :: Maybe Word32,
    -- | @prirep@ — @p@ for primary, @r@ for replica. Kept as 'Text'
    -- -- with the @p@\/@r@ convention documented by both ES and OS --
    -- so the column space can evolve without a typed wrapper.
    csrPrirep :: Maybe Text,
    -- | @state@ — @STARTED@, @RELOCATING@, @INITIALIZING@, or
    -- @UNASSIGNED@. Kept as 'Text' for the same forward-compat
    -- reason as 'csrPrirep'.
    csrState :: Maybe Text,
    -- | @docs@ — the number of documents in the shard. The @"-"@
    -- sentinel is preserved as 'Nothing' (e.g. for unassigned
    -- shards).
    csrDocs :: Maybe Int64,
    -- | @store@ — the shard size on disk, parsed via 'parseCatSize'.
    -- The unit pairs the @bytes@ URI parameter with the server-chosen
    -- humanised suffix; use 'catSizeInBytes' to normalise.
    csrStore :: Maybe (Bytes, CatBytesSize),
    -- | @dataset@ — the dataset type (ES 8+ only; absent on OS and
    -- on older ES versions).
    csrDataset :: Maybe Text,
    -- | @node@ — the node name the shard is allocated to, or
    -- 'Nothing' when the shard is unassigned.
    csrNode :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther' / 'crrOther'.
    csrOther :: Value
  }
  deriving stock (Eq, Show)

csrIndexLens :: Lens' CatShardsRow (Maybe Text)
csrIndexLens = lens csrIndex (\x y -> x {csrIndex = y})

csrShardLens :: Lens' CatShardsRow (Maybe Word32)
csrShardLens = lens csrShard (\x y -> x {csrShard = y})

csrPrirepLens :: Lens' CatShardsRow (Maybe Text)
csrPrirepLens = lens csrPrirep (\x y -> x {csrPrirep = y})

csrStateLens :: Lens' CatShardsRow (Maybe Text)
csrStateLens = lens csrState (\x y -> x {csrState = y})

csrDocsLens :: Lens' CatShardsRow (Maybe Int64)
csrDocsLens = lens csrDocs (\x y -> x {csrDocs = y})

csrStoreLens :: Lens' CatShardsRow (Maybe (Bytes, CatBytesSize))
csrStoreLens = lens csrStore (\x y -> x {csrStore = y})

csrDatasetLens :: Lens' CatShardsRow (Maybe Text)
csrDatasetLens = lens csrDataset (\x y -> x {csrDataset = y})

csrNodeLens :: Lens' CatShardsRow (Maybe Text)
csrNodeLens = lens csrNode (\x y -> x {csrNode = y})

csrOtherLens :: Lens' CatShardsRow Value
csrOtherLens = lens csrOther (\x y -> x {csrOther = y})

instance FromJSON CatShardsRow where
  parseJSON = withObject "CatShardsRow" $ \o ->
    CatShardsRow
      <$> o .:? "index"
      <*> (o .:? "shard" >>= optionalParse parseWord32)
      <*> o .:? "prirep"
      <*> o .:? "state"
      <*> (o .:? "docs" >>= optionalParse parseInt64)
      <*> (o .:? "store" >>= optionalParse parseSize)
      <*> o .:? "dataset"
      <*> dashText "node" o
      <*> pure (Object o)
    where
      parseWord32 = parseAsString "Word32" parseReadText
      parseInt64 = parseAsString "Int64" parseReadText
      parseSize = parseAsString "store" parseCatSize
      -- Cat emits @"-"@ as the sentinel for \"not applicable\". For
      -- @_cat\/shards@ this is documented for @docs@, @store@ (numeric
      -- columns an unassigned shard has no value for), and @node@ (no
      -- node is assigned). Treat the sentinel the same as a missing
      -- key rather than failing the row's parser (numeric) or
      -- surfacing it to the caller (text).
      optionalParse :: (Value -> Parser a) -> Maybe Value -> Parser (Maybe a)
      optionalParse _ Nothing = pure Nothing
      optionalParse _ (Just (String "-")) = pure Nothing
      optionalParse p (Just v) = Just <$> p v
      dashText :: Key -> Object -> Parser (Maybe Text)
      dashText name obj = do
        mT <- obj .:? name
        pure $ case mT of
          Just "-" -> Nothing
          other -> other

-- =========================================================================
-- @_cat\/tasks@
-- =========================================================================
--
-- The @_cat\/tasks@ endpoint lists the tasks currently executing on the
-- cluster. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-tasks.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-tasks/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell is rendered as a
-- JSON string when @format=json@ is set. The result list is empty when
-- the cluster is idle.

-- | A column accepted by the @h@ (header) URI parameter of
-- @_cat\/tasks@. Every documented column is enumerated; anything else
-- is captured verbatim by 'CatTasksColOther'. The ES default column
-- set is wider than the OS default; @id@, @node_id@, @port@,
-- @version@, @x_opaque_id@, @description@ and @running_time_ns@ are
-- ES-only on newer versions and absent on OS.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-tasks.html>
data CatTasksColumn
  = CatTasksColId
  | CatTasksColAction
  | CatTasksColTaskId
  | CatTasksColParentTaskId
  | CatTasksColType
  | CatTasksColStartTime
  | CatTasksColTimestamp
  | CatTasksColRunningTime
  | CatTasksColRunningTimeNs
  | CatTasksColNodeId
  | CatTasksColIp
  | CatTasksColPort
  | CatTasksColNode
  | CatTasksColVersion
  | CatTasksColXOpaqueId
  | CatTasksColDescription
  | CatTasksColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatTasksColumn'. Used by 'catTasksOptionsParams'
-- (for the @h@ parameter) and by 'catTasksSortSpecText' (for the @s@
-- parameter). Only the canonical column names are enumerated here; cat
-- also accepts short aliases which callers can pass verbatim via
-- 'CatTasksColOther'.
catTasksColumnText :: CatTasksColumn -> Text
catTasksColumnText CatTasksColId = "id"
catTasksColumnText CatTasksColAction = "action"
catTasksColumnText CatTasksColTaskId = "task_id"
catTasksColumnText CatTasksColParentTaskId = "parent_task_id"
catTasksColumnText CatTasksColType = "type"
catTasksColumnText CatTasksColStartTime = "start_time"
catTasksColumnText CatTasksColTimestamp = "timestamp"
catTasksColumnText CatTasksColRunningTime = "running_time"
catTasksColumnText CatTasksColRunningTimeNs = "running_time_ns"
catTasksColumnText CatTasksColNodeId = "node_id"
catTasksColumnText CatTasksColIp = "ip"
catTasksColumnText CatTasksColPort = "port"
catTasksColumnText CatTasksColNode = "node"
catTasksColumnText CatTasksColVersion = "version"
catTasksColumnText CatTasksColXOpaqueId = "x_opaque_id"
catTasksColumnText CatTasksColDescription = "description"
catTasksColumnText (CatTasksColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/tasks@. Structurally identical to 'CatSortSpec' but tied to
-- 'CatTasksColumn' so the column spaces can evolve independently.
data CatTasksSortSpec = CatTasksSortSpec
  { catTasksSortSpecColumn :: CatTasksColumn,
    catTasksSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatTasksSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catTasksSortSpecText :: CatTasksSortSpec -> Text
catTasksSortSpecText (CatTasksSortSpec col mDir) =
  case mDir of
    Nothing -> catTasksColumnText col
    Just dir -> catTasksColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/tasks@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-tasks.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-tasks/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatTasksOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions' and 'CatAliasesOptions', the renderer below emits
-- @master_timeout@ for every backend (OS still accepts it as a
-- deprecated alias). A future bead may grow a per-backend override if
-- OS ever drops the alias.
data CatTasksOptions = CatTasksOptions
  { -- | Comma-separated list of task actions (the @actions@ parameter)
    -- used to filter the result, e.g. @cluster:monitor\/tasks\/lists*@.
    cttoActions :: Maybe (NonEmpty Text),
    -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    cttoColumns :: Maybe (NonEmpty CatTasksColumn),
    -- | Whether to return detailed task descriptions (the @detailed@
    -- parameter). When @true@ the @description@ column is populated
    -- for user-defined tasks.
    cttoDetailed :: Maybe Bool,
    -- | Return the help table instead of data. Informational only.
    cttoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    cttoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    cttoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated list of node IDs or names (the @nodes@
    -- parameter) used to filter the result.
    cttoNodes :: Maybe (NonEmpty Text),
    -- | The task identifier of the parent task (the @parent_task_id@
    -- parameter). Format is @\<node_id\>:\<seq\>@.
    cttoParentTaskId :: Maybe Text,
    -- | Comma-separated sort specifiers (the @s@ parameter).
    cttoSort :: Maybe (NonEmpty CatTasksSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    cttoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatTasksOptions' with every parameter set to 'Nothing'. Combined
-- with @format=json@ always being added by 'catTasksOptionsParams', the
-- resulting request is byte-identical (modulo the cleaner
-- @/_cat\/tasks?format=json@ URL) to a no-parameter call.
defaultCatTasksOptions :: CatTasksOptions
defaultCatTasksOptions =
  CatTasksOptions
    { cttoActions = Nothing,
      cttoColumns = Nothing,
      cttoDetailed = Nothing,
      cttoHelp = Nothing,
      cttoLocal = Nothing,
      cttoMasterTimeout = Nothing,
      cttoNodes = Nothing,
      cttoParentTaskId = Nothing,
      cttoSort = Nothing,
      cttoVerbose = Nothing
    }

cttoActionsLens :: Lens' CatTasksOptions (Maybe (NonEmpty Text))
cttoActionsLens = lens cttoActions (\x y -> x {cttoActions = y})

cttoColumnsLens :: Lens' CatTasksOptions (Maybe (NonEmpty CatTasksColumn))
cttoColumnsLens = lens cttoColumns (\x y -> x {cttoColumns = y})

cttoDetailedLens :: Lens' CatTasksOptions (Maybe Bool)
cttoDetailedLens = lens cttoDetailed (\x y -> x {cttoDetailed = y})

cttoHelpLens :: Lens' CatTasksOptions (Maybe Bool)
cttoHelpLens = lens cttoHelp (\x y -> x {cttoHelp = y})

cttoLocalLens :: Lens' CatTasksOptions (Maybe Bool)
cttoLocalLens = lens cttoLocal (\x y -> x {cttoLocal = y})

cttoMasterTimeoutLens :: Lens' CatTasksOptions (Maybe (TimeUnits, Word32))
cttoMasterTimeoutLens = lens cttoMasterTimeout (\x y -> x {cttoMasterTimeout = y})

cttoNodesLens :: Lens' CatTasksOptions (Maybe (NonEmpty Text))
cttoNodesLens = lens cttoNodes (\x y -> x {cttoNodes = y})

cttoParentTaskIdLens :: Lens' CatTasksOptions (Maybe Text)
cttoParentTaskIdLens = lens cttoParentTaskId (\x y -> x {cttoParentTaskId = y})

cttoSortLens :: Lens' CatTasksOptions (Maybe (NonEmpty CatTasksSortSpec))
cttoSortLens = lens cttoSort (\x y -> x {cttoSort = y})

cttoVerboseLens :: Lens' CatTasksOptions (Maybe Bool)
cttoVerboseLens = lens cttoVerbose (\x y -> x {cttoVerbose = y})

-- | Render 'CatTasksOptions' as a list of @(key, value)@ pairs suitable
-- for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatTasksOptions' emits only the always-required @format=json@
-- entry. The order is stable but /unspecified/; callers should treat
-- the result as a set.
catTasksOptionsParams :: CatTasksOptions -> [(Text, Maybe Text)]
catTasksOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("actions",) . Just . renderList <$> cttoActions opts,
        ("h",) . Just . renderColumns <$> cttoColumns opts,
        ("detailed",) . Just . boolQP <$> cttoDetailed opts,
        ("help",) . Just . boolQP <$> cttoHelp opts,
        ("local",) . Just . boolQP <$> cttoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> cttoMasterTimeout opts,
        ("nodes",) . Just . renderList <$> cttoNodes opts,
        ("parent_task_id",) . Just <$> cttoParentTaskId opts,
        ("s",) . Just . renderSort <$> cttoSort opts,
        ("v",) . Just . boolQP <$> cttoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderList = T.intercalate "," . toList
    renderColumns = T.intercalate "," . map catTasksColumnText . toList
    renderSort = T.intercalate "," . map catTasksSortSpecText . toList

-- | Structured row of @GET /_cat\/tasks?format=json@. Every default
-- column documented by ES is typed; anything the server adds in future
-- (or that surfaces under non-default options) is preserved verbatim in
-- 'ctrrOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns. Every cell is rendered as a JSON
-- string by the server, including the numerically-valued @start_time@
-- (epoch millis) and @running_time_ns@ (nanos) columns; both are kept
-- as 'Text' here so the parser does not impose a precision. Callers
-- may parse further with e.g. @'Data.Read.readMaybe' . 'Data.Text.unpack'@.
data CatTasksRow = CatTasksRow
  { -- | @id@ — the node-local task sequence number. ES only.
    ctrrId :: Maybe Text,
    -- | @action@ — the task action name (e.g.
    -- @cluster:monitor\/tasks\/lists[n]@).
    ctrrAction :: Maybe Text,
    -- | @task_id@ — the cluster-unique task identifier in
    -- @\<node_id\>:\<seq\>@ form.
    ctrrTaskId :: Maybe Text,
    -- | @parent_task_id@ — the parent task identifier, or @"-"@ when the
    -- task has no parent.
    ctrrParentTaskId :: Maybe Text,
    -- | @type@ — the task transport type (e.g. @transport@, @direct@).
    ctrrType :: Maybe Text,
    -- | @start_time@ — the task start time as epoch millis (string).
    ctrrStartTime :: Maybe Text,
    -- | @timestamp@ — the task start time as @HH:MM:SS@.
    ctrrTimestamp :: Maybe Text,
    -- | @running_time@ — the task wall-clock duration with unit suffix
    -- (e.g. @"44.1micros"@, @"489.5ms"@).
    ctrrRunningTime :: Maybe Text,
    -- | @running_time_ns@ — the task duration in nanoseconds (string of
    -- digits). ES only.
    ctrrRunningTimeNs :: Maybe Text,
    -- | @node_id@ — the unique node identifier. ES only.
    ctrrNodeId :: Maybe Text,
    -- | @ip@ — the node's address as @IP:port@.
    ctrrIp :: Maybe Text,
    -- | @port@ — the node's publish port. ES only.
    ctrrPort :: Maybe Text,
    -- | @node@ — the node name.
    ctrrNode :: Maybe Text,
    -- | @version@ — the node's ES version. ES only.
    ctrrVersion :: Maybe Text,
    -- | @x_opaque_id@ — the X-Opaque-ID header of the request, if any.
    -- ES only.
    ctrrXOpaqueId :: Maybe Text,
    -- | @description@ — the detailed task description (only populated
    -- when the @detailed@ parameter is set). ES only.
    ctrrDescription :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther' / 'crrOther'.
    ctrrOther :: Value
  }
  deriving stock (Eq, Show)

ctrrIdLens :: Lens' CatTasksRow (Maybe Text)
ctrrIdLens = lens ctrrId (\x y -> x {ctrrId = y})

ctrrActionLens :: Lens' CatTasksRow (Maybe Text)
ctrrActionLens = lens ctrrAction (\x y -> x {ctrrAction = y})

ctrrTaskIdLens :: Lens' CatTasksRow (Maybe Text)
ctrrTaskIdLens = lens ctrrTaskId (\x y -> x {ctrrTaskId = y})

ctrrParentTaskIdLens :: Lens' CatTasksRow (Maybe Text)
ctrrParentTaskIdLens = lens ctrrParentTaskId (\x y -> x {ctrrParentTaskId = y})

ctrrTypeLens :: Lens' CatTasksRow (Maybe Text)
ctrrTypeLens = lens ctrrType (\x y -> x {ctrrType = y})

ctrrStartTimeLens :: Lens' CatTasksRow (Maybe Text)
ctrrStartTimeLens = lens ctrrStartTime (\x y -> x {ctrrStartTime = y})

ctrrTimestampLens :: Lens' CatTasksRow (Maybe Text)
ctrrTimestampLens = lens ctrrTimestamp (\x y -> x {ctrrTimestamp = y})

ctrrRunningTimeLens :: Lens' CatTasksRow (Maybe Text)
ctrrRunningTimeLens = lens ctrrRunningTime (\x y -> x {ctrrRunningTime = y})

ctrrRunningTimeNsLens :: Lens' CatTasksRow (Maybe Text)
ctrrRunningTimeNsLens = lens ctrrRunningTimeNs (\x y -> x {ctrrRunningTimeNs = y})

ctrrNodeIdLens :: Lens' CatTasksRow (Maybe Text)
ctrrNodeIdLens = lens ctrrNodeId (\x y -> x {ctrrNodeId = y})

ctrrIpLens :: Lens' CatTasksRow (Maybe Text)
ctrrIpLens = lens ctrrIp (\x y -> x {ctrrIp = y})

ctrrPortLens :: Lens' CatTasksRow (Maybe Text)
ctrrPortLens = lens ctrrPort (\x y -> x {ctrrPort = y})

ctrrNodeLens :: Lens' CatTasksRow (Maybe Text)
ctrrNodeLens = lens ctrrNode (\x y -> x {ctrrNode = y})

ctrrVersionLens :: Lens' CatTasksRow (Maybe Text)
ctrrVersionLens = lens ctrrVersion (\x y -> x {ctrrVersion = y})

ctrrXOpaqueIdLens :: Lens' CatTasksRow (Maybe Text)
ctrrXOpaqueIdLens = lens ctrrXOpaqueId (\x y -> x {ctrrXOpaqueId = y})

ctrrDescriptionLens :: Lens' CatTasksRow (Maybe Text)
ctrrDescriptionLens = lens ctrrDescription (\x y -> x {ctrrDescription = y})

ctrrOtherLens :: Lens' CatTasksRow Value
ctrrOtherLens = lens ctrrOther (\x y -> x {ctrrOther = y})

instance FromJSON CatTasksRow where
  parseJSON = withObject "CatTasksRow" $ \o ->
    CatTasksRow
      <$> o .:? "id"
      <*> o .:? "action"
      <*> o .:? "task_id"
      <*> o .:? "parent_task_id"
      <*> o .:? "type"
      <*> o .:? "start_time"
      <*> o .:? "timestamp"
      <*> o .:? "running_time"
      <*> o .:? "running_time_ns"
      <*> o .:? "node_id"
      <*> o .:? "ip"
      <*> o .:? "port"
      <*> o .:? "node"
      <*> o .:? "version"
      <*> o .:? "x_opaque_id"
      <*> o .:? "description"
      <*> pure (Object o)

-- =========================================================================
-- @_cat\/snapshots@
-- =========================================================================
--
-- The @_cat\/snapshots@ endpoint lists the snapshots stored in one or
-- more snapshot repositories. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-snapshots.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-snapshots/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell is rendered as a
-- JSON string when @format=json@ is set, including the numerically
-- concept-typed @start_epoch@\/@end_epoch@ (epoch seconds) and
-- @successful_shards@\/@failed_shards@\/@total_shards@ counts. The
-- result list is empty when the repository holds no snapshots.

-- | A column accepted by the @h@ (header) URI parameter of
-- @_cat\/snapshots@. Every documented column is enumerated; anything
-- else is captured verbatim by 'CatSnapshotsColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-snapshots.html>
data CatSnapshotsColumn
  = CatSnapshotsColId
  | CatSnapshotsColRepository
  | CatSnapshotsColStatus
  | CatSnapshotsColStartEpoch
  | CatSnapshotsColStartTime
  | CatSnapshotsColEndEpoch
  | CatSnapshotsColEndTime
  | CatSnapshotsColDuration
  | CatSnapshotsColIndices
  | CatSnapshotsColSuccessfulShards
  | CatSnapshotsColFailedShards
  | CatSnapshotsColTotalShards
  | CatSnapshotsColReason
  | CatSnapshotsColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatSnapshotsColumn'. Used by
-- 'catSnapshotsOptionsParams' (for the @h@ parameter) and by
-- 'catSnapshotsSortSpecText' (for the @s@ parameter). Only the
-- canonical column names are enumerated here; cat also accepts short
-- aliases (e.g. @re@ for @repository@, @ste@ for @start_epoch@) which
-- callers can pass verbatim via 'CatSnapshotsColOther'.
catSnapshotsColumnText :: CatSnapshotsColumn -> Text
catSnapshotsColumnText CatSnapshotsColId = "id"
catSnapshotsColumnText CatSnapshotsColRepository = "repository"
catSnapshotsColumnText CatSnapshotsColStatus = "status"
catSnapshotsColumnText CatSnapshotsColStartEpoch = "start_epoch"
catSnapshotsColumnText CatSnapshotsColStartTime = "start_time"
catSnapshotsColumnText CatSnapshotsColEndEpoch = "end_epoch"
catSnapshotsColumnText CatSnapshotsColEndTime = "end_time"
catSnapshotsColumnText CatSnapshotsColDuration = "duration"
catSnapshotsColumnText CatSnapshotsColIndices = "indices"
catSnapshotsColumnText CatSnapshotsColSuccessfulShards = "successful_shards"
catSnapshotsColumnText CatSnapshotsColFailedShards = "failed_shards"
catSnapshotsColumnText CatSnapshotsColTotalShards = "total_shards"
catSnapshotsColumnText CatSnapshotsColReason = "reason"
catSnapshotsColumnText (CatSnapshotsColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/snapshots@. Structurally identical to 'CatSortSpec' but
-- tied to 'CatSnapshotsColumn' so the column spaces can evolve
-- independently.
data CatSnapshotsSortSpec = CatSnapshotsSortSpec
  { catSnapshotsSortSpecColumn :: CatSnapshotsColumn,
    catSnapshotsSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatSnapshotsSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catSnapshotsSortSpecText :: CatSnapshotsSortSpec -> Text
catSnapshotsSortSpecText (CatSnapshotsSortSpec col mDir) =
  case mDir of
    Nothing -> catSnapshotsColumnText col
    Just dir -> catSnapshotsColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/snapshots@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-snapshots.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-snapshots/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatSnapshotsOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions' and 'CatAliasesOptions', the renderer below emits
-- @master_timeout@ for every backend (OS still accepts it as a
-- deprecated alias). A future bead may grow a per-backend override if
-- OS ever drops the alias.
data CatSnapshotsOptions = CatSnapshotsOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    csnoColumns :: Maybe (NonEmpty CatSnapshotsColumn),
    -- | Return the help table instead of data. Informational only.
    csnoHelp :: Maybe Bool,
    -- | Whether to omit unavailable snapshots from the response (the
    -- @ignore_unavailable@ parameter).
    csnoIgnoreUnavailable :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    csnoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    csnoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    csnoSort :: Maybe (NonEmpty CatSnapshotsSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    csnoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatSnapshotsOptions' with every parameter set to 'Nothing'.
-- Combined with @format=json@ always being added by
-- 'catSnapshotsOptionsParams', the resulting request is byte-identical
-- (modulo the cleaner @/_cat\/snapshots?format=json@ URL) to a
-- no-parameter call.
defaultCatSnapshotsOptions :: CatSnapshotsOptions
defaultCatSnapshotsOptions =
  CatSnapshotsOptions
    { csnoColumns = Nothing,
      csnoHelp = Nothing,
      csnoIgnoreUnavailable = Nothing,
      csnoLocal = Nothing,
      csnoMasterTimeout = Nothing,
      csnoSort = Nothing,
      csnoVerbose = Nothing
    }

csnoColumnsLens :: Lens' CatSnapshotsOptions (Maybe (NonEmpty CatSnapshotsColumn))
csnoColumnsLens = lens csnoColumns (\x y -> x {csnoColumns = y})

csnoHelpLens :: Lens' CatSnapshotsOptions (Maybe Bool)
csnoHelpLens = lens csnoHelp (\x y -> x {csnoHelp = y})

csnoIgnoreUnavailableLens :: Lens' CatSnapshotsOptions (Maybe Bool)
csnoIgnoreUnavailableLens = lens csnoIgnoreUnavailable (\x y -> x {csnoIgnoreUnavailable = y})

csnoLocalLens :: Lens' CatSnapshotsOptions (Maybe Bool)
csnoLocalLens = lens csnoLocal (\x y -> x {csnoLocal = y})

csnoMasterTimeoutLens :: Lens' CatSnapshotsOptions (Maybe (TimeUnits, Word32))
csnoMasterTimeoutLens = lens csnoMasterTimeout (\x y -> x {csnoMasterTimeout = y})

csnoSortLens :: Lens' CatSnapshotsOptions (Maybe (NonEmpty CatSnapshotsSortSpec))
csnoSortLens = lens csnoSort (\x y -> x {csnoSort = y})

csnoVerboseLens :: Lens' CatSnapshotsOptions (Maybe Bool)
csnoVerboseLens = lens csnoVerbose (\x y -> x {csnoVerbose = y})

-- | Render 'CatSnapshotsOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatSnapshotsOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catSnapshotsOptionsParams :: CatSnapshotsOptions -> [(Text, Maybe Text)]
catSnapshotsOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> csnoColumns opts,
        ("help",) . Just . boolQP <$> csnoHelp opts,
        ("ignore_unavailable",) . Just . boolQP <$> csnoIgnoreUnavailable opts,
        ("local",) . Just . boolQP <$> csnoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> csnoMasterTimeout opts,
        ("s",) . Just . renderSort <$> csnoSort opts,
        ("v",) . Just . boolQP <$> csnoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catSnapshotsColumnText . toList
    renderSort = T.intercalate "," . map catSnapshotsSortSpecText . toList

-- | Structured row of @GET /_cat\/snapshots?format=json@. Every
-- default column documented by ES is typed; anything the server adds
-- in future (or that surfaces under non-default options) is preserved
-- verbatim in 'csnrOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns. Every cell is rendered as a JSON
-- string by the server, including the numerically-valued
-- @start_epoch@\/@end_epoch@ (epoch seconds) and shard-count columns;
-- all are kept as 'Text' here so the parser does not impose a
-- precision (mirroring 'CatRepositoriesRow' and 'CatTasksRow').
-- Callers may parse further with e.g.
-- @'Data.Read.readMaybe' . 'Data.Text.unpack'@.
data CatSnapshotsRow = CatSnapshotsRow
  { -- | @id@ — the snapshot identifier.
    csnrId :: Maybe Text,
    -- | @repository@ — the repository name.
    csnrRepository :: Maybe Text,
    -- | @status@ — the snapshot status (e.g. @SUCCESS@, @FAILED@,
    -- @IN_PROGRESS@, @PARTIAL@, @INCOMPATIBLE@).
    csnrStatus :: Maybe Text,
    -- | @start_epoch@ — the snapshot start time as epoch seconds
    -- (string of digits).
    csnrStartEpoch :: Maybe Text,
    -- | @start_time@ — the snapshot start time as @HH:MM:SS@.
    csnrStartTime :: Maybe Text,
    -- | @end_epoch@ — the snapshot end time as epoch seconds (string of
    -- digits).
    csnrEndEpoch :: Maybe Text,
    -- | @end_time@ — the snapshot end time as @HH:MM:SS@.
    csnrEndTime :: Maybe Text,
    -- | @duration@ — the snapshot wall-clock duration with unit suffix
    -- (e.g. @"4.6m"@, @"12.5s"@).
    csnrDuration :: Maybe Text,
    -- | @indices@ — the number of indices in the snapshot (string of
    -- digits).
    csnrIndices :: Maybe Text,
    -- | @successful_shards@ — the number of shards snapshotted
    -- successfully (string of digits).
    csnrSuccessfulShards :: Maybe Text,
    -- | @failed_shards@ — the number of shards that failed (string of
    -- digits).
    csnrFailedShards :: Maybe Text,
    -- | @total_shards@ — the total number of shards in the snapshot
    -- (string of digits).
    csnrTotalShards :: Maybe Text,
    -- | @reason@ — the failure reason for @FAILED@\/@PARTIAL@ snapshots.
    csnrReason :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'crrOther' / 'ctrrOther'.
    csnrOther :: Value
  }
  deriving stock (Eq, Show)

csnrIdLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrIdLens = lens csnrId (\x y -> x {csnrId = y})

csnrRepositoryLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrRepositoryLens = lens csnrRepository (\x y -> x {csnrRepository = y})

csnrStatusLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrStatusLens = lens csnrStatus (\x y -> x {csnrStatus = y})

csnrStartEpochLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrStartEpochLens = lens csnrStartEpoch (\x y -> x {csnrStartEpoch = y})

csnrStartTimeLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrStartTimeLens = lens csnrStartTime (\x y -> x {csnrStartTime = y})

csnrEndEpochLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrEndEpochLens = lens csnrEndEpoch (\x y -> x {csnrEndEpoch = y})

csnrEndTimeLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrEndTimeLens = lens csnrEndTime (\x y -> x {csnrEndTime = y})

csnrDurationLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrDurationLens = lens csnrDuration (\x y -> x {csnrDuration = y})

csnrIndicesLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrIndicesLens = lens csnrIndices (\x y -> x {csnrIndices = y})

csnrSuccessfulShardsLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrSuccessfulShardsLens = lens csnrSuccessfulShards (\x y -> x {csnrSuccessfulShards = y})

csnrFailedShardsLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrFailedShardsLens = lens csnrFailedShards (\x y -> x {csnrFailedShards = y})

csnrTotalShardsLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrTotalShardsLens = lens csnrTotalShards (\x y -> x {csnrTotalShards = y})

csnrReasonLens :: Lens' CatSnapshotsRow (Maybe Text)
csnrReasonLens = lens csnrReason (\x y -> x {csnrReason = y})

csnrOtherLens :: Lens' CatSnapshotsRow Value
csnrOtherLens = lens csnrOther (\x y -> x {csnrOther = y})

instance FromJSON CatSnapshotsRow where
  parseJSON = withObject "CatSnapshotsRow" $ \o ->
    CatSnapshotsRow
      <$> o .:? "id"
      <*> o .:? "repository"
      <*> o .:? "status"
      <*> o .:? "start_epoch"
      <*> o .:? "start_time"
      <*> o .:? "end_epoch"
      <*> o .:? "end_time"
      <*> o .:? "duration"
      <*> o .:? "indices"
      <*> o .:? "successful_shards"
      <*> o .:? "failed_shards"
      <*> o .:? "total_shards"
      <*> o .:? "reason"
      <*> pure (Object o)

-- =========================================================================
-- @_cat\/nodes@
-- =========================================================================
--
-- The @_cat\/nodes@ endpoint lists the cluster's topology: one row per
-- node with its identity, resource usage, and elected-master flag. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-nodes.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-nodes/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell — including
-- numerics — is rendered as a JSON string when @format=json@ is set,
-- with @"*"@\/@"-"@ used as the cat sentinel for the @master@ column
-- (the elected master emits @"*"@, every other node emits @"-"@). The
-- parsers below tolerate both the string form and a native JSON scalar,
-- matching the defensive parity established by 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/nodes@. Every documented default column is enumerated;
-- anything else is captured verbatim by 'CatNodesColOther'. The ES
-- @help@ table lists many more columns (e.g. @thread_pool.*@,
-- @indexing.*@, @search.*@, @merges.*@, @get.*@, @discovery.*@) — those
-- are intentionally routed through 'CatNodesColOther' so the column
-- space can grow without churning the sum type.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-nodes.html>
data CatNodesColumn
  = CatNodesColIp
  | CatNodesColPort
  | CatNodesColHost
  | CatNodesColName
  | CatNodesColId
  | CatNodesColPid
  | CatNodesColMaster
  | CatNodesColNodeRole
  | CatNodesColHeapPercent
  | CatNodesColRamPercent
  | CatNodesColCpu
  | CatNodesColLoad1m
  | CatNodesColLoad5m
  | CatNodesColLoad15m
  | CatNodesColHeapCurrent
  | CatNodesColHeapMax
  | CatNodesColRamCurrent
  | CatNodesColRamMax
  | CatNodesColDiskUsedPercent
  | CatNodesColDiskUsed
  | CatNodesColDiskAvail
  | CatNodesColDiskTotal
  | CatNodesColFileDescPercent
  | CatNodesColFileDescCurrent
  | CatNodesColFileDescMax
  | CatNodesColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatNodesColumn'. Used by 'catNodesOptionsParams'
-- (for the @h@ parameter) and by 'catNodesSortSpecText' (for the @s@
-- parameter). Only the canonical column names are enumerated here; cat
-- also accepts a long list of short aliases (e.g. @n@ for @name@, @r@
-- for @node.role@, @mp@ for @master@, @h@ for @host@, @p@ for @pid@)
-- which callers can pass verbatim via 'CatNodesColOther'.
catNodesColumnText :: CatNodesColumn -> Text
catNodesColumnText CatNodesColIp = "ip"
catNodesColumnText CatNodesColPort = "port"
catNodesColumnText CatNodesColHost = "host"
catNodesColumnText CatNodesColName = "name"
catNodesColumnText CatNodesColId = "id"
catNodesColumnText CatNodesColPid = "pid"
catNodesColumnText CatNodesColMaster = "master"
catNodesColumnText CatNodesColNodeRole = "node.role"
catNodesColumnText CatNodesColHeapPercent = "heap.percent"
catNodesColumnText CatNodesColRamPercent = "ram.percent"
catNodesColumnText CatNodesColCpu = "cpu"
catNodesColumnText CatNodesColLoad1m = "load_1m"
catNodesColumnText CatNodesColLoad5m = "load_5m"
catNodesColumnText CatNodesColLoad15m = "load_15m"
catNodesColumnText CatNodesColHeapCurrent = "heap.current"
catNodesColumnText CatNodesColHeapMax = "heap.max"
catNodesColumnText CatNodesColRamCurrent = "ram.current"
catNodesColumnText CatNodesColRamMax = "ram.max"
catNodesColumnText CatNodesColDiskUsedPercent = "disk.used_percent"
catNodesColumnText CatNodesColDiskUsed = "disk.used"
catNodesColumnText CatNodesColDiskAvail = "disk.avail"
catNodesColumnText CatNodesColDiskTotal = "disk.total"
catNodesColumnText CatNodesColFileDescPercent = "file_desc.percent"
catNodesColumnText CatNodesColFileDescCurrent = "file_desc.current"
catNodesColumnText CatNodesColFileDescMax = "file_desc.max"
catNodesColumnText (CatNodesColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/nodes@. Structurally identical to 'CatSortSpec' but tied to
-- 'CatNodesColumn' so the column spaces can evolve independently.
data CatNodesSortSpec = CatNodesSortSpec
  { catNodesSortSpecColumn :: CatNodesColumn,
    catNodesSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatNodesSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catNodesSortSpecText :: CatNodesSortSpec -> Text
catNodesSortSpecText (CatNodesSortSpec col mDir) =
  case mDir of
    Nothing -> catNodesColumnText col
    Just dir -> catNodesColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/nodes@. Every parameter
-- documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-nodes.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-nodes/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatNodesOptions' to
-- reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions', the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias). A future
-- bead may grow a per-backend override if OS ever drops the alias.
data CatNodesOptions = CatNodesOptions
  { -- | Display byte sizes in the requested unit. Affects the rendering
    -- of @heap.current@\/@heap.max@\/@ram.current@\/@ram.max@ and the
    -- @disk.*@ columns.
    cnoBytes :: Maybe CatBytesSize,
    -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    cnoColumns :: Maybe (NonEmpty CatNodesColumn),
    -- | Return the help table instead of data. Informational only.
    cnoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    cnoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    cnoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    cnoSort :: Maybe (NonEmpty CatNodesSortSpec),
    -- | Unit used to render time-valued columns (the @time@ parameter),
    -- e.g. @('TimeUnitSeconds', 5)@ renders as @5s@. Affects columns
    -- such as @uptime@ that are not typed on 'CatNodesRow' but can be
    -- requested via @h=@ and read from 'cnrOther'.
    cnoTime :: Maybe (TimeUnits, Word32),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    cnoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatNodesOptions' with every parameter set to 'Nothing'. Combined
-- with @format=json@ always being added by 'catNodesOptionsParams', the
-- resulting request is byte-identical (modulo the cleaner
-- @/_cat\/nodes?format=json@ URL) to a no-parameter call.
defaultCatNodesOptions :: CatNodesOptions
defaultCatNodesOptions =
  CatNodesOptions
    { cnoBytes = Nothing,
      cnoColumns = Nothing,
      cnoHelp = Nothing,
      cnoLocal = Nothing,
      cnoMasterTimeout = Nothing,
      cnoSort = Nothing,
      cnoTime = Nothing,
      cnoVerbose = Nothing
    }

cnoBytesLens :: Lens' CatNodesOptions (Maybe CatBytesSize)
cnoBytesLens = lens cnoBytes (\x y -> x {cnoBytes = y})

cnoColumnsLens :: Lens' CatNodesOptions (Maybe (NonEmpty CatNodesColumn))
cnoColumnsLens = lens cnoColumns (\x y -> x {cnoColumns = y})

cnoHelpLens :: Lens' CatNodesOptions (Maybe Bool)
cnoHelpLens = lens cnoHelp (\x y -> x {cnoHelp = y})

cnoLocalLens :: Lens' CatNodesOptions (Maybe Bool)
cnoLocalLens = lens cnoLocal (\x y -> x {cnoLocal = y})

cnoMasterTimeoutLens :: Lens' CatNodesOptions (Maybe (TimeUnits, Word32))
cnoMasterTimeoutLens = lens cnoMasterTimeout (\x y -> x {cnoMasterTimeout = y})

cnoSortLens :: Lens' CatNodesOptions (Maybe (NonEmpty CatNodesSortSpec))
cnoSortLens = lens cnoSort (\x y -> x {cnoSort = y})

cnoTimeLens :: Lens' CatNodesOptions (Maybe (TimeUnits, Word32))
cnoTimeLens = lens cnoTime (\x y -> x {cnoTime = y})

cnoVerboseLens :: Lens' CatNodesOptions (Maybe Bool)
cnoVerboseLens = lens cnoVerbose (\x y -> x {cnoVerbose = y})

-- | Render 'CatNodesOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatNodesOptions' emits only the always-required
-- @format=json@ entry. The order is stable but /unspecified/; callers
-- should treat the result as a set.
catNodesOptionsParams :: CatNodesOptions -> [(Text, Maybe Text)]
catNodesOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("bytes",) . Just . catBytesSizeText <$> cnoBytes opts,
        ("h",) . Just . renderColumns <$> cnoColumns opts,
        ("help",) . Just . boolQP <$> cnoHelp opts,
        ("local",) . Just . boolQP <$> cnoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> cnoMasterTimeout opts,
        ("s",) . Just . renderSort <$> cnoSort opts,
        ("time",) . Just . renderDuration <$> cnoTime opts,
        ("v",) . Just . boolQP <$> cnoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catNodesColumnText . toList
    renderSort = T.intercalate "," . map catNodesSortSpecText . toList

-- | Value of the @master@ column of @_cat\/nodes@. The elected master
-- emits @"*"@; every other node emits @"-"@. Distinct from a bare
-- 'Bool' so the wire sentinel is explicit and so future cat-emitted
-- values (e.g. a @"2"@ for a tie-breaking voter-only state) can be
-- added without breaking callers.
data CatNodesMaster
  = CatNodesMasterTrue
  | CatNodesMasterFalse
  deriving stock (Eq, Show)

-- | Parse the @master@ wire string. @"*"@ is the cat sentinel for the
-- elected master; @"-"@ is the sentinel for every other node. Unknown
-- strings fail the parser, matching the defensive-strict precedent of
-- 'catIndexHealthFromText' (a future server-emitted value should
-- surface as a parse failure rather than a silent drop).
catNodesMasterFromText :: Text -> Maybe CatNodesMaster
catNodesMasterFromText "*" = Just CatNodesMasterTrue
catNodesMasterFromText "-" = Just CatNodesMasterFalse
catNodesMasterFromText _ = Nothing

-- | Inverse of 'catNodesMasterFromText', useful for golden tests and
-- round-trip assertions.
catNodesMasterToText :: CatNodesMaster -> Text
catNodesMasterToText CatNodesMasterTrue = "*"
catNodesMasterToText CatNodesMasterFalse = "-"

-- | Structured row of @GET /_cat\/nodes?format=json@. Every default
-- column documented by both ES and OS is typed; anything the server
-- adds in future (or that surfaces under non-default options) is
-- preserved verbatim in 'cnrOther'.
--
-- All fields except 'cnrName' are 'Maybe' because:
--
-- * the @h@ URI parameter lets the caller request a strict subset of
--   columns;
-- * some columns are omitted on backends or versions that don't track
--   them (e.g. @load_*m@ is absent on Windows, @id@ only appears when
--   @full_id=true@ is requested, @pid@ is hidden when the node cannot
--   introspect its own process).
data CatNodesRow = CatNodesRow
  { -- | @ip@ — the published IP address the node advertises.
    cnrIp :: Maybe Text,
    -- | @port@ — the bound transport port, parsed via 'parseReadText'
    -- (cat emits it as a JSON string).
    cnrPort :: Maybe Word32,
    -- | @host@ — the published host name.
    cnrHost :: Maybe Text,
    -- | @name@ — the node name. Always present in both ES and OS
    -- default output, so it is the only strict field on the row.
    cnrName :: Text,
    -- | @id@ — the full node ID. Only populated when @full_id=true@ is
    -- requested; absent from the default column set.
    cnrId :: Maybe FullNodeId,
    -- | @pid@ — the node's operating-system process ID.
    cnrPid :: Maybe Word32,
    -- | @master@ — the elected-master flag. @"*"@ for the elected
    -- master, @"-"@ for every other node; decoded to 'CatNodesMaster'.
    -- OpenSearch 2.x+ renamed the column to @cluster_manager@; the
    -- parser falls back to @cluster_manager@ when @master@ is absent,
    -- so callers see a uniform 'cnrMaster' regardless of backend.
    cnrMaster :: Maybe CatNodesMaster,
    -- | @node.role@ — the node's compact role string (e.g. @"dimr"@).
    -- Kept as 'Text' — with the documented single-character convention —
    -- so the role space can evolve without a typed wrapper.
    -- Forward-compatible like 'csrPrirep'.
    --
    -- Note: OS 2.x+ additionally emits a verbose @node_roles@ plural
    -- column (e.g. @"cluster_manager,data,ingest,..."@). It is
    -- preserved verbatim in 'cnrOther' and not parsed, because every
    -- backend still emits the compact singular form too. If OS ever
    -- drops the alias, grow a @parseNodeRoleColumn@ fallback that
    -- mirrors 'parseMasterColumn'.
    cnrNodeRole :: Maybe Text,
    -- | @heap.percent@ — JVM heap used ratio (0-100, integer).
    cnrHeapPercent :: Maybe Word32,
    -- | @ram.percent@ — total memory used ratio (0-100, integer).
    cnrRamPercent :: Maybe Word32,
    -- | @cpu@ — recent CPU usage (0-100, integer; absent on some
    -- platforms — e.g. Windows).
    cnrCpu :: Maybe Word32,
    -- | @load_1m@, @load_5m@, @load_15m@ — system load averages. Cat
    -- emits them as fractional strings (e.g. @"0.07"@); parsed as
    -- 'Double'. Absent on platforms that don't expose load averages.
    cnrLoad1m :: Maybe Double,
    cnrLoad5m :: Maybe Double,
    cnrLoad15m :: Maybe Double,
    -- | @heap.current@, @heap.max@ — JVM heap in use / max, parsed via
    -- 'parseCatSize'. The unit pairs the @bytes@ URI parameter with the
    -- server-chosen humanised suffix; use 'catSizeInBytes' to normalise.
    cnrHeapCurrent :: Maybe (Bytes, CatBytesSize),
    cnrHeapMax :: Maybe (Bytes, CatBytesSize),
    -- | @ram.current@, @ram.max@ — total memory in use / max.
    cnrRamCurrent :: Maybe (Bytes, CatBytesSize),
    cnrRamMax :: Maybe (Bytes, CatBytesSize),
    -- | @disk.used_percent@ — disk usage ratio (0-100, integer).
    cnrDiskUsedPercent :: Maybe Word32,
    -- | @disk.used@, @disk.avail@, @disk.total@ — disk usage / free /
    -- total, parsed via 'parseCatSize'.
    cnrDiskUsed :: Maybe (Bytes, CatBytesSize),
    cnrDiskAvail :: Maybe (Bytes, CatBytesSize),
    cnrDiskTotal :: Maybe (Bytes, CatBytesSize),
    -- | @file_desc.percent@, @file_desc.current@, @file_desc.max@ —
    -- file descriptor usage ratio / count / limit.
    cnrFileDescPercent :: Maybe Word32,
    cnrFileDescCurrent :: Maybe Word32,
    cnrFileDescMax :: Maybe Word32,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'calrOther' / 'csrOther'.
    cnrOther :: Value
  }
  deriving stock (Eq, Show)

cnrIpLens :: Lens' CatNodesRow (Maybe Text)
cnrIpLens = lens cnrIp (\x y -> x {cnrIp = y})

cnrPortLens :: Lens' CatNodesRow (Maybe Word32)
cnrPortLens = lens cnrPort (\x y -> x {cnrPort = y})

cnrHostLens :: Lens' CatNodesRow (Maybe Text)
cnrHostLens = lens cnrHost (\x y -> x {cnrHost = y})

cnrNameLens :: Lens' CatNodesRow Text
cnrNameLens = lens cnrName (\x y -> x {cnrName = y})

cnrIdLens :: Lens' CatNodesRow (Maybe FullNodeId)
cnrIdLens = lens cnrId (\x y -> x {cnrId = y})

cnrPidLens :: Lens' CatNodesRow (Maybe Word32)
cnrPidLens = lens cnrPid (\x y -> x {cnrPid = y})

cnrMasterLens :: Lens' CatNodesRow (Maybe CatNodesMaster)
cnrMasterLens = lens cnrMaster (\x y -> x {cnrMaster = y})

cnrNodeRoleLens :: Lens' CatNodesRow (Maybe Text)
cnrNodeRoleLens = lens cnrNodeRole (\x y -> x {cnrNodeRole = y})

cnrHeapPercentLens :: Lens' CatNodesRow (Maybe Word32)
cnrHeapPercentLens = lens cnrHeapPercent (\x y -> x {cnrHeapPercent = y})

cnrRamPercentLens :: Lens' CatNodesRow (Maybe Word32)
cnrRamPercentLens = lens cnrRamPercent (\x y -> x {cnrRamPercent = y})

cnrCpuLens :: Lens' CatNodesRow (Maybe Word32)
cnrCpuLens = lens cnrCpu (\x y -> x {cnrCpu = y})

cnrLoad1mLens :: Lens' CatNodesRow (Maybe Double)
cnrLoad1mLens = lens cnrLoad1m (\x y -> x {cnrLoad1m = y})

cnrLoad5mLens :: Lens' CatNodesRow (Maybe Double)
cnrLoad5mLens = lens cnrLoad5m (\x y -> x {cnrLoad5m = y})

cnrLoad15mLens :: Lens' CatNodesRow (Maybe Double)
cnrLoad15mLens = lens cnrLoad15m (\x y -> x {cnrLoad15m = y})

cnrHeapCurrentLens :: Lens' CatNodesRow (Maybe (Bytes, CatBytesSize))
cnrHeapCurrentLens = lens cnrHeapCurrent (\x y -> x {cnrHeapCurrent = y})

cnrHeapMaxLens :: Lens' CatNodesRow (Maybe (Bytes, CatBytesSize))
cnrHeapMaxLens = lens cnrHeapMax (\x y -> x {cnrHeapMax = y})

cnrRamCurrentLens :: Lens' CatNodesRow (Maybe (Bytes, CatBytesSize))
cnrRamCurrentLens = lens cnrRamCurrent (\x y -> x {cnrRamCurrent = y})

cnrRamMaxLens :: Lens' CatNodesRow (Maybe (Bytes, CatBytesSize))
cnrRamMaxLens = lens cnrRamMax (\x y -> x {cnrRamMax = y})

cnrDiskUsedPercentLens :: Lens' CatNodesRow (Maybe Word32)
cnrDiskUsedPercentLens = lens cnrDiskUsedPercent (\x y -> x {cnrDiskUsedPercent = y})

cnrDiskUsedLens :: Lens' CatNodesRow (Maybe (Bytes, CatBytesSize))
cnrDiskUsedLens = lens cnrDiskUsed (\x y -> x {cnrDiskUsed = y})

cnrDiskAvailLens :: Lens' CatNodesRow (Maybe (Bytes, CatBytesSize))
cnrDiskAvailLens = lens cnrDiskAvail (\x y -> x {cnrDiskAvail = y})

cnrDiskTotalLens :: Lens' CatNodesRow (Maybe (Bytes, CatBytesSize))
cnrDiskTotalLens = lens cnrDiskTotal (\x y -> x {cnrDiskTotal = y})

cnrFileDescPercentLens :: Lens' CatNodesRow (Maybe Word32)
cnrFileDescPercentLens = lens cnrFileDescPercent (\x y -> x {cnrFileDescPercent = y})

cnrFileDescCurrentLens :: Lens' CatNodesRow (Maybe Word32)
cnrFileDescCurrentLens = lens cnrFileDescCurrent (\x y -> x {cnrFileDescCurrent = y})

cnrFileDescMaxLens :: Lens' CatNodesRow (Maybe Word32)
cnrFileDescMaxLens = lens cnrFileDescMax (\x y -> x {cnrFileDescMax = y})

cnrOtherLens :: Lens' CatNodesRow Value
cnrOtherLens = lens cnrOther (\x y -> x {cnrOther = y})

instance FromJSON CatNodesRow where
  parseJSON = withObject "CatNodesRow" $ \o ->
    CatNodesRow
      <$> o .:? "ip"
      <*> (o .:? "port" >>= traverse parseWord32)
      <*> o .:? "host"
      <*> o .: "name"
      <*> o .:? "id"
      <*> (o .:? "pid" >>= traverse parseWord32)
      <*> parseMasterColumn o
      <*> o .:? "node.role"
      <*> (o .:? "heap.percent" >>= traverse parseWord32)
      <*> (o .:? "ram.percent" >>= traverse parseWord32)
      <*> (o .:? "cpu" >>= traverse parseWord32)
      <*> (o .:? "load_1m" >>= traverse parseDouble)
      <*> (o .:? "load_5m" >>= traverse parseDouble)
      <*> (o .:? "load_15m" >>= traverse parseDouble)
      <*> (o .:? "heap.current" >>= traverse parseSize)
      <*> (o .:? "heap.max" >>= traverse parseSize)
      <*> (o .:? "ram.current" >>= traverse parseSize)
      <*> (o .:? "ram.max" >>= traverse parseSize)
      <*> (o .:? "disk.used_percent" >>= traverse parseWord32)
      <*> (o .:? "disk.used" >>= traverse parseSize)
      <*> (o .:? "disk.avail" >>= traverse parseSize)
      <*> (o .:? "disk.total" >>= traverse parseSize)
      <*> (o .:? "file_desc.percent" >>= traverse parseWord32)
      <*> (o .:? "file_desc.current" >>= traverse parseWord32)
      <*> (o .:? "file_desc.max" >>= traverse parseWord32)
      <*> pure (Object o)
    where
      parseWord32 = parseAsString "Word32" parseReadText
      parseDouble = parseAsString "Double" parseReadText
      parseSize = parseAsString "byte-size" parseCatSize
      parseMaster = parseAsString "master" go
        where
          go t = case catNodesMasterFromText t of
            Just m -> pure m
            Nothing -> fail ("invalid cat master sentinel: " <> T.unpack t)
      -- ES emits the elected-master flag as @master@; OpenSearch 2.x+
      -- renamed the column to @cluster_manager@. Try @master@ first
      -- (the canonical ES name), then fall back to @cluster_manager@
      -- so callers see a uniform 'cnrMaster' regardless of backend.
      parseMasterColumn obj =
        obj .:? "master" >>= \mMasterV ->
          case mMasterV of
            Just v -> Just <$> parseMaster v
            Nothing -> obj .:? "cluster_manager" >>= traverse parseMaster

-- =========================================================================
-- @_cat\/segments@
-- =========================================================================
--
-- The @_cat\/segments@ endpoint lists the low-level Lucene segments
-- of each shard of each index. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-segments.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-segments/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell is rendered as a
-- JSON string when @format=json@ is set, including numerics and
-- booleans. The parsers below tolerate both the string form and a
-- native JSON scalar, matching the defensive parity established by
-- 'CatIndicesRow'.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/segments@. Every documented column is enumerated; anything
-- else is captured verbatim by 'CatSegmentsColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-segments.html>
data CatSegmentsColumn
  = CatSegmentsColIndex
  | CatSegmentsColShard
  | CatSegmentsColPrirep
  | CatSegmentsColIp
  | CatSegmentsColSegment
  | CatSegmentsColId
  | CatSegmentsColGeneration
  | CatSegmentsColDocsCount
  | CatSegmentsColDocsDeleted
  | CatSegmentsColSize
  | CatSegmentsColSizeMemory
  | CatSegmentsColCommitted
  | CatSegmentsColSearchable
  | CatSegmentsColVersion
  | CatSegmentsColCompound
  | CatSegmentsColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatSegmentsColumn'. Used by
-- 'catSegmentsOptionsParams' (for the @h@ parameter) and by
-- 'catSegmentsSortSpecText' (for the @s@ parameter). Only the
-- canonical column names are enumerated here; cat also accepts short
-- aliases which callers can pass verbatim via 'CatSegmentsColOther'.
catSegmentsColumnText :: CatSegmentsColumn -> Text
catSegmentsColumnText CatSegmentsColIndex = "index"
catSegmentsColumnText CatSegmentsColShard = "shard"
catSegmentsColumnText CatSegmentsColPrirep = "prirep"
catSegmentsColumnText CatSegmentsColIp = "ip"
catSegmentsColumnText CatSegmentsColSegment = "segment"
catSegmentsColumnText CatSegmentsColId = "id"
catSegmentsColumnText CatSegmentsColGeneration = "generation"
catSegmentsColumnText CatSegmentsColDocsCount = "docs.count"
catSegmentsColumnText CatSegmentsColDocsDeleted = "docs.deleted"
catSegmentsColumnText CatSegmentsColSize = "size"
catSegmentsColumnText CatSegmentsColSizeMemory = "size.memory"
catSegmentsColumnText CatSegmentsColCommitted = "committed"
catSegmentsColumnText CatSegmentsColSearchable = "searchable"
catSegmentsColumnText CatSegmentsColVersion = "version"
catSegmentsColumnText CatSegmentsColCompound = "compound"
catSegmentsColumnText (CatSegmentsColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/segments@. Structurally identical to 'CatSortSpec' but
-- tied to 'CatSegmentsColumn' so the column spaces can evolve
-- independently.
data CatSegmentsSortSpec = CatSegmentsSortSpec
  { catSegmentsSortSpecColumn :: CatSegmentsColumn,
    catSegmentsSortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatSegmentsSortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catSegmentsSortSpecText :: CatSegmentsSortSpec -> Text
catSegmentsSortSpecText (CatSegmentsSortSpec col mDir) =
  case mDir of
    Nothing -> catSegmentsColumnText col
    Just dir -> catSegmentsColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/segments@. Every
-- parameter documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-segments.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-segments/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatSegmentsOptions'
-- to reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions', the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias). A future
-- bead may grow a per-backend override if OS ever drops the alias.
data CatSegmentsOptions = CatSegmentsOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    csgoColumns :: Maybe (NonEmpty CatSegmentsColumn),
    -- | Byte-size unit used to render size columns (the @bytes@
    -- parameter).
    csgoBytes :: Maybe CatBytesSize,
    -- | Return the help table instead of data. Informational only.
    csgoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    csgoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    csgoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    csgoSort :: Maybe (NonEmpty CatSegmentsSortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    csgoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatSegmentsOptions' with every parameter set to 'Nothing'.
defaultCatSegmentsOptions :: CatSegmentsOptions
defaultCatSegmentsOptions =
  CatSegmentsOptions
    { csgoColumns = Nothing,
      csgoBytes = Nothing,
      csgoHelp = Nothing,
      csgoLocal = Nothing,
      csgoMasterTimeout = Nothing,
      csgoSort = Nothing,
      csgoVerbose = Nothing
    }

csgoColumnsLens :: Lens' CatSegmentsOptions (Maybe (NonEmpty CatSegmentsColumn))
csgoColumnsLens = lens csgoColumns (\x y -> x {csgoColumns = y})

csgoBytesLens :: Lens' CatSegmentsOptions (Maybe CatBytesSize)
csgoBytesLens = lens csgoBytes (\x y -> x {csgoBytes = y})

csgoHelpLens :: Lens' CatSegmentsOptions (Maybe Bool)
csgoHelpLens = lens csgoHelp (\x y -> x {csgoHelp = y})

csgoLocalLens :: Lens' CatSegmentsOptions (Maybe Bool)
csgoLocalLens = lens csgoLocal (\x y -> x {csgoLocal = y})

csgoMasterTimeoutLens :: Lens' CatSegmentsOptions (Maybe (TimeUnits, Word32))
csgoMasterTimeoutLens = lens csgoMasterTimeout (\x y -> x {csgoMasterTimeout = y})

csgoSortLens :: Lens' CatSegmentsOptions (Maybe (NonEmpty CatSegmentsSortSpec))
csgoSortLens = lens csgoSort (\x y -> x {csgoSort = y})

csgoVerboseLens :: Lens' CatSegmentsOptions (Maybe Bool)
csgoVerboseLens = lens csgoVerbose (\x y -> x {csgoVerbose = y})

-- | Render 'CatSegmentsOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatSegmentsOptions' emits only the always-required
-- @format=json@ entry.
catSegmentsOptionsParams :: CatSegmentsOptions -> [(Text, Maybe Text)]
catSegmentsOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> csgoColumns opts,
        ("bytes",) . Just . catBytesSizeText <$> csgoBytes opts,
        ("help",) . Just . boolQP <$> csgoHelp opts,
        ("local",) . Just . boolQP <$> csgoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> csgoMasterTimeout opts,
        ("s",) . Just . renderSort <$> csgoSort opts,
        ("v",) . Just . boolQP <$> csgoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catSegmentsColumnText . toList
    renderSort = T.intercalate "," . map catSegmentsSortSpecText . toList

-- | Structured row of @GET /_cat\/segments?format=json@. Every
-- default column documented by ES is typed; anything the server adds in
-- future (or that surfaces under non-default options) is preserved
-- verbatim in 'cserOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns.
data CatSegmentsRow = CatSegmentsRow
  { -- | @index@ — the index name.
    cserIndex :: Maybe Text,
    -- | @shard@ — the shard number.
    cserShard :: Maybe Word32,
    -- | @prirep@ — @\"p\"@ for primary, @\"r\"@ for replica.
    cserPrirep :: Maybe Text,
    -- | @ip@ — the IP address of the node hosting the segment.
    cserIp :: Maybe Text,
    -- | @segment@ — the Lucene segment name.
    cserSegment :: Maybe Text,
    -- | @id@ — the segment ID (a hex string).
    cserId :: Maybe Text,
    -- | @generation@ — the generation number of the segment.
    cserGeneration :: Maybe Word32,
    -- | @docs.count@ — the number of documents in the segment.
    cserDocsCount :: Maybe Int64,
    -- | @docs.deleted@ — the number of deleted documents.
    cserDocsDeleted :: Maybe Int64,
    -- | @size@ — the segment size on disk, rendered in the unit
    -- specified by the @bytes@ URI parameter (or a server-chosen
    -- humanised unit when unset).
    cserSize :: Maybe (Bytes, CatBytesSize),
    -- | @size.memory@ — the amount of memory used by the segment.
    cserSizeMemory :: Maybe (Bytes, CatBytesSize),
    -- | @committed@ — whether the segment has been committed to disk.
    cserCommitted :: Maybe Bool,
    -- | @searchable@ — whether the segment is searchable.
    cserSearchable :: Maybe Bool,
    -- | @version@ — the Lucene version used to write the segment.
    cserVersion :: Maybe Text,
    -- | @compound@ — whether the segment uses the compound file format.
    cserCompound :: Maybe Bool,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'crrOther'.
    cserOther :: Value
  }
  deriving stock (Eq, Show)

cserIndexLens :: Lens' CatSegmentsRow (Maybe Text)
cserIndexLens = lens cserIndex (\x y -> x {cserIndex = y})

cserShardLens :: Lens' CatSegmentsRow (Maybe Word32)
cserShardLens = lens cserShard (\x y -> x {cserShard = y})

cserPrirepLens :: Lens' CatSegmentsRow (Maybe Text)
cserPrirepLens = lens cserPrirep (\x y -> x {cserPrirep = y})

cserIpLens :: Lens' CatSegmentsRow (Maybe Text)
cserIpLens = lens cserIp (\x y -> x {cserIp = y})

cserSegmentLens :: Lens' CatSegmentsRow (Maybe Text)
cserSegmentLens = lens cserSegment (\x y -> x {cserSegment = y})

cserIdLens :: Lens' CatSegmentsRow (Maybe Text)
cserIdLens = lens cserId (\x y -> x {cserId = y})

cserGenerationLens :: Lens' CatSegmentsRow (Maybe Word32)
cserGenerationLens = lens cserGeneration (\x y -> x {cserGeneration = y})

cserDocsCountLens :: Lens' CatSegmentsRow (Maybe Int64)
cserDocsCountLens = lens cserDocsCount (\x y -> x {cserDocsCount = y})

cserDocsDeletedLens :: Lens' CatSegmentsRow (Maybe Int64)
cserDocsDeletedLens = lens cserDocsDeleted (\x y -> x {cserDocsDeleted = y})

cserSizeLens :: Lens' CatSegmentsRow (Maybe (Bytes, CatBytesSize))
cserSizeLens = lens cserSize (\x y -> x {cserSize = y})

cserSizeMemoryLens :: Lens' CatSegmentsRow (Maybe (Bytes, CatBytesSize))
cserSizeMemoryLens = lens cserSizeMemory (\x y -> x {cserSizeMemory = y})

cserCommittedLens :: Lens' CatSegmentsRow (Maybe Bool)
cserCommittedLens = lens cserCommitted (\x y -> x {cserCommitted = y})

cserSearchableLens :: Lens' CatSegmentsRow (Maybe Bool)
cserSearchableLens = lens cserSearchable (\x y -> x {cserSearchable = y})

cserVersionLens :: Lens' CatSegmentsRow (Maybe Text)
cserVersionLens = lens cserVersion (\x y -> x {cserVersion = y})

cserCompoundLens :: Lens' CatSegmentsRow (Maybe Bool)
cserCompoundLens = lens cserCompound (\x y -> x {cserCompound = y})

cserOtherLens :: Lens' CatSegmentsRow Value
cserOtherLens = lens cserOther (\x y -> x {cserOther = y})

instance FromJSON CatSegmentsRow where
  parseJSON = withObject "CatSegmentsRow" $ \o ->
    CatSegmentsRow
      <$> o .:? "index"
      <*> (o .:? "shard" >>= traverse parseWord32)
      <*> o .:? "prirep"
      <*> o .:? "ip"
      <*> o .:? "segment"
      <*> o .:? "id"
      <*> (o .:? "generation" >>= traverse parseWord32)
      <*> (o .:? "docs.count" >>= traverse parseInt64)
      <*> (o .:? "docs.deleted" >>= traverse parseInt64)
      <*> (o .:? "size" >>= traverse parseSize)
      <*> (o .:? "size.memory" >>= traverse parseSize)
      <*> (o .:? "committed" >>= traverse parseCatBool)
      <*> (o .:? "searchable" >>= traverse parseCatBool)
      <*> o .:? "version"
      <*> (o .:? "compound" >>= traverse parseCatBool)
      <*> pure (Object o)
    where
      parseWord32 = parseAsString "Word32" parseReadText
      parseInt64 = parseAsString "Int64" parseReadText
      parseSize = parseAsString "segment size" parseCatSize

-- =========================================================================
-- @_cat\/recovery@
-- =========================================================================
--
-- The @_cat\/recovery@ endpoint lists shard recovery progress for each
-- shard of each index. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-recovery.html>
-- and <https://docs.opensearch.org/latest/api-reference/cat/cat-recovery/>.
--
-- The wire shape mirrors @_cat\/indices@: every cell is rendered as a
-- JSON string when @format=json@ is set, including numerics. The
-- parsers below tolerate both the string form and a native JSON scalar.

-- | A column accepted by the @h@ (header) and @s@ (sort) URI parameters
-- of @_cat\/recovery@. Every documented column is enumerated; anything
-- else is captured verbatim by 'CatRecoveryColOther'.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-recovery.html>
data CatRecoveryColumn
  = CatRecoveryColIndex
  | CatRecoveryColShard
  | CatRecoveryColStartTime
  | CatRecoveryColStartTimeMillis
  | CatRecoveryColStopTime
  | CatRecoveryColStopTimeMillis
  | CatRecoveryColTime
  | CatRecoveryColType
  | CatRecoveryColStage
  | CatRecoveryColSourceHost
  | CatRecoveryColSourceNode
  | CatRecoveryColTargetHost
  | CatRecoveryColTargetNode
  | CatRecoveryColRepository
  | CatRecoveryColSnapshot
  | CatRecoveryColFiles
  | CatRecoveryColFilesRecovered
  | CatRecoveryColFilesPercent
  | CatRecoveryColFilesTotal
  | CatRecoveryColBytes
  | CatRecoveryColBytesRecovered
  | CatRecoveryColBytesPercent
  | CatRecoveryColBytesTotal
  | CatRecoveryColTranslogOps
  | CatRecoveryColTranslogOpsRecovered
  | CatRecoveryColTranslogOpsPercent
  | CatRecoveryColOther Text
  deriving stock (Eq, Show)

-- | Wire string for a 'CatRecoveryColumn'. Used by
-- 'catRecoveryOptionsParams' (for the @h@ parameter) and by
-- 'catRecoverySortSpecText' (for the @s@ parameter).
catRecoveryColumnText :: CatRecoveryColumn -> Text
catRecoveryColumnText CatRecoveryColIndex = "index"
catRecoveryColumnText CatRecoveryColShard = "shard"
catRecoveryColumnText CatRecoveryColStartTime = "start_time"
catRecoveryColumnText CatRecoveryColStartTimeMillis = "start_time_millis"
catRecoveryColumnText CatRecoveryColStopTime = "stop_time"
catRecoveryColumnText CatRecoveryColStopTimeMillis = "stop_time_millis"
catRecoveryColumnText CatRecoveryColTime = "time"
catRecoveryColumnText CatRecoveryColType = "type"
catRecoveryColumnText CatRecoveryColStage = "stage"
catRecoveryColumnText CatRecoveryColSourceHost = "source_host"
catRecoveryColumnText CatRecoveryColSourceNode = "source_node"
catRecoveryColumnText CatRecoveryColTargetHost = "target_host"
catRecoveryColumnText CatRecoveryColTargetNode = "target_node"
catRecoveryColumnText CatRecoveryColRepository = "repository"
catRecoveryColumnText CatRecoveryColSnapshot = "snapshot"
catRecoveryColumnText CatRecoveryColFiles = "files"
catRecoveryColumnText CatRecoveryColFilesRecovered = "files_recovered"
catRecoveryColumnText CatRecoveryColFilesPercent = "files_percent"
catRecoveryColumnText CatRecoveryColFilesTotal = "files_total"
catRecoveryColumnText CatRecoveryColBytes = "bytes"
catRecoveryColumnText CatRecoveryColBytesRecovered = "bytes_recovered"
catRecoveryColumnText CatRecoveryColBytesPercent = "bytes_percent"
catRecoveryColumnText CatRecoveryColBytesTotal = "bytes_total"
catRecoveryColumnText CatRecoveryColTranslogOps = "translog_ops"
catRecoveryColumnText CatRecoveryColTranslogOpsRecovered = "translog_ops_recovered"
catRecoveryColumnText CatRecoveryColTranslogOpsPercent = "translog_ops_percent"
catRecoveryColumnText (CatRecoveryColOther t) = t

-- | A single @\<column\>[:\<direction\>]@ term in the @s@ URI parameter
-- of @_cat\/recovery@. Structurally identical to 'CatSortSpec' but
-- tied to 'CatRecoveryColumn' so the column spaces can evolve
-- independently.
data CatRecoverySortSpec = CatRecoverySortSpec
  { catRecoverySortSpecColumn :: CatRecoveryColumn,
    catRecoverySortSpecDirection :: Maybe CatSortDirection
  }
  deriving stock (Eq, Show)

-- | Render a 'CatRecoverySortSpec' as @\<column\>@ or
-- @\<column\>:\<direction\>@.
catRecoverySortSpecText :: CatRecoverySortSpec -> Text
catRecoverySortSpecText (CatRecoverySortSpec col mDir) =
  case mDir of
    Nothing -> catRecoveryColumnText col
    Just dir -> catRecoveryColumnText col <> ":" <> catSortDirectionText dir

-- | URI parameters accepted by @GET /_cat\/recovery@. Every
-- parameter documented by both
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/cat-recovery.html ES>
-- and
-- <https://docs.opensearch.org/latest/api-reference/cat/cat-recovery/ OS>
-- is exposed via a 'Maybe' field. Pass 'defaultCatRecoveryOptions'
-- to reproduce the no-parameter behaviour (besides @format=json@).
--
-- Note: OS 2.x+ renamed the @master_timeout@ parameter to
-- @cluster_manager_timeout@. Following the convention established by
-- 'CatIndicesOptions', the renderer below emits @master_timeout@ for
-- every backend (OS still accepts it as a deprecated alias).
data CatRecoveryOptions = CatRecoveryOptions
  { -- | Comma-separated list of columns to include in the response
    -- (the @h@ parameter). The default column set is decided by the
    -- server when this is 'Nothing'.
    cryoColumns :: Maybe (NonEmpty CatRecoveryColumn),
    -- | Show only active recoveries (the @active_only@ parameter).
    cryoActiveOnly :: Maybe Bool,
    -- | Byte-size unit used to render size columns (the @bytes@
    -- parameter).
    cryoBytes :: Maybe CatBytesSize,
    -- | Show detailed view (the @detailed@ parameter).
    cryoDetailed :: Maybe Bool,
    -- | Return the help table instead of data. Informational only.
    cryoHelp :: Maybe Bool,
    -- | Fetch cluster state from the connected node rather than the
    -- elected master.
    cryoLocal :: Maybe Bool,
    -- | Master-node timeout. Rendered via 'timeUnitsSuffix'
    -- (e.g. @('TimeUnitSeconds', 30)@ renders as @30s@).
    cryoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | Comma-separated sort specifiers (the @s@ parameter).
    cryoSort :: Maybe (NonEmpty CatRecoverySortSpec),
    -- | Emit a header row. Only meaningful for the non-JSON text output
    -- (always @false@ for @format=json@), kept here for parity with the
    -- documented parameter surface.
    cryoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'CatRecoveryOptions' with @bytes@ defaulted to 'CatBytesBytes' and
-- every other parameter set to 'Nothing'. The row parser for
-- 'CatRecoveryRow' types the byte columns as 'Int64' (raw byte
-- counts), so the request /must/ ask the server for raw bytes via
-- @bytes=b@; a humanised unit would surface as a parse failure. If you
-- need a different output unit, set 'cryoBytes' explicitly and be
-- aware that the typed byte columns will then fail to decode (use
-- 'cryrOther' to read the verbatim values in that case).
defaultCatRecoveryOptions :: CatRecoveryOptions
defaultCatRecoveryOptions =
  CatRecoveryOptions
    { cryoColumns = Nothing,
      cryoActiveOnly = Nothing,
      cryoBytes = Just CatBytesBytes,
      cryoDetailed = Nothing,
      cryoHelp = Nothing,
      cryoLocal = Nothing,
      cryoMasterTimeout = Nothing,
      cryoSort = Nothing,
      cryoVerbose = Nothing
    }

cryoColumnsLens :: Lens' CatRecoveryOptions (Maybe (NonEmpty CatRecoveryColumn))
cryoColumnsLens = lens cryoColumns (\x y -> x {cryoColumns = y})

cryoActiveOnlyLens :: Lens' CatRecoveryOptions (Maybe Bool)
cryoActiveOnlyLens = lens cryoActiveOnly (\x y -> x {cryoActiveOnly = y})

cryoBytesLens :: Lens' CatRecoveryOptions (Maybe CatBytesSize)
cryoBytesLens = lens cryoBytes (\x y -> x {cryoBytes = y})

cryoDetailedLens :: Lens' CatRecoveryOptions (Maybe Bool)
cryoDetailedLens = lens cryoDetailed (\x y -> x {cryoDetailed = y})

cryoHelpLens :: Lens' CatRecoveryOptions (Maybe Bool)
cryoHelpLens = lens cryoHelp (\x y -> x {cryoHelp = y})

cryoLocalLens :: Lens' CatRecoveryOptions (Maybe Bool)
cryoLocalLens = lens cryoLocal (\x y -> x {cryoLocal = y})

cryoMasterTimeoutLens :: Lens' CatRecoveryOptions (Maybe (TimeUnits, Word32))
cryoMasterTimeoutLens = lens cryoMasterTimeout (\x y -> x {cryoMasterTimeout = y})

cryoSortLens :: Lens' CatRecoveryOptions (Maybe (NonEmpty CatRecoverySortSpec))
cryoSortLens = lens cryoSort (\x y -> x {cryoSort = y})

cryoVerboseLens :: Lens' CatRecoveryOptions (Maybe Bool)
cryoVerboseLens = lens cryoVerbose (\x y -> x {cryoVerbose = y})

-- | Render 'CatRecoveryOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultCatRecoveryOptions' emits only the always-required
-- @format=json@ entry.
catRecoveryOptionsParams :: CatRecoveryOptions -> [(Text, Maybe Text)]
catRecoveryOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> cryoColumns opts,
        ("active_only",) . Just . boolQP <$> cryoActiveOnly opts,
        ("bytes",) . Just . catBytesSizeText <$> cryoBytes opts,
        ("detailed",) . Just . boolQP <$> cryoDetailed opts,
        ("help",) . Just . boolQP <$> cryoHelp opts,
        ("local",) . Just . boolQP <$> cryoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> cryoMasterTimeout opts,
        ("s",) . Just . renderSort <$> cryoSort opts,
        ("v",) . Just . boolQP <$> cryoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catRecoveryColumnText . toList
    renderSort = T.intercalate "," . map catRecoverySortSpecText . toList

-- | Structured row of @GET /_cat\/recovery?format=json@. Every
-- default column documented by ES is typed; anything the server adds in
-- future (or that surfaces under non-default options) is preserved
-- verbatim in 'cryrOther'.
--
-- All fields are 'Maybe' because the @h@ URI parameter lets the caller
-- request a strict subset of columns.
data CatRecoveryRow = CatRecoveryRow
  { -- | @index@ — the index name.
    cryrIndex :: Maybe Text,
    -- | @shard@ — the shard number.
    cryrShard :: Maybe Word32,
    -- | @start_time@ — the recovery start time (formatted string).
    cryrStartTime :: Maybe Text,
    -- | @start_time_millis@ — the start time in epoch milliseconds.
    cryrStartTimeMillis :: Maybe Int64,
    -- | @stop_time@ — the recovery stop time (formatted string).
    cryrStopTime :: Maybe Text,
    -- | @stop_time_millis@ — the stop time in epoch milliseconds.
    cryrStopTimeMillis :: Maybe Int64,
    -- | @time@ — the recovery duration (e.g. @"10s"@).
    cryrTime :: Maybe Text,
    -- | @type@ — the recovery type (e.g. @"store"@, @"snapshot"@, @"peer"@).
    cryrType :: Maybe Text,
    -- | @stage@ — the recovery stage (e.g. @"DONE"@, @"INDEX"@).
    cryrStage :: Maybe Text,
    -- | @source_host@ — the source node host.
    cryrSourceHost :: Maybe Text,
    -- | @source_node@ — the source node name.
    cryrSourceNode :: Maybe Text,
    -- | @target_host@ — the target node host.
    cryrTargetHost :: Maybe Text,
    -- | @target_node@ — the target node name.
    cryrTargetNode :: Maybe Text,
    -- | @repository@ — the snapshot repository (if applicable).
    cryrRepository :: Maybe Text,
    -- | @snapshot@ — the snapshot name (if applicable).
    cryrSnapshot :: Maybe Text,
    -- | @files@ — number of files to recover.
    cryrFiles :: Maybe Int64,
    -- | @files_recovered@ — files recovered so far.
    cryrFilesRecovered :: Maybe Int64,
    -- | @files_percent@ — percentage of files recovered (e.g. @"50.0%"@).
    cryrFilesPercent :: Maybe Text,
    -- | @files_total@ — total files to recover.
    cryrFilesTotal :: Maybe Int64,
    -- | @bytes@ — bytes to recover. Normalised to a raw byte count:
    -- ES 7 emits a bare integer, ES 8/9 emit a humanised size
    -- (@\"0b\"@, @\"5.3kb\"@) which is decoded via 'parseCatSize' and
    -- 'catSizeInBytes'.
    cryrBytes :: Maybe Int64,
    -- | @bytes_recovered@ — bytes recovered so far. Normalised to raw
    -- bytes (see 'cryrBytes').
    cryrBytesRecovered :: Maybe Int64,
    -- | @bytes_percent@ — percentage of bytes recovered.
    cryrBytesPercent :: Maybe Text,
    -- | @bytes_total@ — total bytes to recover. Normalised to raw
    -- bytes (see 'cryrBytes').
    cryrBytesTotal :: Maybe Int64,
    -- | @translog_ops@ — translog operations to recover.
    cryrTranslogOps :: Maybe Int64,
    -- | @translog_ops_recovered@ — translog operations recovered.
    cryrTranslogOpsRecovered :: Maybe Int64,
    -- | @translog_ops_percent@ — percentage of translog ops recovered.
    cryrTranslogOpsPercent :: Maybe Text,
    -- | The original JSON object, preserved verbatim for forward
    -- compatibility. Mirrors 'cirOther' / 'cserOther'.
    cryrOther :: Value
  }
  deriving stock (Eq, Show)

cryrIndexLens :: Lens' CatRecoveryRow (Maybe Text)
cryrIndexLens = lens cryrIndex (\x y -> x {cryrIndex = y})

cryrShardLens :: Lens' CatRecoveryRow (Maybe Word32)
cryrShardLens = lens cryrShard (\x y -> x {cryrShard = y})

cryrStartTimeLens :: Lens' CatRecoveryRow (Maybe Text)
cryrStartTimeLens = lens cryrStartTime (\x y -> x {cryrStartTime = y})

cryrStartTimeMillisLens :: Lens' CatRecoveryRow (Maybe Int64)
cryrStartTimeMillisLens = lens cryrStartTimeMillis (\x y -> x {cryrStartTimeMillis = y})

cryrStopTimeLens :: Lens' CatRecoveryRow (Maybe Text)
cryrStopTimeLens = lens cryrStopTime (\x y -> x {cryrStopTime = y})

cryrStopTimeMillisLens :: Lens' CatRecoveryRow (Maybe Int64)
cryrStopTimeMillisLens = lens cryrStopTimeMillis (\x y -> x {cryrStopTimeMillis = y})

cryrTimeLens :: Lens' CatRecoveryRow (Maybe Text)
cryrTimeLens = lens cryrTime (\x y -> x {cryrTime = y})

cryrTypeLens :: Lens' CatRecoveryRow (Maybe Text)
cryrTypeLens = lens cryrType (\x y -> x {cryrType = y})

cryrStageLens :: Lens' CatRecoveryRow (Maybe Text)
cryrStageLens = lens cryrStage (\x y -> x {cryrStage = y})

cryrSourceHostLens :: Lens' CatRecoveryRow (Maybe Text)
cryrSourceHostLens = lens cryrSourceHost (\x y -> x {cryrSourceHost = y})

cryrSourceNodeLens :: Lens' CatRecoveryRow (Maybe Text)
cryrSourceNodeLens = lens cryrSourceNode (\x y -> x {cryrSourceNode = y})

cryrTargetHostLens :: Lens' CatRecoveryRow (Maybe Text)
cryrTargetHostLens = lens cryrTargetHost (\x y -> x {cryrTargetHost = y})

cryrTargetNodeLens :: Lens' CatRecoveryRow (Maybe Text)
cryrTargetNodeLens = lens cryrTargetNode (\x y -> x {cryrTargetNode = y})

cryrRepositoryLens :: Lens' CatRecoveryRow (Maybe Text)
cryrRepositoryLens = lens cryrRepository (\x y -> x {cryrRepository = y})

cryrSnapshotLens :: Lens' CatRecoveryRow (Maybe Text)
cryrSnapshotLens = lens cryrSnapshot (\x y -> x {cryrSnapshot = y})

cryrFilesLens :: Lens' CatRecoveryRow (Maybe Int64)
cryrFilesLens = lens cryrFiles (\x y -> x {cryrFiles = y})

cryrFilesRecoveredLens :: Lens' CatRecoveryRow (Maybe Int64)
cryrFilesRecoveredLens = lens cryrFilesRecovered (\x y -> x {cryrFilesRecovered = y})

cryrFilesPercentLens :: Lens' CatRecoveryRow (Maybe Text)
cryrFilesPercentLens = lens cryrFilesPercent (\x y -> x {cryrFilesPercent = y})

cryrFilesTotalLens :: Lens' CatRecoveryRow (Maybe Int64)
cryrFilesTotalLens = lens cryrFilesTotal (\x y -> x {cryrFilesTotal = y})

cryrBytesLens :: Lens' CatRecoveryRow (Maybe Int64)
cryrBytesLens = lens cryrBytes (\x y -> x {cryrBytes = y})

cryrBytesRecoveredLens :: Lens' CatRecoveryRow (Maybe Int64)
cryrBytesRecoveredLens = lens cryrBytesRecovered (\x y -> x {cryrBytesRecovered = y})

cryrBytesPercentLens :: Lens' CatRecoveryRow (Maybe Text)
cryrBytesPercentLens = lens cryrBytesPercent (\x y -> x {cryrBytesPercent = y})

cryrBytesTotalLens :: Lens' CatRecoveryRow (Maybe Int64)
cryrBytesTotalLens = lens cryrBytesTotal (\x y -> x {cryrBytesTotal = y})

cryrTranslogOpsLens :: Lens' CatRecoveryRow (Maybe Int64)
cryrTranslogOpsLens = lens cryrTranslogOps (\x y -> x {cryrTranslogOps = y})

cryrTranslogOpsRecoveredLens :: Lens' CatRecoveryRow (Maybe Int64)
cryrTranslogOpsRecoveredLens = lens cryrTranslogOpsRecovered (\x y -> x {cryrTranslogOpsRecovered = y})

cryrTranslogOpsPercentLens :: Lens' CatRecoveryRow (Maybe Text)
cryrTranslogOpsPercentLens = lens cryrTranslogOpsPercent (\x y -> x {cryrTranslogOpsPercent = y})

cryrOtherLens :: Lens' CatRecoveryRow Value
cryrOtherLens = lens cryrOther (\x y -> x {cryrOther = y})

instance FromJSON CatRecoveryRow where
  parseJSON = withObject "CatRecoveryRow" $ \o ->
    CatRecoveryRow
      <$> o .:? "index"
      <*> (o .:? "shard" >>= traverse parseWord32)
      <*> o .:? "start_time"
      <*> (o .:? "start_time_millis" >>= traverse parseInt64)
      <*> o .:? "stop_time"
      <*> (o .:? "stop_time_millis" >>= traverse parseInt64)
      <*> o .:? "time"
      <*> o .:? "type"
      <*> o .:? "stage"
      <*> o .:? "source_host"
      <*> o .:? "source_node"
      <*> o .:? "target_host"
      <*> o .:? "target_node"
      <*> o .:? "repository"
      <*> o .:? "snapshot"
      <*> (o .:? "files" >>= traverse parseInt64)
      <*> (o .:? "files_recovered" >>= traverse parseInt64)
      <*> o .:? "files_percent"
      <*> (o .:? "files_total" >>= traverse parseInt64)
      <*> (o .:? "bytes" >>= traverse parseByteSize)
      <*> (o .:? "bytes_recovered" >>= traverse parseByteSize)
      <*> o .:? "bytes_percent"
      <*> (o .:? "bytes_total" >>= traverse parseByteSize)
      <*> (o .:? "translog_ops" >>= traverse parseInt64)
      <*> (o .:? "translog_ops_recovered" >>= traverse parseInt64)
      <*> o .:? "translog_ops_percent"
      <*> pure (Object o)
    where
      parseWord32 = parseAsString "Word32" parseReadText
      parseInt64 = parseAsString "Int64" parseReadText
      -- @bytes@/@bytes_recovered@/@bytes_total@ are byte sizes. ES 7
      -- emits a bare integer (@"0"@), but ES 8/9 default to the
      -- humanised form (@"0b"@, @"5.3kb"@). 'parseCatSize' plus
      -- 'catSizeInBytes' tolerates both and normalises to a raw byte
      -- count, matching the 'Maybe Int64' field type.
      parseByteSize = parseAsString "byte-size" $ \t -> do
        pair <- parseCatSize t
        let Bytes n = catSizeInBytes pair
        pure (fromIntegral n)

-- =========================================================================
-- @_cat\/component_templates@
-- =========================================================================
--
-- The @_cat\/component_templates@ endpoint lists the component templates
-- known to the cluster. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-component-templates.html>.
--
-- Path: @GET /_cat/component_templates[\/{name}]@, where @name@ accepts
-- wildcards. The wire shape mirrors the rest of the cat family: with
-- @format=json@ every cell is a JSON string, and @version@ is emitted
-- either as the literal string @"null"@ or as a native JSON @null@ (both
-- decode to 'Nothing' or @'Just' "null"@ respectively).

-- | A column accepted by the @h@ (header) URI parameter of
-- @_cat\/component_templates@. Every default column is enumerated;
-- anything else is captured verbatim by 'CatComponentTemplatesColOther'.
data CatComponentTemplatesColumn
  = CatComponentTemplatesColName
  | CatComponentTemplatesColVersion
  | CatComponentTemplatesColAliasCount
  | CatComponentTemplatesColMappingCount
  | CatComponentTemplatesColSettingsCount
  | CatComponentTemplatesColMetadataCount
  | CatComponentTemplatesColIncludedIn
  | CatComponentTemplatesColOther Text
  deriving stock (Eq, Show)

catComponentTemplatesColumnText :: CatComponentTemplatesColumn -> Text
catComponentTemplatesColumnText CatComponentTemplatesColName = "name"
catComponentTemplatesColumnText CatComponentTemplatesColVersion = "version"
catComponentTemplatesColumnText CatComponentTemplatesColAliasCount = "alias_count"
catComponentTemplatesColumnText CatComponentTemplatesColMappingCount = "mapping_count"
catComponentTemplatesColumnText CatComponentTemplatesColSettingsCount = "settings_count"
catComponentTemplatesColumnText CatComponentTemplatesColMetadataCount = "metadata_count"
catComponentTemplatesColumnText CatComponentTemplatesColIncludedIn = "included_in"
catComponentTemplatesColumnText (CatComponentTemplatesColOther t) = t

-- | URI parameters accepted by @GET /_cat\/component_templates@. The
-- @s@ (sort) field is a list of raw sort tokens so a caller can request
-- descending order by embedding the suffix (e.g. @"name:desc"@).
data CatComponentTemplatesOptions = CatComponentTemplatesOptions
  { cctoColumns :: Maybe (NonEmpty CatComponentTemplatesColumn),
    cctoHelp :: Maybe Bool,
    cctoSort :: Maybe (NonEmpty Text),
    cctoLocal :: Maybe Bool,
    cctoMasterTimeout :: Maybe (TimeUnits, Word32),
    cctoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultCatComponentTemplatesOptions :: CatComponentTemplatesOptions
defaultCatComponentTemplatesOptions =
  CatComponentTemplatesOptions
    { cctoColumns = Nothing,
      cctoHelp = Nothing,
      cctoSort = Nothing,
      cctoLocal = Nothing,
      cctoMasterTimeout = Nothing,
      cctoVerbose = Nothing
    }

cctoColumnsLens :: Lens' CatComponentTemplatesOptions (Maybe (NonEmpty CatComponentTemplatesColumn))
cctoColumnsLens = lens cctoColumns (\x y -> x {cctoColumns = y})

cctoHelpLens :: Lens' CatComponentTemplatesOptions (Maybe Bool)
cctoHelpLens = lens cctoHelp (\x y -> x {cctoHelp = y})

cctoSortLens :: Lens' CatComponentTemplatesOptions (Maybe (NonEmpty Text))
cctoSortLens = lens cctoSort (\x y -> x {cctoSort = y})

cctoLocalLens :: Lens' CatComponentTemplatesOptions (Maybe Bool)
cctoLocalLens = lens cctoLocal (\x y -> x {cctoLocal = y})

cctoMasterTimeoutLens :: Lens' CatComponentTemplatesOptions (Maybe (TimeUnits, Word32))
cctoMasterTimeoutLens = lens cctoMasterTimeout (\x y -> x {cctoMasterTimeout = y})

cctoVerboseLens :: Lens' CatComponentTemplatesOptions (Maybe Bool)
cctoVerboseLens = lens cctoVerbose (\x y -> x {cctoVerbose = y})

catComponentTemplatesOptionsParams :: CatComponentTemplatesOptions -> [(Text, Maybe Text)]
catComponentTemplatesOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> cctoColumns opts,
        ("help",) . Just . boolQP <$> cctoHelp opts,
        ("s",) . Just . renderSort <$> cctoSort opts,
        ("local",) . Just . boolQP <$> cctoLocal opts,
        ("master_timeout",) . Just . renderDuration <$> cctoMasterTimeout opts,
        ("v",) . Just . boolQP <$> cctoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catComponentTemplatesColumnText . toList
    renderSort = T.intercalate "," . toList

-- | The @version@ column is emitted either as the literal string @"null"@
-- or as a native JSON @null@; the parser maps the latter to 'Nothing' and
-- keeps the former verbatim.
data CatComponentTemplatesRow = CatComponentTemplatesRow
  { cctrName :: Maybe Text,
    cctrVersion :: Maybe Text,
    cctrAliasCount :: Maybe Int64,
    cctrMappingCount :: Maybe Int64,
    cctrSettingsCount :: Maybe Int64,
    cctrMetadataCount :: Maybe Int64,
    cctrIncludedIn :: Maybe Text,
    cctrOther :: Value
  }
  deriving stock (Eq, Show)

cctrNameLens :: Lens' CatComponentTemplatesRow (Maybe Text)
cctrNameLens = lens cctrName (\x y -> x {cctrName = y})

cctrVersionLens :: Lens' CatComponentTemplatesRow (Maybe Text)
cctrVersionLens = lens cctrVersion (\x y -> x {cctrVersion = y})

cctrAliasCountLens :: Lens' CatComponentTemplatesRow (Maybe Int64)
cctrAliasCountLens = lens cctrAliasCount (\x y -> x {cctrAliasCount = y})

cctrMappingCountLens :: Lens' CatComponentTemplatesRow (Maybe Int64)
cctrMappingCountLens = lens cctrMappingCount (\x y -> x {cctrMappingCount = y})

cctrSettingsCountLens :: Lens' CatComponentTemplatesRow (Maybe Int64)
cctrSettingsCountLens = lens cctrSettingsCount (\x y -> x {cctrSettingsCount = y})

cctrMetadataCountLens :: Lens' CatComponentTemplatesRow (Maybe Int64)
cctrMetadataCountLens = lens cctrMetadataCount (\x y -> x {cctrMetadataCount = y})

cctrIncludedInLens :: Lens' CatComponentTemplatesRow (Maybe Text)
cctrIncludedInLens = lens cctrIncludedIn (\x y -> x {cctrIncludedIn = y})

cctrOtherLens :: Lens' CatComponentTemplatesRow Value
cctrOtherLens = lens cctrOther (\x y -> x {cctrOther = y})

instance FromJSON CatComponentTemplatesRow where
  parseJSON = withObject "CatComponentTemplatesRow" $ \o ->
    CatComponentTemplatesRow
      <$> o .:? "name"
      <*> o .:? "version"
      <*> (o .:? "alias_count" >>= traverse parseInt64)
      <*> (o .:? "mapping_count" >>= traverse parseInt64)
      <*> (o .:? "settings_count" >>= traverse parseInt64)
      <*> (o .:? "metadata_count" >>= traverse parseInt64)
      <*> o .:? "included_in"
      <*> pure (Object o)
    where
      parseInt64 = parseAsString "Int64" parseReadText

-- =========================================================================
-- @_cat\/circuit_breaker@
-- =========================================================================
--
-- The @_cat\/circuit_breaker@ endpoint lists the JVM circuit breakers
-- registered on each node. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-circuit-breaker.html>.
--
-- Path: @GET /_cat/circuit_breaker[\/{patterns}]@, where @patterns@ is a
-- comma-separated list of regular expressions filtering the breaker
-- names. The @limit@\/@estimated@ columns are humanised sizes
-- (e.g. @"614.3mb"@); the matching @_bytes@ columns carry the raw byte
-- count as a string-encoded integer (or, defensively, a native number).

data CatCircuitBreakersColumn
  = CatCircuitBreakersColNodeId
  | CatCircuitBreakersColNodeName
  | CatCircuitBreakersColBreaker
  | CatCircuitBreakersColLimit
  | CatCircuitBreakersColLimitBytes
  | CatCircuitBreakersColEstimated
  | CatCircuitBreakersColEstimatedBytes
  | CatCircuitBreakersColTripped
  | CatCircuitBreakersColOverhead
  | CatCircuitBreakersColOther Text
  deriving stock (Eq, Show)

catCircuitBreakersColumnText :: CatCircuitBreakersColumn -> Text
catCircuitBreakersColumnText CatCircuitBreakersColNodeId = "node_id"
catCircuitBreakersColumnText CatCircuitBreakersColNodeName = "node_name"
catCircuitBreakersColumnText CatCircuitBreakersColBreaker = "breaker"
catCircuitBreakersColumnText CatCircuitBreakersColLimit = "limit"
catCircuitBreakersColumnText CatCircuitBreakersColLimitBytes = "limit_bytes"
catCircuitBreakersColumnText CatCircuitBreakersColEstimated = "estimated"
catCircuitBreakersColumnText CatCircuitBreakersColEstimatedBytes = "estimated_bytes"
catCircuitBreakersColumnText CatCircuitBreakersColTripped = "tripped"
catCircuitBreakersColumnText CatCircuitBreakersColOverhead = "overhead"
catCircuitBreakersColumnText (CatCircuitBreakersColOther t) = t

data CatCircuitBreakersOptions = CatCircuitBreakersOptions
  { ccboColumns :: Maybe (NonEmpty CatCircuitBreakersColumn),
    ccboHelp :: Maybe Bool,
    ccboSort :: Maybe (NonEmpty Text),
    ccboLocal :: Maybe Bool,
    ccboMasterTimeout :: Maybe (TimeUnits, Word32),
    ccboVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultCatCircuitBreakersOptions :: CatCircuitBreakersOptions
defaultCatCircuitBreakersOptions =
  CatCircuitBreakersOptions
    { ccboColumns = Nothing,
      ccboHelp = Nothing,
      ccboSort = Nothing,
      ccboLocal = Nothing,
      ccboMasterTimeout = Nothing,
      ccboVerbose = Nothing
    }

ccboColumnsLens :: Lens' CatCircuitBreakersOptions (Maybe (NonEmpty CatCircuitBreakersColumn))
ccboColumnsLens = lens ccboColumns (\x y -> x {ccboColumns = y})

ccboHelpLens :: Lens' CatCircuitBreakersOptions (Maybe Bool)
ccboHelpLens = lens ccboHelp (\x y -> x {ccboHelp = y})

ccboSortLens :: Lens' CatCircuitBreakersOptions (Maybe (NonEmpty Text))
ccboSortLens = lens ccboSort (\x y -> x {ccboSort = y})

ccboLocalLens :: Lens' CatCircuitBreakersOptions (Maybe Bool)
ccboLocalLens = lens ccboLocal (\x y -> x {ccboLocal = y})

ccboMasterTimeoutLens :: Lens' CatCircuitBreakersOptions (Maybe (TimeUnits, Word32))
ccboMasterTimeoutLens = lens ccboMasterTimeout (\x y -> x {ccboMasterTimeout = y})

ccboVerboseLens :: Lens' CatCircuitBreakersOptions (Maybe Bool)
ccboVerboseLens = lens ccboVerbose (\x y -> x {ccboVerbose = y})

catCircuitBreakersOptionsParams :: CatCircuitBreakersOptions -> [(Text, Maybe Text)]
catCircuitBreakersOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("h",) . Just . renderColumns <$> ccboColumns opts,
        ("help",) . Just . boolQP <$> ccboHelp opts,
        ("s",) . Just . renderSort <$> ccboSort opts,
        ("local",) . Just . boolQP <$> ccboLocal opts,
        ("master_timeout",) . Just . renderDuration <$> ccboMasterTimeout opts,
        ("v",) . Just . boolQP <$> ccboVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderColumns = T.intercalate "," . map catCircuitBreakersColumnText . toList
    renderSort = T.intercalate "," . toList

data CatCircuitBreakersRow = CatCircuitBreakersRow
  { ccbrNodeId :: Maybe Text,
    ccbrNodeName :: Maybe Text,
    ccbrBreaker :: Maybe Text,
    ccbrLimit :: Maybe Text,
    ccbrLimitBytes :: Maybe Int64,
    ccbrEstimated :: Maybe Text,
    ccbrEstimatedBytes :: Maybe Int64,
    ccbrTripped :: Maybe Int64,
    ccbrOverhead :: Maybe Text,
    ccbrOther :: Value
  }
  deriving stock (Eq, Show)

ccbrNodeIdLens :: Lens' CatCircuitBreakersRow (Maybe Text)
ccbrNodeIdLens = lens ccbrNodeId (\x y -> x {ccbrNodeId = y})

ccbrNodeNameLens :: Lens' CatCircuitBreakersRow (Maybe Text)
ccbrNodeNameLens = lens ccbrNodeName (\x y -> x {ccbrNodeName = y})

ccbrBreakerLens :: Lens' CatCircuitBreakersRow (Maybe Text)
ccbrBreakerLens = lens ccbrBreaker (\x y -> x {ccbrBreaker = y})

ccbrLimitLens :: Lens' CatCircuitBreakersRow (Maybe Text)
ccbrLimitLens = lens ccbrLimit (\x y -> x {ccbrLimit = y})

ccbrLimitBytesLens :: Lens' CatCircuitBreakersRow (Maybe Int64)
ccbrLimitBytesLens = lens ccbrLimitBytes (\x y -> x {ccbrLimitBytes = y})

ccbrEstimatedLens :: Lens' CatCircuitBreakersRow (Maybe Text)
ccbrEstimatedLens = lens ccbrEstimated (\x y -> x {ccbrEstimated = y})

ccbrEstimatedBytesLens :: Lens' CatCircuitBreakersRow (Maybe Int64)
ccbrEstimatedBytesLens = lens ccbrEstimatedBytes (\x y -> x {ccbrEstimatedBytes = y})

ccbrTrippedLens :: Lens' CatCircuitBreakersRow (Maybe Int64)
ccbrTrippedLens = lens ccbrTripped (\x y -> x {ccbrTripped = y})

ccbrOverheadLens :: Lens' CatCircuitBreakersRow (Maybe Text)
ccbrOverheadLens = lens ccbrOverhead (\x y -> x {ccbrOverhead = y})

ccbrOtherLens :: Lens' CatCircuitBreakersRow Value
ccbrOtherLens = lens ccbrOther (\x y -> x {ccbrOther = y})

instance FromJSON CatCircuitBreakersRow where
  parseJSON = withObject "CatCircuitBreakersRow" $ \o ->
    CatCircuitBreakersRow
      <$> o .:? "node_id"
      <*> o .:? "node_name"
      <*> o .:? "breaker"
      <*> o .:? "limit"
      <*> (o .:? "limit_bytes" >>= traverse parseInt64)
      <*> o .:? "estimated"
      <*> (o .:? "estimated_bytes" >>= traverse parseInt64)
      <*> (o .:? "tripped" >>= traverse parseInt64)
      <*> o .:? "overhead"
      <*> pure (Object o)
    where
      parseInt64 = parseAsString "Int64" parseReadText

-- =========================================================================
-- @_cat\/ml\/anomaly_detectors@
-- =========================================================================
--
-- The @_cat\/ml\/anomaly_detectors@ endpoint lists the machine-learning
-- anomaly-detection jobs. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-anomaly-detectors.html>.
--
-- Path: @GET /_cat/ml/anomaly_detectors[\/{job_id}]@. The full column
-- surface is very large (60+ columns); the row below types the
-- commonly-used subset and preserves anything else verbatim in
-- 'cmjrOther'. Use the 'CatMlJobsColOther' escape hatch to request
-- additional columns via the @h@ parameter.

data CatMlJobsColumn
  = CatMlJobsColId
  | CatMlJobsColState
  | CatMlJobsColAssignmentExplanation
  | CatMlJobsColFailureReason
  | CatMlJobsColOpenedTime
  | CatMlJobsColDataProcessedRecords
  | CatMlJobsColDataInputBytes
  | CatMlJobsColModelBytes
  | CatMlJobsColModelMemoryStatus
  | CatMlJobsColModelMemoryLimit
  | CatMlJobsColBucketsCount
  | CatMlJobsColNodeId
  | CatMlJobsColNodeName
  | CatMlJobsColNodeEphemeralId
  | CatMlJobsColNodeAddress
  | CatMlJobsColOther Text
  deriving stock (Eq, Show)

catMlJobsColumnText :: CatMlJobsColumn -> Text
catMlJobsColumnText CatMlJobsColId = "id"
catMlJobsColumnText CatMlJobsColState = "state"
catMlJobsColumnText CatMlJobsColAssignmentExplanation = "assignment_explanation"
catMlJobsColumnText CatMlJobsColFailureReason = "failure_reason"
catMlJobsColumnText CatMlJobsColOpenedTime = "opened_time"
catMlJobsColumnText CatMlJobsColDataProcessedRecords = "data.processed_records"
catMlJobsColumnText CatMlJobsColDataInputBytes = "data.input_bytes"
catMlJobsColumnText CatMlJobsColModelBytes = "model.bytes"
catMlJobsColumnText CatMlJobsColModelMemoryStatus = "model.memory_status"
catMlJobsColumnText CatMlJobsColModelMemoryLimit = "model.memory_limit"
catMlJobsColumnText CatMlJobsColBucketsCount = "buckets.count"
catMlJobsColumnText CatMlJobsColNodeId = "node.id"
catMlJobsColumnText CatMlJobsColNodeName = "node.name"
catMlJobsColumnText CatMlJobsColNodeEphemeralId = "node.ephemeral_id"
catMlJobsColumnText CatMlJobsColNodeAddress = "node.address"
catMlJobsColumnText (CatMlJobsColOther t) = t

-- | URI parameters accepted by @GET /_cat\/ml\/anomaly_detectors@. The
-- ML cat endpoints do not accept @local@\/@master_timeout@.
data CatMlJobsOptions = CatMlJobsOptions
  { cmjoAllowNoMatch :: Maybe Bool,
    cmjoColumns :: Maybe (NonEmpty CatMlJobsColumn),
    cmjoHelp :: Maybe Bool,
    cmjoSort :: Maybe (NonEmpty Text),
    cmjoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultCatMlJobsOptions :: CatMlJobsOptions
defaultCatMlJobsOptions =
  CatMlJobsOptions
    { cmjoAllowNoMatch = Nothing,
      cmjoColumns = Nothing,
      cmjoHelp = Nothing,
      cmjoSort = Nothing,
      cmjoVerbose = Nothing
    }

cmjoAllowNoMatchLens :: Lens' CatMlJobsOptions (Maybe Bool)
cmjoAllowNoMatchLens = lens cmjoAllowNoMatch (\x y -> x {cmjoAllowNoMatch = y})

cmjoColumnsLens :: Lens' CatMlJobsOptions (Maybe (NonEmpty CatMlJobsColumn))
cmjoColumnsLens = lens cmjoColumns (\x y -> x {cmjoColumns = y})

cmjoHelpLens :: Lens' CatMlJobsOptions (Maybe Bool)
cmjoHelpLens = lens cmjoHelp (\x y -> x {cmjoHelp = y})

cmjoSortLens :: Lens' CatMlJobsOptions (Maybe (NonEmpty Text))
cmjoSortLens = lens cmjoSort (\x y -> x {cmjoSort = y})

cmjoVerboseLens :: Lens' CatMlJobsOptions (Maybe Bool)
cmjoVerboseLens = lens cmjoVerbose (\x y -> x {cmjoVerbose = y})

catMlJobsOptionsParams :: CatMlJobsOptions -> [(Text, Maybe Text)]
catMlJobsOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("allow_no_match",) . Just . boolQP <$> cmjoAllowNoMatch opts,
        ("h",) . Just . renderColumns <$> cmjoColumns opts,
        ("help",) . Just . boolQP <$> cmjoHelp opts,
        ("s",) . Just . renderSort <$> cmjoSort opts,
        ("v",) . Just . boolQP <$> cmjoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderColumns = T.intercalate "," . map catMlJobsColumnText . toList
    renderSort = T.intercalate "," . toList

data CatMlJobsRow = CatMlJobsRow
  { cmjrId :: Maybe Text,
    cmjrState :: Maybe Text,
    cmjrAssignmentExplanation :: Maybe Text,
    cmjrFailureReason :: Maybe Text,
    cmjrOpenedTime :: Maybe Text,
    cmjrDataProcessedRecords :: Maybe Int64,
    cmjrDataInputBytes :: Maybe Int64,
    cmjrModelBytes :: Maybe Int64,
    cmjrModelMemoryStatus :: Maybe Text,
    cmjrModelMemoryLimit :: Maybe Text,
    cmjrBucketsCount :: Maybe Int64,
    cmjrNodeId :: Maybe Text,
    cmjrNodeName :: Maybe Text,
    cmjrNodeEphemeralId :: Maybe Text,
    cmjrNodeAddress :: Maybe Text,
    cmjrOther :: Value
  }
  deriving stock (Eq, Show)

cmjrIdLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrIdLens = lens cmjrId (\x y -> x {cmjrId = y})

cmjrStateLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrStateLens = lens cmjrState (\x y -> x {cmjrState = y})

cmjrAssignmentExplanationLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrAssignmentExplanationLens = lens cmjrAssignmentExplanation (\x y -> x {cmjrAssignmentExplanation = y})

cmjrFailureReasonLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrFailureReasonLens = lens cmjrFailureReason (\x y -> x {cmjrFailureReason = y})

cmjrOpenedTimeLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrOpenedTimeLens = lens cmjrOpenedTime (\x y -> x {cmjrOpenedTime = y})

cmjrDataProcessedRecordsLens :: Lens' CatMlJobsRow (Maybe Int64)
cmjrDataProcessedRecordsLens = lens cmjrDataProcessedRecords (\x y -> x {cmjrDataProcessedRecords = y})

cmjrDataInputBytesLens :: Lens' CatMlJobsRow (Maybe Int64)
cmjrDataInputBytesLens = lens cmjrDataInputBytes (\x y -> x {cmjrDataInputBytes = y})

cmjrModelBytesLens :: Lens' CatMlJobsRow (Maybe Int64)
cmjrModelBytesLens = lens cmjrModelBytes (\x y -> x {cmjrModelBytes = y})

cmjrModelMemoryStatusLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrModelMemoryStatusLens = lens cmjrModelMemoryStatus (\x y -> x {cmjrModelMemoryStatus = y})

cmjrModelMemoryLimitLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrModelMemoryLimitLens = lens cmjrModelMemoryLimit (\x y -> x {cmjrModelMemoryLimit = y})

cmjrBucketsCountLens :: Lens' CatMlJobsRow (Maybe Int64)
cmjrBucketsCountLens = lens cmjrBucketsCount (\x y -> x {cmjrBucketsCount = y})

cmjrNodeIdLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrNodeIdLens = lens cmjrNodeId (\x y -> x {cmjrNodeId = y})

cmjrNodeNameLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrNodeNameLens = lens cmjrNodeName (\x y -> x {cmjrNodeName = y})

cmjrNodeEphemeralIdLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrNodeEphemeralIdLens = lens cmjrNodeEphemeralId (\x y -> x {cmjrNodeEphemeralId = y})

cmjrNodeAddressLens :: Lens' CatMlJobsRow (Maybe Text)
cmjrNodeAddressLens = lens cmjrNodeAddress (\x y -> x {cmjrNodeAddress = y})

cmjrOtherLens :: Lens' CatMlJobsRow Value
cmjrOtherLens = lens cmjrOther (\x y -> x {cmjrOther = y})

instance FromJSON CatMlJobsRow where
  parseJSON = withObject "CatMlJobsRow" $ \o ->
    CatMlJobsRow
      <$> o .:? "id"
      <*> o .:? "state"
      <*> o .:? "assignment_explanation"
      <*> o .:? "failure_reason"
      <*> o .:? "opened_time"
      <*> (o .:? "data.processed_records" >>= traverse parseInt64)
      <*> (o .:? "data.input_bytes" >>= traverse parseInt64)
      <*> (o .:? "model.bytes" >>= traverse parseInt64)
      <*> o .:? "model.memory_status"
      <*> o .:? "model.memory_limit"
      <*> (o .:? "buckets.count" >>= traverse parseInt64)
      <*> o .:? "node.id"
      <*> o .:? "node.name"
      <*> o .:? "node.ephemeral_id"
      <*> o .:? "node.address"
      <*> pure (Object o)
    where
      parseInt64 = parseAsString "Int64" parseReadText

-- =========================================================================
-- @_cat\/ml\/data_frame\/analytics@
-- =========================================================================
--
-- The @_cat\/ml\/data_frame\/analytics@ endpoint lists the machine-learning
-- data frame analytics jobs. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-data-frame-analytics.html>.
--
-- Path: @GET /_cat/ml/data_frame/analytics[\/{id}]@. Note the slash in
-- @data_frame\/analytics@ — distinct from the bead's shorthand label.

data CatMlDataFrameAnalyticsColumn
  = CatMlDataFrameAnalyticsColId
  | CatMlDataFrameAnalyticsColType
  | CatMlDataFrameAnalyticsColCreateTime
  | CatMlDataFrameAnalyticsColVersion
  | CatMlDataFrameAnalyticsColSourceIndex
  | CatMlDataFrameAnalyticsColDestIndex
  | CatMlDataFrameAnalyticsColDescription
  | CatMlDataFrameAnalyticsColModelMemoryLimit
  | CatMlDataFrameAnalyticsColState
  | CatMlDataFrameAnalyticsColFailureReason
  | CatMlDataFrameAnalyticsColProgress
  | CatMlDataFrameAnalyticsColAssignmentExplanation
  | CatMlDataFrameAnalyticsColNodeId
  | CatMlDataFrameAnalyticsColNodeName
  | CatMlDataFrameAnalyticsColNodeEphemeralId
  | CatMlDataFrameAnalyticsColNodeAddress
  | CatMlDataFrameAnalyticsColOther Text
  deriving stock (Eq, Show)

catMlDataFrameAnalyticsColumnText :: CatMlDataFrameAnalyticsColumn -> Text
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColId = "id"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColType = "type"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColCreateTime = "create_time"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColVersion = "version"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColSourceIndex = "source_index"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColDestIndex = "dest_index"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColDescription = "description"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColModelMemoryLimit = "model_memory_limit"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColState = "state"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColFailureReason = "failure_reason"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColProgress = "progress"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColAssignmentExplanation = "assignment_explanation"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColNodeId = "node.id"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColNodeName = "node.name"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColNodeEphemeralId = "node.ephemeral_id"
catMlDataFrameAnalyticsColumnText CatMlDataFrameAnalyticsColNodeAddress = "node.address"
catMlDataFrameAnalyticsColumnText (CatMlDataFrameAnalyticsColOther t) = t

data CatMlDataFrameAnalyticsOptions = CatMlDataFrameAnalyticsOptions
  { cmfaoAllowNoMatch :: Maybe Bool,
    cmfaoColumns :: Maybe (NonEmpty CatMlDataFrameAnalyticsColumn),
    cmfaoHelp :: Maybe Bool,
    cmfaoSort :: Maybe (NonEmpty Text),
    cmfaoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultCatMlDataFrameAnalyticsOptions :: CatMlDataFrameAnalyticsOptions
defaultCatMlDataFrameAnalyticsOptions =
  CatMlDataFrameAnalyticsOptions
    { cmfaoAllowNoMatch = Nothing,
      cmfaoColumns = Nothing,
      cmfaoHelp = Nothing,
      cmfaoSort = Nothing,
      cmfaoVerbose = Nothing
    }

cmfaoAllowNoMatchLens :: Lens' CatMlDataFrameAnalyticsOptions (Maybe Bool)
cmfaoAllowNoMatchLens = lens cmfaoAllowNoMatch (\x y -> x {cmfaoAllowNoMatch = y})

cmfaoColumnsLens :: Lens' CatMlDataFrameAnalyticsOptions (Maybe (NonEmpty CatMlDataFrameAnalyticsColumn))
cmfaoColumnsLens = lens cmfaoColumns (\x y -> x {cmfaoColumns = y})

cmfaoHelpLens :: Lens' CatMlDataFrameAnalyticsOptions (Maybe Bool)
cmfaoHelpLens = lens cmfaoHelp (\x y -> x {cmfaoHelp = y})

cmfaoSortLens :: Lens' CatMlDataFrameAnalyticsOptions (Maybe (NonEmpty Text))
cmfaoSortLens = lens cmfaoSort (\x y -> x {cmfaoSort = y})

cmfaoVerboseLens :: Lens' CatMlDataFrameAnalyticsOptions (Maybe Bool)
cmfaoVerboseLens = lens cmfaoVerbose (\x y -> x {cmfaoVerbose = y})

catMlDataFrameAnalyticsOptionsParams :: CatMlDataFrameAnalyticsOptions -> [(Text, Maybe Text)]
catMlDataFrameAnalyticsOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("allow_no_match",) . Just . boolQP <$> cmfaoAllowNoMatch opts,
        ("h",) . Just . renderColumns <$> cmfaoColumns opts,
        ("help",) . Just . boolQP <$> cmfaoHelp opts,
        ("s",) . Just . renderSort <$> cmfaoSort opts,
        ("v",) . Just . boolQP <$> cmfaoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderColumns = T.intercalate "," . map catMlDataFrameAnalyticsColumnText . toList
    renderSort = T.intercalate "," . toList

data CatMlDataFrameAnalyticsRow = CatMlDataFrameAnalyticsRow
  { cmfaId :: Maybe Text,
    cmfaType :: Maybe Text,
    cmfaCreateTime :: Maybe Text,
    cmfaVersion :: Maybe Text,
    cmfaSourceIndex :: Maybe Text,
    cmfaDestIndex :: Maybe Text,
    cmfaDescription :: Maybe Text,
    cmfaModelMemoryLimit :: Maybe Text,
    cmfaState :: Maybe Text,
    cmfaFailureReason :: Maybe Text,
    cmfaProgress :: Maybe Text,
    cmfaAssignmentExplanation :: Maybe Text,
    cmfaNodeId :: Maybe Text,
    cmfaNodeName :: Maybe Text,
    cmfaNodeEphemeralId :: Maybe Text,
    cmfaNodeAddress :: Maybe Text,
    cmfaOther :: Value
  }
  deriving stock (Eq, Show)

cmfaIdLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaIdLens = lens cmfaId (\x y -> x {cmfaId = y})

cmfaTypeLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaTypeLens = lens cmfaType (\x y -> x {cmfaType = y})

cmfaCreateTimeLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaCreateTimeLens = lens cmfaCreateTime (\x y -> x {cmfaCreateTime = y})

cmfaVersionLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaVersionLens = lens cmfaVersion (\x y -> x {cmfaVersion = y})

cmfaSourceIndexLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaSourceIndexLens = lens cmfaSourceIndex (\x y -> x {cmfaSourceIndex = y})

cmfaDestIndexLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaDestIndexLens = lens cmfaDestIndex (\x y -> x {cmfaDestIndex = y})

cmfaDescriptionLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaDescriptionLens = lens cmfaDescription (\x y -> x {cmfaDescription = y})

cmfaModelMemoryLimitLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaModelMemoryLimitLens = lens cmfaModelMemoryLimit (\x y -> x {cmfaModelMemoryLimit = y})

cmfaStateLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaStateLens = lens cmfaState (\x y -> x {cmfaState = y})

cmfaFailureReasonLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaFailureReasonLens = lens cmfaFailureReason (\x y -> x {cmfaFailureReason = y})

cmfaProgressLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaProgressLens = lens cmfaProgress (\x y -> x {cmfaProgress = y})

cmfaAssignmentExplanationLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaAssignmentExplanationLens = lens cmfaAssignmentExplanation (\x y -> x {cmfaAssignmentExplanation = y})

cmfaNodeIdLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaNodeIdLens = lens cmfaNodeId (\x y -> x {cmfaNodeId = y})

cmfaNodeNameLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaNodeNameLens = lens cmfaNodeName (\x y -> x {cmfaNodeName = y})

cmfaNodeEphemeralIdLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaNodeEphemeralIdLens = lens cmfaNodeEphemeralId (\x y -> x {cmfaNodeEphemeralId = y})

cmfaNodeAddressLens :: Lens' CatMlDataFrameAnalyticsRow (Maybe Text)
cmfaNodeAddressLens = lens cmfaNodeAddress (\x y -> x {cmfaNodeAddress = y})

cmfaOtherLens :: Lens' CatMlDataFrameAnalyticsRow Value
cmfaOtherLens = lens cmfaOther (\x y -> x {cmfaOther = y})

instance FromJSON CatMlDataFrameAnalyticsRow where
  parseJSON = withObject "CatMlDataFrameAnalyticsRow" $ \o ->
    CatMlDataFrameAnalyticsRow
      <$> o .:? "id"
      <*> o .:? "type"
      <*> o .:? "create_time"
      <*> o .:? "version"
      <*> o .:? "source_index"
      <*> o .:? "dest_index"
      <*> o .:? "description"
      <*> o .:? "model_memory_limit"
      <*> o .:? "state"
      <*> o .:? "failure_reason"
      <*> o .:? "progress"
      <*> o .:? "assignment_explanation"
      <*> o .:? "node.id"
      <*> o .:? "node.name"
      <*> o .:? "node.ephemeral_id"
      <*> o .:? "node.address"
      <*> pure (Object o)

-- =========================================================================
-- @_cat\/ml\/datafeeds@
-- =========================================================================
--
-- The @_cat\/ml\/datafeeds@ endpoint lists the machine-learning datafeeds.
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-datafeeds.html>.
--
-- Path: @GET /_cat/ml/datafeeds[\/{datafeed_id}]@. Several columns carry
-- dotted JSON keys (@buckets.count@, @search.count@, @search.time@,
-- @search.bucket_avg@, @search.exp_avg_hour@).

data CatMlDatafeedsColumn
  = CatMlDatafeedsColId
  | CatMlDatafeedsColState
  | CatMlDatafeedsColAssignmentExplanation
  | CatMlDatafeedsColBucketsCount
  | CatMlDatafeedsColSearchCount
  | CatMlDatafeedsColSearchTime
  | CatMlDatafeedsColSearchBucketAvg
  | CatMlDatafeedsColSearchExpAvgHour
  | CatMlDatafeedsColNodeId
  | CatMlDatafeedsColNodeName
  | CatMlDatafeedsColNodeEphemeralId
  | CatMlDatafeedsColNodeAddress
  | CatMlDatafeedsColOther Text
  deriving stock (Eq, Show)

catMlDatafeedsColumnText :: CatMlDatafeedsColumn -> Text
catMlDatafeedsColumnText CatMlDatafeedsColId = "id"
catMlDatafeedsColumnText CatMlDatafeedsColState = "state"
catMlDatafeedsColumnText CatMlDatafeedsColAssignmentExplanation = "assignment_explanation"
catMlDatafeedsColumnText CatMlDatafeedsColBucketsCount = "buckets.count"
catMlDatafeedsColumnText CatMlDatafeedsColSearchCount = "search.count"
catMlDatafeedsColumnText CatMlDatafeedsColSearchTime = "search.time"
catMlDatafeedsColumnText CatMlDatafeedsColSearchBucketAvg = "search.bucket_avg"
catMlDatafeedsColumnText CatMlDatafeedsColSearchExpAvgHour = "search.exp_avg_hour"
catMlDatafeedsColumnText CatMlDatafeedsColNodeId = "node.id"
catMlDatafeedsColumnText CatMlDatafeedsColNodeName = "node.name"
catMlDatafeedsColumnText CatMlDatafeedsColNodeEphemeralId = "node.ephemeral_id"
catMlDatafeedsColumnText CatMlDatafeedsColNodeAddress = "node.address"
catMlDatafeedsColumnText (CatMlDatafeedsColOther t) = t

data CatMlDatafeedsOptions = CatMlDatafeedsOptions
  { cmdfoAllowNoMatch :: Maybe Bool,
    cmdfoColumns :: Maybe (NonEmpty CatMlDatafeedsColumn),
    cmdfoHelp :: Maybe Bool,
    cmdfoSort :: Maybe (NonEmpty Text),
    cmdfoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultCatMlDatafeedsOptions :: CatMlDatafeedsOptions
defaultCatMlDatafeedsOptions =
  CatMlDatafeedsOptions
    { cmdfoAllowNoMatch = Nothing,
      cmdfoColumns = Nothing,
      cmdfoHelp = Nothing,
      cmdfoSort = Nothing,
      cmdfoVerbose = Nothing
    }

cmdfoAllowNoMatchLens :: Lens' CatMlDatafeedsOptions (Maybe Bool)
cmdfoAllowNoMatchLens = lens cmdfoAllowNoMatch (\x y -> x {cmdfoAllowNoMatch = y})

cmdfoColumnsLens :: Lens' CatMlDatafeedsOptions (Maybe (NonEmpty CatMlDatafeedsColumn))
cmdfoColumnsLens = lens cmdfoColumns (\x y -> x {cmdfoColumns = y})

cmdfoHelpLens :: Lens' CatMlDatafeedsOptions (Maybe Bool)
cmdfoHelpLens = lens cmdfoHelp (\x y -> x {cmdfoHelp = y})

cmdfoSortLens :: Lens' CatMlDatafeedsOptions (Maybe (NonEmpty Text))
cmdfoSortLens = lens cmdfoSort (\x y -> x {cmdfoSort = y})

cmdfoVerboseLens :: Lens' CatMlDatafeedsOptions (Maybe Bool)
cmdfoVerboseLens = lens cmdfoVerbose (\x y -> x {cmdfoVerbose = y})

catMlDatafeedsOptionsParams :: CatMlDatafeedsOptions -> [(Text, Maybe Text)]
catMlDatafeedsOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("allow_no_match",) . Just . boolQP <$> cmdfoAllowNoMatch opts,
        ("h",) . Just . renderColumns <$> cmdfoColumns opts,
        ("help",) . Just . boolQP <$> cmdfoHelp opts,
        ("s",) . Just . renderSort <$> cmdfoSort opts,
        ("v",) . Just . boolQP <$> cmdfoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderColumns = T.intercalate "," . map catMlDatafeedsColumnText . toList
    renderSort = T.intercalate "," . toList

data CatMlDatafeedsRow = CatMlDatafeedsRow
  { cmdfId :: Maybe Text,
    cmdfState :: Maybe Text,
    cmdfAssignmentExplanation :: Maybe Text,
    cmdfBucketsCount :: Maybe Int64,
    cmdfSearchCount :: Maybe Int64,
    cmdfSearchTime :: Maybe Text,
    cmdfSearchBucketAvg :: Maybe Text,
    cmdfSearchExpAvgHour :: Maybe Text,
    cmdfNodeId :: Maybe Text,
    cmdfNodeName :: Maybe Text,
    cmdfNodeEphemeralId :: Maybe Text,
    cmdfNodeAddress :: Maybe Text,
    cmdfOther :: Value
  }
  deriving stock (Eq, Show)

cmdfIdLens :: Lens' CatMlDatafeedsRow (Maybe Text)
cmdfIdLens = lens cmdfId (\x y -> x {cmdfId = y})

cmdfStateLens :: Lens' CatMlDatafeedsRow (Maybe Text)
cmdfStateLens = lens cmdfState (\x y -> x {cmdfState = y})

cmdfAssignmentExplanationLens :: Lens' CatMlDatafeedsRow (Maybe Text)
cmdfAssignmentExplanationLens = lens cmdfAssignmentExplanation (\x y -> x {cmdfAssignmentExplanation = y})

cmdfBucketsCountLens :: Lens' CatMlDatafeedsRow (Maybe Int64)
cmdfBucketsCountLens = lens cmdfBucketsCount (\x y -> x {cmdfBucketsCount = y})

cmdfSearchCountLens :: Lens' CatMlDatafeedsRow (Maybe Int64)
cmdfSearchCountLens = lens cmdfSearchCount (\x y -> x {cmdfSearchCount = y})

cmdfSearchTimeLens :: Lens' CatMlDatafeedsRow (Maybe Text)
cmdfSearchTimeLens = lens cmdfSearchTime (\x y -> x {cmdfSearchTime = y})

cmdfSearchBucketAvgLens :: Lens' CatMlDatafeedsRow (Maybe Text)
cmdfSearchBucketAvgLens = lens cmdfSearchBucketAvg (\x y -> x {cmdfSearchBucketAvg = y})

cmdfSearchExpAvgHourLens :: Lens' CatMlDatafeedsRow (Maybe Text)
cmdfSearchExpAvgHourLens = lens cmdfSearchExpAvgHour (\x y -> x {cmdfSearchExpAvgHour = y})

cmdfNodeIdLens :: Lens' CatMlDatafeedsRow (Maybe Text)
cmdfNodeIdLens = lens cmdfNodeId (\x y -> x {cmdfNodeId = y})

cmdfNodeNameLens :: Lens' CatMlDatafeedsRow (Maybe Text)
cmdfNodeNameLens = lens cmdfNodeName (\x y -> x {cmdfNodeName = y})

cmdfNodeEphemeralIdLens :: Lens' CatMlDatafeedsRow (Maybe Text)
cmdfNodeEphemeralIdLens = lens cmdfNodeEphemeralId (\x y -> x {cmdfNodeEphemeralId = y})

cmdfNodeAddressLens :: Lens' CatMlDatafeedsRow (Maybe Text)
cmdfNodeAddressLens = lens cmdfNodeAddress (\x y -> x {cmdfNodeAddress = y})

cmdfOtherLens :: Lens' CatMlDatafeedsRow Value
cmdfOtherLens = lens cmdfOther (\x y -> x {cmdfOther = y})

instance FromJSON CatMlDatafeedsRow where
  parseJSON = withObject "CatMlDatafeedsRow" $ \o ->
    CatMlDatafeedsRow
      <$> o .:? "id"
      <*> o .:? "state"
      <*> o .:? "assignment_explanation"
      <*> (o .:? "buckets.count" >>= traverse parseInt64)
      <*> (o .:? "search.count" >>= traverse parseInt64)
      <*> o .:? "search.time"
      <*> o .:? "search.bucket_avg"
      <*> o .:? "search.exp_avg_hour"
      <*> o .:? "node.id"
      <*> o .:? "node.name"
      <*> o .:? "node.ephemeral_id"
      <*> o .:? "node.address"
      <*> pure (Object o)
    where
      parseInt64 = parseAsString "Int64" parseReadText

-- =========================================================================
-- @_cat\/ml\/trained_models@
-- =========================================================================
--
-- The @_cat\/ml\/trained_models@ endpoint lists the trained machine-learning
-- models. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-trained-models.html>.
--
-- Path: @GET /_cat/ml/trained_models[\/{model_id}]@. Supports pagination
-- via @from@\/@size@. The @heap_size@ column is a humanised size; the
-- @data_frame.id@ column carries the @"__none__"@ sentinel when the model
-- was not produced by a data frame analytics job.

data CatMlTrainedModelsColumn
  = CatMlTrainedModelsColId
  | CatMlTrainedModelsColCreatedBy
  | CatMlTrainedModelsColHeapSize
  | CatMlTrainedModelsColOperations
  | CatMlTrainedModelsColLicense
  | CatMlTrainedModelsColCreateTime
  | CatMlTrainedModelsColVersion
  | CatMlTrainedModelsColDescription
  | CatMlTrainedModelsColIngestPipelines
  | CatMlTrainedModelsColIngestCount
  | CatMlTrainedModelsColIngestTime
  | CatMlTrainedModelsColIngestCurrent
  | CatMlTrainedModelsColIngestFailed
  | CatMlTrainedModelsColDataFrameId
  | CatMlTrainedModelsColDataFrameCreateTime
  | CatMlTrainedModelsColDataFrameSourceIndex
  | CatMlTrainedModelsColDataFrameAnalysis
  | CatMlTrainedModelsColType
  | CatMlTrainedModelsColOther Text
  deriving stock (Eq, Show)

catMlTrainedModelsColumnText :: CatMlTrainedModelsColumn -> Text
catMlTrainedModelsColumnText CatMlTrainedModelsColId = "id"
catMlTrainedModelsColumnText CatMlTrainedModelsColCreatedBy = "created_by"
catMlTrainedModelsColumnText CatMlTrainedModelsColHeapSize = "heap_size"
catMlTrainedModelsColumnText CatMlTrainedModelsColOperations = "operations"
catMlTrainedModelsColumnText CatMlTrainedModelsColLicense = "license"
catMlTrainedModelsColumnText CatMlTrainedModelsColCreateTime = "create_time"
catMlTrainedModelsColumnText CatMlTrainedModelsColVersion = "version"
catMlTrainedModelsColumnText CatMlTrainedModelsColDescription = "description"
catMlTrainedModelsColumnText CatMlTrainedModelsColIngestPipelines = "ingest.pipelines"
catMlTrainedModelsColumnText CatMlTrainedModelsColIngestCount = "ingest.count"
catMlTrainedModelsColumnText CatMlTrainedModelsColIngestTime = "ingest.time"
catMlTrainedModelsColumnText CatMlTrainedModelsColIngestCurrent = "ingest.current"
catMlTrainedModelsColumnText CatMlTrainedModelsColIngestFailed = "ingest.failed"
catMlTrainedModelsColumnText CatMlTrainedModelsColDataFrameId = "data_frame.id"
catMlTrainedModelsColumnText CatMlTrainedModelsColDataFrameCreateTime = "data_frame.create_time"
catMlTrainedModelsColumnText CatMlTrainedModelsColDataFrameSourceIndex = "data_frame.source_index"
catMlTrainedModelsColumnText CatMlTrainedModelsColDataFrameAnalysis = "data_frame.analysis"
catMlTrainedModelsColumnText CatMlTrainedModelsColType = "type"
catMlTrainedModelsColumnText (CatMlTrainedModelsColOther t) = t

data CatMlTrainedModelsOptions = CatMlTrainedModelsOptions
  { cmtoAllowNoMatch :: Maybe Bool,
    cmtoFrom :: Maybe Word32,
    cmtoSize :: Maybe Word32,
    cmtoColumns :: Maybe (NonEmpty CatMlTrainedModelsColumn),
    cmtoHelp :: Maybe Bool,
    cmtoSort :: Maybe (NonEmpty Text),
    cmtoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultCatMlTrainedModelsOptions :: CatMlTrainedModelsOptions
defaultCatMlTrainedModelsOptions =
  CatMlTrainedModelsOptions
    { cmtoAllowNoMatch = Nothing,
      cmtoFrom = Nothing,
      cmtoSize = Nothing,
      cmtoColumns = Nothing,
      cmtoHelp = Nothing,
      cmtoSort = Nothing,
      cmtoVerbose = Nothing
    }

cmtoAllowNoMatchLens :: Lens' CatMlTrainedModelsOptions (Maybe Bool)
cmtoAllowNoMatchLens = lens cmtoAllowNoMatch (\x y -> x {cmtoAllowNoMatch = y})

cmtoFromLens :: Lens' CatMlTrainedModelsOptions (Maybe Word32)
cmtoFromLens = lens cmtoFrom (\x y -> x {cmtoFrom = y})

cmtoSizeLens :: Lens' CatMlTrainedModelsOptions (Maybe Word32)
cmtoSizeLens = lens cmtoSize (\x y -> x {cmtoSize = y})

cmtoColumnsLens :: Lens' CatMlTrainedModelsOptions (Maybe (NonEmpty CatMlTrainedModelsColumn))
cmtoColumnsLens = lens cmtoColumns (\x y -> x {cmtoColumns = y})

cmtoHelpLens :: Lens' CatMlTrainedModelsOptions (Maybe Bool)
cmtoHelpLens = lens cmtoHelp (\x y -> x {cmtoHelp = y})

cmtoSortLens :: Lens' CatMlTrainedModelsOptions (Maybe (NonEmpty Text))
cmtoSortLens = lens cmtoSort (\x y -> x {cmtoSort = y})

cmtoVerboseLens :: Lens' CatMlTrainedModelsOptions (Maybe Bool)
cmtoVerboseLens = lens cmtoVerbose (\x y -> x {cmtoVerbose = y})

catMlTrainedModelsOptionsParams :: CatMlTrainedModelsOptions -> [(Text, Maybe Text)]
catMlTrainedModelsOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("allow_no_match",) . Just . boolQP <$> cmtoAllowNoMatch opts,
        ("from",) . Just . showText <$> cmtoFrom opts,
        ("size",) . Just . showText <$> cmtoSize opts,
        ("h",) . Just . renderColumns <$> cmtoColumns opts,
        ("help",) . Just . boolQP <$> cmtoHelp opts,
        ("s",) . Just . renderSort <$> cmtoSort opts,
        ("v",) . Just . boolQP <$> cmtoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderColumns = T.intercalate "," . map catMlTrainedModelsColumnText . toList
    renderSort = T.intercalate "," . toList

data CatMlTrainedModelsRow = CatMlTrainedModelsRow
  { ctmrId :: Maybe Text,
    ctmrCreatedBy :: Maybe Text,
    ctmrHeapSize :: Maybe Text,
    ctmrOperations :: Maybe Text,
    ctmrLicense :: Maybe Text,
    ctmrCreateTime :: Maybe Text,
    ctmrVersion :: Maybe Text,
    ctmrDescription :: Maybe Text,
    ctmrIngestPipelines :: Maybe Text,
    ctmrIngestCount :: Maybe Text,
    ctmrIngestTime :: Maybe Text,
    ctmrIngestCurrent :: Maybe Text,
    ctmrIngestFailed :: Maybe Text,
    ctmrDataFrameId :: Maybe Text,
    ctmrDataFrameCreateTime :: Maybe Text,
    ctmrDataFrameSourceIndex :: Maybe Text,
    ctmrDataFrameAnalysis :: Maybe Text,
    ctmrType :: Maybe Text,
    ctmrOther :: Value
  }
  deriving stock (Eq, Show)

ctmrIdLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrIdLens = lens ctmrId (\x y -> x {ctmrId = y})

ctmrCreatedByLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrCreatedByLens = lens ctmrCreatedBy (\x y -> x {ctmrCreatedBy = y})

ctmrHeapSizeLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrHeapSizeLens = lens ctmrHeapSize (\x y -> x {ctmrHeapSize = y})

ctmrOperationsLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrOperationsLens = lens ctmrOperations (\x y -> x {ctmrOperations = y})

ctmrLicenseLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrLicenseLens = lens ctmrLicense (\x y -> x {ctmrLicense = y})

ctmrCreateTimeLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrCreateTimeLens = lens ctmrCreateTime (\x y -> x {ctmrCreateTime = y})

ctmrVersionLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrVersionLens = lens ctmrVersion (\x y -> x {ctmrVersion = y})

ctmrDescriptionLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrDescriptionLens = lens ctmrDescription (\x y -> x {ctmrDescription = y})

ctmrIngestPipelinesLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrIngestPipelinesLens = lens ctmrIngestPipelines (\x y -> x {ctmrIngestPipelines = y})

ctmrIngestCountLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrIngestCountLens = lens ctmrIngestCount (\x y -> x {ctmrIngestCount = y})

ctmrIngestTimeLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrIngestTimeLens = lens ctmrIngestTime (\x y -> x {ctmrIngestTime = y})

ctmrIngestCurrentLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrIngestCurrentLens = lens ctmrIngestCurrent (\x y -> x {ctmrIngestCurrent = y})

ctmrIngestFailedLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrIngestFailedLens = lens ctmrIngestFailed (\x y -> x {ctmrIngestFailed = y})

ctmrDataFrameIdLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrDataFrameIdLens = lens ctmrDataFrameId (\x y -> x {ctmrDataFrameId = y})

ctmrDataFrameCreateTimeLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrDataFrameCreateTimeLens = lens ctmrDataFrameCreateTime (\x y -> x {ctmrDataFrameCreateTime = y})

ctmrDataFrameSourceIndexLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrDataFrameSourceIndexLens = lens ctmrDataFrameSourceIndex (\x y -> x {ctmrDataFrameSourceIndex = y})

ctmrDataFrameAnalysisLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrDataFrameAnalysisLens = lens ctmrDataFrameAnalysis (\x y -> x {ctmrDataFrameAnalysis = y})

ctmrTypeLens :: Lens' CatMlTrainedModelsRow (Maybe Text)
ctmrTypeLens = lens ctmrType (\x y -> x {ctmrType = y})

ctmrOtherLens :: Lens' CatMlTrainedModelsRow Value
ctmrOtherLens = lens ctmrOther (\x y -> x {ctmrOther = y})

instance FromJSON CatMlTrainedModelsRow where
  parseJSON = withObject "CatMlTrainedModelsRow" $ \o ->
    CatMlTrainedModelsRow
      <$> o .:? "id"
      <*> o .:? "created_by"
      <*> o .:? "heap_size"
      <*> o .:? "operations"
      <*> o .:? "license"
      <*> o .:? "create_time"
      <*> o .:? "version"
      <*> o .:? "description"
      <*> o .:? "ingest.pipelines"
      <*> o .:? "ingest.count"
      <*> o .:? "ingest.time"
      <*> o .:? "ingest.current"
      <*> o .:? "ingest.failed"
      <*> o .:? "data_frame.id"
      <*> o .:? "data_frame.create_time"
      <*> o .:? "data_frame.source_index"
      <*> o .:? "data_frame.analysis"
      <*> o .:? "type"
      <*> pure (Object o)

-- =========================================================================
-- @_cat\/transforms@
-- =========================================================================
--
-- The @_cat\/transforms@ endpoint lists the transforms. See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/cat-transforms.html>.
--
-- Path: @GET /_cat/transforms[\/{transform_id}]@. Supports pagination
-- via @from@\/@size@. Several columns are emitted as native JSON @null@
-- when not yet populated (@checkpoint_progress@, @last_search_time@,
-- @changes_last_detection_time@); the parser maps those to 'Nothing'.

data CatTransformsColumn
  = CatTransformsColId
  | CatTransformsColState
  | CatTransformsColCheckpoint
  | CatTransformsColDocumentsProcessed
  | CatTransformsColCheckpointProgress
  | CatTransformsColLastSearchTime
  | CatTransformsColChangesLastDetectionTime
  | CatTransformsColCreateTime
  | CatTransformsColVersion
  | CatTransformsColSourceIndex
  | CatTransformsColDestIndex
  | CatTransformsColPipeline
  | CatTransformsColDescription
  | CatTransformsColTransformType
  | CatTransformsColFrequency
  | CatTransformsColMaxPageSearchSize
  | CatTransformsColDocsPerSecond
  | CatTransformsColReason
  | CatTransformsColSearchTotal
  | CatTransformsColSearchFailure
  | CatTransformsColSearchTime
  | CatTransformsColIndexTotal
  | CatTransformsColIndexFailure
  | CatTransformsColIndexTime
  | CatTransformsColDocumentsIndexed
  | CatTransformsColDeleteTime
  | CatTransformsColDocumentsDeleted
  | CatTransformsColTriggerCount
  | CatTransformsColPagesProcessed
  | CatTransformsColProcessingTime
  | CatTransformsColCheckpointDurationTimeExpAvg
  | CatTransformsColIndexedDocumentsExpAvg
  | CatTransformsColProcessedDocumentsExpAvg
  | CatTransformsColOther Text
  deriving stock (Eq, Show)

catTransformsColumnText :: CatTransformsColumn -> Text
catTransformsColumnText CatTransformsColId = "id"
catTransformsColumnText CatTransformsColState = "state"
catTransformsColumnText CatTransformsColCheckpoint = "checkpoint"
catTransformsColumnText CatTransformsColDocumentsProcessed = "documents_processed"
catTransformsColumnText CatTransformsColCheckpointProgress = "checkpoint_progress"
catTransformsColumnText CatTransformsColLastSearchTime = "last_search_time"
catTransformsColumnText CatTransformsColChangesLastDetectionTime = "changes_last_detection_time"
catTransformsColumnText CatTransformsColCreateTime = "create_time"
catTransformsColumnText CatTransformsColVersion = "version"
catTransformsColumnText CatTransformsColSourceIndex = "source_index"
catTransformsColumnText CatTransformsColDestIndex = "dest_index"
catTransformsColumnText CatTransformsColPipeline = "pipeline"
catTransformsColumnText CatTransformsColDescription = "description"
catTransformsColumnText CatTransformsColTransformType = "transform_type"
catTransformsColumnText CatTransformsColFrequency = "frequency"
catTransformsColumnText CatTransformsColMaxPageSearchSize = "max_page_search_size"
catTransformsColumnText CatTransformsColDocsPerSecond = "docs_per_second"
catTransformsColumnText CatTransformsColReason = "reason"
catTransformsColumnText CatTransformsColSearchTotal = "search_total"
catTransformsColumnText CatTransformsColSearchFailure = "search_failure"
catTransformsColumnText CatTransformsColSearchTime = "search_time"
catTransformsColumnText CatTransformsColIndexTotal = "index_total"
catTransformsColumnText CatTransformsColIndexFailure = "index_failure"
catTransformsColumnText CatTransformsColIndexTime = "index_time"
catTransformsColumnText CatTransformsColDocumentsIndexed = "documents_indexed"
catTransformsColumnText CatTransformsColDeleteTime = "delete_time"
catTransformsColumnText CatTransformsColDocumentsDeleted = "documents_deleted"
catTransformsColumnText CatTransformsColTriggerCount = "trigger_count"
catTransformsColumnText CatTransformsColPagesProcessed = "pages_processed"
catTransformsColumnText CatTransformsColProcessingTime = "processing_time"
catTransformsColumnText CatTransformsColCheckpointDurationTimeExpAvg = "checkpoint_duration_time_exp_avg"
catTransformsColumnText CatTransformsColIndexedDocumentsExpAvg = "indexed_documents_exp_avg"
catTransformsColumnText CatTransformsColProcessedDocumentsExpAvg = "processed_documents_exp_avg"
catTransformsColumnText (CatTransformsColOther t) = t

data CatTransformsOptions = CatTransformsOptions
  { ctxoAllowNoMatch :: Maybe Bool,
    ctxoFrom :: Maybe Word32,
    ctxoSize :: Maybe Word32,
    ctxoColumns :: Maybe (NonEmpty CatTransformsColumn),
    ctxoHelp :: Maybe Bool,
    ctxoSort :: Maybe (NonEmpty Text),
    ctxoVerbose :: Maybe Bool
  }
  deriving stock (Eq, Show)

defaultCatTransformsOptions :: CatTransformsOptions
defaultCatTransformsOptions =
  CatTransformsOptions
    { ctxoAllowNoMatch = Nothing,
      ctxoFrom = Nothing,
      ctxoSize = Nothing,
      ctxoColumns = Nothing,
      ctxoHelp = Nothing,
      ctxoSort = Nothing,
      ctxoVerbose = Nothing
    }

ctxoAllowNoMatchLens :: Lens' CatTransformsOptions (Maybe Bool)
ctxoAllowNoMatchLens = lens ctxoAllowNoMatch (\x y -> x {ctxoAllowNoMatch = y})

ctxoFromLens :: Lens' CatTransformsOptions (Maybe Word32)
ctxoFromLens = lens ctxoFrom (\x y -> x {ctxoFrom = y})

ctxoSizeLens :: Lens' CatTransformsOptions (Maybe Word32)
ctxoSizeLens = lens ctxoSize (\x y -> x {ctxoSize = y})

ctxoColumnsLens :: Lens' CatTransformsOptions (Maybe (NonEmpty CatTransformsColumn))
ctxoColumnsLens = lens ctxoColumns (\x y -> x {ctxoColumns = y})

ctxoHelpLens :: Lens' CatTransformsOptions (Maybe Bool)
ctxoHelpLens = lens ctxoHelp (\x y -> x {ctxoHelp = y})

ctxoSortLens :: Lens' CatTransformsOptions (Maybe (NonEmpty Text))
ctxoSortLens = lens ctxoSort (\x y -> x {ctxoSort = y})

ctxoVerboseLens :: Lens' CatTransformsOptions (Maybe Bool)
ctxoVerboseLens = lens ctxoVerbose (\x y -> x {ctxoVerbose = y})

catTransformsOptionsParams :: CatTransformsOptions -> [(Text, Maybe Text)]
catTransformsOptionsParams opts =
  ("format", Just "json")
    : catMaybes
      [ ("allow_no_match",) . Just . boolQP <$> ctxoAllowNoMatch opts,
        ("from",) . Just . showText <$> ctxoFrom opts,
        ("size",) . Just . showText <$> ctxoSize opts,
        ("h",) . Just . renderColumns <$> ctxoColumns opts,
        ("help",) . Just . boolQP <$> ctxoHelp opts,
        ("s",) . Just . renderSort <$> ctxoSort opts,
        ("v",) . Just . boolQP <$> ctxoVerbose opts
      ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderColumns = T.intercalate "," . map catTransformsColumnText . toList
    renderSort = T.intercalate "," . toList

data CatTransformsRow = CatTransformsRow
  { ctxrId :: Maybe Text,
    ctxrState :: Maybe Text,
    ctxrCheckpoint :: Maybe Text,
    ctxrDocumentsProcessed :: Maybe Int64,
    ctxrCheckpointProgress :: Maybe Text,
    ctxrLastSearchTime :: Maybe Text,
    ctxrChangesLastDetectionTime :: Maybe Text,
    ctxrCreateTime :: Maybe Text,
    ctxrVersion :: Maybe Text,
    ctxrSourceIndex :: Maybe Text,
    ctxrDestIndex :: Maybe Text,
    ctxrPipeline :: Maybe Text,
    ctxrDescription :: Maybe Text,
    ctxrTransformType :: Maybe Text,
    ctxrFrequency :: Maybe Text,
    ctxrMaxPageSearchSize :: Maybe Text,
    ctxrDocsPerSecond :: Maybe Text,
    ctxrReason :: Maybe Text,
    ctxrSearchTotal :: Maybe Int64,
    ctxrSearchFailure :: Maybe Int64,
    ctxrSearchTime :: Maybe Text,
    ctxrIndexTotal :: Maybe Int64,
    ctxrIndexFailure :: Maybe Int64,
    ctxrIndexTime :: Maybe Text,
    ctxrDocumentsIndexed :: Maybe Int64,
    ctxrDeleteTime :: Maybe Text,
    ctxrDocumentsDeleted :: Maybe Int64,
    ctxrTriggerCount :: Maybe Int64,
    ctxrPagesProcessed :: Maybe Int64,
    ctxrProcessingTime :: Maybe Text,
    ctxrCheckpointDurationTimeExpAvg :: Maybe Text,
    ctxrIndexedDocumentsExpAvg :: Maybe Text,
    ctxrDocumentsProcessedExpAvg :: Maybe Text,
    ctxrOther :: Value
  }
  deriving stock (Eq, Show)

ctxrIdLens :: Lens' CatTransformsRow (Maybe Text)
ctxrIdLens = lens ctxrId (\x y -> x {ctxrId = y})

ctxrStateLens :: Lens' CatTransformsRow (Maybe Text)
ctxrStateLens = lens ctxrState (\x y -> x {ctxrState = y})

ctxrCheckpointLens :: Lens' CatTransformsRow (Maybe Text)
ctxrCheckpointLens = lens ctxrCheckpoint (\x y -> x {ctxrCheckpoint = y})

ctxrDocumentsProcessedLens :: Lens' CatTransformsRow (Maybe Int64)
ctxrDocumentsProcessedLens = lens ctxrDocumentsProcessed (\x y -> x {ctxrDocumentsProcessed = y})

ctxrCheckpointProgressLens :: Lens' CatTransformsRow (Maybe Text)
ctxrCheckpointProgressLens = lens ctxrCheckpointProgress (\x y -> x {ctxrCheckpointProgress = y})

ctxrLastSearchTimeLens :: Lens' CatTransformsRow (Maybe Text)
ctxrLastSearchTimeLens = lens ctxrLastSearchTime (\x y -> x {ctxrLastSearchTime = y})

ctxrChangesLastDetectionTimeLens :: Lens' CatTransformsRow (Maybe Text)
ctxrChangesLastDetectionTimeLens = lens ctxrChangesLastDetectionTime (\x y -> x {ctxrChangesLastDetectionTime = y})

ctxrCreateTimeLens :: Lens' CatTransformsRow (Maybe Text)
ctxrCreateTimeLens = lens ctxrCreateTime (\x y -> x {ctxrCreateTime = y})

ctxrVersionLens :: Lens' CatTransformsRow (Maybe Text)
ctxrVersionLens = lens ctxrVersion (\x y -> x {ctxrVersion = y})

ctxrSourceIndexLens :: Lens' CatTransformsRow (Maybe Text)
ctxrSourceIndexLens = lens ctxrSourceIndex (\x y -> x {ctxrSourceIndex = y})

ctxrDestIndexLens :: Lens' CatTransformsRow (Maybe Text)
ctxrDestIndexLens = lens ctxrDestIndex (\x y -> x {ctxrDestIndex = y})

ctxrPipelineLens :: Lens' CatTransformsRow (Maybe Text)
ctxrPipelineLens = lens ctxrPipeline (\x y -> x {ctxrPipeline = y})

ctxrDescriptionLens :: Lens' CatTransformsRow (Maybe Text)
ctxrDescriptionLens = lens ctxrDescription (\x y -> x {ctxrDescription = y})

ctxrTransformTypeLens :: Lens' CatTransformsRow (Maybe Text)
ctxrTransformTypeLens = lens ctxrTransformType (\x y -> x {ctxrTransformType = y})

ctxrFrequencyLens :: Lens' CatTransformsRow (Maybe Text)
ctxrFrequencyLens = lens ctxrFrequency (\x y -> x {ctxrFrequency = y})

ctxrMaxPageSearchSizeLens :: Lens' CatTransformsRow (Maybe Text)
ctxrMaxPageSearchSizeLens = lens ctxrMaxPageSearchSize (\x y -> x {ctxrMaxPageSearchSize = y})

ctxrDocsPerSecondLens :: Lens' CatTransformsRow (Maybe Text)
ctxrDocsPerSecondLens = lens ctxrDocsPerSecond (\x y -> x {ctxrDocsPerSecond = y})

ctxrReasonLens :: Lens' CatTransformsRow (Maybe Text)
ctxrReasonLens = lens ctxrReason (\x y -> x {ctxrReason = y})

ctxrSearchTotalLens :: Lens' CatTransformsRow (Maybe Int64)
ctxrSearchTotalLens = lens ctxrSearchTotal (\x y -> x {ctxrSearchTotal = y})

ctxrSearchFailureLens :: Lens' CatTransformsRow (Maybe Int64)
ctxrSearchFailureLens = lens ctxrSearchFailure (\x y -> x {ctxrSearchFailure = y})

ctxrSearchTimeLens :: Lens' CatTransformsRow (Maybe Text)
ctxrSearchTimeLens = lens ctxrSearchTime (\x y -> x {ctxrSearchTime = y})

ctxrIndexTotalLens :: Lens' CatTransformsRow (Maybe Int64)
ctxrIndexTotalLens = lens ctxrIndexTotal (\x y -> x {ctxrIndexTotal = y})

ctxrIndexFailureLens :: Lens' CatTransformsRow (Maybe Int64)
ctxrIndexFailureLens = lens ctxrIndexFailure (\x y -> x {ctxrIndexFailure = y})

ctxrIndexTimeLens :: Lens' CatTransformsRow (Maybe Text)
ctxrIndexTimeLens = lens ctxrIndexTime (\x y -> x {ctxrIndexTime = y})

ctxrDocumentsIndexedLens :: Lens' CatTransformsRow (Maybe Int64)
ctxrDocumentsIndexedLens = lens ctxrDocumentsIndexed (\x y -> x {ctxrDocumentsIndexed = y})

ctxrDeleteTimeLens :: Lens' CatTransformsRow (Maybe Text)
ctxrDeleteTimeLens = lens ctxrDeleteTime (\x y -> x {ctxrDeleteTime = y})

ctxrDocumentsDeletedLens :: Lens' CatTransformsRow (Maybe Int64)
ctxrDocumentsDeletedLens = lens ctxrDocumentsDeleted (\x y -> x {ctxrDocumentsDeleted = y})

ctxrTriggerCountLens :: Lens' CatTransformsRow (Maybe Int64)
ctxrTriggerCountLens = lens ctxrTriggerCount (\x y -> x {ctxrTriggerCount = y})

ctxrPagesProcessedLens :: Lens' CatTransformsRow (Maybe Int64)
ctxrPagesProcessedLens = lens ctxrPagesProcessed (\x y -> x {ctxrPagesProcessed = y})

ctxrProcessingTimeLens :: Lens' CatTransformsRow (Maybe Text)
ctxrProcessingTimeLens = lens ctxrProcessingTime (\x y -> x {ctxrProcessingTime = y})

ctxrCheckpointDurationTimeExpAvgLens :: Lens' CatTransformsRow (Maybe Text)
ctxrCheckpointDurationTimeExpAvgLens = lens ctxrCheckpointDurationTimeExpAvg (\x y -> x {ctxrCheckpointDurationTimeExpAvg = y})

ctxrIndexedDocumentsExpAvgLens :: Lens' CatTransformsRow (Maybe Text)
ctxrIndexedDocumentsExpAvgLens = lens ctxrIndexedDocumentsExpAvg (\x y -> x {ctxrIndexedDocumentsExpAvg = y})

ctxrDocumentsProcessedExpAvgLens :: Lens' CatTransformsRow (Maybe Text)
ctxrDocumentsProcessedExpAvgLens = lens ctxrDocumentsProcessedExpAvg (\x y -> x {ctxrDocumentsProcessedExpAvg = y})

ctxrOtherLens :: Lens' CatTransformsRow Value
ctxrOtherLens = lens ctxrOther (\x y -> x {ctxrOther = y})

instance FromJSON CatTransformsRow where
  parseJSON = withObject "CatTransformsRow" $ \o ->
    CatTransformsRow
      <$> o .:? "id"
      <*> o .:? "state"
      <*> o .:? "checkpoint"
      <*> (o .:? "documents_processed" >>= traverse parseInt64)
      <*> o .:? "checkpoint_progress"
      <*> o .:? "last_search_time"
      <*> o .:? "changes_last_detection_time"
      <*> o .:? "create_time"
      <*> o .:? "version"
      <*> o .:? "source_index"
      <*> o .:? "dest_index"
      <*> o .:? "pipeline"
      <*> o .:? "description"
      <*> o .:? "transform_type"
      <*> o .:? "frequency"
      <*> o .:? "max_page_search_size"
      <*> o .:? "docs_per_second"
      <*> o .:? "reason"
      <*> (o .:? "search_total" >>= traverse parseInt64)
      <*> (o .:? "search_failure" >>= traverse parseInt64)
      <*> o .:? "search_time"
      <*> (o .:? "index_total" >>= traverse parseInt64)
      <*> (o .:? "index_failure" >>= traverse parseInt64)
      <*> o .:? "index_time"
      <*> (o .:? "documents_indexed" >>= traverse parseInt64)
      <*> o .:? "delete_time"
      <*> (o .:? "documents_deleted" >>= traverse parseInt64)
      <*> (o .:? "trigger_count" >>= traverse parseInt64)
      <*> (o .:? "pages_processed" >>= traverse parseInt64)
      <*> o .:? "processing_time"
      <*> o .:? "checkpoint_duration_time_exp_avg"
      <*> o .:? "indexed_documents_exp_avg"
      <*> o .:? "processed_documents_exp_avg"
      <*> pure (Object o)
    where
      parseInt64 = parseAsString "Int64" parseReadText
