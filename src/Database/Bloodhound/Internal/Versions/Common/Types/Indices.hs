{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.Internal.Versions.Common.Types.Indices
  ( ActiveShardCount (..),
    SamplingMethod (..),
    AliasRouting (..),
    AllocationPolicy (..),
    CompoundFormat (..),
    ComponentTemplate (..),
    ComposableTemplate (..),
    ComposableTemplateContent (..),
    ComposableTemplateOptions (..),
    Compression (..),
    CreateIndexOptions (..),
    DiskWatermark (..),
    EsDuration (..),
    FSType (..),
    FieldDefinition (..),
    FieldType (..),
    FieldMappingResponse (..),
    FieldMappingIndexEntry (..),
    FieldMappingDetail (..),
    ForceMergeIndexSettings (..),
    GetIndexTemplatesResponse (..),
    GetTemplatesResponse (..),
    ComponentTemplateInfo (..),
    GetComponentTemplatesResponse (..),
    IndexAlias (..),
    IndexAliasAction (..),
    IndexAliasCreate (..),
    IndexAliasRouting (..),
    IndexAliasSummary (..),
    IndexAliasesSummary (..),
    IndexAliasesInfo (..),
    IndexBlock (..),
    IndexDocumentSettings (..),
    IndexMappingsLimits (..),
    IndexPattern (..),
    mkIndexPattern,
    IndexSelection (..),
    IndexInfo (..),
    IndexSettings (..),
    IndexSettingsSummary (..),
    IndexTemplate (..),
    IndexTemplateInfo (..),
    TemplateInfo (..),
    JoinRelation (..),
    Mapping (..),
    MappingField (..),
    NominalDiffTimeJSON (..),
    OpenCloseIndex (..),
    ReplicaBounds (..),
    RoutingValue (..),
    RolloverConditions (..),
    RolloverResponse (..),
    ShrinkSettings (..),
    SplitSettings (..),
    CloneSettings (..),
    SearchAliasRouting (..),
    Status (..),
    TemplateName (..),
    TemplateNamePattern (..),
    SimulatedTemplate (..),
    SimulatedTemplateOverlap (..),
    UpdatableIndexSetting (..),
    UpdateAliasesOptions (..),
    defaultCreateIndexOptions,
    defaultComposableTemplateOptions,
    defaultForceMergeIndexSettings,
    defaultIndexAliasCreate,
    defaultIndexDocumentSettings,
    defaultIndexMappingsLimits,
    defaultIndexSettings,
    defaultRolloverConditions,
    defaultShrinkSettings,
    defaultSplitSettings,
    defaultCloneSettings,
    defaultUpdateAliasesOptions,
    indexBlockText,
    indexBlockToSetting,
    indexBlockToUpdatable,
    renderActiveShardCount,
    renderEsDuration,
    updateAliasesOptionsParams,

    -- * Optics
    statusNameLens,
    statusClusterNameLens,
    statusClusterUuidLens,
    statusVersionLens,
    statusTaglineLens,
    indexSettingsShardsLens,
    indexSettingsReplicasLens,
    indexSettingsMappingsLimitsLens,
    indexMappingsLimitsDepthLens,
    indexMappingsLimitsNestedFieldsLens,
    indexMappingsLimitsNestedObjectsLens,
    indexMappingsLimitsFieldNameLengthLens,
    forceMergeIndexSettingsMaxNumSegmentsLens,
    forceMergeIndexSettingsOnlyExpungeDeletesLens,
    forceMergeIndexSettingsFlushAfterOptimizeLens,
    indexSettingsSummarySummaryIndexNameLens,
    indexSettingsSummarySummaryFixedSettingsLens,
    indexSettingsSummarySummaryUpdateableLens,
    iiIndexNameLens,
    iiAliasesLens,
    iiMappingsLens,
    iiFixedSettingsLens,
    iiUpdateableSettingsLens,
    fieldDefinitionTypeLens,
    indexTemplatePatternsLens,
    indexTemplateSettingsLens,
    indexTemplateMappingsLens,
    ctIndexPatternsLens,
    ctTemplateLens,
    ctPriorityLens,
    ctVersionLens,
    ctComposedOfLens,
    ctAllowAutoCreateLens,
    cpTemplateLens,
    cpVersionLens,
    cpMetaLens,
    cpDeprecatedLens,
    ctcSettingsLens,
    ctcMappingsLens,
    ctcAliasesLens,
    ctoCreateLens,
    ctoMasterTimeoutLens,
    ctoCauseLens,
    composableTemplateOptionsParams,
    itiNameLens,
    itiIndexTemplateLens,
    getIndexTemplatesResponseTemplatesLens,
    stTemplateLens,
    stOverlappingLens,
    stOtherLens,
    stoNameLens,
    stoIndexPatternsLens,
    stoOtherLens,
    tiNameLens,
    tiOrderLens,
    tiIndexPatternsLens,
    tiSettingsLens,
    tiMappingsLens,
    tiAliasesLens,
    tiVersionLens,
    getTemplatesResponseTemplatesLens,
    ctiNameLens,
    ctiComponentTemplateLens,
    getComponentTemplatesResponseTemplatesLens,
    mappingFieldNameLens,
    mappingFieldDefinitionLens,
    mappingFieldsLens,
    fieldMappingResponseIndicesLens,
    fieldMappingIndexEntryFieldsLens,
    fieldMappingDetailFullNameLens,
    fieldMappingDetailMappingLens,
    indexAliasSrcIndexLens,
    indexAliasLens,
    indexAliasCreateRoutingLens,
    indexAliasCreateFilterLens,
    indexAliasCreateIsWriteIndexLens,
    indexAliasCreateIsHiddenLens,
    indexAliasCreateMustExistLens,
    routingValueLens,
    indexAliasesSummaryLens,
    indexAliasesInfoLens,
    indexAliasSummaryAliasLens,
    indexAliasSummaryCreateLens,
    uaoMasterTimeoutLens,
    uaoTimeoutLens,
    indexDocumentSettingsVersionControlLens,
    indexDocumentSettingsJoinRelationLens,
    indexDocumentSettingsOpTypeLens,
    indexDocumentSettingsPipelineLens,
    indexDocumentSettingsRefreshLens,
    indexDocumentSettingsWaitForActiveShardsLens,
    indexDocumentSettingsIfSeqNoLens,
    indexDocumentSettingsIfPrimaryTermLens,
    indexDocumentSettingsRequireAliasLens,
    indexDocumentSettingsTimeoutLens,

    -- * CreateIndexOptions optics
    cioSettingsLens,
    cioMappingsLens,
    cioAliasesLens,
    cioWaitForActiveShardsLens,
    cioMasterTimeoutLens,
    cioTimeoutLens,

    -- * Rollover optics
    rolloverConditionsMaxAgeLens,
    rolloverConditionsMaxDocsLens,
    rolloverConditionsMaxSizeLens,
    rolloverConditionsMaxPrimaryShardSizeLens,
    rolloverResponseAcknowledgedLens,
    rolloverResponseShardsAcknowledgedLens,
    rolloverResponseOldIndexLens,
    rolloverResponseNewIndexLens,
    rolloverResponseRolledOverLens,
    rolloverResponseDryRunLens,
    rolloverResponseConditionsLens,

    -- * Resize optics
    shrinkSettingsOptionsLens,
    splitSettingsOptionsLens,
    cloneSettingsOptionsLens,

    -- * Index Stats
    IndexStats (..),
    IndexStatAggregate (..),
    IndexStatEntry (..),
    IndexStatMetrics (..),
    IndexStatDocs (..),
    IndexStatStore (..),

    -- * Index Stats Optics
    indexStatsShardsLens,
    indexStatsAllLens,
    indexStatsIndicesLens,
    indexStatAggregatePrimariesLens,
    indexStatAggregateTotalLens,
    indexStatEntryUuidLens,
    indexStatEntryHealthLens,
    indexStatEntryStatusLens,
    indexStatEntryPrimariesLens,
    indexStatEntryTotalLens,
    indexStatMetricsDocsLens,
    indexStatMetricsStoreLens,
    indexStatMetricsOtherLens,
    indexStatDocsCountLens,
    indexStatDocsDeletedLens,
    indexStatStoreSizeInBytesLens,

    -- * Index Recovery
    IndexRecovery (..),
    ShardRecovery (..),
    ShardRecoveryIndex (..),
    ShardRecoveryFiles (..),

    -- * Index Recovery Optics
    indexRecoveryIndicesLens,
    shardRecoveryIdLens,
    shardRecoveryTypeLens,
    shardRecoveryStageLens,
    shardRecoveryPrimaryLens,
    shardRecoveryStartTimeMillisLens,
    shardRecoveryStopTimeMillisLens,
    shardRecoveryTotalTimeMillisLens,
    shardRecoverySourceLens,
    shardRecoveryTargetLens,
    shardRecoveryIndexLens,
    shardRecoveryOtherLens,
    shardRecoveryIndexFilesLens,
    shardRecoveryIndexOtherLens,
    shardRecoveryFilesTotalLens,
    shardRecoveryFilesReusedLens,
    shardRecoveryFilesRecoveredLens,
    shardRecoveryFilesPercentLens,

    -- * Index Segments
    IndexSegments (..),
    IndexSegmentsShard (..),
    SegmentRouting (..),
    SegmentInfo (..),

    -- * Index Segments Optics
    indexSegmentsShardsLens,
    indexSegmentsIndicesLens,
    indexSegmentsShardRoutingLens,
    indexSegmentsShardNumCommittedLens,
    indexSegmentsShardNumSearchLens,
    indexSegmentsShardSegmentsLens,
    segmentRoutingStateLens,
    segmentRoutingPrimaryLens,
    segmentRoutingNodeLens,
    segmentRoutingRelocatingNodeLens,
    segmentGenerationLens,
    segmentNumDocsLens,
    segmentDeletedDocsLens,
    segmentSizeInBytesLens,
    segmentMemoryInBytesLens,
    segmentCommittedLens,
    segmentSearchLens,
    segmentVersionLens,
    segmentCompoundLens,
    segmentAttributesLens,
    segmentOtherLens,

    -- * Shard Stores
    ShardStores (..),
    ShardStoresShard (..),
    ShardStore (..),
    ShardStoreNode (..),
    ShardStoreAllocation (..),
    ShardStoreException (..),

    -- * Shard Stores Optics
    shardStoresShardsLens,
    shardStoresIndicesLens,
    shardStoresShardStoresLens,
    shardStoreAllocationIdLens,
    shardStoreAllocationLens,
    shardStoreNodeLens,
    shardStoreStoreExceptionLens,
    shardStoreOtherLens,
    shardStoreNodeNameLens,
    shardStoreNodeEphemeralIdLens,
    shardStoreNodeTransportAddressLens,
    shardStoreNodeExternalIdLens,
    shardStoreNodeAttributesLens,
    shardStoreNodeRolesLens,
    shardStoreNodeVersionLens,
    shardStoreNodeMinIndexVersionLens,
    shardStoreNodeMaxIndexVersionLens,
    shardStoreNodeOtherLens,
    shardStoreExceptionTypeLens,
    shardStoreExceptionReasonLens,
    shardStoreExceptionOtherLens,

    -- * Resolve Index
    ResolveIndexOptions (..),
    defaultResolveIndexOptions,
    resolveIndexOptionsParams,
    ResolvedIndices (..),
    ResolvedIndex (..),
    ResolvedAlias (..),
    ResolvedDataStream (..),

    -- * Index ops options (open/close/flush/refresh)
    OpenCloseIndexOptions (..),
    defaultOpenCloseIndexOptions,
    openCloseIndexOptionsParams,
    FlushIndexOptions (..),
    defaultFlushIndexOptions,
    flushIndexOptionsParams,
    RefreshIndexOptions (..),
    defaultRefreshIndexOptions,
    refreshIndexOptionsParams,

    -- * Put mapping options
    PutMappingOptions (..),
    defaultPutMappingOptions,
    putMappingOptionsParams,

    -- * Index settings options (update/get)
    UpdateIndexSettingsOptions (..),
    defaultUpdateIndexSettingsOptions,
    updateIndexSettingsOptionsParams,
    GetIndexSettingsOptions (..),
    defaultGetIndexSettingsOptions,
    getIndexSettingsOptionsParams,

    -- * Shard Stores options
    ShardStoresStatus (..),
    shardStoresStatusText,
    ShardStoresOptions (..),
    defaultShardStoresOptions,
    shardStoresOptionsParams,

    -- * Resolve Index Optics
    rioExpandWildcardsLens,
    rioIgnoreUnavailableLens,
    rioAllowNoIndicesLens,
    resolvedIndicesIndicesLens,
    resolvedIndicesAliasesLens,
    resolvedIndicesDataStreamsLens,
    resolvedIndexNameLens,
    resolvedIndexAttributesLens,
    resolvedIndexAliasesLens,
    resolvedIndexDataStreamLens,
    resolvedIndexModeLens,
    resolvedIndexOtherLens,
    resolvedAliasNameLens,
    resolvedAliasIndicesLens,
    resolvedAliasOtherLens,
    resolvedDataStreamNameLens,
    resolvedDataStreamBackingIndicesLens,
    resolvedDataStreamTimestampFieldLens,
    resolvedDataStreamOtherLens,

    -- * Index ops options optics (open/close/flush/refresh)
    ocioWaitForActiveShardsLens,
    ocioIgnoreUnavailableLens,
    ocioAllowNoIndicesLens,
    ocioExpandWildcardsLens,
    ocioMasterTimeoutLens,
    ocioTimeoutLens,
    fioWaitIfOngoingLens,
    fioForceLens,
    fioIgnoreUnavailableLens,
    fioAllowNoIndicesLens,
    fioExpandWildcardsLens,
    rfioIgnoreUnavailableLens,
    rfioAllowNoIndicesLens,
    rfioExpandWildcardsLens,
    rfioForceLens,

    -- * Put mapping options optics
    pmoAllowNoIndicesLens,
    pmoExpandWildcardsLens,
    pmoIgnoreUnavailableLens,
    pmoMasterTimeoutLens,
    pmoTimeoutLens,
    pmoWriteIndexOnlyLens,

    -- * Index settings options optics (update/get)
    uisoMasterTimeoutLens,
    uisoTimeoutLens,
    uisoPreserveExistingLens,
    uisoFlatSettingsLens,
    gisoMasterTimeoutLens,
    gisoFlatSettingsLens,
    gisoIncludeDefaultsLens,
    gisoLocalLens,

    -- * Shard Stores options optics
    ssoStatusLens,
    ssoIgnoreUnavailableLens,
    ssoAllowNoIndicesLens,
    ssoExpandWildcardsLens,

    -- * Utils
    jsonObject,
  )
where

import Data.Aeson.Key qualified as AK
import Data.Aeson.KeyMap qualified as X
import Data.HashMap.Strict qualified as HM
import Data.Map.Strict qualified as M
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Data.Traversable qualified as DT
import Data.Word (Word32, Word64)
import Database.Bloodhound.Internal.Client.Doc
import Database.Bloodhound.Internal.Utils.Imports
import Database.Bloodhound.Internal.Utils.StringlyTyped
import Database.Bloodhound.Internal.Versions.Common.Types.Analysis
import Database.Bloodhound.Internal.Versions.Common.Types.ExpandWildcards
  ( ExpandWildcards,
    expandWildcardsText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Database.Bloodhound.Internal.Versions.Common.Types.Nodes
import Database.Bloodhound.Internal.Versions.Common.Types.OpType (OpType)
import Database.Bloodhound.Internal.Versions.Common.Types.Query
import Database.Bloodhound.Internal.Versions.Common.Types.Refresh (RefreshPolicy)
import Database.Bloodhound.Internal.Versions.Common.Types.Units
import GHC.Generics

-- | 'Status' is a data type for describing the JSON body returned by
--   Elasticsearch when you query its status. This was deprecated in 1.2.0.
--
--  <http://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-status.html#indices-status>
data Status = Status
  { name :: Text,
    cluster_name :: Text,
    cluster_uuid :: Text,
    version :: Version,
    tagline :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON Status where
  parseJSON (Object v) =
    Status
      <$> v
        .: "name"
      <*> v
        .: "cluster_name"
      <*> v
        .: "cluster_uuid"
      <*> v
        .: "version"
      <*> v
        .: "tagline"
  parseJSON _ = empty

statusNameLens :: Lens' Status Text
statusNameLens = lens name (\x y -> x {name = y})

statusClusterNameLens :: Lens' Status Text
statusClusterNameLens = lens cluster_name (\x y -> x {cluster_name = y})

statusClusterUuidLens :: Lens' Status Text
statusClusterUuidLens = lens cluster_uuid (\x y -> x {cluster_uuid = y})

statusVersionLens :: Lens' Status Version
statusVersionLens = lens version (\x y -> x {version = y})

statusTaglineLens :: Lens' Status Text
statusTaglineLens = lens tagline (\x y -> x {tagline = y})

-- | 'IndexSettings' is used to configure the shards and replicas when
--   you create an Elasticsearch Index.
--
--  <http://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-create-index.html>
data IndexSettings = IndexSettings
  { indexShards :: ShardCount,
    indexReplicas :: ReplicaCount,
    indexMappingsLimits :: IndexMappingsLimits
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON IndexSettings where
  toJSON (IndexSettings s r l) =
    object
      [ "settings"
          .= object
            [ "index"
                .= object ["number_of_shards" .= s, "number_of_replicas" .= r, "mapping" .= l]
            ]
      ]

instance FromJSON IndexSettings where
  parseJSON = withObject "IndexSettings" parse
    where
      parse o = do
        s <- o .: "settings"
        i <- s .: "index"
        IndexSettings
          <$> i
            .: "number_of_shards"
          <*> i
            .: "number_of_replicas"
          <*> i
            .:? "mapping"
            .!= defaultIndexMappingsLimits

indexSettingsShardsLens :: Lens' IndexSettings ShardCount
indexSettingsShardsLens = lens indexShards (\x y -> x {indexShards = y})

indexSettingsReplicasLens :: Lens' IndexSettings ReplicaCount
indexSettingsReplicasLens = lens indexReplicas (\x y -> x {indexReplicas = y})

indexSettingsMappingsLimitsLens :: Lens' IndexSettings IndexMappingsLimits
indexSettingsMappingsLimitsLens = lens indexMappingsLimits (\x y -> x {indexMappingsLimits = y})

-- | 'defaultIndexSettings' is an 'IndexSettings' with 3 shards and
--   2 replicas.
defaultIndexSettings :: IndexSettings
defaultIndexSettings = IndexSettings (ShardCount 3) (ReplicaCount 2) defaultIndexMappingsLimits

-- defaultIndexSettings is exported by Database.Bloodhound as well
-- no trailing slashes in servers, library handles building the path.

-- | 'IndexMappingsLimits is used to configure index's limits.
--  <https://www.elastic.co/guide/en/elasticsearch/reference/master/mapping-settings-limit.html>
data IndexMappingsLimits = IndexMappingsLimits
  { indexMappingsLimitDepth :: Maybe Int,
    indexMappingsLimitNestedFields :: Maybe Int,
    indexMappingsLimitNestedObjects :: Maybe Int,
    indexMappingsLimitFieldNameLength :: Maybe Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON IndexMappingsLimits where
  toJSON (IndexMappingsLimits d f o n) =
    object $
      mapMaybe
        go
        [ ("depth.limit", d),
          ("nested_fields.limit", f),
          ("nested_objects.limit", o),
          ("field_name_length.limit", n)
        ]
    where
      go (name, value) = (name .=) <$> value

instance FromJSON IndexMappingsLimits where
  parseJSON = withObject "IndexMappingsLimits" $ \o ->
    IndexMappingsLimits
      <$> o .:?? "depth"
      <*> o .:?? "nested_fields"
      <*> o .:?? "nested_objects"
      <*> o .:?? "field_name_length"
    where
      o .:?? name = optional $ do
        f <- o .: name
        f .: "limit"

indexMappingsLimitsDepthLens :: Lens' IndexMappingsLimits (Maybe Int)
indexMappingsLimitsDepthLens = lens indexMappingsLimitDepth (\x y -> x {indexMappingsLimitDepth = y})

indexMappingsLimitsNestedFieldsLens :: Lens' IndexMappingsLimits (Maybe Int)
indexMappingsLimitsNestedFieldsLens = lens indexMappingsLimitNestedFields (\x y -> x {indexMappingsLimitNestedFields = y})

indexMappingsLimitsNestedObjectsLens :: Lens' IndexMappingsLimits (Maybe Int)
indexMappingsLimitsNestedObjectsLens = lens indexMappingsLimitNestedObjects (\x y -> x {indexMappingsLimitNestedObjects = y})

indexMappingsLimitsFieldNameLengthLens :: Lens' IndexMappingsLimits (Maybe Int)
indexMappingsLimitsFieldNameLengthLens = lens indexMappingsLimitFieldNameLength (\x y -> x {indexMappingsLimitFieldNameLength = y})

defaultIndexMappingsLimits :: IndexMappingsLimits
defaultIndexMappingsLimits = IndexMappingsLimits Nothing Nothing Nothing Nothing

-- | 'ForceMergeIndexSettings' is used to configure index optimization. See
--   <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-forcemerge.html>
--   for more info.
--
--   /NOTE/ (added @bloodhound-04f.7.17@, 2026-06-20): this record
--   intentionally does /not/ model @master_timeout@ or @timeout@, even
--   though those parameters are listed on some endpoint-summary pages.
--   Verified empirically: every supported backend (ES 7.17, 8.17, 9.3;
--   OpenSearch 1.3, 2.19, 3.0) returns HTTP 400
--   @contains unrecognized parameters: [master_timeout], [timeout]@ when
--   they are sent on @POST /<index>/_forcemerge@. Do not re-add them
--   without re-checking the upstream contract.
data ForceMergeIndexSettings = ForceMergeIndexSettings
  { -- | Number of segments to optimize to. 1 will fully optimize the index. If omitted, the default behavior is to only optimize if the server deems it necessary.
    maxNumSegments :: Maybe Int,
    -- | Should the optimize process only expunge segments with deletes in them? If the purpose of the optimization is to free disk space, this should be set to True.
    onlyExpungeDeletes :: Bool,
    -- | Should a flush be performed after the optimize.
    flushAfterOptimize :: Bool
  }
  deriving stock (Eq, Show)

forceMergeIndexSettingsMaxNumSegmentsLens :: Lens' ForceMergeIndexSettings (Maybe Int)
forceMergeIndexSettingsMaxNumSegmentsLens = lens maxNumSegments (\x y -> x {maxNumSegments = y})

forceMergeIndexSettingsOnlyExpungeDeletesLens :: Lens' ForceMergeIndexSettings Bool
forceMergeIndexSettingsOnlyExpungeDeletesLens = lens onlyExpungeDeletes (\x y -> x {onlyExpungeDeletes = y})

forceMergeIndexSettingsFlushAfterOptimizeLens :: Lens' ForceMergeIndexSettings Bool
forceMergeIndexSettingsFlushAfterOptimizeLens = lens flushAfterOptimize (\x y -> x {flushAfterOptimize = y})

-- | 'defaultForceMergeIndexSettings' implements the default settings that
--   Elasticsearch uses for index optimization. 'maxNumSegments' is Nothing,
--   'onlyExpungeDeletes' is False, and flushAfterOptimize is True.
defaultForceMergeIndexSettings :: ForceMergeIndexSettings
defaultForceMergeIndexSettings = ForceMergeIndexSettings Nothing False True

-- | An Elasticsearch time-duration value rendered as @<magnitude><suffix>@
-- (e.g. @200ms@, @5s@, @1m@). Unlike 'NominalDiffTimeJSON' — which is
-- seconds-only and silently rounds sub-second values — 'EsDuration'
-- preserves the full set of time units accepted by Elasticsearch
-- (matching 'timeUnitsSuffix'). Used by settings such as slowlog
-- thresholds and @index.search.idle.after@.
--
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/api-conventions.html#time-units>
data EsDuration = EsDuration
  { edMagnitude :: Word,
    edUnit :: TimeUnits
  }
  deriving stock (Eq, Ord, Show, Generic)

-- | Render an 'EsDuration' as the bare ES wire string
-- (@<magnitude><suffix>@), e.g. @EsDuration 200 TimeUnitMilliseconds@
-- → @"200ms"@. Used both by the 'ToJSON' instance and by URI renderers.
renderEsDuration :: EsDuration -> Text
renderEsDuration (EsDuration n u) = showText n <> timeUnitsSuffix u

instance ToJSON EsDuration where
  toJSON = String . renderEsDuration

instance FromJSON EsDuration where
  parseJSON = withText "EsDuration" $ \t ->
    case parseEsDuration t of
      Just d -> pure d
      Nothing -> fail ("Invalid EsDuration (expected <n><suffix>): " <> show t)

-- | Parse the @<n><suffix>@ wire form. Multi-char suffixes (@ms@,
-- @micros@, @nanos@) are tried before their single-char tails as a
-- defensive measure — @stripSuffix@ + the all-digit check on the
-- remainder already disambiguates in practice, but trying the longest
-- suffix first keeps the match unambiguous if the digit check ever
-- loosens.
parseEsDuration :: Text -> Maybe EsDuration
parseEsDuration t = go unitsBySuffixLength
  where
    go [] = Nothing
    go (u : us) =
      case T.stripSuffix (timeUnitsSuffix u) t of
        Just digits
          | not (T.null digits),
            Just n <- readMay (T.unpack digits) ->
              Just (EsDuration n u)
        _ -> go us
    -- Longest suffix first so "ms"/"micros"/"nanos" win over "m"/"s".
    unitsBySuffixLength =
      [ TimeUnitMicroseconds,
        TimeUnitNanoseconds,
        TimeUnitMilliseconds,
        TimeUnitDays,
        TimeUnitHours,
        TimeUnitMinutes,
        TimeUnitSeconds
      ]

-- | A disk-allocation watermark value as accepted by the
-- @index.routing.allocation.disk.watermark.{low,high,flood_stage}@
-- settings. Elasticsearch accepts either a percentage string
-- (e.g. @"85%"@) or a fixed byte size (e.g. @"500gb"@).
--
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/disk-allocator.html>
data DiskWatermark
  = -- | Render as @"<n>%"@ (e.g. @DiskWatermarkPercent 85@ → @"85%"@).
    DiskWatermarkPercent Double
  | -- | Render as @"<n>b"@ using the raw byte count carried by 'Bytes'
    -- (e.g. @DiskWatermarkBytes (gigabytes 500)@ → @"500000000000b"@).
    DiskWatermarkBytes Bytes
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON DiskWatermark where
  toJSON (DiskWatermarkPercent p) = String (showText p <> "%")
  toJSON (DiskWatermarkBytes (Bytes n)) = String (showText n <> "b")

instance FromJSON DiskWatermark where
  parseJSON = withText "DiskWatermark" $ \t ->
    case parseDiskWatermark t of
      Just w -> pure w
      Nothing -> fail ("Invalid DiskWatermark: " <> show t)

-- | Parse a 'DiskWatermark' from its ES wire form: @"<n>%"@ for a
-- percentage, otherwise an ES byte-size string (@500gb@, @1024b@, bare
-- @1024@ treated as bytes).
parseDiskWatermark :: Text -> Maybe DiskWatermark
parseDiskWatermark t
  | Just rest <- T.stripSuffix "%" t = DiskWatermarkPercent <$> readMay (T.unpack rest)
  | otherwise = DiskWatermarkBytes <$> parseByteSize t

-- | Parse an ES byte-size string (@500gb@, @1024b@, bare @1024@) into
-- raw 'Bytes'. Returns 'Nothing' for an unparseable magnitude, an
-- unknown suffix, or a value that would overflow 'Bytes'\'s 'Int'
-- (e.g. an absurd @9999pb@). The multiplier is applied in 'Integer'
-- and bounds-checked before being narrowed back to 'Int'.
parseByteSize :: Text -> Maybe Bytes
parseByteSize t =
  if T.null numStr
    then Nothing
    else do
      n <- readMay (T.unpack numStr) :: Maybe Integer
      mult <- lookupMultiplier suffixStr :: Maybe Integer
      let prod = n * toInteger mult
      if prod > toInteger (maxBound :: Int)
        then Nothing
        else Just (Bytes (fromInteger prod))
  where
    isAsciiDigit c = c >= '0' && c <= '9'
    (numStr, suffixStr) = T.span isAsciiDigit t
    lookupMultiplier s = case T.unpack s of
      "" -> Just 1
      "b" -> Just 1
      "kb" -> Just 1000
      "mb" -> Just (1000 * 1000)
      "gb" -> Just (1000 * 1000 * 1000)
      "tb" -> Just (1000 * 1000 * 1000 * 1000)
      "pb" -> Just (1000 * 1000 * 1000 * 1000 * 1000)
      _ -> Nothing

-- | 'UpdatableIndexSetting' are settings which may be updated after an index is created.
--
--  <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-update-settings.html>
data UpdatableIndexSetting
  = -- | The number of replicas each shard has.
    NumberOfReplicas ReplicaCount
  | AutoExpandReplicas ReplicaBounds
  | -- | Set to True to have the index read only. False to allow writes and metadata changes.
    BlocksReadOnly Bool
  | -- | Set to True to disable read operations against the index.
    BlocksRead Bool
  | -- | Set to True to disable write operations against the index.
    BlocksWrite Bool
  | -- | Set to True to disable metadata operations against the index.
    BlocksMetaData Bool
  | -- | The async refresh interval of a shard
    RefreshInterval NominalDiffTime
  | IndexConcurrency Int
  | FailOnMergeFailure Bool
  | -- | When to flush on operations.
    TranslogFlushThresholdOps Int
  | -- | When to flush based on translog (bytes) size.
    TranslogFlushThresholdSize Bytes
  | -- | When to flush based on a period of not flushing.
    TranslogFlushThresholdPeriod NominalDiffTime
  | -- | Disables flushing. Note, should be set for a short interval and then enabled.
    TranslogDisableFlush Bool
  | -- | The maximum size of filter cache (per segment in shard).
    CacheFilterMaxSize (Maybe Bytes)
  | -- | The expire after access time for filter cache.
    CacheFilterExpire (Maybe NominalDiffTime)
  | -- | The gateway snapshot interval (only applies to shared gateways).
    GatewaySnapshotInterval NominalDiffTime
  | -- | A node matching any rule will be allowed to host shards from the index.
    RoutingAllocationInclude (NonEmpty NodeAttrFilter)
  | -- | A node matching any rule will NOT be allowed to host shards from the index.
    RoutingAllocationExclude (NonEmpty NodeAttrFilter)
  | -- | Only nodes matching all rules will be allowed to host shards from the index.
    RoutingAllocationRequire (NonEmpty NodeAttrFilter)
  | -- | Enables shard allocation for a specific index.
    RoutingAllocationEnable AllocationPolicy
  | -- | Controls the total number of shards (replicas and primaries) allowed to be allocated on a single node.
    RoutingAllocationShardsPerNode ShardCount
  | -- | When using local gateway a particular shard is recovered only if there can be allocated quorum shards in the cluster.
    RecoveryInitialShards InitialShardCount
  | GCDeletes NominalDiffTime
  | -- | Disables temporarily the purge of expired docs.
    TTLDisablePurge Bool
  | TranslogFSType FSType
  | CompressionSetting Compression
  | IndexCompoundFormat CompoundFormat
  | IndexCompoundOnFlush Bool
  | WarmerEnabled Bool
  | MappingTotalFieldsLimit Int
  | -- | Analysis is not a dynamic setting and can only be performed on a closed index.
    AnalysisSetting Analysis
  | -- | Sets a delay to the allocation of replica shards which become unassigned because a node has left, giving them chance to return. See <https://www.elastic.co/guide/en/elasticsearch/reference/5.6/delayed-allocation.html>
    UnassignedNodeLeftDelayedTimeout NominalDiffTime
  | -- | How long a shard can go without a search/get before being
    -- marked search-idle. @index.search.idle.after@ (default @30s@).
    IndexSearchIdleAfter EsDuration
  | -- | Enables or disables the request cache for the index.
    -- @index.requests.cache.enable@.
    RequestsCacheEnable Bool
  | -- | Hides the index from wildcard lookups unless explicitly requested.
    -- @index.hidden@.
    IndexHidden Bool
  | -- | Sets @index.blocks.read_only_allow_delete@ — the index can be
    -- read and documents deleted, but no writes, mapping changes, or
    -- setting changes are allowed. ES sets this automatically when a
    -- disk hits the flood-stage watermark; it can also be set manually.
    -- Distinct from 'BlocksReadOnly' (which does not allow deletes).
    BlocksReadOnlyAllowDelete Bool
  | -- | Index recovery priority (lower numbers are recovered first).
    -- @index.priority@.
    IndexPriority Int
  | -- | Disk watermark for shard allocation — low water mark.
    -- @index.routing.allocation.disk.watermark.low@.
    RoutingAllocationDiskWatermarkLow DiskWatermark
  | -- | Disk watermark for shard allocation — high water mark.
    -- @index.routing.allocation.disk.watermark.high@.
    RoutingAllocationDiskWatermarkHigh DiskWatermark
  | -- | Disk watermark for shard allocation — flood-stage water mark.
    -- @index.routing.allocation.disk.watermark.flood_stage@.
    RoutingAllocationDiskWatermarkFloodStage DiskWatermark
  | -- | Search slowlog threshold for the query phase at @warn@ level.
    -- @index.search.slowlog.threshold.query.warn@.
    SearchSlowlogThresholdQueryWarn EsDuration
  | -- | @index.search.slowlog.threshold.query.info@.
    SearchSlowlogThresholdQueryInfo EsDuration
  | -- | @index.search.slowlog.threshold.query.debug@.
    SearchSlowlogThresholdQueryDebug EsDuration
  | -- | @index.search.slowlog.threshold.query.trace@.
    SearchSlowlogThresholdQueryTrace EsDuration
  | -- | Search slowlog threshold for the fetch phase at @warn@ level.
    -- @index.search.slowlog.threshold.fetch.warn@.
    SearchSlowlogThresholdFetchWarn EsDuration
  | -- | @index.search.slowlog.threshold.fetch.info@.
    SearchSlowlogThresholdFetchInfo EsDuration
  | -- | @index.search.slowlog.threshold.fetch.debug@.
    SearchSlowlogThresholdFetchDebug EsDuration
  | -- | @index.search.slowlog.threshold.fetch.trace@.
    SearchSlowlogThresholdFetchTrace EsDuration
  | -- | Indexing slowlog threshold at @warn@ level.
    -- @index.indexing.slowlog.threshold.index.warn@.
    IndexingSlowlogThresholdIndexWarn EsDuration
  | -- | @index.indexing.slowlog.threshold.index.info@.
    IndexingSlowlogThresholdIndexInfo EsDuration
  | -- | @index.indexing.slowlog.threshold.index.debug@.
    IndexingSlowlogThresholdIndexDebug EsDuration
  | -- | @index.indexing.slowlog.threshold.index.trace@.
    IndexingSlowlogThresholdIndexTrace EsDuration
  deriving stock (Eq, Show, Generic)

attrFilterJSON :: NonEmpty NodeAttrFilter -> Value
attrFilterJSON fs =
  object
    [ fromText n .= T.intercalate "," (toList vs)
    | NodeAttrFilter (NodeAttrName n) vs <- toList fs
    ]

parseAttrFilter :: Value -> Parser (NonEmpty NodeAttrFilter)
parseAttrFilter = withObject "NonEmpty NodeAttrFilter" parse
  where
    parse o = case X.toList o of
      [] -> fail "Expected non-empty list of NodeAttrFilters"
      x : xs -> DT.mapM (uncurry parse') (x :| xs)
    parse' n = withText "Text" $ \t ->
      case T.splitOn "," t of
        fv : fvs -> return (NodeAttrFilter (NodeAttrName $ toText n) (fv :| fvs))
        [] -> fail "Expected non-empty list of filter values"

instance ToJSON UpdatableIndexSetting where
  toJSON (NumberOfReplicas x) = oPath ("index" :| ["number_of_replicas"]) x
  toJSON (AutoExpandReplicas x) = oPath ("index" :| ["auto_expand_replicas"]) x
  toJSON (RefreshInterval x) = oPath ("index" :| ["refresh_interval"]) (NominalDiffTimeJSON x)
  toJSON (IndexConcurrency x) = oPath ("index" :| ["concurrency"]) x
  toJSON (FailOnMergeFailure x) = oPath ("index" :| ["fail_on_merge_failure"]) x
  toJSON (TranslogFlushThresholdOps x) = oPath ("index" :| ["translog", "flush_threshold_ops"]) x
  toJSON (TranslogFlushThresholdSize x) = oPath ("index" :| ["translog", "flush_threshold_size"]) x
  toJSON (TranslogFlushThresholdPeriod x) = oPath ("index" :| ["translog", "flush_threshold_period"]) (NominalDiffTimeJSON x)
  toJSON (TranslogDisableFlush x) = oPath ("index" :| ["translog", "disable_flush"]) x
  toJSON (CacheFilterMaxSize x) = oPath ("index" :| ["cache", "filter", "max_size"]) x
  toJSON (CacheFilterExpire x) = oPath ("index" :| ["cache", "filter", "expire"]) (NominalDiffTimeJSON <$> x)
  toJSON (GatewaySnapshotInterval x) = oPath ("index" :| ["gateway", "snapshot_interval"]) (NominalDiffTimeJSON x)
  toJSON (RoutingAllocationInclude fs) = oPath ("index" :| ["routing", "allocation", "include"]) (attrFilterJSON fs)
  toJSON (RoutingAllocationExclude fs) = oPath ("index" :| ["routing", "allocation", "exclude"]) (attrFilterJSON fs)
  toJSON (RoutingAllocationRequire fs) = oPath ("index" :| ["routing", "allocation", "require"]) (attrFilterJSON fs)
  toJSON (RoutingAllocationEnable x) = oPath ("index" :| ["routing", "allocation", "enable"]) x
  toJSON (RoutingAllocationShardsPerNode x) = oPath ("index" :| ["routing", "allocation", "total_shards_per_node"]) x
  toJSON (RecoveryInitialShards x) = oPath ("index" :| ["recovery", "initial_shards"]) x
  toJSON (GCDeletes x) = oPath ("index" :| ["gc_deletes"]) (NominalDiffTimeJSON x)
  toJSON (TTLDisablePurge x) = oPath ("index" :| ["ttl", "disable_purge"]) x
  toJSON (TranslogFSType x) = oPath ("index" :| ["translog", "fs", "type"]) x
  toJSON (CompressionSetting x) = oPath ("index" :| ["codec"]) x
  toJSON (IndexCompoundFormat x) = oPath ("index" :| ["compound_format"]) x
  toJSON (IndexCompoundOnFlush x) = oPath ("index" :| ["compound_on_flush"]) x
  toJSON (WarmerEnabled x) = oPath ("index" :| ["warmer", "enabled"]) x
  toJSON (BlocksReadOnly x) = oPath ("index" :| ["blocks", "read_only"]) x
  toJSON (BlocksRead x) = oPath ("index" :| ["blocks", "read"]) x
  toJSON (BlocksWrite x) = oPath ("index" :| ["blocks", "write"]) x
  toJSON (BlocksMetaData x) = oPath ("index" :| ["blocks", "metadata"]) x
  toJSON (MappingTotalFieldsLimit x) = oPath ("index" :| ["mapping", "total_fields", "limit"]) x
  toJSON (AnalysisSetting x) = oPath ("index" :| ["analysis"]) x
  toJSON (UnassignedNodeLeftDelayedTimeout x) = oPath ("index" :| ["unassigned", "node_left", "delayed_timeout"]) (NominalDiffTimeJSON x)
  toJSON (IndexSearchIdleAfter x) = oPath ("index" :| ["search", "idle", "after"]) x
  toJSON (RequestsCacheEnable x) = oPath ("index" :| ["requests", "cache", "enable"]) x
  toJSON (IndexHidden x) = oPath ("index" :| ["hidden"]) x
  toJSON (BlocksReadOnlyAllowDelete x) = oPath ("index" :| ["blocks", "read_only_allow_delete"]) x
  toJSON (IndexPriority x) = oPath ("index" :| ["priority"]) x
  toJSON (RoutingAllocationDiskWatermarkLow x) = oPath ("index" :| ["routing", "allocation", "disk", "watermark", "low"]) x
  toJSON (RoutingAllocationDiskWatermarkHigh x) = oPath ("index" :| ["routing", "allocation", "disk", "watermark", "high"]) x
  toJSON (RoutingAllocationDiskWatermarkFloodStage x) = oPath ("index" :| ["routing", "allocation", "disk", "watermark", "flood_stage"]) x
  toJSON (SearchSlowlogThresholdQueryWarn x) = oPath ("index" :| ["search", "slowlog", "threshold", "query", "warn"]) x
  toJSON (SearchSlowlogThresholdQueryInfo x) = oPath ("index" :| ["search", "slowlog", "threshold", "query", "info"]) x
  toJSON (SearchSlowlogThresholdQueryDebug x) = oPath ("index" :| ["search", "slowlog", "threshold", "query", "debug"]) x
  toJSON (SearchSlowlogThresholdQueryTrace x) = oPath ("index" :| ["search", "slowlog", "threshold", "query", "trace"]) x
  toJSON (SearchSlowlogThresholdFetchWarn x) = oPath ("index" :| ["search", "slowlog", "threshold", "fetch", "warn"]) x
  toJSON (SearchSlowlogThresholdFetchInfo x) = oPath ("index" :| ["search", "slowlog", "threshold", "fetch", "info"]) x
  toJSON (SearchSlowlogThresholdFetchDebug x) = oPath ("index" :| ["search", "slowlog", "threshold", "fetch", "debug"]) x
  toJSON (SearchSlowlogThresholdFetchTrace x) = oPath ("index" :| ["search", "slowlog", "threshold", "fetch", "trace"]) x
  toJSON (IndexingSlowlogThresholdIndexWarn x) = oPath ("index" :| ["indexing", "slowlog", "threshold", "index", "warn"]) x
  toJSON (IndexingSlowlogThresholdIndexInfo x) = oPath ("index" :| ["indexing", "slowlog", "threshold", "index", "info"]) x
  toJSON (IndexingSlowlogThresholdIndexDebug x) = oPath ("index" :| ["indexing", "slowlog", "threshold", "index", "debug"]) x
  toJSON (IndexingSlowlogThresholdIndexTrace x) = oPath ("index" :| ["indexing", "slowlog", "threshold", "index", "trace"]) x

instance FromJSON UpdatableIndexSetting where
  parseJSON = withObject "UpdatableIndexSetting" parse
    where
      parse o =
        numberOfReplicas
          `taggedAt` ["index", "number_of_replicas"]
          <|> autoExpandReplicas
          `taggedAt` ["index", "auto_expand_replicas"]
          <|> refreshInterval
          `taggedAt` ["index", "refresh_interval"]
          <|> indexConcurrency
          `taggedAt` ["index", "concurrency"]
          <|> failOnMergeFailure
          `taggedAt` ["index", "fail_on_merge_failure"]
          <|> translogFlushThresholdOps
          `taggedAt` ["index", "translog", "flush_threshold_ops"]
          <|> translogFlushThresholdSize
          `taggedAt` ["index", "translog", "flush_threshold_size"]
          <|> translogFlushThresholdPeriod
          `taggedAt` ["index", "translog", "flush_threshold_period"]
          <|> translogDisableFlush
          `taggedAt` ["index", "translog", "disable_flush"]
          <|> cacheFilterMaxSize
          `taggedAt` ["index", "cache", "filter", "max_size"]
          <|> cacheFilterExpire
          `taggedAt` ["index", "cache", "filter", "expire"]
          <|> gatewaySnapshotInterval
          `taggedAt` ["index", "gateway", "snapshot_interval"]
          <|> routingAllocationInclude
          `taggedAt` ["index", "routing", "allocation", "include"]
          <|> routingAllocationExclude
          `taggedAt` ["index", "routing", "allocation", "exclude"]
          <|> routingAllocationRequire
          `taggedAt` ["index", "routing", "allocation", "require"]
          <|> routingAllocationEnable
          `taggedAt` ["index", "routing", "allocation", "enable"]
          <|> routingAllocationShardsPerNode
          `taggedAt` ["index", "routing", "allocation", "total_shards_per_node"]
          <|> recoveryInitialShards
          `taggedAt` ["index", "recovery", "initial_shards"]
          <|> gcDeletes
          `taggedAt` ["index", "gc_deletes"]
          <|> ttlDisablePurge
          `taggedAt` ["index", "ttl", "disable_purge"]
          <|> translogFSType
          `taggedAt` ["index", "translog", "fs", "type"]
          <|> compressionSetting
          `taggedAt` ["index", "codec"]
          <|> compoundFormat
          `taggedAt` ["index", "compound_format"]
          <|> compoundOnFlush
          `taggedAt` ["index", "compound_on_flush"]
          <|> warmerEnabled
          `taggedAt` ["index", "warmer", "enabled"]
          <|> blocksReadOnly
          `taggedAt` ["index", "blocks", "read_only"]
          <|> blocksRead
          `taggedAt` ["index", "blocks", "read"]
          <|> blocksWrite
          `taggedAt` ["index", "blocks", "write"]
          <|> blocksMetaData
          `taggedAt` ["index", "blocks", "metadata"]
          <|> mappingTotalFieldsLimit
          `taggedAt` ["index", "mapping", "total_fields", "limit"]
          <|> analysisSetting
          `taggedAt` ["index", "analysis"]
          <|> unassignedNodeLeftDelayedTimeout
          `taggedAt` ["index", "unassigned", "node_left", "delayed_timeout"]
          <|> indexSearchIdleAfter
          `taggedAt` ["index", "search", "idle", "after"]
          <|> requestsCacheEnable
          `taggedAt` ["index", "requests", "cache", "enable"]
          <|> indexHidden
          `taggedAt` ["index", "hidden"]
          <|> blocksReadOnlyAllowDelete
          `taggedAt` ["index", "blocks", "read_only_allow_delete"]
          <|> indexPriority
          `taggedAt` ["index", "priority"]
          <|> routingAllocationDiskWatermarkLow
          `taggedAt` ["index", "routing", "allocation", "disk", "watermark", "low"]
          <|> routingAllocationDiskWatermarkHigh
          `taggedAt` ["index", "routing", "allocation", "disk", "watermark", "high"]
          <|> routingAllocationDiskWatermarkFloodStage
          `taggedAt` ["index", "routing", "allocation", "disk", "watermark", "flood_stage"]
          <|> searchSlowlogThresholdQueryWarn
          `taggedAt` ["index", "search", "slowlog", "threshold", "query", "warn"]
          <|> searchSlowlogThresholdQueryInfo
          `taggedAt` ["index", "search", "slowlog", "threshold", "query", "info"]
          <|> searchSlowlogThresholdQueryDebug
          `taggedAt` ["index", "search", "slowlog", "threshold", "query", "debug"]
          <|> searchSlowlogThresholdQueryTrace
          `taggedAt` ["index", "search", "slowlog", "threshold", "query", "trace"]
          <|> searchSlowlogThresholdFetchWarn
          `taggedAt` ["index", "search", "slowlog", "threshold", "fetch", "warn"]
          <|> searchSlowlogThresholdFetchInfo
          `taggedAt` ["index", "search", "slowlog", "threshold", "fetch", "info"]
          <|> searchSlowlogThresholdFetchDebug
          `taggedAt` ["index", "search", "slowlog", "threshold", "fetch", "debug"]
          <|> searchSlowlogThresholdFetchTrace
          `taggedAt` ["index", "search", "slowlog", "threshold", "fetch", "trace"]
          <|> indexingSlowlogThresholdIndexWarn
          `taggedAt` ["index", "indexing", "slowlog", "threshold", "index", "warn"]
          <|> indexingSlowlogThresholdIndexInfo
          `taggedAt` ["index", "indexing", "slowlog", "threshold", "index", "info"]
          <|> indexingSlowlogThresholdIndexDebug
          `taggedAt` ["index", "indexing", "slowlog", "threshold", "index", "debug"]
          <|> indexingSlowlogThresholdIndexTrace
          `taggedAt` ["index", "indexing", "slowlog", "threshold", "index", "trace"]
        where
          taggedAt :: (FromJSON a) => (a -> Parser b) -> [Key] -> Parser b
          taggedAt f ks = taggedAt' f (Object o) ks
      taggedAt' f v [] =
        f =<< (parseJSON v <|> parseJSON (unStringlyTypeJSON v))
      taggedAt' f v (k : ks) =
        withObject
          "Object"
          ( \o -> do
              v' <- o .: k
              taggedAt' f v' ks
          )
          v
      numberOfReplicas = pure . NumberOfReplicas
      autoExpandReplicas = pure . AutoExpandReplicas
      refreshInterval = pure . RefreshInterval . ndtJSON
      indexConcurrency = pure . IndexConcurrency
      failOnMergeFailure = pure . FailOnMergeFailure
      translogFlushThresholdOps = pure . TranslogFlushThresholdOps
      translogFlushThresholdSize = pure . TranslogFlushThresholdSize
      translogFlushThresholdPeriod = pure . TranslogFlushThresholdPeriod . ndtJSON
      translogDisableFlush = pure . TranslogDisableFlush
      cacheFilterMaxSize = pure . CacheFilterMaxSize
      cacheFilterExpire = pure . CacheFilterExpire . fmap ndtJSON
      gatewaySnapshotInterval = pure . GatewaySnapshotInterval . ndtJSON
      routingAllocationInclude = fmap RoutingAllocationInclude . parseAttrFilter
      routingAllocationExclude = fmap RoutingAllocationExclude . parseAttrFilter
      routingAllocationRequire = fmap RoutingAllocationRequire . parseAttrFilter
      routingAllocationEnable = pure . RoutingAllocationEnable
      routingAllocationShardsPerNode = pure . RoutingAllocationShardsPerNode
      recoveryInitialShards = pure . RecoveryInitialShards
      gcDeletes = pure . GCDeletes . ndtJSON
      ttlDisablePurge = pure . TTLDisablePurge
      translogFSType = pure . TranslogFSType
      compressionSetting = pure . CompressionSetting
      compoundFormat = pure . IndexCompoundFormat
      compoundOnFlush = pure . IndexCompoundOnFlush
      warmerEnabled = pure . WarmerEnabled
      blocksReadOnly = pure . BlocksReadOnly
      blocksRead = pure . BlocksRead
      blocksWrite = pure . BlocksWrite
      blocksMetaData = pure . BlocksMetaData
      mappingTotalFieldsLimit = pure . MappingTotalFieldsLimit
      analysisSetting = pure . AnalysisSetting
      unassignedNodeLeftDelayedTimeout = pure . UnassignedNodeLeftDelayedTimeout . ndtJSON
      indexSearchIdleAfter = pure . IndexSearchIdleAfter
      requestsCacheEnable = pure . RequestsCacheEnable
      indexHidden = pure . IndexHidden
      blocksReadOnlyAllowDelete = pure . BlocksReadOnlyAllowDelete
      indexPriority = pure . IndexPriority
      routingAllocationDiskWatermarkLow = pure . RoutingAllocationDiskWatermarkLow
      routingAllocationDiskWatermarkHigh = pure . RoutingAllocationDiskWatermarkHigh
      routingAllocationDiskWatermarkFloodStage = pure . RoutingAllocationDiskWatermarkFloodStage
      searchSlowlogThresholdQueryWarn = pure . SearchSlowlogThresholdQueryWarn
      searchSlowlogThresholdQueryInfo = pure . SearchSlowlogThresholdQueryInfo
      searchSlowlogThresholdQueryDebug = pure . SearchSlowlogThresholdQueryDebug
      searchSlowlogThresholdQueryTrace = pure . SearchSlowlogThresholdQueryTrace
      searchSlowlogThresholdFetchWarn = pure . SearchSlowlogThresholdFetchWarn
      searchSlowlogThresholdFetchInfo = pure . SearchSlowlogThresholdFetchInfo
      searchSlowlogThresholdFetchDebug = pure . SearchSlowlogThresholdFetchDebug
      searchSlowlogThresholdFetchTrace = pure . SearchSlowlogThresholdFetchTrace
      indexingSlowlogThresholdIndexWarn = pure . IndexingSlowlogThresholdIndexWarn
      indexingSlowlogThresholdIndexInfo = pure . IndexingSlowlogThresholdIndexInfo
      indexingSlowlogThresholdIndexDebug = pure . IndexingSlowlogThresholdIndexDebug
      indexingSlowlogThresholdIndexTrace = pure . IndexingSlowlogThresholdIndexTrace

data ReplicaBounds
  = ReplicasBounded Int Int
  | ReplicasLowerBounded Int
  | ReplicasUnbounded
  deriving stock (Eq, Show)

instance ToJSON ReplicaBounds where
  toJSON (ReplicasBounded a b) = String (showText a <> "-" <> showText b)
  toJSON (ReplicasLowerBounded a) = String (showText a <> "-all")
  toJSON ReplicasUnbounded = Bool False

instance FromJSON ReplicaBounds where
  parseJSON v =
    withText "ReplicaBounds" parseText v
      <|> withBool "ReplicaBounds" parseBool v
    where
      parseText t = case T.splitOn "-" t of
        [a, "all"] -> ReplicasLowerBounded <$> parseReadText a
        [a, b] ->
          ReplicasBounded
            <$> parseReadText a
            <*> parseReadText b
        _ -> fail ("Could not parse ReplicaBounds: " <> show t)
      parseBool False = pure ReplicasUnbounded
      parseBool _ = fail "ReplicasUnbounded cannot be represented with True"

data Compression
  = -- | Compress with LZ4
    CompressionDefault
  | -- | Compress with DEFLATE. Elastic
    --   <https://www.elastic.co/blog/elasticsearch-storage-the-true-story-2.0 blogs>
    --   that this can reduce disk use by 15%-25%.
    CompressionBest
  | -- | ZSTD compression. Native on OpenSearch (accepted as the
    -- @index.codec@ value @"zstd"@ from OpenSearch 2.4); on Elasticsearch
    -- the @best_compression@ codec already uses ZSTD internally, so this
    -- constructor is primarily of interest for OpenSearch backends.
    CompressionZstd
  deriving stock (Eq, Show, Generic)

instance ToJSON Compression where
  toJSON x = case x of
    CompressionDefault -> toJSON ("default" :: Text)
    CompressionBest -> toJSON ("best_compression" :: Text)
    CompressionZstd -> toJSON ("zstd" :: Text)

instance FromJSON Compression where
  parseJSON = withText "Compression" $ \t -> case t of
    "default" -> return CompressionDefault
    "best_compression" -> return CompressionBest
    "zstd" -> return CompressionZstd
    _ -> fail ("invalid compression codec: " <> show t)

data FSType
  = FSSimple
  | FSBuffered
  deriving stock (Eq, Show, Generic)

instance ToJSON FSType where
  toJSON FSSimple = "simple"
  toJSON FSBuffered = "buffered"

instance FromJSON FSType where
  parseJSON = withText "FSType" parse
    where
      parse "simple" = pure FSSimple
      parse "buffered" = pure FSBuffered
      parse t = fail ("Invalid FSType: " <> show t)

data CompoundFormat
  = CompoundFileFormat Bool
  | -- | percentage between 0 and 1 where 0 is false, 1 is true
    MergeSegmentVsTotalIndex Double
  deriving stock (Eq, Show, Generic)

instance ToJSON CompoundFormat where
  toJSON (CompoundFileFormat x) = Bool x
  toJSON (MergeSegmentVsTotalIndex x) = toJSON x

instance FromJSON CompoundFormat where
  parseJSON v =
    CompoundFileFormat
      <$> parseJSON v
        <|> MergeSegmentVsTotalIndex
      <$> parseJSON v

newtype NominalDiffTimeJSON = NominalDiffTimeJSON {ndtJSON :: NominalDiffTime}

instance ToJSON NominalDiffTimeJSON where
  toJSON (NominalDiffTimeJSON t) = String (showText (round t :: Integer) <> "s")

instance FromJSON NominalDiffTimeJSON where
  parseJSON = withText "NominalDiffTime" parse
    where
      parse t = case T.takeEnd 1 t of
        "s" -> NominalDiffTimeJSON . fromInteger <$> parseReadText (T.dropEnd 1 t)
        _ -> fail "Invalid or missing NominalDiffTime unit (expected s)"

data IndexSettingsSummary = IndexSettingsSummary
  { sSummaryIndexName :: IndexName,
    sSummaryFixedSettings :: IndexSettings,
    sSummaryUpdateable :: [UpdatableIndexSetting]
  }
  deriving stock (Eq, Show)

indexSettingsSummarySummaryIndexNameLens :: Lens' IndexSettingsSummary IndexName
indexSettingsSummarySummaryIndexNameLens = lens sSummaryIndexName (\x y -> x {sSummaryIndexName = y})

indexSettingsSummarySummaryFixedSettingsLens :: Lens' IndexSettingsSummary IndexSettings
indexSettingsSummarySummaryFixedSettingsLens = lens sSummaryFixedSettings (\x y -> x {sSummaryFixedSettings = y})

indexSettingsSummarySummaryUpdateableLens :: Lens' IndexSettingsSummary [UpdatableIndexSetting]
indexSettingsSummarySummaryUpdateableLens = lens sSummaryUpdateable (\x y -> x {sSummaryUpdateable = y})

parseSettings :: Object -> Parser [UpdatableIndexSetting]
parseSettings o = do
  o' <- o .: "index"
  -- slice the index object into singleton hashmaps and try to parse each
  parses <- forM (HM.toList o') $ \(k, v) -> do
    -- Each (k,v) is presented to the parser in two shapes: the
    -- singleton at the root ({k:v}) and the singleton nested under
    -- "index" ({"index":{k:v}}). The latter is the form our ToJSON
    -- produces and ES round-trips; the former is retained for
    -- backward compatibility with older callers that may have
    -- built settings JSON by hand without the index wrapper.
    let atRoot = Object (X.singleton k v)
    let atIndex = Object (X.singleton "index" atRoot)
    optional (parseJSON atRoot <|> parseJSON atIndex)
  return (catMaybes parses)

-- | Classifies 'UpdatableIndexSetting' constructors that should be
-- dropped from a parsed settings list because they are redundant with
-- the fixed 'IndexSettings' fields. Currently filters
-- 'NumberOfReplicas', which is already carried by 'indexReplicas'.
redundant :: UpdatableIndexSetting -> Bool
redundant (NumberOfReplicas _) = True
redundant _ = False

instance FromJSON IndexSettingsSummary where
  parseJSON = withObject "IndexSettingsSummary" parse
    where
      parse o = case X.toList o of
        [(ixn, v@(Object o'))] ->
          IndexSettingsSummary
            <$> parseJSON (toJSON ixn)
            <*> parseJSON v
            <*> (fmap (filter (not . redundant)) . parseSettings =<< o' .: "settings")
        _ -> fail "Expected single-key object with index name"

-- | Response of the @GET /{index}@ (get-index) endpoint, which returns
-- the @aliases@, @mappings@ and @settings@ of one index in a single
-- envelope. The server wraps the payload in a single-key object keyed
-- by the index name — the same shape as 'IndexSettingsSummary' — but
-- additionally surfaces aliases and mappings alongside the settings.
--
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-get-index.html>
data IndexInfo = IndexInfo
  { iiIndexName :: IndexName,
    iiAliases :: [IndexAliasSummary],
    -- | The @mappings@ block is kept as an opaque 'Value' for now,
    -- matching the existing 'IndexTemplate' pattern; a typed Mapping
    -- model is tracked as @bloodhound-ppf5@.
    iiMappings :: Value,
    iiFixedSettings :: IndexSettings,
    iiUpdateableSettings :: [UpdatableIndexSetting]
  }
  deriving stock (Eq, Show)

instance FromJSON IndexInfo where
  parseJSON = withObject "IndexInfo" parse
    where
      parse o = case X.toList o of
        [(ixn, Object o')] -> do
          indexName <- parseJSON (toJSON ixn)
          aliases <- parseIndexAliases indexName o'
          mappings <- o' .:? "mappings" .!= Null
          fixed <- parseJSON (Object o')
          upd <- fmap (filter (not . redundant)) . parseSettings =<< o' .: "settings"
          pure $ IndexInfo indexName aliases mappings fixed upd
        _ -> fail "Expected single-key object with index name"

-- | Parse the @aliases@ sub-object of a get-index response into a list
-- of 'IndexAliasSummary'. Mirrors the alias-extraction logic of
-- 'IndexAliasesSummary''s 'FromJSON' instance, but operates on the
-- already-unwrapped inner object.
parseIndexAliases :: IndexName -> Object -> Parser [IndexAliasSummary]
parseIndexAliases indexName o = do
  mAliases <- o .:? "aliases"
  case mAliases of
    Nothing -> pure []
    Just aliases ->
      forM (HM.toList aliases) $ \(aName, v) ->
        IndexAliasSummary (IndexAlias indexName (IndexAliasName aName)) <$> parseJSON v

iiIndexNameLens :: Lens' IndexInfo IndexName
iiIndexNameLens = lens iiIndexName (\x y -> x {iiIndexName = y})

iiAliasesLens :: Lens' IndexInfo [IndexAliasSummary]
iiAliasesLens = lens iiAliases (\x y -> x {iiAliases = y})

iiMappingsLens :: Lens' IndexInfo Value
iiMappingsLens = lens iiMappings (\x y -> x {iiMappings = y})

iiFixedSettingsLens :: Lens' IndexInfo IndexSettings
iiFixedSettingsLens = lens iiFixedSettings (\x y -> x {iiFixedSettings = y})

iiUpdateableSettingsLens :: Lens' IndexInfo [UpdatableIndexSetting]
iiUpdateableSettingsLens = lens iiUpdateableSettings (\x y -> x {iiUpdateableSettings = y})

-- | 'OpenCloseIndex' is a sum type for opening and closing indices.
--
--  <http://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-open-close.html>
data OpenCloseIndex = OpenIndex | CloseIndex deriving stock (Eq, Show)

-- | The block kind passed as the last path segment of
-- @PUT /\<index\>/_block/\<block\>@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-blocks.html>,
-- <https://docs.opensearch.org/latest/api-reference/index-apis/block-index/>).
--
-- Each constructor maps to a documented wire string rendered by
-- 'indexBlockText'. This is the canonical way to apply an index block.
-- The dedicated @_block@ endpoint is add-only on every supported
-- backend (ES7+\/OS1+), so removal routes through
-- @PUT /\<index\>/_settings@ with the matching 'UpdatableIndexSetting'
-- via 'indexBlockToSetting' — see
-- 'Database.Bloodhound.Common.Requests.removeIndexBlock'. The
-- 'BlocksWrite', 'BlocksRead', 'BlocksReadOnly', 'BlocksMetaData',
-- 'BlocksReadOnlyAllowDelete' 'ToJSON' renderers emit the
-- @index.blocks.X@ form ES requires (fixed in bloodhound-442).
data IndexBlock
  = -- | @write@ — disable data write operations (matches 'BlocksWrite').
    IndexBlockWrite
  | -- | @read@ — disable data read operations (matches 'BlocksRead').
    IndexBlockRead
  | -- | @read_only@ — disable both data read and write operations
    -- (matches 'BlocksReadOnly').
    IndexBlockReadOnly
  | -- | @metadata@ — disable metadata operations (matches 'BlocksMetaData').
    IndexBlockMetadata
  deriving stock (Eq, Show)

-- | Wire string for an 'IndexBlock'. Single source of truth used by
-- 'Database.Bloodhound.Common.Requests.addIndexBlock' to render the
-- trailing path segment of @PUT /\<index\>/_block/\<block\>@.
indexBlockText :: IndexBlock -> Text
indexBlockText IndexBlockWrite = "write"
indexBlockText IndexBlockRead = "read"
indexBlockText IndexBlockReadOnly = "read_only"
indexBlockText IndexBlockMetadata = "metadata"

-- | Maps an 'IndexBlock' to the matching 'UpdatableIndexSetting' with
-- the supplied 'Bool' flag. Used by
-- 'Database.Bloodhound.Common.Requests.removeIndexBlock' to clear a
-- block via @PUT /\<index\>/_settings@: the dedicated
-- @PUT /\<index\>/_block/\<block\>@ endpoint is add-only on every
-- supported backend (ES7+\/OS1+), so removal routes through
-- @_settings@ with the corresponding @BlocksX False@.
indexBlockToSetting :: Bool -> IndexBlock -> UpdatableIndexSetting
indexBlockToSetting b IndexBlockWrite = BlocksWrite b
indexBlockToSetting b IndexBlockRead = BlocksRead b
indexBlockToSetting b IndexBlockReadOnly = BlocksReadOnly b
indexBlockToSetting b IndexBlockMetadata = BlocksMetaData b

-- | Maps an 'IndexBlock' to its matching 'UpdatableIndexSetting' with
-- the block disabled, suitable for 'updateIndexSettings' to clear a
-- block applied by 'Database.Bloodhound.Common.Requests.addIndexBlock'
-- or any other source. The dedicated @DELETE /\<index\>/_block/\<block\>@
-- endpoint ('indices.remove_block', ES 9.1+) is the natural counterpart
-- to 'Database.Bloodhound.Common.Requests.addIndexBlock' but does not
-- exist on ES 7\/8 or OpenSearch, so the portable teardown path is
-- 'updateIndexSettings' with this mapping. The 'ToJSON' renderers for
-- the 'BlocksX' constructors emit the @index.blocks.X@ shape ES
-- requires (fixed in bloodhound-442).
indexBlockToUpdatable :: IndexBlock -> UpdatableIndexSetting
indexBlockToUpdatable IndexBlockWrite = BlocksWrite False
indexBlockToUpdatable IndexBlockRead = BlocksRead False
indexBlockToUpdatable IndexBlockReadOnly = BlocksReadOnly False
indexBlockToUpdatable IndexBlockMetadata = BlocksMetaData False

data FieldType
  = GeoPointType
  | GeoShapeType
  | FloatType
  | IntegerType
  | LongType
  | ShortType
  | ByteType
  deriving stock (Eq, Show)

newtype FieldDefinition = FieldDefinition
  { fieldType :: FieldType
  }
  deriving stock (Eq, Show)

fieldDefinitionTypeLens :: Lens' FieldDefinition FieldType
fieldDefinitionTypeLens = lens fieldType (\x y -> x {fieldType = y})

-- | An 'IndexTemplate' defines a template that will automatically be
--   applied to new indices created. The templates include both
--   'IndexSettings' and mappings, and a simple 'IndexPattern' that
--   controls if the template will be applied to the index created.
--   Specify mappings as follows: @[toJSON TweetMapping, ...]@
--
--   https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-templates.html
data IndexTemplate = IndexTemplate
  { templatePatterns :: [IndexPattern],
    templateSettings :: Maybe IndexSettings,
    templateMappings :: Value
  }

instance ToJSON IndexTemplate where
  toJSON (IndexTemplate p s m) =
    merge
      ( object
          [ "index_patterns" .= p,
            "mappings" .= m
          ]
      )
      (toJSON s)
    where
      merge (Object o1) (Object o2) = toJSON $ X.union o1 o2
      merge o Null = o
      merge _ _ = undefined

indexTemplatePatternsLens :: Lens' IndexTemplate [IndexPattern]
indexTemplatePatternsLens = lens templatePatterns (\x y -> x {templatePatterns = y})

indexTemplateSettingsLens :: Lens' IndexTemplate (Maybe IndexSettings)
indexTemplateSettingsLens = lens templateSettings (\x y -> x {templateSettings = y})

indexTemplateMappingsLens :: Lens' IndexTemplate Value
indexTemplateMappingsLens = lens templateMappings (\x y -> x {templateMappings = y})

-- $composableTemplates
--
-- /Composable index templates/ (introduced in Elasticsearch 7.8 and
-- available in OpenSearch 2.x) are the recommended replacement for the
-- legacy 'IndexTemplate' \/ @PUT /_template@ API. They are composed of
-- an optional 'ComposableTemplateContent' (settings, mappings and
-- aliases that get applied to matching indices) plus optional metadata
-- (@priority@, @version@, @composed_of@, @allow_auto_create@).
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/index-templates.html>
-- and
-- <https://docs.opensearch.org/latest/api-reference/index-apis/composable-templates/>.

-- | Inner @template@ object of a 'ComposableTemplate'. Carries the
-- @settings@, @mappings@ and @aliases@ that Elasticsearch applies to
-- every new index matching the surrounding 'ComposableTemplate'\'s
-- @index_patterns@. Every field is optional — omitting one leaves the
-- server free to derive it from a component template or its defaults —
-- and each is encoded as a raw JSON 'Value' so callers can express
-- arbitrary settings (not just the typed subset modelled by
-- 'IndexSettings'), exactly like 'CreateIndexOptions' does for
-- @PUT /{index}@.
data ComposableTemplateContent = ComposableTemplateContent
  { -- | @settings@ body field. Note that the composable template's
    -- @settings@ object is /flat/ — e.g.
    -- @{"number_of_shards": 1, "index.refresh_interval": "1s"}@ — so
    -- passing 'toJSON' 'defaultIndexSettings' is /wrong/ (it produces
    -- the wrapped @{"settings":{"index":{...}}}@ shape used by
    -- @PUT /{index}@). Hand-roll an 'Object' with the flat keys
    -- instead, exactly as for 'CreateIndexOptions.cioSettings' on
    -- OpenSearch clusters.
    ctcSettings :: Maybe Value,
    -- | @mappings@ body field. Pass any 'ToJSON'able mapping blob, e.g.
    -- @'toJSON' TweetMapping@.
    ctcMappings :: Maybe Value,
    -- | @aliases@ body field. Each key is an alias name; each value is
    -- an (optionally empty) alias body.
    ctcAliases :: Maybe Object
  }
  deriving stock (Eq, Show)

instance ToJSON ComposableTemplateContent where
  toJSON ComposableTemplateContent {..} =
    omitNulls
      [ "settings" .= ctcSettings,
        "mappings" .= ctcMappings,
        "aliases" .= ctcAliases
      ]

instance FromJSON ComposableTemplateContent where
  parseJSON = withObject "ComposableTemplateContent" $ \o ->
    ComposableTemplateContent
      <$> o .:? "settings"
      <*> o .:? "mappings"
      <*> o .:? "aliases"

ctcSettingsLens :: Lens' ComposableTemplateContent (Maybe Value)
ctcSettingsLens = lens ctcSettings (\x y -> x {ctcSettings = y})

ctcMappingsLens :: Lens' ComposableTemplateContent (Maybe Value)
ctcMappingsLens = lens ctcMappings (\x y -> x {ctcMappings = y})

ctcAliasesLens :: Lens' ComposableTemplateContent (Maybe Object)
ctcAliasesLens = lens ctcAliases (\x y -> x {ctcAliases = y})

-- | Request body for @PUT /_index_template/{name}@. The @index_patterns@
-- field is required by the server; the 'ctTemplate' content and every
-- metadata field is optional and emitted only when present and
-- non-empty (via 'omitNulls', so 'Nothing' /and/ @'Just' []@ both render
-- to no field), so a minimal 'ComposableTemplate' with just
-- @'ctIndexPatterns' = [...]@ produces @{\"index_patterns\": [...]}@ on
-- the wire.
data ComposableTemplate = ComposableTemplate
  { -- | @index_patterns@. One or more glob patterns matched against new
    -- index names. Reuses the 'IndexPattern' newtype from the legacy
    -- 'IndexTemplate' API.
    ctIndexPatterns :: [IndexPattern],
    -- | @template@. The settings \/ mappings \/ aliases applied to
    -- matching indices. 'Nothing' is unusual but valid (a template that
    -- only contributes @composed_of@).
    ctTemplate :: Maybe ComposableTemplateContent,
    -- | @priority@. When several templates match an index, the highest
    -- priority wins and its @template@ (merged with lower-priority
    -- templates that also matched) is applied.
    ctPriority :: Maybe Int,
    -- | @version@. Opaque version number for external tracking.
    ctVersion :: Maybe Int,
    -- | @composed_of@. Names of component templates (created via
    -- @PUT /_component_template/{name}@) whose content is merged into
    -- this template, in the given order.
    ctComposedOf :: Maybe [TemplateName],
    -- | @allow_auto_create@. Overrides the cluster-wide
    -- @action.auto_create_index@ setting for indices matched by this
    -- template.
    ctAllowAutoCreate :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON ComposableTemplate where
  toJSON ComposableTemplate {..} =
    omitNulls $
      [ "index_patterns" .= ctIndexPatterns,
        "template" .= ctTemplate,
        "priority" .= ctPriority,
        "version" .= ctVersion,
        "composed_of" .= ctComposedOf,
        "allow_auto_create" .= ctAllowAutoCreate
      ]

instance FromJSON ComposableTemplate where
  parseJSON = withObject "ComposableTemplate" $ \o ->
    ComposableTemplate
      <$> o .:? "index_patterns" .!= []
      <*> o .:? "template"
      <*> o .:? "priority"
      <*> o .:? "version"
      <*> o .:? "composed_of"
      <*> o .:? "allow_auto_create"

ctIndexPatternsLens :: Lens' ComposableTemplate [IndexPattern]
ctIndexPatternsLens = lens ctIndexPatterns (\x y -> x {ctIndexPatterns = y})

ctTemplateLens :: Lens' ComposableTemplate (Maybe ComposableTemplateContent)
ctTemplateLens = lens ctTemplate (\x y -> x {ctTemplate = y})

ctPriorityLens :: Lens' ComposableTemplate (Maybe Int)
ctPriorityLens = lens ctPriority (\x y -> x {ctPriority = y})

ctVersionLens :: Lens' ComposableTemplate (Maybe Int)
ctVersionLens = lens ctVersion (\x y -> x {ctVersion = y})

ctComposedOfLens :: Lens' ComposableTemplate (Maybe [TemplateName])
ctComposedOfLens = lens ctComposedOf (\x y -> x {ctComposedOf = y})

ctAllowAutoCreateLens :: Lens' ComposableTemplate (Maybe Bool)
ctAllowAutoCreateLens = lens ctAllowAutoCreate (\x y -> x {ctAllowAutoCreate = y})

-- $componentTemplates
--
-- /Component templates/ (introduced in Elasticsearch 7.8 and available in
-- OpenSearch 2.x) are reusable building blocks that can be composed into
-- composable index templates (see 'ComposableTemplate'\'s @composed_of@
-- field). A component template carries the same
-- 'ComposableTemplateContent' shape (settings, mappings, aliases) as a
-- composable template, plus optional metadata (@version@, @_meta@,
-- @deprecated@). It has no @index_patterns@ of its own — it is only
-- applied when referenced by a composable template.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-component-template.html>
-- and
-- <https://docs.opensearch.org/latest/api-reference/index-apis/composable-templates/>.

-- | Request body for @PUT /_component_template/{name}@. The
-- 'cpTemplate' content is the same 'ComposableTemplateContent' shape
-- used by 'ComposableTemplate' (settings \/ mappings \/ aliases), reused
-- here verbatim — the inner @template@ object is byte-identical between
-- the two endpoints. Every field is optional and emitted only when
-- present (via 'omitNulls'), so a minimal 'ComponentTemplate' with
-- 'Nothing' everywhere produces @{}@ on the wire, which the server
-- accepts as an empty component template.
data ComponentTemplate = ComponentTemplate
  { -- | @template@. The settings \/ mappings \/ aliases contributed by
    -- this component template. 'Nothing' is unusual but valid (a
    -- component template that only carries metadata).
    cpTemplate :: Maybe ComposableTemplateContent,
    -- | @version@. Opaque version number for external tracking. Used by
    -- built-in templates (e.g. @logs-settings@) for upgrade ordering.
    cpVersion :: Maybe Int,
    -- | @_meta@. Optional user metadata, stored in the cluster state.
    -- May have any contents; keeping it short is preferable.
    cpMeta :: Maybe Object,
    -- | @deprecated@. Marks this component template as deprecated.
    -- Creating or updating a non-deprecated template that composes a
    -- deprecated component emits a deprecation warning.
    cpDeprecated :: Maybe Bool
  }
  deriving stock (Eq, Show)

instance ToJSON ComponentTemplate where
  toJSON ComponentTemplate {..} =
    omitNulls
      [ "template" .= cpTemplate,
        "version" .= cpVersion,
        "_meta" .= cpMeta,
        "deprecated" .= cpDeprecated
      ]

instance FromJSON ComponentTemplate where
  parseJSON = withObject "ComponentTemplate" $ \o ->
    ComponentTemplate
      <$> o .:? "template"
      <*> o .:? "version"
      <*> o .:? "_meta"
      <*> o .:? "deprecated"

cpTemplateLens :: Lens' ComponentTemplate (Maybe ComposableTemplateContent)
cpTemplateLens = lens cpTemplate (\x y -> x {cpTemplate = y})

cpVersionLens :: Lens' ComponentTemplate (Maybe Int)
cpVersionLens = lens cpVersion (\x y -> x {cpVersion = y})

cpMetaLens :: Lens' ComponentTemplate (Maybe Object)
cpMetaLens = lens cpMeta (\x y -> x {cpMeta = y})

cpDeprecatedLens :: Lens' ComponentTemplate (Maybe Bool)
cpDeprecatedLens = lens cpDeprecated (\x y -> x {cpDeprecated = y})

-- $indexTemplateInfo
--
-- The @GET /_index_template@ endpoint
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-get-template.html>)
-- returns a @{"index_templates": [...]}@ envelope in which each entry
-- pairs a template name with its decoded 'ComposableTemplate' body. The
-- same envelope is returned whether the request names a single template,
-- a wildcard pattern, or asks for every template on the cluster — the
-- server expands the path argument to the matching set and always
-- returns a list. 'IndexTemplateInfo' is the per-entry record;
-- 'GetIndexTemplatesResponse' is the envelope.

-- | One entry in a @GET /_index_template@ response: the template's
-- @name@ paired with its @index_template@ body (decoded into a
-- 'ComposableTemplate'). The wire shape is
-- @{\"name\": ..., \"index_template\": {...}}@.
data IndexTemplateInfo = IndexTemplateInfo
  { itiName :: TemplateName,
    itiIndexTemplate :: ComposableTemplate
  }
  deriving stock (Eq, Show)

instance ToJSON IndexTemplateInfo where
  toJSON IndexTemplateInfo {..} =
    object
      [ "name" .= itiName,
        "index_template" .= itiIndexTemplate
      ]

instance FromJSON IndexTemplateInfo where
  parseJSON = withObject "IndexTemplateInfo" $ \o ->
    IndexTemplateInfo
      <$> o .: "name"
      <*> o .: "index_template"

itiNameLens :: Lens' IndexTemplateInfo TemplateName
itiNameLens = lens itiName (\x y -> x {itiName = y})

itiIndexTemplateLens :: Lens' IndexTemplateInfo ComposableTemplate
itiIndexTemplateLens = lens itiIndexTemplate (\x y -> x {itiIndexTemplate = y})

-- | Envelope returned by @GET /_index_template@. The server wraps the
-- matching templates in a single @index_templates@ array (see
-- 'IndexTemplateInfo'); this newtype peels off that outer key.
newtype GetIndexTemplatesResponse = GetIndexTemplatesResponse
  { getIndexTemplatesResponseTemplates :: [IndexTemplateInfo]
  }
  deriving stock (Eq, Show)

instance FromJSON GetIndexTemplatesResponse where
  parseJSON = withObject "GetIndexTemplatesResponse" $ \o ->
    GetIndexTemplatesResponse <$> o .: "index_templates"

instance ToJSON GetIndexTemplatesResponse where
  toJSON (GetIndexTemplatesResponse xs) =
    object ["index_templates" .= xs]

getIndexTemplatesResponseTemplatesLens :: Lens' GetIndexTemplatesResponse [IndexTemplateInfo]
getIndexTemplatesResponseTemplatesLens =
  lens
    getIndexTemplatesResponseTemplates
    (\x y -> x {getIndexTemplatesResponseTemplates = y})

-- $simulatedTemplate
--
-- The @POST /_index_template/_simulate@ endpoint
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-simulate-template.html>)
-- resolves a hypothetical 'ComposableTemplate' against the templates
-- already registered on the cluster and returns the merged
-- @settings@\/@mappings@\/@aliases@ that would be applied to a new
-- matching index, plus the list of /existing/ composable templates
-- whose @index_patterns@ overlap the simulated template's patterns
-- (and would therefore also match). The endpoint is available since
-- Elasticsearch 7.8 and in OpenSearch 2.x.
--
-- The request body is the bare 'ComposableTemplate' (the same shape
-- used by 'putIndexTemplate' for @PUT /_index_template/{name}@); no
-- @index_template@ wrapper is required. The response's @template@
-- object has the same @settings@\/@mappings@\/@aliases@ shape as
-- 'ComposableTemplateContent', so the typed view reuses that type
-- verbatim — no separate "resolved template" record is needed.
--
-- Note that the response's @settings@ blob is /server-normalised/:
-- flat keys supplied on the request (e.g. @number_of_shards@) come
-- back wrapped under @index@ with numeric values stringified (e.g.
-- @{"index":{"number_of_shards":"1"}}@). It is therefore not
-- directly reusable as a request body for 'putIndexTemplate' — the
-- same surprise as the @GET /_index_template@ response (see
-- 'IndexTemplateInfo'). Callers that need to re-PUT the resolved
-- body must re-flatten the settings themselves.

-- | Merge typed @(key, value)@ pairs into an 'X.KeyMap', dropping
-- @Null@ values (matching 'omitNulls' semantics). Typed pairs take
-- precedence over stale duplicates in the @*Other@ blob so round-trips
-- overwrite the verbatim entries with the typed projections. Mirrors
-- the helper in
-- "Database.Bloodhound.Internal.Versions.Common.Types.PendingTask".
mergeIgnoringNulls :: [(Key, Value)] -> X.KeyMap Value -> X.KeyMap Value
mergeIgnoringNulls kvs o = X.union (X.fromList (filter notNull kvs)) o
  where
    notNull (_, Null) = False
    notNull _ = True

-- | One entry in the @overlapping@ array of a 'SimulatedTemplate'
-- response: the @name@ of an existing composable template whose
-- @index_patterns@ overlap the simulated template's patterns. Forward-
-- compat keys survive in 'stoOther'.
data SimulatedTemplateOverlap = SimulatedTemplateOverlap
  { -- | @name@ of the overlapping composable template.
    stoName :: Maybe TemplateName,
    -- | @index_patterns@ of the overlapping template. Decoded leniently
    -- (defaults to @[]@ when the server omits the key).
    stoIndexPatterns :: [IndexPattern],
    -- | Unmodified source object, so callers can inspect any
    -- server-added field without losing it on round-trip.
    stoOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON SimulatedTemplateOverlap where
  parseJSON = withObject "SimulatedTemplateOverlap" $ \o ->
    SimulatedTemplateOverlap
      <$> o .:? "name"
      <*> (o .:? "index_patterns" .!= [])
      <*> pure (Object o)

instance ToJSON SimulatedTemplateOverlap where
  toJSON ov =
    case stoOther ov of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "name" .= stoName ov,
          "index_patterns" .= stoIndexPatterns ov
        ]

stoNameLens :: Lens' SimulatedTemplateOverlap (Maybe TemplateName)
stoNameLens = lens stoName (\x y -> x {stoName = y})

stoIndexPatternsLens :: Lens' SimulatedTemplateOverlap [IndexPattern]
stoIndexPatternsLens = lens stoIndexPatterns (\x y -> x {stoIndexPatterns = y})

stoOtherLens :: Lens' SimulatedTemplateOverlap Value
stoOtherLens = lens stoOther (\x y -> x {stoOther = y})

-- | Response body of @POST /_index_template/_simulate@. The @template@
-- field reuses 'ComposableTemplateContent' because the resolved
-- settings\/mappings\/aliases shape is identical to the per-template
-- content type. Forward-compat keys survive in 'stOther'.
data SimulatedTemplate = SimulatedTemplate
  { -- | @template@. The merged @settings@\/@mappings@\/@aliases@ that
    -- would be applied to a new index matching the simulated template.
    -- Decoded leniently into an empty 'ComposableTemplateContent' when
    -- the server omits the key (which is unusual but well-defined).
    stTemplate :: ComposableTemplateContent,
    -- | @overlapping@. Existing composable templates whose
    -- @index_patterns@ overlap the simulated template's patterns.
    -- Defaults to @[]@ when the server omits the key (i.e. no overlap).
    stOverlapping :: [SimulatedTemplateOverlap],
    -- | Unmodified source object, so callers can inspect any
    -- server-added field (e.g. future Elasticsearch additions) without
    -- losing it on round-trip.
    stOther :: Value
  }
  deriving stock (Eq, Show)

instance FromJSON SimulatedTemplate where
  parseJSON = withObject "SimulatedTemplate" $ \o ->
    SimulatedTemplate
      <$> (o .:? "template" .!= emptyContent)
      <*> (o .:? "overlapping" .!= [])
      <*> pure (Object o)
    where
      emptyContent = ComposableTemplateContent Nothing Nothing Nothing

instance ToJSON SimulatedTemplate where
  toJSON st =
    case stOther st of
      Object o -> Object (mergeIgnoringNulls typed o)
      _ -> omitNulls typed
    where
      typed =
        [ "template" .= stTemplate st,
          "overlapping" .= stOverlapping st
        ]

stTemplateLens :: Lens' SimulatedTemplate ComposableTemplateContent
stTemplateLens = lens stTemplate (\x y -> x {stTemplate = y})

stOverlappingLens :: Lens' SimulatedTemplate [SimulatedTemplateOverlap]
stOverlappingLens = lens stOverlapping (\x y -> x {stOverlapping = y})

stOtherLens :: Lens' SimulatedTemplate Value
stOtherLens = lens stOther (\x y -> x {stOther = y})

-- $templateInfo
--
-- The /legacy/ @GET /_template[\/{name}]@ endpoint
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-get-template.html>)
-- is the read-side counterpart of 'putTemplate'. Unlike the composable
-- @GET /_index_template@ shape (which wraps entries in an
-- @index_templates@ array — see 'GetIndexTemplatesResponse'), the legacy
-- endpoint returns an outer object keyed by template name, with each
-- value carrying the legacy-only @order@ and @version@ fields alongside
-- the @index_patterns@ \/ @settings@ \/ @mappings@ \/ @aliases@ body.
-- 'TemplateInfo' is the per-template record; 'GetTemplatesResponse' is
-- the envelope that peels off the outer @{name: body, ...}@ shape and
-- injects the key into each entry as 'tiName'.
--
-- The server normalises @settings@ (wrapping flat keys under
-- @index@) and rewrites @mappings@ on GET, so neither field round-trips
-- through the typed 'IndexSettings' \/ 'Mapping' losslessly. Both are
-- therefore kept as raw JSON 'Value's, matching the convention used by
-- 'ComposableTemplateContent'\'s @settings@ field.

-- | One entry in a @GET /_template@ response: the template's name
-- (lifted from the outer JSON key by 'GetTemplatesResponse') paired
-- with its legacy body fields. Every field except 'tiName' and
-- 'tiIndexPatterns' is optional — ES omits absent fields on the wire
-- rather than emitting @null@, and 'Nothing' round-trips back to an
-- absent key via the 'ToJSON' instance.
data TemplateInfo = TemplateInfo
  { -- | Template name. Populated from the outer JSON key by
    -- 'GetTemplatesResponse'\'s 'FromJSON' decoder; absent on the inner
    -- body itself.
    tiName :: TemplateName,
    -- | @order@. Legacy templates have a numeric order used to resolve
    -- conflicts when several templates match a new index. Higher wins.
    -- Composable templates replaced this with @priority@.
    tiOrder :: Maybe Int,
    -- | @index_patterns@. One or more glob patterns matched against new
    -- index names. Defaults to @[]@ if the server omits the field.
    tiIndexPatterns :: [IndexPattern],
    -- | @settings@. Raw JSON 'Value' — the server normalises this on
    -- GET (wrapping flat keys under @index@), so the typed
    -- 'IndexSettings' does not round-trip losslessly.
    tiSettings :: Maybe Value,
    -- | @mappings@. Raw JSON 'Value', kept opaque for the same reason
    -- as 'tiSettings'.
    tiMappings :: Maybe Value,
    -- | @aliases@. Per-alias body, keyed by alias name. Optional.
    tiAliases :: Maybe Object,
    -- | @version@. Opaque version number for external tracking.
    tiVersion :: Maybe Int
  }
  deriving stock (Eq, Show)

instance FromJSON TemplateInfo where
  parseJSON = withObject "TemplateInfo" $ \o ->
    -- 'tiName' is filled in by 'GetTemplatesResponse' from the outer
    -- JSON key; decoding a standalone body leaves it as the empty
    -- 'TemplateName' "".
    TemplateInfo (TemplateName "")
      <$> o .:? "order"
      <*> o .:? "index_patterns" .!= []
      <*> o .:? "settings"
      <*> o .:? "mappings"
      <*> o .:? "aliases"
      <*> o .:? "version"

instance ToJSON TemplateInfo where
  toJSON TemplateInfo {..} =
    omitNulls
      [ "order" .= tiOrder,
        "index_patterns" .= tiIndexPatterns,
        "settings" .= tiSettings,
        "mappings" .= tiMappings,
        "aliases" .= tiAliases,
        "version" .= tiVersion
      ]

tiNameLens :: Lens' TemplateInfo TemplateName
tiNameLens = lens tiName (\x y -> x {tiName = y})

tiOrderLens :: Lens' TemplateInfo (Maybe Int)
tiOrderLens = lens tiOrder (\x y -> x {tiOrder = y})

tiIndexPatternsLens :: Lens' TemplateInfo [IndexPattern]
tiIndexPatternsLens = lens tiIndexPatterns (\x y -> x {tiIndexPatterns = y})

tiSettingsLens :: Lens' TemplateInfo (Maybe Value)
tiSettingsLens = lens tiSettings (\x y -> x {tiSettings = y})

tiMappingsLens :: Lens' TemplateInfo (Maybe Value)
tiMappingsLens = lens tiMappings (\x y -> x {tiMappings = y})

tiAliasesLens :: Lens' TemplateInfo (Maybe Object)
tiAliasesLens = lens tiAliases (\x y -> x {tiAliases = y})

tiVersionLens :: Lens' TemplateInfo (Maybe Int)
tiVersionLens = lens tiVersion (\x y -> x {tiVersion = y})

-- | Envelope returned by @GET /_template@. The server returns the
-- matching templates as a single object keyed by template name (each
-- value being a 'TemplateInfo' body); this newtype peels off that
-- outer key, lifting each key into the corresponding entry's 'tiName'.
newtype GetTemplatesResponse = GetTemplatesResponse
  { getTemplatesResponseTemplates :: [TemplateInfo]
  }
  deriving stock (Eq, Show)

instance FromJSON GetTemplatesResponse where
  parseJSON = withObject "GetTemplatesResponse" $ \o -> do
    let kvPairs = X.toList o
    templates <- forM kvPairs $ \(k, v) -> do
      info <- parseJSON v :: Parser TemplateInfo
      pure info {tiName = TemplateName (AK.toText k)}
    pure $ GetTemplatesResponse templates

instance ToJSON GetTemplatesResponse where
  toJSON (GetTemplatesResponse xs) =
    object (map (\info -> (AK.fromText (templateNameText (tiName info)), toJSON info)) xs)
    where
      templateNameText (TemplateName n) = n

getTemplatesResponseTemplatesLens :: Lens' GetTemplatesResponse [TemplateInfo]
getTemplatesResponseTemplatesLens =
  lens
    getTemplatesResponseTemplates
    (\x y -> x {getTemplatesResponseTemplates = y})

-- $componentTemplateInfo
--
-- The @GET /_component_template@ endpoint
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/getting-component-templates.html>)
-- returns a @{"component_templates": [...]}@ envelope in which each
-- entry pairs a template name with its decoded 'ComponentTemplate' body.
-- The same envelope is returned whether the request names a single
-- template, a wildcard pattern, or asks for every component template on
-- the cluster — the server expands the path argument to the matching
-- set and always returns a list. 'ComponentTemplateInfo' is the
-- per-entry record; 'GetComponentTemplatesResponse' is the envelope.

-- | One entry in a @GET /_component_template@ response: the template's
-- @name@ paired with its @component_template@ body (decoded into a
-- 'ComponentTemplate'). The wire shape is
-- @{\"name\": ..., \"component_template\": {...}}@.
data ComponentTemplateInfo = ComponentTemplateInfo
  { ctiName :: TemplateName,
    ctiComponentTemplate :: ComponentTemplate
  }
  deriving stock (Eq, Show)

instance ToJSON ComponentTemplateInfo where
  toJSON ComponentTemplateInfo {..} =
    object
      [ "name" .= ctiName,
        "component_template" .= ctiComponentTemplate
      ]

instance FromJSON ComponentTemplateInfo where
  parseJSON = withObject "ComponentTemplateInfo" $ \o ->
    ComponentTemplateInfo
      <$> o .: "name"
      <*> o .: "component_template"

ctiNameLens :: Lens' ComponentTemplateInfo TemplateName
ctiNameLens = lens ctiName (\x y -> x {ctiName = y})

ctiComponentTemplateLens :: Lens' ComponentTemplateInfo ComponentTemplate
ctiComponentTemplateLens =
  lens ctiComponentTemplate (\x y -> x {ctiComponentTemplate = y})

-- | Envelope returned by @GET /_component_template@. The server wraps
-- the matching templates in a single @component_templates@ array (see
-- 'ComponentTemplateInfo'); this newtype peels off that outer key.
newtype GetComponentTemplatesResponse = GetComponentTemplatesResponse
  { getComponentTemplatesResponseTemplates :: [ComponentTemplateInfo]
  }
  deriving stock (Eq, Show)

instance FromJSON GetComponentTemplatesResponse where
  parseJSON = withObject "GetComponentTemplatesResponse" $ \o ->
    GetComponentTemplatesResponse <$> o .: "component_templates"

instance ToJSON GetComponentTemplatesResponse where
  toJSON (GetComponentTemplatesResponse xs) =
    object ["component_templates" .= xs]

getComponentTemplatesResponseTemplatesLens :: Lens' GetComponentTemplatesResponse [ComponentTemplateInfo]
getComponentTemplatesResponseTemplatesLens =
  lens
    getComponentTemplatesResponseTemplates
    (\x y -> x {getComponentTemplatesResponseTemplates = y})

-- | URI parameters accepted by @PUT /_index_template/{name}@ that are
-- modelled here: @create@ (fail the request if a template with the
-- given name already exists, instead of upserting), @master_timeout@
-- (the pre-7.16 alias of @cluster_manager_timeout@, still accepted by
-- every supported backend) and @cause@ (an opaque reason string
-- recorded in the server logs). Every field is optional so
-- 'defaultComposableTemplateOptions' renders to no parameters at all —
-- byte-for-byte identical to a parameterless call via 'putIndexTemplate'.
data ComposableTemplateOptions = ComposableTemplateOptions
  { -- | @create@. When @'Just' True@ the server returns a 4xx if a
    -- template with the same name already exists.
    ctoCreate :: Maybe Bool,
    -- | @master_timeout@, encoded as a magnitude paired with a
    -- 'TimeUnits' suffix (e.g. @('TimeUnitSeconds', 30)@ renders as
    -- @30s@).
    ctoMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | @cause@. Opaque reason string recorded in the server logs.
    -- Rendered verbatim by the (dumbed-down) 'withQueries' renderer, so
    -- it must not contain characters that require URL-encoding (spaces,
    -- @&@, @=@, ...).
    ctoCause :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | 'ComposableTemplateOptions' with every parameter set to 'Nothing'.
-- Produces no query string, so @'putIndexTemplateWith' name tpl
-- 'defaultComposableTemplateOptions'@ emits a request identical to
-- 'putIndexTemplate'.
defaultComposableTemplateOptions :: ComposableTemplateOptions
defaultComposableTemplateOptions =
  ComposableTemplateOptions
    { ctoCreate = Nothing,
      ctoMasterTimeout = Nothing,
      ctoCause = Nothing
    }

ctoCreateLens :: Lens' ComposableTemplateOptions (Maybe Bool)
ctoCreateLens = lens ctoCreate (\x y -> x {ctoCreate = y})

ctoMasterTimeoutLens :: Lens' ComposableTemplateOptions (Maybe (TimeUnits, Word32))
ctoMasterTimeoutLens = lens ctoMasterTimeout (\x y -> x {ctoMasterTimeout = y})

ctoCauseLens :: Lens' ComposableTemplateOptions (Maybe Text)
ctoCauseLens = lens ctoCause (\x y -> x {ctoCause = y})

-- | Render 'ComposableTemplateOptions' as a list of @(key, value)@
-- pairs suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultComposableTemplateOptions' produces an empty list (and
-- therefore no query string).
composableTemplateOptionsParams :: ComposableTemplateOptions -> [(Text, Maybe Text)]
composableTemplateOptionsParams opts =
  catMaybes
    [ ("create",) . Just . renderBool <$> ctoCreate opts,
      ("master_timeout",) . Just . renderDuration <$> ctoMasterTimeout opts,
      ("cause",) . Just <$> ctoCause opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderBool True = "true"
    renderBool False = "false"

data MappingField = MappingField
  { mappingFieldName :: FieldName,
    fieldDefinition :: FieldDefinition
  }
  deriving stock (Eq, Show)

mappingFieldNameLens :: Lens' MappingField FieldName
mappingFieldNameLens = lens mappingFieldName (\x y -> x {mappingFieldName = y})

mappingFieldDefinitionLens :: Lens' MappingField FieldDefinition
mappingFieldDefinitionLens = lens fieldDefinition (\x y -> x {fieldDefinition = y})

-- | Support for type reification of 'Mapping's is currently incomplete, for
--   now the mapping API verbiage expects a 'ToJSON'able blob.
--
--   Indexes have mappings, mappings are schemas for the documents contained
--   in the index. I'd recommend having only one mapping per index, always
--   having a mapping, and keeping different kinds of documents separated
--   if possible.
newtype Mapping = Mapping {mappingFields :: [MappingField]}
  deriving stock (Eq, Show)

mappingFieldsLens :: Lens' Mapping [MappingField]
mappingFieldsLens = lens mappingFields (\x y -> x {mappingFields = y})

-- | Response shape for @GET \/\<index\>\/_mapping\/field\/\<fields\>@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-get-field-mapping.html>).
--
-- The server returns one entry per requested index. Use this type when you
-- want a structured view of the response; decode into a 'Value' instead if
-- you need the raw JSON.
--
-- Index names in the response are decoded as 'Map' keys and are therefore
-- not subject to the 'mkIndexNameSystem' validation that 'IndexName'\'s
-- value-level 'FromJSON' performs; the server may legitimately echo back
-- indices whose names the client would refuse to create.
newtype FieldMappingResponse = FieldMappingResponse
  { fieldMappingResponseIndices :: M.Map IndexName FieldMappingIndexEntry
  }
  deriving stock (Eq, Show)
  deriving newtype (FromJSON)

fieldMappingResponseIndicesLens :: Lens' FieldMappingResponse (M.Map IndexName FieldMappingIndexEntry)
fieldMappingResponseIndicesLens =
  lens
    fieldMappingResponseIndices
    (\x y -> x {fieldMappingResponseIndices = y})

-- | Per-index portion of a 'FieldMappingResponse', keyed by the requested
-- field name. The server may also return intermediate path components when
-- a sub-field is requested, hence the 'M.Map' rather than a list.
newtype FieldMappingIndexEntry = FieldMappingIndexEntry
  { fieldMappingIndexEntryFields :: M.Map T.Text FieldMappingDetail
  }
  deriving stock (Eq, Show)

fieldMappingIndexEntryFieldsLens :: Lens' FieldMappingIndexEntry (M.Map T.Text FieldMappingDetail)
fieldMappingIndexEntryFieldsLens =
  lens
    fieldMappingIndexEntryFields
    (\x y -> x {fieldMappingIndexEntryFields = y})

-- | Details for a single requested field.
--
-- The nested @mapping@ object carries the same schema-unstable per-type
-- properties that motivate 'Database.Bloodhound.Common.Client.getMapping'
-- being polymorphic, so it is kept as a 'Value' here.
data FieldMappingDetail = FieldMappingDetail
  { fieldMappingDetailFullName :: T.Text,
    fieldMappingDetailMapping :: Value
  }
  deriving stock (Eq, Show)

fieldMappingDetailFullNameLens :: Lens' FieldMappingDetail T.Text
fieldMappingDetailFullNameLens =
  lens
    fieldMappingDetailFullName
    (\x y -> x {fieldMappingDetailFullName = y})

fieldMappingDetailMappingLens :: Lens' FieldMappingDetail Value
fieldMappingDetailMappingLens =
  lens
    fieldMappingDetailMapping
    (\x y -> x {fieldMappingDetailMapping = y})

instance FromJSON FieldMappingIndexEntry where
  parseJSON = withObject "FieldMappingIndexEntry" $ \o -> do
    mappings <- o .: "mappings"
    -- The inner @mappings@ object is keyed by the requested field name
    -- (or by intermediate path components for nested sub-fields).
    fields <-
      parseJSON mappings :: Parser (M.Map T.Text FieldMappingDetail)
    pure $ FieldMappingIndexEntry fields

instance FromJSON FieldMappingDetail where
  parseJSON = withObject "FieldMappingDetail" $ \o ->
    FieldMappingDetail
      <$> o .: "full_name"
      <*> o .: "mapping"

data AllocationPolicy
  = -- | Allows shard allocation for all shards.
    AllocAll
  | -- | Allows shard allocation only for primary shards.
    AllocPrimaries
  | -- | Allows shard allocation only for primary shards for new indices.
    AllocNewPrimaries
  | -- | No shard allocation is allowed
    AllocNone
  deriving stock (Eq, Show, Generic)

instance ToJSON AllocationPolicy where
  toJSON AllocAll = String "all"
  toJSON AllocPrimaries = String "primaries"
  toJSON AllocNewPrimaries = String "new_primaries"
  toJSON AllocNone = String "none"

instance FromJSON AllocationPolicy where
  parseJSON = withText "AllocationPolicy" parse
    where
      parse "all" = pure AllocAll
      parse "primaries" = pure AllocPrimaries
      parse "new_primaries" = pure AllocNewPrimaries
      parse "none" = pure AllocNone
      parse t = fail ("Invlaid AllocationPolicy: " <> show t)

data IndexAlias = IndexAlias
  { srcIndex :: IndexName,
    indexAlias :: IndexAliasName
  }
  deriving stock (Eq, Show)

indexAliasSrcIndexLens :: Lens' IndexAlias IndexName
indexAliasSrcIndexLens = lens srcIndex (\x y -> x {srcIndex = y})

indexAliasLens :: Lens' IndexAlias IndexAliasName
indexAliasLens = lens indexAlias (\x y -> x {indexAlias = y})

data IndexAliasAction
  = AddAlias IndexAlias IndexAliasCreate
  | RemoveAlias IndexAlias
  deriving stock (Eq, Show)

-- | 'IndexAliasCreate' carries the per-alias options that may accompany
-- an @add@ action in 'updateIndexAliases'. Every field is optional, so
-- 'defaultIndexAliasCreate' renders to the empty object @{}@, which the
-- server accepts as a no-op alias body.
--
-- Beyond the legacy 'aliasCreateRouting' and 'aliasCreateFilter' fields,
-- the record also models the body fields documented at
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-aliases.html>:
--
--   * 'aliasCreateIsWriteIndex' — @is_write_index@ (ES 6.4+). Marks the
--     alias as the write target when several indices share it. Required
--     for rollover to operate on the alias.
--   * 'aliasCreateIsHidden' — @is_hidden@ (ES 7.x+). Hides the alias
--     from wildcard expansions unless explicitly named.
--   * 'aliasCreateMustExist' — @must_exist@ (ES 7.10+). When @Just True@,
--     the action fails if the alias does not already exist; useful for
--     idempotent remove actions.
data IndexAliasCreate = IndexAliasCreate
  { aliasCreateRouting :: Maybe AliasRouting,
    aliasCreateFilter :: Maybe Filter,
    aliasCreateIsWriteIndex :: Maybe Bool,
    aliasCreateIsHidden :: Maybe Bool,
    aliasCreateMustExist :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'IndexAliasCreate' with every field set to 'Nothing'. Renders to the
-- empty object @{}@. New code is encouraged to start from
-- 'defaultIndexAliasCreate' and override individual fields via the
-- @...Lens@ accessors:
--
-- @
-- let body = 'defaultIndexAliasCreate' { 'aliasCreateIsWriteIndex' = 'Just' 'True' }
-- in 'updateIndexAliases' ('AddAlias' alias body :| [])
-- @
defaultIndexAliasCreate :: IndexAliasCreate
defaultIndexAliasCreate =
  IndexAliasCreate
    { aliasCreateRouting = Nothing,
      aliasCreateFilter = Nothing,
      aliasCreateIsWriteIndex = Nothing,
      aliasCreateIsHidden = Nothing,
      aliasCreateMustExist = Nothing
    }

indexAliasCreateRoutingLens :: Lens' IndexAliasCreate (Maybe AliasRouting)
indexAliasCreateRoutingLens = lens aliasCreateRouting (\x y -> x {aliasCreateRouting = y})

indexAliasCreateFilterLens :: Lens' IndexAliasCreate (Maybe Filter)
indexAliasCreateFilterLens = lens aliasCreateFilter (\x y -> x {aliasCreateFilter = y})

indexAliasCreateIsWriteIndexLens :: Lens' IndexAliasCreate (Maybe Bool)
indexAliasCreateIsWriteIndexLens =
  lens aliasCreateIsWriteIndex (\x y -> x {aliasCreateIsWriteIndex = y})

indexAliasCreateIsHiddenLens :: Lens' IndexAliasCreate (Maybe Bool)
indexAliasCreateIsHiddenLens =
  lens aliasCreateIsHidden (\x y -> x {aliasCreateIsHidden = y})

indexAliasCreateMustExistLens :: Lens' IndexAliasCreate (Maybe Bool)
indexAliasCreateMustExistLens =
  lens aliasCreateMustExist (\x y -> x {aliasCreateMustExist = y})

data AliasRouting
  = AllAliasRouting RoutingValue
  | GranularAliasRouting (Maybe SearchAliasRouting) (Maybe IndexAliasRouting)
  deriving stock (Eq, Show)

newtype SearchAliasRouting
  = SearchAliasRouting (NonEmpty RoutingValue)
  deriving stock (Eq, Show, Generic)

instance ToJSON SearchAliasRouting where
  toJSON (SearchAliasRouting rvs) = toJSON (T.intercalate "," (routingValue <$> toList rvs))

instance FromJSON SearchAliasRouting where
  parseJSON = withText "SearchAliasRouting" parse
    where
      parse t = SearchAliasRouting <$> parseNEJSON (String <$> T.splitOn "," t)

newtype IndexAliasRouting
  = IndexAliasRouting RoutingValue
  deriving newtype (Eq, Show, ToJSON, FromJSON)

newtype RoutingValue = RoutingValue {routingValue :: Text}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

routingValueLens :: Lens' RoutingValue Text
routingValueLens = lens routingValue (\x y -> x {routingValue = y})

newtype IndexAliasesSummary = IndexAliasesSummary {indexAliasesSummary :: [IndexAliasSummary]}
  deriving stock (Eq, Show)

instance FromJSON IndexAliasesSummary where
  parseJSON = withObject "IndexAliasesSummary" parse
    where
      parse o = IndexAliasesSummary <$> parseIndexAliasSummaries o

-- | The per-index counterpart of 'IndexAliasesSummary'. Both types
-- parse the same wire shape — the
-- @{"<index>": {"aliases": {"<alias>": body}}}@ envelope returned by
-- every alias GET endpoint — but 'IndexAliasesInfo' is the result of a
-- focused 'getIndexAlias' lookup (one index, optionally one alias),
-- whereas 'IndexAliasesSummary' is the result of the unfiltered
-- 'getIndexAliases'. They are kept distinct so callers can tell apart
-- \"I asked for everything\" from \"I asked for one index\/alias\" at
-- the type level, even though the payload shape is identical.
newtype IndexAliasesInfo = IndexAliasesInfo {indexAliasesInfo :: [IndexAliasSummary]}
  deriving stock (Eq, Show)

instance FromJSON IndexAliasesInfo where
  parseJSON = withObject "IndexAliasesInfo" parse
    where
      parse o = IndexAliasesInfo <$> parseIndexAliasSummaries o

-- | Shared parser for the @{"<index>": {"aliases": {...}}}@ envelope
-- returned by @GET /_aliases@, @GET /_alias@, and
-- @GET /{index}/_alias[\/{name}]@. Used by both 'IndexAliasesSummary'
-- and 'IndexAliasesInfo'.
parseIndexAliasSummaries :: Object -> Parser [IndexAliasSummary]
parseIndexAliasSummaries o = mconcat <$> mapM (uncurry go) (X.toList o)
  where
    go ixn = withObject "index aliases" $ \ia -> do
      indexName <- parseJSON $ toJSON ixn
      aliases <- ia .:? "aliases" .!= mempty
      forM (HM.toList aliases) $ \(aName, v) -> do
        let indexAlias = IndexAlias indexName (IndexAliasName aName)
        IndexAliasSummary indexAlias <$> parseJSON v

indexAliasesSummaryLens :: Lens' IndexAliasesSummary [IndexAliasSummary]
indexAliasesSummaryLens = lens indexAliasesSummary (\x y -> x {indexAliasesSummary = y})

indexAliasesInfoLens :: Lens' IndexAliasesInfo [IndexAliasSummary]
indexAliasesInfoLens = lens indexAliasesInfo (\x y -> x {indexAliasesInfo = y})

instance ToJSON IndexAliasAction where
  toJSON (AddAlias ia opts) = object ["add" .= (jsonObject ia <> jsonObject opts)]
  toJSON (RemoveAlias ia) = object ["remove" .= jsonObject ia]

instance ToJSON IndexAlias where
  toJSON IndexAlias {..} =
    object
      [ "index" .= srcIndex,
        "alias" .= indexAlias
      ]

instance ToJSON IndexAliasCreate where
  toJSON IndexAliasCreate {..} =
    Object $
      filterObj
        <> routingObj
        <> boolField "is_write_index" aliasCreateIsWriteIndex
        <> boolField "is_hidden" aliasCreateIsHidden
        <> boolField "must_exist" aliasCreateMustExist
    where
      filterObj = maybe mempty (X.singleton "filter" . toJSON) aliasCreateFilter
      routingObj = jsonObject $ maybe (Object mempty) toJSON aliasCreateRouting
      boolField k = maybe mempty (X.singleton k . Bool)

instance ToJSON AliasRouting where
  toJSON (AllAliasRouting v) = object ["routing" .= v]
  toJSON (GranularAliasRouting srch idx) = object (catMaybes prs)
    where
      prs =
        [ ("search_routing" .=) <$> srch,
          ("index_routing" .=) <$> idx
        ]

instance FromJSON AliasRouting where
  parseJSON = withObject "AliasRouting" parse
    where
      parse o = parseAll o <|> parseGranular o
      parseAll o = AllAliasRouting <$> o .: "routing"
      parseGranular o = do
        sr <- o .:? "search_routing"
        ir <- o .:? "index_routing"
        if isNothing sr && isNothing ir
          then fail "Both search_routing and index_routing can't be blank"
          else return (GranularAliasRouting sr ir)

instance FromJSON IndexAliasCreate where
  parseJSON v = withObject "IndexAliasCreate" parse v
    where
      parse o =
        IndexAliasCreate
          <$> optional (parseJSON v)
          <*> o .:? "filter"
          <*> o .:? "is_write_index"
          <*> o .:? "is_hidden"
          <*> o .:? "must_exist"

-- | 'IndexAliasSummary' is a summary of an index alias configured for a server.
data IndexAliasSummary = IndexAliasSummary
  { indexAliasSummaryAlias :: IndexAlias,
    indexAliasSummaryCreate :: IndexAliasCreate
  }
  deriving stock (Eq, Show)

indexAliasSummaryAliasLens :: Lens' IndexAliasSummary IndexAlias
indexAliasSummaryAliasLens = lens indexAliasSummaryAlias (\x y -> x {indexAliasSummaryAlias = y})

indexAliasSummaryCreateLens :: Lens' IndexAliasSummary IndexAliasCreate
indexAliasSummaryCreateLens = lens indexAliasSummaryCreate (\x y -> x {indexAliasSummaryCreate = y})

-- | The URI parameters accepted by @POST /_aliases@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-aliases.html>):
-- @master_timeout@ (the pre-7.16 alias of @cluster_manager_timeout@,
-- still accepted by every supported backend) and @timeout@. Both are
-- modelled as a magnitude paired with a 'TimeUnits' suffix (e.g.
-- @('TimeUnitSeconds', 30)@ renders as @30s@).
--
-- Every field is optional, so 'defaultUpdateAliasesOptions' produces no
-- query string at all — byte-for-byte identical to a parameterless call
-- to 'updateIndexAliases'.
data UpdateAliasesOptions = UpdateAliasesOptions
  { uaoMasterTimeout :: Maybe (TimeUnits, Word32),
    uaoTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'UpdateAliasesOptions' with every parameter set to 'Nothing'.
-- Produces no query string, so @'updateIndexAliasesWith'
-- 'defaultUpdateAliasesOptions'@ emits a request identical to
-- 'updateIndexAliases'.
defaultUpdateAliasesOptions :: UpdateAliasesOptions
defaultUpdateAliasesOptions =
  UpdateAliasesOptions
    { uaoMasterTimeout = Nothing,
      uaoTimeout = Nothing
    }

uaoMasterTimeoutLens :: Lens' UpdateAliasesOptions (Maybe (TimeUnits, Word32))
uaoMasterTimeoutLens = lens uaoMasterTimeout (\x y -> x {uaoMasterTimeout = y})

uaoTimeoutLens :: Lens' UpdateAliasesOptions (Maybe (TimeUnits, Word32))
uaoTimeoutLens = lens uaoTimeout (\x y -> x {uaoTimeout = y})

-- | Render 'UpdateAliasesOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultUpdateAliasesOptions' produces an empty list (and therefore
-- no query string).
updateAliasesOptionsParams :: UpdateAliasesOptions -> [(Text, Maybe Text)]
updateAliasesOptionsParams opts =
  catMaybes
    [ ("master_timeout",) . Just . renderDuration <$> uaoMasterTimeout opts,
      ("timeout",) . Just . renderDuration <$> uaoTimeout opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u

data JoinRelation
  = ParentDocument FieldName RelationName
  | ChildDocument FieldName RelationName DocId
  deriving stock (Eq, Show)

-- | 'IndexDocumentSettings' are special settings supplied when indexing
-- a document. For the best backwards compatiblity when new fields are
-- added, you should probably prefer to start with 'defaultIndexDocumentSettings'
-- and override individual fields via the @...Lens@ accessors.
--
-- Beyond the legacy 'idsVersionControl' and 'idsJoinRelation' fields,
-- the record now also carries every documented URI parameter of the
-- Index API (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/docs-index_.html>):
--
--   * 'idsOpType' — @op_type@ (=@index@/=@create@)
--   * 'idsPipeline' — @pipeline@
--   * 'idsRefresh' — @refresh@ (=@false@/=@true@/=@wait_for@)
--   * 'idsWaitForActiveShards' — @wait_for_active_shards@
--   * 'idsIfSeqNo' / 'idsIfPrimaryTerm' — @if_seq_no@ / @if_primary_term@
--     (must be set together for optimistic concurrency)
--   * 'idsRequireAlias' — @require_alias@
--   * 'idsTimeout' — @timeout@ (also emitted by 'updateDocumentWith',
--     which shares the index-document renderer; the Update API accepts
--     the same parameter)
data IndexDocumentSettings = IndexDocumentSettings
  { idsVersionControl :: VersionControl,
    idsJoinRelation :: Maybe JoinRelation,
    -- | @op_type@ URI parameter. When set to 'Just' 'OpCreate' the
    -- server will reject (HTTP 409) an index request that would
    -- overwrite an existing document. 'Just' 'OpIndex' is the
    -- server default and is equivalent to 'Nothing'.
    idsOpType :: Maybe OpType,
    -- | @pipeline@ URI parameter — id of an ingest pipeline to apply
    -- before indexing.
    idsPipeline :: Maybe Text,
    -- | @refresh@ URI parameter — controls shard refresh behaviour
    -- after the write.
    idsRefresh :: Maybe RefreshPolicy,
    -- | @wait_for_active_shards@ URI parameter — number of active shard
    -- copies required before the operation returns. Uses the shared
    -- 'ActiveShardCount' type so @"all"@ and numeric counts are both
    -- representable.
    idsWaitForActiveShards :: Maybe ActiveShardCount,
    -- | @if_seq_no@ — perform the write only if the document's current
    -- sequence number matches. Should be set together with
    -- 'idsIfPrimaryTerm' for optimistic concurrency control. If only
    -- one of the two is set, the partial pair is sent verbatim and
    -- Elasticsearch responds with HTTP 400 — by design, so caller
    -- mistakes are not silently swallowed.
    idsIfSeqNo :: Maybe Word64,
    -- | @if_primary_term@ — companion to 'idsIfSeqNo'. See its
    -- documentation for the half-set behaviour.
    idsIfPrimaryTerm :: Maybe Word64,
    -- | @require_alias@ — when set to @Just True@, the destination
    -- index name must be an alias (used by data-stream write targets).
    -- @Nothing@ and @Just False@ are equivalent on the wire and allow
    -- both concrete indexes and aliases.
    idsRequireAlias :: Maybe Bool,
    -- | @timeout@ URI parameter — upper bound the server should wait
    -- for the primary shard and (with @?wait_for_active_shards@) the
    -- required active shard copies before failing the write. Encoded
    -- as a magnitude paired with a 'TimeUnits' suffix (e.g.
    -- @('TimeUnitSeconds', 30)@ renders as @30s@). 'Nothing' falls
    -- back to the server default of @1m@. Lets callers bound per-call
    -- write latency, which the legacy fields could not express.
    idsTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

indexDocumentSettingsVersionControlLens :: Lens' IndexDocumentSettings VersionControl
indexDocumentSettingsVersionControlLens = lens idsVersionControl (\x y -> x {idsVersionControl = y})

indexDocumentSettingsJoinRelationLens :: Lens' IndexDocumentSettings (Maybe JoinRelation)
indexDocumentSettingsJoinRelationLens = lens idsJoinRelation (\x y -> x {idsJoinRelation = y})

indexDocumentSettingsOpTypeLens :: Lens' IndexDocumentSettings (Maybe OpType)
indexDocumentSettingsOpTypeLens = lens idsOpType (\x y -> x {idsOpType = y})

indexDocumentSettingsPipelineLens :: Lens' IndexDocumentSettings (Maybe Text)
indexDocumentSettingsPipelineLens = lens idsPipeline (\x y -> x {idsPipeline = y})

indexDocumentSettingsRefreshLens :: Lens' IndexDocumentSettings (Maybe RefreshPolicy)
indexDocumentSettingsRefreshLens = lens idsRefresh (\x y -> x {idsRefresh = y})

indexDocumentSettingsWaitForActiveShardsLens :: Lens' IndexDocumentSettings (Maybe ActiveShardCount)
indexDocumentSettingsWaitForActiveShardsLens =
  lens idsWaitForActiveShards (\x y -> x {idsWaitForActiveShards = y})

indexDocumentSettingsIfSeqNoLens :: Lens' IndexDocumentSettings (Maybe Word64)
indexDocumentSettingsIfSeqNoLens = lens idsIfSeqNo (\x y -> x {idsIfSeqNo = y})

indexDocumentSettingsIfPrimaryTermLens :: Lens' IndexDocumentSettings (Maybe Word64)
indexDocumentSettingsIfPrimaryTermLens = lens idsIfPrimaryTerm (\x y -> x {idsIfPrimaryTerm = y})

indexDocumentSettingsRequireAliasLens :: Lens' IndexDocumentSettings (Maybe Bool)
indexDocumentSettingsRequireAliasLens = lens idsRequireAlias (\x y -> x {idsRequireAlias = y})

indexDocumentSettingsTimeoutLens :: Lens' IndexDocumentSettings (Maybe (TimeUnits, Word32))
indexDocumentSettingsTimeoutLens = lens idsTimeout (\x y -> x {idsTimeout = y})

-- | Reasonable default settings. Chooses no version control, no parent,
-- and omits every newer URI parameter (op_type, pipeline, refresh,
-- wait_for_active_shards, if_seq_no, if_primary_term, require_alias,
-- timeout) so that the resulting request is byte-for-byte identical to the
-- pre-existing @indexDocument@ behaviour.
defaultIndexDocumentSettings :: IndexDocumentSettings
defaultIndexDocumentSettings =
  IndexDocumentSettings
    { idsVersionControl = NoVersionControl,
      idsJoinRelation = Nothing,
      idsOpType = Nothing,
      idsPipeline = Nothing,
      idsRefresh = Nothing,
      idsWaitForActiveShards = Nothing,
      idsIfSeqNo = Nothing,
      idsIfPrimaryTerm = Nothing,
      idsRequireAlias = Nothing,
      idsTimeout = Nothing
    }

-- | Number of shard copies that must be active before a create-index (or
-- similar) operation returns, sent as the @wait_for_active_shards@ URI
-- parameter. The server accepts the literal string @"all"@ or any positive
-- integer up to @number_of_replicas + 1@.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-create-index.html#index-create-wait-for-active-shards>
data ActiveShardCount
  = -- | Render as @"all"@: wait for every shard copy to be active.
    AllActiveShards
  | -- | Render as the decimal string of the given count. Values larger
    -- than @replicas + 1@ are clamped server-side.
    ActiveShards Word
  deriving stock (Eq, Show)

-- | URI rendering of 'ActiveShardCount' — @"all"@ for 'AllActiveShards',
-- the bare decimal for 'ActiveShards'. Used by the create-index request
-- builder.
renderActiveShardCount :: ActiveShardCount -> Text
renderActiveShardCount AllActiveShards = "all"
renderActiveShardCount (ActiveShards n) = showText n

-- | JSON encoding of 'ActiveShardCount': @"all"@ (a JSON string) for
-- 'AllActiveShards', and a bare JSON number for 'ActiveShards'. Used by
-- request bodies that carry @wait_for_active_shards@ (e.g. the ES9
-- downsample endpoint), where the wire form distinguishes the literal
-- string @"all"@ from an integer shard count.
instance ToJSON ActiveShardCount where
  toJSON AllActiveShards = String "all"
  toJSON (ActiveShards n) = toJSON n

-- | Parses the wire form produced by 'ToJSON': @"all"@ (a JSON string)
-- for 'AllActiveShards', or a JSON number for 'ActiveShards'. The
-- complement of 'ToJSON', so 'ActiveShardCount' round-trips through
-- JSON.
instance FromJSON ActiveShardCount where
  parseJSON (String "all") = pure AllActiveShards
  parseJSON other = ActiveShards <$> (parseJSON other :: Parser Word)

-- | Downsampling method shared by endpoints that roll up time-series
-- data: @aggregate@ (the documented default) sums aggregated metrics
-- over the interval, while @last_value@ takes the last sample in each
-- bucket. Used by both the ES9 @POST \/\<index\>\/_downsample@ body
-- (@sampling_method@) and the ES7 data-stream lifecycle
-- (@downsampling_method@), which share the same wire enum.
data SamplingMethod
  = -- | Render as @"aggregate"@.
    Aggregate
  | -- | Render as @"last_value"@.
    LastValue
  deriving stock (Eq, Show, Generic)

-- | Parses the wire form produced by 'ToJSON': @"aggregate"@ or
-- @"last_value"@. Any other value fails, so 'SamplingMethod' does not
-- round-trip through unknown strings.
instance FromJSON SamplingMethod where
  parseJSON = withText "SamplingMethod" $ \t -> case t of
    "aggregate" -> pure Aggregate
    "last_value" -> pure LastValue
    _ -> fail "Invalid SamplingMethod (expected 'aggregate' or 'last_value')"

-- | JSON encoding of 'SamplingMethod': @"aggregate"@ / @"last_value"@.
instance ToJSON SamplingMethod where
  toJSON Aggregate = "aggregate"
  toJSON LastValue = "last_value"

-- | 'CreateIndexOptions' is the full set of inputs accepted by the
-- @PUT \/\<index\>@ (create-index) endpoint
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-create-index.html>).
-- It carries both the body (@settings@, @mappings@, @aliases@) and the
-- URI parameters (@wait_for_active_shards@, @master_timeout@, @timeout@).
--
-- This is a superset of the legacy 'createIndex' \/ 'createIndexWith'
-- functions, which only let callers set @settings@. New code should
-- prefer 'Database.Bloodhound.Common.Client.createIndexOptions' together
-- with 'defaultCreateIndexOptions':
--
-- @
-- let opts = 'defaultCreateIndexOptions'
--       { 'cioSettings' = 'Just' 'defaultIndexSettings',
--         'cioMappings' = 'Just' ('toJSON' myMapping),
--         'cioWaitForActiveShards' = 'Just' 'AllActiveShards'
--       }
-- in 'Database.Bloodhound.Common.Client.createIndexOptions' opts ('IndexName' "foo")
-- @
--
-- For backwards compatibility 'defaultCreateIndexOptions' produces no
-- body and no URI parameters; in particular 'defaultCreateIndexOptions'
-- with @'cioSettings' = 'Just' s@ emits a byte-for-byte identical
-- request to the legacy @'createIndex' s@.
--
-- /Note/: @mappings@ and @aliases@ are deliberately typed as an opaque
-- 'Value' / 'Object' here. They are user-supplied JSON blobs the same
-- way 'templateMappings' is on 'IndexTemplate' — full schema-typed
-- modelling is tracked as @bloodhound-ppf5@.
data CreateIndexOptions = CreateIndexOptions
  { -- | Index settings (shards, replicas, mapping limits, ...). When
    -- 'Nothing' the @settings@ key is omitted entirely and the server
    -- applies its defaults.
    cioSettings :: Maybe IndexSettings,
    -- | Top-level @mappings@ body field. Pass any 'ToJSON'able mapping
    -- blob here, e.g. @'toJSON' ('Mapping' [...])@ or a hand-rolled
    -- 'Object'.
    cioMappings :: Maybe Value,
    -- | Top-level @aliases@ body field. Each key is an alias name; each
    -- value is an (optionally empty) alias body.
    cioAliases :: Maybe Object,
    -- | @wait_for_active_shards@ URI parameter. 'Nothing' uses the
    -- server default (which is @1@ for a freshly created index).
    cioWaitForActiveShards :: Maybe ActiveShardCount,
    -- | @master_timeout@ URI parameter. Modeled as a magnitude paired
    -- with a 'TimeUnits' suffix (e.g. @('TimeUnitSeconds', 30)@ renders
    -- as @30s@).
    cioMasterTimeout :: Maybe (TimeUnits, Word32),
    -- | @timeout@ URI parameter. Same encoding as 'cioMasterTimeout'.
    cioTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'CreateIndexOptions' with every optional field set to 'Nothing'.
-- Renders to no body and no URI params, so the server uses its built-in
-- defaults for everything. Callers wanting the same behaviour as the
-- legacy @'createIndex' 'defaultIndexSettings'@ should set
-- @'cioSettings' = 'Just' 'defaultIndexSettings'@ explicitly.
defaultCreateIndexOptions :: CreateIndexOptions
defaultCreateIndexOptions =
  CreateIndexOptions
    { cioSettings = Nothing,
      cioMappings = Nothing,
      cioAliases = Nothing,
      cioWaitForActiveShards = Nothing,
      cioMasterTimeout = Nothing,
      cioTimeout = Nothing
    }

cioSettingsLens :: Lens' CreateIndexOptions (Maybe IndexSettings)
cioSettingsLens = lens cioSettings (\x y -> x {cioSettings = y})

cioMappingsLens :: Lens' CreateIndexOptions (Maybe Value)
cioMappingsLens = lens cioMappings (\x y -> x {cioMappings = y})

cioAliasesLens :: Lens' CreateIndexOptions (Maybe Object)
cioAliasesLens = lens cioAliases (\x y -> x {cioAliases = y})

cioWaitForActiveShardsLens :: Lens' CreateIndexOptions (Maybe ActiveShardCount)
cioWaitForActiveShardsLens =
  lens cioWaitForActiveShards (\x y -> x {cioWaitForActiveShards = y})

cioMasterTimeoutLens :: Lens' CreateIndexOptions (Maybe (TimeUnits, Word32))
cioMasterTimeoutLens = lens cioMasterTimeout (\x y -> x {cioMasterTimeout = y})

cioTimeoutLens :: Lens' CreateIndexOptions (Maybe (TimeUnits, Word32))
cioTimeoutLens = lens cioTimeout (\x y -> x {cioTimeout = y})

-- | 'IndexSelection' is used for APIs which take a single index, a list of
--   indexes, or the special @_all@ index.

-- TODO: this does not fully support <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/multi-index.html multi-index syntax>. It wouldn't be too hard to implement but you'd have to add the optional parameters (ignore_unavailable, allow_no_indices, expand_wildcards) to any APIs using it. Also would be a breaking API.
data IndexSelection
  = IndexList (NonEmpty IndexName)
  | AllIndexes
  deriving stock (Eq, Show)

-- | 'TemplateName' is used to describe which template to query/create/delete
newtype TemplateName = TemplateName Text deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | A glob pattern matched against template names by
-- @GET /_index_template\/{pattern}@ (e.g. @"serv*"@, @"logs-*"@). The
-- server resolves the wildcard; the client forwards the literal text
-- verbatim, exactly as for 'TemplateName'. Introduced to distinguish
-- the path-style \"match many templates\" argument from the
-- \"identify-one-template\" 'TemplateName' used by @PUT@ and @DELETE@.
--
-- Like every path newtype in this library, the value is interpolated
-- into the URL without percent-encoding, so it must not contain @\/@,
-- @?@ or @#@ — those characters would corrupt the request path or
-- inject spurious query parameters.
newtype TemplateNamePattern = TemplateNamePattern Text deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | 'IndexPattern' represents a pattern which is matched against index
-- names. Unlike 'Database.Bloodhound.Internal.Versions.Common.Types.Newtypes.IndexName'
-- (whose 'Database.Bloodhound.Internal.Versions.Common.Types.Newtypes.mkIndexName'
-- smart constructor rejects the wildcard characters @*@, @?@, commas, and
-- several others), an 'IndexPattern' is the /escape hatch/ for endpoints
-- whose @{@index@}@ path segment legitimately accepts:
--
-- * a wildcard pattern such as @\"logs-*\"@ or @\"*_audit\"@,
-- * a comma-separated list such as @\"logs-2024,logs-2025\"@,
-- * a regex (@\/pattern\/@) on backends that support it,
-- * aliases, data-stream names, and @\<cluster\>:\<name\>@ remote
--   references.
--
-- The 'IndexPattern' value is interpolated verbatim into the request URL
-- with no percent-encoding, so it must not contain @\/@, @?@ or @#@ —
-- those characters would corrupt the path or inject spurious query
-- parameters. The smart constructor 'mkIndexPattern' enforces this;
-- callers that bypass it via the raw constructor take on that duty
-- themselves.
--
-- Endpoints that accept an 'IndexPattern' today include the
-- point-in-time family ('Database.Bloodhound.Common.Requests.openPointInTimeWith',
-- 'Database.Bloodhound.Common.Requests.openPointInTimeWithBody',
-- @pitSearchWith@ on each backend) and the index-resolution family
-- ('Database.Bloodhound.Common.Requests.resolveIndex',
-- 'Database.Bloodhound.Common.Requests.resolveIndexWith'). Other
-- multi-index endpoints such as
-- 'Database.Bloodhound.Common.Requests.searchByIndices' still take a
-- 'NonEmpty' 'IndexName' list because their comma-join rendering is
-- produced by the library itself; widening those is tracked separately.
--
-- @since 0.26.0.0
newtype IndexPattern = IndexPattern {unIndexPattern :: Text} deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Smart constructor for an 'IndexPattern'. Unlike
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Newtypes.mkIndexName'
-- it permits wildcard (@*@), comma (,@), and the other characters the
-- server treats as pattern syntax, but it rejects the three characters
-- that would corrupt the URL path or inject spurious query parameters:
-- @\/@, @?@ and @#@. It also rejects the empty string.
--
-- For a fully unvalidated 'IndexPattern' (e.g. to send @\<cluster\>:\<name\>@
-- references that include @\/@ in the cluster-alias portion on some
-- proxies), use the raw 'IndexPattern' constructor directly — the caller
-- then owns URL-safety.
--
-- prop> mkIndexPattern "logs-*"        == Right (IndexPattern "logs-*")
-- prop> mkIndexPattern "a,b"           == Right (IndexPattern "a,b")
-- prop> mkIndexPattern "a/b"           == Left  "..."
-- prop> mkIndexPattern ""              == Left  "..."
--
-- @since 0.26.0.0
mkIndexPattern :: Text -> Either Text IndexPattern
mkIndexPattern name = do
  let check explanation p = if p then Right () else Left explanation
  check "Is empty" $ not $ T.null name
  check
    "Includes [/?#]"
    (T.all (`notElem` ("/?#" :: String)) name)
  return $ IndexPattern name

-- | Conditions under which 'rolloverIndex' should roll the alias over to a new
-- index. At least one field should be 'Just' when the value is actually sent
-- to the server; the 'Maybe' fields let the caller express any subset.
--
-- Sizes and ages carry units (e.g. @"7d"@, @"50gb"@) so they are 'Text'
-- rather than numbers, matching the on-the-wire grammar used by both
-- Elasticsearch and OpenSearch. 'rolloverConditionsMaxDocs' is a plain
-- integer.
--
-- See <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-rollover-index.html>
-- and <https://docs.opensearch.org/latest/api-reference/index-apis/rollover-index/>.
--
-- @since 0.26.0.0
data RolloverConditions = RolloverConditions
  { rolloverConditionsMaxAge :: Maybe Text,
    rolloverConditionsMaxDocs :: Maybe Int,
    rolloverConditionsMaxSize :: Maybe Text,
    rolloverConditionsMaxPrimaryShardSize :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON RolloverConditions where
  toJSON RolloverConditions {..} =
    omitNulls
      [ "max_age" .= rolloverConditionsMaxAge,
        "max_docs" .= rolloverConditionsMaxDocs,
        "max_size" .= rolloverConditionsMaxSize,
        "max_primary_shard_size" .= rolloverConditionsMaxPrimaryShardSize
      ]

instance FromJSON RolloverConditions where
  parseJSON = withObject "RolloverConditions" $ \v ->
    RolloverConditions
      <$> v
        .:? "max_age"
      <*> v
        .:? "max_docs"
      <*> v
        .:? "max_size"
      <*> v
        .:? "max_primary_shard_size"

-- | 'RolloverConditions' with every threshold set to 'Nothing'. Useful
-- only as a seed for record updates, e.g.
--
-- @
-- defaultRolloverConditions { rolloverConditionsMaxDocs = 'Just' 1000 }
-- @
--
-- /WARNING/: sending 'defaultRolloverConditions' verbatim to the
-- server produces an empty @conditions@ object, which the rollover
-- endpoint will reject. Always override at least one field with
-- 'Just' before passing it to 'rolloverIndex'. To roll over
-- unconditionally, pass 'Nothing' instead.
defaultRolloverConditions :: RolloverConditions
defaultRolloverConditions =
  RolloverConditions
    { rolloverConditionsMaxAge = Nothing,
      rolloverConditionsMaxDocs = Nothing,
      rolloverConditionsMaxSize = Nothing,
      rolloverConditionsMaxPrimaryShardSize = Nothing
    }

rolloverConditionsMaxAgeLens :: Lens' RolloverConditions (Maybe Text)
rolloverConditionsMaxAgeLens = lens rolloverConditionsMaxAge (\x y -> x {rolloverConditionsMaxAge = y})

rolloverConditionsMaxDocsLens :: Lens' RolloverConditions (Maybe Int)
rolloverConditionsMaxDocsLens = lens rolloverConditionsMaxDocs (\x y -> x {rolloverConditionsMaxDocs = y})

rolloverConditionsMaxSizeLens :: Lens' RolloverConditions (Maybe Text)
rolloverConditionsMaxSizeLens = lens rolloverConditionsMaxSize (\x y -> x {rolloverConditionsMaxSize = y})

rolloverConditionsMaxPrimaryShardSizeLens :: Lens' RolloverConditions (Maybe Text)
rolloverConditionsMaxPrimaryShardSizeLens =
  lens rolloverConditionsMaxPrimaryShardSize (\x y -> x {rolloverConditionsMaxPrimaryShardSize = y})

-- | Response body for @POST /<alias>/_rollover@.
--
-- All fields are modelled defensively with @.:.?@ to tolerate backends
-- that omit them. The ES OpenAPI spec marks every field as @Required@
-- in the 200 body, but other backends (OpenSearch) may be looser, and a
-- @dry_run@ response still populates @old_index@\/@new_index@ with the
-- candidate names.
--
-- @conditions@, when present, is the server's own evaluation of the
-- supplied thresholds: a map from a human-readable condition
-- description (e.g. @"[max_docs: 1]"@) to whether that condition was
-- met (@True@) or not (@False@). The shape is therefore not the same
-- as 'RolloverConditions' — the server re-renders thresholds as
-- display strings rather than echoing the request body.
--
-- @since 0.26.0.0
data RolloverResponse = RolloverResponse
  { rolloverResponseAcknowledged :: Bool,
    rolloverResponseShardsAcknowledged :: Bool,
    rolloverResponseOldIndex :: Maybe IndexName,
    rolloverResponseNewIndex :: Maybe IndexName,
    rolloverResponseRolledOver :: Bool,
    rolloverResponseDryRun :: Bool,
    rolloverResponseConditions :: Maybe (M.Map Text Bool)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON RolloverResponse where
  toJSON RolloverResponse {..} =
    omitNulls
      [ "acknowledged" .= rolloverResponseAcknowledged,
        "shards_acknowledged" .= rolloverResponseShardsAcknowledged,
        "old_index" .= rolloverResponseOldIndex,
        "new_index" .= rolloverResponseNewIndex,
        "rolled_over" .= rolloverResponseRolledOver,
        "dry_run" .= rolloverResponseDryRun,
        "conditions" .= rolloverResponseConditions
      ]

instance FromJSON RolloverResponse where
  parseJSON = withObject "RolloverResponse" $ \v -> do
    rolloverResponseAcknowledged <- v .:? "acknowledged" .!= False
    rolloverResponseShardsAcknowledged <- v .:? "shards_acknowledged" .!= False
    rolloverResponseOldIndex <- v .:? "old_index"
    rolloverResponseNewIndex <- v .:? "new_index"
    rolloverResponseRolledOver <- v .:? "rolled_over" .!= False
    rolloverResponseDryRun <- v .:? "dry_run" .!= False
    rolloverResponseConditions <- v .:? "conditions"
    return RolloverResponse {..}

rolloverResponseAcknowledgedLens :: Lens' RolloverResponse Bool
rolloverResponseAcknowledgedLens =
  lens rolloverResponseAcknowledged (\x y -> x {rolloverResponseAcknowledged = y})

rolloverResponseShardsAcknowledgedLens :: Lens' RolloverResponse Bool
rolloverResponseShardsAcknowledgedLens =
  lens rolloverResponseShardsAcknowledged (\x y -> x {rolloverResponseShardsAcknowledged = y})

rolloverResponseOldIndexLens :: Lens' RolloverResponse (Maybe IndexName)
rolloverResponseOldIndexLens =
  lens rolloverResponseOldIndex (\x y -> x {rolloverResponseOldIndex = y})

rolloverResponseNewIndexLens :: Lens' RolloverResponse (Maybe IndexName)
rolloverResponseNewIndexLens =
  lens rolloverResponseNewIndex (\x y -> x {rolloverResponseNewIndex = y})

rolloverResponseRolledOverLens :: Lens' RolloverResponse Bool
rolloverResponseRolledOverLens =
  lens rolloverResponseRolledOver (\x y -> x {rolloverResponseRolledOver = y})

rolloverResponseDryRunLens :: Lens' RolloverResponse Bool
rolloverResponseDryRunLens =
  lens rolloverResponseDryRun (\x y -> x {rolloverResponseDryRun = y})

rolloverResponseConditionsLens :: Lens' RolloverResponse (Maybe (M.Map Text Bool))
rolloverResponseConditionsLens =
  lens rolloverResponseConditions (\x y -> x {rolloverResponseConditions = y})

-- $resize
--
-- /Shrink, split and clone/ all share the same body shape as
-- 'createIndexOptions' (@settings@, @mappings@, @aliases@) and the same
-- URI parameters (@wait_for_active_shards@, @master_timeout@,
-- @timeout@). Each endpoint is therefore modelled as a thin typed
-- newtype around 'CreateIndexOptions': nominal type-safety (a
-- 'CloneSettings' cannot be passed to 'shrinkIndex') while reusing the
-- whole body\/param rendering pipeline.
--
-- See
--
-- * <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-shrink-index.html>
-- * <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-split-index.html>
-- * <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-clone-index.html>
-- * <https://docs.opensearch.org/latest/api-reference/index-apis/shrink-index/>
-- * <https://docs.opensearch.org/latest/api-reference/index-apis/split-index/>
-- * <https://docs.opensearch.org/latest/api-reference/index-apis/clone-index/>

-- | Body and URI parameters for @POST /<index>/_shrink/<target>@. The
-- source index must be read-only (@index.blocks.write: true@) and every
-- primary shard of the source must be resident on a single node before
-- the call; the target's @number_of_shards@ must be a divisor of the
-- source's. Wrap 'defaultCreateIndexOptions' (or override
-- 'shrinkSettingsOptions') to populate @settings@ \/ @aliases@ for the
-- new index.
--
-- @since 0.26.0.0
newtype ShrinkSettings = ShrinkSettings {shrinkSettingsOptions :: CreateIndexOptions}
  deriving stock (Eq, Show)

-- | 'ShrinkSettings' with every optional field set to 'Nothing':
-- empty body, no URI parameters. The server then copies the source
-- index's settings verbatim and applies its built-in defaults for
-- anything missing.
--
-- @since 0.26.0.0
defaultShrinkSettings :: ShrinkSettings
defaultShrinkSettings = ShrinkSettings defaultCreateIndexOptions

shrinkSettingsOptionsLens :: Lens' ShrinkSettings CreateIndexOptions
shrinkSettingsOptionsLens =
  lens shrinkSettingsOptions (\x y -> x {shrinkSettingsOptions = y})

-- | Body and URI parameters for @POST /<index>/_split/<target>@. The
-- source index must be read-only (@index.blocks.write: true@); the
-- target's @number_of_shards@ must be a multiple of the source's, and
-- the source's @index.number_of_routing_shards@ must be a multiple of
-- the target's. See 'ShrinkSettings' for the field layout — both
-- newtypes wrap 'CreateIndexOptions'.
--
-- @since 0.26.0.0
newtype SplitSettings = SplitSettings {splitSettingsOptions :: CreateIndexOptions}
  deriving stock (Eq, Show)

-- | 'SplitSettings' with every optional field set to 'Nothing'.
--
-- @since 0.26.0.0
defaultSplitSettings :: SplitSettings
defaultSplitSettings = SplitSettings defaultCreateIndexOptions

splitSettingsOptionsLens :: Lens' SplitSettings CreateIndexOptions
splitSettingsOptionsLens =
  lens splitSettingsOptions (\x y -> x {splitSettingsOptions = y})

-- | Body and URI parameters for @POST /<index>/_clone/<target>@. The
-- source index must be read-only (@index.blocks.write: true@); the
-- target inherits the source's @number_of_shards@. See
-- 'ShrinkSettings' for the field layout.
--
-- @since 0.26.0.0
newtype CloneSettings = CloneSettings {cloneSettingsOptions :: CreateIndexOptions}
  deriving stock (Eq, Show)

-- | 'CloneSettings' with every optional field set to 'Nothing'.
--
-- @since 0.26.0.0
defaultCloneSettings :: CloneSettings
defaultCloneSettings = CloneSettings defaultCreateIndexOptions

cloneSettingsOptionsLens :: Lens' CloneSettings CreateIndexOptions
cloneSettingsOptionsLens =
  lens cloneSettingsOptions (\x y -> x {cloneSettingsOptions = y})

-- * Utils

jsonObject :: (ToJSON a) => a -> Object
jsonObject x =
  case toJSON x of
    Object o -> o
    e -> error $ "Expected Object, but got " <> show e

-- * Index Stats

--
-- Response shape for @GET \/\<index\>\/_stats@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-stats.html>).
--
-- The endpoint returns an enormous payload (indexing, search, get, merge,
-- flush, refresh, query_cache, fielddata, docs, store, translog, segments,
-- completion, ...). On this first cut only the universally useful 'docs'
-- and 'store' sub-objects are typed; everything else is preserved verbatim
-- in 'indexStatMetricsOther' so callers can navigate it with aeson while
-- later beads promote individual sections to typed records.

-- | Top-level envelope of the @GET \/\<index\>\/_stats@ response. Carries
-- the shard result, an optional @_all@ rollup (present when the server
-- aggregates the requested indices) and the per-index entries keyed by
-- index name.
data IndexStats = IndexStats
  { indexStatsShards :: ShardResult,
    indexStatsAll :: Maybe IndexStatAggregate,
    indexStatsIndices :: M.Map IndexName IndexStatEntry
  }
  deriving stock (Eq, Show)

indexStatsShardsLens :: Lens' IndexStats ShardResult
indexStatsShardsLens = lens indexStatsShards (\x y -> x {indexStatsShards = y})

indexStatsAllLens :: Lens' IndexStats (Maybe IndexStatAggregate)
indexStatsAllLens = lens indexStatsAll (\x y -> x {indexStatsAll = y})

indexStatsIndicesLens :: Lens' IndexStats (M.Map IndexName IndexStatEntry)
indexStatsIndicesLens = lens indexStatsIndices (\x y -> x {indexStatsIndices = y})

-- | The @_all@ rollup returned when the server aggregates multiple
-- indices (or a single one) into one summary. Lacks the per-index
-- @uuid@, @health@ and @status@ fields.
data IndexStatAggregate = IndexStatAggregate
  { indexStatAggregatePrimaries :: IndexStatMetrics,
    indexStatAggregateTotal :: IndexStatMetrics
  }
  deriving stock (Eq, Show)

indexStatAggregatePrimariesLens :: Lens' IndexStatAggregate IndexStatMetrics
indexStatAggregatePrimariesLens =
  lens indexStatAggregatePrimaries (\x y -> x {indexStatAggregatePrimaries = y})

indexStatAggregateTotalLens :: Lens' IndexStatAggregate IndexStatMetrics
indexStatAggregateTotalLens =
  lens indexStatAggregateTotal (\x y -> x {indexStatAggregateTotal = y})

-- | Per-index entry inside 'indexStatsIndices'. Carries the index's
-- metadata (@uuid@, @health@, @status@) alongside the @primaries@ and
-- @total@ metric blocks.
data IndexStatEntry = IndexStatEntry
  { indexStatEntryUuid :: Maybe Text,
    indexStatEntryHealth :: Maybe Text,
    indexStatEntryStatus :: Maybe Text,
    indexStatEntryPrimaries :: IndexStatMetrics,
    indexStatEntryTotal :: IndexStatMetrics
  }
  deriving stock (Eq, Show)

indexStatEntryUuidLens :: Lens' IndexStatEntry (Maybe Text)
indexStatEntryUuidLens = lens indexStatEntryUuid (\x y -> x {indexStatEntryUuid = y})

indexStatEntryHealthLens :: Lens' IndexStatEntry (Maybe Text)
indexStatEntryHealthLens = lens indexStatEntryHealth (\x y -> x {indexStatEntryHealth = y})

indexStatEntryStatusLens :: Lens' IndexStatEntry (Maybe Text)
indexStatEntryStatusLens = lens indexStatEntryStatus (\x y -> x {indexStatEntryStatus = y})

indexStatEntryPrimariesLens :: Lens' IndexStatEntry IndexStatMetrics
indexStatEntryPrimariesLens =
  lens indexStatEntryPrimaries (\x y -> x {indexStatEntryPrimaries = y})

indexStatEntryTotalLens :: Lens' IndexStatEntry IndexStatMetrics
indexStatEntryTotalLens =
  lens indexStatEntryTotal (\x y -> x {indexStatEntryTotal = y})

-- | A metric block (either @primaries@ or @total@). The @docs@ and
-- @store@ sub-objects are typed; every other section (indexing, search,
-- merge, flush, refresh, query_cache, fielddata, segments, translog,
-- completion, ...) is preserved verbatim in 'indexStatMetricsOther'.
--
-- Note: @docs@ and @store@ appear both as typed fields and verbatim
-- inside 'indexStatMetricsOther' (which captures the whole original
-- object). The typed copies are authoritative; the verbatim copy exists
-- so callers can navigate any not-yet-typed section without waiting for
-- a follow-up bead to promote it.
data IndexStatMetrics = IndexStatMetrics
  { indexStatMetricsDocs :: Maybe IndexStatDocs,
    indexStatMetricsStore :: Maybe IndexStatStore,
    indexStatMetricsOther :: Value
  }
  deriving stock (Eq, Show)

indexStatMetricsDocsLens :: Lens' IndexStatMetrics (Maybe IndexStatDocs)
indexStatMetricsDocsLens = lens indexStatMetricsDocs (\x y -> x {indexStatMetricsDocs = y})

indexStatMetricsStoreLens :: Lens' IndexStatMetrics (Maybe IndexStatStore)
indexStatMetricsStoreLens = lens indexStatMetricsStore (\x y -> x {indexStatMetricsStore = y})

indexStatMetricsOtherLens :: Lens' IndexStatMetrics Value
indexStatMetricsOtherLens = lens indexStatMetricsOther (\x y -> x {indexStatMetricsOther = y})

-- | @docs@ sub-object: live document count and deleted document count.
data IndexStatDocs = IndexStatDocs
  { indexStatDocsCount :: Word64,
    indexStatDocsDeleted :: Word64
  }
  deriving stock (Eq, Show)

indexStatDocsCountLens :: Lens' IndexStatDocs Word64
indexStatDocsCountLens = lens indexStatDocsCount (\x y -> x {indexStatDocsCount = y})

indexStatDocsDeletedLens :: Lens' IndexStatDocs Word64
indexStatDocsDeletedLens = lens indexStatDocsDeleted (\x y -> x {indexStatDocsDeleted = y})

-- | @store@ sub-object: physical store size in bytes.
newtype IndexStatStore = IndexStatStore
  { indexStatStoreSizeInBytes :: Word64
  }
  deriving stock (Eq, Show)

indexStatStoreSizeInBytesLens :: Lens' IndexStatStore Word64
indexStatStoreSizeInBytesLens =
  lens indexStatStoreSizeInBytes (\x y -> x {indexStatStoreSizeInBytes = y})

instance FromJSON IndexStats where
  parseJSON = withObject "IndexStats" $ \o -> do
    shards <- o .:? "_shards" .!= defaultShardResult
    mAll <- o .:? "_all"
    mIndices <- o .:? "indices"
    indices <- maybe (pure M.empty) parseIndicesMap mIndices
    pure $ IndexStats shards mAll indices

-- | 'ShardResult' with every field zeroed out. Returned when the server
-- omits @_shards@ (e.g. some OpenSearch versions for single-index stats).
defaultShardResult :: ShardResult
defaultShardResult = ShardResult 0 0 0 0

instance FromJSON IndexStatAggregate where
  parseJSON = withObject "IndexStatAggregate" parse
    where
      parse o =
        IndexStatAggregate
          <$> parseOrDefault (o .:? "primaries")
          <*> parseOrDefault (o .:? "total")

instance FromJSON IndexStatEntry where
  parseJSON = withObject "IndexStatEntry" parse
    where
      parse o =
        IndexStatEntry
          <$> o .:? "uuid"
          <*> o .:? "health"
          <*> o .:? "status"
          <*> parseOrDefault (o .:? "primaries")
          <*> parseOrDefault (o .:? "total")

-- | Parse a metric block. 'indexStatMetricsOther' captures the full
-- original object so callers can navigate any section beyond @docs@ and
-- @store@ without waiting for a typed model.
instance FromJSON IndexStatMetrics where
  parseJSON = withObject "IndexStatMetrics" parse
    where
      parse o =
        IndexStatMetrics
          <$> o .:? "docs"
          <*> o .:? "store"
          <*> pure (Object o)

instance FromJSON IndexStatDocs where
  parseJSON = withObject "IndexStatDocs" parse
    where
      parse o =
        IndexStatDocs
          <$> o .:? "count" .!= 0
          <*> o .:? "deleted" .!= 0

instance FromJSON IndexStatStore where
  parseJSON = withObject "IndexStatStore" parse
    where
      parse o = IndexStatStore <$> o .:? "size_in_bytes" .!= 0

-- | Parse the @indices@ map of an 'IndexStats' response. The keys are
-- index names echoed back by the server; they are parsed through
-- 'IndexName'\'s 'FromJSON' instance (i.e. 'mkIndexNameSystem', the
-- lenient validator that accepts hidden indices like @.kibana@), matching
-- the behaviour of 'IndexInfo' and 'FieldMappingResponse'. Truly invalid
-- names still fail the parse, which is the desired behaviour.
parseIndicesMap :: Value -> Parser (M.Map IndexName IndexStatEntry)
parseIndicesMap = withObject "IndexStats.indices" parse
  where
    parse o = M.fromList <$> traverse parseEntry (X.toList o)
    parseEntry (k, v) = do
      ixn <- parseJSON (toJSON k)
      entry <- parseJSON v
      pure (ixn, entry)

-- | Parse an optional @primaries@\/@total@ metric block. Missing or null
-- yields an empty 'IndexStatMetrics' — the fields are documented but not
-- guaranteed for every index state (e.g. closed indices).
parseOrDefault :: Parser (Maybe Value) -> Parser IndexStatMetrics
parseOrDefault p = do
  mv <- p
  case mv of
    Just v@(Object _) -> parseJSON v
    _ -> pure (IndexStatMetrics Nothing Nothing emptyObject)

-- * Index Recovery

--
-- Response shape for @GET \/\<index\>\/_recovery@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-recovery.html>).
--
-- The endpoint reports ongoing and completed shard recoveries (e.g. after
-- snapshot restore, replica allocation, or peer recovery on node restart).
-- The body is keyed by index name; each index carries a @shards@ array with
-- one entry per recovering shard.
--
-- Following the 'IndexStatMetrics' philosophy, the universally useful
-- fields are typed (@id@, @type@, @stage@, @primary@, the @start@/@stop@/
-- @total@ timestamps and the @index.files@ progress block) while the
-- @source@, @target@ and the rest of the @index@ sub-object are preserved
-- verbatim so callers can navigate them with aeson while later beads
-- promote individual sections to typed records.

-- | Top-level envelope of the @GET \/\<index\>\/_recovery@ response. The
-- keys are index names echoed back by the server (parsed through
-- 'IndexName'\'s 'FromJSON' instance, the lenient validator that accepts
-- hidden indices like @.kibana@, matching 'IndexStats').
newtype IndexRecovery = IndexRecovery
  { indexRecoveryIndices :: M.Map IndexName [ShardRecovery]
  }
  deriving stock (Eq, Show)

indexRecoveryIndicesLens :: Lens' IndexRecovery (M.Map IndexName [ShardRecovery])
indexRecoveryIndicesLens =
  lens indexRecoveryIndices (\x y -> x {indexRecoveryIndices = y})

-- | A single shard recovery entry. The @id@ is the shard number; @type@
-- reports the source of the recovery (@SNAPSHOT@, @REPLICA@,
-- @EXISTING_STORE@, @EMPTY_STORE@ or @PEER_RECOVERY@); @stage@ reports
-- the current phase (@INITIALIZING@, @INDEX@, @FINALIZE@ or @DONE@).
data ShardRecovery = ShardRecovery
  { shardRecoveryId :: Int,
    shardRecoveryType :: Maybe Text,
    shardRecoveryStage :: Maybe Text,
    shardRecoveryPrimary :: Bool,
    shardRecoveryStartTimeMillis :: Maybe Int,
    shardRecoveryStopTimeMillis :: Maybe Int,
    shardRecoveryTotalTimeMillis :: Maybe Int,
    shardRecoverySource :: Maybe Value,
    shardRecoveryTarget :: Maybe Value,
    shardRecoveryIndex :: Maybe ShardRecoveryIndex,
    shardRecoveryOther :: Value
  }
  deriving stock (Eq, Show)

shardRecoveryIdLens :: Lens' ShardRecovery Int
shardRecoveryIdLens = lens shardRecoveryId (\x y -> x {shardRecoveryId = y})

shardRecoveryTypeLens :: Lens' ShardRecovery (Maybe Text)
shardRecoveryTypeLens =
  lens shardRecoveryType (\x y -> x {shardRecoveryType = y})

shardRecoveryStageLens :: Lens' ShardRecovery (Maybe Text)
shardRecoveryStageLens =
  lens shardRecoveryStage (\x y -> x {shardRecoveryStage = y})

shardRecoveryPrimaryLens :: Lens' ShardRecovery Bool
shardRecoveryPrimaryLens =
  lens shardRecoveryPrimary (\x y -> x {shardRecoveryPrimary = y})

shardRecoveryStartTimeMillisLens :: Lens' ShardRecovery (Maybe Int)
shardRecoveryStartTimeMillisLens =
  lens shardRecoveryStartTimeMillis (\x y -> x {shardRecoveryStartTimeMillis = y})

shardRecoveryStopTimeMillisLens :: Lens' ShardRecovery (Maybe Int)
shardRecoveryStopTimeMillisLens =
  lens shardRecoveryStopTimeMillis (\x y -> x {shardRecoveryStopTimeMillis = y})

shardRecoveryTotalTimeMillisLens :: Lens' ShardRecovery (Maybe Int)
shardRecoveryTotalTimeMillisLens =
  lens shardRecoveryTotalTimeMillis (\x y -> x {shardRecoveryTotalTimeMillis = y})

shardRecoverySourceLens :: Lens' ShardRecovery (Maybe Value)
shardRecoverySourceLens =
  lens shardRecoverySource (\x y -> x {shardRecoverySource = y})

shardRecoveryTargetLens :: Lens' ShardRecovery (Maybe Value)
shardRecoveryTargetLens =
  lens shardRecoveryTarget (\x y -> x {shardRecoveryTarget = y})

shardRecoveryIndexLens :: Lens' ShardRecovery (Maybe ShardRecoveryIndex)
shardRecoveryIndexLens =
  lens shardRecoveryIndex (\x y -> x {shardRecoveryIndex = y})

shardRecoveryOtherLens :: Lens' ShardRecovery Value
shardRecoveryOtherLens =
  lens shardRecoveryOther (\x y -> x {shardRecoveryOther = y})

-- | The @index@ sub-block of a shard recovery. The @files@ progress
-- object — the most useful summary of a recovery's progress — is typed;
-- everything else in the @index@ sub-object (size, total_time,
-- source_throttle_time, target_throttle_time, translog, verify_index,
-- ...) is preserved verbatim in 'shardRecoveryIndexOther' so callers can
-- navigate it with aeson while later beads promote individual sections to
-- typed records.
data ShardRecoveryIndex = ShardRecoveryIndex
  { shardRecoveryIndexFiles :: Maybe ShardRecoveryFiles,
    shardRecoveryIndexOther :: Value
  }
  deriving stock (Eq, Show)

shardRecoveryIndexFilesLens :: Lens' ShardRecoveryIndex (Maybe ShardRecoveryFiles)
shardRecoveryIndexFilesLens =
  lens shardRecoveryIndexFiles (\x y -> x {shardRecoveryIndexFiles = y})

shardRecoveryIndexOtherLens :: Lens' ShardRecoveryIndex Value
shardRecoveryIndexOtherLens =
  lens shardRecoveryIndexOther (\x y -> x {shardRecoveryIndexOther = y})

-- | The @files@ progress object: counts and a server-rendered percentage
-- string such as @"100.0%"@.
data ShardRecoveryFiles = ShardRecoveryFiles
  { shardRecoveryFilesTotal :: Maybe Word64,
    shardRecoveryFilesReused :: Maybe Word64,
    shardRecoveryFilesRecovered :: Maybe Word64,
    shardRecoveryFilesPercent :: Maybe Text
  }
  deriving stock (Eq, Show)

shardRecoveryFilesTotalLens :: Lens' ShardRecoveryFiles (Maybe Word64)
shardRecoveryFilesTotalLens =
  lens shardRecoveryFilesTotal (\x y -> x {shardRecoveryFilesTotal = y})

shardRecoveryFilesReusedLens :: Lens' ShardRecoveryFiles (Maybe Word64)
shardRecoveryFilesReusedLens =
  lens shardRecoveryFilesReused (\x y -> x {shardRecoveryFilesReused = y})

shardRecoveryFilesRecoveredLens :: Lens' ShardRecoveryFiles (Maybe Word64)
shardRecoveryFilesRecoveredLens =
  lens shardRecoveryFilesRecovered (\x y -> x {shardRecoveryFilesRecovered = y})

shardRecoveryFilesPercentLens :: Lens' ShardRecoveryFiles (Maybe Text)
shardRecoveryFilesPercentLens =
  lens shardRecoveryFilesPercent (\x y -> x {shardRecoveryFilesPercent = y})

instance FromJSON IndexRecovery where
  parseJSON = withObject "IndexRecovery" $ \o ->
    IndexRecovery <$> parseRecoveryIndicesMap (Object o)

-- | Parse the top-level index-keyed map of a recovery response. The keys
-- are index names echoed back by the server; they are parsed through
-- 'IndexName'\'s 'FromJSON' instance (i.e. 'mkIndexNameSystem', the
-- lenient validator that accepts hidden indices like @.kibana@), matching
-- the behaviour of 'IndexStats' and 'FieldMappingResponse'. Truly invalid
-- names still fail the parse, which is the desired behaviour.
parseRecoveryIndicesMap :: Value -> Parser (M.Map IndexName [ShardRecovery])
parseRecoveryIndicesMap = withObject "IndexRecovery.indices" parse
  where
    parse o = M.fromList <$> traverse parseEntry (X.toList o)
    parseEntry (k, v) = do
      ixn <- parseJSON (toJSON k)
      shards <- withObject "IndexRecovery.shards" (.: "shards") v
      parseJSON shards >>= \recoveries -> pure (ixn, recoveries)

instance FromJSON ShardRecovery where
  parseJSON = withObject "ShardRecovery" parse
    where
      parse o =
        ShardRecovery
          <$> o .:? "id" .!= 0
          <*> o .:? "type"
          <*> o .:? "stage"
          <*> o .:? "primary" .!= False
          <*> o .:? "start_time_in_millis"
          <*> o .:? "stop_time_in_millis"
          <*> o .:? "total_time_in_millis"
          <*> o .:? "source"
          <*> o .:? "target"
          <*> o .:? "index"
          <*> pure (Object o)

instance FromJSON ShardRecoveryIndex where
  parseJSON = withObject "ShardRecoveryIndex" parse
    where
      parse o =
        ShardRecoveryIndex
          <$> o .:? "files"
          <*> pure (Object o)

instance FromJSON ShardRecoveryFiles where
  parseJSON = withObject "ShardRecoveryFiles" parse
    where
      parse o =
        ShardRecoveryFiles
          <$> o .:? "total"
          <*> o .:? "reused"
          <*> o .:? "recovered"
          <*> o .:? "percent"

-- * Index Segments

--
-- Response shape for @GET /{index}/_segments@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-segments.html>
-- and
-- <https://docs.opensearch.org/latest/api-reference/index-apis/segments/>).
--
-- The endpoint exposes low-level Lucene segment information for every
-- shard copy (primary + replicas) of the requested index. The response
-- is a @indices@ map keyed by index name; each index's @shards@ map is
-- keyed by shard number (a string like @"0"@) whose value is an /array/
-- of shard entries — ES lists the primary and each replica under the
-- same shard number.
--
-- The types below cover every field documented on ES 7.17. Fields
-- introduced by later versions (@segment_sort@, @vector_dimension@,
-- @rank_positions@, @lucene_version@, @tier_size_in_bytes@, ...) are
-- preserved verbatim in 'segmentOther' so the parser works on every
-- backend without losing information, mirroring the strategy used by
-- 'IndexStats' and 'ShardRecovery'.

-- | Top-level envelope of the @GET /{index}/_segments@ response. The
-- outer map is keyed by index name (parsed through 'IndexName'\'s
-- 'FromJSON' instance, the lenient validator that accepts hidden
-- indices like @.kibana@, matching 'IndexStats' and 'IndexRecovery').
-- The inner map is keyed by shard number as a string.
data IndexSegments = IndexSegments
  { indexSegmentsShards :: ShardResult,
    indexSegmentsIndices :: M.Map IndexName (M.Map Text [IndexSegmentsShard])
  }
  deriving stock (Eq, Show)

indexSegmentsShardsLens :: Lens' IndexSegments ShardResult
indexSegmentsShardsLens =
  lens indexSegmentsShards (\x y -> x {indexSegmentsShards = y})

indexSegmentsIndicesLens ::
  Lens' IndexSegments (M.Map IndexName (M.Map Text [IndexSegmentsShard]))
indexSegmentsIndicesLens =
  lens indexSegmentsIndices (\x y -> x {indexSegmentsIndices = y})

-- | A single shard copy's segments report. ES lists the primary and
-- every replica under the same shard number, so each shard number
-- maps to a list of these.
data IndexSegmentsShard = IndexSegmentsShard
  { indexSegmentsShardRouting :: SegmentRouting,
    indexSegmentsShardNumCommitted :: Int,
    indexSegmentsShardNumSearch :: Int,
    indexSegmentsShardSegments :: M.Map Text SegmentInfo
  }
  deriving stock (Eq, Show)

indexSegmentsShardRoutingLens :: Lens' IndexSegmentsShard SegmentRouting
indexSegmentsShardRoutingLens =
  lens indexSegmentsShardRouting (\x y -> x {indexSegmentsShardRouting = y})

indexSegmentsShardNumCommittedLens :: Lens' IndexSegmentsShard Int
indexSegmentsShardNumCommittedLens =
  lens indexSegmentsShardNumCommitted (\x y -> x {indexSegmentsShardNumCommitted = y})

indexSegmentsShardNumSearchLens :: Lens' IndexSegmentsShard Int
indexSegmentsShardNumSearchLens =
  lens indexSegmentsShardNumSearch (\x y -> x {indexSegmentsShardNumSearch = y})

indexSegmentsShardSegmentsLens ::
  Lens' IndexSegmentsShard (M.Map Text SegmentInfo)
indexSegmentsShardSegmentsLens =
  lens indexSegmentsShardSegments (\x y -> x {indexSegmentsShardSegments = y})

-- | The @routing@ sub-object of a shard entry, describing where the
-- shard copy is currently allocated.
data SegmentRouting = SegmentRouting
  { segmentRoutingState :: Maybe Text,
    segmentRoutingPrimary :: Bool,
    segmentRoutingNode :: Maybe Text,
    segmentRoutingRelocatingNode :: Maybe Text
  }
  deriving stock (Eq, Show)

segmentRoutingStateLens :: Lens' SegmentRouting (Maybe Text)
segmentRoutingStateLens =
  lens segmentRoutingState (\x y -> x {segmentRoutingState = y})

segmentRoutingPrimaryLens :: Lens' SegmentRouting Bool
segmentRoutingPrimaryLens =
  lens segmentRoutingPrimary (\x y -> x {segmentRoutingPrimary = y})

segmentRoutingNodeLens :: Lens' SegmentRouting (Maybe Text)
segmentRoutingNodeLens =
  lens segmentRoutingNode (\x y -> x {segmentRoutingNode = y})

segmentRoutingRelocatingNodeLens :: Lens' SegmentRouting (Maybe Text)
segmentRoutingRelocatingNodeLens =
  lens segmentRoutingRelocatingNode (\x y -> x {segmentRoutingRelocatingNode = y})

-- | A single Lucene segment. The segment id (e.g. @"_0"@) is the key
-- in 'indexSegmentsShardSegments', not a field of the segment itself.
--
-- The typed fields are those documented on ES 7.17; later versions
-- add @segment_sort@, @vector_dimension@, @rank_positions@,
-- @lucene_version@, @tier_size_in_bytes@ and others. Those are
-- preserved verbatim in 'segmentOther' (as the original object minus
-- the promoted keys) so callers can navigate them with aeson while
-- later beads promote individual sections to typed fields.
data SegmentInfo = SegmentInfo
  { segmentGeneration :: Int,
    segmentNumDocs :: Int,
    segmentDeletedDocs :: Int,
    segmentSizeInBytes :: Int,
    segmentMemoryInBytes :: Maybe Int,
    segmentCommitted :: Bool,
    segmentSearch :: Bool,
    segmentVersion :: Maybe Text,
    segmentCompound :: Maybe Bool,
    segmentAttributes :: Maybe (M.Map Text Text),
    segmentOther :: Maybe Value
  }
  deriving stock (Eq, Show)

segmentGenerationLens :: Lens' SegmentInfo Int
segmentGenerationLens =
  lens segmentGeneration (\x y -> x {segmentGeneration = y})

segmentNumDocsLens :: Lens' SegmentInfo Int
segmentNumDocsLens =
  lens segmentNumDocs (\x y -> x {segmentNumDocs = y})

segmentDeletedDocsLens :: Lens' SegmentInfo Int
segmentDeletedDocsLens =
  lens segmentDeletedDocs (\x y -> x {segmentDeletedDocs = y})

segmentSizeInBytesLens :: Lens' SegmentInfo Int
segmentSizeInBytesLens =
  lens segmentSizeInBytes (\x y -> x {segmentSizeInBytes = y})

segmentMemoryInBytesLens :: Lens' SegmentInfo (Maybe Int)
segmentMemoryInBytesLens =
  lens segmentMemoryInBytes (\x y -> x {segmentMemoryInBytes = y})

segmentCommittedLens :: Lens' SegmentInfo Bool
segmentCommittedLens =
  lens segmentCommitted (\x y -> x {segmentCommitted = y})

segmentSearchLens :: Lens' SegmentInfo Bool
segmentSearchLens =
  lens segmentSearch (\x y -> x {segmentSearch = y})

segmentVersionLens :: Lens' SegmentInfo (Maybe Text)
segmentVersionLens =
  lens segmentVersion (\x y -> x {segmentVersion = y})

segmentCompoundLens :: Lens' SegmentInfo (Maybe Bool)
segmentCompoundLens =
  lens segmentCompound (\x y -> x {segmentCompound = y})

segmentAttributesLens :: Lens' SegmentInfo (Maybe (M.Map Text Text))
segmentAttributesLens =
  lens segmentAttributes (\x y -> x {segmentAttributes = y})

segmentOtherLens :: Lens' SegmentInfo (Maybe Value)
segmentOtherLens =
  lens segmentOther (\x y -> x {segmentOther = y})

instance FromJSON IndexSegments where
  parseJSON = withObject "IndexSegments" $ \o -> do
    -- _shards is documented by every backend but is omitted by some
    -- OpenSearch builds on single-index stats; we mirror the defensive
    -- parse used by IndexStats rather than fail the whole decode.
    shards <- o .:? "_shards" .!= defaultShardResult
    indicesVal <- o .:? "indices" .!= Object mempty
    indices <- parseSegmentsIndicesMap indicesVal
    pure $ IndexSegments shards indices

-- | Parse the @indices@ sub-object of a segments response. The keys are
-- index names echoed back by the server; they are parsed through
-- 'IndexName'\'s 'FromJSON' instance (the lenient validator that
-- accepts hidden indices like @.kibana@), matching 'IndexStats' and
-- 'IndexRecovery'.
parseSegmentsIndicesMap ::
  Value ->
  Parser (M.Map IndexName (M.Map Text [IndexSegmentsShard]))
parseSegmentsIndicesMap = withObject "IndexSegments.indices" parse
  where
    parse o = M.fromList <$> traverse parseEntry (X.toList o)
    parseEntry (k, v) = do
      ixn <- parseJSON (toJSON k)
      shards <-
        withObject "IndexSegments.shards" (.: "shards") v
      inner <- parseShardsMap shards
      pure (ixn, inner)

-- | Parse the shard-number-keyed map. The shard number is kept as
-- 'Text' because ES documents it as a string and uses non-numeric
-- suffixes for relocating copies in some responses.
parseShardsMap ::
  Value ->
  Parser (M.Map Text [IndexSegmentsShard])
parseShardsMap = withObject "IndexSegments.shards map" parse
  where
    parse o = M.fromList <$> traverse parseEntry (X.toList o)
    parseEntry (k, v) = do
      entries <- parseJSON v
      pure (toText k, entries)

instance FromJSON IndexSegmentsShard where
  parseJSON = withObject "IndexSegmentsShard" parse
    where
      parse o =
        IndexSegmentsShard
          <$> o .: "routing"
          <*> o .:? "num_committed_segments" .!= 0
          <*> o .:? "num_search_segments" .!= 0
          <*> o .:? "segments" .!= mempty

instance FromJSON SegmentRouting where
  parseJSON = withObject "SegmentRouting" parse
    where
      parse o =
        SegmentRouting
          <$> o .:? "state"
          <*> o .:? "primary" .!= False
          <*> o .:? "node"
          <*> o .:? "relocating_node"

instance FromJSON SegmentInfo where
  parseJSON = withObject "SegmentInfo" parse
    where
      knownKeys =
        [ "generation",
          "num_docs",
          "deleted_docs",
          "size_in_bytes",
          "memory_in_bytes",
          "committed",
          "search",
          "version",
          "compound",
          "attributes"
        ]
      parse o = do
        generation <- o .:? "generation" .!= 0
        numDocs <- o .:? "num_docs" .!= 0
        deletedDocs <- o .:? "deleted_docs" .!= 0
        sizeInBytes <- o .:? "size_in_bytes" .!= 0
        memoryInBytes <- o .:? "memory_in_bytes"
        committed <- o .:? "committed" .!= False
        search <- o .:? "search" .!= False
        version <- o .:? "version"
        compound <- o .:? "compound"
        attributes <- o .:? "attributes"
        -- Anything outside the promoted keys is preserved verbatim so
        -- ES-8+/9+ fields (segment_sort, vector_dimension, rank_positions,
        -- lucene_version, tier_size_in_bytes, ...) survive round-trip.
        let other =
              case X.filterWithKey (\k _ -> toText k `notElem` knownKeys) o of
                km | X.null km -> Nothing
                km -> Just (Object km)
        pure $
          SegmentInfo
            generation
            numDocs
            deletedDocs
            sizeInBytes
            memoryInBytes
            committed
            search
            version
            compound
            attributes
            other

-- * Shard Stores

--
-- Response and option shapes for @GET /{index}/_shard_stores@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-shards-stores.html>
-- and
-- <https://docs.opensearch.org/latest/api-reference/index-apis/shard-stores/>).
--
-- The endpoint returns the store information for every shard copy of
-- the requested index (or every index when no target is supplied),
-- describing where each copy lives (node id + node metadata), its
-- allocation id and its allocation state
-- ('ShardStoreAllocationPrimary' \/ 'ShardStoreAllocationReplica' \/
-- 'ShardStoreAllocationUnavailable'). The wire shape is identical
-- between ES and OpenSearch; ES additionally emits richer per-node
-- fields (@external_id@, @roles@, @version@, @min_index_version@,
-- @max_index_version@) which are typed here, with anything else
-- preserved verbatim in 'shardStoreNodeOther' (mirroring 'segmentOther').

-- | Top-level envelope of the @GET /{index}/_shard_stores@ response.
-- The outer map is keyed by index name (parsed through 'IndexName'\'s
-- 'FromJSON' instance, the lenient validator that accepts hidden
-- indices like @.kibana@, matching 'IndexSegments' and 'IndexRecovery').
-- The inner map is keyed by shard number as a string (kept as 'Text'
-- because ES documents it as a string and uses non-numeric suffixes
-- for relocating copies in some responses).
data ShardStores = ShardStores
  { shardStoresShards :: ShardResult,
    shardStoresIndices :: M.Map IndexName (M.Map Text ShardStoresShard)
  }
  deriving stock (Eq, Show)

shardStoresShardsLens :: Lens' ShardStores ShardResult
shardStoresShardsLens =
  lens shardStoresShards (\x y -> x {shardStoresShards = y})

shardStoresIndicesLens ::
  Lens' ShardStores (M.Map IndexName (M.Map Text ShardStoresShard))
shardStoresIndicesLens =
  lens shardStoresIndices (\x y -> x {shardStoresIndices = y})

-- | Per-shard wrapper inside a 'ShardStores' response. ES reports
-- every copy of a shard (primary and each replica) under the same
-- shard number, collected in 'shardStoresShardStores'. A shard with
-- no assigned copy stores emits an empty list.
data ShardStoresShard = ShardStoresShard
  { shardStoresShardStores :: [ShardStore]
  }
  deriving stock (Eq, Show)

shardStoresShardStoresLens :: Lens' ShardStoresShard [ShardStore]
shardStoresShardStoresLens =
  lens shardStoresShardStores (\x y -> x {shardStoresShardStores = y})

-- | A single store copy. The server emits a dynamic per-node key (the
-- node id) alongside the known sibling fields ('shardStoreAllocationId',
-- 'shardStoreAllocation', 'shardStoreStoreException'); the parser peels
-- off the known keys and treats the single remaining 'Object'-valued key
-- as @(node_id, 'ShardStoreNode')@. Any other non-known entry (typically
-- a future scalar sibling field) is preserved verbatim in
-- 'shardStoreOther', mirroring 'segmentOther' and 'shardStoreNodeOther'.
data ShardStore = ShardStore
  { shardStoreAllocationId :: Maybe Text,
    shardStoreAllocation :: Maybe ShardStoreAllocation,
    shardStoreNode :: Maybe (Text, ShardStoreNode),
    shardStoreStoreException :: Maybe ShardStoreException,
    shardStoreOther :: Maybe Value
  }
  deriving stock (Eq, Show)

shardStoreAllocationIdLens :: Lens' ShardStore (Maybe Text)
shardStoreAllocationIdLens =
  lens shardStoreAllocationId (\x y -> x {shardStoreAllocationId = y})

shardStoreAllocationLens :: Lens' ShardStore (Maybe ShardStoreAllocation)
shardStoreAllocationLens =
  lens shardStoreAllocation (\x y -> x {shardStoreAllocation = y})

shardStoreNodeLens :: Lens' ShardStore (Maybe (Text, ShardStoreNode))
shardStoreNodeLens =
  lens shardStoreNode (\x y -> x {shardStoreNode = y})

shardStoreStoreExceptionLens :: Lens' ShardStore (Maybe ShardStoreException)
shardStoreStoreExceptionLens =
  lens shardStoreStoreException (\x y -> x {shardStoreStoreException = y})

shardStoreOtherLens :: Lens' ShardStore (Maybe Value)
shardStoreOtherLens =
  lens shardStoreOther (\x y -> x {shardStoreOther = y})

-- | Per-node metadata attached to each store copy. ES emits a richer
-- set of fields than OpenSearch (which only documents @name@,
-- @ephemeral_id@, @transport_address@ and @attributes@); the typed
-- subset below is the union of both, with anything else preserved
-- verbatim in 'shardStoreNodeOther' (mirroring 'segmentOther').
data ShardStoreNode = ShardStoreNode
  { shardStoreNodeName :: Maybe Text,
    shardStoreNodeEphemeralId :: Maybe Text,
    shardStoreNodeTransportAddress :: Maybe Text,
    shardStoreNodeExternalId :: Maybe Text,
    shardStoreNodeAttributes :: Maybe (M.Map Text Text),
    shardStoreNodeRoles :: Maybe [Text],
    shardStoreNodeVersion :: Maybe Text,
    shardStoreNodeMinIndexVersion :: Maybe Int,
    shardStoreNodeMaxIndexVersion :: Maybe Int,
    shardStoreNodeOther :: Maybe Value
  }
  deriving stock (Eq, Show)

shardStoreNodeNameLens :: Lens' ShardStoreNode (Maybe Text)
shardStoreNodeNameLens =
  lens shardStoreNodeName (\x y -> x {shardStoreNodeName = y})

shardStoreNodeEphemeralIdLens :: Lens' ShardStoreNode (Maybe Text)
shardStoreNodeEphemeralIdLens =
  lens shardStoreNodeEphemeralId (\x y -> x {shardStoreNodeEphemeralId = y})

shardStoreNodeTransportAddressLens :: Lens' ShardStoreNode (Maybe Text)
shardStoreNodeTransportAddressLens =
  lens shardStoreNodeTransportAddress (\x y -> x {shardStoreNodeTransportAddress = y})

shardStoreNodeExternalIdLens :: Lens' ShardStoreNode (Maybe Text)
shardStoreNodeExternalIdLens =
  lens shardStoreNodeExternalId (\x y -> x {shardStoreNodeExternalId = y})

shardStoreNodeAttributesLens :: Lens' ShardStoreNode (Maybe (M.Map Text Text))
shardStoreNodeAttributesLens =
  lens shardStoreNodeAttributes (\x y -> x {shardStoreNodeAttributes = y})

shardStoreNodeRolesLens :: Lens' ShardStoreNode (Maybe [Text])
shardStoreNodeRolesLens =
  lens shardStoreNodeRoles (\x y -> x {shardStoreNodeRoles = y})

shardStoreNodeVersionLens :: Lens' ShardStoreNode (Maybe Text)
shardStoreNodeVersionLens =
  lens shardStoreNodeVersion (\x y -> x {shardStoreNodeVersion = y})

shardStoreNodeMinIndexVersionLens :: Lens' ShardStoreNode (Maybe Int)
shardStoreNodeMinIndexVersionLens =
  lens shardStoreNodeMinIndexVersion (\x y -> x {shardStoreNodeMinIndexVersion = y})

shardStoreNodeMaxIndexVersionLens :: Lens' ShardStoreNode (Maybe Int)
shardStoreNodeMaxIndexVersionLens =
  lens shardStoreNodeMaxIndexVersion (\x y -> x {shardStoreNodeMaxIndexVersion = y})

shardStoreNodeOtherLens :: Lens' ShardStoreNode (Maybe Value)
shardStoreNodeOtherLens =
  lens shardStoreNodeOther (\x y -> x {shardStoreNodeOther = y})

-- | The per-copy @allocation@ enum. Wire values are lowercase strings.
-- ES recognises three values; OpenSearch documents only
-- 'ShardStoreAllocationPrimary' and 'ShardStoreAllocationReplica'. The
-- 'ShardStoreAllocationOther' constructor preserves any future /
-- engine-specific value verbatim.
data ShardStoreAllocation
  = ShardStoreAllocationPrimary
  | ShardStoreAllocationReplica
  | ShardStoreAllocationUnavailable
  | ShardStoreAllocationOther Text
  deriving stock (Eq, Show)

-- | The optional @store_exception@ sub-object, emitted when a store
-- could not be read. OpenSearch documents @type@ and @reason@; ES
-- emits the same pair (and occasionally additional fields, preserved
-- in 'shardStoreExceptionOther').
data ShardStoreException = ShardStoreException
  { shardStoreExceptionType :: Maybe Text,
    shardStoreExceptionReason :: Maybe Text,
    shardStoreExceptionOther :: Maybe Value
  }
  deriving stock (Eq, Show)

shardStoreExceptionTypeLens :: Lens' ShardStoreException (Maybe Text)
shardStoreExceptionTypeLens =
  lens shardStoreExceptionType (\x y -> x {shardStoreExceptionType = y})

shardStoreExceptionReasonLens :: Lens' ShardStoreException (Maybe Text)
shardStoreExceptionReasonLens =
  lens shardStoreExceptionReason (\x y -> x {shardStoreExceptionReason = y})

shardStoreExceptionOtherLens :: Lens' ShardStoreException (Maybe Value)
shardStoreExceptionOtherLens =
  lens shardStoreExceptionOther (\x y -> x {shardStoreExceptionOther = y})

instance FromJSON ShardStores where
  parseJSON = withObject "ShardStores" $ \o -> do
    -- _shards is documented by every backend but is omitted by some
    -- OpenSearch builds on single-index responses; we mirror the
    -- defensive parse used by IndexSegments / IndexStats.
    shards <- o .:? "_shards" .!= defaultShardResult
    indicesVal <- o .:? "indices" .!= Object mempty
    indices <- parseShardStoresIndicesMap indicesVal
    pure $ ShardStores shards indices

-- | Parse the @indices@ sub-object of a shard stores response. The
-- keys are index names echoed back by the server; they are parsed
-- through 'IndexName'\'s 'FromJSON' instance (the lenient validator
-- that accepts hidden indices like @.kibana@), matching 'IndexStats'
-- and 'IndexRecovery'.
parseShardStoresIndicesMap ::
  Value ->
  Parser (M.Map IndexName (M.Map Text ShardStoresShard))
parseShardStoresIndicesMap = withObject "ShardStores.indices" parse
  where
    parse o = M.fromList <$> traverse parseEntry (X.toList o)
    parseEntry (k, v) = do
      ixn <- parseJSON (toJSON k)
      shards <- withObject "ShardStores.shards" (.: "shards") v
      inner <- parseShardStoresShardsMap shards
      pure (ixn, inner)

-- | Parse the shard-number-keyed map. The shard number is kept as
-- 'Text' because ES documents it as a string and uses non-numeric
-- suffixes for relocating copies in some responses.
parseShardStoresShardsMap ::
  Value ->
  Parser (M.Map Text ShardStoresShard)
parseShardStoresShardsMap = withObject "ShardStores.shards map" parse
  where
    parse o = M.fromList <$> traverse parseEntry (X.toList o)
    parseEntry (k, v) = do
      entry <- parseJSON v
      pure (toText k, entry)

instance FromJSON ShardStoresShard where
  parseJSON = withObject "ShardStoresShard" parse
    where
      parse o = ShardStoresShard <$> o .:? "stores" .!= []

instance FromJSON ShardStore where
  parseJSON = withObject "ShardStore" parse
    where
      knownKeys = ["allocation_id", "allocation", "store_exception"]
      parse o = do
        allocationId <- o .:? "allocation_id"
        allocation <- o .:? "allocation"
        storeException <- o .:? "store_exception"
        -- The node copy is the single 'Object'-valued dynamic key (its
        -- value is always the node metadata object, while
        -- @allocation_id@\/@allocation@ are scalars and
        -- @store_exception@ is already in @knownKeys@). Any other
        -- non-known entry (typically a future scalar sibling field) is
        -- preserved verbatim in 'shardStoreOther' so a future ES\/OS
        -- addition does not break the parser.
        let nonKnown =
              X.filterWithKey (\k _ -> toText k `notElem` knownKeys) o
            partitionEntry (k, v) = case v of
              Object _ -> Left (k, v)
              _ -> Right (k, v)
            partitioned = foldr step ([], []) (map partitionEntry (X.toList nonKnown))
            step (Left x) (os, ss) = (x : os, ss)
            step (Right x) (os, ss) = (os, x : ss)
            (objectEntries, scalarEntries) = partitioned
        node <- case objectEntries of
          [] -> pure Nothing
          [(k, v)] -> Just . (toText k,) <$> parseJSON v
          _ ->
            fail $
              "ShardStore: expected 0 or 1 node entry, got "
                <> show (length objectEntries)
        let other =
              case scalarEntries of
                [] -> Nothing
                _ -> Just (Object (X.fromList scalarEntries))
        pure $ ShardStore allocationId allocation node storeException other

instance ToJSON ShardStoreAllocation where
  toJSON ShardStoreAllocationPrimary = String "primary"
  toJSON ShardStoreAllocationReplica = String "replica"
  toJSON ShardStoreAllocationUnavailable = String "unavailable"
  toJSON (ShardStoreAllocationOther t) = String t

instance FromJSON ShardStoreAllocation where
  parseJSON (String "primary") = pure ShardStoreAllocationPrimary
  parseJSON (String "replica") = pure ShardStoreAllocationReplica
  parseJSON (String "unavailable") = pure ShardStoreAllocationUnavailable
  parseJSON (String other) = pure $ ShardStoreAllocationOther other
  parseJSON other = typeMismatch "ShardStoreAllocation" other

instance FromJSON ShardStoreNode where
  parseJSON = withObject "ShardStoreNode" parse
    where
      knownKeys =
        [ "name",
          "ephemeral_id",
          "transport_address",
          "external_id",
          "attributes",
          "roles",
          "version",
          "min_index_version",
          "max_index_version"
        ]
      parse o = do
        name <- o .:? "name"
        ephemeralId <- o .:? "ephemeral_id"
        transportAddress <- o .:? "transport_address"
        externalId <- o .:? "external_id"
        attributes <- o .:? "attributes"
        roles <- o .:? "roles"
        version <- o .:? "version"
        minIndexVersion <- o .:? "min_index_version"
        maxIndexVersion <- o .:? "max_index_version"
        let other =
              case X.filterWithKey (\k _ -> toText k `notElem` knownKeys) o of
                km | X.null km -> Nothing
                km -> Just (Object km)
        pure $
          ShardStoreNode
            name
            ephemeralId
            transportAddress
            externalId
            attributes
            roles
            version
            minIndexVersion
            maxIndexVersion
            other

instance FromJSON ShardStoreException where
  parseJSON = withObject "ShardStoreException" parse
    where
      knownKeys = ["type", "reason"]
      parse o = do
        ty <- o .:? "type"
        reason <- o .:? "reason"
        let other =
              case X.filterWithKey (\k _ -> toText k `notElem` knownKeys) o of
                km | X.null km -> Nothing
                km -> Just (Object km)
        pure $ ShardStoreException ty reason other

-- * Shard Stores options

-- | The @status@ URI parameter accepted by @GET /{index}/_shard_stores@.
-- Filters the returned shard stores by cluster health of the shard
-- copy. Wire values are lowercase strings. The server-side default is
-- @yellow,red@ (i.e. only shards that are unassigned or have one or
-- more unassigned replica shards) — see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-shards-stores.html#indices-shard-stores-path-params>.
data ShardStoresStatus
  = ShardStoresStatusGreen
  | ShardStoresStatusYellow
  | ShardStoresStatusRed
  | ShardStoresStatusAll
  deriving stock (Eq, Show)

-- | Wire rendering of a single 'ShardStoresStatus' value. Used by both
-- 'ToJSON' and 'shardStoresOptionsParams' so there is a single source
-- of truth for the string.
shardStoresStatusText :: ShardStoresStatus -> Text
shardStoresStatusText ShardStoresStatusGreen = "green"
shardStoresStatusText ShardStoresStatusYellow = "yellow"
shardStoresStatusText ShardStoresStatusRed = "red"
shardStoresStatusText ShardStoresStatusAll = "all"

instance ToJSON ShardStoresStatus where
  toJSON = String . shardStoresStatusText

instance FromJSON ShardStoresStatus where
  parseJSON (String "green") = pure ShardStoresStatusGreen
  parseJSON (String "yellow") = pure ShardStoresStatusYellow
  parseJSON (String "red") = pure ShardStoresStatusRed
  parseJSON (String "all") = pure ShardStoresStatusAll
  parseJSON other = typeMismatch "ShardStoresStatus" other

-- | URI parameters accepted by @GET /{index}/_shard_stores@. The four
-- documented parameters are modelled: @status@ (cluster-health filter,
-- comma-joined on the wire), @ignore_unavailable@, @allow_no_indices@
-- and @expand_wildcards@ (comma-joined). Every field is optional so
-- 'defaultShardStoresOptions' renders to no query string at all —
-- byte-for-byte identical to a parameterless call.
--
-- @expand_wildcards@ reuses 'ExpandWildcards' (matching
-- 'ResolveIndexOptions', 'OpenCloseIndexOptions' and friends); @status@
-- is a list because the server accepts a comma-separated combination
-- (e.g. @[ShardStoresStatusYellow, ShardStoresStatusRed]@, the
-- server-side default).
data ShardStoresOptions = ShardStoresOptions
  { ssoStatus :: Maybe (NonEmpty ShardStoresStatus),
    ssoIgnoreUnavailable :: Maybe Bool,
    ssoAllowNoIndices :: Maybe Bool,
    ssoExpandWildcards :: Maybe (NonEmpty ExpandWildcards)
  }
  deriving stock (Eq, Show)

-- | 'ShardStoresOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so @'getShardStoresWith' 'defaultShardStoresOptions'@
-- emits a request byte-for-byte identical to 'getShardStores'.
defaultShardStoresOptions :: ShardStoresOptions
defaultShardStoresOptions =
  ShardStoresOptions
    { ssoStatus = Nothing,
      ssoIgnoreUnavailable = Nothing,
      ssoAllowNoIndices = Nothing,
      ssoExpandWildcards = Nothing
    }

ssoStatusLens :: Lens' ShardStoresOptions (Maybe (NonEmpty ShardStoresStatus))
ssoStatusLens = lens ssoStatus (\x y -> x {ssoStatus = y})

ssoIgnoreUnavailableLens :: Lens' ShardStoresOptions (Maybe Bool)
ssoIgnoreUnavailableLens =
  lens ssoIgnoreUnavailable (\x y -> x {ssoIgnoreUnavailable = y})

ssoAllowNoIndicesLens :: Lens' ShardStoresOptions (Maybe Bool)
ssoAllowNoIndicesLens =
  lens ssoAllowNoIndices (\x y -> x {ssoAllowNoIndices = y})

ssoExpandWildcardsLens ::
  Lens' ShardStoresOptions (Maybe (NonEmpty ExpandWildcards))
ssoExpandWildcardsLens =
  lens ssoExpandWildcards (\x y -> x {ssoExpandWildcards = y})

-- | Render 'ShardStoresOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultShardStoresOptions' produces an empty list (and therefore no
-- query string).
shardStoresOptionsParams :: ShardStoresOptions -> [(Text, Maybe Text)]
shardStoresOptionsParams opts =
  catMaybes
    [ ("status",) . Just . renderStatus <$> ssoStatus opts,
      ("ignore_unavailable",) . Just . renderBool <$> ssoIgnoreUnavailable opts,
      ("allow_no_indices",) . Just . renderBool <$> ssoAllowNoIndices opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> ssoExpandWildcards opts
    ]
  where
    renderStatus = T.intercalate "," . map shardStoresStatusText . toList
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderBool True = "true"
    renderBool False = "false"

-- * Resolve Index

--
-- Response and option shapes for @GET /_resolve/index\/{name}@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-resolve-index-api.html>
-- and
-- <https://docs.opensearch.org/latest/api-reference/index-apis/resolve-index/>).
--
-- The endpoint resolves one or more comma-separated index patterns (or
-- literal names, aliases, or @\<cluster\>:\<name\>@ remote-cluster
-- references) into the concrete indices, aliases and data streams they
-- expand to. It is available on every supported backend (ES 7.9+,
-- OpenSearch 1.0+); the wire format modelled here is the lowest common
-- denominator, with the ES-9-only @data_stream@ and @mode@ fields on
-- each index entry kept as 'Maybe' so the same parser works on every
-- version.

-- | URI parameters accepted by @GET /_resolve/index@. Only
-- @expand_wildcards@ is documented by every backend (ES 7.17, ES 8.x,
-- ES 9.x, OpenSearch); @ignore_unavailable@ and @allow_no_indices@ are
-- documented by ES 8.x\/9.x but accepted (undocumented) by OpenSearch.
-- The deprecated ES-7.x-only @ignore_throttled@ and the ES-9.2-only
-- @mode@ parameters are not modelled here.
--
-- @expand_wildcards@ is a list because the server accepts a
-- comma-separated combination (e.g.
-- @[ExpandWildcardsOpen, ExpandWildcardsHidden]@). Note that
-- 'ExpandWildcardsHidden' must be combined with 'ExpandWildcardsOpen'
-- and\/or 'ExpandWildcardsClosed' — the server rejects a bare
-- @hidden@.
data ResolveIndexOptions = ResolveIndexOptions
  { rioExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    rioIgnoreUnavailable :: Maybe Bool,
    rioAllowNoIndices :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'ResolveIndexOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so a call made with this value is byte-identical to a
-- parameterless call.
defaultResolveIndexOptions :: ResolveIndexOptions
defaultResolveIndexOptions =
  ResolveIndexOptions
    { rioExpandWildcards = Nothing,
      rioIgnoreUnavailable = Nothing,
      rioAllowNoIndices = Nothing
    }

rioExpandWildcardsLens :: Lens' ResolveIndexOptions (Maybe (NonEmpty ExpandWildcards))
rioExpandWildcardsLens = lens rioExpandWildcards (\x y -> x {rioExpandWildcards = y})

rioIgnoreUnavailableLens :: Lens' ResolveIndexOptions (Maybe Bool)
rioIgnoreUnavailableLens = lens rioIgnoreUnavailable (\x y -> x {rioIgnoreUnavailable = y})

rioAllowNoIndicesLens :: Lens' ResolveIndexOptions (Maybe Bool)
rioAllowNoIndicesLens = lens rioAllowNoIndices (\x y -> x {rioAllowNoIndices = y})

-- | Render 'ResolveIndexOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultResolveIndexOptions' produces an empty list (and therefore no
-- query string).
resolveIndexOptionsParams :: ResolveIndexOptions -> [(Text, Maybe Text)]
resolveIndexOptionsParams opts =
  catMaybes
    [ ("expand_wildcards",) . Just . renderExpandWildcards <$> rioExpandWildcards opts,
      ("ignore_unavailable",) . Just . renderBool <$> rioIgnoreUnavailable opts,
      ("allow_no_indices",) . Just . renderBool <$> rioAllowNoIndices opts
    ]
  where
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderBool True = "true"
    renderBool False = "false"

-- | URI parameters accepted by @POST /<index>/_open@ and
-- @POST /<index>/_close@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-open-close.html>).
-- All six documented parameters are modelled: @wait_for_active_shards@,
-- @ignore_unavailable@, @allow_no_indices@, @expand_wildcards@,
-- @master_timeout@ (deprecated alias @cluster_manager_timeout@ on ES
-- 7.16+\/OS) and @timeout@. Every field is optional so
-- 'defaultOpenCloseIndexOptions' renders to no query string at all —
-- byte-for-byte identical to the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.openIndex' \/ 'closeIndex'.
--
-- @wait_for_active_shards@ reuses 'ActiveShardCount' (so 'AllActiveShards'
-- renders as @all@ and @'ActiveShards' n@ as the bare decimal), matching
-- the convention used by
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Cluster.ClusterHealthOptions'
-- and
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Indices.CreateIndexOptions'.
-- Durations are @(unit, magnitude)@ pairs (e.g. @('TimeUnitSeconds', 30)@
-- renders as @30s@).
data OpenCloseIndexOptions = OpenCloseIndexOptions
  { ocioWaitForActiveShards :: Maybe ActiveShardCount,
    ocioIgnoreUnavailable :: Maybe Bool,
    ocioAllowNoIndices :: Maybe Bool,
    ocioExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    ocioMasterTimeout :: Maybe (TimeUnits, Word32),
    ocioTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'OpenCloseIndexOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so @'openIndexWith' 'defaultOpenCloseIndexOptions'@ and
-- @'closeIndexWith' 'defaultOpenCloseIndexOptions'@ emit requests identical
-- to 'openIndex' and 'closeIndex'.
defaultOpenCloseIndexOptions :: OpenCloseIndexOptions
defaultOpenCloseIndexOptions =
  OpenCloseIndexOptions
    { ocioWaitForActiveShards = Nothing,
      ocioIgnoreUnavailable = Nothing,
      ocioAllowNoIndices = Nothing,
      ocioExpandWildcards = Nothing,
      ocioMasterTimeout = Nothing,
      ocioTimeout = Nothing
    }

ocioWaitForActiveShardsLens :: Lens' OpenCloseIndexOptions (Maybe ActiveShardCount)
ocioWaitForActiveShardsLens = lens ocioWaitForActiveShards (\x y -> x {ocioWaitForActiveShards = y})

ocioIgnoreUnavailableLens :: Lens' OpenCloseIndexOptions (Maybe Bool)
ocioIgnoreUnavailableLens = lens ocioIgnoreUnavailable (\x y -> x {ocioIgnoreUnavailable = y})

ocioAllowNoIndicesLens :: Lens' OpenCloseIndexOptions (Maybe Bool)
ocioAllowNoIndicesLens = lens ocioAllowNoIndices (\x y -> x {ocioAllowNoIndices = y})

ocioExpandWildcardsLens :: Lens' OpenCloseIndexOptions (Maybe (NonEmpty ExpandWildcards))
ocioExpandWildcardsLens = lens ocioExpandWildcards (\x y -> x {ocioExpandWildcards = y})

ocioMasterTimeoutLens :: Lens' OpenCloseIndexOptions (Maybe (TimeUnits, Word32))
ocioMasterTimeoutLens = lens ocioMasterTimeout (\x y -> x {ocioMasterTimeout = y})

ocioTimeoutLens :: Lens' OpenCloseIndexOptions (Maybe (TimeUnits, Word32))
ocioTimeoutLens = lens ocioTimeout (\x y -> x {ocioTimeout = y})

-- | Render 'OpenCloseIndexOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultOpenCloseIndexOptions' produces an empty list (and therefore no
-- query string).
openCloseIndexOptionsParams :: OpenCloseIndexOptions -> [(Text, Maybe Text)]
openCloseIndexOptionsParams opts =
  catMaybes
    [ ("wait_for_active_shards",) . Just . renderActiveShardCount <$> ocioWaitForActiveShards opts,
      ("ignore_unavailable",) . Just . renderBool <$> ocioIgnoreUnavailable opts,
      ("allow_no_indices",) . Just . renderBool <$> ocioAllowNoIndices opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> ocioExpandWildcards opts,
      ("master_timeout",) . Just . renderDuration <$> ocioMasterTimeout opts,
      ("timeout",) . Just . renderDuration <$> ocioTimeout opts
    ]
  where
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderBool True = "true"
    renderBool False = "false"

-- | URI parameters accepted by @PUT /<index>/_mapping@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-put-mapping.html>).
-- All six documented parameters are modelled: @allow_no_indices@,
-- @expand_wildcards@ (comma-joined on the wire), @ignore_unavailable@,
-- @master_timeout@, @timeout@ and @write_index_only@. Every field is
-- optional so 'defaultPutMappingOptions' renders to no query string at
-- all — byte-for-byte identical to the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.putMapping'. Durations are
-- @(unit, magnitude)@ pairs (e.g. @('TimeUnitSeconds', 30)@ renders as
-- @30s@), matching 'OpenCloseIndexOptions'.
data PutMappingOptions = PutMappingOptions
  { pmoAllowNoIndices :: Maybe Bool,
    pmoExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    pmoIgnoreUnavailable :: Maybe Bool,
    pmoMasterTimeout :: Maybe (TimeUnits, Word32),
    pmoTimeout :: Maybe (TimeUnits, Word32),
    pmoWriteIndexOnly :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'PutMappingOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so @'putMappingWith' 'defaultPutMappingOptions'@
-- emits a request identical to 'putMapping'.
defaultPutMappingOptions :: PutMappingOptions
defaultPutMappingOptions =
  PutMappingOptions
    { pmoAllowNoIndices = Nothing,
      pmoExpandWildcards = Nothing,
      pmoIgnoreUnavailable = Nothing,
      pmoMasterTimeout = Nothing,
      pmoTimeout = Nothing,
      pmoWriteIndexOnly = Nothing
    }

pmoAllowNoIndicesLens :: Lens' PutMappingOptions (Maybe Bool)
pmoAllowNoIndicesLens = lens pmoAllowNoIndices (\x y -> x {pmoAllowNoIndices = y})

pmoExpandWildcardsLens :: Lens' PutMappingOptions (Maybe (NonEmpty ExpandWildcards))
pmoExpandWildcardsLens = lens pmoExpandWildcards (\x y -> x {pmoExpandWildcards = y})

pmoIgnoreUnavailableLens :: Lens' PutMappingOptions (Maybe Bool)
pmoIgnoreUnavailableLens = lens pmoIgnoreUnavailable (\x y -> x {pmoIgnoreUnavailable = y})

pmoMasterTimeoutLens :: Lens' PutMappingOptions (Maybe (TimeUnits, Word32))
pmoMasterTimeoutLens = lens pmoMasterTimeout (\x y -> x {pmoMasterTimeout = y})

pmoTimeoutLens :: Lens' PutMappingOptions (Maybe (TimeUnits, Word32))
pmoTimeoutLens = lens pmoTimeout (\x y -> x {pmoTimeout = y})

pmoWriteIndexOnlyLens :: Lens' PutMappingOptions (Maybe Bool)
pmoWriteIndexOnlyLens = lens pmoWriteIndexOnly (\x y -> x {pmoWriteIndexOnly = y})

-- | Render 'PutMappingOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultPutMappingOptions' produces an empty list (and therefore no
-- query string).
putMappingOptionsParams :: PutMappingOptions -> [(Text, Maybe Text)]
putMappingOptionsParams opts =
  catMaybes
    [ ("allow_no_indices",) . Just . renderBool <$> pmoAllowNoIndices opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> pmoExpandWildcards opts,
      ("ignore_unavailable",) . Just . renderBool <$> pmoIgnoreUnavailable opts,
      ("master_timeout",) . Just . renderDuration <$> pmoMasterTimeout opts,
      ("timeout",) . Just . renderDuration <$> pmoTimeout opts,
      ("write_index_only",) . Just . renderBool <$> pmoWriteIndexOnly opts
    ]
  where
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderBool True = "true"
    renderBool False = "false"

-- | URI parameters accepted by @POST /<index>/_flush@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-flush.html>).
-- All five documented parameters are modelled: @wait_if_ongoing@, @force@,
-- @ignore_unavailable@, @allow_no_indices@ and @expand_wildcards@. Every
-- field is optional so 'defaultFlushIndexOptions' renders to no query
-- string — byte-for-byte identical to the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.flushIndex'.
data FlushIndexOptions = FlushIndexOptions
  { fioWaitIfOngoing :: Maybe Bool,
    fioForce :: Maybe Bool,
    fioIgnoreUnavailable :: Maybe Bool,
    fioAllowNoIndices :: Maybe Bool,
    fioExpandWildcards :: Maybe (NonEmpty ExpandWildcards)
  }
  deriving stock (Eq, Show)

-- | 'FlushIndexOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so @'flushIndexWith' 'defaultFlushIndexOptions'@ emits a
-- request identical to 'flushIndex'.
defaultFlushIndexOptions :: FlushIndexOptions
defaultFlushIndexOptions =
  FlushIndexOptions
    { fioWaitIfOngoing = Nothing,
      fioForce = Nothing,
      fioIgnoreUnavailable = Nothing,
      fioAllowNoIndices = Nothing,
      fioExpandWildcards = Nothing
    }

fioWaitIfOngoingLens :: Lens' FlushIndexOptions (Maybe Bool)
fioWaitIfOngoingLens = lens fioWaitIfOngoing (\x y -> x {fioWaitIfOngoing = y})

fioForceLens :: Lens' FlushIndexOptions (Maybe Bool)
fioForceLens = lens fioForce (\x y -> x {fioForce = y})

fioIgnoreUnavailableLens :: Lens' FlushIndexOptions (Maybe Bool)
fioIgnoreUnavailableLens = lens fioIgnoreUnavailable (\x y -> x {fioIgnoreUnavailable = y})

fioAllowNoIndicesLens :: Lens' FlushIndexOptions (Maybe Bool)
fioAllowNoIndicesLens = lens fioAllowNoIndices (\x y -> x {fioAllowNoIndices = y})

fioExpandWildcardsLens :: Lens' FlushIndexOptions (Maybe (NonEmpty ExpandWildcards))
fioExpandWildcardsLens = lens fioExpandWildcards (\x y -> x {fioExpandWildcards = y})

-- | Render 'FlushIndexOptions' as a list of @(key, value)@ pairs suitable
-- for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultFlushIndexOptions' produces an empty list (and therefore no
-- query string).
flushIndexOptionsParams :: FlushIndexOptions -> [(Text, Maybe Text)]
flushIndexOptionsParams opts =
  catMaybes
    [ ("wait_if_ongoing",) . Just . renderBool <$> fioWaitIfOngoing opts,
      ("force",) . Just . renderBool <$> fioForce opts,
      ("ignore_unavailable",) . Just . renderBool <$> fioIgnoreUnavailable opts,
      ("allow_no_indices",) . Just . renderBool <$> fioAllowNoIndices opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> fioExpandWildcards opts
    ]
  where
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderBool True = "true"
    renderBool False = "false"

-- | URI parameters accepted by @POST /<index>/_refresh@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-refresh.html>).
-- The four documented parameters are modelled: @ignore_unavailable@,
-- @allow_no_indices@, @expand_wildcards@ and @force@. (@force@ has been a
-- no-op since ES 2.1 but is still accepted by every backend, so it is
-- surfaced for completeness.) Every field is optional so
-- 'defaultRefreshIndexOptions' renders to no query string —
-- byte-for-byte identical to the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.refreshIndex'.
data RefreshIndexOptions = RefreshIndexOptions
  { rfioIgnoreUnavailable :: Maybe Bool,
    rfioAllowNoIndices :: Maybe Bool,
    rfioExpandWildcards :: Maybe (NonEmpty ExpandWildcards),
    rfioForce :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'RefreshIndexOptions' with every parameter set to 'Nothing'. Produces
-- no query string, so @'refreshIndexWith' 'defaultRefreshIndexOptions'@
-- emits a request identical to 'refreshIndex'.
defaultRefreshIndexOptions :: RefreshIndexOptions
defaultRefreshIndexOptions =
  RefreshIndexOptions
    { rfioIgnoreUnavailable = Nothing,
      rfioAllowNoIndices = Nothing,
      rfioExpandWildcards = Nothing,
      rfioForce = Nothing
    }

rfioIgnoreUnavailableLens :: Lens' RefreshIndexOptions (Maybe Bool)
rfioIgnoreUnavailableLens = lens rfioIgnoreUnavailable (\x y -> x {rfioIgnoreUnavailable = y})

rfioAllowNoIndicesLens :: Lens' RefreshIndexOptions (Maybe Bool)
rfioAllowNoIndicesLens = lens rfioAllowNoIndices (\x y -> x {rfioAllowNoIndices = y})

rfioExpandWildcardsLens :: Lens' RefreshIndexOptions (Maybe (NonEmpty ExpandWildcards))
rfioExpandWildcardsLens = lens rfioExpandWildcards (\x y -> x {rfioExpandWildcards = y})

rfioForceLens :: Lens' RefreshIndexOptions (Maybe Bool)
rfioForceLens = lens rfioForce (\x y -> x {rfioForce = y})

-- | Render 'RefreshIndexOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultRefreshIndexOptions' produces an empty list (and therefore no
-- query string).
refreshIndexOptionsParams :: RefreshIndexOptions -> [(Text, Maybe Text)]
refreshIndexOptionsParams opts =
  catMaybes
    [ ("ignore_unavailable",) . Just . renderBool <$> rfioIgnoreUnavailable opts,
      ("allow_no_indices",) . Just . renderBool <$> rfioAllowNoIndices opts,
      ("expand_wildcards",) . Just . renderExpandWildcards <$> rfioExpandWildcards opts,
      ("force",) . Just . renderBool <$> rfioForce opts
    ]
  where
    renderExpandWildcards = T.intercalate "," . map expandWildcardsText . toList
    renderBool True = "true"
    renderBool False = "false"

-- | URI parameters accepted by @PUT /<index>/_settings@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-update-settings.html>).
-- The four documented parameters are modelled: @master_timeout@,
-- @timeout@, @preserve_existing@ and @flat_settings@. Every field is
-- optional so 'defaultUpdateIndexSettingsOptions' renders to no query
-- string — byte-for-byte identical to the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.updateIndexSettings'. Durations
-- are @(unit, magnitude)@ pairs (e.g. @('TimeUnitSeconds', 30)@ renders
-- as @30s@), matching 'OpenCloseIndexOptions'.
data UpdateIndexSettingsOptions = UpdateIndexSettingsOptions
  { uisoMasterTimeout :: Maybe (TimeUnits, Word32),
    uisoTimeout :: Maybe (TimeUnits, Word32),
    uisoPreserveExisting :: Maybe Bool,
    uisoFlatSettings :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'UpdateIndexSettingsOptions' with every parameter set to 'Nothing'.
-- Produces no query string, so @'updateIndexSettingsWith' updates name
-- 'defaultUpdateIndexSettingsOptions'@ emits a request identical to
-- 'Database.Bloodhound.Common.Requests.updateIndexSettings'.
defaultUpdateIndexSettingsOptions :: UpdateIndexSettingsOptions
defaultUpdateIndexSettingsOptions =
  UpdateIndexSettingsOptions
    { uisoMasterTimeout = Nothing,
      uisoTimeout = Nothing,
      uisoPreserveExisting = Nothing,
      uisoFlatSettings = Nothing
    }

uisoMasterTimeoutLens :: Lens' UpdateIndexSettingsOptions (Maybe (TimeUnits, Word32))
uisoMasterTimeoutLens = lens uisoMasterTimeout (\x y -> x {uisoMasterTimeout = y})

uisoTimeoutLens :: Lens' UpdateIndexSettingsOptions (Maybe (TimeUnits, Word32))
uisoTimeoutLens = lens uisoTimeout (\x y -> x {uisoTimeout = y})

uisoPreserveExistingLens :: Lens' UpdateIndexSettingsOptions (Maybe Bool)
uisoPreserveExistingLens = lens uisoPreserveExisting (\x y -> x {uisoPreserveExisting = y})

uisoFlatSettingsLens :: Lens' UpdateIndexSettingsOptions (Maybe Bool)
uisoFlatSettingsLens = lens uisoFlatSettings (\x y -> x {uisoFlatSettings = y})

-- | Render 'UpdateIndexSettingsOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultUpdateIndexSettingsOptions' produces an empty list (and
-- therefore no query string).
updateIndexSettingsOptionsParams :: UpdateIndexSettingsOptions -> [(Text, Maybe Text)]
updateIndexSettingsOptionsParams opts =
  catMaybes
    [ ("master_timeout",) . Just . renderDuration <$> uisoMasterTimeout opts,
      ("timeout",) . Just . renderDuration <$> uisoTimeout opts,
      ("preserve_existing",) . Just . renderBool <$> uisoPreserveExisting opts,
      ("flat_settings",) . Just . renderBool <$> uisoFlatSettings opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderBool True = "true"
    renderBool False = "false"

-- | URI parameters accepted by @GET /<index>/_settings@
-- (<https://www.elastic.co/guide/en/elasticsearch/reference/7.17/indices-get-settings.html>).
-- The four documented parameters are modelled: @master_timeout@,
-- @flat_settings@, @include_defaults@ and @local@. Every field is
-- optional so 'defaultGetIndexSettingsOptions' renders to no query
-- string — byte-for-byte identical to the legacy parameterless
-- 'Database.Bloodhound.Common.Requests.getIndexSettings'. Durations are
-- @(unit, magnitude)@ pairs (e.g. @('TimeUnitSeconds', 30)@ renders as
-- @30s@), matching 'OpenCloseIndexOptions'.
data GetIndexSettingsOptions = GetIndexSettingsOptions
  { gisoMasterTimeout :: Maybe (TimeUnits, Word32),
    gisoFlatSettings :: Maybe Bool,
    gisoIncludeDefaults :: Maybe Bool,
    gisoLocal :: Maybe Bool
  }
  deriving stock (Eq, Show)

-- | 'GetIndexSettingsOptions' with every parameter set to 'Nothing'.
-- Produces no query string, so @'getIndexSettingsWith' name
-- 'defaultGetIndexSettingsOptions'@ emits a request identical to
-- 'Database.Bloodhound.Common.Requests.getIndexSettings'.
defaultGetIndexSettingsOptions :: GetIndexSettingsOptions
defaultGetIndexSettingsOptions =
  GetIndexSettingsOptions
    { gisoMasterTimeout = Nothing,
      gisoFlatSettings = Nothing,
      gisoIncludeDefaults = Nothing,
      gisoLocal = Nothing
    }

gisoMasterTimeoutLens :: Lens' GetIndexSettingsOptions (Maybe (TimeUnits, Word32))
gisoMasterTimeoutLens = lens gisoMasterTimeout (\x y -> x {gisoMasterTimeout = y})

gisoFlatSettingsLens :: Lens' GetIndexSettingsOptions (Maybe Bool)
gisoFlatSettingsLens = lens gisoFlatSettings (\x y -> x {gisoFlatSettings = y})

gisoIncludeDefaultsLens :: Lens' GetIndexSettingsOptions (Maybe Bool)
gisoIncludeDefaultsLens = lens gisoIncludeDefaults (\x y -> x {gisoIncludeDefaults = y})

gisoLocalLens :: Lens' GetIndexSettingsOptions (Maybe Bool)
gisoLocalLens = lens gisoLocal (\x y -> x {gisoLocal = y})

-- | Render 'GetIndexSettingsOptions' as a list of @(key, value)@ pairs
-- suitable for 'withQueries'. 'Nothing' fields are omitted, so
-- 'defaultGetIndexSettingsOptions' produces an empty list (and therefore
-- no query string).
getIndexSettingsOptionsParams :: GetIndexSettingsOptions -> [(Text, Maybe Text)]
getIndexSettingsOptionsParams opts =
  catMaybes
    [ ("master_timeout",) . Just . renderDuration <$> gisoMasterTimeout opts,
      ("flat_settings",) . Just . renderBool <$> gisoFlatSettings opts,
      ("include_defaults",) . Just . renderBool <$> gisoIncludeDefaults opts,
      ("local",) . Just . renderBool <$> gisoLocal opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
    renderBool True = "true"
    renderBool False = "false"

-- | Top-level envelope of the @GET /_resolve/index@ response. Carries
-- the three arrays the server always returns (even when empty):
-- @indices@, @aliases@ and @data_streams@.
data ResolvedIndices = ResolvedIndices
  { resolvedIndicesIndices :: [ResolvedIndex],
    resolvedIndicesAliases :: [ResolvedAlias],
    resolvedIndicesDataStreams :: [ResolvedDataStream]
  }
  deriving stock (Eq, Show)

resolvedIndicesIndicesLens :: Lens' ResolvedIndices [ResolvedIndex]
resolvedIndicesIndicesLens = lens resolvedIndicesIndices (\x y -> x {resolvedIndicesIndices = y})

resolvedIndicesAliasesLens :: Lens' ResolvedIndices [ResolvedAlias]
resolvedIndicesAliasesLens = lens resolvedIndicesAliases (\x y -> x {resolvedIndicesAliases = y})

resolvedIndicesDataStreamsLens :: Lens' ResolvedIndices [ResolvedDataStream]
resolvedIndicesDataStreamsLens =
  lens resolvedIndicesDataStreams (\x y -> x {resolvedIndicesDataStreams = y})

-- | One entry in the @indices@ array. The universally-present @name@
-- and @attributes@ fields are typed; @aliases@ (the alias names that
-- point at this index) is optional and defaults to empty when absent;
-- @data_stream@ and @mode@ are ES-9.x-only and kept as 'Maybe'.
--
-- @attributes@ is intentionally @[Text]@ rather than a sum type: the
-- documented value set differs across versions (ES 8.17 enumerates
-- @open@, @closed@, @hidden@, @system@, @frozen@; @frozen@ is removed
-- in ES 9.x; OpenSearch does not enumerate the values at all), so a
-- permissive list preserves forward compatibility.
--
-- The remainder of the entry (any not-yet-typed field the server may
-- add) is captured verbatim in 'resolvedIndexOther' so callers can
-- navigate it with aeson.
--
-- /Strict names/: 'resolvedIndexName' is parsed through
-- 'IndexName'\'s 'FromJSON' instance, which runs 'mkIndexNameSystem'.
-- A name that violates that validator — most realistically a
-- @\<cluster\>:\<index\>@ remote-cluster reference (the @:@ is
-- rejected) — fails the /entire/ 'ResolvedIndices' parse, not just
-- this entry. This matches the precedent set by 'FieldMappingResponse'
-- and 'IndexStats'.
data ResolvedIndex = ResolvedIndex
  { resolvedIndexName :: IndexName,
    resolvedIndexAttributes :: [Text],
    resolvedIndexAliases :: [IndexAliasName],
    resolvedIndexDataStream :: Maybe Text,
    resolvedIndexMode :: Maybe Text,
    resolvedIndexOther :: Value
  }
  deriving stock (Eq, Show)

resolvedIndexNameLens :: Lens' ResolvedIndex IndexName
resolvedIndexNameLens = lens resolvedIndexName (\x y -> x {resolvedIndexName = y})

resolvedIndexAttributesLens :: Lens' ResolvedIndex [Text]
resolvedIndexAttributesLens = lens resolvedIndexAttributes (\x y -> x {resolvedIndexAttributes = y})

resolvedIndexAliasesLens :: Lens' ResolvedIndex [IndexAliasName]
resolvedIndexAliasesLens = lens resolvedIndexAliases (\x y -> x {resolvedIndexAliases = y})

resolvedIndexDataStreamLens :: Lens' ResolvedIndex (Maybe Text)
resolvedIndexDataStreamLens = lens resolvedIndexDataStream (\x y -> x {resolvedIndexDataStream = y})

resolvedIndexModeLens :: Lens' ResolvedIndex (Maybe Text)
resolvedIndexModeLens = lens resolvedIndexMode (\x y -> x {resolvedIndexMode = y})

resolvedIndexOtherLens :: Lens' ResolvedIndex Value
resolvedIndexOtherLens = lens resolvedIndexOther (\x y -> x {resolvedIndexOther = y})

-- | One entry in the @aliases@ array. @name@ is the alias;
-- @indices@ lists the concrete indices the alias resolves to. The
-- ES-9.x OpenAPI spec types @indices@ as @string | array[string]@, but
-- every documented example renders it as an array; the 'FromJSON'
-- instance below accepts both forms (a bare string is lifted to a
-- singleton list) so the same parser works regardless of backend.
data ResolvedAlias = ResolvedAlias
  { resolvedAliasName :: IndexAliasName,
    resolvedAliasIndices :: [IndexName],
    resolvedAliasOther :: Value
  }
  deriving stock (Eq, Show)

resolvedAliasNameLens :: Lens' ResolvedAlias IndexAliasName
resolvedAliasNameLens = lens resolvedAliasName (\x y -> x {resolvedAliasName = y})

resolvedAliasIndicesLens :: Lens' ResolvedAlias [IndexName]
resolvedAliasIndicesLens = lens resolvedAliasIndices (\x y -> x {resolvedAliasIndices = y})

resolvedAliasOtherLens :: Lens' ResolvedAlias Value
resolvedAliasOtherLens = lens resolvedAliasOther (\x y -> x {resolvedAliasOther = y})

-- | One entry in the @data_streams@ array. The ES-9.x OpenAPI spec
-- types @backing_indices@ as @string | array[string]@; as with
-- 'ResolvedAlias', the parser accepts both forms. OpenSearch's example
-- always returns an empty @data_streams@ array, so this type is
-- exercised primarily against Elasticsearch.
data ResolvedDataStream = ResolvedDataStream
  { resolvedDataStreamName :: Text,
    resolvedDataStreamBackingIndices :: [IndexName],
    resolvedDataStreamTimestampField :: Text,
    resolvedDataStreamOther :: Value
  }
  deriving stock (Eq, Show)

resolvedDataStreamNameLens :: Lens' ResolvedDataStream Text
resolvedDataStreamNameLens =
  lens resolvedDataStreamName (\x y -> x {resolvedDataStreamName = y})

resolvedDataStreamBackingIndicesLens :: Lens' ResolvedDataStream [IndexName]
resolvedDataStreamBackingIndicesLens =
  lens resolvedDataStreamBackingIndices (\x y -> x {resolvedDataStreamBackingIndices = y})

resolvedDataStreamTimestampFieldLens :: Lens' ResolvedDataStream Text
resolvedDataStreamTimestampFieldLens =
  lens resolvedDataStreamTimestampField (\x y -> x {resolvedDataStreamTimestampField = y})

resolvedDataStreamOtherLens :: Lens' ResolvedDataStream Value
resolvedDataStreamOtherLens =
  lens resolvedDataStreamOther (\x y -> x {resolvedDataStreamOther = y})

instance FromJSON ResolvedIndices where
  parseJSON = withObject "ResolvedIndices" parse
    where
      parse o =
        ResolvedIndices
          <$> o .:? "indices" .!= []
          <*> o .:? "aliases" .!= []
          <*> o .:? "data_streams" .!= []

instance FromJSON ResolvedIndex where
  parseJSON = withObject "ResolvedIndex" parse
    where
      parse o =
        ResolvedIndex
          <$> o .: "name"
          <*> o .:? "attributes" .!= []
          <*> o .:? "aliases" .!= []
          <*> o .:? "data_stream"
          <*> o .:? "mode"
          <*> pure (Object o)

instance FromJSON ResolvedAlias where
  parseJSON = withObject "ResolvedAlias" parse
    where
      parse o = do
        name <- o .: "name"
        indices <- parseStringOrArray =<< o .:? "indices"
        pure $ ResolvedAlias name indices (Object o)

instance FromJSON ResolvedDataStream where
  parseJSON = withObject "ResolvedDataStream" parse
    where
      parse o = do
        name <- o .: "name"
        backing <- parseStringOrArray =<< o .:? "backing_indices"
        ts <- o .: "timestamp_field"
        pure $ ResolvedDataStream name backing ts (Object o)

-- | Accept either a JSON array of strings or a bare JSON string,
-- returning a list of 'IndexName'. The ES-9.x OpenAPI spec types
-- @aliases[].indices@ and @data_streams[].backing_indices@ as
-- @string | array[string]@; every documented example uses the array
-- form, but the parser tolerates the bare-string form for spec
-- compliance. Missing or null yields the empty list. A bare string is
-- parsed through 'IndexName'\'s 'FromJSON' instance so it undergoes
-- the same 'mkIndexNameSystem' validation as the array form. Kept as
-- a @'Maybe' 'Value' -> 'Parser' […]@ (rather than wrapping a
-- 'Parser' action) so it can be unit-tested directly via
-- 'Data.Aeson.Types.parseEither'.
parseStringOrArray :: Maybe Value -> Parser [IndexName]
parseStringOrArray Nothing = pure []
parseStringOrArray (Just Null) = pure []
parseStringOrArray (Just s@(String _)) = (: []) <$> parseJSON s
parseStringOrArray (Just v@(Array _)) = parseJSON v
parseStringOrArray (Just other) = typeMismatch "string or array of strings" other
