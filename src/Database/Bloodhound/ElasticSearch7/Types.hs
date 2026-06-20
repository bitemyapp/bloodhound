module Database.Bloodhound.ElasticSearch7.Types
  ( module Reexport,
    EQLRequest (..),
    EQLResult (..),
    EQLHits (..),
    EQLHit (..),
    EQLTotal (..),
    EQLTotalRelation (..),
    EQLResultPosition (..),
    EQLPit (..),
    eqlQueryLens,
    eqlQueryIdLens,
    eqlWaitForCompletionTimeoutLens,
    eqlKeepOnCompletionLens,
    eqlKeepAliveLens,
    eqlSizeLens,
    eqlFetchSizeLens,
    eqlFieldsLens,
    eqlFilterLens,
    eqlResultPositionLens,
    eqlTiebreakerFieldLens,
    eqlEventCategoryFieldLens,
    eqlTimestampFieldLens,
    eqlParamsLens,
    eqlIsRunningLens,
    eqlDidTimeoutLens,
    eqlTimedOutLens,
    eqlTookLens,
    eqlTotalLens,
    eqlHitsLens,
    eqlPitsLens,
    eqlHitsTotalLens,
    eqlHitsEventsLens,
    eqlHitIndexLens,
    eqlHitDocIdLens,
    eqlHitScoreLens,
    eqlHitSourceLens,
    eqlHitVersionLens,
    eqlHitSeqNoLens,
    eqlHitPrimaryTermLens,
    eqlHitFieldsLens,
    eqlTotalValueLens,
    eqlTotalRelationLens,
    eqlPitIdLens,
    eqlPitKeepAliveLens,
    resultPositionToText,
    resultPositionFromText,

    -- * Data Streams
    -- $dataStreams
  )
where

import Database.Bloodhound.Common.Types as Reexport
import Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.DataStream as Reexport
import Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.EventQueryLanguage
import Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.PointInTime as Reexport

-- $dataStreams
--
-- The "Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.DataStream"
-- module defines types for representing ES Data Streams ('DataStream',
-- 'DataStreamName', 'DataStreamStatus', etc.). These types are re-exported
-- here so they are reachable from the public API, but no client functions
-- (create / get / delete data stream, migrate, promote, stats) exist yet.
-- Full Data Streams API coverage is tracked in bead @bloodhound-ief@.
