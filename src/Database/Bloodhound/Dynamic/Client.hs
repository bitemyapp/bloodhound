{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Module : Database.Bloodhound.Dynamic.Client
-- Copyright : (C) 2014, 2018 Chris Allen
-- License : BSD-style (see the file LICENSE)
-- Maintainer : Chris Allen <cma@bitemyapp.com>
-- Stability : provisional
-- Portability : GHC
--
-- Dynamically route the query depending on the backend.
--
-- @
-- withFetchedBackendType $ \backend ->
--   pitSearch backend index search
-- @
module Database.Bloodhound.Dynamic.Client
  ( module Reexport,
    guessBackendType,
    withFetchedBackendType,
    pitSearch,
    listAllPITs,
  )
where

import Data.Aeson
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Versions as Versions
import Database.Bloodhound.Client.Cluster
import Database.Bloodhound.Common.Client as Reexport
import Database.Bloodhound.Common.Types
import qualified Database.Bloodhound.ElasticSearch7.Client as ClientES7
import qualified Database.Bloodhound.ElasticSearch8.Client as ClientES8
import qualified Database.Bloodhound.ElasticSearch9.Client as ClientES9
import qualified Database.Bloodhound.OpenSearch2.Client as ClientOS2
import Database.Bloodhound.OpenSearch2.Types (OpenPointInTimeResponse (oos2PitId))
import qualified Database.Bloodhound.OpenSearch3.Client as ClientOS3
import qualified Database.Bloodhound.OpenSearch3.Types as OS3Types
import Lens.Micro (toListOf)
import Prelude hiding (filter, head)

-- | Try to guess the current 'BackendType'
guessBackendType :: NodeInfo -> Maybe BackendType
guessBackendType nodeInfo =
  case listToMaybe $ toListOf Versions.major $ versionNumber $ nodeInfoESVersion nodeInfo of
    Just 7 -> Just ElasticSearch7
    Just 1 -> Just OpenSearch1
    Just 2 -> Just OpenSearch2
    _ -> Nothing

-- | Fetch the currently running backend and run backend-dependent code
withFetchedBackendType :: (MonadBH m) => (forall backend. SBackendType backend -> m a) -> m a
withFetchedBackendType f = do
  nodeInfo <- getNodesInfo LocalNode
  let backend = fromMaybe Dynamic $ listToMaybe (nodesInfo nodeInfo) >>= guessBackendType
  withDynamicBH backend $ StaticBH . f

-- | 'pitSearch' uses the point in time (PIT) API of elastic, for a given
-- 'IndexName'. Requires Elasticsearch >=7.10 or OpenSearch >=2. The supplied
-- 'KeepAlive' duration is forwarded to every PIT open\/extend call. Note that
-- this will consume the entire search result set and will be doing O(n) list
-- appends so this may not be suitable for large result sets. In that case, the
-- point in time API should be used directly with `openPointInTime` and
-- `closePointInTime`.
--
-- Note that 'pitSearch' utilizes the 'search_after' parameter under the hood,
-- which requires a non-empty 'sortBody' field in the provided 'Search' value.
-- Otherwise, 'pitSearch' will fail to return all matching documents.
--
-- For more information see
-- <https://opensearch.org/docs/latest/search-plugins/point-in-time/>.
pitSearch ::
  forall a m backend.
  (FromJSON a, MonadBH m) =>
  SBackendType backend ->
  IndexName ->
  KeepAlive ->
  Search ->
  m [Hit a]
pitSearch backend indexName keepAlive search =
  case backend of
    SElasticSearch7 -> unsafePerformBH @'ElasticSearch7 $ ClientES7.pitSearch indexName keepAlive search
    SElasticSearch8 -> unsafePerformBH @'ElasticSearch8 $ ClientES8.pitSearch indexName keepAlive search
    SElasticSearch9 -> unsafePerformBH @'ElasticSearch9 $ ClientES9.pitSearch indexName keepAlive search
    SOpenSearch1 -> throwEsError $ EsError Nothing "pitSearch is not supported by OpenSearch1"
    SOpenSearch2 -> unsafePerformBH @'OpenSearch2 $ ClientOS2.pitSearch indexName keepAlive search
    SOpenSearch3 -> unsafePerformBH @'OpenSearch3 $ ClientOS3.pitSearch indexName keepAlive search

-- | 'listAllPITs' lists every currently-open point in time on the cluster,
-- normalizing the per-backend response into a common 'PITSummary'. The
-- Elasticsearch backends surface both the PIT id and the configured
-- @keep_alive@; OpenSearch surfaces only the pit id (plus @_shards@ and
-- @creation_time@, dropped here), so 'pitSummaryKeepAlive' is 'Nothing'
-- for OS2/OS3. OpenSearch 1 lacks a PIT API entirely and throws.
-- Elasticsearch 9 likewise throws: @GET /_pit@ was removed in ES9 (the
-- server answers @405 Method Not Allowed@ with @Allow: POST,DELETE@),
-- so only @POST@ (open) and @DELETE@ (close) remain.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/point-in-time-api.html>
-- and
-- <https://docs.opensearch.org/latest/search-plugins/point-in-time/#list-all-pit-ids>.
listAllPITs ::
  forall m backend.
  (MonadBH m) =>
  SBackendType backend ->
  m [PITSummary]
listAllPITs backend =
  case backend of
    SElasticSearch7 -> summarizeES <$> (unsafePerformBH @'ElasticSearch7 ClientES7.listAllPITs)
    SElasticSearch8 -> summarizeES <$> (unsafePerformBH @'ElasticSearch8 ClientES8.listAllPITs)
    SElasticSearch9 -> throwEsError $ EsError Nothing "listAllPITs is not supported by ElasticSearch9 (GET /_pit was removed; only POST/DELETE remain)"
    SOpenSearch1 -> throwEsError $ EsError Nothing "listAllPITs is not supported by OpenSearch1"
    SOpenSearch2 -> summarizeOS2 <$> (unsafePerformBH @'OpenSearch2 ClientOS2.listAllPITs)
    SOpenSearch3 -> summarizeOS3 <$> (unsafePerformBH @'OpenSearch3 ClientOS3.listAllPITs)

-- | Collapse an ElasticSearch 'PointInTime' (id + keep_alive) into the
-- backend-agnostic 'PITSummary'. The keep-alive is always 'Just' on the
-- ES wire format.
summarizeES :: [PointInTime] -> [PITSummary]
summarizeES pits =
  [PITSummary (pointInTimeId p) (Just (pointInTimeKeepAlive p)) | p <- pits]

-- | Collapse an OpenSearch 2 'OpenPointInTimeResponse' into the
-- backend-agnostic 'PITSummary'. OS does not surface @keep_alive@ in the
-- list-all-PITs response, so it is 'Nothing'; @_shards@ and
-- @creation_time@ are dropped.
summarizeOS2 :: [OpenPointInTimeResponse] -> [PITSummary]
summarizeOS2 pits = [PITSummary (oos2PitId p) Nothing | p <- pits]

-- | Collapse an OpenSearch 3 'OpenPointInTimeResponse' into the
-- backend-agnostic 'PITSummary'. Same field semantics as 'summarizeOS2'.
summarizeOS3 :: [OS3Types.OpenPointInTimeResponse] -> [PITSummary]
summarizeOS3 pits = [PITSummary (OS3Types.oos3PitId p) Nothing | p <- pits]
