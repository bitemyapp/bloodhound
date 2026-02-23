{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.OpenSearch3.Requests
  ( module Reexport,
    openPointInTime,
    closePointInTime,
    neuralSearch,
  )
where

import Data.Aeson
import Database.Bloodhound.Client.Cluster
import Database.Bloodhound.Common.Requests as Reexport
import Database.Bloodhound.OpenSearch3.Types
import Database.Bloodhound.Internal.Utils.Requests
import Database.Bloodhound.Internal.Versions.Common.Types.Newtypes
import Prelude hiding (filter, head)
import qualified Data.Text as T

import Database.Bloodhound.Internal.Versions.OpenSearch3.Types.PointInTime

-- | 'openPointInTime' opens a point in time for an index given an 'IndexName'.
-- Note that the point in time should be closed with 'closePointInTime' as soon
-- as it is no longer needed.
--
-- For more information see
-- <https://opensearch.org/docs/latest/search-plugins/point-in-time/>.
openPointInTime ::
  IndexName ->
  BHRequest StatusDependant (ParsedEsResponse OpenPointInTimeResponse)
openPointInTime indexName =
  withBHResponseParsedEsResponse $ post @StatusDependant [unIndexName indexName, "_search", "point_in_time?keep_alive=1m"] emptyBody

-- | 'closePointInTime' closes a point in time given a 'ClosePointInTime'.
--
-- For more information see
-- <https://opensearch.org/docs/latest/search-plugins/point-in-time/>.
closePointInTime ::
  ClosePointInTime ->
  BHRequest StatusDependant (ParsedEsResponse ClosePointInTimeResponse)
closePointInTime q = do
  withBHResponseParsedEsResponse $ deleteWithBody @StatusDependant ["_search", "point_in_time"] (encode q)

-- | 'neuralSearch' executes a neural search request.
--
-- For more information see
-- <https://opensearch.org/docs/latest/search-plugins/neural-search/>.
neuralSearch ::
  (FromJSON a) =>
  [IndexName] ->
  Search ->
  BHRequest StatusDependant (ParsedEsResponse (SearchResult a))
neuralSearch indices search =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode search)
  where
    baseEndpoint = mkEndpoint ["_plugins", "_neural", "search"]
    endpoint =
      if null indices
        then baseEndpoint
        else withQueries baseEndpoint [("index", Just $ T.intercalate "," $ map unIndexName indices)]
