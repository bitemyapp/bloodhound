{-# LANGUAGE OverloadedStrings #-}

module Test.KnnOs3Spec (spec) where

import Database.Bloodhound.Client.Cluster (BackendType (..))
import Database.Bloodhound.OpenSearch3.Client
import TestsUtils.Common
import TestsUtils.Import

-- Note: the OS3 knnSearch endpoint is still broken — it targets the
-- non-existent @/{index}/_knn_search@ path and stashes the knn JSON in an
-- @?index=...@ query param. OpenSearch uses @POST /{index}/_search@ with a
-- knn clause nested inside @query@ (a different shape from ES). That fix,
-- including a dedicated @OpenSearchKnnQuery@ type, is tracked by bead
-- @bloodhound-04f.1.3@.
spec :: Spec
spec =
  describe "k-NN Search API - OpenSearch 3" $
    backendSpecific [OpenSearch3] $
      it "is pending until bead bloodhound-04f.1.3 fixes the OS3 endpoint" $
        pendingWith "OS3 knnSearch still targets /_knn_search — see bead bloodhound-04f.1.3"
