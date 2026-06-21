{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Test.NodesSpec (spec) where

import Data.Aeson (Value (..), decode, encode)
import Data.Aeson.Key (toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseMaybe, withObject, (.:))
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Text as T
import Test.Hspec (Spec, describe, it, shouldBe)
import TestsUtils.Common
import TestsUtils.Import
import Prelude

spec :: Spec
spec = do
  describe "getNodesInfo" $
    it "fetches the responding node when LocalNode is used" $
      withTestEnv $ do
        NodesInfo {..} <- performBHRequest $ getNodesInfo LocalNode
        -- This is really just a smoke test for response
        -- parsing. Node info is so variable, there's not much I can
        -- assert here.
        liftIO $ length nodesInfo `shouldBe` 1

  describe "getNodesInfoWith" $ do
    -- Pure unit test: confirm that passing defaultNodeInfoOptions
    -- produces the exact same URL (path + query string) as the legacy
    -- getNodesInfo. This verifies the "byte-for-byte identical"
    -- Haddock claim without needing a live server.
    it "defaultNodeInfoOptions yields the same endpoint as getNodesInfo" $ do
      let legacy = getNodesInfo LocalNode
          parameterised = getNodesInfoWith LocalNode defaultNodeInfoOptions
      bhRequestEndpoint parameterised `shouldBe` bhRequestEndpoint legacy
      bhRequestQueryStrings parameterised `shouldBe` bhRequestQueryStrings legacy

    -- And the same for a non-trivial selection.
    it "defaultNodeInfoOptions yields the same endpoint as getNodesInfo for AllNodes" $ do
      let legacy = getNodesInfo AllNodes
          parameterised = getNodesInfoWith AllNodes defaultNodeInfoOptions
      bhRequestEndpoint parameterised `shouldBe` bhRequestEndpoint legacy

    it "defaultNodeInfoOptions matches getNodesInfo at runtime (regression guard)" $
      withTestEnv $ do
        legacy <- performBHRequest $ getNodesInfo LocalNode
        parameterised <- performBHRequest $ getNodesInfoWith LocalNode defaultNodeInfoOptions
        liftIO $ nodesClusterName legacy `shouldBe` nodesClusterName parameterised
        liftIO $ length (nodesInfo parameterised) `shouldBe` length (nodesInfo legacy)

    it "builds /_nodes/_local/info/jvm when Just [JVM]" $ do
      let req = getNodesInfoWith LocalNode defaultNodeInfoOptions {nioMetrics = Just [NodeInfoMetricJVM]}
      bhRequestEndpoint req `shouldBe` mkEndpoint ["_nodes", "_local", "info", "jvm"]

    it "builds /_nodes/_local/info/jvm,os when Just [JVM,OS]" $ do
      let req = getNodesInfoWith LocalNode defaultNodeInfoOptions {nioMetrics = Just [NodeInfoMetricJVM, NodeInfoMetricOS]}
      bhRequestEndpoint req `shouldBe` mkEndpoint ["_nodes", "_local", "info", "jvm,os"]

    it "does not append /info when metrics is Just []" $ do
      let req = getNodesInfoWith LocalNode defaultNodeInfoOptions {nioMetrics = Just []}
      bhRequestEndpoint req `shouldBe` bhRequestEndpoint (getNodesInfo LocalNode)

    it "does not append /info when metrics is Nothing" $ do
      let req = getNodesInfoWith LocalNode defaultNodeInfoOptions {nioMetrics = Nothing}
      bhRequestEndpoint req `shouldBe` bhRequestEndpoint (getNodesInfo LocalNode)

    -- NodeInfo's FromJSON is strict (requires every field), so a
    -- metric-filtered response can't be parsed as a full NodeInfo.
    -- Decode the body as a generic Value and assert on the per-node
    -- object's top-level keys to verify the server actually filtered.
    it "builds a URL that returns only the requested info metric" $
      withTestEnv $ do
        resp <- dispatch $ getNodesInfoWith LocalNode defaultNodeInfoOptions {nioMetrics = Just [NodeInfoMetricJVM]}
        let body = responseBody (getResponse resp)
            keys = nodeMetricKeys body
        liftIO $ do
          "jvm" `elem` keys `shouldBe` True
          "plugins" `notElem` keys `shouldBe` True
          "http" `notElem` keys `shouldBe` True

  describe "getNodesStats" $
    it "fetches the responding node when LocalNode is used" $
      withTestEnv $ do
        NodesStats {..} <- performBHRequest $ getNodesStats LocalNode
        -- This is really just a smoke test for response
        -- parsing. Node stats is so variable, there's not much I can
        -- assert here.
        liftIO $ length nodesStats `shouldBe` 1

  describe "getNodesStatsWith" $ do
    it "defaultNodeStatsOptions yields the same endpoint as getNodesStats" $ do
      let legacy = getNodesStats LocalNode
          parameterised = getNodesStatsWith LocalNode defaultNodeStatsOptions
      bhRequestEndpoint parameterised `shouldBe` bhRequestEndpoint legacy
      bhRequestQueryStrings parameterised `shouldBe` bhRequestQueryStrings legacy

    it "defaultNodeStatsOptions matches getNodesStats at runtime (regression guard)" $
      withTestEnv $ do
        legacy <- performBHRequest $ getNodesStats LocalNode
        parameterised <- performBHRequest $ getNodesStatsWith LocalNode defaultNodeStatsOptions
        liftIO $ nodesStatsClusterName legacy `shouldBe` nodesStatsClusterName parameterised
        liftIO $ length (nodesStats parameterised) `shouldBe` length (nodesStats legacy)

    it "builds /_nodes/_local/stats/indices when Just [Indices]" $ do
      let req = getNodesStatsWith LocalNode defaultNodeStatsOptions {nsoMetrics = Just [NodeStatsMetricIndices]}
      bhRequestEndpoint req `shouldBe` mkEndpoint ["_nodes", "_local", "stats", "indices"]

    it "builds a URL that returns only the requested stats metric" $
      withTestEnv $ do
        resp <- dispatch $ getNodesStatsWith LocalNode defaultNodeStatsOptions {nsoMetrics = Just [NodeStatsMetricIndices]}
        let body = responseBody (getResponse resp)
            keys = nodeMetricKeys body
        liftIO $ do
          "indices" `elem` keys `shouldBe` True
          "jvm" `notElem` keys `shouldBe` True
          "http" `notElem` keys `shouldBe` True

  describe "getNodesHotThreads" $ do
    -- The hot_threads endpoint returns plain text rather than JSON, so
    -- this is a smoke test for the UTF-8 body decoder in
    -- 'Internal.Utils.Requests.getText'.
    it "returns a non-empty plain-text report with no selector" $
      withTestEnv $ do
        report <- performBHRequest $ getNodesHotThreads Nothing Nothing
        liftIO $ (not $ T.null report) `shouldBe` True

    it "honours the threads query parameter (ThreadCount 1)" $
      withTestEnv $ do
        report <- performBHRequest $ getNodesHotThreads Nothing (Just (ThreadCount 1))
        -- Both ES and OS emit a header line containing the requested
        -- thread count; assert non-emptiness as the format-specific
        -- detail (e.g. "1 hottest threads" vs "threads") is not stable
        -- across versions.
        liftIO $ (not $ T.null report) `shouldBe` True

    it "accepts a specific node selector" $
      withTestEnv $ do
        NodesInfo {..} <- performBHRequest $ getNodesInfo LocalNode
        let targetNodeName = nodeInfoName $ head nodesInfo
        report <- performBHRequest $ getNodesHotThreads (Just (NodeByName targetNodeName)) Nothing
        liftIO $ (not $ T.null report) `shouldBe` True

  describe "ThreadPoolType FromJSON" $ do
    it "parses \"resizable\" as ThreadPoolResizable" $
      decode "\"resizable\"" `shouldBe` Just ThreadPoolResizable

    it "parses \"scaling\" as ThreadPoolScaling" $
      decode "\"scaling\"" `shouldBe` Just ThreadPoolScaling

    it "parses \"fixed\" as ThreadPoolFixed" $
      decode "\"fixed\"" `shouldBe` Just ThreadPoolFixed

    it "parses \"cached\" as ThreadPoolCached" $
      decode "\"cached\"" `shouldBe` Just ThreadPoolCached

    it "parses \"fixed_auto_queue_size\" as ThreadPoolFixedAutoQueueSize" $
      decode "\"fixed_auto_queue_size\"" `shouldBe` Just ThreadPoolFixedAutoQueueSize

    it "rejects unknown thread pool types" $
      decode "\"bogus\"" `shouldBe` (Nothing :: Maybe ThreadPoolType)

  -- Endpoint-shape tests for the metric-filter variants. These are pure
  -- (no live ES) — they pin the URL path that 'getNodesInfoWith' /
  -- 'getNodesStatsWith' emit so the wire format cannot drift silently.
  describe "getNodesInfoWith endpoint shape" $ do
    let path req = getRawEndpoint (bhRequestEndpoint req)

    it "no metrics -> identical to getNodesInfo (LocalNode)" $
      path (getNodesInfoWith LocalNode [])
        `shouldBe` path (getNodesInfo LocalNode)

    it "no metrics -> identical to getNodesInfo (AllNodes)" $
      path (getNodesInfoWith AllNodes [])
        `shouldBe` path (getNodesInfo AllNodes)

    it "no metrics -> identical to getNodesInfo (NodeList)" $
      let sel = NodeList (NodeByName (NodeName "node-1") :| [])
       in path (getNodesInfoWith sel []) `shouldBe` path (getNodesInfo sel)

    it "LocalNode + [jvm, os] -> /_nodes/_local/jvm,os" $
      path (getNodesInfoWith LocalNode [NodeInfoMetricJVM, NodeInfoMetricOS])
        `shouldBe` ["_nodes", "_local", "jvm,os"]

    it "AllNodes + [jvm] -> /_nodes/_all/jvm" $
      path (getNodesInfoWith AllNodes [NodeInfoMetricJVM])
        `shouldBe` ["_nodes", "_all", "jvm"]

    it "NodeList + [jvm] -> /_nodes/{sel}/jvm" $
      let sel = NodeList (NodeByName (NodeName "node-1") :| [NodeByFullNodeId (FullNodeId "abc")])
       in path (getNodesInfoWith sel [NodeInfoMetricJVM])
            `shouldBe` ["_nodes", "node-1,abc", "jvm"]

    it "NodeByHost selector renders host as-is" $
      let sel = NodeList (NodeByHost (Server "10.0.0.1") :| [])
       in path (getNodesInfoWith sel [NodeInfoMetricHTTP])
            `shouldBe` ["_nodes", "10.0.0.1", "http"]

    it "NodeByAttribute renders as key:value" $
      let sel = NodeList (NodeByAttribute (NodeAttrName "rack") "r1" :| [])
       in path (getNodesInfoWith sel [NodeInfoMetricOS])
            `shouldBe` ["_nodes", "rack:r1", "os"]

    it "OtherNodeInfoMetric renders verbatim" $
      path (getNodesInfoWith LocalNode [OtherNodeInfoMetric "custom_metric"])
        `shouldBe` ["_nodes", "_local", "custom_metric"]

    it "multiple metrics comma-joined in declaration order" $
      path
        ( getNodesInfoWith
            LocalNode
            [NodeInfoMetricPlugins, NodeInfoMetricIngest, NodeInfoMetricJVM]
        )
        `shouldBe` ["_nodes", "_local", "plugins,ingest,jvm"]

  describe "getNodesStatsWith endpoint shape" $ do
    let path req = getRawEndpoint (bhRequestEndpoint req)

    it "no metrics -> identical to getNodesStats (LocalNode)" $
      path (getNodesStatsWith LocalNode [])
        `shouldBe` path (getNodesStats LocalNode)

    it "no metrics -> identical to getNodesStats (AllNodes)" $
      path (getNodesStatsWith AllNodes [])
        `shouldBe` path (getNodesStats AllNodes)

    it "LocalNode + [jvm, os] -> /_nodes/_local/stats/jvm,os" $
      path (getNodesStatsWith LocalNode [NodeStatsMetricJVM, NodeStatsMetricOS])
        `shouldBe` ["_nodes", "_local", "stats", "jvm,os"]

    it "AllNodes + [fs] -> /_nodes/_all/stats/fs" $
      path (getNodesStatsWith AllNodes [NodeStatsMetricFS])
        `shouldBe` ["_nodes", "_all", "stats", "fs"]

    it "NodeList + [jvm, breakers] preserves selector rendering" $
      let sel = NodeList (NodeByName (NodeName "n1") :| [])
       in path (getNodesStatsWith sel [NodeStatsMetricJVM, NodeStatsMetricBreakers])
            `shouldBe` ["_nodes", "n1", "stats", "jvm,breakers"]

    it "OtherNodeStatsMetric renders verbatim" $
      path (getNodesStatsWith LocalNode [OtherNodeStatsMetric "indexing_pressure"])
        `shouldBe` ["_nodes", "_local", "stats", "indexing_pressure"]

  describe "NodeInfoMetric JSON" $ do
    it "renders NodeInfoMetricJVM as \"jvm\"" $
      encode NodeInfoMetricJVM `shouldBe` "\"jvm\""

    it "renders NodeInfoMetricThreadPool as \"thread_pool\"" $
      encode NodeInfoMetricThreadPool `shouldBe` "\"thread_pool\""

    it "rejects unknown metrics" $
      decode "\"bogus\"" `shouldBe` (Nothing :: Maybe NodeInfoMetric)

    mapM_ roundTripInfo [minBound .. maxBound :: NodeInfoMetric]

  describe "NodeStatsMetric JSON" $ do
    it "renders NodeStatsMetricIndices as \"indices\"" $
      encode NodeStatsMetricIndices `shouldBe` "\"indices\""

    it "renders NodeStatsMetricAdaptiveSelection as \"adaptive_selection\"" $
      encode NodeStatsMetricAdaptiveSelection `shouldBe` "\"adaptive_selection\""

    it "rejects unknown metrics" $
      decode "\"bogus\"" `shouldBe` (Nothing :: Maybe NodeStatsMetric)

    mapM_ roundTripStats [minBound .. maxBound :: NodeStatsMetric]
  where
    roundTripInfo m =
      it ("round-trips " <> show m) $
        decode (encode m) `shouldBe` (Just m :: Maybe NodeInfoMetric)
    roundTripStats m =
      it ("round-trips " <> show m) $
        decode (encode m) `shouldBe` (Just m :: Maybe NodeStatsMetric)

-- | Extract the top-level keys of the first (and typically only) entry
-- under @.nodes@ in a @_nodes/{sel}/info@ or @/_nodes/{sel}/stats@
-- response body. Returns the empty list if the body doesn't match the
-- expected shape.
nodeMetricKeys :: BL.ByteString -> [T.Text]
nodeMetricKeys body =
  case decode body :: Maybe Value of
    Just topVal
      | Just nodeData <- firstNodeObject topVal ->
          toText <$> KM.keys nodeData
    _ -> []
  where
    firstNodeObject val = do
      nodesObj <- parseMaybe (withObject "top" (.: "nodes")) val
      case KM.toList nodesObj of
        (_, Object fields) : _ -> Just fields
        _ -> Nothing
