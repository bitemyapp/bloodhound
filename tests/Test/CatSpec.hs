{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.CatSpec (spec) where

import Control.Monad.Catch (bracket_)
import qualified Data.Aeson.KeyMap as KM
import qualified Database.Bloodhound.Common.Client as Client
import TestsUtils.Common
import TestsUtils.Import
import Prelude

-- Pure rendering + decoding tests for the cat indices option type and
-- response row. Mirrors the structure of "Test.ClusterHealthSpec": a
-- "URI rendering" describe block that does not need a running ES, plus
-- a JSON-parsing describe block driven by realistic cat wire payloads.
spec :: Spec
spec = do
  -- ------------------------------------------------------------------ --
  -- catIndicesOptionsParams: pure URI rendering (no ES required)        --
  -- ------------------------------------------------------------------ --
  describe "catIndicesOptionsParams URI rendering" $ do
    it "defaultCatIndicesOptions emits only format=json" $
      catIndicesOptionsParams defaultCatIndicesOptions
        `shouldBe` [("format", Just "json")]

    it "renders bytes via catBytesSizeText" $ do
      let opts = defaultCatIndicesOptions {catoBytes = Just CatBytesKb}
      catIndicesOptionsParams opts
        `shouldContain` [("bytes", Just "kb")]

    it "renders columns (h) as a comma-joined list" $ do
      let opts =
            defaultCatIndicesOptions
              { catoColumns = Just (CatColIndex :| [CatColDocsCount, CatColStoreSize])
              }
      catIndicesOptionsParams opts
        `shouldContain` [("h", Just "index,docs.count,store.size")]

    it "renders unknown columns verbatim" $ do
      let opts =
            defaultCatIndicesOptions
              { catoColumns = Just (CatColOther "rep.throttle.time" :| [])
              }
      catIndicesOptionsParams opts
        `shouldContain` [("h", Just "rep.throttle.time")]

    it "renders expand_wildcards as a comma-joined list" $ do
      let opts =
            defaultCatIndicesOptions
              { catoExpandWildcards = Just (ExpandWildcardsOpen :| [ExpandWildcardsClosed])
              }
      catIndicesOptionsParams opts
        `shouldContain` [("expand_wildcards", Just "open,closed")]

    it "renders health via catHealthFilterText" $ do
      let opts = defaultCatIndicesOptions {catoHealth = Just CatHealthFilterYellow}
      catIndicesOptionsParams opts
        `shouldContain` [("health", Just "yellow")]

    it "renders booleans as true/false" $ do
      let opts =
            defaultCatIndicesOptions
              { catoHelp = Just True,
                catoIncludeUnloadedSegments = Just False,
                catoLocal = Just True,
                catoPri = Just False,
                catoVerbose = Just True
              }
      let ps = catIndicesOptionsParams opts
      ps `shouldContain` [("help", Just "true")]
      ps `shouldContain` [("include_unloaded_segments", Just "false")]
      ps `shouldContain` [("local", Just "true")]
      ps `shouldContain` [("pri", Just "false")]
      ps `shouldContain` [("v", Just "true")]

    it "renders master_timeout via timeUnitsSuffix" $ do
      let opts = defaultCatIndicesOptions {catoMasterTimeout = Just (TimeUnitSeconds, 30)}
      catIndicesOptionsParams opts
        `shouldContain` [("master_timeout", Just "30s")]

    it "renders sort specs as comma-joined column[:direction] terms" $ do
      let opts =
            defaultCatIndicesOptions
              { catoSort =
                  Just
                    ( CatSortSpec CatColDocsCount (Just CatSortDesc)
                        :| [CatSortSpec CatColIndex Nothing]
                    )
              }
      catIndicesOptionsParams opts
        `shouldContain` [("s", Just "docs.count:desc,index")]

  -- ------------------------------------------------------------------ --
  -- Renderer sanity for the leaf sum types                             --
  -- ------------------------------------------------------------------ --
  describe "CatBytesSize rendering" $
    it "covers every documented unit" $
      map
        catBytesSizeText
        [ CatBytesBytes,
          CatBytesK,
          CatBytesKb,
          CatBytesM,
          CatBytesMb,
          CatBytesG,
          CatBytesGb,
          CatBytesT,
          CatBytesTb,
          CatBytesP,
          CatBytesPb
        ]
        `shouldBe` ["b", "k", "kb", "m", "mb", "g", "gb", "t", "tb", "p", "pb"]

  -- ------------------------------------------------------------------ --
  -- CatIndicesRow JSON decoding                                         --
  -- ------------------------------------------------------------------ --
  describe "CatIndicesRow FromJSON" $ do
    let fullRow =
          "{\
          \  \"health\":\"green\",\
          \  \"status\":\"open\",\
          \  \"index\":\"bloodhound-tests-cat\",\
          \  \"uuid\":\"XYZ123\",\
          \  \"pri\":\"1\",\
          \  \"rep\":\"1\",\
          \  \"docs.count\":\"42\",\
          \  \"docs.deleted\":\"3\",\
          \  \"store.size\":\"5kb\",\
          \  \"pri.store.size\":\"5kb\",\
          \  \"dataset\":\"time-series\"\
          \}"
        minimalRow =
          "{\
          \  \"index\":\"bloodhound-tests-cat\"\
          \}"
        subsetRow =
          "{\
          \  \"index\":\"bloodhound-tests-cat\",\
          \  \"docs.count\":\"100\",\
          \  \"docs.deleted\":\"0\"\
          \}"
        fractionalRow =
          "{\
          \  \"index\":\"bloodhound-tests-cat\",\
          \  \"store.size\":\"5.2gb\",\
          \  \"pri.store.size\":\"5.2gb\"\
          \}"
        bareRow =
          "{\
          \  \"index\":\"bloodhound-tests-cat\",\
          \  \"store.size\":\"208\",\
          \  \"pri.store.size\":\"208\"\
          \}"
        unknownStatusRow =
          "{\
          \  \"index\":\"bloodhound-tests-cat\",\
          \  \"status\":\"warm\"\
          \}"
        extraColumnRow =
          "{\
          \  \"index\":\"bloodhound-tests-cat\",\
          \  \"memory.total\":\"1gb\"\
          \}"
        badUnitRow =
          "{\
          \  \"index\":\"bloodhound-tests-cat\",\
          \  \"store.size\":\"5qb\"\
          \}"

    it "parses a fully-populated default row" $
      case parseEither parseJSON =<< eitherDecode fullRow :: Either String CatIndicesRow of
        Right row -> do
          cirHealth row `shouldBe` Just CatIndexHealthGreen
          cirStatus row `shouldBe` Just CatIndexStatusOpen
          cirIndex row `shouldBe` [qqIndexName|bloodhound-tests-cat|]
          cirUuid row `shouldBe` Just "XYZ123"
          cirPrimaryShards row `shouldBe` Just 1
          cirReplicaCount row `shouldBe` Just 1
          cirDocsCount row `shouldBe` Just 42
          cirDocsDeleted row `shouldBe` Just 3
          cirStoreSize row `shouldBe` Just (Bytes 5, CatBytesKb)
          cirPrimaryStoreSize row `shouldBe` Just (Bytes 5, CatBytesKb)
          cirDataset row `shouldBe` Just "time-series"
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "parses a minimal row containing only `index`" $
      case parseEither parseJSON =<< eitherDecode minimalRow :: Either String CatIndicesRow of
        Right row -> do
          cirIndex row `shouldBe` [qqIndexName|bloodhound-tests-cat|]
          cirHealth row `shouldBe` Nothing
          cirStatus row `shouldBe` Nothing
          cirDocsCount row `shouldBe` Nothing
          cirStoreSize row `shouldBe` Nothing
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "parses a column-subset row (as produced by h=index,docs.count,docs.deleted)" $
      case parseEither parseJSON =<< eitherDecode subsetRow :: Either String CatIndicesRow of
        Right row -> do
          cirIndex row `shouldBe` [qqIndexName|bloodhound-tests-cat|]
          cirDocsCount row `shouldBe` Just 100
          cirDocsDeleted row `shouldBe` Just 0
          cirStoreSize row `shouldBe` Nothing
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "rounds fractional magnitudes to the nearest whole byte" $
      case parseEither parseJSON =<< eitherDecode fractionalRow :: Either String CatIndicesRow of
        Right row -> do
          cirStoreSize row `shouldBe` Just (Bytes 5, CatBytesGb)
          cirPrimaryStoreSize row `shouldBe` Just (Bytes 5, CatBytesGb)
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "treats a bare number as CatBytesBytes" $
      case parseEither parseJSON =<< eitherDecode bareRow :: Either String CatIndicesRow of
        Right row ->
          cirStoreSize row `shouldBe` Just (Bytes 208, CatBytesBytes)
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "preserves unknown status values via CatIndexStatusOther" $
      case parseEither parseJSON =<< eitherDecode unknownStatusRow :: Either String CatIndicesRow of
        Right row -> cirStatus row `shouldBe` Just (CatIndexStatusOther "warm")
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "captures unknown columns verbatim in cirOther" $
      case parseEither parseJSON =<< eitherDecode extraColumnRow :: Either String CatIndicesRow of
        Right row ->
          -- 'cirOther' is the original JSON object with every key the
          -- server sent, including ones we model and ones we don't.
          case cirOther row of
            Object o -> KM.keys o `shouldContain` ["index", "memory.total"]
            _ -> expectationFailure "expected cirOther to be an Object"
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "rejects an unrecognised byte-size suffix" $
      case parseEither parseJSON =<< eitherDecode badUnitRow :: Either String CatIndicesRow of
        Right row -> expectationFailure ("expected parse failure, got " <> show row)
        Left _ -> return ()

    -- Defensive coverage: if OpenSearch emits a native JSON number for
    -- an integer column (instead of the usual string), the parser
    -- should still succeed by stringifying the integer-valued
    -- Scientific without a trailing ".0". See 'parseAsString'.
    it "tolerates a native JSON number for an integer column" $
      case parseEither parseJSON =<< eitherDecode "{\"index\":\"x\",\"docs.count\":42}" :: Either String CatIndicesRow of
        Right row -> cirDocsCount row `shouldBe` Just 42
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "tolerates a native JSON number for store.size (treated as bare bytes)" $
      case parseEither parseJSON =<< eitherDecode "{\"index\":\"x\",\"store.size\":208}" :: Either String CatIndicesRow of
        Right row -> cirStoreSize row `shouldBe` Just (Bytes 208, CatBytesBytes)
        Left e -> expectationFailure ("expected parse, got " <> e)

  -- ------------------------------------------------------------------ --
  -- catSizeInBytes                                                     --
  -- ------------------------------------------------------------------ --
  describe "catSizeInBytes" $ do
    it "treats bare bytes as identity" $
      catSizeInBytes (Bytes 208, CatBytesBytes) `shouldBe` Bytes 208

    it "applies the base-10 multiplier for k/m/g" $ do
      catSizeInBytes (Bytes 5, CatBytesK) `shouldBe` Bytes 5000
      catSizeInBytes (Bytes 5, CatBytesM) `shouldBe` Bytes 5000000
      catSizeInBytes (Bytes 5, CatBytesG) `shouldBe` Bytes 5000000000

    it "applies the base-2 multiplier for kb/mb/gb" $ do
      catSizeInBytes (Bytes 5, CatBytesKb) `shouldBe` Bytes 5120
      catSizeInBytes (Bytes 5, CatBytesMb) `shouldBe` Bytes 5242880
      catSizeInBytes (Bytes 5, CatBytesGb) `shouldBe` Bytes 5368709120

  -- ------------------------------------------------------------------ --
  -- Smoke test against a real backend (mirrors Test.ClusterHealthSpec) --
  -- ------------------------------------------------------------------ --
  describe "catIndicesWith integration" $ do
    it "returns a row for an index we just created" $
      withTestEnv $
        withCatIndex [qqIndexName|bloodhound-tests-cat-indices|] $ \idx -> do
          rows <- Client.catIndicesWith defaultCatIndicesOptions
          liftIO $
            case filter ((== idx) . cirIndex) rows of
              (row : _) -> do
                cirIndex row `shouldBe` idx
                cirStatus row `shouldSatisfy` (`elem` [Just CatIndexStatusOpen, Just CatIndexStatusClosed])
              [] ->
                expectationFailure "expected at least one row for the freshly-created index"

    it "honours the h= parameter and leaves unrequested columns absent" $
      withTestEnv $
        withCatIndex [qqIndexName|bloodhound-tests-cat-indices-col|] $ \idx -> do
          let opts =
                defaultCatIndicesOptions
                  { catoColumns = Just (CatColIndex :| [CatColDocsCount])
                  }
          rows <- Client.catIndicesWith opts
          liftIO $
            case filter ((== idx) . cirIndex) rows of
              (row : _) -> do
                cirIndex row `shouldBe` idx
                cirDocsCount row `shouldSatisfy` isJust
                -- Columns we did not request should be absent:
                cirHealth row `shouldBe` Nothing
                cirUuid row `shouldBe` Nothing
                cirStoreSize row `shouldBe` Nothing
              [] ->
                expectationFailure "expected at least one row for the freshly-created index"

  -- ------------------------------------------------------------------ --
  -- catAliasesOptionsParams: pure URI rendering (no ES required)        --
  -- ------------------------------------------------------------------ --
  describe "catAliasesOptionsParams URI rendering" $ do
    it "defaultCatAliasesOptions emits only format=json" $
      catAliasesOptionsParams defaultCatAliasesOptions
        `shouldBe` [("format", Just "json")]

    it "renders columns (h) as a comma-joined list" $ do
      let opts =
            defaultCatAliasesOptions
              { caaColumns = Just (CatAliasColAlias :| [CatAliasColIndex, CatAliasColIsWriteIndex])
              }
      catAliasesOptionsParams opts
        `shouldContain` [("h", Just "alias,index,is_write_index")]

    it "renders unknown columns verbatim" $ do
      let opts =
            defaultCatAliasesOptions
              { caaColumns = Just (CatAliasColOther "ts" :| [])
              }
      catAliasesOptionsParams opts
        `shouldContain` [("h", Just "ts")]

    it "renders expand_wildcards as a comma-joined list" $ do
      let opts =
            defaultCatAliasesOptions
              { caaExpandWildcards = Just (ExpandWildcardsOpen :| [ExpandWildcardsClosed])
              }
      catAliasesOptionsParams opts
        `shouldContain` [("expand_wildcards", Just "open,closed")]

    it "renders booleans as true/false" $ do
      let opts =
            defaultCatAliasesOptions
              { caaHelp = Just True,
                caaLocal = Just False,
                caaVerbose = Just True
              }
      let ps = catAliasesOptionsParams opts
      ps `shouldContain` [("help", Just "true")]
      ps `shouldContain` [("local", Just "false")]
      ps `shouldContain` [("v", Just "true")]

    it "renders master_timeout via timeUnitsSuffix" $ do
      let opts = defaultCatAliasesOptions {caaMasterTimeout = Just (TimeUnitSeconds, 30)}
      catAliasesOptionsParams opts
        `shouldContain` [("master_timeout", Just "30s")]

    it "renders sort specs as comma-joined column[:direction] terms" $ do
      let opts =
            defaultCatAliasesOptions
              { caaSort =
                  Just
                    ( CatAliasesSortSpec CatAliasColAlias (Just CatSortDesc)
                        :| [CatAliasesSortSpec CatAliasColIndex Nothing]
                    )
              }
      catAliasesOptionsParams opts
        `shouldContain` [("s", Just "alias:desc,index")]

  -- ------------------------------------------------------------------ --
  -- Renderer sanity for the leaf sum types                             --
  -- ------------------------------------------------------------------ --
  describe "catAliasesColumnText rendering" $
    it "covers every documented column" $
      map
        catAliasesColumnText
        [ CatAliasColAlias,
          CatAliasColIndex,
          CatAliasColFilter,
          CatAliasColRoutingIndex,
          CatAliasColRoutingSearch,
          CatAliasColIsWriteIndex
        ]
        `shouldBe` ["alias", "index", "filter", "routing.index", "routing.search", "is_write_index"]

  describe "catAliasesIsWriteIndexToText / FromText round-trip" $ do
    it "encodes Nothing as \"-\"" $
      catAliasesIsWriteIndexToText Nothing `shouldBe` "-"
    it "encodes Just True / Just False as \"true\" / \"false\"" $ do
      catAliasesIsWriteIndexToText (Just True) `shouldBe` "true"
      catAliasesIsWriteIndexToText (Just False) `shouldBe` "false"
    it "round-trips every documented sentinel through FromText" $ do
      catAliasesIsWriteIndexFromText "-" `shouldBe` Just Nothing
      catAliasesIsWriteIndexFromText "true" `shouldBe` Just (Just True)
      catAliasesIsWriteIndexFromText "false" `shouldBe` Just (Just False)
    it "rejects unknown sentinels" $
      catAliasesIsWriteIndexFromText "maybe" `shouldBe` Nothing

  -- ------------------------------------------------------------------ --
  -- CatAliasesRow JSON decoding                                         --
  -- ------------------------------------------------------------------ --
  describe "CatAliasesRow FromJSON" $ do
    let fullRow =
          "{\
          \  \"alias\":\"bloodhound-tests-cat-alias-full\",\
          \  \"index\":\"bloodhound-tests-cat-aliases-src\",\
          \  \"filter\":\"*-*\",\
          \  \"routing.index\":\"1\",\
          \  \"routing.search\":\"2\",\
          \  \"is_write_index\":\"true\"\
          \}"
        minimalRow =
          "{\
          \  \"alias\":\"bloodhound-tests-cat-alias-min\",\
          \  \"index\":\"bloodhound-tests-cat-aliases-src\"\
          \}"
        noWriteIndexRow =
          "{\
          \  \"alias\":\"bloodhound-tests-cat-alias-nowrite\",\
          \  \"index\":\"bloodhound-tests-cat-aliases-src\",\
          \  \"is_write_index\":\"-\"\
          \}"
        falseWriteIndexRow =
          "{\
          \  \"alias\":\"bloodhound-tests-cat-alias-false\",\
          \  \"index\":\"bloodhound-tests-cat-aliases-src\",\
          \  \"is_write_index\":\"false\"\
          \}"
        nativeBoolRow =
          "{\
          \  \"alias\":\"bloodhound-tests-cat-alias-native\",\
          \  \"index\":\"bloodhound-tests-cat-aliases-src\",\
          \  \"is_write_index\":true\
          \}"
        extraColumnRow =
          "{\
          \  \"alias\":\"bloodhound-tests-cat-alias-extra\",\
          \  \"index\":\"bloodhound-tests-cat-aliases-src\",\
          \  \"ts\":\"1700000000000\"\
          \}"
        badWriteIndexRow =
          "{\
          \  \"alias\":\"bloodhound-tests-cat-alias-bad\",\
          \  \"index\":\"bloodhound-tests-cat-aliases-src\",\
          \  \"is_write_index\":\"maybe\"\
          \}"

    it "parses a fully-populated default row" $
      case parseEither parseJSON =<< eitherDecode fullRow :: Either String CatAliasesRow of
        Right row -> do
          carAlias row `shouldBe` [qqIndexName|bloodhound-tests-cat-alias-full|]
          carIndex row `shouldBe` [qqIndexName|bloodhound-tests-cat-aliases-src|]
          carFilter row `shouldBe` Just "*-*"
          carRoutingIndex row `shouldBe` Just "1"
          carRoutingSearch row `shouldBe` Just "2"
          carIsWriteIndex row `shouldBe` Just True
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "parses a minimal row containing only alias and index" $
      case parseEither parseJSON =<< eitherDecode minimalRow :: Either String CatAliasesRow of
        Right row -> do
          carAlias row `shouldBe` [qqIndexName|bloodhound-tests-cat-alias-min|]
          carIndex row `shouldBe` [qqIndexName|bloodhound-tests-cat-aliases-src|]
          carFilter row `shouldBe` Nothing
          carRoutingIndex row `shouldBe` Nothing
          carRoutingSearch row `shouldBe` Nothing
          carIsWriteIndex row `shouldBe` Nothing
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "decodes the \"-\" sentinel for is_write_index as Nothing" $
      case parseEither parseJSON =<< eitherDecode noWriteIndexRow :: Either String CatAliasesRow of
        Right row -> carIsWriteIndex row `shouldBe` Nothing
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "decodes \"false\" for is_write_index as Just False" $
      case parseEither parseJSON =<< eitherDecode falseWriteIndexRow :: Either String CatAliasesRow of
        Right row -> carIsWriteIndex row `shouldBe` Just False
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "tolerates a native JSON bool for is_write_index" $
      case parseEither parseJSON =<< eitherDecode nativeBoolRow :: Either String CatAliasesRow of
        Right row -> carIsWriteIndex row `shouldBe` Just True
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "captures unknown columns verbatim in carOther" $
      case parseEither parseJSON =<< eitherDecode extraColumnRow :: Either String CatAliasesRow of
        Right row ->
          case carOther row of
            Object o -> KM.keys o `shouldContain` ["alias", "index", "ts"]
            _ -> expectationFailure "expected carOther to be an Object"
        Left e -> expectationFailure ("expected parse, got " <> e)

    it "rejects an unrecognised is_write_index string" $
      case parseEither parseJSON =<< eitherDecode badWriteIndexRow :: Either String CatAliasesRow of
        Right row -> expectationFailure ("expected parse failure, got " <> show row)
        Left _ -> return ()

  -- ------------------------------------------------------------------ --
  -- catAliasesWith integration (live ES)                                --
  -- ------------------------------------------------------------------ --
  describe "catAliasesWith integration" $ do
    it "returns a row for an alias we just created"
      $ withTestEnv
      $ withCatAlias
        [qqIndexName|bloodhound-tests-cat-aliases-src|]
        [qqIndexName|bloodhound-tests-cat-alias|]
      $ \idx alias -> do
        rows <- Client.catAliases
        liftIO $
          case filter ((== alias) . carAlias) rows of
            (row : _) -> do
              carAlias row `shouldBe` alias
              carIndex row `shouldBe` idx
              carIsWriteIndex row `shouldSatisfy` isJust
            [] ->
              expectationFailure "expected at least one row for the freshly-created alias"

    it "filters by alias name via the /<alias> path segment"
      $ withTestEnv
      $ withCatAlias
        [qqIndexName|bloodhound-tests-cat-aliases-filter-src|]
        [qqIndexName|bloodhound-tests-cat-alias-filter|]
      $ \_idx alias -> do
        rows <- Client.catAliasesWith (Just (AliasName alias)) defaultCatAliasesOptions
        liftIO $ do
          -- At least one row matches the filter, and every returned
          -- row points at our alias (the path-segment filter narrows
          -- the result to a single name).
          rows `shouldSatisfy` not . null
          map carAlias rows `shouldSatisfy` all (== alias)

    it "honours the h= parameter and leaves unrequested columns absent"
      $ withTestEnv
      $ withCatAlias
        [qqIndexName|bloodhound-tests-cat-aliases-col-src|]
        [qqIndexName|bloodhound-tests-cat-alias-col|]
      $ \idx alias -> do
        let opts =
              defaultCatAliasesOptions
                { caaColumns = Just (CatAliasColAlias :| [CatAliasColIndex])
                }
        rows <- Client.catAliasesWith (Just (AliasName alias)) opts
        liftIO $
          case filter ((== alias) . carAlias) rows of
            (row : _) -> do
              -- Requested columns come back populated:
              carAlias row `shouldBe` alias
              carIndex row `shouldBe` idx
              -- Columns we did not request should be absent:
              carFilter row `shouldBe` Nothing
              carRoutingIndex row `shouldBe` Nothing
              carRoutingSearch row `shouldBe` Nothing
            [] ->
              expectationFailure "expected at least one row for the freshly-created alias"
  where
    -- \| Create a freshly-emptied cat-test index, run the action with
    -- the index name, and delete the index afterwards even if the
    -- action throws (so a failing assertion cannot leak the index into
    -- subsequent runs).
    withCatIndex :: IndexName -> (IndexName -> BH IO a) -> BH IO a
    withCatIndex idx action = bracket_ setup teardown (action idx)
      where
        setup = do
          _ <- tryPerformBHRequest $ deleteIndex idx
          void $
            performBHRequest $
              createIndex
                (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits)
                idx
        teardown = void $ tryPerformBHRequest $ deleteIndex idx

    -- \| Create a freshly-emptied source index and a write-index alias on
    -- top of it, run the action with both names, and tear the alias and
    -- the index down afterwards even if the action throws. Mirrors
    -- 'withCatIndex' but additionally wires up 'createIndexAlias' /
    -- 'deleteIndexAlias' so the @_cat\/aliases@ smoke test always has a
    -- concrete alias to look for.
    withCatAlias :: IndexName -> IndexName -> (IndexName -> IndexName -> BH IO a) -> BH IO a
    withCatAlias idx alias action =
      bracket_ setup teardown (action idx alias)
      where
        aliasName = IndexAliasName alias
        writeCreate = defaultIndexAliasCreate {aliasCreateIsWriteIndex = Just True}
        setup = do
          _ <- tryPerformBHRequest $ deleteIndexAlias aliasName
          _ <- tryPerformBHRequest $ deleteIndex idx
          void $
            performBHRequest $
              createIndex
                (IndexSettings (ShardCount 1) (ReplicaCount 0) defaultIndexMappingsLimits)
                idx
          void $ performBHRequest $ createIndexAlias idx aliasName writeCreate
        teardown = do
          _ <- tryPerformBHRequest $ deleteIndexAlias aliasName
          void $ tryPerformBHRequest $ deleteIndex idx
