{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.OpenSearch3TypedSpec (spec) where

import Data.Aeson
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KM
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Vector qualified as V
import Database.Bloodhound.Client.Cluster qualified as BH
import Database.Bloodhound.OpenSearch3.Index qualified as I
import Database.Bloodhound.OpenSearch3.Requests qualified as R
import Database.Bloodhound.OpenSearch3.Search qualified as S
import Database.Bloodhound.OpenSearch3.Types qualified as OS
import Network.HTTP.Client qualified as HTTP
import Test.Hspec

spec :: Spec
spec = describe "OpenSearch 3 typed requests" $ do
  let index = either (error . show) id (OS.mkIndexName "library")
      other = either (error . show) id (OS.mkIndexName "other")
      q = OS.mkMultiMatchQuery [OS.FieldName "title"] (OS.QueryString "book")
      search = R.mkSearch Nothing Nothing
      assertJSON :: (ToJSON a) => a -> Value -> Expectation
      assertJSON = shouldBe . toJSON
      keyOf :: Value -> Key -> Maybe Value
      keyOf (Object o) k = KM.lookup k o
      keyOf _ _ = Nothing
  it "keeps the existing multi_match encoding and round trips bool_prefix" $ do
    Just (toJSON q) `shouldBe` decode "{\"multi_match\":{\"fields\":[\"title\"],\"query\":\"book\"}}"
    let prefix = q {OS.multiMatchQueryType = Just OS.MultiMatchBoolPrefix}
    decode (encode prefix) `shouldBe` Just prefix
    toJSON OS.MultiMatchBoolPrefix `shouldBe` String "bool_prefix"
  it "encodes fuzzy options without dropping false or zero" $ do
    let opts = OS.MultiMatchOptions (Just OS.FuzzinessAuto) (Just (OS.PrefixLength 0)) (Just False) (Just (OS.Boost 2))
    Just (OS.multiMatchWith opts q) `shouldBe` decode "{\"multi_match\":{\"query\":\"book\",\"fields\":[\"title\"],\"fuzziness\":\"AUTO\",\"prefix_length\":0,\"fuzzy_transpositions\":false,\"boost\":2}}"
  it "keeps literal, raw and case insensitive terms distinct" $ do
    assertJSON (S.term "hidden" (S.BooleanTerm False)) (object ["term" .= object ["hidden" .= False]])
    assertJSON (S.term "rating" (S.RawTerm (Number 1.5))) (object ["term" .= object ["rating" .= (1.5 :: Double)]])
    Just (S.insensitiveTerm "name" "Alice") `shouldBe` decode "{\"term\":{\"name\":{\"value\":\"Alice\",\"case_insensitive\":true}}}"
  it "composes named nested clauses, keyed sub-aggregations and an other bucket" $ do
    let c = S.nested "items" True (S.filtered [S.term "items.id" (S.IntegerTerm 1)])
    S.named "item" c `shouldBe` decode "{\"nested\":{\"path\":\"items\",\"_name\":\"item\",\"ignore_unmapped\":true,\"query\":{\"bool\":{\"filter\":[{\"term\":{\"items.id\":1}}]}}}}"
    S.named "item" (object []) `shouldBe` Nothing
    let bucket = OS.TermsAgg (OS.mkTermsAggregation (OS.FieldName "id"))
    assertJSON (S.KeyedFilters (Map.singleton "x" c) (Map.singleton "ids" bucket) False Nothing) (object ["filters" .= object ["filters" .= object ["x" .= c]], "aggs" .= object ["ids" .= bucket]])
    Just (toJSON (S.KeyedFilters @Value Map.empty Map.empty True (Just "rest"))) `shouldBe` decode "{\"filters\":{\"filters\":{},\"other_bucket\":true,\"other_bucket_key\":\"rest\"}}"
  it "supports fragment sizes, tags and independent field matching" $ do
    let h = (S.fragments (Map.singleton "body" (Just False)) 120 2) {S.ufFragmentTags = Just ("<b>", "</b>"), S.ufNoMatchSize = Just 10}
    Just (toJSON h) `shouldBe` decode "{\"fields\":{\"body\":{\"require_field_match\":false}},\"fragment_size\":120,\"number_of_fragments\":2,\"pre_tags\":[\"<b>\"],\"post_tags\":[\"</b>\"],\"no_match_size\":10}"
  it "preserves explicit pagination and GET bodies" $ do
    let body = S.searchBody search (KM.fromList [("from", Number 7), ("query", toJSON q)])
        req = S.searchByIndex @(OS.SearchResult Value) S.SearchGET index OS.defaultSearchOptions OS.SearchTypeQueryThenFetch body
    OS.bhRequestMethod req `shouldBe` "GET"
    OS.bhRequestBody req `shouldBe` Just (encode body)
    keyOf body "from" `shouldBe` Just (Number 7)
  it "strips implicit from and track_scores unless set explicitly" $ do
    let stripped = S.searchBody search mempty
        forced = S.searchBody search (KM.fromList [("from", Number 0), ("track_scores", Bool False)])
        explicit = S.searchBody (search {OS.from = OS.From 3, OS.trackSortScores = True}) mempty
    keyOf stripped "from" `shouldBe` Nothing
    keyOf stripped "track_scores" `shouldBe` Nothing
    keyOf stripped "size" `shouldBe` Just (Number 10)
    keyOf forced "from" `shouldBe` Just (Number 0)
    keyOf forced "track_scores" `shouldBe` Just (Bool False)
    keyOf explicit "from" `shouldBe` Just (Number 3)
    keyOf explicit "track_scores" `shouldBe` Just (Bool True)
  it "starts a scroll with the requested keep-alive and search options" $ do
    let req = R.getInitialScrollWith @Value index OS.defaultSearchOptions {OS.soAllowPartialSearchResults = Just False} 120 search
        params = OS.getRawEndpointQueries (OS.bhRequestEndpoint req)
    lookup "scroll" params `shouldBe` Just (Just "120s")
    lookup "allow_partial_search_results" params `shouldBe` Just (Just "false")
    OS.bhRequestBody req `shouldBe` OS.bhRequestBody (R.getInitialScroll @Value index search)
  it "treats skipped shards as complete and unallocated or failed shards as incomplete" $ do
    let status s = decode s :: Maybe S.SearchStatus
    fmap S.completeSearch (status "{\"timed_out\":false,\"_shards\":{\"total\":10,\"successful\":4,\"skipped\":6,\"failed\":0}}") `shouldBe` Just True
    fmap S.ssSkippedShards (status "{\"timed_out\":false,\"_shards\":{\"total\":10,\"successful\":4,\"skipped\":6,\"failed\":0}}") `shouldBe` Just 6
    fmap S.completeSearch (status "{\"timed_out\":false,\"_shards\":{\"total\":1,\"successful\":1,\"failed\":0}}") `shouldBe` Just True
    fmap S.completeSearch (status "{\"timed_out\":false,\"_shards\":{\"total\":5,\"successful\":3,\"skipped\":0,\"failed\":0}}") `shouldBe` Just False
    fmap S.completeSearch (status "{\"timed_out\":false,\"terminated_early\":true,\"_shards\":{\"total\":1,\"successful\":1,\"failed\":0}}") `shouldBe` Just False
    S.completeSearch (S.SearchStatus False False 2 1 0 1) `shouldBe` False
    status "{\"error\":{}}" `shouldBe` Nothing
  it "decodes a versioned envelope and requires versions" $ do
    let envelope = decode "{\"timed_out\":false,\"_shards\":{\"total\":1,\"successful\":1,\"failed\":0},\"hits\":{\"total\":{\"value\":1,\"relation\":\"eq\"},\"hits\":[{\"_index\":\"library\",\"_id\":\"1\",\"_version\":9007199254740993,\"_source\":{},\"highlight\":{\"title\":[\"<b>book</b>\"]}}]}}" :: Maybe (S.VersionedSearchResult Text Value)
    fmap S.vsTotal envelope `shouldBe` Just (Just (OS.HitsTotal 1 OS.HTR_EQ))
    fmap (fmap S.vhVersion . S.vsHits) envelope `shouldBe` Just [9007199254740993]
    fmap (fmap (KM.lookup "title" . S.vhHighlights) . S.vsHits) envelope `shouldBe` Just [Just ["<b>book</b>"]]
    (decode "{\"_index\":\"library\",\"_id\":\"1\",\"_source\":{}}" :: Maybe (S.VersionedHit Text Value)) `shouldBe` Nothing
  it "creates settings, mapping and aliases in one request" $ do
    let def = I.Definition (OS.ShardCount 1) (OS.ReplicaCount 0) (Just "1s") (Just "1h") (Just I.Request) (Just (OS.PipelineId "split")) I.Strict ["chunks"] (Just (KM.singleton "live" (object []))) Nothing (Map.singleton "live" (I.ConstantKeyword "yes"))
        params = I.defaultCreateIndexParams {I.cipWaitForActiveShards = Just OS.AllActiveShards, I.cipMasterTimeout = Just (OS.TimeUnitMinutes, 1)}
        req = I.createIndexWithDefinition params index def
    (OS.bhRequestBody req >>= decode) `shouldBe` (decode "{\"settings\":{\"index.gc_deletes\":\"1h\",\"index.translog.durability\":\"request\",\"index.default_pipeline\":\"split\",\"number_of_shards\":1,\"number_of_replicas\":0,\"refresh_interval\":\"1s\"},\"mappings\":{\"dynamic\":\"strict\",\"_source\":{\"excludes\":[\"chunks\"]},\"properties\":{\"live\":{\"type\":\"constant_keyword\",\"value\":\"yes\"}}},\"aliases\":{\"live\":{}}}" :: Maybe Value)
    lookup "wait_for_active_shards" (OS.getRawEndpointQueries (OS.bhRequestEndpoint req)) `shouldBe` Just (Just "all")
    lookup "master_timeout" (OS.getRawEndpointQueries (OS.bhRequestEndpoint req)) `shouldBe` Just (Just "1m")
    decode "{\"acknowledged\":true,\"shards_acknowledged\":false,\"index\":\"library\"}" `shouldBe` Just (I.CreateIndexReceipt True False "library")
  it "encodes the numeric, ip, geo_point, binary and knn_vector field types" $ do
    let props :: I.Properties
        props =
          Map.fromList
            [ ("f", I.FloatField Nothing),
              ("d", I.DoubleField (Just False)),
              ("ip", I.IpField),
              ("pin", I.GeoPointField),
              ("blob", I.BinaryField),
              ("vec", I.KnnVectorField 4)
            ]
    Just (toJSON props) `shouldBe` decode "{\"f\":{\"type\":\"float\"},\"d\":{\"type\":\"double\",\"coerce\":false},\"ip\":{\"type\":\"ip\"},\"pin\":{\"type\":\"geo_point\"},\"blob\":{\"type\":\"binary\"},\"vec\":{\"type\":\"knn_vector\",\"dimension\":4}}"
  it "looks up settings by the exact key in nested and flat shapes" $ do
    let nested = object ["library" .= object ["settings" .= object ["index" .= object ["uuid" .= String "id", "gc_deletes" .= String "1h"]]]]
        flat = object ["library" .= object ["settings" .= object ["index.uuid" .= String "id", "index.gc_deletes" .= String "1h"]]]
    I.physicalIndexSettings "library" nested `shouldBe` Just (I.PhysicalIndex "id" (Just "1h"))
    I.physicalIndexSettings "library" flat `shouldBe` Just (I.PhysicalIndex "id" (Just "1h"))
    I.physicalIndexSettings "library" (object ["library" .= object ["settings" .= object ["index" .= object ["uuid" .= String "id"]]]]) `shouldBe` Just (I.PhysicalIndex "id" Nothing)
    I.physicalIndexSettings "other" nested `shouldBe` Nothing
  it "rejects fixed_char_length parameters the server rejects" $ do
    I.mkFixedCharLength 0 0.1 100 `shouldBe` Left "fixed_char_length: char_limit must be at least 1"
    I.mkFixedCharLength 500 0.6 100 `shouldBe` Left "fixed_char_length: overlap_rate must be between 0 and 0.5"
    I.mkFixedCharLength 500 (-0.1) 100 `shouldBe` Left "fixed_char_length: overlap_rate must be between 0 and 0.5"
    case I.mkFixedCharLength 500 0.1 (-1) of
      Left e -> expectationFailure (show e)
      Right fc -> Just (toJSON (I.textChunkingPipeline (Map.singleton "body" "chunks") fc True)) `shouldBe` decode "{\"processors\":[{\"text_chunking\":{\"field_map\":{\"body\":\"chunks\"},\"algorithm\":{\"fixed_char_length\":{\"char_limit\":500,\"overlap_rate\":0.1,\"max_chunk_limit\":-1}},\"ignore_missing\":true}}]}"
  it "forces bulk operations onto the path index" $ do
    let ops = V.singleton (OS.BulkDelete index (OS.DocId "1") [])
    case I.bulkByIndex index OS.defaultBulkSettings ops of
      Left e -> expectationFailure (show e)
      Right req -> do
        OS.bhRequestBody req `shouldBe` Just (R.encodeBulkOperations ops)
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        let env = BH.mkBHEnv (OS.Server "http://localhost:9200") manager
        http <- BH.mkHttpRequest env req
        HTTP.path http `shouldBe` "/library/_bulk"
        lookup "Content-Type" (HTTP.requestHeaders http) `shouldBe` Just "application/x-ndjson"
        regular <- BH.mkHttpRequest env (R.searchByIndex @Value index search)
        lookup "Content-Type" (HTTP.requestHeaders regular) `shouldBe` Just "application/json"
    either id (const "") (I.bulkByIndex index OS.defaultBulkSettings (V.singleton (OS.BulkDelete other (OS.DocId "1") []))) `shouldBe` "bulkByIndex: operation targets index \"other\" instead of \"library\""
