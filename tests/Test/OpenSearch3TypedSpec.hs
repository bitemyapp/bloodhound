{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Test.OpenSearch3TypedSpec (spec) where

import Data.Aeson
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
      q = OS.mkMultiMatchQuery [OS.FieldName "title"] (OS.QueryString "book")
      search = R.mkSearch Nothing Nothing
      assertJSON :: (ToJSON a) => a -> Value -> Expectation
      assertJSON = shouldBe . toJSON
  it "keeps the existing multi_match encoding and round trips bool_prefix" $ do
    OS.multiMatchWith OS.defaultMultiMatchOptions q `shouldBe` toJSON q
    let prefix = q {OS.multiMatchQueryType = Just OS.MultiMatchBoolPrefix}
    decode (encode prefix) `shouldBe` Just prefix
    toJSON OS.MultiMatchBoolPrefix `shouldBe` String "bool_prefix"
  it "encodes fuzzy options without dropping false or zero" $ do
    let opts = OS.MultiMatchOptions (Just OS.FuzzinessAuto) (Just (OS.PrefixLength 0)) (Just False) (Just (OS.Boost 2))
    Just (OS.multiMatchWith opts q) `shouldBe` decode "{\"multi_match\":{\"query\":\"book\",\"fields\":[\"title\"],\"fuzziness\":\"AUTO\",\"prefix_length\":0,\"fuzzy_transpositions\":false,\"boost\":2}}"
  it "keeps literal booleans distinct from text and encodes case insensitive terms" $ do
    assertJSON (S.term "hidden" (S.BooleanTerm False)) (object ["term" .= object ["hidden" .= False]])
    Just (S.insensitiveTerm "name" "Alice") `shouldBe` decode "{\"term\":{\"name\":{\"value\":\"Alice\",\"case_insensitive\":true}}}"
  it "composes named nested clauses and keyed sub-aggregations" $ do
    let c = S.nested "items" True (S.filtered [S.term "items.id" (S.IntegerTerm 1)])
    S.named "item" c `shouldBe` decode "{\"nested\":{\"path\":\"items\",\"_name\":\"item\",\"ignore_unmapped\":true,\"query\":{\"bool\":{\"filter\":[{\"term\":{\"items.id\":1}}]}}}}"
    S.named "item" (object []) `shouldBe` Nothing
    let bucket = OS.TermsAgg (OS.mkTermsAggregation (OS.FieldName "id"))
    assertJSON (S.KeyedFilters (Map.singleton "x" c) (Map.singleton "ids" bucket)) (object ["filters" .= object ["filters" .= object ["x" .= c]], "aggs" .= object ["ids" .= bucket]])
  it "supports fragment sizes, tags and independent field matching" $ do
    let h = (S.fragments (Map.singleton "body" (Just False)) 120 2) {S.fragmentTags = Just ("<b>", "</b>"), S.noMatchSize = Just 10}
    Just (toJSON h) `shouldBe` decode "{\"fields\":{\"body\":{\"require_field_match\":false}},\"fragment_size\":120,\"number_of_fragments\":2,\"pre_tags\":[\"<b>\"],\"post_tags\":[\"</b>\"],\"no_match_size\":10}"
  it "preserves explicit pagination and GET bodies" $ do
    let body = S.searchBody search (KM.fromList [("from", Number 7), ("query", toJSON q)])
        req = S.searchByIndex @Value S.SearchGET index OS.defaultSearchOptions OS.SearchTypeQueryThenFetch body
    OS.bhRequestMethod req `shouldBe` "GET"
    OS.bhRequestBody req `shouldBe` Just (encode body)
    case body of
      Object o -> KM.lookup "from" o `shouldBe` Just (Number 7)
      _ -> expectationFailure "Expected object"
  it "preserves search options when starting a scroll" $ do
    let req = S.initialScroll @Value "2m" index OS.defaultSearchOptions {OS.soAllowPartialSearchResults = Just False} search
        params = OS.getRawEndpointQueries (OS.bhRequestEndpoint req)
    lookup "scroll" params `shouldBe` Just (Just "2m")
    lookup "allow_partial_search_results" params `shouldBe` Just (Just "false")
  it "detects early termination and partial shards" $ do
    let status = decode "{\"timed_out\":false,\"terminated_early\":true,\"_shards\":{\"total\":1,\"successful\":1,\"failed\":0}}"
    fmap S.completeSearch status `shouldBe` Just False
    S.completeSearch (S.SearchStatus False False 2 1 1) `shouldBe` False
  it "requires versions and preserves integers above 2^53" $ do
    let hit = decode "{\"_index\":\"library\",\"_id\":\"1\",\"_source\":{},\"_version\":9007199254740993}" :: Maybe (S.VersionedHit Text Value)
    fmap S.hitVersion hit `shouldBe` Just 9007199254740993
    (decode "{\"_index\":\"library\",\"_id\":\"1\",\"_source\":{}}" :: Maybe (S.VersionedHit Text Value)) `shouldBe` Nothing
  it "creates settings and mapping in one request" $ do
    let def = I.Definition (OS.ShardCount 1) (OS.ReplicaCount 0) (Just "1s") (Just "1h") (Just I.Request) (Just (OS.PipelineId "split")) I.Strict ["chunks"] Nothing (Map.singleton "live" (I.ConstantKeyword "yes"))
        req = I.createIndex OS.defaultCreateIndexOptions index def
    (OS.bhRequestBody req >>= decode) `shouldBe` (decode "{\"settings\":{\"index.gc_deletes\":\"1h\",\"index.translog.durability\":\"request\",\"index.default_pipeline\":\"split\",\"number_of_shards\":1,\"number_of_replicas\":0,\"refresh_interval\":\"1s\"},\"mappings\":{\"dynamic\":\"strict\",\"_source\":{\"excludes\":[\"chunks\"]},\"properties\":{\"live\":{\"type\":\"constant_keyword\",\"value\":\"yes\"}}}}" :: Maybe Value)
    decode "{\"acknowledged\":true,\"shards_acknowledged\":false,\"index\":\"library\"}" `shouldBe` Just (I.CreateIndexReceipt True False "library")
  it "looks up settings by the exact key" $ do
    let settings = object ["library" .= object ["settings" .= object ["index.uuid" .= String "id", "index.gc_deletes" .= String "1h"]]]
    I.physicalIndexSettings "library" settings `shouldBe` Just (I.PhysicalIndex "id" (Just "1h"))
    I.physicalIndexSettings "other" settings `shouldBe` Nothing
  it "encodes a fixed character chunking processor" $ do
    let pipeline = I.textChunkingPipeline (Map.singleton "body" "chunks") (I.FixedCharLength 500 0.1 (-1)) True
    Just (toJSON pipeline) `shouldBe` decode "{\"processors\":[{\"text_chunking\":{\"field_map\":{\"body\":\"chunks\"},\"algorithm\":{\"fixed_char_length\":{\"char_limit\":500,\"overlap_rate\":0.1,\"max_chunk_limit\":-1}},\"ignore_missing\":true}}]}"
  it "posts complete NDJSON to the physical index only" $ do
    let ops = V.singleton (OS.BulkDelete index (OS.DocId "1") [])
        req = I.bulkByIndex index OS.defaultBulkSettings ops
    OS.bhRequestBody req `shouldBe` Just (R.encodeBulkOperations ops)
    manager <- HTTP.newManager HTTP.defaultManagerSettings
    let env = BH.mkBHEnv (OS.Server "http://localhost:9200") manager
    http <- BH.mkHttpRequest env req
    HTTP.path http `shouldBe` "/library/_bulk"
    lookup "Content-Type" (HTTP.requestHeaders http) `shouldBe` Just "application/x-ndjson"
    regular <- BH.mkHttpRequest env (R.searchByIndex @Value index search)
    lookup "Content-Type" (HTTP.requestHeaders regular) `shouldBe` Just "application/json"
