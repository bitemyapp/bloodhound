{-# LANGUAGE OverloadedStrings #-}

module Test.SearchBodySpec (spec) where

import Data.Aeson
  ( Value (..),
    decode,
    encode,
    toJSON,
  )
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.List (sort)
import Data.Text (Text)
import Database.Bloodhound.Common.Requests (mkSearch)
import Database.Bloodhound.Common.Types
import Optics ((&), (?~), (^.))
import Test.Hspec (Spec, describe, it, shouldBe)

-- | Lookup helper: pull a single key's value from a rendered Search body.
-- Fails loudly (returns @Nothing@) if the rendered JSON isn't an object or
-- the key is absent.
lookupKey :: Text -> Value -> Maybe Value
lookupKey k (Object o) = KM.lookup (K.fromText k) o
lookupKey _ _ = Nothing

-- | Membership test, also handling non-object rendered output.
hasKey :: Text -> Value -> Bool
hasKey k (Object o) = KM.member (K.fromText k) o
hasKey _ _ = False

spec :: Spec
spec = do
  describe "TrackTotalHits JSON instances" $ do
    it "TrackTotalHitsAll renders as Boolean true" $ do
      toJSON TrackTotalHitsAll `shouldBe` Bool True

    it "TrackTotalHitsOff renders as Boolean false" $ do
      toJSON TrackTotalHitsOff `shouldBe` Bool False

    it "TrackTotalHitsUpTo renders as a Number" $ do
      toJSON (TrackTotalHitsUpTo 1000) `shouldBe` Number 1000

    it "FromJSON round-trips every constructor" $ do
      decode (encode TrackTotalHitsAll) `shouldBe` Just TrackTotalHitsAll
      decode (encode TrackTotalHitsOff) `shouldBe` Just TrackTotalHitsOff
      decode (encode (TrackTotalHitsUpTo 42)) `shouldBe` Just (TrackTotalHitsUpTo 42)

    it "FromJSON accepts a raw numeric literal" $ do
      decode "1234" `shouldBe` Just (TrackTotalHitsUpTo 1234)

  describe "Search body JSON: default shape" $ do
    it "mkSearch with Nothing/Nothing emits only from, size, track_scores" $ do
      let value = toJSON (mkSearch Nothing Nothing :: Search)
      case value of
        Object o ->
          sortKeys o
            `shouldBe` sortKeys
              ( KM.fromList
                  [ (K.fromText "from", Number 0),
                    (K.fromText "size", Number 10),
                    (K.fromText "track_scores", Bool False)
                  ]
              )
        _ -> error "expected object"

    it "mkSearch retains a stable wire shape regardless of new fields" $ do
      -- Pins the JSON bytes of the common case so future field additions
      -- can't silently change what we send.
      encode (mkSearch Nothing Nothing :: Search)
        `shouldBe` "{\"from\":0,\"size\":10,\"track_scores\":false}"

  describe "Search body JSON: each new scalar field renders under its wire key" $ do
    let base = mkSearch Nothing Nothing :: Search

    it "track_total_hits: true via TrackTotalHitsAll" $ do
      lookupKey "track_total_hits" (toJSON base {trackTotalHits = Just TrackTotalHitsAll})
        `shouldBe` Just (Bool True)

    it "track_total_hits: false via TrackTotalHitsOff" $ do
      lookupKey "track_total_hits" (toJSON base {trackTotalHits = Just TrackTotalHitsOff})
        `shouldBe` Just (Bool False)

    it "track_total_hits: N via TrackTotalHitsUpTo" $ do
      lookupKey "track_total_hits" (toJSON base {trackTotalHits = Just (TrackTotalHitsUpTo 5000)})
        `shouldBe` Just (Number 5000)

    it "timeout renders verbatim" $ do
      lookupKey "timeout" (toJSON base {timeout = Just "1s"})
        `shouldBe` Just (String "1s")

    it "min_score renders as Number" $ do
      lookupKey "min_score" (toJSON base {minScore = Just 0.5})
        `shouldBe` Just (Number 0.5)

    it "explain renders as Boolean" $ do
      lookupKey "explain" (toJSON base {explain = Just True})
        `shouldBe` Just (Bool True)

    it "version renders as Boolean (field named searchVersion)" $ do
      lookupKey "version" (toJSON base {searchVersion = Just True})
        `shouldBe` Just (Bool True)

    it "seq_no_primary_term renders as Boolean" $ do
      lookupKey "seq_no_primary_term" (toJSON base {seqNoPrimaryTerm = Just True})
        `shouldBe` Just (Bool True)

    it "terminate_after renders as Number" $ do
      lookupKey "terminate_after" (toJSON base {terminateAfter = Just 100})
        `shouldBe` Just (Number 100)

    it "stats renders as a JSON array of strings" $ do
      lookupKey "stats" (toJSON base {stats = Just ["my_search", "audit"]})
        `shouldBe` Just (toJSON (["my_search", "audit"] :: [Text]))

    it "search_pipeline renders verbatim" $ do
      lookupKey "search_pipeline" (toJSON base {searchPipeline = Just "my_pipeline"})
        `shouldBe` Just (String "my_pipeline")

    it "stored_fields renders as a JSON array of strings" $ do
      lookupKey "stored_fields" (toJSON base {storedFields = Just [FieldName "user", FieldName "message"]})
        `shouldBe` Just (toJSON (["user", "message"] :: [Text]))

  describe "Search body JSON: absence semantics" $ do
    it "omits the wire key when the field is Nothing" $ do
      let rendered = toJSON (mkSearch Nothing Nothing :: Search)
      -- All ten new keys must be absent.
      hasKey "track_total_hits" rendered `shouldBe` False
      hasKey "timeout" rendered `shouldBe` False
      hasKey "min_score" rendered `shouldBe` False
      hasKey "explain" rendered `shouldBe` False
      hasKey "version" rendered `shouldBe` False
      hasKey "seq_no_primary_term" rendered `shouldBe` False
      hasKey "terminate_after" rendered `shouldBe` False
      hasKey "stats" rendered `shouldBe` False
      hasKey "search_pipeline" rendered `shouldBe` False
      hasKey "stored_fields" rendered `shouldBe` False

  describe "Search body JSON: every new field populated" $ do
    it "renders all ten new wire keys simultaneously" $ do
      let s =
            (mkSearch Nothing Nothing)
              { trackTotalHits = Just (TrackTotalHitsUpTo 1000),
                timeout = Just "5s",
                minScore = Just 1.0,
                explain = Just True,
                searchVersion = Just False,
                seqNoPrimaryTerm = Just True,
                terminateAfter = Just 50,
                stats = Just ["foo"],
                searchPipeline = Just "pipeline-x",
                storedFields = Just [FieldName "a"]
              }
      case toJSON s of
        Object o -> do
          -- Exactly the 10 new keys + from + size + track_scores = 13 keys total.
          length (KM.keys o) `shouldBe` 13
          mapM_
            (\k -> KM.member (K.fromText k) o `shouldBe` True)
            [ "track_total_hits",
              "timeout",
              "min_score",
              "explain",
              "version",
              "seq_no_primary_term",
              "terminate_after",
              "stats",
              "search_pipeline",
              "stored_fields"
            ]
        _ -> error "expected object"

  describe "Search body JSON: lenses" $ do
    it "trackTotalHitsLens round-trips" $ do
      let s = mkSearch Nothing Nothing & trackTotalHitsLens ?~ TrackTotalHitsAll
      s ^. trackTotalHitsLens `shouldBe` Just TrackTotalHitsAll

    it "searchVersionLens round-trips (disambiguates from Status.version)" $ do
      let s = mkSearch Nothing Nothing & searchVersionLens ?~ True
      s ^. searchVersionLens `shouldBe` Just True

    it "every new lens defaults to Nothing in mkSearch output" $ do
      let s = mkSearch Nothing Nothing :: Search
      s ^. trackTotalHitsLens `shouldBe` Nothing
      s ^. timeoutLens `shouldBe` Nothing
      s ^. minScoreLens `shouldBe` Nothing
      s ^. explainLens `shouldBe` Nothing
      s ^. searchVersionLens `shouldBe` Nothing
      s ^. seqNoPrimaryTermLens `shouldBe` Nothing
      s ^. terminateAfterLens `shouldBe` Nothing
      s ^. statsLens `shouldBe` Nothing
      s ^. searchPipelineLens `shouldBe` Nothing
      s ^. storedFieldsLens `shouldBe` Nothing

-- | Compare HashMaps by their key sets (order-independent).
sortKeys :: KM.KeyMap Value -> [K.Key]
sortKeys = sort . KM.keys
