{-# LANGUAGE OverloadedStrings #-}

module Test.SecurityPrivilegesSpec (spec) where

import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import TestsUtils.Import
import Prelude

spec :: Spec
spec = do
  describe "FieldSecurity" $ do
    it "round-trips grant + except arrays" $ do
      let fs =
            FieldSecurity
              { fsGrant = Just (FieldName "a" :| [FieldName "b"]),
                fsExcept = Just (FieldName "secret" :| [])
              }
      let Just decoded = decode (encode fs) :: Maybe FieldSecurity
      (NE.toList <$> fsGrant decoded) `shouldBe` Just [FieldName "a", FieldName "b"]
      (NE.toList <$> fsExcept decoded) `shouldBe` Just [FieldName "secret"]

    it "decodes a bare-string grant as a singleton list" $ do
      let Just fs = decode "{\"grant\":\"email\"}" :: Maybe FieldSecurity
      (NE.toList <$> fsGrant fs) `shouldBe` Just [FieldName "email"]
      fsExcept fs `shouldBe` Nothing

    it "treats an empty grant array as Nothing" $ do
      let Just fs = decode "{\"grant\":[]}" :: Maybe FieldSecurity
      fsGrant fs `shouldBe` Nothing

  describe "IndexPrivilege" $ do
    it "round-trips a full entry with field_security, query and extras" $ do
      let bytes =
            "{\
            \  \"names\": [\"logs-*\", \"metrics-*\"],\
            \  \"privileges\": [\"read\", \"view_index_metadata\"],\
            \  \"field_security\": {\"grant\": [\"a\"], \"except\": [\"b\"]},\
            \  \"query\": {\"term\": {\"active\": true}},\
            \  \"description\": \"custom note\"\
            \}"
      let Just decoded = decode bytes :: Maybe IndexPrivilege
      NE.toList (ipNames decoded)
        `shouldBe` [IndexPattern "logs-*", IndexPattern "metrics-*"]
      NE.toList (ipPrivileges decoded)
        `shouldBe` ["read", "view_index_metadata"]
      ipFieldSecurity decoded `shouldSatisfy` isJust
      ipQuery decoded `shouldSatisfy` isJust
      -- The unknown @description@ survives in extras.
      KM.lookup "description" (ipExtras decoded) `shouldSatisfy` isJust
      -- Round-trip is stable.
      let Just rt = decode (encode decoded) :: Maybe IndexPrivilege
      NE.toList (ipNames rt) `shouldBe` [IndexPattern "logs-*", IndexPattern "metrics-*"]

    it "decodes a bare-string names field" $ do
      let Just decoded = decode "{\"names\":\"logs\",\"privileges\":[\"read\"]}" :: Maybe IndexPrivilege
      NE.toList (ipNames decoded) `shouldBe` [IndexPattern "logs"]

    it "rejects an empty names array" $ do
      decode "{\"names\":[],\"privileges\":[\"read\"]}" `shouldBe` (Nothing :: Maybe IndexPrivilege)

    it "rejects names missing entirely" $ do
      decode "{\"privileges\":[\"read\"]}" `shouldBe` (Nothing :: Maybe IndexPrivilege)

  describe "ApplicationPrivilege" $ do
    it "round-trips application + privileges + resources + extras" $ do
      let bytes =
            "{\
            \  \"application\": \"myapp\",\
            \  \"privileges\": [\"read\", \"write\"],\
            \  \"resources\": [\"index:1\", \"*\"],\
            \  \"note\": \"extra\"\
            \}"
      let Just decoded = decode bytes :: Maybe ApplicationPrivilege
      apvApplication decoded `shouldBe` "myapp"
      apvPrivileges decoded `shouldBe` ["read", "write"]
      apvResources decoded `shouldBe` ["index:1", "*"]
      KM.lookup "note" (apvExtras decoded) `shouldSatisfy` isJust

    it "tolerates an absent resources field" $ do
      let Just decoded =
            decode
              "{\"application\":\"myapp\",\"privileges\":[\"read\"]}" ::
              Maybe ApplicationPrivilege
      apvResources decoded `shouldBe` []

    it "decodes a bare-string privileges field" $ do
      let Just decoded =
            decode
              "{\"application\":\"myapp\",\"privileges\":\"read\",\"resources\":[\"*\"]}" ::
              Maybe ApplicationPrivilege
      apvPrivileges decoded `shouldBe` ["read"]
