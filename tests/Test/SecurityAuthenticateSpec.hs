{-# LANGUAGE OverloadedStrings #-}

module Test.SecurityAuthenticateSpec (spec) where

import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy.Char8 qualified as L
import TestsUtils.Import
import Prelude

-- | @GET /_security/_authenticate@ response for the reserved @elastic@
-- user, including an @api_key@ sibling that should survive in 'authExtras'.
sampleAuthenticateBytes :: L.ByteString
sampleAuthenticateBytes =
  "{\
  \  \"username\": \"elastic\",\
  \  \"roles\": [\"superuser\"],\
  \  \"full_name\": null,\
  \  \"email\": null,\
  \  \"metadata\": {\"_reserved\": true},\
  \  \"enabled\": true,\
  \  \"authentication_realm\": {\"name\": \"reserved\", \"type\": \"reserved\"},\
  \  \"lookup_realm\": {\"name\": \"reserved\", \"type\": \"reserved\"},\
  \  \"authentication_provider\": \"reserved\",\
  \  \"principal\": \"elastic\",\
  \  \"api_key\": {\"id\": \"k1\", \"name\": \"key\"}\
  \}"

spec :: Spec
spec = do
  describe "AuthenticateResponse" $ do
    it "decodes username, roles, realms, provider, principal" $ do
      let Just r = decode sampleAuthenticateBytes :: Maybe AuthenticateResponse
      authUsername r `shouldBe` "elastic"
      authRoles r `shouldBe` [RoleName "superuser"]
      authEnabled r `shouldBe` Just True
      authAuthenticationProvider r `shouldBe` Just "reserved"
      authPrincipal r `shouldBe` Just "elastic"
      case authAuthenticationRealm r of
        Just realm -> do
          srName realm `shouldBe` Just "reserved"
          srType realm `shouldBe` Just "reserved"
        Nothing -> expectationFailure "expected an authentication_realm"

    it "preserves unknown sibling fields (api_key) in extras and round-trips" $ do
      let Just r = decode sampleAuthenticateBytes :: Maybe AuthenticateResponse
      KM.lookup "api_key" (authExtras r) `shouldSatisfy` isJust
      let Just rt = decode (encode r) :: Maybe AuthenticateResponse
      KM.lookup "api_key" (authExtras rt) `shouldSatisfy` isJust

    it "tolerates a minimal response (just username)" $ do
      let Just r = decode "{\"username\":\"u\"}" :: Maybe AuthenticateResponse
      authUsername r `shouldBe` "u"
      authRoles r `shouldBe` []
      authAuthenticationRealm r `shouldBe` Nothing
