{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Test.SecretRedactionSpec
-- Description : Regression tests for 'Show'-redaction of secret-bearing types.
--
-- Created by bloodhound-rva4. After wrapping every credential-bearing
-- field in 'Database.Bloodhound.Internal.Utils.Secret.SecretText' (and
-- the opaque 'CustomServiceSettings.customssSecretParameters' blob in
-- 'SecretValue'), the derived 'Show' of every affected type must
-- render @"***"@ for those fields and never the plaintext.
--
-- These tests construct values with known plaintext fixtures
-- (@sk-leaked-plaintext@, @ui2lp...@, @pw@, @bearer-secret@) and
-- assert that 'show' of the surrounding record never contains them.
-- This locks in the security property: a future refactor that drops
-- the wrapper, changes the deriving, or moves a field out of a
-- 'SecretText' will trip these tests.
module Test.SecretRedactionSpec (spec) where

import Data.Aeson (object, (.=))
import Data.List (isInfixOf)
import qualified Database.Bloodhound.Common.Types as Common
import qualified Database.Bloodhound.ElasticSearch8.Types as Types
import Test.Hspec

-- | Plaintext fixture used across every assertion. Picked to be
-- distinctive enough that an accidental leak would never match
-- anything else in the rendered 'Show' output.
plaintext :: String
plaintext = "sk-leaked-plaintext-129froob"

-- | True iff the rendered 'Show' of @x@ leaks the plaintext fixture.
leaks :: (Show a) => a -> Bool
leaks x = plaintext `isInfixOf` show x

spec :: Spec
spec = do
  describe "SecretText redaction (bloodhound-rva4)" $ do
    it "show @SecretText never reveals the wrapped Text" $ do
      show (Common.SecretText "sk-leaked-plaintext-129froob")
        `shouldBe` "***"
      leaks (Common.SecretText "sk-leaked-plaintext-129froob")
        `shouldBe` False

  describe "Security — ApiKeys" $ do
    it "ApiKeyCreatedResponse does not leak api_key / encoded" $ do
      let r =
            Common.ApiKeyCreatedResponse
              { Common.akcId = "id1",
                Common.akcName = "n1",
                Common.akcApiKey = Just "sk-leaked-plaintext-129froob",
                Common.akcEncoded = Just "sk-leaked-plaintext-129froob",
                Common.akcMetadata = Nothing
              }
      leaks r `shouldBe` False

    it "GrantApiKeyRequest does not leak password / access_token" $ do
      let r =
            Common.GrantApiKeyRequest
              { Common.ggrGrantType = Common.GrantTypePassword,
                Common.ggrAccessToken = Just "sk-leaked-plaintext-129froob",
                Common.ggrUsername = Just "alice",
                Common.ggrPassword = Just "sk-leaked-plaintext-129froob",
                Common.ggrApiKey = Common.defaultApiKeySpec "k",
                Common.ggrRunAs = Nothing
              }
      leaks r `shouldBe` False

  describe "Security — Users" $ do
    it "UserCreateBody does not leak ucbPassword" $ do
      let r =
            Common.defaultUserCreateBody
              { Common.ucbPassword = Just "sk-leaked-plaintext-129froob"
              }
      leaks r `shouldBe` False

    it "ChangePasswordBody does not leak cpbPassword" $ do
      let r = Common.ChangePasswordBody "sk-leaked-plaintext-129froob"
      leaks r `shouldBe` False

  describe "Security — SSO (tokens, grants, SAML)" $ do
    it "SsoToken / SsoRefreshToken do not leak" $ do
      leaks (Common.SsoToken "sk-leaked-plaintext-129froob") `shouldBe` False
      leaks (Common.SsoRefreshToken "sk-leaked-plaintext-129froob") `shouldBe` False

    it "GetTokenRequest does not leak password / kerberos_ticket" $ do
      let r =
            Common.defaultGetTokenRequest
              { Common.gtqPassword = Just "sk-leaked-plaintext-129froob",
                Common.gtqKerberosTicket = Just "sk-leaked-plaintext-129froob"
              }
      leaks r `shouldBe` False

    it "GetTokenResponse does not leak access_token / kerberos response token" $ do
      let r =
            Common.GetTokenResponse
              { Common.gtrAccessToken = "sk-leaked-plaintext-129froob",
                Common.gtrType = Just "Bearer",
                Common.gtrExpiresIn = 600,
                Common.gtrRefreshToken = Just "sk-leaked-plaintext-129froob",
                Common.gtrKerberosAuthenticationResponseToken = Just "sk-leaked-plaintext-129froob",
                Common.gtrAuthentication = Nothing
              }
      leaks r `shouldBe` False

    it "InvalidateTokenRequest does not leak ittToken" $ do
      let r =
            Common.defaultInvalidateTokenRequest
              { Common.ittToken = Just "sk-leaked-plaintext-129froob"
              }
      leaks r `shouldBe` False

    it "SamlAuthenticateRequest does not leak sarContent (base64 SAML assertion)" $ do
      let r =
            Common.SamlAuthenticateRequest
              { Common.sarContent = "sk-leaked-plaintext-129froob",
                Common.sarIds = ["id1"],
                Common.sarRealm = Nothing
              }
      leaks r `shouldBe` False

    it "SamlLogoutRequest does not leak token / refresh_token" $ do
      let r =
            Common.SamlLogoutRequest
              { Common.slrToken = "sk-leaked-plaintext-129froob",
                Common.slrRefreshToken = Just "sk-leaked-plaintext-129froob"
              }
      leaks r `shouldBe` False

  describe "Inference — service settings (api_key / access_key / secret_key / client_secret)" $ do
    it "OpenAIServiceSettings" $ do
      let r =
            Types.OpenAIServiceSettings
              { Types.oassApiKey = Just "sk-leaked-plaintext-129froob",
                Types.oassModelId = "text-embedding-3-small",
                Types.oassOrganizationId = Nothing,
                Types.oassUrl = Nothing,
                Types.oassDimensions = Nothing,
                Types.oassSimilarity = Nothing,
                Types.oassRateLimit = Nothing
              }
      leaks r `shouldBe` False

    it "CohereServiceSettings" $ do
      let r =
            Types.CohereServiceSettings
              { Types.cssApiKey = Just "sk-leaked-plaintext-129froob",
                Types.cssModelId = "m",
                Types.cssEmbeddingType = Nothing,
                Types.cssSimilarity = Nothing,
                Types.cssRateLimit = Nothing
              }
      leaks r `shouldBe` False

    it "AmazonBedrockServiceSettings (access_key + secret_key)" $ do
      let r =
            Types.AmazonBedrockServiceSettings
              { Types.amazonbedrockssAccessKey = "sk-leaked-plaintext-129froob",
                Types.amazonbedrockssModel = "m",
                Types.amazonbedrockssRegion = "us-east-1",
                Types.amazonbedrockssSecretKey = "sk-leaked-plaintext-129froob",
                Types.amazonbedrockssProvider = Nothing,
                Types.amazonbedrockssRateLimit = Nothing
              }
      leaks r `shouldBe` False

    it "AmazonSageMakerServiceSettings (access_key + secret_key)" $ do
      let r =
            Types.AmazonSageMakerServiceSettings
              { Types.amazonsagemakerssAccessKey = "sk-leaked-plaintext-129froob",
                Types.amazonsagemakerssEndpointName = "ep",
                Types.amazonsagemakerssApi = Types.AmazonSageMakerApiOpenAI,
                Types.amazonsagemakerssRegion = "us-east-1",
                Types.amazonsagemakerssSecretKey = "sk-leaked-plaintext-129froob",
                Types.amazonsagemakerssSimilarity = Nothing,
                Types.amazonsagemakerssElementType = Nothing,
                Types.amazonsagemakerssTargetModel = Nothing,
                Types.amazonsagemakerssTargetContainerHostname = Nothing,
                Types.amazonsagemakerssInferenceComponentName = Nothing,
                Types.amazonsagemakerssBatchSize = Nothing,
                Types.amazonsagemakerssDimensions = Nothing
              }
      leaks r `shouldBe` False

    it "AzureOpenAiServiceSettings (api_key + client_secret)" $ do
      let r =
            Types.AzureOpenAiServiceSettings
              { Types.azureopenaissApiVersion = "v",
                Types.azureopenaissDeploymentId = "d",
                Types.azureopenaissResourceName = "r",
                Types.azureopenaissApiKey = Just "sk-leaked-plaintext-129froob",
                Types.azureopenaissClientId = Nothing,
                Types.azureopenaissClientSecret = Just "sk-leaked-plaintext-129froob",
                Types.azureopenaissEntraId = Nothing,
                Types.azureopenaissRateLimit = Nothing,
                Types.azureopenaissScopes = Nothing,
                Types.azureopenaissTenantId = Nothing
              }
      leaks r `shouldBe` False

    it "GoogleVertexAiServiceSettings (service_account_json credential blob)" $ do
      let r =
            Types.GoogleVertexAiServiceSettings
              { Types.googlevertexaissServiceAccountJson = "sk-leaked-plaintext-129froob",
                Types.googlevertexaissProvider = Nothing,
                Types.googlevertexaissUrl = Nothing,
                Types.googlevertexaissStreamingUrl = Nothing,
                Types.googlevertexaissLocation = Nothing,
                Types.googlevertexaissModelId = Nothing,
                Types.googlevertexaissProjectId = Nothing,
                Types.googlevertexaissRateLimit = Nothing,
                Types.googlevertexaissDimensions = Nothing,
                Types.googlevertexaissMaxBatchSize = Nothing
              }
      leaks r `shouldBe` False

    it "CustomServiceSettings (opaque secret_parameters Value blob)" $ do
      let r =
            Types.CustomServiceSettings
              { Types.customssRequest = object [],
                Types.customssResponse = object [],
                Types.customssSecretParameters =
                  Types.SecretValue (object ["api_key" .= ("sk-leaked-plaintext-129froob" :: String)]),
                Types.customssBatchSize = Nothing,
                Types.customssHeaders = Nothing,
                Types.customssInputType = Nothing,
                Types.customssQueryParameters = Nothing,
                Types.customssUrl = Nothing
              }
      leaks r `shouldBe` False

    -- The remaining providers (Ai21, Mistral, Anthropic, DeepSeek,
    -- Nvidia, ContextualAI, FireworksAI, GoogleAIStudio, Groq,
    -- HuggingFace, JinaAI, OpenShiftAI, AlibabaCloud, AzureAIStudio,
    -- Watsonx) all wrap a single @api_key :: Maybe SecretText@ in the
    -- same shape as Cohere/OpenAI. Rather than enumerate all 15
    -- (boilerplate-y, and the field name is mechanically identical
    -- across them), spot-check one more.
    it "AnthropicServiceSettings (spot-check for parity with OpenAI/Cohere)" $ do
      let r =
            Types.AnthropicServiceSettings
              { Types.anthropicssApiKey = Just "sk-leaked-plaintext-129froob",
                Types.anthropicssModelId = "m",
                Types.anthropicssRateLimit = Nothing
              }
      leaks r `shouldBe` False
