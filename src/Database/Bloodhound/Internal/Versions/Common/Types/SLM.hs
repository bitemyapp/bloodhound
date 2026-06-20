{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Database.Bloodhound.Internal.Versions.Common.Types.SLM
-- Description : Types for the Elasticsearch Snapshot Lifecycle Management (SLM) API
--
-- Defines the request body shape for the ES SLM @PUT \/_slm\/policy\/{id}@
-- endpoint. SLM ships in Elasticsearch 7.4 and later (ES7\/ES8\/ES9 share
-- the same surface), which is why these types live in the Common layer
-- alongside the ILM types. Only the @PUT@ request shape is modeled here;
-- @GET@, @DELETE@, status and execute operations are tracked in sibling
-- beads and will extend this module.
--
-- Unlike ILM (see "Database.Bloodhound.Internal.Versions.Common.Types.ILM"),
-- SLM does @not@ wrap the policy under a @policy@ key: ES expects
-- @schedule@, @name@, @repository@, @config@ and @retention@ directly at
-- the top level of the request body. 'SLMPolicy''s 'ToJSON' therefore
-- emits the carried 'Value' verbatim and 'FromJSON' accepts any JSON
-- object verbatim. The caller is responsible for shaping the body, e.g.:
--
-- @
-- 'SLMPolicy' '$' 'object'
--   [ "schedule"   '.=' String "\"0 0 1 * * ?\"",
--     "name"       '.=' String "\"<daily-{now\/d}>\"",
--     "repository" '.=' String "my-repo",
--     "retention"  '.=' object ["expire_after" '.=' String "30d"]
--   ]
-- @
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/put-slm-lifecycle-policy.html>.
module Database.Bloodhound.Internal.Versions.Common.Types.SLM
  ( SLMPolicyId (..),
    SLMPolicy (..),

    -- * Optics
    slmPolicyBodyLens,
  )
where

import Data.Aeson
import Database.Bloodhound.Internal.Utils.Imports

-- | Identifies an SLM policy in the @\/_slm\/policy\/{id}@ URL path. Wraps
-- 'Text' so it round-trips through JSON as a bare string but is distinct at
-- the Haskell type level from ILM's 'Database.Bloodhound.Internal.Versions.Common.Types.ILM.ILMPolicyId'
-- (index lifecycle policies) and from OpenSearch's plugin-local policy ids.
newtype SLMPolicyId = SLMPolicyId {unSLMPolicyId :: Text}
  deriving newtype (Eq, Show, ToJSON, FromJSON)

-- | Request body of @PUT /_slm/policy/{id}@. ES expects the SLM policy
-- fields (@schedule@, @name@, @repository@, optional @config@ and
-- @retention@) at the top level of the body — there is @no@ @policy@
-- wrapper like ILM has. The body is therefore carried as an opaque
-- 'Value' that 'ToJSON' emits verbatim; a typed SLM policy schema is
-- tracked as a follow-up (the same approach the ILM module takes for
-- 'Database.Bloodhound.Internal.Versions.Common.Types.ILM.ILMPolicy').
newtype SLMPolicy = SLMPolicy {unSLMPolicy :: Value}
  deriving stock (Eq, Show)

instance ToJSON SLMPolicy where
  toJSON (SLMPolicy body) = body

instance FromJSON SLMPolicy where
  -- SLM request bodies are JSON objects. Reject non-objects so that
  -- @decode "[1,2,3]" :: Maybe SLMPolicy@ yields 'Nothing', protecting
  -- callers from trivially malformed input. (The same shape is enforced
  -- by the rejection-case tests in "Test.SLMSpec".)
  parseJSON = withObject "SLMPolicy" (pure . SLMPolicy . Object)

-- Lenses

slmPolicyBodyLens :: Lens' SLMPolicy Value
slmPolicyBodyLens = lens unSLMPolicy (\x y -> x {unSLMPolicy = y})
