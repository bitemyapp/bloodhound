{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.ElasticSearch8.Requests
  ( module Reexport,
    esql,
    putInferenceEndpoint,
    getInferenceEndpoints,
    deleteInferenceEndpoint,
    runInference,
    eqlSearch,
  )
where

import Data.Aeson (FromJSON, encode)
import Database.Bloodhound.Client.Cluster
import Database.Bloodhound.Common.Requests as Reexport
import qualified Database.Bloodhound.ElasticSearch7.Requests as Requests7
import Database.Bloodhound.ElasticSearch8.Types
import Database.Bloodhound.Internal.Utils.Requests

-- | 'esql' builds the 'BHRequest' for the ES|QL @POST /_query@ endpoint
-- (Elasticsearch 8.11+). The body is the encoded 'ESQLRequest'; the response
-- is parsed into 'ESQLResult'.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-rest.html>.
esql ::
  ESQLRequest ->
  BHRequest StatusDependant (ParsedEsResponse ESQLResult)
esql req =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode req)
  where
    endpoint = mkEndpoint ["_query"]

-- | 'putInferenceEndpoint' builds the 'BHRequest' for
-- @PUT \/_inference\/{task_type}\/{inference_id}@ (Elasticsearch 8.12+),
-- which creates or updates an inference endpoint for a provider such as
-- OpenAI, Cohere or ELSER.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/inference-apis.html>.
putInferenceEndpoint ::
  TaskType ->
  InferenceId ->
  InferenceConfig ->
  BHRequest StatusDependant (ParsedEsResponse InferencePutResponse)
putInferenceEndpoint taskType' inferenceId config =
  withBHResponseParsedEsResponse $
    put @StatusDependant endpoint (encode config)
  where
    endpoint =
      mkEndpoint
        [ "_inference",
          taskTypeToText taskType',
          unInferenceId inferenceId
        ]

-- | 'deleteInferenceEndpoint' builds the 'BHRequest' for
-- @DELETE \/_inference\/{task_type}\/{inference_id}@ (Elasticsearch 8.12+),
-- which deletes a previously-configured inference endpoint. The endpoint is
-- 'StatusDependant': a @404@ for a missing inference endpoint surfaces as an
-- 'EsError'; wrap with 'tryPerformBHRequest' for miss-tolerant deletion.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/delete-inference-api.html>.
deleteInferenceEndpoint ::
  TaskType ->
  InferenceId ->
  BHRequest StatusDependant Acknowledged
deleteInferenceEndpoint taskType' inferenceId =
  delete endpoint
  where
    endpoint =
      mkEndpoint
        [ "_inference",
          taskTypeToText taskType',
          unInferenceId inferenceId
        ]

-- | 'getInferenceEndpoints' builds the 'BHRequest' for the
-- @GET \/_inference@ family (Elasticsearch 8.12+), which lists configured
-- inference endpoints. The path narrows the response server-side:
--
-- * @'Nothing'@  task type  → @GET \/_inference@ returns every endpoint.
-- * @'Just' tt@, no id      → @GET \/_inference\/{task_type}@ returns the
--   endpoints of that task type.
-- * @'Just' tt@, @'Just' iid@ → @GET \/_inference\/{task_type}\/{inference_id}@
--   returns a single endpoint.
--
-- Passing @'Just' iid@ without a task type is not a valid Elasticsearch
-- URL; in that case the builder falls back to @GET \/_inference@ (lists
-- every endpoint) rather than synthesising an unsupported path.
--
-- The response is a JSON object keyed by @<task_type>\/<inference_id>@;
-- the 'FromJSON' instance of @['InferenceInfo']@ splits each key and
-- flattens the map.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/get-inference-api.html>.
getInferenceEndpoints ::
  Maybe TaskType ->
  Maybe InferenceId ->
  BHRequest StatusDependant [InferenceInfo]
getInferenceEndpoints mTaskType mInferenceId =
  unInferenceEndpointsResponse <$> get @StatusDependant endpoint
  where
    endpoint = case (mTaskType, mInferenceId) of
      (Just tt, Just iid) ->
        mkEndpoint ["_inference", taskTypeToText tt, unInferenceId iid]
      (Just tt, Nothing) ->
        mkEndpoint ["_inference", taskTypeToText tt]
      (Nothing, Just _) ->
        mkEndpoint ["_inference"]
      (Nothing, Nothing) ->
        mkEndpoint ["_inference"]

-- | 'runInference' builds the 'BHRequest' for
-- @POST \/_inference\/{task_type}\/{inference_id}@ (Elasticsearch 8.12+),
-- which performs inference against a previously-configured endpoint.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/inference-apis.html>.
runInference ::
  TaskType ->
  InferenceId ->
  InferenceInput ->
  BHRequest StatusDependant (ParsedEsResponse InferenceResult)
runInference taskType' inferenceId input =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode input)
  where
    endpoint =
      mkEndpoint
        [ "_inference",
          taskTypeToText taskType',
          unInferenceId inferenceId
        ]

-- | 'eqlSearch' builds the 'BHRequest' for the EQL
-- @POST /{index}/_eql/search@ endpoint (Elasticsearch 8.x). The wire
-- format is identical to ES 7.10+, so the ES7 request builder is reused
-- verbatim.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/eql-search-api.html>.
eqlSearch ::
  (FromJSON a) =>
  IndexName ->
  EQLRequest ->
  BHRequest StatusDependant (ParsedEsResponse (EQLResult a))
eqlSearch = Requests7.eqlSearch
