{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.ElasticSearch8.Requests
  ( module Reexport,
    esql,
    putInferenceEndpoint,
    deleteInferenceEndpoint,
    runInference,
  )
where

import Data.Aeson (encode)
import Database.Bloodhound.Client.Cluster
import Database.Bloodhound.Common.Requests as Reexport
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
