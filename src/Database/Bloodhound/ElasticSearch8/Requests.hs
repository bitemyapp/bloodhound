{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}

module Database.Bloodhound.ElasticSearch8.Requests
  ( module Reexport,
    esql,
    esqlWith,
    esqlAsync,
    esqlAsyncWith,
    getAsyncESQL,
    getAsyncESQLWith,
    deleteAsyncESQL,
    stopAsyncESQL,
    putESQLView,
    getESQLView,
    deleteESQLView,
    getESQLQuery,
    getESQLQueries,
    putInferenceEndpoint,
    updateInferenceEndpoint,
    getInferenceEndpoints,
    deleteInferenceEndpoint,
    runInference,
    streamCompletionInference,
    streamChatCompletionInference,
    putQueryRuleset,
    getQueryRuleset,
    deleteQueryRuleset,
    testQueryRuleset,
    putSearchApplication,
    putSearchApplicationWith,
    getSearchApplication,
    deleteSearchApplication,
    searchApplication,
    putDataStreamLifecycle,
    putDataStreamsLifecycle,
    getDataStreamLifecycle,
    deleteDataStreamLifecycle,
    getDataStreamOptions,
    updateDataStreamOptions,
    deleteDataStreamOptions,
    eqlSearch,
    eqlSearchWith,
    getEQLSearch,
    getEQLStatus,
    deleteEQLSearch,
    getTermsEnum,
    getTermsEnumWith,
  )
where

import Data.Aeson (FromJSON, encode, object, (.=))
import qualified Data.ByteString.Lazy as L
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Bloodhound.Client.Cluster
import Database.Bloodhound.Common.Requests as Reexport
import qualified Database.Bloodhound.ElasticSearch7.Requests as Requests7
import Database.Bloodhound.ElasticSearch8.Types
import Database.Bloodhound.Internal.Utils.Requests

-- | 'esql' builds the 'BHRequest' for the ES|QL @POST /_query@ endpoint
-- (Elasticsearch 8.11+). The body is the encoded 'ESQLRequest'; the response
-- is parsed into 'ESQLResult'.
--
-- Equivalent to @'esqlWith' req 'defaultESQLQueryOptions'@ — emits no
-- query string.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-rest.html>.
esql ::
  ESQLRequest ->
  BHRequest StatusDependant (ParsedEsResponse ESQLResult)
esql = flip esqlWith defaultESQLQueryOptions

-- | 'esqlWith' builds the 'BHRequest' for the ES|QL @POST /_query@
-- endpoint (Elasticsearch 8.11+) with the documented URI query
-- parameters ('ESQLQueryOptions'). The body is the encoded
-- 'ESQLRequest'; the response is parsed into 'ESQLResult'.
--
-- Pass 'defaultESQLQueryOptions' to emit no query string (identical
-- wire shape to 'esql').
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-rest.html>.
esqlWith ::
  ESQLRequest ->
  ESQLQueryOptions ->
  BHRequest StatusDependant (ParsedEsResponse ESQLResult)
esqlWith req opts =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode req)
  where
    endpoint =
      mkEndpoint ["_query"]
        `withQueries` esqlOptionsParams opts

-- | 'esqlAsync' builds the 'BHRequest' for the async ES|QL
-- @POST /_query\/async@ endpoint (Elasticsearch 8.11+, identical wire
-- format in ES9). The body is the encoded 'AsyncESQLRequest' — unlike
-- async search, ES|QL async carries @wait_for_completion_timeout@,
-- @keep_alive@, @keep_on_completion@, etc. as JSON body fields, /not/
-- as query parameters.
--
-- Equivalent to @'esqlAsyncWith' req 'defaultESQLQueryOptions'@ — emits
-- no query string.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-async.html>.
esqlAsync ::
  AsyncESQLRequest ->
  BHRequest StatusDependant (ParsedEsResponse AsyncESQLResult)
esqlAsync = flip esqlAsyncWith defaultESQLQueryOptions

-- | 'esqlAsyncWith' builds the 'BHRequest' for the async ES|QL
-- @POST /_query\/async@ endpoint (Elasticsearch 8.11+) with the
-- documented URI query parameters ('ESQLQueryOptions') — the same
-- parameter surface as the synchronous 'esqlWith', minus @format@
-- (see the note at 'ESQLQueryOptions'). The body is the encoded
-- 'AsyncESQLRequest'; the response is parsed into 'AsyncESQLResult'.
--
-- Pass 'defaultESQLQueryOptions' to emit no query string (identical
-- wire shape to 'esqlAsync').
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-async.html>.
esqlAsyncWith ::
  AsyncESQLRequest ->
  ESQLQueryOptions ->
  BHRequest StatusDependant (ParsedEsResponse AsyncESQLResult)
esqlAsyncWith req opts =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode req)
  where
    endpoint =
      mkEndpoint ["_query", "async"]
        `withQueries` esqlOptionsParams opts

-- | 'getAsyncESQL' builds the 'BHRequest' for
-- @GET /_query\/async\/{id}@ — polling the state and (partial or final)
-- results of an async ES|QL query. The optional 'Text' sets
-- @wait_for_completion_timeout@ as a query parameter (duration string
-- such as @"5s"@); 'Nothing' uses the server default (return immediately
-- with the current state).
--
-- This is the common-case convenience for the single most-used
-- parameter; for the full polling parameter surface (@keep_alive@,
-- @drop_null_columns@) see 'getAsyncESQLWith'.
--
-- Equivalent to
-- @'getAsyncESQLWith' id ('defaultGetAsyncESQLOptions' { 'gaesqloWaitForCompletionTimeout' = mTimeout })@.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-async.html>.
getAsyncESQL ::
  AsyncESQLId ->
  Maybe Text ->
  BHRequest StatusDependant (ParsedEsResponse AsyncESQLResult)
getAsyncESQL searchId mTimeout =
  getAsyncESQLWith
    searchId
    ( defaultGetAsyncESQLOptions
        { gaesqloWaitForCompletionTimeout = mTimeout
        }
    )

-- | 'getAsyncESQLWith' is the fully-parameterised form of
-- 'getAsyncESQL', exposing every URI parameter accepted by
-- @GET /_query\/async\/{id}@ via 'GetAsyncESQLOptions'
-- (@wait_for_completion_timeout@, @keep_alive@, @drop_null_columns@).
-- Pass 'defaultGetAsyncESQLOptions' to reproduce the legacy behaviour
-- (no query string).
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-async.html>.
getAsyncESQLWith ::
  AsyncESQLId ->
  GetAsyncESQLOptions ->
  BHRequest StatusDependant (ParsedEsResponse AsyncESQLResult)
getAsyncESQLWith (AsyncESQLId searchId) opts =
  withBHResponseParsedEsResponse $
    get @StatusDependant endpoint
  where
    endpoint =
      mkEndpoint ["_query", "async", searchId]
        `withQueries` getAsyncESQLOptionsParams opts

-- | 'deleteAsyncESQL' builds the 'BHRequest' for
-- @DELETE /_query\/async\/{id}@ — deleting an async ES|QL result and its
-- context. Returns 'Acknowledged' on success.
--
-- The endpoint is 'StatusDependant' — consistent with the other delete
-- functions in this module ('deleteESQLView', 'deleteInferenceEndpoint',
-- 'deleteQueryRuleset', 'deleteSearchApplication'): deleting a
-- non-existent or already-purged async id surfaces as an 'EsError'
-- (a @404@ with an error body); wrap with 'tryPerformBHRequest' for
-- miss-tolerant deletion.
--
-- Note: the analogous async-result delete 'deleteEQLSearch'
-- (@DELETE /_eql\/search\/{id}@) is still 'StatusIndependant' and on a
-- missing id yields only a generic @\"Unable to parse body\"@ 'EsError'
-- rather than the structured server error decoded here; aligning it is
-- out of scope.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/esql-async.html>.
deleteAsyncESQL ::
  AsyncESQLId ->
  BHRequest StatusDependant Acknowledged
deleteAsyncESQL (AsyncESQLId searchId) =
  delete (mkEndpoint ["_query", "async", searchId])

-- | 'stopAsyncESQL' builds the 'BHRequest' for
-- @POST /_query\/async\/{id}\/stop@ — requesting the server to stop a
-- running async ES|QL query (Elasticsearch 8.11+). The response is the
-- full 'AsyncESQLResult' for the stopped query: @is_running@ flips to
-- @False@, and @columns@\/@values@ carry whatever the query produced
-- before being stopped.
--
-- For more information see
-- <https://www.elastic.co/docs/reference/elasticsearch/rest-apis/esql-async-api>.
stopAsyncESQL ::
  AsyncESQLId ->
  BHRequest StatusDependant (ParsedEsResponse AsyncESQLResult)
stopAsyncESQL (AsyncESQLId searchId) =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint emptyBody
  where
    endpoint = mkEndpoint ["_query", "async", searchId, "stop"]

-- | 'putESQLView' builds the 'BHRequest' for
-- @PUT \/_query\/view\/{name}@ (Elasticsearch 9.4+, experimental),
-- which creates or replaces an ES|QL view — a stored, named ES|QL
-- query string that can be referenced from other queries via
-- @FROM <view_name>@. The body is a single required @query@ field;
-- the response is the shared 'Acknowledged' wrapper
-- (@{\"acknowledged\": true\}@).
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-esql-put-view>.
putESQLView ::
  ESQLViewName ->
  Text ->
  BHRequest StatusDependant Acknowledged
putESQLView viewName query =
  put @StatusDependant endpoint (encode (object ["query" .= query]))
  where
    endpoint = mkEndpoint ["_query", "view", unESQLViewName viewName]

-- | 'getESQLView' builds the 'BHRequest' for
-- @GET \/_query\/view\/{name}@ (Elasticsearch 9.4+, experimental),
-- which returns the stored 'ESQLView' — its @name@ (echoed from the
-- path) and @query@. A @404@ for a missing view surfaces as an
-- 'EsError'; wrap with 'tryPerformBHRequest' for miss-tolerant reads.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-esql-get-view>.
getESQLView ::
  ESQLViewName ->
  BHRequest StatusDependant ESQLView
getESQLView viewName =
  get @StatusDependant endpoint
  where
    endpoint = mkEndpoint ["_query", "view", unESQLViewName viewName]

-- | 'deleteESQLView' builds the 'BHRequest' for
-- @DELETE \/_query\/view\/{name}@ (Elasticsearch 9.4+, experimental),
-- which removes an ES|QL view. Returns 'Acknowledged' on success.
-- Deleting a non-existent view surfaces as an 'EsError'; wrap with
-- 'tryPerformBHRequest' for miss-tolerant deletion.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-esql-delete-view>.
deleteESQLView ::
  ESQLViewName ->
  BHRequest StatusDependant Acknowledged
deleteESQLView viewName =
  delete (mkEndpoint ["_query", "view", unESQLViewName viewName])

-- | 'getESQLQuery' builds the 'BHRequest' for
-- @GET \/_query\/queries\/{id}@ (Elasticsearch 9.1+, experimental),
-- which returns information about a currently-running ES|QL query —
-- its numeric task id, the node running it, start time and running
-- time, the query source, and the coordinating\/data nodes involved.
--
-- The @id@ path segment is the same encoded async-id string returned
-- by @POST \/_query\/async@ (wrapped as 'AsyncESQLId' here); the
-- response's numeric @id@ field is the underlying task identifier, not
-- the encoded string. A query that has already completed and been
-- purged surfaces as a 500 'EsError'; callers typically use this
-- endpoint to inspect a specific query discovered via 'getESQLQueries'.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-esql-get-query>.
getESQLQuery ::
  AsyncESQLId ->
  BHRequest StatusDependant ESQLQueryInfo
getESQLQuery (AsyncESQLId queryId) =
  get @StatusDependant endpoint
  where
    endpoint = mkEndpoint ["_query", "queries", queryId]

-- | 'getESQLQueries' builds the 'BHRequest' for
-- @GET \/_query\/queries@ (Elasticsearch 9.1+, experimental), the
-- list-all sibling of 'getESQLQuery'. It returns information about every
-- currently-running ES|QL query.
--
-- The response is a JSON object keyed by each query's encoded async-id
-- (the same string 'AsyncESQLId' wraps); each value carries the
-- 'ESQLQueryInfo' for that query. The decoder flattens this into
-- @[(AsyncESQLId, ESQLQueryInfo)]@ so the caller keeps the id it needs to
-- subsequently 'getESQLQuery', 'stopAsyncESQL' or 'deleteAsyncESQL' a
-- listed query.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-esql-list-queries>.
getESQLQueries ::
  BHRequest StatusDependant [(AsyncESQLId, ESQLQueryInfo)]
getESQLQueries =
  unESQLQueryListResponse <$> get @StatusDependant endpoint
  where
    endpoint = mkEndpoint ["_query", "queries"]

-- | 'putInferenceEndpoint' builds the 'BHRequest' for
-- @PUT \/_inference\/{task_type}\/{inference_id}@ (Elasticsearch 8.12+),
-- which creates or updates an inference endpoint for a provider such as
-- OpenAI, Cohere or ELSER. The same PUT path is used for both create and
-- full replacement; for a partial update use 'updateInferenceEndpoint'
-- (the dedicated @\/_update@ endpoint), which does not require re-sending
-- every required field.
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

-- | 'updateInferenceEndpoint' builds the 'BHRequest' for
-- @PUT \/_inference\/{task_type}\/{inference_id}\/_update@
-- (Elasticsearch 8.12+, @operation-inference-update@), which partially
-- updates an existing inference endpoint. The request body has the same
-- shape as 'InferenceConfig' (the @service@ + @service_settings@ +
-- @task_settings@ + @chunking_settings@ envelope) but the server treats
-- omitted fields as \"leave unchanged\" rather than requiring the full
-- create payload. The response is the updated endpoint as a bare
-- 'InferenceInfo' (the @InferenceEndpointInfo@ object, without the
-- @<task_type>\/<inference_id>@ key wrapper used by the list APIs).
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-inference-update>.
updateInferenceEndpoint ::
  TaskType ->
  InferenceId ->
  InferenceConfig ->
  BHRequest StatusDependant (ParsedEsResponse InferenceInfo)
updateInferenceEndpoint taskType' inferenceId config =
  withBHResponseParsedEsResponse $
    put @StatusDependant endpoint (encode config)
  where
    endpoint =
      mkEndpoint
        [ "_inference",
          taskTypeToText taskType',
          unInferenceId inferenceId,
          "_update"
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
-- * @'Just' tt@, no id      → @GET \/_inference\/{task_type}\/_all@ returns
--   the endpoints of that task type.
-- * @'Just' tt@, @'Just' iid@ → @GET \/_inference\/{task_type}\/{inference_id}@
--   returns a single endpoint.
--
-- Passing @'Just' iid@ without a task type is not a valid Elasticsearch
-- URL; in that case the builder falls back to @GET \/_inference@ (lists
-- every endpoint) rather than synthesising an unsupported path.
--
-- The response is a JSON object keyed by @<task_type>\/<inference_id>@;
-- the 'FromJSON' instance of 'InferenceEndpointsResponse' splits each
-- key and flattens the map into an 'InferenceEndpointsResponse', which
-- 'getInferenceEndpoints' unwraps via 'unInferenceEndpointsResponse'.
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
        mkEndpoint ["_inference", taskTypeToText tt, "_all"]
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

-- | 'streamCompletionInference' builds the 'BHRequest' for
-- @POST \/_inference\/completion\/{inference_id}\/_stream@
-- (Elasticsearch 8.12+, @operation-inference-stream-completion@), which
-- streams completion chunks (NDJSON, the opaque @_types.StreamResult@)
-- from a previously-configured completion endpoint. The full buffered
-- response body is returned as a lazy 'L.ByteString'; callers split it
-- into newline-delimited JSON chunks and decode each. The request body
-- reuses 'InferenceInput' (the @input@ \/ @task_settings@ envelope); the
-- @query@ \/ @input_type@ fields are optional and omitted when 'Nothing'.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-inference-stream-completion>.
streamCompletionInference ::
  InferenceId ->
  InferenceInput ->
  BHRequest StatusDependant L.ByteString
streamCompletionInference inferenceId input =
  postRaw endpoint (encode input)
  where
    endpoint =
      mkEndpoint
        [ "_inference",
          "completion",
          unInferenceId inferenceId,
          "_stream"
        ]

-- | 'streamChatCompletionInference' builds the 'BHRequest' for
-- @POST \/_inference\/chat_completion\/{inference_id}\/_stream@
-- (Elasticsearch 8.18+, @operation-inference-chat-completion-unified@),
-- which streams chat-completion chunks (NDJSON, the opaque
-- @_types.StreamResult@) from a previously-configured chat endpoint. The
-- full buffered response body is returned as a lazy 'L.ByteString'; callers
-- split it into newline-delimited JSON chunks and decode each. The request
-- body is a 'ChatCompletionRequest' (messages + optional model +
-- opaque task_settings for @tools@ \/ @reasoning@ \/ ...).
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-inference-chat-completion-unified>.
streamChatCompletionInference ::
  InferenceId ->
  ChatCompletionRequest ->
  BHRequest StatusDependant L.ByteString
streamChatCompletionInference inferenceId request =
  postRaw endpoint (encode request)
  where
    endpoint =
      mkEndpoint
        [ "_inference",
          "chat_completion",
          unInferenceId inferenceId,
          "_stream"
        ]

-- $dataStreamLifecycle
--
-- /Data Stream Lifecycle/ (ES 8.x+, also in ES 9.x) manages retention
-- and downsampling for a data stream without a full ILM policy. The
-- three builders below cover the PUT (set\/update), GET (retrieve) and
-- DELETE (remove) lifecycle endpoints. The wire format is identical
-- across ES 8.x and 9.x, so the request builders live here and are
-- re-exported by the ES9 client module.

-- | 'putDataStreamLifecycle' sets or updates the lifecycle of a data
-- stream. The body carries the lifecycle configuration
-- ('DataStreamLifecycle'); the path carries the stream name. Returns
-- 'Acknowledged' on success.
--
-- Setting a lifecycle on a non-existent stream fails with an HTTP error
-- (hence 'StatusDependant'), surfaced as an 'EsError'.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-lifecycle-api.html#put-data-stream-lifecycle>.
putDataStreamLifecycle ::
  DataStreamName ->
  DataStreamLifecycle ->
  BHRequest StatusDependant Acknowledged
putDataStreamLifecycle (DataStreamName dsName) lifecycle =
  put @StatusDependant ["_data_stream", dsName, "_lifecycle"] (encode lifecycle)

-- | 'putDataStreamsLifecycle' sets or updates the lifecycle of multiple
-- data streams in a single request. Issues a bulk
-- @PUT /_data_stream/_lifecycle@ with a body of the form
-- @{"data_streams":[{name,lifecycle},\u2026]}@ (see
-- 'PutDataStreamsLifecycleRequest'). Returns 'Acknowledged' on success.
--
-- Each 'DataStreamLifecycleInfo' in the request pairs a stream name
-- with its 'DataStreamLifecycle'; the @lifecycle@ field of an entry
-- may be 'Nothing' to disable lifecycle management for that stream.
-- Setting a lifecycle on a non-existent stream fails with an HTTP
-- error (hence 'StatusDependant'), surfaced as an 'EsError'.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-lifecycle-api.html#put-data-streams-lifecycle>.
putDataStreamsLifecycle ::
  PutDataStreamsLifecycleRequest ->
  BHRequest StatusDependant Acknowledged
putDataStreamsLifecycle =
  put @StatusDependant ["_data_stream", "_lifecycle"] . encode

-- | 'getDataStreamLifecycle' retrieves the lifecycle configuration of
-- one or more data streams.
--
-- * @'Nothing'@ or @'Just' []@  → @GET /_data_stream/_lifecycle@
--   returns the lifecycle of every data stream on the cluster.
-- * @'Just' names@              → @GET /_data_stream\/{a,b,c}/_lifecycle@
--   returns only the lifecycles of the named data streams (comma-joined
--   path segment, mirroring 'getDataStreams').
--
-- Streams that are not managed by a lifecycle appear in the response
-- with their @lifecycle@ field decoded as 'Nothing'.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-lifecycle-api.html#get-data-stream-lifecycle>.
getDataStreamLifecycle ::
  Maybe [DataStreamName] ->
  BHRequest StatusDependant GetDataStreamLifecyclesResponse
getDataStreamLifecycle mDataStreamNames =
  get @StatusDependant endpoint
  where
    endpoint = case mDataStreamNames of
      Nothing -> ["_data_stream", "_lifecycle"]
      Just [] -> ["_data_stream", "_lifecycle"]
      Just (first : rest) ->
        ["_data_stream", T.intercalate "," (renderDataStreamName <$> (first : rest)), "_lifecycle"]
    renderDataStreamName (DataStreamName dsName) = dsName

-- | 'deleteDataStreamLifecycle' removes the lifecycle configuration
-- from a data stream, rendering it unmanaged by the data stream
-- lifecycle. Returns 'Acknowledged' on success.
--
-- Deleting the lifecycle of a non-existent stream fails with an HTTP
-- error (hence 'StatusDependant'), surfaced as an 'EsError'.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-lifecycle-api.html#delete-data-stream-lifecycle>.
deleteDataStreamLifecycle ::
  DataStreamName ->
  BHRequest StatusDependant Acknowledged
deleteDataStreamLifecycle (DataStreamName dsName) =
  delete @StatusDependant ["_data_stream", dsName, "_lifecycle"]

-- $dataStreamOptions
--
-- /Data Stream Options/ (ES 8.19+, also in ES 9.x) expose per-stream
-- feature toggles that live outside the lifecycle and ILM machinery
-- (currently just the @failure_store@). The wire format is identical
-- across ES 8.19+ and 9.x, so the request builders live here and are
-- re-exported by the ES9 client module.
--
-- /Path-segment asymmetry/: 'getDataStreamOptions' omits the name
-- segment when given @'Nothing'@ or @'Just' []@ (matching
-- 'getDataStreams'); 'updateDataStreamOptions' and
-- 'deleteDataStreamOptions' substitute the wildcard @*@ in that case,
-- because the ES API requires the @{name}@ segment on PUT and DELETE.
-- The wildcard is a cluster-wide fan-out — see the @CAUTION@ haddock
-- on each builder.

-- | 'getDataStreamOptions' retrieves the options (e.g. failure store
-- configuration) of one or more data streams.
--
-- * @'Nothing'@ or @'Just' []@  → @GET /_data_stream/_options@
--   returns the options of every data stream on the cluster.
-- * @'Just' names@              → @GET /_data_stream\/{a,b,c}/_options@
--   returns only the options of the named data streams (comma-joined
--   path segment, mirroring 'getDataStreams'). Wildcards (@*@) and
--   @_all@ are accepted by the server in place of literal names.
--
-- Streams that have no options set appear in the response with their
-- @options@ field decoded as 'Nothing'.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-indices-get-data-stream-options>.
getDataStreamOptions ::
  Maybe [DataStreamName] ->
  BHRequest StatusDependant GetDataStreamOptionsResponse
getDataStreamOptions mDataStreamNames =
  get @StatusDependant endpoint
  where
    endpoint = case mDataStreamNames of
      Nothing -> ["_data_stream", "_options"]
      Just [] -> ["_data_stream", "_options"]
      Just (first : rest) ->
        ["_data_stream", T.intercalate "," (renderDataStreamName <$> (first : rest)), "_options"]
    renderDataStreamName (DataStreamName dsName) = dsName

-- | 'updateDataStreamOptions' sets the options (e.g. failure store
-- configuration) of one or more data streams. The body carries an
-- 'UpdateDataStreamOptionsRequest'; the @failure_store@ override it
-- describes is applied to every stream resolved by the path's
-- name expression (literal names, comma-separated lists or
-- wildcards — see 'getDataStreamOptions').
--
-- /CAUTION/: when given @'Nothing'@ or @'Just' []@, the builder
-- substitutes the wildcard @*@ for the @{name}@ path segment, so the
-- @failure_store@ override is applied to /every/ data stream on the
-- cluster. Pass an explicit 'DataStreamName' list if you want to
-- scope the update.
--
-- Referencing a non-existent stream surfaces as an 'EsError'. The
-- server's reaction to an empty PUT body (@{ }@, no @failure_store@
-- key) is not specified by the ES docs and may be rejected; prefer
-- sending an explicit 'DataStreamFailureStore'.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-indices-put-data-stream-options>.
updateDataStreamOptions ::
  Maybe [DataStreamName] ->
  UpdateDataStreamOptionsRequest ->
  BHRequest StatusDependant Acknowledged
updateDataStreamOptions mDataStreamNames req =
  put @StatusDependant endpoint (encode req)
  where
    endpoint = case mDataStreamNames of
      Nothing -> ["_data_stream", "*", "_options"]
      Just [] -> ["_data_stream", "*", "_options"]
      Just (first : rest) ->
        ["_data_stream", T.intercalate "," (renderDataStreamName <$> (first : rest)), "_options"]
    renderDataStreamName (DataStreamName dsName) = dsName

-- | 'deleteDataStreamOptions' removes the options (e.g. failure store
-- configuration) from one or more data streams, resetting them to
-- their defaults. Returns 'Acknowledged' on success. The path's name
-- expression follows the same comma-separated\/wildcard rules as
-- 'getDataStreamOptions'.
--
-- /CAUTION/: when given @'Nothing'@ or @'Just' []@, the builder
-- substitutes the wildcard @*@ for the @{name}@ path segment, so the
-- options are reset on /every/ data stream on the cluster. Pass an
-- explicit 'DataStreamName' list if you want to scope the deletion.
--
-- Deleting the options of a non-existent stream fails with an HTTP
-- error (hence 'StatusDependant'), surfaced as an 'EsError'.
--
-- See
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-indices-delete-data-stream-options>.
deleteDataStreamOptions ::
  Maybe [DataStreamName] ->
  BHRequest StatusDependant Acknowledged
deleteDataStreamOptions mDataStreamNames =
  delete @StatusDependant endpoint
  where
    endpoint = case mDataStreamNames of
      Nothing -> ["_data_stream", "*", "_options"]
      Just [] -> ["_data_stream", "*", "_options"]
      Just (first : rest) ->
        ["_data_stream", T.intercalate "," (renderDataStreamName <$> (first : rest)), "_options"]
    renderDataStreamName (DataStreamName dsName) = dsName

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

-- | 'eqlSearchWith' is the fully-parameterised form of 'eqlSearch'
-- (Elasticsearch 8.x). The wire format is identical to ES 7.10+, so the
-- ES7 request builder is reused verbatim. See 'Requests7.eqlSearchWith'
-- for the parameter semantics.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/eql-search-api.html>.
eqlSearchWith ::
  (FromJSON a) =>
  IndexName ->
  EQLSearchOptions ->
  EQLRequest ->
  BHRequest StatusDependant (ParsedEsResponse (EQLResult a))
eqlSearchWith = Requests7.eqlSearchWith

-- | 'getEQLSearch' builds the 'BHRequest' for the async EQL
-- @GET /_eql/search\/{id}@ endpoint (Elasticsearch 8.x). The wire format
-- is identical to ES 7.10+, so the ES7 request builder is reused
-- verbatim.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-eql-get>.
getEQLSearch ::
  (FromJSON a) =>
  EQLSearchId ->
  Maybe Text ->
  BHRequest StatusDependant (ParsedEsResponse (EQLResult a))
getEQLSearch = Requests7.getEQLSearch

-- | 'getEQLStatus' builds the 'BHRequest' for the async EQL status
-- @GET /_eql/search/status\/{id}@ endpoint (Elasticsearch 8.x). The wire
-- format is identical to ES 7.10+, so the ES7 request builder is reused
-- verbatim.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-eql-get-status>.
getEQLStatus ::
  EQLSearchId ->
  BHRequest StatusDependant EQLStatus
getEQLStatus = Requests7.getEQLStatus

-- | 'deleteEQLSearch' builds the 'BHRequest' for the EQL
-- @DELETE /_eql/search/{id}@ endpoint on Elasticsearch 8. The wire
-- format is identical to ES 7.10+, so the ES7 request builder is
-- reused verbatim.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-eql-delete>.
deleteEQLSearch ::
  EQLSearchId ->
  BHRequest StatusIndependant Acknowledged
deleteEQLSearch = Requests7.deleteEQLSearch

-- | 'getTermsEnum' builds the 'BHRequest' for the terms enum
-- @POST \/{index}\/_terms_enum@ endpoint (Elasticsearch >= 7.10). The
-- wire format is identical to ES 7.10+, so the ES7 request builder is
-- reused verbatim.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-terms-enum.html>.
getTermsEnum ::
  Maybe [IndexName] ->
  FieldName ->
  Maybe Text ->
  BHRequest StatusDependant TermsEnumResponse
getTermsEnum = Requests7.getTermsEnum

-- | 'getTermsEnumWith' is the fully-parameterised variant of
-- 'getTermsEnum' (ES >= 7.10). The wire format is identical to
-- ES 7.10+, so the ES7 request builder is reused verbatim.
getTermsEnumWith ::
  Maybe [IndexName] ->
  TermsEnumOptions ->
  TermsEnumRequest ->
  BHRequest StatusDependant TermsEnumResponse
getTermsEnumWith = Requests7.getTermsEnumWith

-- | 'putQueryRuleset' builds the 'BHRequest' for
-- @PUT \/_query_rules\/{ruleset_id}@ (Elasticsearch 8.9+), which
-- creates or replaces a query ruleset. The body is the encoded
-- 'QueryRuleset'; the server returns a 'QueryRulesetPutResponse'
-- whose @result@ field is @"created"@ or @"updated"@.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/put-query-ruleset.html>.
putQueryRuleset ::
  RulesetId ->
  QueryRuleset ->
  BHRequest StatusDependant QueryRulesetPutResponse
putQueryRuleset rulesetId ruleset =
  put @StatusDependant endpoint (encode ruleset)
  where
    endpoint = mkEndpoint ["_query_rules", unRulesetId rulesetId]

-- | 'getQueryRuleset' builds the 'BHRequest' for
-- @GET \/_query_rules\/{ruleset_id}@ (Elasticsearch 8.9+), which
-- returns the stored ruleset and its metadata. A @404@ for a missing
-- ruleset surfaces as an 'EsError'; wrap with 'tryPerformBHRequest'
-- for miss-tolerant reads.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/get-query-ruleset.html>.
getQueryRuleset ::
  RulesetId ->
  BHRequest StatusDependant QueryRulesetInfo
getQueryRuleset rulesetId =
  get @StatusDependant endpoint
  where
    endpoint = mkEndpoint ["_query_rules", unRulesetId rulesetId]

-- | 'deleteQueryRuleset' builds the 'BHRequest' for
-- @DELETE \/_query_rules\/{ruleset_id}@ (Elasticsearch 8.9+), which
-- removes a ruleset. Returns 'Acknowledged' on success. Deleting a
-- non-existent ruleset surfaces as an 'EsError'; wrap with
-- 'tryPerformBHRequest' for miss-tolerant deletion.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/delete-query-ruleset.html>.
deleteQueryRuleset ::
  RulesetId ->
  BHRequest StatusDependant Acknowledged
deleteQueryRuleset rulesetId =
  delete (mkEndpoint ["_query_rules", unRulesetId rulesetId])

-- | 'testQueryRuleset' builds the 'BHRequest' for
-- @POST \/_query_rules\/{ruleset_id}\/_test@ (Elasticsearch 8.10+),
-- which evaluates the supplied 'QueryRulesetTest' match criteria
-- against every rule in the stored ruleset and reports the matching
-- rule identifiers. The body is the encoded 'QueryRulesetTest'; the
-- server returns a 'QueryRulesetTestResponse'.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/test-query-ruleset.html>.
testQueryRuleset ::
  RulesetId ->
  QueryRulesetTest ->
  BHRequest StatusDependant QueryRulesetTestResponse
testQueryRuleset rulesetId body =
  post @StatusDependant endpoint (encode body)
  where
    endpoint = mkEndpoint ["_query_rules", unRulesetId rulesetId, "_test"]

-- | 'putSearchApplication' builds the 'BHRequest' for
-- @PUT \/_application\/search_application\/{name}@ (Elasticsearch 8.6+),
-- which creates or replaces a search application. The body is a
-- 'SearchApplication' record: its 'saIndices' field (a non-empty list of
-- 'IndexName', encoded as the @indices@ JSON array) is required and
-- names the search application's target indices, while
-- 'saAnalyticsCollectionName' (encoded as @analytics_collection_name@)
-- and 'saTemplate' (encoded as @template@) are optional. The server
-- returns a 'SearchApplicationPutResponse' whose @result@ field is
-- @"created"@ or @"updated"@.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-application-apis.html>.
putSearchApplication ::
  SearchApplicationName ->
  SearchApplication ->
  BHRequest StatusDependant SearchApplicationPutResponse
putSearchApplication appName app =
  putSearchApplicationWith appName defaultSearchApplicationPutOptions app

-- | 'putSearchApplicationWith' is the fully-parameterised form of
-- 'putSearchApplication'. 'SearchApplicationPutOptions' carries the
-- @create@ query parameter documented at
-- <https://www.elastic.co/docs/api/doc/elasticsearch/v8/operation/operation-search-application-put>:
-- passing @'Just' 'True'@ emits @?create=true@, which makes the request
-- fail if the search application already exists. Passing
-- 'defaultSearchApplicationPutOptions' yields a request byte-for-byte
-- identical to 'putSearchApplication'.
putSearchApplicationWith ::
  SearchApplicationName ->
  SearchApplicationPutOptions ->
  SearchApplication ->
  BHRequest StatusDependant SearchApplicationPutResponse
putSearchApplicationWith appName opts app =
  put @StatusDependant endpoint (encode app)
  where
    endpoint =
      mkEndpoint ["_application", "search_application", unSearchApplicationName appName]
        `withQueries` queries
    queries =
      catMaybes
        [ ("create",) . Just . boolText <$> sapoCreate opts
        ]
    boolText :: Bool -> Text
    boolText True = "true"
    boolText False = "false"

-- | 'getSearchApplication' builds the 'BHRequest' for
-- @GET \/_application\/search_application\/{name}@ (Elasticsearch 8.6+),
-- which returns the stored search application and its metadata. A @404@
-- for a missing application surfaces as an 'EsError'; wrap with
-- 'tryPerformBHRequest' for miss-tolerant reads.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-application-apis.html>.
getSearchApplication ::
  SearchApplicationName ->
  BHRequest StatusDependant SearchApplicationInfo
getSearchApplication appName =
  get @StatusDependant endpoint
  where
    endpoint = mkEndpoint ["_application", "search_application", unSearchApplicationName appName]

-- | 'deleteSearchApplication' builds the 'BHRequest' for
-- @DELETE \/_application\/search_application\/{name}@ (Elasticsearch
-- 8.6+), which removes a search application. Returns 'Acknowledged' on
-- success. Deleting a non-existent application surfaces as an
-- 'EsError'; wrap with 'tryPerformBHRequest' for miss-tolerant
-- deletion.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-application-apis.html>.
deleteSearchApplication ::
  SearchApplicationName ->
  BHRequest StatusDependant Acknowledged
deleteSearchApplication appName =
  delete (mkEndpoint ["_application", "search_application", unSearchApplicationName appName])

-- | 'searchApplication' builds the 'BHRequest' for
-- @POST \/_application\/search_application\/{name}\/_search@
-- (Elasticsearch 8.6+), which runs the search application's stored
-- template against its indices. The optional
-- 'SearchApplicationSearchParams' carries per-request template
-- parameter overrides; 'Nothing' runs the template with its defaults.
-- The response is a regular 'SearchResult' parameterized by the
-- document-source type @a@.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-application-apis.html>.
searchApplication ::
  (FromJSON a) =>
  SearchApplicationName ->
  Maybe SearchApplicationSearchParams ->
  BHRequest StatusDependant (ParsedEsResponse (SearchResult a))
searchApplication appName mParams =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint body
  where
    endpoint = mkEndpoint ["_application", "search_application", unSearchApplicationName appName, "_search"]
    body = maybe L.empty encode mParams
