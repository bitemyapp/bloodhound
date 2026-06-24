{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Database.Bloodhound.ElasticSearch7.Requests
  ( module Reexport,
    openPointInTime,
    openPointInTimeWith,
    openPointInTimeWithBody,
    closePointInTime,
    listAllPITs,
    getDataStreams,
    getDataStreamStats,
    createDataStream,
    dataStreamExists,
    deleteDataStream,
    migrateToDataStream,
    promoteDataStream,
    putDataStreamLifecycle,
    putDataStreamsLifecycle,
    getDataStreamLifecycle,
    deleteDataStreamLifecycle,
    modifyDataStream,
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

import Data.Aeson
import qualified Data.Text as T
import Database.Bloodhound.Client.Cluster
import Database.Bloodhound.Common.Requests as Reexport
import Database.Bloodhound.ElasticSearch7.Types
import Database.Bloodhound.Internal.Utils.Requests
import Database.Bloodhound.Internal.Versions.Common.Types.KeepAlive
import Prelude hiding (filter, head)

-- | 'openPointInTime' opens a point in time for an index given an 'IndexName',
-- using the supplied 'KeepAlive' duration (e.g. @keepAliveMinutes 1@). Note
-- that the point in time should be closed with 'closePointInTime' as soon
-- as it is no longer needed.
--
-- Equivalent to 'openPointInTimeWith' with 'defaultPITOptions' (no
-- optional URI parameters). See 'openPointInTimeWith' for the
-- parameterized variant (routing, preference, expand_wildcards).
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/point-in-time-api.html>.
openPointInTime ::
  IndexName ->
  KeepAlive ->
  BHRequest StatusDependant (ParsedEsResponse OpenPointInTimeResponse)
openPointInTime indexName keepAlive =
  openPointInTimeWith indexName keepAlive defaultPITOptions

-- | 'openPointInTimeWith' is the parameterized variant of
-- 'openPointInTime': it forwards the supplied 'PITOptions' as
-- query-string parameters in addition to the mandatory @keep_alive@.
-- Only the parameters accepted by the Elasticsearch PIT endpoint are
-- emitted (@routing@, @preference@, @expand_wildcards@,
-- @ignore_unavailable@, @allow_partial_search_results@,
-- @max_concurrent_shard_requests@); the OpenSearch-only
-- 'Database.Bloodhound.Internal.Versions.Common.Types.PointInTime.pitoTarget'
-- and
-- 'Database.Bloodhound.Internal.Versions.Common.Types.PointInTime.pitoAllowPartialPITCreation'
-- fields are silently dropped by this builder. Pass
-- 'Database.Bloodhound.Internal.Versions.Common.Types.PointInTime.defaultPITOptions'
-- to reproduce the wire shape of 'openPointInTime'. To send an
-- @index_filter@ body, use 'openPointInTimeWithBody'.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/point-in-time-api.html>.
openPointInTimeWith ::
  IndexName ->
  KeepAlive ->
  PITOptions ->
  BHRequest StatusDependant (ParsedEsResponse OpenPointInTimeResponse)
openPointInTimeWith indexName keepAlive opts =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint emptyBody
  where
    endpoint =
      [unIndexName indexName, "_pit"]
        `withQueries` (("keep_alive", Just (keepAliveToText keepAlive)) : pitOptionsParams opts)

-- | 'openPointInTimeWithBody' is the body-carrying variant of
-- 'openPointInTimeWith' on Elasticsearch 7: in addition to the
-- 'PITOptions' URI parameters (forwarded exactly as in
-- 'openPointInTimeWith') and the mandatory @keep_alive@, it sends the
-- supplied 'OpenPointInTimeBody' as the JSON request body. This is the
-- only way to supply an @index_filter@ query, which filters indices out
-- of the PIT when it rewrites to @match_none@ on every shard. Pass
-- 'defaultOpenPointInTimeBody' to send an empty (@{}@) body.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/point-in-time-api.html>.
openPointInTimeWithBody ::
  IndexName ->
  KeepAlive ->
  OpenPointInTimeBody ->
  PITOptions ->
  BHRequest StatusDependant (ParsedEsResponse OpenPointInTimeResponse)
openPointInTimeWithBody indexName keepAlive body opts =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode body)
  where
    endpoint =
      [unIndexName indexName, "_pit"]
        `withQueries` (("keep_alive", Just (keepAliveToText keepAlive)) : pitOptionsParams opts)

-- | 'closePointInTime' closes a point in time given a 'ClosePointInTime'.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/point-in-time-api.html>.
closePointInTime ::
  ClosePointInTime ->
  BHRequest StatusDependant (ParsedEsResponse ClosePointInTimeResponse)
closePointInTime q = do
  withBHResponseParsedEsResponse $ deleteWithBody @StatusDependant ["_pit"] (encode q)

-- | 'listAllPITs' returns every currently-open point in time on the cluster
-- via @GET /_pit@ (Elasticsearch >= 7.16). Each 'PITInfo' carries the PIT
-- id and its current @keep_alive@. The wire format is identical across
-- ES 7.16+ and 8.x, so the request builder lives here and is re-exported
-- by the ES8 client module. Elasticsearch 9 removed @GET /_pit@ (the
-- server answers @405 Method Not Allowed@, @Allow: POST,DELETE@), so the
-- ES9 client does /not/ re-export it.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/point-in-time-api.html>.
listAllPITs ::
  BHRequest StatusDependant [PITInfo]
listAllPITs =
  listPITs <$> get @StatusDependant ["_pit"]

-- $dataStreams
--
-- /Data Streams/ are the recommended way to model time-series and
-- append-only data in Elasticsearch 7.x, 8.x and 9.x. The wire format is
-- identical across all three versions, so the request builder lives
-- here and is re-exported by the ES8 and ES9 client modules.

-- | 'getDataStreams' lists data streams.
--
-- * @'Nothing'@ or @'Just' []@  → @GET /_data_stream@ returns every data
--   stream on the cluster.
-- * @'Just' names@              → @GET /_data_stream\/{a,b,c}@ returns
--   only the named data streams (comma-joined path segment, mirroring
--   the @GET /_ilm/policy/{id}@ multi-id convention).
--
-- The response is wrapped in a @data_streams@ array, so the body
-- decoder unwraps 'GetDataStreamsResponse' and returns a flat list of
-- 'DataStreamInfo' (a type alias for 'DataStream').
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-apis.html#get-data-streams>.
getDataStreams ::
  Maybe [DataStreamName] ->
  BHRequest StatusDependant [DataStreamInfo]
getDataStreams mDataStreamNames =
  dataStreams <$> get @StatusDependant endpoint
  where
    endpoint = case mDataStreamNames of
      Nothing -> ["_data_stream"]
      Just [] -> ["_data_stream"]
      Just (first : rest) ->
        ["_data_stream", T.intercalate "," (renderDataStreamName <$> (first : rest))]
    renderDataStreamName (DataStreamName dsName) = dsName

-- | 'getDataStreamStats' returns statistics about one or more data
-- streams (document counts, store sizes, shard counts, etc.).
--
-- * @'Nothing'@ or @'Just' []@  → @GET /_data_stream/_stats@ returns
--   statistics for every data stream on the cluster.
-- * @'Just' names@              → @GET /_data_stream\/{a,b,c}/_stats@
--   returns statistics for only the named data streams (comma-joined
--   path segment, mirroring 'getDataStreams').
--
-- The response carries the @_shards@ summary, cluster-wide aggregates
-- (@data_stream_count@, @backing_indices@, @total_store_size_bytes@,
-- @total_store_size@) and a per-stream breakdown in @data_streams@.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-apis.html#get-data-stream-stats>.
getDataStreamStats ::
  Maybe [DataStreamName] ->
  BHRequest StatusDependant DataStreamStats
getDataStreamStats mDataStreamNames =
  get @StatusDependant endpoint
  where
    endpoint = case mDataStreamNames of
      Nothing -> ["_data_stream", "_stats"]
      Just [] -> ["_data_stream", "_stats"]
      Just (first : rest) ->
        ["_data_stream", T.intercalate "," (renderDataStreamName <$> (first : rest)), "_stats"]
    renderDataStreamName (DataStreamName dsName) = dsName

-- | 'createDataStream' creates a data stream with the given name. The
-- request carries no body: Elasticsearch derives the stream's
-- configuration (mappings, settings, lifecycle) from the matching index
-- template, which must already define a @data_stream@ object. Returns
-- 'Acknowledged' on success.
--
-- Requires Elasticsearch >= 7.9. The wire format is identical across
-- ES 7.x, 8.x and 9.x, so the request builder lives here and is
-- re-exported by the ES8 and ES9 client modules.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-apis.html#create-data-stream>.
createDataStream ::
  DataStreamName ->
  BHRequest StatusDependant Acknowledged
createDataStream (DataStreamName dsName) =
  put @StatusDependant ["_data_stream", dsName] emptyBody

-- | 'dataStreamExists' checks whether a data stream with the given
-- name exists. Issues a @HEAD /_data_stream\/{name}@ request and
-- returns 'True' on any 2xx response, 'False' otherwise. The wire
-- format is identical across ES 7.x, 8.x and 9.x, so the request
-- builder lives here and is re-exported by the ES8 and ES9 client
-- modules.
--
-- Requires Elasticsearch >= 7.9.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-apis.html>.
dataStreamExists ::
  DataStreamName ->
  BHRequest StatusDependant Bool
dataStreamExists (DataStreamName dsName) =
  doesExist ["_data_stream", dsName]

-- | 'deleteDataStream' deletes a data stream and its backing indices.
-- Returns 'Acknowledged' on success. Deleting a non-existent stream
-- fails with an HTTP error (hence 'StatusDependant'), surfaced as an
-- 'EsError' rather than being swallowed.
--
-- Requires Elasticsearch >= 7.9. The wire format is identical across
-- ES 7.x, 8.x and 9.x, so the request builder lives here and is
-- re-exported by the ES8 and ES9 client modules.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-apis.html#delete-data-stream>.
deleteDataStream ::
  DataStreamName ->
  BHRequest StatusDependant Acknowledged
deleteDataStream (DataStreamName dsName) =
  delete @StatusDependant ["_data_stream", dsName]

-- | 'migrateToDataStream' converts an existing alias (whose write index
-- is a hidden or data-stream-compatible backing index) into a data
-- stream. The request carries no body: Elasticsearch derives the
-- stream's configuration from the alias and its write index, which
-- must already be set up correctly. Returns 'Acknowledged' on success.
--
-- Migrating an alias that does not exist, or whose write index is not
-- eligible, fails with an HTTP error (hence 'StatusDependant'),
-- surfaced as an 'EsError'.
--
-- Requires Elasticsearch >= 7.9. The wire format is identical across
-- ES 7.x, 8.x and 9.x, so the request builder lives here and is
-- re-exported by the ES8 and ES9 client modules.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-apis.html#migrate-to-data-stream>.
migrateToDataStream ::
  IndexAliasName ->
  BHRequest StatusDependant Acknowledged
migrateToDataStream aliasName =
  post @StatusDependant ["_data_stream", "_migrate", unIndexName (indexAliasName aliasName)] emptyBody

-- | 'promoteDataStream' promotes a frozen or cloned data stream back to a
-- regular data stream. Used during disaster recovery: a stream that was
-- fenced (e.g. cloned during failover) is read-only until promoted. The
-- request carries no body. Returns 'Acknowledged' on success.
--
-- Promoting a non-existent stream, or a stream that is not currently
-- frozen, fails with an HTTP error (hence 'StatusDependant'), surfaced
-- as an 'EsError'.
--
-- Requires Elasticsearch >= 7.9. The wire format is identical across
-- ES 7.x, 8.x and 9.x, so the request builder lives here and is
-- re-exported by the ES8 and ES9 client modules.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-apis.html#promote-data-stream>.
promoteDataStream ::
  DataStreamName ->
  BHRequest StatusDependant Acknowledged
promoteDataStream (DataStreamName dsName) =
  post @StatusDependant ["_data_stream", "_promote", dsName] emptyBody

-- $dataStreamLifecycle
--
-- /Data Stream Lifecycle/ (ES 8.x+, back-filled to ES 7.17.x) manages
-- retention and downsampling for a data stream without a full ILM
-- policy. The three builders below cover the PUT (set\/update), GET
-- (retrieve) and DELETE (remove) lifecycle endpoints. The wire format
-- is identical across ES 7.x, 8.x and 9.x, so the request builders
-- live here and are re-exported by the ES8 and ES9 client modules.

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
-- The wire format is identical across ES 7.x, 8.x and 9.x, so the
-- request builder lives here and is re-exported by the ES8 and ES9
-- client modules.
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

-- | 'modifyDataStream' changes the backing indices of one or more data
-- streams in a single batched request. The body carries a list of
-- 'ModifyDataStreamAction's (add\/remove backing index); each action
-- references its own 'DataStreamName', so the path carries no stream
-- name. Returns 'Acknowledged' on success.
--
-- Referencing a non-existent data stream, or adding\/removing an index
-- that is not eligible, fails with an HTTP error (hence
-- 'StatusDependant'), surfaced as an 'EsError'. An empty actions list
-- is rejected by the server.
--
-- Requires Elasticsearch >= 7.16. The wire format is identical across
-- ES 7.x, 8.x and 9.x, so the request builder lives here and is
-- re-exported by the ES8 and ES9 client modules.
--
-- See
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/data-stream-apis.html#modify-data-stream>.
modifyDataStream ::
  ModifyDataStreamRequest ->
  BHRequest StatusDependant Acknowledged
modifyDataStream req =
  post @StatusDependant ["_data_stream", "_modify"] (encode req)

-- $dataStreamOptions
--
-- /Data Stream Options/ (ES 8.19+, also in ES 9.x) expose per-stream
-- feature toggles that live outside the lifecycle and ILM machinery
-- (currently just the @failure_store@). The wire format is identical
-- across ES 8.19+ and 9.x, so the request builders live here and are
-- re-exported by the ES8 and ES9 client modules.
--
-- Note: these endpoints do NOT exist in ES 7.x. The shared placement
-- follows the project's \"one wire format, one builder\" convention
-- rather than actual server availability; users of the ES7 client
-- should restrict themselves to clusters running ES 8.19 or newer.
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
-- Requires Elasticsearch >= 8.19. The wire format is identical
-- across ES 8.19+ and 9.x, so the request builder lives here and is
-- re-exported by the ES8 and ES9 client modules.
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
-- Requires Elasticsearch >= 8.19. The wire format is identical
-- across ES 8.19+ and 9.x, so the request builder lives here and is
-- re-exported by the ES8 and ES9 client modules.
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
-- Requires Elasticsearch >= 8.19. The wire format is identical
-- across ES 8.19+ and 9.x, so the request builder lives here and is
-- re-exported by the ES8 and ES9 client modules.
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

-- $eql
--
-- /Event Query Language/ (EQL) is an event-based query language for
-- sequences and time-series data. The synchronous search endpoint
-- @POST /{index}/_eql/search@ was added in Elasticsearch 7.10 and the
-- wire format is identical across ES 7.x, 8.x and 9.x, so the request
-- builder lives here and is re-exported by the ES8 and ES9 client
-- modules.

-- | 'eqlSearch' builds the 'BHRequest' for the EQL
-- @POST /{index}/_eql/search@ endpoint (Elasticsearch >= 7.10). The body
-- is the encoded 'EQLRequest' (whose 'eqlQuery' field holds the EQL
-- source); the response is parsed into 'EQLResult'.
--
-- The result is parameterized by the document-source type @a@: pass the
-- concrete type you want @_source@ decoded into (e.g.
-- @eqlSearch \@MyEvent ...@).
--
-- Equivalent to @'eqlSearchWith' indexName 'defaultEQLSearchOptions' req@.
-- For URI query parameters (@allow_no_indices@, @expand_wildcards@,
-- @ignore_unavailable@, @ccs_minimize_roundtrips@, @keep_alive@,
-- @keep_on_completion@, @wait_for_completion_timeout@,
-- @allow_partial_search_results@, @allow_partial_sequence_results@), use
-- 'eqlSearchWith'.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/eql-search-api.html>.
eqlSearch ::
  (FromJSON a) =>
  IndexName ->
  EQLRequest ->
  BHRequest StatusDependant (ParsedEsResponse (EQLResult a))
eqlSearch indexName = eqlSearchWith indexName defaultEQLSearchOptions

-- | 'eqlSearchWith' is the fully-parameterised form of 'eqlSearch'. Every
-- URI parameter accepted by @/{index}/_eql/search@ is exposed via
-- 'EQLSearchOptions'; the 'EQLRequest' body carries the @query@ and every
-- other body parameter. 'defaultEQLSearchOptions' makes this
-- byte-for-byte identical to the simple form (modulo the extra body
-- fields you set).
--
-- The result is parameterized by the document-source type @a@: pass the
-- concrete type you want @_source@ decoded into (e.g.
-- @eqlSearchWith \@MyEvent ...@).
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/eql-search-api.html>.
eqlSearchWith ::
  (FromJSON a) =>
  IndexName ->
  EQLSearchOptions ->
  EQLRequest ->
  BHRequest StatusDependant (ParsedEsResponse (EQLResult a))
eqlSearchWith indexName opts req =
  withBHResponseParsedEsResponse $
    post @StatusDependant endpoint (encode req)
  where
    endpoint =
      mkEndpoint [unIndexName indexName, "_eql", "search"]
        `withQueries` eqlSearchOptionsParams opts

-- | 'getEQLSearch' builds the 'BHRequest' for the async EQL
-- @GET /_eql/search\/{id}@ endpoint (Elasticsearch >= 7.10), which
-- fetches the deferred results of an EQL search whose
-- 'eqlWaitForCompletionTimeout' elapsed before completion.
--
-- The @id@ is the 'EQLSearchId' returned in the initial 'eqlSearch'
-- response; the result is the same 'EQLResult' shape, parameterized by
-- the document-source type @a@ (pass the concrete type with
-- @getEQLSearch \@MyEvent ...@).
--
-- The optional 'Text' sets @wait_for_completion_timeout@ as a query
-- parameter (duration string such as @"5s"@); 'Nothing' uses the
-- server default (return immediately with the current state). This
-- matches the 'getAsyncESQL' polling primitive so callers can long-poll
-- a still-running search instead of tight-looping.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-eql-get>.
getEQLSearch ::
  (FromJSON a) =>
  EQLSearchId ->
  Maybe T.Text ->
  BHRequest StatusDependant (ParsedEsResponse (EQLResult a))
getEQLSearch (EQLSearchId searchId) mTimeout =
  withBHResponseParsedEsResponse $
    get @StatusDependant endpoint
  where
    endpoint =
      mkEndpoint ["_eql", "search", searchId]
        `withQueries` eqlWaitForCompletionTimeoutQuery mTimeout

-- | Render the @wait_for_completion_timeout@ query parameter used by
-- @GET /_eql/search\/{id}@. 'Nothing' omits the parameter entirely,
-- letting Elasticsearch apply its own default. Mirrors the
-- 'waitForCompletionTimeoutQuery' helper used by 'getAsyncESQL'.
eqlWaitForCompletionTimeoutQuery :: Maybe T.Text -> [(T.Text, Maybe T.Text)]
eqlWaitForCompletionTimeoutQuery = \case
  Nothing -> []
  Just t -> [("wait_for_completion_timeout", Just t)]

-- | 'getEQLStatus' builds the 'BHRequest' for the async EQL
-- @GET /_eql/search/status\/{id}@ endpoint (Elasticsearch >= 7.10),
-- which returns only the status of an async EQL search without fetching
-- the results.
--
-- The @id@ is the 'EQLSearchId' returned in the initial 'eqlSearch'
-- response. The response is an 'EQLStatus' carrying 'eqlStatusIsRunning',
-- 'eqlStatusIsPartial', and (once complete) 'eqlStatusCompletionStatus'.
--
-- The wire format is identical across ES 7.x, 8.x and 9.x, so the
-- request builder lives here and is re-exported by the ES8 and ES9
-- client modules.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-eql-get-status>.
getEQLStatus ::
  EQLSearchId ->
  BHRequest StatusDependant EQLStatus
getEQLStatus (EQLSearchId searchId) =
  get @StatusDependant (mkEndpoint ["_eql", "search", "status", searchId])

-- | 'deleteEQLSearch' builds the 'BHRequest' for the EQL
-- @DELETE /_eql/search/{id}@ endpoint (Elasticsearch >= 7.10), which
-- deletes an async EQL search result and its context by id. Returns
-- 'Acknowledged' on success.
--
-- The wire format is identical across ES 7.x, 8.x and 9.x, so the
-- request builder lives here and is re-exported by the ES8 and ES9
-- client modules.
--
-- For more information see
-- <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-eql-delete>.
deleteEQLSearch ::
  EQLSearchId ->
  BHRequest StatusIndependant Acknowledged
deleteEQLSearch (EQLSearchId i) =
  delete (mkEndpoint ["_eql", "search", i])

-- $termsEnum
--
-- /Terms Enum/ (Elasticsearch >= 7.10) returns the terms of a field
-- for auto-complete use cases. The endpoint is @GET \/{index}\\/_terms_enum@
-- and carries its parameters (the @field@ to inspect, an optional
-- @string@ prefix, @size@, @timeout@, @case_insensitive@, @index_filter@,
-- @search_after@) in the request body despite the GET
-- method — see 'getWithBody'. The wire format is identical across
-- ES 7.x, 8.x and 9.x, so the request builders live here and are
-- re-exported by the ES8 and ES9 client modules.

-- | 'getTermsEnum' returns a list of terms in @field@ for
-- auto-complete use cases. Pass a non-empty index list (or a single
-- index) to target; @'Nothing'@ or @'Just' []@ produces the bare
-- @GET /_terms_enum@ path, which Elasticsearch rejects because a
-- @<target>@ path segment is mandatory — callers should therefore
-- always pass a non-empty list. The optional 'Text' is the @string@
-- prefix to match (auto-complete seed); 'Nothing' asks for any term
-- the server is willing to return.
--
-- Equivalent to @'getTermsEnumWith' mIndices 'defaultTermsEnumOptions' req@
-- with @req@ carrying only the @field@ and the optional @string@. For
-- @size@, @timeout@, @case_insensitive@, @index_filter@ or
-- @search_after@, use 'getTermsEnumWith'.
--
-- For more information see
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/search-terms-enum.html>.
getTermsEnum ::
  Maybe [IndexName] ->
  FieldName ->
  Maybe T.Text ->
  BHRequest StatusDependant TermsEnumResponse
getTermsEnum mIndices field mString =
  getTermsEnumWith mIndices defaultTermsEnumOptions req
  where
    req =
      (defaultTermsEnumRequest field)
        { termsEnumRequestString = mString
        }

-- | 'getTermsEnumWith' is the fully-parameterised form of
-- 'getTermsEnum'. Every URI parameter accepted by
-- @/{index}/_terms_enum@ is exposed via 'TermsEnumOptions'
-- (@allow_no_indices@, @expand_wildcards@, @ignore_unavailable@); the
-- 'TermsEnumRequest' body carries the @field@, the optional @string@
-- prefix and every other body parameter. 'defaultTermsEnumOptions'
-- makes this byte-for-byte identical to the simple form (modulo the
-- extra body fields you set).
getTermsEnumWith ::
  Maybe [IndexName] ->
  TermsEnumOptions ->
  TermsEnumRequest ->
  BHRequest StatusDependant TermsEnumResponse
getTermsEnumWith mIndices opts req =
  getWithBody @StatusDependant endpoint (encode req)
  where
    endpoint = path `withQueries` termsEnumOptionsParams opts
    path =
      case mIndices of
        Nothing -> ["_terms_enum"]
        Just [] -> ["_terms_enum"]
        Just (first : rest) ->
          [T.intercalate "," (map unIndexName (first : rest)), "_terms_enum"]
