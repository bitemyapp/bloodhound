{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- |
-- Module : Database.Bloodhound.Internal.Versions.Common.Types.Dangling
-- Copyright : (C) 2014, 2018 Chris Allen
-- License : BSD-style (see the file LICENSE)
-- Maintainer : Chris Allen <cma@bitemyapp.com>
-- Stability : provisional
-- Portability : GHC
--
-- Types for the /dangling indices/ endpoints
-- (@GET /_dangling@, @POST /_dangling/{uuid}@,
-- @DELETE /_dangling/{uuid}@), available since Elasticsearch 7.16.
-- OpenSearch implements the same endpoints (added in OpenSearch 1.0).
--
-- <https://www.elastic.co/guide/en/elasticsearch/reference/current/dangling-index-apis.html>
-- <https://docs.opensearch.org/docs/latest/api-reference/dangling-indices/>
module Database.Bloodhound.Internal.Versions.Common.Types.Dangling
  ( -- * Core types
    DanglingIndexUuid (..),
    unDanglingIndexUuid,
    DanglingIndex (..),
    danglingIndexUuidLens,
    danglingIndexIndexNameLens,
    danglingIndexNodeIdsLens,
    danglingIndexCreationDateMillisLens,
    DanglingIndicesResponse (..),
    danglingIndicesResponseListLens,

    -- * Import options (POST /_dangling/{uuid})
    ImportDanglingIndexOptions (..),
    defaultImportDanglingIndexOptions,
    importDanglingIndexOptionsParams,
    idioAcceptDataLossLens,
    idioMasterTimeoutLens,
    idioTimeoutLens,

    -- * Delete options (DELETE /_dangling/{uuid})
    DeleteDanglingIndexOptions (..),
    defaultDeleteDanglingIndexOptions,
    deleteDanglingIndexOptionsParams,
    ddioMasterTimeoutLens,
    ddioTimeoutLens,
  )
where

import Data.Aeson
import Data.Text (Text)
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
  ( Lens',
    catMaybes,
    lens,
    showText,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( TimeUnits,
    timeUnitsSuffix,
  )

-- | The UUID used by Elasticsearch to identify a dangling index in the
-- @/_dangling/{uuid}@ path. This is the @index_uuid@ reported by
-- @GET /_dangling@ (a 22-character base64-encoded UUID, e.g.
-- @wWy3QpguT5S-u2f0x2GXoQ@).
newtype DanglingIndexUuid = DanglingIndexUuid Text
  deriving stock (Eq, Ord, Show)

-- | /Deliberately/ no 'FromJSON' or 'ToJSON' instance: the dangling
-- endpoints never put the UUID in a JSON body, only in the URL path.
-- A bare accessor avoids an 'IsString' implicit coercion in client
-- code (which would defeat the newtype) while keeping the path-render
-- trivially obvious in the request builders.
unDanglingIndexUuid :: DanglingIndexUuid -> Text
unDanglingIndexUuid (DanglingIndexUuid x) = x

-- | One entry in the @GET /_dangling@ response. The
-- @creation_date_millis@ field is the epoch-millisecond timestamp at
-- which the index was created; it is required by the spec, so we parse
-- it strictly as an 'Int'.
--
-- The @node_ids@ field is the list of node IDs holding the dangling
-- index's data; it is required and emitted as an array by the server.
--
-- The @index_name@ is surfaced as plain 'Text' rather than
-- 'Database.Bloodhound.Internal.Versions.Common.Types.Newtypes.IndexName':
-- a dangling index originated on another cluster and its name may not
-- satisfy this library's index-name validator. Callers that want to
-- re-import it under a sanitized name can do so themselves.
data DanglingIndex = DanglingIndex
  { danglingIndexUuid :: DanglingIndexUuid,
    danglingIndexIndexName :: Text,
    danglingIndexNodeIds :: [Text],
    danglingIndexCreationDateMillis :: Int
  }
  deriving stock (Eq, Show)

instance FromJSON DanglingIndex where
  parseJSON =
    withObject "DanglingIndex" $ \o ->
      DanglingIndex
        <$> (DanglingIndexUuid <$> o .: "index_uuid")
        <*> o .: "index_name"
        <*> o .: "node_ids"
        <*> o .: "creation_date_millis"

danglingIndexUuidLens :: Lens' DanglingIndex DanglingIndexUuid
danglingIndexUuidLens =
  lens danglingIndexUuid (\x y -> x {danglingIndexUuid = y})

danglingIndexIndexNameLens :: Lens' DanglingIndex Text
danglingIndexIndexNameLens =
  lens danglingIndexIndexName (\x y -> x {danglingIndexIndexName = y})

danglingIndexNodeIdsLens :: Lens' DanglingIndex [Text]
danglingIndexNodeIdsLens =
  lens danglingIndexNodeIds (\x y -> x {danglingIndexNodeIds = y})

danglingIndexCreationDateMillisLens :: Lens' DanglingIndex Int
danglingIndexCreationDateMillisLens =
  lens danglingIndexCreationDateMillis (\x y -> x {danglingIndexCreationDateMillis = y})

-- | Envelope returned by @GET /_dangling@:
-- @{"dangling_indices": [ ... ]}@. An empty list is the common case
-- on a healthy cluster.
newtype DanglingIndicesResponse = DanglingIndicesResponse
  { danglingIndicesResponseList :: [DanglingIndex]
  }
  deriving stock (Eq, Show)

instance FromJSON DanglingIndicesResponse where
  parseJSON =
    withObject "DanglingIndicesResponse" $ \o ->
      DanglingIndicesResponse <$> (o .:? "dangling_indices" .!= [])

danglingIndicesResponseListLens :: Lens' DanglingIndicesResponse [DanglingIndex]
danglingIndicesResponseListLens =
  lens danglingIndicesResponseList (\x y -> x {danglingIndicesResponseList = y})

-- | URI parameters accepted by @POST /_dangling/{uuid}@.
--
-- @accept_data_loss@ is /required/ by the server — the request fails
-- 400 without it. The default 'defaultImportDanglingIndexOptions'
-- sets it to 'True' (the only meaningful value), but the field is
-- exposed in case a future caller wants to inspect or override it
-- (e.g. to render an \"I have not consented\" request shape for
-- audit logging).
--
-- @master_timeout@ and @timeout@ follow the project-wide
-- @(unit, magnitude)@ convention rendered via 'timeUnitsSuffix'
-- (e.g. @('TimeUnitSeconds', 30)@ -> @30s@). 'Nothing' omits the
-- parameter.
data ImportDanglingIndexOptions = ImportDanglingIndexOptions
  { idioAcceptDataLoss :: Bool,
    idioMasterTimeout :: Maybe (TimeUnits, Word32),
    idioTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'True' for @accept_data_loss@ (the server-required value), no
-- @master_timeout@, no @timeout@.
defaultImportDanglingIndexOptions :: ImportDanglingIndexOptions
defaultImportDanglingIndexOptions =
  ImportDanglingIndexOptions
    { idioAcceptDataLoss = True,
      idioMasterTimeout = Nothing,
      idioTimeout = Nothing
    }

idioAcceptDataLossLens :: Lens' ImportDanglingIndexOptions Bool
idioAcceptDataLossLens =
  lens idioAcceptDataLoss (\x y -> x {idioAcceptDataLoss = y})

idioMasterTimeoutLens :: Lens' ImportDanglingIndexOptions (Maybe (TimeUnits, Word32))
idioMasterTimeoutLens =
  lens idioMasterTimeout (\x y -> x {idioMasterTimeout = y})

idioTimeoutLens :: Lens' ImportDanglingIndexOptions (Maybe (TimeUnits, Word32))
idioTimeoutLens =
  lens idioTimeout (\x y -> x {idioTimeout = y})

-- | Render 'ImportDanglingIndexOptions' as URI parameters. 'Nothing'
-- fields are omitted, so 'defaultImportDanglingIndexOptions' emits
-- exactly one parameter: @accept_data_loss=true@. The order is
-- stable but unspecified — callers should treat it as a set.
importDanglingIndexOptionsParams :: ImportDanglingIndexOptions -> [(Text, Maybe Text)]
importDanglingIndexOptionsParams opts =
  catMaybes
    [ Just ("accept_data_loss", Just (boolQP (idioAcceptDataLoss opts))),
      ("master_timeout",) . Just . renderDuration <$> idioMasterTimeout opts,
      ("timeout",) . Just . renderDuration <$> idioTimeout opts
    ]
  where
    boolQP True = "true"
    boolQP False = "false"
    renderDuration (u, n) = showText n <> timeUnitsSuffix u

-- | URI parameters accepted by @DELETE /_dangling/{uuid}@. Same
-- shape as 'ImportDanglingIndexOptions' minus the @accept_data_loss@
-- flag (delete does not require it).
data DeleteDanglingIndexOptions = DeleteDanglingIndexOptions
  { ddioMasterTimeout :: Maybe (TimeUnits, Word32),
    ddioTimeout :: Maybe (TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | No parameters. 'defaultDeleteDanglingIndexOptions' emits no
-- query string at all.
defaultDeleteDanglingIndexOptions :: DeleteDanglingIndexOptions
defaultDeleteDanglingIndexOptions =
  DeleteDanglingIndexOptions
    { ddioMasterTimeout = Nothing,
      ddioTimeout = Nothing
    }

ddioMasterTimeoutLens :: Lens' DeleteDanglingIndexOptions (Maybe (TimeUnits, Word32))
ddioMasterTimeoutLens =
  lens ddioMasterTimeout (\x y -> x {ddioMasterTimeout = y})

ddioTimeoutLens :: Lens' DeleteDanglingIndexOptions (Maybe (TimeUnits, Word32))
ddioTimeoutLens =
  lens ddioTimeout (\x y -> x {ddioTimeout = y})

-- | Render 'DeleteDanglingIndexOptions' as URI parameters. 'Nothing'
-- fields are omitted, so 'defaultDeleteDanglingIndexOptions' produces
-- an empty list. The order is stable but unspecified.
deleteDanglingIndexOptionsParams :: DeleteDanglingIndexOptions -> [(Text, Maybe Text)]
deleteDanglingIndexOptionsParams opts =
  catMaybes
    [ ("master_timeout",) . Just . renderDuration <$> ddioMasterTimeout opts,
      ("timeout",) . Just . renderDuration <$> ddioTimeout opts
    ]
  where
    renderDuration (u, n) = showText n <> timeUnitsSuffix u
