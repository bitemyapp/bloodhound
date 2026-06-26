-- |
-- Module : Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.FindStructure
--
-- Compatibility shim: the @/_text_structure@ types now live in the
-- version-agnostic Common layer
-- ("Database.Bloodhound.Internal.Versions.Common.Types.TextStructure")
-- because the REST surface is identical across Elasticsearch 7.17, 8.x
-- and 9.x. This module re-exports them so existing
-- @ElasticSearch7.Types@ import sites keep resolving.
module Database.Bloodhound.Internal.Versions.ElasticSearch7.Types.Xpack.FindStructure
  ( module Reexport,
  )
where

import Database.Bloodhound.Internal.Versions.Common.Types.TextStructure as Reexport
