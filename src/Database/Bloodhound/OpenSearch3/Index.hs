{-# LANGUAGE OverloadedStrings #-}

-- | Typed OpenSearch 3 index definitions, ingestion and bulk requests.
module Database.Bloodhound.OpenSearch3.Index
  ( Dynamic (..),
    Property (..),
    Properties,
    IndexOptions (..),
    Durability (..),
    Definition (..),
    FixedCharLength (..),
    textChunkingPipeline,
    CreateIndexReceipt (..),
    createIndex,
    PhysicalIndex (..),
    physicalIndexSettings,
    bulkByIndex,
    bulkByIndexEncoded,
  )
where

import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy qualified as L
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Vector qualified as V
import Database.Bloodhound.OpenSearch3.Requests qualified as R
import Database.Bloodhound.OpenSearch3.Types qualified as OS

data Dynamic = DynamicEnabled | DynamicDisabled | Strict deriving stock (Eq, Show)

instance ToJSON Dynamic where
  toJSON DynamicEnabled = Bool True
  toJSON DynamicDisabled = Bool False
  toJSON Strict = String "strict"

data IndexOptions = Docs | Frequencies | Positions | Offsets deriving stock (Eq, Show)

instance ToJSON IndexOptions where
  toJSON Docs = "docs"
  toJSON Frequencies = "freqs"
  toJSON Positions = "positions"
  toJSON Offsets = "offsets"

type Properties = Map Text Property

data Property
  = Keyword
  | Wildcard
  | ConstantKeyword Text
  | BooleanField
  | IntegerField
  | LongField (Maybe Bool)
  | DateField (Maybe Text)
  | TextField {analyzer :: Maybe Text, stored :: Maybe Bool, indexOptions :: Maybe IndexOptions, multiFields :: Properties}
  | ObjectField Dynamic Properties
  | NestedField Dynamic Properties
  | CustomProperty Value
  deriving stock (Eq, Show)

instance ToJSON Property where
  toJSON prop = case prop of
    Keyword -> field "keyword" []
    Wildcard -> field "wildcard" []
    ConstantKeyword v -> field "constant_keyword" ["value" .= v]
    BooleanField -> field "boolean" []
    IntegerField -> field "integer" []
    LongField c -> field "long" ["coerce" .= v | Just v <- [c]]
    DateField fmt -> field "date" ["format" .= v | Just v <- [fmt]]
    TextField a st opts fields ->
      field
        "text"
        ( ["analyzer" .= v | Just v <- [a]]
            <> ["store" .= v | Just v <- [st]]
            <> ["index_options" .= v | Just v <- [opts]]
            <> ["fields" .= fields | not (null fields)]
        )
    ObjectField dyn children -> container "object" dyn children
    NestedField dyn children -> container "nested" dyn children
    CustomProperty v -> v
    where
      field kind attrs = object (("type" .= (kind :: Text)) : attrs)
      container kind dyn children = field kind (["dynamic" .= dyn] <> ["properties" .= children | not (null children)])

data Durability = Request | Async deriving stock (Eq, Show)

instance ToJSON Durability where
  toJSON Request = "request"
  toJSON Async = "async"

-- | Submit settings and mappings in the same request. Duration fields use
-- OpenSearch time units, e.g. @"1s"@ and @"1h"@.
data Definition = Definition
  { shards :: OS.ShardCount,
    replicas :: OS.ReplicaCount,
    refreshInterval :: Maybe Text,
    deleteRetention :: Maybe Text,
    translogDurability :: Maybe Durability,
    defaultPipeline :: Maybe OS.PipelineId,
    dynamic :: Dynamic,
    sourceExcludes :: [Text],
    metadata :: Maybe Object,
    properties :: Properties
  }
  deriving stock (Eq, Show)

instance ToJSON Definition where
  toJSON d =
    object
      [ "settings"
          .= object
            ( ["number_of_shards" .= shards d, "number_of_replicas" .= replicas d]
                <> ["refresh_interval" .= v | Just v <- [refreshInterval d]]
                <> ["index.gc_deletes" .= v | Just v <- [deleteRetention d]]
                <> ["index.translog.durability" .= v | Just v <- [translogDurability d]]
                <> ["index.default_pipeline" .= v | Just v <- [defaultPipeline d]]
            ),
        "mappings"
          .= object
            ( ["dynamic" .= dynamic d, "properties" .= properties d]
                <> ["_source" .= object ["excludes" .= sourceExcludes d] | not (null (sourceExcludes d))]
                <> ["_meta" .= v | Just v <- [metadata d]]
            )
      ]

-- | Fixed-size character chunks. A max_chunk_limit of -1 disables the cap.
data FixedCharLength = FixedCharLength {charLimit :: Int, overlapRate :: Double, maxChunkLimit :: Int}
  deriving stock (Eq, Show)

textChunkingPipeline :: Map Text Text -> FixedCharLength -> Bool -> OS.IngestPipeline
textChunkingPipeline fields opts ignoreMissing =
  OS.IngestPipeline $
    object
      [ "processors"
          .= [ object
                 [ "text_chunking"
                     .= object
                       [ "field_map" .= fields,
                         "ignore_missing" .= ignoreMissing,
                         "algorithm"
                           .= object
                             ["fixed_char_length" .= object ["char_limit" .= charLimit opts, "overlap_rate" .= overlapRate opts, "max_chunk_limit" .= maxChunkLimit opts]]
                       ]
                 ]
             ]
      ]

data CreateIndexReceipt = CreateIndexReceipt {acknowledged :: Bool, shardsAcknowledged :: Bool, createdIndex :: Text}
  deriving stock (Eq, Show)

instance FromJSON CreateIndexReceipt where
  parseJSON = withObject "CreateIndexReceipt" $ \o -> CreateIndexReceipt <$> o .: "acknowledged" <*> o .: "shards_acknowledged" <*> o .: "index"

-- | Use the query parameters from CreateIndexOptions. The supplied definition
-- owns the entire request body, including mappings, settings and aliases.
createIndex :: (ToJSON a) => OS.CreateIndexOptions -> OS.IndexName -> a -> OS.BHRequest OS.StatusDependant CreateIndexReceipt
createIndex opts index = OS.mkFullRequest "PUT" (OS.mkEndpoint [OS.unIndexName index] `OS.withQueries` R.createIndexOptionsParams opts) . encode

data PhysicalIndex = PhysicalIndex {indexUUID :: Text, indexGCDeletes :: Maybe Text}
  deriving stock (Eq, Show)

-- | Read the exact index key in a flat settings response, never an alias
-- or the first entry in the response.
physicalIndexSettings :: Text -> Value -> Maybe PhysicalIndex
physicalIndexSettings index = parseMaybe $ withObject "index settings" $ \o -> do
  target <- o .: Key.fromText index
  settings <- target .: "settings"
  PhysicalIndex <$> settings .: "index.uuid" <*> settings .:? "index.gc_deletes"

bulkByIndex :: OS.IndexName -> OS.BulkSettings -> V.Vector OS.BulkOperation -> OS.BHRequest OS.StatusDependant OS.BulkResponse
bulkByIndex index opts = bulkByIndexEncoded index opts . R.encodeBulkOperations

-- | For callers that already partitioned operations by encoded byte size.
-- The NDJSON payload must include the final newline.
bulkByIndexEncoded :: OS.IndexName -> OS.BulkSettings -> L.ByteString -> OS.BHRequest OS.StatusDependant OS.BulkResponse
bulkByIndexEncoded index opts = OS.mkFullRequest "POST" (OS.mkEndpoint [OS.unIndexName index, "_bulk"] `OS.withQueries` OS.bulkSettingsParams opts)
