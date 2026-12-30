{-# LANGUAGE OverloadedStrings #-}

-- | Typed OpenSearch 3 index definitions, ingestion and bulk requests.
module Database.Bloodhound.OpenSearch3.Index
  ( DynamicMapping (..),
    Property (..),
    Properties,
    IndexOptions (..),
    Durability (..),
    Definition (..),
    FixedCharLength,
    mkFixedCharLength,
    textChunkingPipeline,
    CreateIndexReceipt (..),
    CreateIndexParams (..),
    defaultCreateIndexParams,
    createIndexWithDefinition,
    PhysicalIndex (..),
    physicalIndexSettings,
    bulkByIndex,
    bulkByIndexEncoded,
  )
where

import Control.Applicative ((<|>))
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy qualified as L
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Word (Word32)
import Database.Bloodhound.OpenSearch3.Requests qualified as R
import Database.Bloodhound.OpenSearch3.Types qualified as OS

-- | @dynamic@ setting of a mapping.
--
-- @since 1.1.0.0
data DynamicMapping = DynamicEnabled | DynamicDisabled | Strict
  deriving stock (Eq, Show)

instance ToJSON DynamicMapping where
  toJSON DynamicEnabled = Bool True
  toJSON DynamicDisabled = Bool False
  toJSON Strict = String "strict"

-- | @index_options@ of a text field.
--
-- @since 1.1.0.0
data IndexOptions = Docs | Frequencies | Positions | Offsets
  deriving stock (Eq, Show)

instance ToJSON IndexOptions where
  toJSON Docs = "docs"
  toJSON Frequencies = "freqs"
  toJSON Positions = "positions"
  toJSON Offsets = "offsets"

-- | Field name to 'Property'.
--
-- @since 1.1.0.0
type Properties = Map Text Property

-- | A mapping property. 'TextField' takes the analyzer, @store@,
-- @index_options@ and multi-fields, in that order. `LongField`,
-- `FloatField` and `DoubleField` take an optional @coerce@ flag;
-- `KnnVectorField` takes the vector @dimension@ and sends nothing else
-- (a @method@ block still needs `CustomProperty`).
--
-- @since 1.1.0.0
data Property
  = Keyword
  | Wildcard
  | ConstantKeyword Text
  | BooleanField
  | IntegerField
  | LongField (Maybe Bool)
  | FloatField (Maybe Bool)
  | DoubleField (Maybe Bool)
  | DateField (Maybe Text)
  | IpField
  | GeoPointField
  | BinaryField
  | KnnVectorField Int
  | TextField (Maybe Text) (Maybe Bool) (Maybe IndexOptions) Properties
  | ObjectField DynamicMapping Properties
  | NestedField DynamicMapping Properties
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
    FloatField c -> field "float" ["coerce" .= v | Just v <- [c]]
    DoubleField c -> field "double" ["coerce" .= v | Just v <- [c]]
    DateField fmt -> field "date" ["format" .= v | Just v <- [fmt]]
    IpField -> field "ip" []
    GeoPointField -> field "geo_point" []
    BinaryField -> field "binary" []
    KnnVectorField d -> field "knn_vector" ["dimension" .= d]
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

-- | @index.translog.durability@.
--
-- @since 1.1.0.0
data Durability = Request | Async
  deriving stock (Eq, Show)

instance ToJSON Durability where
  toJSON Request = "request"
  toJSON Async = "async"

-- | Submit settings, mappings and aliases in the same request. Duration
-- fields use OpenSearch time units, e.g. @"1s"@ and @"1h"@.
--
-- @since 1.1.0.0
data Definition = Definition
  { defShards :: OS.ShardCount,
    defReplicas :: OS.ReplicaCount,
    defRefreshInterval :: Maybe Text,
    defDeleteRetention :: Maybe Text,
    defTranslogDurability :: Maybe Durability,
    defDefaultPipeline :: Maybe OS.PipelineId,
    defDynamic :: DynamicMapping,
    defSourceExcludes :: [Text],
    -- | Top-level @aliases@ object: alias name to (possibly empty) alias body.
    defAliases :: Maybe Object,
    defMetadata :: Maybe Object,
    defProperties :: Properties
  }
  deriving stock (Eq, Show)

instance ToJSON Definition where
  toJSON d =
    object
      ( [ "settings"
            .= object
              ( ["number_of_shards" .= defShards d, "number_of_replicas" .= defReplicas d]
                  <> ["refresh_interval" .= v | Just v <- [defRefreshInterval d]]
                  <> ["index.gc_deletes" .= v | Just v <- [defDeleteRetention d]]
                  <> ["index.translog.durability" .= v | Just v <- [defTranslogDurability d]]
                  <> ["index.default_pipeline" .= v | Just v <- [defDefaultPipeline d]]
              ),
          "mappings"
            .= object
              ( ["dynamic" .= defDynamic d, "properties" .= defProperties d]
                  <> ["_source" .= object ["excludes" .= defSourceExcludes d] | not (null (defSourceExcludes d))]
                  <> ["_meta" .= v | Just v <- [defMetadata d]]
              )
        ]
          <> ["aliases" .= v | Just v <- [defAliases d]]
      )

-- | Parameters of the @fixed_char_length@ algorithm of the @text_chunking@
-- processor. Build with 'mkFixedCharLength'. A max_chunk_limit of -1
-- disables the cap.
--
-- @since 1.1.0.0
data FixedCharLength = FixedCharLength {charLimit :: Int, overlapRate :: Double, maxChunkLimit :: Int}
  deriving stock (Eq, Show)

-- | Validate @char_limit ≥ 1@ and @0 ≤ overlap_rate ≤ 0.5@ as the server
-- does, so invalid pipelines fail client-side.
--
-- @since 1.1.0.0
mkFixedCharLength :: Int -> Double -> Int -> Either Text FixedCharLength
mkFixedCharLength charLimit overlapRate maxChunkLimit
  | charLimit < 1 = Left "fixed_char_length: char_limit must be at least 1"
  | not (0 <= overlapRate && overlapRate <= 0.5) =
      Left "fixed_char_length: overlap_rate must be between 0 and 0.5"
  | otherwise = Right FixedCharLength {charLimit, overlapRate, maxChunkLimit}

-- | Ingest pipeline splitting the given text fields into fixed-size character
-- chunks.
--
-- @since 1.1.0.0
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

-- | Acknowledgement of a create-index request.
--
-- @since 1.1.0.0
data CreateIndexReceipt = CreateIndexReceipt {acknowledged :: Bool, shardsAcknowledged :: Bool, createdIndex :: Text}
  deriving stock (Eq, Show)

instance FromJSON CreateIndexReceipt where
  parseJSON = withObject "CreateIndexReceipt" $ \o -> CreateIndexReceipt <$> o .: "acknowledged" <*> o .: "shards_acknowledged" <*> o .: "index"

-- | URI parameters of @PUT /{index}@. The request body is owned entirely by
-- the 'Definition', so unlike 'OS.CreateIndexOptions' there are no body fields.
--
-- @since 1.1.0.0
data CreateIndexParams = CreateIndexParams
  { cipWaitForActiveShards :: Maybe OS.ActiveShardCount,
    cipMasterTimeout :: Maybe (OS.TimeUnits, Word32),
    cipTimeout :: Maybe (OS.TimeUnits, Word32)
  }
  deriving stock (Eq, Show)

-- | 'CreateIndexParams' with every field 'Nothing' (server defaults).
--
-- @since 1.1.0.0
defaultCreateIndexParams :: CreateIndexParams
defaultCreateIndexParams = CreateIndexParams Nothing Nothing Nothing

-- | @PUT /{index}@ with a typed 'Definition' as the whole body. Decodes the
-- server's acknowledgement into 'CreateIndexReceipt'.
--
-- @since 1.1.0.0
createIndexWithDefinition :: CreateIndexParams -> OS.IndexName -> Definition -> OS.BHRequest OS.StatusDependant CreateIndexReceipt
createIndexWithDefinition params index def =
  OS.mkFullRequest
    "PUT"
    (OS.mkEndpoint [OS.unIndexName index] `OS.withQueries` R.createIndexOptionsParams opts)
    (encode def)
  where
    opts =
      OS.defaultCreateIndexOptions
        { OS.cioWaitForActiveShards = cipWaitForActiveShards params,
          OS.cioMasterTimeout = cipMasterTimeout params,
          OS.cioTimeout = cipTimeout params
        }

-- | Identity of the physical index behind a name, never an alias.
--
-- @since 1.1.0.0
data PhysicalIndex = PhysicalIndex {indexUUID :: Text, indexGCDeletes :: Maybe Text}
  deriving stock (Eq, Show)

-- | Read the exact index key in a get-settings response, in the default
-- nested shape or the flat @flat_settings=true@ shape. Never an alias.
--
-- @since 1.1.0.0
physicalIndexSettings :: Text -> Value -> Maybe PhysicalIndex
physicalIndexSettings index = parseMaybe $ withObject "index settings" $ \o -> do
  target <- o .: Key.fromText index
  settings <- target .: "settings"
  uuid <- (settings .: "index" >>= (.: "uuid")) <|> settings .: "index.uuid"
  gc <- (settings .: "index" >>= (.:? "gc_deletes")) <|> settings .:? "index.gc_deletes"
  pure (PhysicalIndex uuid gc)

-- | @POST /{index}/_bulk@ with every operation forced onto @index@. An
-- operation that targets another index is rejected with 'Left' instead of
-- being sent, because the server lets a per-operation @_index@ win over the
-- path.
--
-- @since 1.1.0.0
bulkByIndex :: OS.IndexName -> OS.BulkSettings -> V.Vector OS.BulkOperation -> Either Text (OS.BHRequest OS.StatusDependant OS.BulkResponse)
bulkByIndex index opts ops = case V.find ((/= index) . bulkOperationIndex) ops of
  Just op ->
    Left
      ( "bulkByIndex: operation targets index \""
          <> OS.unIndexName (bulkOperationIndex op)
          <> "\" instead of \""
          <> OS.unIndexName index
          <> "\""
      )
  Nothing -> Right (bulkByIndexEncoded index opts (R.encodeBulkOperations ops))

bulkOperationIndex :: OS.BulkOperation -> OS.IndexName
bulkOperationIndex op = case op of
  OS.BulkIndex i _ _ _ -> i
  OS.BulkIndexAuto i _ _ -> i
  OS.BulkIndexEncodingAuto i _ _ -> i
  OS.BulkCreate i _ _ _ -> i
  OS.BulkCreateEncoding i _ _ _ -> i
  OS.BulkDelete i _ _ -> i
  OS.BulkUpdate i _ _ _ -> i
  OS.BulkUpsert i _ _ _ -> i

-- | For callers that already partitioned operations by encoded byte size.
-- The NDJSON payload must include the final newline. The payload is sent
-- as-is; make sure every action line's @_index@ matches the path index
-- (see 'bulkByIndex').
--
-- @since 1.1.0.0
bulkByIndexEncoded :: OS.IndexName -> OS.BulkSettings -> L.ByteString -> OS.BHRequest OS.StatusDependant OS.BulkResponse
bulkByIndexEncoded index opts = OS.mkNDJSONRequest "POST" (OS.mkEndpoint [OS.unIndexName index, "_bulk"] `OS.withQueries` OS.bulkSettingsParams opts)
