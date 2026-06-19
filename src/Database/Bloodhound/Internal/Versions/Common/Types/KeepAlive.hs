{-# LANGUAGE OverloadedStrings #-}

-- | A typed representation of the @keep_alive@ duration accepted by the
-- Point-in-Time APIs of Elasticsearch (POST \/{index}\/_pit) and OpenSearch
-- (POST \/{index}\/_search\/point_in_time). Both backends accept the standard
-- ES\/OS time-unit grammar: a positive integer followed by one of the
-- 'TimeUnits' suffixes (e.g. @1m@, @30s@, @500ms@).
module Database.Bloodhound.Internal.Versions.Common.Types.KeepAlive
  ( KeepAlive (..),
    keepAliveToText,
    keepAliveUnitLens,
    keepAliveDurationLens,
    keepAliveNanoseconds,
    keepAliveMicroseconds,
    keepAliveMilliseconds,
    keepAliveSeconds,
    keepAliveMinutes,
    keepAliveHours,
    keepAliveDays,
  )
where

import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Database.Bloodhound.Internal.Utils.Imports
  ( FromJSON (..),
    ToJSON (..),
    Value (String),
    showText,
    typeMismatch,
  )
import Database.Bloodhound.Internal.Versions.Common.Types.Units
  ( TimeUnits
      ( TimeUnitDays,
        TimeUnitHours,
        TimeUnitMicroseconds,
        TimeUnitMilliseconds,
        TimeUnitMinutes,
        TimeUnitNanoseconds,
        TimeUnitSeconds
      ),
    timeUnitsSuffix,
  )
import Optics.Core (Lens', lens)
import Text.Read (readMaybe)

-- | A @keep_alive@ duration for a Point-in-Time (PIT) context, modelled as a
-- @(unit, magnitude)@ pair. The 'ToJSON'/'FromJSON' instances and
-- 'keepAliveToText' renderer produce\/consume the wire format (e.g. @1m@,
-- @30s@, @500ms@) that the @keep_alive@ query parameter expects.
--
-- Smart constructors ('keepAliveSeconds', 'keepAliveMinutes', etc.) are the
-- recommended way to construct values of this type.
--
-- >>> keepAliveToText (keepAliveMinutes 1)
-- "1m"
--
-- >>> keepAliveToText (keepAliveMilliseconds 500)
-- "500ms"
newtype KeepAlive = KeepAlive {unKeepAlive :: (TimeUnits, Word32)}
  deriving stock (Eq, Ord)

instance Show KeepAlive where
  show = T.unpack . keepAliveToText

-- | Render a 'KeepAlive' to the wire format @<magnitude><suffix>@ expected by
-- the @keep_alive@ parameter (e.g. @5s@, @1m@, @2h@).
keepAliveToText :: KeepAlive -> Text
keepAliveToText (KeepAlive (unit, duration)) =
  showText duration <> timeUnitsSuffix unit

instance ToJSON KeepAlive where
  toJSON = toJSON . keepAliveToText

instance FromJSON KeepAlive where
  parseJSON (String t) =
    case parseKeepAlive t of
      Right ka -> return ka
      Left err -> fail err
  parseJSON x = typeMismatch "KeepAlive" x

-- | Parse a 'KeepAlive' from its @<magnitude><suffix>@ wire format.
-- Returns an error message on parse failure. The magnitude is parsed as an
-- 'Integer' first so out-of-range values are rejected rather than silently
-- wrapping modulo 2^32.
parseKeepAlive :: Text -> Either String KeepAlive
parseKeepAlive t =
  case T.span isDigit t of
    ("", _) -> Left $ "Invalid KeepAlive (no magnitude): " <> T.unpack t
    (numT, suffixT) -> case readMaybe (T.unpack numT) :: Maybe Integer of
      Nothing -> Left $ "Invalid KeepAlive magnitude: " <> T.unpack numT
      Just magnitude
        | magnitude < fromIntegral (minBound @Word32)
            || magnitude > fromIntegral (maxBound @Word32) ->
            Left $ "KeepAlive magnitude out of range: " <> show magnitude
        | otherwise -> case parseUnit suffixT of
            Nothing -> Left $ "Invalid KeepAlive unit: " <> T.unpack suffixT
            Just unit -> Right (KeepAlive (unit, fromIntegral magnitude))
  where
    parseUnit :: Text -> Maybe TimeUnits
    parseUnit "d" = Just TimeUnitDays
    parseUnit "h" = Just TimeUnitHours
    parseUnit "m" = Just TimeUnitMinutes
    parseUnit "s" = Just TimeUnitSeconds
    parseUnit "ms" = Just TimeUnitMilliseconds
    parseUnit "micros" = Just TimeUnitMicroseconds
    parseUnit "nanos" = Just TimeUnitNanoseconds
    parseUnit _ = Nothing

keepAliveUnitLens :: Lens' KeepAlive TimeUnits
keepAliveUnitLens =
  lens
    (\(KeepAlive (u, _)) -> u)
    (\(KeepAlive (_, d)) u -> KeepAlive (u, d))

keepAliveDurationLens :: Lens' KeepAlive Word32
keepAliveDurationLens =
  lens
    (\(KeepAlive (_, d)) -> d)
    (\(KeepAlive (u, _)) d -> KeepAlive (u, d))

keepAliveNanoseconds :: Word32 -> KeepAlive
keepAliveNanoseconds d = KeepAlive (TimeUnitNanoseconds, d)

keepAliveMicroseconds :: Word32 -> KeepAlive
keepAliveMicroseconds d = KeepAlive (TimeUnitMicroseconds, d)

keepAliveMilliseconds :: Word32 -> KeepAlive
keepAliveMilliseconds d = KeepAlive (TimeUnitMilliseconds, d)

keepAliveSeconds :: Word32 -> KeepAlive
keepAliveSeconds d = KeepAlive (TimeUnitSeconds, d)

keepAliveMinutes :: Word32 -> KeepAlive
keepAliveMinutes d = KeepAlive (TimeUnitMinutes, d)

keepAliveHours :: Word32 -> KeepAlive
keepAliveHours d = KeepAlive (TimeUnitHours, d)

keepAliveDays :: Word32 -> KeepAlive
keepAliveDays d = KeepAlive (TimeUnitDays, d)
