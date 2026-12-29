-- | The small words saved types spell their values with, each a 'Text' or read from one.
module Shared.Stored.Words (
    tshow,
    hexText,
    parsePositive,
    positive,
    breaksLine,
    timeText,
    parseTimeText,
) where

import Control.Monad (guard)
import Data.Function (applyWhen)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read (decimal)
import Data.Time (
    UTCTime (..),
    defaultTimeLocale,
    formatTime,
    fromGregorianValid,
    picosecondsToDiffTime,
 )
import Data.Word (Word8)
import Numeric (showHex)
import Numeric.Natural (Natural)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-- | Bytes as lowercase hex, two digits a byte.
hexText :: [Word8] -> Text
hexText = Text.pack . foldMap digits
  where
    digits byte = applyWhen (byte < 16) ('0' :) $ showHex byte ""

-- | A decimal from 1 as 'tshow' prints it, with no leading zero: one number has one spelling.
parsePositive :: Text -> Maybe Natural
parsePositive raw = case decimal raw of
    Right (n, "") | n > 0, tshow n == raw -> Just n
    _ -> Nothing

positive :: Natural -> Maybe Natural
positive n
    | n > 0 = Just n
    | otherwise = Nothing

-- | Unicode's mandatory line breaks (UAX #14 classes BK, CR, LF and NL).
breaksLine :: Char -> Bool
breaksLine = (`elem` ['\n', '\v', '\f', '\r', '\x85', '\x2028', '\x2029'])

{- | A time in the store's RFC 3339 s5.6 profile: UTC, uppercase @T@ and
@Z@, exactly 3 fraction digits, so 24 characters and text order is time
order ("Shared.Stored.Field"'s @time@ column).
-}
timeText :: UTCTime -> Text
timeText = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S.%3qZ"

{- | A 'timeText', and no other spelling: no offset, no lowercase, no leap
second @:60@, no year before 1000, which 'timeText' does not pad. Read by hand
and not by 'Data.Time.parseTimeM', whose cost per time was most of a full read
of the store.
-}
parseTimeText :: Text -> Maybe UTCTime
parseTimeText raw = do
    guard
        ( Text.length raw == 24
            && map (Text.index raw) [4, 7, 10, 13, 16, 19, 23] == "--T::.Z"
        )
    year <- digits 0 4
    month <- digits 5 2
    dayOfMonth <- digits 8 2
    day <- fromGregorianValid (toInteger year) month dayOfMonth
    hour <- digits 11 2
    minute <- digits 14 2
    second <- digits 17 2
    millisecond <- digits 20 3
    guard (year >= 1000 && hour < 24 && minute < 60 && second < 60)
    let milliseconds = ((hour * 60 + minute) * 60 + second) * 1000 + millisecond
    -- UTCTime's fields are lazy: forced, a kept time holds no thunk.
    pure $!
        (UTCTime $! day) $!
            picosecondsToDiffTime (toInteger milliseconds * 1_000_000_000)
  where
    digits :: Int -> Int -> Maybe Int
    digits at size = case decimal (Text.take size (Text.drop at raw)) of
        Right (n, "") -> Just n
        _ -> Nothing
