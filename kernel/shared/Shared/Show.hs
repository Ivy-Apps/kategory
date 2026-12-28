-- | Values as the 'Text' of the lines the kernel prints.
module Shared.Show (
    tshow,
    counted,
    table,
    spanText,
    hexText,
    parsePositive,
    firstLine,
    onOneLine,
    breaksLine,
    timeText,
    parseTimeText,
    jsonText,
    sqlLoad,
    sqlText,
) where

import Control.Monad (guard)
import Data.Aeson (Value, encode)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.List (transpose)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, decodeUtf8)
import Data.Text.Read (decimal)
import Data.Time (
    NominalDiffTime,
    UTCTime (..),
    defaultTimeLocale,
    formatTime,
    fromGregorianValid,
    picosecondsToDiffTime,
 )
import Numeric.Natural (Natural)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-- | A count and its noun, singular for one: @counted 2 "file" "files"@ is @2 files@.
counted :: Int -> Text -> Text -> Text
counted n one many = tshow n <> " " <> if n == 1 then one else many

{- | Columns padded to their widest cell, two spaces apart; a row's cells
past the header's columns trail it unpadded.
-}
table :: [[Text]] -> [Text]
table rows =
    [ Text.stripEnd
        (Text.intercalate "  " (zipWith pad widths row <> drop (length widths) row))
    | row <- rows
    ]
  where
    header' = concat (take 1 rows)
    widths = take (length header') (map (maximum . map Text.length) (transpose rows))
    pad width = Text.justifyLeft width ' '

-- | A time limit in whole hours, @24 h@, else in minutes, @30 min@.
spanText :: NominalDiffTime -> Text
spanText limit = case minutes `divMod` 60 of
    (hours, 0) -> tshow hours <> " h"
    _ -> tshow minutes <> " min"
  where
    minutes = round (limit / 60) :: Int

-- | Bytes as lowercase hex, two digits a byte.
hexText :: ByteString -> Text
hexText = decodeLatin1 . Lazy.toStrict . toLazyByteString . byteStringHex

-- | A decimal from 1 as 'tshow' prints it, with no leading zero: one number has one spelling.
parsePositive :: Text -> Maybe Natural
parsePositive raw = case decimal raw of
    Right (n, "") | n > 0, tshow n == raw -> Just n
    _ -> Nothing

-- | A tool's output cut to its first line, for a one-line why.
firstLine :: String -> Text
firstLine = Text.strip . Text.takeWhile (/= '\n') . Text.pack

{- | A text whole on one line: each run of blanks and line breaks is one
space. 'Data.Char.isSpace' misses NEL, LINE SEPARATOR and PARAGRAPH SEPARATOR,
which some renderers still break on.
-}
onOneLine :: Text -> Text
onOneLine =
    Text.unwords . Text.words . Text.map (\c -> if breaksLine c then ' ' else c)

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

{- | A JSON value as one line of JSON text (RFC 8259): a string comes out
quoted, its quotes and line breaks escaped, so a user's words print whole.
-}
jsonText :: Value -> Text
-- aeson encodes UTF-8, so the bytes decode whole.
jsonText = decodeUtf8 . Lazy.toStrict . encode

{- | @state sql "<query>"@, quoted for a POSIX shell's double quotes: the
query's own quotes stay SQL's single ones.
-}
sqlLoad :: Text -> Text
sqlLoad query = "state sql \"" <> Text.concatMap escape query <> "\""
  where
    escape c
        | c `elem` ['"', '\\', '$', '`'] = Text.pack ['\\', c]
        | otherwise = Text.singleton c

-- | A SQL string literal: single quotes, one doubled inside.
sqlText :: Text -> Text
sqlText raw = "'" <> Text.replace "'" "''" raw <> "'"
