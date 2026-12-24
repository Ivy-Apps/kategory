-- | Values as the 'Text' of the lines the kernel prints.
module State.Show (
    tshow,
    counted,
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

import Data.Aeson (Value, encode)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, decodeUtf8)
import Data.Text.Read (decimal)
import Data.Time (UTCTime, defaultTimeLocale, formatTime, parseTimeM)
import Numeric.Natural (Natural)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-- | A count and its noun, singular for one: @counted 2 "file" "files"@ is @2 files@.
counted :: Int -> Text -> Text -> Text
counted n one many = tshow n <> " " <> if n == 1 then one else many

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
order ("Data.Field"'s @time@ column).
-}
timeText :: UTCTime -> Text
timeText = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S.%3qZ"

{- | A 'timeText', and no other spelling: no offset, no lowercase, no leap
second @:60@.
-}
parseTimeText :: Text -> Maybe UTCTime
parseTimeText raw
    | Text.length raw /= 24 || Text.take 2 (Text.drop 17 raw) == "60" = Nothing
    | otherwise =
        -- %Q reads any fraction; the text it was must be the one written.
        parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (Text.unpack raw)
            >>= \parsed -> if timeText parsed == raw then Just parsed else Nothing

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
