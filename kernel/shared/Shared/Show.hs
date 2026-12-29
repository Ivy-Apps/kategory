-- | Values as the 'Text' of the lines the kernel prints.
module Shared.Show (
    counted,
    spanText,
    firstLine,
    cut,
    clippedLine,
    onOneLine,
    sanitize,
    controlsEscaped,
    utf8Bytes,
    prefixWithin,
    jsonText,
    quoted,
    sqlLoad,
    sqlText,
) where

import Data.Aeson (Value (String), encode)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (
    GeneralCategory (Format, LineSeparator, ParagraphSeparator),
    generalCategory,
    isControl,
    isSpace,
    ord,
 )
import Data.Foldable (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (NominalDiffTime)
import Numeric (showHex)
import Numeric.Natural (Natural)
import Shared.Stored.Words (breaksLine, hexText, tshow)

-- | A count and its noun, singular for one: @counted 2 "file" "files"@ is @2 files@.
counted :: Int -> Text -> Text -> Text
counted n one many = tshow n <> " " <> if n == 1 then one else many

-- | A time limit in whole hours, @24 h@, else in minutes, @30 min@.
spanText :: NominalDiffTime -> Text
spanText limit = case minutes `divMod` 60 of
    (hours, 0) -> tshow hours <> " h"
    _ -> tshow minutes <> " min"
  where
    minutes = round (limit / 60) :: Int

-- | A tool's output cut to its first line, for a one-line why.
firstLine :: String -> Text
firstLine = Text.strip . Text.takeWhile (/= '\n') . Text.pack

-- | A text's first @width@ characters, then @...@ when that left some out.
cut :: Int -> Text -> Text
cut width text = case Text.splitAt width text of
    (shown, "") -> shown
    (shown, _) -> shown <> "..."

{- | A text's first line that is not blank, stripped and cut to a width in
characters. A cut line ends in @...@, past the width.
-}
clippedLine :: Int -> Text -> Text
clippedLine width =
    cut width . fromMaybe "" . find (not . Text.null) . map Text.strip . Text.lines

{- | A text whole on one line: each run of blanks and line breaks is one
space. 'Data.Char.isSpace' misses NEL, LINE SEPARATOR and PARAGRAPH SEPARATOR,
which some renderers still break on.
-}
onOneLine :: Text -> Text
onOneLine =
    Text.unwords . Text.words . Text.map (\c -> if breaksLine c then ' ' else c)

{- | Text safe on one line of a prompt or a terminal: control and format (bidi, zero
width) characters and line separators stripped, white space folded to
one space, at most 120 characters.
-}
sanitize :: Text -> Text
sanitize = Text.take 120 . Text.unwords . Text.words . Text.filter (not . unsafe)
  where
    unsafe c =
        (isControl c && not (isSpace c))
            || generalCategory c `elem` [Format, LineSeparator, ParagraphSeparator]

{- | A text from outside that must not drive the reader's terminal (CWE-150):
each control character but a tab and LF as the @\\x@ hex of its UTF-8 bytes.
A backslash stays as it is, so the text reads as written.
-}
controlsEscaped :: Text -> Text
controlsEscaped = Text.concatMap visible
  where
    visible c
        | isControl c && c `notElem` ['\t', '\n'] =
            Text.concat
                [ "\\x" <> hexText [byte]
                | byte <- ByteString.unpack (encodeUtf8 (Text.singleton c))
                ]
        | otherwise = Text.singleton c

utf8Bytes :: Text -> Natural
utf8Bytes = fromIntegral . ByteString.length . encodeUtf8

-- | The longest start of a text within so many UTF-8 bytes, cut on a character.
prefixWithin :: Int -> Text -> Text
prefixWithin limit raw =
    Text.pack
        ( map
            snd
            ( takeWhile
                ((<= limit) . fst)
                (zip (scanl1 (+) (map charBytes (Text.unpack raw))) (Text.unpack raw))
            )
        )
  where
    charBytes = fromIntegral . utf8Bytes . Text.singleton

{- | A JSON value as one line of JSON text (RFC 8259): a string comes out
quoted, its quotes and line breaks escaped, so a user's words print whole.
-}
jsonText :: Value -> Text
-- aeson encodes UTF-8, so the bytes decode whole.
jsonText = decodeUtf8 . Lazy.toStrict . encode

{- | Text as a JSON string on one line, so no line break or terminal escape in
it can fake a line. JSON itself leaves some of both as they are.
-}
quoted :: Text -> Text
quoted = Text.concatMap escaped . jsonText . String
  where
    escaped c
        | isControl c || breaksLine c =
            "\\u" <> Text.justifyRight 4 '0' (Text.pack (showHex (ord c) ""))
        | otherwise = Text.singleton c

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
