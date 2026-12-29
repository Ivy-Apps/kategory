{- | What @state report@ and @state sql@ print (#552 s9, D18): a result as
tab-separated values in PostgreSQL's COPY text format, the one printer both
share. A header line of the column names, then one line per row, each line
ending in LF. NULL prints @\\N@; a backslash, backspace, form feed, LF, CR,
tab and vertical tab print as their backslash escapes, so no cell holds a
raw tab, LF or CR (IANA text/tab-separated-values) and NULL, the empty text
and the text @\\N@ print three different cells. A BLOB prints as
PostgreSQL's bytea hex, @\\x@ and lowercase hex, its backslash escaped.

<https://www.postgresql.org/docs/current/sql-copy.html> (Text Format),
<https://www.iana.org/assignments/media-types/text/tab-separated-values>.
-}
module Engine.Store.Tsv (
    Result (..),
    Cell (..),
    tsv,
    terminalTsv,
    terminalLines,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isControl)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Shared.Stored.Words (hexText)

-- | A query's result: its column names, and its rows in order.
data Result = Result {header :: [Text], rows :: [[Cell]]}
    deriving stock (Eq, Show)

{- | One value of a result. An INTEGER or a REAL is the 'Text' SQLite's own
conversion spells it as, so a number prints as SQLite prints it.
-}
data Cell = Null | Text Text | Blob ByteString
    deriving stock (Eq, Show)

-- | The result as COPY text: the header line, then each row's line.
tsv :: Result -> Text
tsv result =
    Text.concat (map tsvLine (map Text result.header : result.rows))

-- | 'tsv' for a reader's terminal, as 'terminalLines' prints: for cells that hold text from outside.
terminalTsv :: Result -> Text
terminalTsv = visibly . tsv

{- | Rows that share no header, for a reader's terminal: each row's line,
'Nothing' as NULL, its control characters 'visibly' spelled.
-}
terminalLines :: [[Maybe Text]] -> Text
terminalLines = visibly . Text.concat . map (tsvLine . map (maybe Null Text))

{- | A control character COPY text leaves raw prints as the @\\x@ hex of its
UTF-8 bytes, which COPY reads back: text from outside, such as an agent's
question, must not drive the terminal.
-}
visibly :: Text -> Text
visibly = Text.concatMap visible
  where
    -- A tab or LF still raw here is the line's own: 'escaped' took the cells'.
    visible c
        | isControl c && c `notElem` ['\t', '\n'] =
            Text.concat
                [ "\\x" <> hexText [byte]
                | byte <- ByteString.unpack (encodeUtf8 (Text.singleton c))
                ]
        | otherwise = Text.singleton c

tsvLine :: [Cell] -> Text
tsvLine cells = Text.intercalate "\t" (map cell cells) <> "\n"

cell :: Cell -> Text
cell = \case
    Null -> "\\N"
    Text text -> Text.concatMap escaped text
    Blob bytes -> "\\\\x" <> hexText (ByteString.unpack bytes)

escaped :: Char -> Text
escaped = \case
    '\\' -> "\\\\"
    '\b' -> "\\b"
    '\f' -> "\\f"
    '\n' -> "\\n"
    '\r' -> "\\r"
    '\t' -> "\\t"
    '\v' -> "\\v"
    c -> Text.singleton c
