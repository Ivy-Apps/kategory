{- | What a full-text search ranks and by what: a run's texts and the words
looked for, both plain text. "Engine.Store.Effects.Log" ranks them.
-}
module Engine.Store.Search (
    Doc (..),
    Word,
    wordText,
    searchWords,
    matchText,
) where

import Data.Char (isControl, isSpace)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Prelude hiding (Word)

-- | One text of a run. A run may have many.
data Doc = Doc {run :: Text, text :: Text}
    deriving stock (Eq, Show)

-- | A word to look for: not empty, with no white space or control character.
newtype Word = Word Text
    deriving stock (Eq, Show)

wordText :: Word -> Text
wordText (Word word) = word

{- | The words of a search as a person types it, or 'Nothing' when it holds
none. Control characters break words as white space does: SQLite ends a MATCH
text at a NUL.
-}
searchWords :: Text -> Maybe (NonEmpty Word)
searchWords =
    nonEmpty . map Word . filter (not . Text.null) . Text.split breaks
  where
    breaks c = isSpace c || isControl c

{- | The words as an FTS5 query that any one of them matches. Each is an FTS5
string, its quotes doubled, so none reads as query syntax.
<https://www.sqlite.org/fts5.html#full_text_query_syntax>
-}
matchText :: NonEmpty Word -> Text
matchText = Text.intercalate " OR " . map (quoted . wordText) . NonEmpty.toList
  where
    quoted word = "\"" <> Text.replace "\"" "\"\"" word <> "\""
