-- | A file in a repository's tree, and what it holds at a commit.
module Shared.Stored.FilePath (
    Path (..),
    pathText,
    parsePath,
    FileAt (..),
) where

import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Shared.Show (breaksLine)

{- | A file's path in the repository, as a reviewer writes it. No space, so a
hand-back line splits on spaces, and no colon, so @path:line@ reads one way.
No backtick and no @<@, so a path in the posted review's code span can
neither end the span nor open raw HTML that folds or hides the summary.
A path with any of these is rare enough to refuse.
-}
newtype Path = Path Text
    deriving stock (Eq, Ord, Show)

pathText :: Path -> Text
pathText (Path text) = text

parsePath :: Text -> Maybe Path
parsePath raw
    | Text.null raw || Text.any unfit raw = Nothing
    | otherwise = Just (Path raw)
  where
    unfit c = isSpace c || breaksLine c || c `elem` [':', '`', '<']

{- | A path at a commit as git reads it: no file there, or a file and its
lines, as an editor numbers them: a last line with no newline counts, an
empty file has none.
-}
data FileAt = Absent | Present [Text]
    deriving stock (Eq, Show)
