-- | A Markdown text cut at its headings, and the fingerprint of a piece.
module AgentContext.Section (
    Section (..),
    SectionName (..),
    split,
    join,
    Fingerprint (..),
    fingerprint,
) where

import Control.Monad (guard)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString.Builder (byteStringHex, toLazyByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.List (mapAccumL, unfoldr)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, encodeUtf8)

-- | Never empty: its heading line and all up to the next one, line ends kept.
data Section = Section
    { name :: SectionName
    , text :: Text
    }
    deriving stock (Eq, Show)

-- | Not unique in a text: two headings may read the same.
newtype SectionName = SectionName Text
    deriving stock (Eq, Ord, Show)

{- | The sections of a text, cut before each level 1 or 2 ATX heading outside a
fence (CommonMark 0.31.2, 4.2 and 4.5). What stands before the first heading is
the section @(start)@. An empty text has none.

One pass over the lines, with no block structure. It leaves CommonMark on
three inputs, none of them in our texts:

* A list item. A heading indented into one cuts here. A fence opened on the
  marker's line is missed, and one the item's end closes stays open.
* An HTML block. A heading inside @\<pre\>@, a comment or right after a tag's
  line cuts here.
* A lone CR, which ends no line here.
* A byte order mark, which hides a heading on the first line.
-}
split :: Text -> [Section]
split =
    map section
        . NonEmpty.groupBy (\_ (heading, _) -> isNothing heading)
        . snd
        . mapAccumL readLine Nothing
        . linesOf
  where
    section ls@((heading, _) :| _) =
        Section
            { name = fromMaybe (SectionName "(start)") heading
            , text = Text.concat . map snd . NonEmpty.toList $ ls
            }

-- | The text 'split' cut.
join :: [Section] -> Text
join = Text.concat . map (.text)

-- | The first 12 hex digits of a SHA-256.
newtype Fingerprint = Fingerprint Text
    deriving stock (Eq, Ord, Show)

{- | Of a section's text. Trailing newlines do not count: a file cut in two ends
its last section in one newline, where the whole file had two.
-}
fingerprint :: Text -> Fingerprint
fingerprint =
    Fingerprint
        . Text.take 12
        . decodeLatin1
        . Lazy.toStrict
        . toLazyByteString
        . byteStringHex
        . SHA256.hash
        . encodeUtf8
        . Text.dropWhileEnd (== '\n')

-- | The lines of a text, each with its line end.
linesOf :: Text -> [Text]
linesOf = unfoldr $ \text -> do
    guard (not (Text.null text))
    let (line, rest) = Text.breakOn "\n" text
        (end, later) = Text.splitAt 1 rest
    pure (line <> end, later)

-- | An open code fence: its character and how many of them opened it.
data Fence = Fence
    { mark :: Char
    , size :: Int
    }

-- | The fence open after a line, and the line with the heading it is, if any.
readLine :: Maybe Fence -> Text -> (Maybe Fence, (Maybe SectionName, Text))
readLine open line = case open of
    Just fence
        | closes fence content -> (Nothing, (Nothing, line))
        | otherwise -> (open, (Nothing, line))
    Nothing -> case fenceOpened content of
        Just fence -> (Just fence, (Nothing, line))
        Nothing -> (Nothing, (headingOf content, line))
  where
    content = Text.dropWhileEnd (`elem` ['\r', '\n']) line

headingOf :: Text -> Maybe SectionName
headingOf line = do
    (marks, rest) <- Text.span (== '#') <$> unindented line
    guard (Text.length marks `elem` [1, 2])
    guard (all (blank . fst) (Text.uncons rest))
    pure . SectionName . withoutClosing . Text.dropAround blank $ rest
  where
    -- `a ##` is named `a`, but `a##` keeps its marks.
    withoutClosing name
        | all (blank . snd) (Text.unsnoc before) =
            Text.dropWhileEnd blank before
        | otherwise = name
      where
        before = Text.dropWhileEnd (== '#') name

fenceOpened :: Text -> Maybe Fence
fenceOpened line = do
    rest <- unindented line
    (mark, _) <- Text.uncons rest
    guard (mark `elem` ['`', '~'])
    let (marks, info) = Text.span (== mark) rest
        size = Text.length marks
    guard (size >= 3)
    -- Else the line is a code span in a paragraph.
    guard (mark == '~' || not ("`" `Text.isInfixOf` info))
    pure Fence {mark, size}

closes :: Fence -> Text -> Bool
closes fence line = case Text.span (== fence.mark) <$> unindented line of
    Just (marks, rest) -> Text.length marks >= fence.size && Text.all blank rest
    Nothing -> False

-- | A line without its 0 to 3 leading spaces: 4 make it indented code.
unindented :: Text -> Maybe Text
unindented line = rest <$ guard (Text.length spaces <= 3)
  where
    (spaces, rest) = Text.span (== ' ') line

-- | CommonMark's blanks here are these two: no 'Data.Char.isSpace'.
blank :: Char -> Bool
blank c = c == ' ' || c == '\t'
