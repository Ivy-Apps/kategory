{- | The shapes the kernel's printed views share: a titled section, a titled
text, a capped list and a table. A section keeps its title apart from its
lines, so a cut between two lines knows the title it is under.
-}
module Shared.Layout (
    Section (..),
    sectionLines,
    sectionText,
    titled,
    blocked,
    spaced,
    section,
    capped,
    table,
) where

import Data.List (transpose)
import Data.Text (Text)
import Data.Text qualified as Text
import Shared.Stored.Words (tshow)

{- | Lines under a title, printed as they are: a body element carries its own
indent, and may hold line breaks.
-}
data Section = Section {title :: Maybe Text, body :: [Text]}
    deriving stock (Eq, Show)

-- | A section's lines, its title first.
sectionLines :: Section -> [Text]
sectionLines part = foldMap pure part.title <> part.body

-- | A section as it is printed. A packet is its sections' texts, joined.
sectionText :: Section -> Text
sectionText = Text.unlines . sectionLines

-- | Rows indented under a title; no section when there are none.
titled :: Text -> [Text] -> [Section]
titled title = \case
    [] -> []
    rows -> [Section (Just title) (map ("  " <>) rows)]

{- | A titled text in full: on the title's line when it is one line, else
each of its lines indented under the title.
-}
blocked :: Text -> Text -> Section
blocked title text = case Text.lines text of
    [one] -> Section Nothing [title <> " " <> one]
    many -> Section (Just title) (map indented many)
  where
    indented line = if Text.null line then line else "  " <> line

-- | These sections under a blank line, nothing for none.
spaced :: [Section] -> [Section]
spaced = \case
    [] -> []
    sections -> Section Nothing [""] : sections

-- | The lines of a 'titled' section.
section :: Text -> [Text] -> [Text]
section title = foldMap sectionLines . titled title

{- | At most 'cap' items, the first ones as given, then how many more and the
command that lists them all (Appendix E's inline caps).
-}
capped :: Text -> [Text] -> [Text]
capped load items = case drop cap items of
    [] -> items
    rest -> take cap items <> ["... " <> tshow (length rest) <> " more: " <> load]

-- | Ten items of a capped section (ruling a4057991:1).
cap :: Int
cap = 10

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
