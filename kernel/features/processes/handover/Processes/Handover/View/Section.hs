{- | A handover's parts: each a title and its lines, so a cut between two
lines knows the title it is under ("Processes.Handover.View.Page").
-}
module Processes.Handover.View.Section (
    Section (..),
    sectionLines,
    sectionText,
    titled,
    blocked,
) where

import Data.Text (Text)
import Data.Text qualified as Text

{- | Lines under a title, printed as they are: a body element carries its own
indent, and may hold line breaks.
-}
data Section = Section {title :: Maybe Text, body :: [Text]}
    deriving stock (Eq, Show)

-- | A section's lines, its title first.
sectionLines :: Section -> [Text]
sectionLines section = foldMap pure section.title <> section.body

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
blocked :: Text -> Text -> [Section]
blocked title text = case Text.lines text of
    [one] -> [Section Nothing [title <> " " <> one]]
    many -> [Section (Just title) (map indented many)]
  where
    indented line = if Text.null line then line else "  " <> line
