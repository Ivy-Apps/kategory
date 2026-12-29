-- | The shapes the kernel's printed views share: a titled section, a titled text, a capped list and a table.
module Shared.Layout (
    section,
    block,
    capped,
    table,
) where

import Data.List (transpose)
import Data.Text (Text)
import Data.Text qualified as Text
import Shared.Stored.Words (tshow)

-- | A titled section, its items indented under it; none when it has no items.
section :: Text -> [Text] -> [Text]
section title = \case
    [] -> []
    items -> title : map ("  " <>) items

{- | A titled text in full: on the title's line when it is one line, else
each of its lines indented under the title.
-}
block :: Text -> Text -> [Text]
block title text = case Text.lines text of
    [one] -> [title <> " " <> one]
    many -> title : map (\line -> if Text.null line then line else "  " <> line) many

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
