-- | A table in GitHub's Markdown (GFM 0.29).
module Shared.MarkdownTable (table) where

import Data.Text (Text)
import Data.Text qualified as Text

-- | The header, its rule, then a line per row.
table :: [Text] -> [[Text]] -> Text
table header body =
    Text.unlines $
        [line header, "|" <> Text.intercalate "|" (map (const "---") header) <> "|"]
            <> map line body

-- | A row: a cell's own pipe is escaped, so it cannot split the cell.
line :: [Text] -> Text
line cells = "| " <> Text.intercalate " | " (map (Text.replace "|" "\\|") cells) <> " |"
