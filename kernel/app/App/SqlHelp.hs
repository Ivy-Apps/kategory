-- | What a @state sql@ query that names no column or table of the store is told.
module App.SqlHelp (relationLines, relationFix) where

import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Store.Relation (Relation (..))
import Shared.FixLine (commented)

-- | One line per relation: its name, then its columns.
relationLines :: [Relation] -> Text
relationLines = Text.unlines . map line
  where
    line relation = relation.name <> ": " <> Text.intercalate ", " relation.columns

-- | A query that runs, to put the names 'relationLines' lists in.
relationFix :: Text
relationFix =
    "state sql \"SELECT * FROM v_steps LIMIT 5\""
        `commented` "or any table and columns listed above"
