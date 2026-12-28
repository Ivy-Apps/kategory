{- | The store's tables and views with their columns, read from the database
itself through the read-only 'Reader', so no second copy of the schema can
drift.
-}
module App.Relations (relations) where

import App.Reports (fixed)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Store.Effects.Log (Reader)
import Engine.Store.Relation (Relation (..))
import Engine.Store.Tsv (Cell (..), Result (..))

-- | Every table and view but SQLite's own, by name.
relations :: (Monad n) => Reader n -> n [Relation]
relations ro = do
    found <-
        fixed
            ro
            [ "SELECT name FROM sqlite_schema"
            , "WHERE type IN ('table', 'view') AND name NOT GLOB 'sqlite_*'"
            , "ORDER BY name"
            ]
            []
    traverse (relation ro) [name | [Text name] <- found.rows]

{- | A relation's columns are the header of a SELECT of no row: the
connection denies every @pragma_*@ function.
-}
relation :: (Monad n) => Reader n -> Text -> n Relation
relation ro name =
    Relation name . (.header)
        <$> fixed ro ["SELECT * FROM " <> quoted name <> " LIMIT 0"] []

-- | A name as an SQL identifier, whatever it holds.
quoted :: Text -> Text
quoted name = "\"" <> Text.replace "\"" "\"\"" name <> "\""
