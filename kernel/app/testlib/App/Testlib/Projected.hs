{- | The projection rows, tables and views a store holds, read back past the
kernel, for the specs that compare them.
-}
module App.Testlib.Projected (
    Row,
    projectionRows,
    inserted,
    projectionTables,
    relationsHeld,
) where

import App.Projections (projections)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Database.SQLite.Simple (
    Connection,
    Only (..),
    Query (..),
    SQLData (..),
    query,
    query_,
 )
import Engine.Store.Projection (Projection (..))
import Engine.Store.Relation (Relation (..))
import Engine.Store.Table (Insert (..), Table (..), Value (..))

-- | A row: its table, and each column's value.
type Row = (Text, Map Text Value)

-- | Every projection table's name.
projectionTables :: [Text]
projectionTables = [t.name | p <- projections, t <- toList p.tables]

-- | Every row of every projection table.
projectionRows :: Connection -> IO (Set Row)
projectionRows conn = Set.fromList . concat <$> traverse rowsOf projectionTables
  where
    rowsOf table = do
        names <- columnsOf conn table
        values <- query_ conn (Query ("SELECT * FROM " <> table)) :: IO [[SQLData]]
        pure [(table, Map.fromList (zip names (map value row))) | row <- values]
    value = \case
        SQLText t -> SqlText t
        SQLInteger i -> SqlInteger i
        SQLNull -> SqlNull
        other -> error ("a projection holds no " <> show other)

-- | Every table and view but SQLite's own, by name.
relationsHeld :: Connection -> IO [Relation]
relationsHeld conn = traverse (relation . fromOnly) =<< query_ conn held
  where
    held =
        "SELECT name FROM pragma_table_list WHERE schema = 'main' AND substr(name, 1, 7) <> 'sqlite_' ORDER BY name"
    relation table = Relation table <$> columnsOf conn table

-- | A table's columns, in order.
columnsOf :: Connection -> Text -> IO [Text]
columnsOf conn table =
    map fromOnly
        <$> query conn "SELECT name FROM pragma_table_info(?) ORDER BY cid" (Only table)

-- | The rows these inserts write.
inserted :: [Insert] -> Set Row
inserted inserts = Set.fromList [(i.table, Map.fromList (toList i.values)) | i <- inserts]
