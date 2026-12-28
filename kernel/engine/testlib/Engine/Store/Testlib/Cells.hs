-- | What a table's pure rows hold, as the specs of the tables read it.
module Engine.Store.Testlib.Cells (cellsIn) where

import Data.Foldable (toList)
import Data.Text (Text)
import Engine.Store.Table (Insert (..), Value)

-- | The cells of each row in this table, in the order the rows are stored.
cellsIn :: Text -> [Insert] -> [[(Text, Value)]]
cellsIn table rows = [toList row.values | row <- rows, row.table == table]
