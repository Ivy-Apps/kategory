{- | The tables and views a store holds, as a refused query's reader needs
them, and which of SQLite's words say a query named one wrong.
-}
module Engine.Store.Relation (
    Relation (..),
    namesUnknown,
) where

import Data.Text (Text)
import Data.Text qualified as Text

-- | A table or view, and its columns in order.
data Relation = Relation {name :: Text, columns :: [Text]}
    deriving stock (Eq, Show)

{- | Whether SQLite's words say the query names a column or table the store
does not hold. Only the words tell: the result code is the generic
@SQLITE_ERROR@, a syntax error's too.
-}
namesUnknown :: Text -> Bool
namesUnknown words' =
    any
        (`Text.isPrefixOf` words')
        ["no such column: ", "no such table: ", "cannot join using column "]
