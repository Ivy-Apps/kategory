-- | Whether the help of chief's lists tells of the lines they print.
module Processes.Chief.Testlib.HelpColumns (linesUnlikeHelp) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text

{- | The printed lines whose kind this help does not name, or names with another
number of columns than the line has cells. A line that is its kind alone is
like any help: that names no columns.
-}
linesUnlikeHelp :: [Text] -> Text -> [Text]
linesUnlikeHelp help printed =
    [ line
    | line <- Text.lines printed
    , kind : cells@(_ : _) <- [Text.splitOn "\t" line]
    , Map.lookup kind columnCounts /= Just (length cells)
    ]
  where
    columnCounts =
        Map.fromList
            [ (kind, length (listed (Text.drop 2 columns)))
            | said <- help
            , let (kinds, columns) = Text.breakOn ": " (Text.takeWhile (/= '.') said)
            , kind <- listed kinds
            ]
    listed = Text.splitOn ", "
