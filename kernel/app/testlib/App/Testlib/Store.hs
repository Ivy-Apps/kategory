-- | A store in a temp dir, opened, written and read past its commands, and a report's cells.
module App.Testlib.Store (
    opened,
    raw,
    appended,
    appendedAll,
    shippedProjections,
    cellsOf,
    column,
) where

import App.Effects.Log (projected)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple (Connection)
import Database.SQLite.Simple qualified as SQLite
import Engine.Store.Batch (Batch (..), Write (..))
import Engine.Store.Effects.Impl.Connection (
    Durability (Unsynced),
    OnStale (Refresh),
    Store,
    patience,
    withStore,
 )
import Engine.Store.Effects.Impl.Events qualified as Store
import Engine.Store.Projection (Projections)
import Engine.Store.Upcast (shipped)
import Run.Codec (eventRow, runRow)
import Run.Event (Envelope (..))
import Shared.Stored.Id (runIdText)
import System.FilePath ((</>))

shippedProjections :: Projections
shippedProjections = projected shipped

-- | A store under this directory, open with these projections for one action.
opened :: FilePath -> Projections -> (Store -> IO a) -> IO a
opened dir ps act =
    withStore patience Refresh Unsynced (dir </> "kernel-v2.db") ps act
        >>= either (fail . show) pure

-- | A connection to the store's file past the kernel, as an admin opens one.
raw :: FilePath -> (Connection -> IO a) -> IO a
raw dir = SQLite.withConnection (dir </> "kernel-v2.db")

-- | One line appended, as the kernel's write appends it.
appended :: Store -> Envelope -> IO ()
appended store = appendedAll store . (:| [])

-- | Every line appended in one write.
appendedAll :: Store -> NonEmpty Envelope -> IO ()
appendedAll store logged@(first :| _) =
    Store.locked
        store
        (runIdText first.run)
        (const (Just (Batch (writeOf logged) []), ()))

writeOf :: NonEmpty Envelope -> Write
writeOf logged@(first :| _) = case runRow first of
    Just started' -> Start started' (fmap eventRow logged)
    Nothing -> Append (fmap eventRow logged)

-- | A report's lines, each split into its cells: no cell holds a raw tab.
cellsOf :: Text -> [[Text]]
cellsOf = map (Text.splitOn "\t") . Text.lines

-- | A column's cells, under its header.
column :: Text -> Text -> [Text]
column name table = case cellsOf table of
    header : rows -> [cell | row <- rows, (h, cell) <- zip header row, h == name]
    [] -> []
