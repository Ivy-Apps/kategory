-- | The run store in a temp dir, run through the log or opened below it, and a report's cells.
module App.Testlib.Store (
    atStore,
    atStoreWith,
    writeLogs,
    record,
    opened,
    raw,
    appended,
    appendedAll,
    shippedProjections,
    cellsOf,
    column,
    rowsUnder,
    listItems,
) where

import App.Effects.Impl.Log (runLogWith)
import App.Effects.Log (Log, locked, projected)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple (Connection)
import Database.SQLite.Simple qualified as SQLite
import Effectful (Eff, runEff, (:>))
import Effectful.Error.Static (runErrorNoCallStack)
import Engine.Store.Batch (Batch (..), Write (..))
import Engine.Store.Effects.Impl.Connection (
    Durability (Full, Unsynced),
    OnStale (Refresh),
    Store,
    patience,
    withStore,
 )
import Engine.Store.Effects.Impl.Events qualified as Store
import Engine.Store.Open (OpenRefusal)
import Engine.Store.Projection (Projections)
import Engine.Store.Upcast (Upcasts, shipped)
import Run.Codec (eventRow, runRow)
import Run.Event (Envelope (..))
import Shared.Stored.Id (RunId, runIdText)
import Shared.Testlib.Doubles.Environment (runEnvironmentGiven)
import System.FilePath ((</>))

-- | A program on the run store under this @XDG_STATE_HOME@, which it must open.
atStore :: FilePath -> (forall es. (Log :> es) => Eff es a) -> IO a
atStore = atStoreWith shipped

atStoreWith ::
    Upcasts -> FilePath -> (forall es. (Log :> es) => Eff es a) -> IO a
atStoreWith upcasts dir program =
    runEff
        ( runErrorNoCallStack @OpenRefusal
            . runEnvironmentGiven (Map.fromList [("XDG_STATE_HOME", dir)])
            . runLogWith upcasts Refresh Full
            $ program
        )
        >>= either (fail . show) pure

-- | Appends each run's whole log to the store, under that run's lock.
writeLogs :: (Log :> es) => [NonEmpty Envelope] -> Eff es ()
writeLogs logs =
    for_ logs $ \logged -> record (NonEmpty.head logged).run (toList logged)

-- | Appends these lines to the run's log, whatever it holds.
record :: (Log :> es) => RunId -> [Envelope] -> Eff es ()
record ofRun events = locked ofRun (const (events, ()))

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

{- | The rows, split into cells, of the table whose header line starts so, in
a text of several tables. A blank line ends a table.
-}
rowsUnder :: Text -> Text -> [[Text]]
rowsUnder header =
    map (Text.splitOn "\t")
        . drop 1
        . takeWhile (not . Text.null)
        . dropWhile (not . (header `Text.isPrefixOf`))
        . Text.lines

-- | The lines of a Markdown text that open an item of a list.
listItems :: Text -> [Text]
listItems = filter ("- " `Text.isPrefixOf`) . Text.lines
