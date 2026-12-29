-- | "Engine.Store.Effects.Log" on SQLite, in the store at a path.
module Engine.Store.Effects.Impl.Log (runLogIO) where

import Control.Exception (throwIO)
import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Error.Static (Error, throwError)
import Engine.Store.Effects.Impl.Connection (
    Durability,
    OnStale,
    Store,
    patience,
    withStore,
 )
import Engine.Store.Effects.Impl.Events qualified as Store
import Engine.Store.Effects.Impl.Projection (sqlData)
import Engine.Store.Effects.Impl.Search qualified as Search
import Engine.Store.Effects.Impl.Sql qualified as Sql
import Engine.Store.Effects.Log
import Engine.Store.Open (OpenRefusal)
import Engine.Store.Projection (Projections)
import Engine.Store.Reader (Reader (..))

runLogIO ::
    (Error OpenRefusal :> es, IOE :> es) =>
    FilePath -> Projections -> OnStale -> Durability -> Eff (Log : es) a -> Eff es a
runLogIO db projections onStale durability = interpret $ \_ op ->
    liftIO (withStore patience onStale durability db projections (onStore db op))
        >>= either throwError pure

onStore :: FilePath -> Log m a -> Store -> IO a
onStore path op store = case op of
    Exists run -> Store.exists store run
    Rows run -> Store.rows store run
    Locked run decide -> Store.locked store run decide
    LockedAt beside run decide -> Store.lockedWith store (besideRows beside) run decide
    ReadBlob key -> Store.blob store key
    Keep new -> Store.keep store new
    Open -> pure ()
    Children run -> Store.children store run
    Roots -> Store.roots store
    LastPosition -> fmap Position <$> Store.lastPosition store
    RootsMovedSince (Position position) -> Store.rootsMovedSince store position
    RootsAt status -> Store.rootsAt store status
    InNotes notes -> Store.inNotes store notes
    PlacedAt status worktree -> Store.placedAt store status worktree
    LastAt worktree -> Store.lastAt store worktree
    PlaceOf run -> Store.placeOf store run
    LastStartedWith key value -> Store.lastStartedWith store key value
    OfSession session -> Store.ofSession store session
    Reading program ->
        Sql.readOnly path $ \ro ->
            program
                Reader
                    { select = \sql params -> Sql.select ro sql (map sqlData params)
                    , broken = throwIO . userError
                    }
    Ranked words' docs -> Search.ranked words' docs
  where
    -- Local: a signature would name SQLite's connection, which only the store's modules may.
    besideRows = \case
        InWorktree status worktree -> Store.placedRows status worktree
        Holding eventType linked -> \conn -> do
            holding <- Store.holdingRows eventType conn
            (holding <>) <$> Store.runRows conn (linked holding)
