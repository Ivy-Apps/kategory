{- | The kernel's store: one SQLite database per machine user, holding every
run and its events. @Engine.Store.Effects.Impl.*@ are the only modules that speak SQL,
and they speak rows only, such as "Engine.Store.EventRow"'s.

Open reads the file's header first and refuses a file that is not this
kernel's store, or is a newer kernel's, before anything writes to it
("Engine.Store.Effects.Impl.Migration"). Then every connection waits up to 'busyWait'
for another writer, and a store still busy after that is retried within a
bound ('withStore'). It runs in WAL mode, so readers never block the writer,
enforces foreign keys and runs the delete triggers on @INSERT OR REPLACE@
(@recursive_triggers@), as the DDL's header asks. Last, stale projections
are rebuilt ("Engine.Store.Effects.Impl.Projection") or left alone ('OnStale').
-}
module Engine.Store.Effects.Impl.Connection (
    Store (..),
    Durability (..),
    OnStale (..),
    Bound (..),
    patience,
    busyWait,
    busyWaitPragma,
    withStore,
) where

import Control.Exception (throwIO, try)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Database.SQLite.Simple (
    Connection,
    Error (ErrorBusy),
    Query (Query),
    SQLError (..),
    execute_,
    withConnection,
 )
import Engine.Store.Effects.Impl.Migration (check, migrate)
import Engine.Store.Effects.Impl.Projection (refresh)
import Engine.Store.Open (OpenRefusal (..))
import Engine.Store.Projection (Projections (..))
import GHC.Clock (getMonotonicTime)
import Numeric.Natural (Natural)
import Shared.Backoff (Backoff (..), Fraction, delay, fractionOf)
import Shared.Effects.Impl.Clock (sleepIO)
import Shared.Effects.Impl.PrivateDirectory (createPrivateDirectory)
import Shared.Effects.Impl.Random (randomBytesIO)
import System.FilePath (takeDirectory)
import System.IO (hPutStrLn, stderr)

{- | An open store: one connection, its pragmas set and its schema current,
its projections as 'OnStale' left them, and the projections each append
replaces a run's rows in.
-}
data Store = Store {connection :: Connection, projections :: Projections}

{- | Whether a commit waits for the disk. 'Full' survives an OS crash or a
power loss. 'Unsynced' never fsyncs: a crashed process still loses nothing
committed, but an OS crash can drop writes or corrupt the store. It saves
~4ms a writing process, the checkpoint each last connection's close syncs,
so only the test suite's throwaway stores take it.
-}
data Durability = Full | Unsynced
    deriving stock (Eq, Show)

{- | What an open does when the stored projections are not these, by DDL or
version. 'Refresh' rebuilds them, as every @state@ call but @state wake ended@
does. 'LeaveStale' does not look at them: a long-lived process or a sleeper's
poll, whose binary a newer kernel may have replaced, must not rebuild a store
back to its own projections. It is only for an action that writes no
projection, as 'Engine.Store.Effects.Log.Locked' would. Both still migrate an
older schema and refuse a newer.
-}
data OnStale = Refresh | LeaveStale
    deriving stock (Eq, Show)

{- | How long one statement waits for another connection's write lock
before SQLite gives up with BUSY.
-}
busyWait :: NominalDiffTime
busyWait = 5

-- | The pragma that sets 'busyWait' on a connection, in milliseconds.
busyWaitPragma :: Text
busyWaitPragma =
    "PRAGMA busy_timeout = " <> Text.pack (show (floor (busyWait * 1000) :: Int))

{- | How long one store open may go on retrying a busy store, counted from
its first attempt. The attempt running when it is spent still finishes, so
an open waits at most the bound plus one 'busyWait' and its work.
-}
newtype Bound = Bound NominalDiffTime
    deriving stock (Eq, Show)

{- | The bound every @state@ call opens the store with: long enough for a
queue of dozens of writers, and far below the minutes an agent harness
gives a hook before it kills it.
-}
patience :: Bound
patience = Bound 30

{- | The store at this path, created if absent, open for one action, keeping
these projections as 'OnStale' says; or why the file there is not opened.
A missing directory is created for the user only, as a line may hold a secret.
A busy store (SQLite's BUSY: another writer kept the lock past 'busyWait')
reruns the whole open and action after a jittered backoff, until the bound
is spent; each retry tells stderr. Any other SQLite error, or BUSY past the
bound, throws an 'IOError'.

Rerunning is safe because nothing the action wrote is ever redone: each
write is one @BEGIN IMMEDIATE@ transaction, whose BUSY comes at its BEGIN,
never at or after its COMMIT in WAL mode, and a failed transaction rolls
back whole. An open's migration and projection refresh only do what is
still due.
-}
withStore ::
    Bound ->
    OnStale ->
    Durability ->
    FilePath ->
    Projections ->
    (Store -> IO a) ->
    IO (Either OpenRefusal a)
withStore bound onStale durability path projections act = do
    createPrivateDirectory (takeDirectory path)
    start <- getMonotonicTime
    let attempt n =
            try (opened onStale durability path projections act) >>= \case
                Right result -> pure result
                Left e -> case sqlError e of
                    ErrorBusy -> do
                        elapsed <- realToFrac . subtract start <$> getMonotonicTime
                        jitter <- fractionOf <$> randomBytesIO 8
                        case retry bound elapsed (Attempt n) jitter of
                            Wait d -> do
                                hPutStrLn stderr (retrying n d e)
                                sleepIO d
                                attempt (n + 1)
                            GiveUp -> throwIO (asIOError e)
                    _ -> throwIO (asIOError e)
    attempt 0
  where
    asIOError e = userError ("the run store: " <> show e)
    retrying n d e =
        "state: the run store is busy, retry "
            <> show (n + 1)
            <> " in "
            <> show d
            <> ": "
            <> show e

-- | Which retry of one open this is, 0 for the first.
newtype Attempt = Attempt Natural

-- | What to do about a busy store.
data Retry = Wait NominalDiffTime | GiveUp

{- | This retry of an open this long under way: wait the jittered backoff,
cut to what is left of the bound, or give up once the bound is spent.
-}
retry :: Bound -> NominalDiffTime -> Attempt -> Fraction -> Retry
retry (Bound bound) elapsed (Attempt n) jitter
    | elapsed < bound = Wait (min (bound - elapsed) (delay backoff n jitter))
    | otherwise = GiveUp

{- | Full jitter from a 50 ms base, the AWS SDKs' standard retry, capped at
one 'busyWait'.
-}
backoff :: Backoff
backoff = Backoff {base = 0.05, cap = busyWait}

-- | One attempt: open, set up and run the action on one connection.
opened ::
    OnStale ->
    Durability ->
    FilePath ->
    Projections ->
    (Store -> IO a) ->
    IO (Either OpenRefusal a)
opened onStale durability path projections act =
    withConnection path $ \conn -> runExceptT $ do
        -- The wait first, and it writes nothing: switching to WAL takes a lock another writer may hold.
        lift $ execute_ conn (Query busyWaitPragma)
        _ <- ExceptT $ check projections.kept path conn
        lift $
            traverse_
                (execute_ conn)
                [ "PRAGMA journal_mode = WAL"
                , synchronous
                , "PRAGMA foreign_keys = ON"
                , "PRAGMA recursive_triggers = ON"
                ]
        ExceptT $ migrate projections.kept path conn
        case onStale of
            Refresh -> lift $ refresh projections conn
            LeaveStale -> pure ()
        lift . act $ Store conn projections
  where
    synchronous = case durability of
        Full -> "PRAGMA synchronous = FULL"
        Unsynced -> "PRAGMA synchronous = OFF"
