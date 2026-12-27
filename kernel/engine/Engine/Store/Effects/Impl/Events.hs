{- | The store's runs and events, read and appended as rows. Every write runs
in an immediate transaction (@BEGIN IMMEDIATE@): a read-decide-append takes
the write lock before it reads, so two processes never number an event alike.
Each row's columns are its row module's, such as "Engine.Store.EventRow"'s.
-}
module Engine.Store.Effects.Impl.Events (
    Write (..),
    Batch (..),
    exists,
    rows,
    locked,
    lockedWith,
    placedRows,
    holdingRows,
    runRows,
    placedAt,
    placeOf,
    lastAt,
    placingTypes,
    blob,
    misnumbered,
    children,
    roots,
    lastPosition,
    rootsMovedSince,
    rootsAt,
    inNotes,
    latestReviewOf,
    ofSession,
    appendUsage,
) where

import Control.Exception (throwIO)
import Control.Monad ((<=<))
import Data.Foldable (for_, toList, traverse_)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Database.SQLite.Simple (
    Connection,
    Only (..),
    Query (..),
    query,
    query_,
    withImmediateTransaction,
 )
import Engine.Store.Blob (BlobRow (..), blobInsert)
import Engine.Store.Effects.Impl.Connection (Store (..))
import Engine.Store.Effects.Impl.EventRows (selectRows)
import Engine.Store.Effects.Impl.Projection (insert, replace)
import Engine.Store.EventRow (EventRow (..), eventInsert)
import Engine.Store.Projection (enumIn)
import Engine.Store.RunRow (RunRow, runInsert)
import Facts.Usage.View.Row (UsageRow, usageInsert)

{- | What a decision appends: events to a started run, or a run's start, its
@runs@ row with its first events. A @runs@ row without its event 1 is no
write.
-}
data Write = Append (NonEmpty EventRow) | Start RunRow (NonEmpty EventRow)
    deriving stock (Eq, Show)

{- | A write and the blobs its events' file artifacts snapshot, in one
transaction: a blob rides only with events, never alone.
-}
data Batch = Batch {write :: Write, blobs :: [BlobRow]}
    deriving stock (Eq, Show)

-- | Whether the run was started in the store.
exists :: Store -> Text -> IO Bool
exists (Store conn _) run =
    not . null
        <$> (query conn "SELECT 1 FROM runs WHERE id = ?" (Only run) :: IO [Only Int])

-- | The run's rows, in seq order, read in one statement, without the write lock.
rows :: Store -> Text -> IO [EventRow]
rows (Store conn _) = selectRows conn

{- | The run's rows, in seq order, under the write lock for one decision:
@decide@ gets them all and returns what to write. Events for a run never
started violate a foreign key and throw, as do events whose seqs do not
follow the log's ('misnumbered'). A blob already stored is kept as it is:
its key is its content's digest, so the content is the same. A write
replaces the run's projection rows, in the same transaction.
-}
locked :: Store -> Text -> ([EventRow] -> (Maybe Batch, a)) -> IO a
locked store run decide = lockedWith store (const (pure ())) run (const decide)

{- | The rows of each run 'placedAt' this worktree with this status, read
on this connection: under 'lockedWith', two decisions over one worktree
never both find it free (ADR 0023).
-}
placedRows :: Text -> Text -> Connection -> IO [(Text, [EventRow])]
placedRows status worktree conn = runRows conn =<< placedIn conn status worktree

{- | The rows of each run holding an event of this type, oldest run first,
read on this connection.
-}
holdingRows :: Text -> Connection -> IO [(Text, [EventRow])]
holdingRows eventType conn =
    runRows conn
        =<< ids
            conn
            "SELECT r.id FROM runs r WHERE EXISTS \
            \(SELECT 1 FROM events e WHERE e.run_id = r.id AND e.type = ?) ORDER BY r.rowid"
            eventType

-- | Each of these runs with its rows, read on this connection.
runRows :: Connection -> [Text] -> IO [(Text, [EventRow])]
runRows conn = traverse (\run -> (run,) <$> selectRows conn run)

{- | A decision under the write lock, over what @beside@ reads on the same
connection, in the same transaction, and the run's rows.
-}
lockedWith ::
    Store ->
    (Connection -> IO b) ->
    Text ->
    (b -> [EventRow] -> (Maybe Batch, a)) ->
    IO a
lockedWith (Store conn projections) beside run decide = withImmediateTransaction conn $ do
    others <- beside conn
    logged <- selectRows conn run
    let (batch, result) = decide others logged
    for_ batch $ \Batch {write, blobs} -> do
        for_ blobs (insert conn . blobInsert)
        writing (length logged) write
        replace projections conn run (logged <> toList (rowsOf write))
    pure result
  where
    writing count = \case
        Append new -> append count new
        Start start new -> do
            insert conn (runInsert start)
            append count new
    rowsOf = \case
        Append new -> new
        Start _ new -> new
    append count new = do
        for_ (misnumbered count new) (throwIO . userError)
        for_ new (insert conn . eventInsert)

{- | The runs the projection places at this worktree with this status (a
@run_states.status@ spelling), oldest first: a run is placed by its start
and its last move.
-}
placedAt :: Store -> Text -> Text -> IO [Text]
placedAt (Store conn _) = placedIn conn

placedIn :: Connection -> Text -> Text -> IO [Text]
placedIn conn status worktree =
    map fromOnly
        <$> query
            conn
            "SELECT s.run_id FROM run_states s JOIN runs r ON r.id = s.run_id \
            \WHERE s.worktree = ? AND s.status = ? ORDER BY r.rowid"
            (worktree, status)

{- | The run placed last of those the projection places at this worktree,
active or not: the one whose placing event ('placingTypes') was appended
last, so a run moved here wins over one started here before the move.
-}
lastAt :: Store -> Text -> IO (Maybe Text)
lastAt (Store conn _) worktree =
    listToMaybe
        <$> ids
            conn
            ( Query
                ( "SELECT s.run_id FROM run_states s JOIN events e ON e.run_id = s.run_id \
                  \WHERE s.worktree = ? AND e.type IN "
                    <> enumIn placingTypes
                    <> " GROUP BY s.run_id ORDER BY max(e.position) DESC LIMIT 1"
                )
            )
            worktree

{- | The event types that place a run at a worktree: its start, then each
move. A run's latest is the one that placed it where it is now.
-}
placingTypes :: [Text]
placingTypes = ["started", "worktree_moved"]

{- | The worktree the projection places the run at; none for a run the
store lacks or the projection holds no row of.
-}
placeOf :: Store -> Text -> IO (Maybe Text)
placeOf (Store conn _) run =
    listToMaybe
        <$> ids conn "SELECT worktree FROM run_states WHERE run_id = ?" run

{- | These requests' counts, in one transaction. A request already stored
from the same source is kept as it is. Run-free: no projection reads them.
-}
appendUsage :: Store -> NonEmpty UsageRow -> IO ()
appendUsage (Store conn _) = withImmediateTransaction conn . traverse_ (insert conn . usageInsert)

-- | The blob stored under this key, if any.
blob :: Store -> Text -> IO (Maybe BlobRow)
blob (Store conn _) key =
    listToMaybe . map blobRow
        <$> query
            conn
            "SELECT sha256, size_bytes, content FROM blobs WHERE sha256 = ?"
            (Only key)
  where
    blobRow (sha256, sizeBytes, content) = BlobRow {sha256, sizeBytes, content}

{- | Why these rows cannot follow a log of this many: seqs run densely from
1, so a duplicate or a gap is a writer's bug. The unique key alone refuses
only the duplicate.
-}
misnumbered :: Int -> NonEmpty EventRow -> Maybe String
misnumbered count new =
    told
        <$> listToMaybe
            [ (row.seq, next)
            | (row, next) <- zip (toList new) [fromIntegral count + 1 ..]
            , row.seq /= next
            ]
  where
    told (got, next) =
        "seq "
            <> show got
            <> " where "
            <> show next
            <> " is next: a log's seqs run densely from 1"

{- | The runs started as children of this one, oldest first: in the order
their starts were written, the rowid's, as two in one millisecond tie on
@created_at@.
-}
children :: Store -> Text -> IO [Text]
children (Store conn _) =
    ids conn "SELECT id FROM runs WHERE parent_run_id = ? ORDER BY rowid"

{- | The runs started under no other run, oldest first, as 'children' orders
them. Read from @runs@, not @run_states@, which has no row of a run whose log
does not read.
-}
roots :: Store -> IO [Text]
roots (Store conn _) =
    map fromOnly
        <$> query_ conn "SELECT id FROM runs WHERE parent_run_id IS NULL ORDER BY rowid"

-- | The highest position of any run's event; none in an empty store.
lastPosition :: Store -> IO (Maybe Int64)
lastPosition (Store conn _) =
    (fromOnly <=< listToMaybe) <$> query_ conn "SELECT max(position) FROM events"

-- | The 'roots' with an event after this position in their own log or in that of a run below, oldest first.
rootsMovedSince :: Store -> Int64 -> IO [Text]
rootsMovedSince (Store conn _) position =
    map fromOnly
        <$> query
            conn
            "WITH RECURSIVE moved (id, parent_run_id) AS ( \
            \SELECT id, parent_run_id FROM runs \
            \WHERE id IN (SELECT run_id FROM events WHERE position > ?) \
            \UNION \
            \SELECT r.id, r.parent_run_id FROM runs r JOIN moved m ON r.id = m.parent_run_id) \
            \SELECT id FROM runs WHERE parent_run_id IS NULL AND id IN (SELECT id FROM moved) \
            \ORDER BY rowid"
            (Only position)

-- | The 'roots' the projection holds with this status (a @run_states.status@ spelling), oldest first.
rootsAt :: Store -> Text -> IO [Text]
rootsAt (Store conn _) =
    ids
        conn
        "SELECT r.id FROM runs r JOIN run_states s ON s.run_id = r.id \
        \WHERE r.parent_run_id IS NULL AND s.status = ? ORDER BY r.rowid"

-- | The runs started in this notes dir, oldest first, as 'children' orders them.
inNotes :: Store -> Text -> IO [Text]
inNotes (Store conn _) =
    ids conn "SELECT id FROM runs WHERE notes_dir = ? ORDER BY rowid"

{- | The review run started last on this PR, as its @started@ row's
@review_pr@ spells it: the highest rowid, since run ids are random.
-}
latestReviewOf :: Store -> Text -> IO (Maybe Text)
latestReviewOf (Store conn _) =
    fmap listToMaybe
        . ids
            conn
            "SELECT r.id FROM runs r JOIN events e ON e.run_id = r.id AND e.seq = 1 \
            \WHERE json_extract(e.data, '$.review_pr') = ? ORDER BY r.rowid DESC LIMIT 1"

{- | The runs holding a @started@ row of this session or its bind, a
@session_started@ row from @state init@, oldest first, as 'children' orders
them.
-}
ofSession :: Store -> Text -> IO [Text]
ofSession (Store conn _) =
    ids
        conn
        "SELECT id FROM runs WHERE id IN \
        \(SELECT run_id FROM events WHERE session_id = ? AND (type = 'started' \
        \OR type = 'session_started' AND json_extract(data, '$.source') = 'init')) \
        \ORDER BY rowid"

ids :: Connection -> Query -> Text -> IO [Text]
ids conn sql key = map fromOnly <$> query conn sql (Only key)
