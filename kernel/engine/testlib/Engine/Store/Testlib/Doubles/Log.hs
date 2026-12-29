{- | The run store in memory, each run's rows as the store keeps them. As in
the store, a run exists once its start is written, with the @runs@ row
that start gives, and its parent, children and notes are read from that row alone.
Events for a run never started that do not start it throw, and so do events
whose seqs do not follow the log's or whose hook digest the run holds
already. Blobs are the store's, not a run's: one per key, the first kept.
The lock is the single-threaded run itself. It checks no projection
table's constraints, and runs no SQL: 'Reading' and 'Ranked' throw.
-}
module Engine.Store.Testlib.Doubles.Log (
    Runs,
    Access (..),
    noRuns,
    withAccess,
    runLogInMemory,
    rowsOf,
    keptOf,
    editRows,
    written,
) where

import Control.Monad (when)
import Data.Aeson (Object, decodeStrictText)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, toList, traverse_)
import Data.Function (applyWhen)
import Data.Functor ((<&>))
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, get, put)
import Engine.Store.Batch (Batch (..), Write (..), misnumbered)
import Engine.Store.Blob (BlobRow (..))
import Engine.Store.Effects.Log (
    Beside (..),
    Log (..),
    Position (..),
    RunStatus (..),
    StartedKey (..),
    Worktree (..),
 )
import Engine.Store.EventRow (EventRow (..), placingTypes)
import Engine.Store.Projection (Projections (..))
import Engine.Store.RunRow (RunRow (..))
import Engine.Store.Table (Insert (..), OnConflict (..), Value (SqlText))

{- | Each run as the store keeps it, in the order they started, as the
store's rowid keeps them, the store's blobs by key, and the rows of the
tables beside the log in the order they were stored.
-}
data Runs = Runs Access [(Text, Kept)] (Map Text BlobRow) [Insert]

{- | Whether the store takes writes: read-only, every lock throws, as a full
disk or a lock held past the wait fails the real store's. 'ReadOnlyFor' fails
the locks of one run alone, as a wait that runs out during that run's turn.
-}
data Access = Writable | ReadOnly | ReadOnlyFor Text

{- | A run's @runs@ row as its start wrote it, its rows in seq order, and
where its @run_states@ row places it, as the store's own last append
projected it: a hand edit leaves it be, as it leaves the store's projections.
Its last event's @events.position@ is how many events the store held once it
was appended.
-}
data Kept = Kept
    { index :: RunRow
    , rows :: [EventRow]
    , placed :: Maybe Placed
    , lastPosition :: Int
    }

{- | A @run_states@ row's worktree and status, and how many events the
store held once the batch with the run's placing event was appended: the
order of that event's @events.position@.
-}
data Placed = Placed {worktree :: Worktree, status :: RunStatus, since :: Int}

-- | A writable store with no run.
noRuns :: Runs
noRuns = Runs Writable [] Map.empty []

-- | The same runs, writable or not.
withAccess :: Access -> Runs -> Runs
withAccess access (Runs _ kept blobs beside) = Runs access kept blobs beside

runLogInMemory ::
    (State Runs :> es) => Projections -> Eff (Log : es) a -> Eff es a
runLogInMemory projections = interpret $ \_ -> \case
    Exists run -> any ((== run) . fst) . rowsOf <$> get
    Rows run -> rowsIn run <$> get
    Locked run decide -> lockedIn projections run (const decide)
    LockedAt beside run decide ->
        lockedIn projections run (decide . besideIn beside)
    ReadBlob key -> get <&> \(Runs _ _ blobs _) -> Map.lookup key blobs
    Keep new ->
        get >>= \case
            Runs ReadOnly _ _ _ -> throwIO (userError "the run store is read-only")
            Runs access kept blobs stored ->
                put (Runs access kept blobs (foldl' storedOnce stored new))
    -- The double opens no file: nothing to migrate.
    Open -> pure ()
    Children run -> indexed (\index -> index.parentRunId == Just run) <$> get
    Roots -> rootsOf <$> get
    -- Events are only ever appended, so their count is the last one's position.
    LastPosition ->
        get <&> \store -> case eventCount store of
            0 -> Nothing
            n -> Just (Position (fromIntegral n))
    RootsMovedSince position -> rootsMovedSince position <$> get
    RootsAt status ->
        get <&> \(Runs _ kept _ _) ->
            [ run
            | (run, Kept {index, placed = Just at}) <- kept
            , isNothing index.parentRunId
            , at.status == status
            ]
    InNotes notes -> indexed (\index -> index.notesDir == notes) <$> get
    PlacedAt status worktree -> placedAt status worktree <$> get
    LastAt worktree ->
        fmap fst . listToMaybe . sortOn (Down . (.since) . snd) . placedIn worktree
            <$> get
    PlaceOf run ->
        get <&> \(Runs _ kept _ _) -> case lookup run kept of
            Just Kept {placed = Just at} -> Just at.worktree
            _ -> Nothing
    LastStartedWith (StartedKey key) value ->
        get <&> \store ->
            listToMaybe . reverse $
                [ run
                | (run, rows) <- rowsOf store
                , any (\row -> row.seq == 1 && field key row == Just (Aeson.String value)) rows
                ]
    OfSession session ->
        get <&> \store ->
            [ run
            | (run, rows) <- rowsOf store
            , any (\row -> row.sessionId == Just session && startsOrBinds row) rows
            ]
    Reading _ ->
        throwIO (userError "the in-memory store has no SQL: a Reading runs on SQLite")
    Ranked _ _ ->
        throwIO (userError "the in-memory store has no SQL: a Ranked runs on SQLite")

-- | Whether the row starts its run or binds a session to it, by the raw row, as the store's query reads it.
startsOrBinds :: EventRow -> Bool
startsOrBinds row = case row.eventType of
    "started" -> True
    "session_started" -> field "source" row == Just (Aeson.String "init")
    _ -> False

-- | The value under this top-level key of the row's payload.
field :: Text -> EventRow -> Maybe Aeson.Value
field key row =
    KeyMap.lookup (Key.fromText key) =<< decodeStrictText @Object row.payload

-- | One decision under the lock, which is a write lock, as the real store's BEGIN IMMEDIATE is.
lockedIn ::
    (State Runs :> es) =>
    Projections -> Text -> (Runs -> [EventRow] -> (Maybe Batch, a)) -> Eff es a
lockedIn projections run decide =
    get >>= \case
        Runs ReadOnly _ _ _ -> throwIO (userError "the run store is read-only")
        Runs (ReadOnlyFor failing) _ _ _
            | failing == run -> throwIO (userError "the run store is read-only")
        store -> do
            let (write, result) = decide store (rowsIn run store)
            for_ write $ \new ->
                either
                    (throwIO . userError)
                    (put . projected projections run new.write)
                    (written run new store)
            pure result

{- | The runs whose @run_states@ row places them at this worktree, with that
row, in the order they started.
-}
placedIn :: Worktree -> Runs -> [(Text, Placed)]
placedIn worktree (Runs _ kept _ _) =
    [(run, at) | (run, Kept {placed = Just at}) <- kept, at.worktree == worktree]

-- | The runs 'placedIn' this worktree with this status.
placedAt :: RunStatus -> Worktree -> Runs -> [Text]
placedAt status worktree store =
    [run | (run, at) <- placedIn worktree store, at.status == status]

{- | The store with the run's @run_states@ row folded anew from its rows, as
the store's append replaces it after this write: none for rows that do not
fold. A write with a placing event ('placingTypes') places the run anew.
-}
projected :: Projections -> Text -> Write -> Runs -> Runs
projected projections run write store = changing run (\k -> k {placed = placement k}) store
  where
    since k
        | any ((`elem` placingTypes) . (.eventType)) (writtenRows write) =
            eventCount store
        | otherwise = maybe 0 (.since) k.placed
    writtenRows = \case
        Append rows -> toList rows
        Start _ rows -> toList rows
    placement k =
        listToMaybe
            [ Placed (Worktree at) (RunStatus status) (since k)
            | Insert {table = "run_states", values} <- projections.refold k.rows
            , Just (SqlText at) <- [lookup "worktree" (toList values)]
            , Just (SqlText status) <- [lookup "status" (toList values)]
            ]

-- | The rows of each run 'Beside' names, as the store reads them.
besideIn :: Beside -> Runs -> [(Text, [EventRow])]
besideIn beside store = case beside of
    InWorktree status worktree -> map withRows (placedAt status worktree store)
    Holding eventType linked -> holding <> map withRows (linked holding)
      where
        holding =
            [ (run, rows)
            | (run, rows) <- rowsOf store
            , any ((== eventType) . (.eventType)) rows
            ]
  where
    withRows run = (run, rowsIn run store)

{- | The rows with this one after them, unless its 'OnConflict' keeps a stored
row of its table with the same key.
-}
storedOnce :: [Insert] -> Insert -> [Insert]
storedOnce stored new = case new.onConflict of
    Abort -> stored <> [new]
    DoNothing key
        | any (holds key) stored -> stored
        | otherwise -> stored <> [new]
  where
    holds key old =
        old.table == new.table
            && all (\column -> cell column old == cell column new) key
    cell column = lookup column . toList . (.values)

-- | The rows of every run.
rowsOf :: Runs -> [(Text, [EventRow])]
rowsOf (Runs _ kept _ _) = [(run, k.rows) | (run, k) <- kept]

-- | The rows of the tables beside the log, in the order they were stored.
keptOf :: Runs -> [Insert]
keptOf (Runs _ _ _ beside) = beside

-- | The run's rows edited by hand, as a store's rows are; its @runs@ row kept, the store writable again.
editRows :: Text -> ([EventRow] -> [EventRow]) -> Runs -> Runs
editRows run edit =
    changing run (\k -> Kept k.index (edit k.rows) k.placed k.lastPosition)
        . withAccess Writable

-- | The store with what it keeps of this run changed, every other run as it was.
changing :: Text -> (Kept -> Kept) -> Runs -> Runs
changing run change (Runs access kept blobs beside) =
    Runs
        access
        [(found, applyWhen (found == run) change k) | (found, k) <- kept]
        blobs
        beside

{- | The store with this batch to the run, as the store's own append writes
it under the lock, its access as it was; or why the store refuses it,
as its constraints do. A blob whose key is stored already is left as it is.
-}
written :: Text -> Batch -> Runs -> Either String Runs
written run Batch {write, blobs = new} (Runs access kept blobs beside) =
    atEnd <$> case (lookup run kept, write) of
        (Nothing, Start index rows) -> begun index <$> appended [] rows
        (Just k, Append rows) -> longer <$> appended k.rows rows
        (Nothing, Append _) -> Left "events for a run never started"
        (Just _, Start _ _) -> Left "the run was started already"
  where
    -- Map.union keeps the left one: the blob stored first.
    stored = Map.union blobs (Map.fromList [(row.sha256, row) | row <- new])
    begun index logged =
        Runs access (kept <> [(run, Kept index logged Nothing 0)]) stored beside
    longer logged =
        withAccess access . editRows run (const logged) $
            Runs access kept stored beside
    atEnd store = changing run (\k -> k {lastPosition = eventCount store}) store

-- | The run's rows with these after them, held to the store's keys: seq and hook digest.
appended :: [EventRow] -> NonEmpty EventRow -> Either String [EventRow]
appended logged new = do
    traverse_ Left (misnumbered (length logged) new)
    when (length (nubOrd digests) /= length digests) $
        Left "UNIQUE constraint failed: events.run_id, events.hook_digest"
    pure whole
  where
    whole = logged <> toList new
    digests = mapMaybe (.hookDigest) whole

rowsIn :: Text -> Runs -> [EventRow]
rowsIn run = fromMaybe [] . lookup run . rowsOf

-- | How many events the store holds, over every run.
eventCount :: Runs -> Int
eventCount = sum . map (length . snd) . rowsOf

-- | The runs with no parent run, oldest first.
rootsOf :: Runs -> [Text]
rootsOf = indexed (\index -> isNothing index.parentRunId)

-- | The roots with an event past this position, their own or one of a run below them, oldest first.
rootsMovedSince :: Position -> Runs -> [Text]
rootsMovedSince (Position position) store@(Runs _ kept _ _) =
    filter (`elem` moved) (rootsOf store)
  where
    moved =
        [rootOf run | (run, k) <- kept, fromIntegral k.lastPosition > position]
    rootOf run = maybe run rootOf (Map.lookup run parents)
    parents =
        Map.fromList
            [(run, parent) | (run, k) <- kept, Just parent <- [k.index.parentRunId]]

-- | The runs whose @runs@ row holds, oldest first, as the store's rowid orders them.
indexed :: (RunRow -> Bool) -> Runs -> [Text]
indexed holds (Runs _ kept _ _) = [run | (run, k) <- kept, holds k.index]
