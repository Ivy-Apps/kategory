{- | Run logs in memory, each run's events as the store keeps them: one
@events@ row each, read and written through the same mapping
("App.Store.Log"'s 'decision'), so they fail and read as the real ones do. As
in the store, a run exists once its start is written, with the @runs@ row
that start gives, and its parent, children and notes are read from that row alone.
Events for a run never started that do not start it throw, and so do events
whose seqs do not follow the log's or whose hook digest the run holds
already. Blobs are the store's, not a run's: one per key, the first kept.
The lock is the single-threaded run itself.
-}
module App.Testlib.Doubles.Log (
    Runs,
    Access (..),
    noRuns,
    withAccess,
    runLogInMemory,
    rowsOf,
    editRows,
    written,
) where

import App.Projections qualified as Registry
import App.Reports (StoredOpen (..))
import App.Store.Log (
    Appending,
    Beside (..),
    Log (..),
    Logged (..),
    Unread,
    blobRead,
    decision,
    firstOf,
    linkedRoots,
    loggedUntil,
    openRootRead,
    usageRow,
 )
import App.Store.Log qualified as Log
import Control.Monad (when)
import Data.Aeson (Object, Value (String), decodeStrictText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, toList, traverse_)
import Data.Function (applyWhen)
import Data.Functor ((<&>))
import Data.List (minimumBy, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, get, put)
import Engine.Run.Stored.Span (Usage (..))
import Engine.Store.Batch (Batch (..), Write (..))
import Engine.Store.Blob (BlobRow (..))
import Engine.Store.Effects.Impl.Events (misnumbered, placingTypes)
import Engine.Store.Effects.Log (Position (..))
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.Projection (Projections (..))
import Engine.Store.RunRow (RunRow (..))
import Engine.Store.Table (Insert (..), Value (SqlInteger, SqlText))
import Engine.Store.Upcast (Upcasts)
import Facts.Gaps.View.Table qualified as Gaps
import Facts.Usage.View.Row qualified as Stored
import Run.Codec (linkingType)
import Run.Event (Envelope (..), Event (Started), Start (flow))
import Run.EventCodec (dumpLine)
import Run.Lifecycle (StatusCase (ActiveCase), statusName)
import Shared.Stored.Field qualified as Field
import Shared.Stored.Id (RunId, SessionId (..), SpanId (..), runIdText)
import Shared.Stored.StepArtifact (ReviewTarget (ReviewsPr), RunFlow (Reviews))

{- | Each run as the store keeps it, in the order they started, as the
store's rowid keeps them, the store's blobs by key, and its @usage@ rows in
the order they were stored.
-}
data Runs = Runs Access [(RunId, Kept)] (Map Text BlobRow) [Stored.UsageRow]

{- | Whether the store takes writes: read-only, every lock throws, as a full
disk or a lock held past the wait fails the real store's. 'ReadOnlyFor' fails
the locks of one run alone, as a wait that runs out during that run's turn.
-}
data Access = Writable | ReadOnly | ReadOnlyFor RunId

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
data Placed = Placed {worktree :: Text, status :: Text, since :: Int}

-- | A writable store with no run.
noRuns :: Runs
noRuns = Runs Writable [] Map.empty []

-- | The same runs, writable or not.
withAccess :: Access -> Runs -> Runs
withAccess access (Runs _ kept blobs requests) = Runs access kept blobs requests

runLogInMemory :: (State Runs :> es) => Upcasts -> Eff (Log : es) a -> Eff es a
runLogInMemory upcasts = interpret $ \_ -> \case
    Exists run -> any ((== run) . fst) . rowsOf <$> get
    FirstEvent run -> firstOf upcasts . rowsIn run <$> get
    Rows run -> map dumpLine . rowsIn run <$> get
    ReadUntil run k -> loggedUntil upcasts k . rowsIn run <$> get
    Locked run decide -> lockedIn upcasts run (const decide)
    LockedAt beside run decide ->
        lockedIn upcasts run (decide . besideIn upcasts beside)
    ReadBlob key ->
        get >>= \(Runs _ _ blobs _) ->
            either
                (throwIO . userError)
                pure
                (blobRead key (Map.lookup (Field.encode Field.sha256 key) blobs))
    AppendUsage new ->
        get >>= \case
            Runs ReadOnly _ _ _ -> throwIO (userError "the run store is read-only")
            Runs access kept blobs requests ->
                put (Runs access kept blobs (foldl' storedOnce requests (fmap usageRow new)))
    -- The double opens no file: nothing to migrate.
    Open -> pure ()
    Children run -> indexed (\index -> index.parentRunId == Just (runIdText run)) <$> get
    Roots -> rootsOf <$> get
    -- Events are only ever appended, so their count is the last one's position.
    LastPosition ->
        get <&> \store -> case eventCount store of
            0 -> Nothing
            n -> Just (Position (fromIntegral n))
    RootsMovedSince position -> rootsMovedSince position <$> get
    ActiveRoots ->
        get <&> \(Runs _ kept _ _) ->
            [ run
            | (run, Kept {index, placed = Just at}) <- kept
            , isNothing index.parentRunId
            , at.status == statusName ActiveCase
            ]
    InNotes notes -> indexed (\index -> index.notesDir == Text.pack notes) <$> get
    ActiveAt worktree -> activeIn worktree <$> get
    LastAt worktree ->
        fmap fst . listToMaybe . sortOn (Down . (.since) . snd) . placedIn worktree
            <$> get
    PlaceOf run ->
        get <&> \(Runs _ kept _ _) -> case lookup run kept of
            Just Kept {placed = Just at} -> Just (Text.unpack at.worktree)
            _ -> Nothing
    LatestReviewOf pr ->
        get <&> \store ->
            listToMaybe . reverse $
                [ run
                | (run, rows) <- rowsOf store
                , Just (Right Envelope {event = Started start}) <- [firstOf upcasts rows]
                , Reviews _ (ReviewsPr reviewed) <- [start.flow]
                , reviewed == pr
                ]
    OfSession (SessionId session) ->
        get <&> \store ->
            [ run
            | (run, rows) <- rowsOf store
            , any (\row -> row.sessionId == Just session && startsOrBinds row) rows
            ]
    SpanTotals run -> totalsIn upcasts run <$> get
    OpenGaps ->
        get
            >>= either (throwIO . userError) pure
                . traverse openRootRead
                . openIn upcasts
    -- SQLite computes these: their specs run the real store (#552), never this double.
    Report _ _ -> throwIO (userError "the in-memory store has no SQL: reports run on SQLite")
    ReportedGaps _ ->
        throwIO (userError "the in-memory store has no SQL: reports run on SQLite")
    ReportUsage {} ->
        throwIO (userError "the in-memory store has no SQL: reports run on SQLite")
    Sql _ ->
        throwIO (userError "the in-memory store has no SQL: state sql runs on SQLite")

-- | Whether the row starts its run or binds a session to it, by the raw row, as the store's query reads it.
startsOrBinds :: EventRow -> Bool
startsOrBinds row = case row.eventType of
    "started" -> True
    "session_started" ->
        (KeyMap.lookup "source" =<< decodeStrictText @Object row.payload)
            == Just (String "init")
    _ -> False

-- | One decision under the lock, which is a write lock, as the real store's BEGIN IMMEDIATE is.
lockedIn ::
    (State Runs :> es) =>
    Upcasts -> RunId -> (Runs -> Either Unread Logged -> (Appending, a)) -> Eff es a
lockedIn upcasts run decide =
    get >>= \case
        Runs ReadOnly _ _ _ -> throwIO (userError "the run store is read-only")
        Runs (ReadOnlyFor failing) _ _ _
            | failing == run -> throwIO (userError "the run store is read-only")
        store -> do
            let (write, result) = decision upcasts (decide store) (rowsIn run store)
            for_ write $ \new ->
                either
                    (throwIO . userError)
                    (put . projected upcasts run new.write)
                    (written run new store)
            pure result

{- | The runs whose @run_states@ row places them at this worktree, with that
row, in the order they started.
-}
placedIn :: FilePath -> Runs -> [(RunId, Placed)]
placedIn worktree (Runs _ kept _ _) =
    [ (run, at)
    | (run, Kept {placed = Just at}) <- kept
    , at.worktree == Text.pack worktree
    ]

{- | The store with the run's @run_states@ row folded anew from its rows, as
the store's append replaces it after this write: none for rows that do not
fold. A write with a placing event ('placingTypes') places the run anew.
-}
projected :: Upcasts -> RunId -> Write -> Runs -> Runs
projected upcasts run write store = changing run (\k -> k {placed = placement k}) store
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
            [ Placed at status (since k)
            | Right Logged {events = first : rest} <- [loggedUntil upcasts Nothing k.rows]
            , Insert {table = "run_states", values} <- Registry.rows (first :| rest)
            , Just (SqlText at) <- [lookup "worktree" (toList values)]
            , Just (SqlText status) <- [lookup "status" (toList values)]
            ]

-- | The log of each run 'Beside' names, as the store's 'App.Store.Log.runLogIO' reads them.
besideIn :: Upcasts -> Beside -> Runs -> [(RunId, Either Unread Logged)]
besideIn upcasts beside store = case beside of
    PlacedAt worktree -> map logOf (activeIn worktree store)
    GapLinked root -> holding <> map logOf (linkedRoots root holding)
      where
        holding =
            [ logOf run
            | (run, rows) <- rowsOf store
            , any ((== linkingType) . (.eventType)) rows
            ]
  where
    logOf run = (run, loggedUntil upcasts Nothing (rowsIn run store))

{- | Every open gap of every run, as the store's @gaps@ rows hold it, joined
to its run's @run_states@ repository: both folded from the run's rows, as
the store's projections are, so a run with a row it cannot read has none.
-}
openIn :: Upcasts -> Runs -> [StoredOpen]
openIn upcasts store =
    [ StoredOpen {runId, id = fromIntegral gap, source, repo, text}
    | (_, rows) <- rowsOf store
    , let inserts = (Log.projected upcasts).refold rows
          repo =
            listToMaybe
                [ named
                | Insert {table = "run_states", values} <- inserts
                , Just (SqlText named) <- [lookup "repo" (toList values)]
                ]
    , Insert {table = "gaps", values} <- inserts
    , let cell name = lookup name (toList values)
    , Just (SqlText status) <- [cell "status"]
    , status `elem` Gaps.openStatuses
    , Just (SqlText runId) <- [cell "run_id"]
    , Just (SqlInteger gap) <- [cell "id"]
    , Just (SqlText source) <- [cell "source"]
    , Just (SqlText text) <- [cell "text"]
    ]

-- | The requests with this row, unless one of its request and source is stored already: that one is kept.
storedOnce :: [Stored.UsageRow] -> Stored.UsageRow -> [Stored.UsageRow]
storedOnce requests new
    | any (\r -> (r.requestId, r.source) == (new.requestId, new.source)) requests =
        requests
    | otherwise = requests <> [new]

-- | A @spans@ row as the store holds it, folded from its run's rows: its key, agent, start and the totals its end stored.
data StoredSpan = StoredSpan
    { run :: RunId
    , spanId :: SpanId
    , agent :: Maybe Text
    , startedAt :: Text
    , ended :: Usage
    }

{- | Each span of the run and its tokens, as @v_spans@ derives them: its
requests' sums, else what its end stored; its context peak the stored one.
A request is its best row, OTel's over a hook's or a plugin's, and a span's
when its agent's latest span started by the request's time is that span, in
any run, as @v_usage@ finds it.
-}
totalsIn :: Upcasts -> RunId -> Runs -> Map SpanId Usage
totalsIn upcasts run store@(Runs _ _ _ requests) =
    Map.fromList
        [ (s.spanId, totalOf (Map.findWithDefault [] (s.run, s.spanId) claimed) s.ended)
        | s <- spans
        , s.run == run
        ]
  where
    spans = spansIn upcasts store
    claimed = claimedBy spans (bestOf requests)

-- | The spans of every run, each folded from its run's rows.
spansIn :: Upcasts -> Runs -> [StoredSpan]
spansIn upcasts store =
    [ StoredSpan
        { run
        , spanId = SpanId (fromIntegral span')
        , agent = case cell "harness_agent_id" of
            Just (SqlText named) -> Just named
            _ -> Nothing
        , startedAt
        , ended =
            Usage
                (count "input_tokens")
                (count "output_tokens")
                (count "cache_read_input_tokens")
                (count "cache_write_input_tokens")
                (count "context_peak_tokens")
        }
    | (run, rows) <- rowsOf store
    , Insert {table = "spans", values} <- (Log.projected upcasts).refold rows
    , let cell name = lookup name (toList values)
          count name = case cell name of
            Just (SqlInteger n) -> Just (fromIntegral n)
            _ -> Nothing
    , Just (SqlInteger span') <- [cell "id"]
    , Just (SqlText startedAt) <- [cell "started_at"]
    ]

-- | Each span's requests: those of its agent from its start to the start of that agent's next span.
claimedBy ::
    [StoredSpan] -> [Stored.UsageRow] -> Map (RunId, SpanId) [Stored.UsageRow]
claimedBy spans requests =
    Map.fromListWith
        (flip (<>))
        [ ((latest.run, latest.spanId), [request])
        | request <- requests
        , Just agent <- [request.agentId]
        , latest : _ <- [sortOn (Down . (.startedAt)) (startedBy agent request.time)]
        ]
  where
    startedBy agent time = [s | s <- spans, s.agent == Just agent, s.startedAt <= time]

-- | The sums of a span's requests, or with none the totals its end stored; the context peak is always the stored one.
totalOf :: [Stored.UsageRow] -> Usage -> Usage
totalOf requests ended = case requests of
    [] -> ended
    _ ->
        Usage
            (summed (.inputTokens))
            (summed (.outputTokens))
            (summed (.cacheReadInputTokens))
            (summed (.cacheWriteInputTokens))
            ended.contextPeakTokens
  where
    summed field = Just . fromIntegral . sum . map field $ requests

-- | Each request's best row: OTel's, else the first source by name.
bestOf :: [Stored.UsageRow] -> [Stored.UsageRow]
bestOf requests =
    [ minimumBy (comparing (\r -> (r.source /= "otel", r.source))) rows
    | rows <- Map.elems (Map.fromListWith (<>) [(r.requestId, [r]) | r <- requests])
    ]

-- | The runs 'placedIn' this worktree and active.
activeIn :: FilePath -> Runs -> [RunId]
activeIn worktree store =
    [ run | (run, at) <- placedIn worktree store, at.status == statusName ActiveCase
    ]

-- | The rows of every run.
rowsOf :: Runs -> [(RunId, [EventRow])]
rowsOf (Runs _ kept _ _) = [(run, k.rows) | (run, k) <- kept]

-- | The run's rows edited by hand, as a store's rows are; its @runs@ row kept, the store writable again.
editRows :: RunId -> ([EventRow] -> [EventRow]) -> Runs -> Runs
editRows run edit =
    changing run (\k -> Kept k.index (edit k.rows) k.placed k.lastPosition)
        . withAccess Writable

-- | The store with what it keeps of this run changed, every other run as it was.
changing :: RunId -> (Kept -> Kept) -> Runs -> Runs
changing run change (Runs access kept blobs requests) =
    Runs
        access
        [(found, applyWhen (found == run) change k) | (found, k) <- kept]
        blobs
        requests

{- | The store with this batch to the run, as the store's own append writes
it under the lock, its access as it was; or why the store refuses it,
as its constraints do. A blob whose key is stored already is left as it is.
-}
written :: RunId -> Batch -> Runs -> Either String Runs
written run Batch {write, blobs = new} (Runs access kept blobs requests) =
    atEnd <$> case (lookup run kept, write) of
        (Nothing, Start index rows) -> begun index <$> appended [] rows
        (Just k, Append rows) -> longer <$> appended k.rows rows
        (Nothing, Append _) -> Left "events for a run never started"
        (Just _, Start _ _) -> Left "the run was started already"
  where
    -- Map.union keeps the left one: the blob stored first.
    stored = Map.union blobs (Map.fromList [(row.sha256, row) | row <- new])
    begun index logged =
        Runs access (kept <> [(run, Kept index logged Nothing 0)]) stored requests
    longer logged =
        withAccess access . editRows run (const logged) $
            Runs access kept stored requests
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

rowsIn :: RunId -> Runs -> [EventRow]
rowsIn run = fromMaybe [] . lookup run . rowsOf

-- | How many events the store holds, over every run.
eventCount :: Runs -> Int
eventCount = sum . map (length . snd) . rowsOf

-- | The runs with no parent run, oldest first.
rootsOf :: Runs -> [RunId]
rootsOf = indexed (\index -> isNothing index.parentRunId)

-- | The roots with an event past this position, their own or one of a run below them, oldest first.
rootsMovedSince :: Position -> Runs -> [RunId]
rootsMovedSince (Position position) store@(Runs _ kept _ _) =
    filter ((`elem` moved) . runIdText) (rootsOf store)
  where
    moved =
        [ rootOf (runIdText run)
        | (run, k) <- kept
        , fromIntegral k.lastPosition > position
        ]
    rootOf run = maybe run rootOf (Map.lookup run parents)
    parents =
        Map.fromList
            [ (runIdText run, parent)
            | (run, k) <- kept
            , Just parent <- [k.index.parentRunId]
            ]

-- | The runs whose @runs@ row holds, oldest first, as the store's rowid orders them.
indexed :: (RunRow -> Bool) -> Runs -> [RunId]
indexed holds (Runs _ kept _ _) = [run | (run, k) <- kept, holds k.index]
