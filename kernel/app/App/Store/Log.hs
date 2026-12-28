{- | A run's log, by its id: its first event and its raw rows read without
the write lock, and every write one read-decide-append under it, so two writers never number an
event alike. Below it is the kernel's run store ("Engine.Store.Effects.Log"),
which keeps rows: this module maps them to the domain and back through
"Run.Codec", for the store and the test double alike.
-}
module App.Store.Log (
    Log (..),
    exists,
    firstEvent,
    rows,
    dumpedRow,
    readUntil,
    locked,
    appending,
    appendingBeside,
    Beside (..),
    Appending (..),
    eventsOnly,
    blob,
    appendUsage,
    open,
    Logged (..),
    Unread (..),
    children,
    roots,
    lastPosition,
    rootsMovedSince,
    activeRoots,
    inNotes,
    activeAt,
    lastAt,
    placeOf,
    latestReviewOf,
    ofSession,
    spanTotals,
    openGaps,
    openRootRead,
    report,
    reportedGaps,
    gapsReport,
    terminalLines,
    usageReport,
    frictionReport,
    decisionsReport,
    decisionsBlock,
    sql,
    runLogIO,
    runLogWith,
    overRows,
    appendedIO,
    loggedUntil,
    projected,
) where

import App.Decisions qualified as Decisions
import App.Friction qualified as Friction
import App.Projections qualified as Registry
import App.Reports qualified as Report
import Control.Exception (IOException, throw)
import Data.Bifunctor (bimap, first)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (traverse_)
import Data.Int (Int64)
import Data.List (genericLength)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Effectful (
    Dispatch (Dynamic),
    DispatchOf,
    Eff,
    Effect,
    IOE,
    runEff,
    (:>),
 )
import Effectful.Dispatch.Dynamic (interpret, send)
import Effectful.Error.Static (Error, runErrorNoCallStack)
import Effectful.Exception (throwIO)
import Engine.Run.Stored.Span (ModelId (..), Usage (Usage))
import Engine.Store.Batch (Batch (..), Write (..))
import Engine.Store.Blob (BlobRow)
import Engine.Store.BlobCodec (blobOf, blobRow)
import Engine.Store.Effects.Impl.Connection (Durability, OnStale (LeaveStale))
import Engine.Store.Effects.Impl.Log qualified as Impl
import Engine.Store.Effects.Log (Position (..))
import Engine.Store.Effects.Log qualified as Store
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.Open (OpenRefusal)
import Engine.Store.Path (runStore)
import Engine.Store.Projection (Projections (..))
import Engine.Store.Query (
    Bounds (..),
    Group,
    Report (..),
    SqlRefusal (..),
    Window (..),
    groupName,
 )
import Engine.Store.Refused (Refused (..))
import Engine.Store.Tsv (Result, terminalLines, terminalTsv, tsv)
import Engine.Store.Upcast (Upcasts, shipped)
import Facts.Gaps.Api (GapEvent (GapSame))
import Facts.Gaps.Data.Stored.Gap (gapSourceText, linkingType, parseGapText)
import Facts.Gaps.Logic.Report (Format, ReportedGap, ofRepo)
import Facts.Gaps.Logic.Similar (OpenRoot (..))
import Facts.Gaps.View.Report qualified as GapsReport
import Facts.Gaps.View.Table qualified as Gaps
import Facts.Usage.Data.Stored.Usage (
    CacheWrite (..),
    Sender (..),
    Source (..),
    UsageRow,
    cacheWriteTokens,
    effortText,
    inputTokens,
    reasoningTokens,
    requestIdText,
 )
import Facts.Usage.View.Row qualified as Usage
import Numeric.Natural (Natural)
import Run.Codec (
    Decoded (..),
    RetiredEvent (..),
    UnknownEvent (..),
    decodeRow,
    dumpLine,
    eventRow,
    runRow,
 )
import Run.Event (Envelope (..), Event (OfGap))
import Run.Lifecycle (StatusCase (ActiveCase), statusName)
import Shared.Effects.Environment (Environment, lookupEnv)
import Shared.Effects.Impl.Environment (runEnvironmentIO)
import Shared.Stored.Artifact (Blob, Sha256, digestText)
import Shared.Stored.Field qualified as Field
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (
    AgentId (..),
    EventId (..),
    EventRef (..),
    RunId,
    SessionId (..),
    SpanId (..),
    parseRunId,
    runIdText,
 )
import Shared.Stored.StepArtifact (Repo, Url (..), parseRepo)
import Shared.Stored.Words (timeText)

data Log :: Effect where
    Exists :: RunId -> Log m Bool
    -- | The run's first row the fold reads, decoded, without the write lock.
    FirstEvent :: RunId -> Log m (Maybe (Either Unread Envelope))
    -- | The run's rows raw, one JSON Lines line each, without the write lock.
    Rows :: RunId -> Log m [Text]
    -- | The run's log as the fold reads it, its rows up to this seq if one is given, without the write lock.
    ReadUntil :: RunId -> Maybe Natural -> Log m (Either Unread Logged)
    Locked :: RunId -> (Either Unread Logged -> (Appending, a)) -> Log m a
    LockedAt ::
        Beside ->
        RunId ->
        ([(RunId, Either Unread Logged)] -> Either Unread Logged -> (Appending, a)) ->
        Log m a
    -- | The blob stored under this key, if any: across runs, as content is stored once.
    ReadBlob :: Sha256 -> Log m (Maybe Blob)
    {- | These requests' counts, beside every run: a request already stored
    from the same source is kept as it is.
    -}
    AppendUsage :: NonEmpty UsageRow -> Log m ()
    -- | The store opened as its interpreter opens it, migrated: nothing read or written.
    Open :: Log m ()
    Children :: RunId -> Log m [RunId]
    Roots :: Log m [RunId]
    LastPosition :: Log m (Maybe Position)
    RootsMovedSince :: Position -> Log m [RunId]
    ActiveRoots :: Log m [RunId]
    InNotes :: FilePath -> Log m [RunId]
    ActiveAt :: FilePath -> Log m [RunId]
    LastAt :: FilePath -> Log m (Maybe RunId)
    PlaceOf :: RunId -> Log m (Maybe FilePath)
    LatestReviewOf :: Url -> Log m (Maybe RunId)
    OfSession :: SessionId -> Log m [RunId]
    {- | Each span of the run and its tokens: its requests' sums, else what
    its end reported, as a log from before the usage rows has it.
    -}
    SpanTotals :: RunId -> Log m (Map SpanId Usage)
    -- | Every open gap of every run, without the write lock.
    OpenGaps :: Log m [OpenRoot]
    {- | A fixed report over every run, as TSV. Only the real store answers
    it, as SQLite computes it (#552 s9): the in-memory double has no SQL.
    -}
    Report :: Report -> Window -> Log m Text
    -- | The gaps report's rows in this window. Only the real store answers it, as 'Report'.
    ReportedGaps :: Window -> Log m [ReportedGap]
    {- | The usage report as TSV: the tokens of the requests in these bounds,
    of this run's tree when one is named, summed by these groups. Only the
    real store answers it, as 'Report'.
    -}
    ReportUsage :: Bounds -> Maybe RunId -> [Group] -> Log m Text
    {- | The friction report ("App.Friction") as read at this time, over the
    window from the time given, else from its default. Only the real store
    answers it, as 'Report'.
    -}
    ReportFriction :: UTCTime -> Maybe UTCTime -> Log m Text
    {- | What agents decided without the user (@v_decisions@) in this window, as
    TSV. Only the real store answers it, as 'Report'.
    -}
    ReportDecisions :: Window -> Log m Text
    {- | The block of the same rows of this run's tree for its PR
    ("App.Decisions"). Only the real store answers it, as 'Report'.
    -}
    PrDecisions :: RunId -> Log m Text
    -- | One read-only SELECT's rows as TSV, or why it does not run. Only the real store answers it.
    Sql :: Text -> Log m (Either SqlRefusal Text)

type instance DispatchOf Log = Dynamic

{- | A run's log as the fold reads it: its events, without the rows of a
retired type, whose hook ids stay seen, and the count of every row, so the
next event takes seq @rows + 1@ after a retired row too.
-}
data Logged = Logged {events :: [Envelope], seen :: Set EventId, rows :: Natural}
    deriving stock (Eq, Show)

{- | What one decision appends: its events, and the blobs of the files they
register. A blob rides only with events: with none, nothing is written.
-}
data Appending = Appending {events :: [Envelope], blobs :: [Blob]}
    deriving stock (Eq, Show)

-- | What appends these events and no blob.
eventsOnly :: [Envelope] -> Appending
eventsOnly events = Appending events []

-- | A row this state cannot read, which refuses every append to its run.
data Unread = Unread {seq :: Int64, eventType :: Text, schemaVersion :: Int64}
    deriving stock (Eq, Show)

-- | Whether the run was started.
exists :: (Log :> es) => RunId -> Eff es Bool
exists = send . Exists

-- | The run's first event, or the row it cannot read, if it was started.
firstEvent :: (Log :> es) => RunId -> Eff es (Maybe (Either Unread Envelope))
firstEvent = send . FirstEvent

{- | The run's rows as they are stored, one line each in seq order, a row of
any type or version included: none for a run never started.
-}
rows :: (Log :> es) => RunId -> Eff es [Text]
rows = send . Rows

-- | The row this event is stored as, one line as 'rows' reads it back.
dumpedRow :: Envelope -> Text
dumpedRow = dumpLine . eventRow

{- | The run's log as the fold reads it, read in one statement without the
lock: its first @k@ rows when @k@ is given, so a row it cannot read after
them refuses nothing, as a store of only those rows holds none. None for a
run never started.
-}
readUntil ::
    (Log :> es) => RunId -> Maybe Natural -> Eff es (Either Unread Logged)
readUntil run = send . ReadUntil run

{- | The run's log, locked for one decision: @decide@ gets the log so far,
or the first row it cannot read, and returns the events to append. The lock lasts
until they are written. Events for a run never started that do not start it
throw.
-}
locked ::
    (Log :> es) =>
    RunId -> (Either Unread Logged -> ([Envelope], a)) -> Eff es a
locked run decide = appending run (first eventsOnly . decide)

-- | 'locked', where the decision appends blobs beside its events, in the same transaction.
appending ::
    (Log :> es) =>
    RunId -> (Either Unread Logged -> (Appending, a)) -> Eff es a
appending run = send . Locked run

{- | 'appending', @decide@ also given the log of each run 'Beside' names,
read under the same lock.
-}
appendingBeside ::
    (Log :> es) =>
    Beside ->
    RunId ->
    ([(RunId, Either Unread Logged)] -> Either Unread Logged -> (Appending, a)) ->
    Eff es a
appendingBeside beside run = send . LockedAt beside run

-- | The other runs a locked decision reads, under its lock.
data Beside
    = {- | Each run 'activeAt' this worktree: two decisions over one
      worktree never both find it free (ADR 0023).
      -}
      PlacedAt FilePath
    | {- | Each run a gap's link reads, whose gap is in the run named: each
      run holding a @gap_same@, then the runs their roots name and the run
      named ('linkedRoots'). So two links never both find no cycle.
      -}
      GapLinked RunId
    deriving stock (Eq, Show)

{- | The runs a 'GapLinked' read adds to these, the logs of every run
holding a @gap_same@: each run their links name, and this one, the
link's root's, once each and none of those given. A link a void undid
still names its run: one more read, never a wrong one.
-}
linkedRoots :: RunId -> [(RunId, Either Unread Logged)] -> [RunId]
linkedRoots root holding =
    filter (`Set.notMember` given) . nubOrd $
        root
            : [ named.run
              | (_, Right logged) <- holding
              , Envelope {event = OfGap (GapSame _ named)} <- logged.events
              ]
  where
    given = Set.fromList (map fst holding)

{- | The blob stored under this key, if any. A stored blob whose content
does not hash to its key throws: the store was edited, an outage.
-}
blob :: (Log :> es) => Sha256 -> Eff es (Maybe Blob)
blob = send . ReadBlob

-- | Stores these requests' counts; one already stored from the same source stays as it was.
appendUsage :: (Log :> es) => NonEmpty UsageRow -> Eff es ()
appendUsage = send . AppendUsage

{- | Opens the store and nothing more: the migrations due run, and its
projections are kept as the interpreter says.
-}
open :: (Log :> es) => Eff es ()
open = send Open

-- | The runs started as children of this one, oldest first.
children :: (Log :> es) => RunId -> Eff es [RunId]
children = send . Children

{- | The runs with no parent run, oldest first. One whose log this binary
cannot read is still listed, so a caller can name it rather than lose it.
-}
roots :: (Log :> es) => Eff es [RunId]
roots = send Roots

{- | The last event's position, of any run; none in an empty store. While it
stands still no run has moved: read it before the runs, so an event appended
during that read moves it. Usage rows do not.
-}
lastPosition :: (Log :> es) => Eff es (Maybe Position)
lastPosition = send LastPosition

{- | The 'roots' whose tree has an event after this position, oldest first: an
event of a run below moves its root too. One whose log this binary cannot read
is listed, as 'roots' does.
-}
rootsMovedSince :: (Log :> es) => Position -> Eff es [RunId]
rootsMovedSince = send . RootsMovedSince

{- | The 'roots' whose projection is still active, oldest first: a read of no
log. As with 'activeAt', a binary that wrote the run last says so. A run whose
log that binary could not read has no projection and is not listed.
-}
activeRoots :: (Log :> es) => Eff es [RunId]
activeRoots = send ActiveRoots

-- | The runs started in this notes dir, oldest first.
inNotes :: (Log :> es) => FilePath -> Eff es [RunId]
inNotes = send . InNotes

{- | The runs whose projection places them at this worktree's top, by
their start and last move, still active, oldest first. The projection is
the fold of the binary that last wrote the run: a run whose log no longer
replays may be listed.
-}
activeAt :: (Log :> es) => FilePath -> Eff es [RunId]
activeAt = send . ActiveAt

{- | Of the runs placed at this worktree's top, active or not, the one
placed there last: its start or its move here was appended last.
-}
lastAt :: (Log :> es) => FilePath -> Eff es (Maybe RunId)
lastAt = send . LastAt

{- | The worktree the run's projection places it at: none for a run the
store lacks or has no projection of.
The projection is the fold of the binary that last wrote the run, so a run
whose log this binary cannot read is still placed.
-}
placeOf :: (Log :> es) => RunId -> Eff es (Maybe FilePath)
placeOf = send . PlaceOf

{- | Of the review runs started on this PR, the one started last, as the
store's rowid orders them. The PR is compared as @state init --pr@ stored
it: 'Shared.Stored.StepArtifact.parsePrUrl' admits one spelling of each PR.
-}
latestReviewOf :: (Log :> es) => Url -> Eff es (Maybe RunId)
latestReviewOf = send . LatestReviewOf

{- | The runs this session started, or bound by @state init@, its subagents'
among them, oldest first. A session that only began in a run's worktree is
not of it. Read from the rows, so a run whose log this binary cannot read is
listed too.
-}
ofSession :: (Log :> es) => SessionId -> Eff es [RunId]
ofSession = send . OfSession

-- | Each span of the run and its tokens, as @v_spans@ derives them.
spanTotals :: (Log :> es) => RunId -> Eff es (Map SpanId Usage)
spanTotals = send . SpanTotals

{- | Every open gap of every run, as the projections hold it, in no order.
Each is a root, as a linked gap is not open ('Gaps.openStatuses'). A gap
logged after this read is not among them, so read it before the lock of a
command that logs one, and that gap is never its own match.
-}
openGaps :: (Log :> es) => Eff es [OpenRoot]
openGaps = send OpenGaps

{- | The open gap this row holds, or why the projection never writes it: a
bug, as the store was edited.
-}
openRootRead :: Report.StoredOpen -> Either String OpenRoot
openRootRead row =
    maybe
        (Left ("an open gap the projection never writes: " <> show row))
        Right
        ( OpenRoot
            <$> (EventRef <$> parseRunId row.runId <*> pure row.id)
            <*> parseByName gapSourceText row.source
            <*> traverse parseRepo row.repo
            <*> parseGapText row.text
        )

-- | The run and the repo this row names, or why no log holds it: a bug, never a run with no repo.
repoRead :: Report.StoredRepo -> Either String (RunId, Repo)
repoRead row =
    maybe
        (Left ("a run's repo no event writes: " <> show row))
        Right
        ((,) <$> parseRunId row.runId <*> parseRepo row.repo)

-- | A fixed report's rows in this window, as TSV with a header.
report :: (Log :> es) => Report -> Window -> Eff es Text
report kind = send . Report kind

-- | The gaps in this window, each with its cluster's root and status ("Facts.Gaps.Logic.Report").
reportedGaps :: (Log :> es) => Window -> Eff es [ReportedGap]
reportedGaps = send . ReportedGaps

-- | The gaps report of this window, of this repo's runs when one is named, in this format.
gapsReport :: (Log :> es) => Window -> Maybe Repo -> Format -> Eff es Text
gapsReport window repo format =
    GapsReport.printed format . maybe id ofRepo repo <$> reportedGaps window

-- | The usage report of the requests in these bounds, of this run's tree when named, summed by these groups.
usageReport :: (Log :> es) => Bounds -> Maybe RunId -> [Group] -> Eff es Text
usageReport bounds run = send . ReportUsage bounds run

-- | What slowed agents down, read at the first time, since the second or else 'Friction.windowStart''s default.
frictionReport :: (Log :> es) => UTCTime -> Maybe UTCTime -> Eff es Text
frictionReport now = send . ReportFriction now

-- | What agents decided without the user in this window, important first, as TSV with a header.
decisionsReport :: (Log :> es) => Window -> Eff es Text
decisionsReport = send . ReportDecisions

-- | The block for this run's PR of what its whole tree decided without the user.
decisionsBlock :: (Log :> es) => RunId -> Eff es Text
decisionsBlock = send . PrDecisions

-- | One read-only SELECT's rows as TSV with a header, or why it does not run.
sql :: (Log :> es) => Text -> Eff es (Either SqlRefusal Text)
sql = send . Sql

{- | The log in the run store the environment names ('runStore'), opened for
each operation at this durability, its stale projections handled as 'OnStale'
says, its rows read through the upcasts this kernel ships. A
file that is not this kernel's store is an 'OpenRefusal'. A busy store is
retried for up to 'patience'. A store error, such as a lock still held past
that, or no store at all, throws an 'IOException': an outage the shell tells.
-}
runLogIO ::
    (Environment :> es, Error OpenRefusal :> es, IOE :> es) =>
    OnStale -> Durability -> Eff (Log : es) a -> Eff es a
runLogIO = runLogWith shipped

{- | 'runLogIO' through these upcasts. The path is read at each operation, never
at the start: a command that never opens the store runs with no @HOME@.
-}
runLogWith ::
    (Environment :> es, Error OpenRefusal :> es, IOE :> es) =>
    Upcasts -> OnStale -> Durability -> Eff (Log : es) a -> Eff es a
runLogWith upcasts onStale durability = interpret $ \_ op -> do
    db <- storePath
    Impl.runLogIO db (projected upcasts) onStale durability (overRows upcasts op)

-- | The run store's file, from the environment as it is now.
storePath :: (Environment :> es) => Eff es FilePath
storePath =
    maybe (throwIO noStore) pure
        =<< (runStore <$> lookupEnv "XDG_STATE_HOME" <*> lookupEnv "HOME")
  where
    noStore = userError "no run store: neither XDG_STATE_HOME nor HOME is an absolute path"

{- | The listener's append. It writes no projection, so it leaves another
kernel's alone. A newer kernel's schema refuses it.
-}
appendedIO :: Durability -> NonEmpty UsageRow -> IO (Either OpenRefusal ())
appendedIO durability =
    runEff
        . runEnvironmentIO
        . runErrorNoCallStack
        . runLogIO LeaveStale durability
        . appendUsage

-- | Each operation as one of the store's, its rows read through these upcasts.
overRows :: (Store.Log :> es) => Upcasts -> Log m a -> Eff es a
overRows upcasts = \case
    Exists run -> send (Store.Exists (runIdText run))
    FirstEvent run -> firstOf upcasts <$> send (Store.Rows (runIdText run))
    Rows run -> map dumpLine <$> send (Store.Rows (runIdText run))
    ReadUntil run k -> loggedUntil upcasts k <$> send (Store.Rows (runIdText run))
    Locked run decide -> send (Store.Locked (runIdText run) (decision upcasts decide))
    LockedAt beside run decide ->
        send
            ( Store.LockedAt
                (besideOf beside)
                (runIdText run)
                (decision upcasts . decide . map logged)
            )
    ReadBlob key ->
        send (Store.ReadBlob (Field.encode Field.sha256 key)) >>= orThrow . blobRead key
    AppendUsage requests -> send (Store.Keep (fmap (Usage.usageInsert . usageRow) requests))
    Open -> send Store.Open
    Children run -> send (Store.Children (runIdText run)) >>= runIds
    Roots -> send Store.Roots >>= runIds
    LastPosition -> send Store.LastPosition
    RootsMovedSince position -> send (Store.RootsMovedSince position) >>= runIds
    ActiveRoots -> send (Store.RootsAt active) >>= runIds
    InNotes notes -> send (Store.InNotes (Text.pack notes)) >>= runIds
    ActiveAt worktree -> send (Store.PlacedAt active (worktreeAt worktree)) >>= runIds
    LastAt worktree -> send (Store.LastAt (worktreeAt worktree)) >>= traverse runIdIn
    PlaceOf run -> fmap pathOf <$> send (Store.PlaceOf (runIdText run))
    LatestReviewOf (Url pr) ->
        send (Store.LastStartedWith (Store.StartedKey "review_pr") pr)
            >>= traverse runIdIn
    OfSession (SessionId session) -> send (Store.OfSession session) >>= runIds
    SpanTotals run ->
        Map.fromList . map totalsOf
            <$> send (Store.Reading (Report.spanTotals (runIdText run)))
    OpenGaps ->
        send (Store.Reading (Report.openGaps Gaps.openStatuses))
            >>= orThrow . traverse openRootRead
    Report kind window ->
        send
            ( Store.Reading
                (\ro -> tsv <$> reportOf kind ro (filterOf window.since window.run))
            )
    ReportedGaps window ->
        send (Store.Reading (\ro -> Report.gaps ro (filterOf window.since window.run)))
            >>= gapsShown
    ReportFriction now since -> do
        let start = Friction.windowStart now since
        (hookOnly, groups, stored) <-
            send
                ( Store.Reading
                    ( \ro ->
                        (,,)
                            <$> Report.hookOnly
                                ro
                                (timeText start)
                                (timeText (addUTCTime (-settling) now))
                            <*> Report.signalGroups ro (timeText start)
                            <*> Report.gaps ro (filterOf (Just start) Nothing)
                    )
                )
        Friction.friction start hookOnly groups <$> gapsShown stored
    ReportUsage bounds run groups ->
        send (Store.Reading (fmap tsv . usageOf bounds run groups))
    ReportDecisions window ->
        send
            ( Store.Reading
                (\ro -> terminalTsv <$> Report.decisions ro (filterOf window.since window.run))
            )
    PrDecisions run -> do
        (repos, lines') <-
            send
                ( Store.Reading
                    ( \ro ->
                        (,)
                            <$> Report.treeRepos ro (runIdText run)
                            <*> Report.decided ro (runIdText run)
                    )
                )
        named <- orThrow (traverse repoRead repos)
        pure (Decisions.block run (Map.fromList named) lines')
    Sql text -> send (Store.Reading (\ro -> bimap sqlRefusal tsv <$> ro.select text []))
  where
    orThrow = either (throwIO . userError) pure
    gapsShown =
        orThrow . first (("a report's gaps: " <>) . Text.unpack) . GapsReport.reported
    logged (raw, stored) = (idIn raw, loggedOf upcasts stored)
    worktreeAt = Store.Worktree . Text.pack
    pathOf (Store.Worktree worktree) = Text.unpack worktree
    besideOf = \case
        PlacedAt worktree -> Store.InWorktree active (worktreeAt worktree)
        GapLinked root -> Store.Holding linkingType (map runIdText . linkedRoots root . map logged)

-- | An active run's status, as the projection spells it.
active :: Store.RunStatus
active = Store.RunStatus (statusName ActiveCase)

reportOf :: (Monad n) => Report -> Store.Reader n -> Report.Filter -> n Result
reportOf = \case
    RunsReport -> Report.runs Gaps.openStatuses
    StepsReport -> Report.steps
    SignalsReport -> Report.signals
    FeedbackReport -> Report.feedback
    WaitsReport -> Report.waits

usageOf ::
    (Monad n) => Bounds -> Maybe RunId -> [Group] -> Store.Reader n -> n Result
usageOf bounds run groups ro =
    Report.usage
        (map groupName groups)
        ro
        (filterOf bounds.since run)
        (timeText <$> bounds.until)

filterOf :: Maybe UTCTime -> Maybe RunId -> Report.Filter
filterOf since run =
    Report.Filter
        { since = timeText <$> since
        , run = runIdText <$> run
        }

{- | How long the listener may take to store a request: one a hook stored
later than this before now is no loss yet.
-}
settling :: NominalDiffTime
settling = 600

sqlRefusal :: Refused -> SqlRefusal
sqlRefusal = \case
    NotReadOnly -> SqlNotReadOnly
    NotOneStatement -> SqlNotOneStatement
    Failed why -> SqlError why

{- | The projections the store keeps, a run's rows in them folded from its
rows read through these upcasts: none for a run with a row it cannot read
(#552 s9, D15), whose raw rows @state dump@ still prints.
-}
projected :: Upcasts -> Projections
projected upcasts =
    Projections
        { projections = Registry.projections
        , views = Registry.views
        , refold =
            either (const []) (maybe [] Registry.rows . nonEmpty . (.events))
                . loggedOf upcasts
        , kept = [(Usage.table, Usage.triggers)]
        }

{- | The first of a run's rows the fold reads, decoded: a retired row is
skipped, as the fold skips it.
-}
firstOf :: Upcasts -> [EventRow] -> Maybe (Either Unread Envelope)
firstOf upcasts =
    listToMaybe . mapMaybe (\row -> readable row (decodeRow upcasts row))
  where
    readable row = \case
        Known e -> Just (Right e)
        Retired _ -> Nothing
        Unknown u -> Just (Left (unread row u))

-- | The row this state cannot read, named by its seq and type.
unread :: EventRow -> UnknownEvent -> Unread
unread row u =
    Unread {seq = row.seq, eventType = u.eventType, schemaVersion = u.schemaVersion}

{- | A domain decision over a run's rows: it gets the log, or the first row
that does not read, and its events become the write.
-}
decision ::
    Upcasts ->
    (Either Unread Logged -> (Appending, a)) ->
    [EventRow] ->
    (Maybe Batch, a)
decision upcasts decide logged =
    first batchOf (decide (loggedOf upcasts logged))
  where
    batchOf new =
        (\events -> Batch (writeOf events) (map blobRow new.blobs))
            <$> nonEmpty new.events

{- | The blob of the row stored under this key, or why the row is none: its
content does not hash to its key.
-}
blobRead :: Sha256 -> Maybe BlobRow -> Either String (Maybe Blob)
blobRead key = traverse (maybe (Left edited) Right . blobOf)
  where
    edited =
        "the blob stored under "
            <> Text.unpack (digestText key)
            <> " does not hash to its key: the store was edited"

{- | A request's counts as a @usage@ row, its totals derived from their parts.
It lives here, not beside "Run.Codec": the domain type is the protocol's,
a layer above the rows and what maps the domain to them.
-}
usageRow :: UsageRow -> Usage.UsageRow
usageRow row =
    Usage.UsageRow
        { source = sourceName
        , requestId = requestIdText row.requestId
        , sessionId = Field.encode Field.session row.session
        , agentId = (.agentIdText) <$> agent
        , parentAgentId = (.agentIdText) <$> parent
        , time = Field.encode Field.time row.time
        , model = modelText
        , effort = effortText <$> effort
        , inputTokens = int64 (inputTokens row)
        , cacheReadInputTokens = int64 row.cacheRead
        , cacheWriteInputTokens = int64 (cacheWriteTokens row.cacheWrite)
        , cacheWrite5mInputTokens = int64 <$> fiveMinutes
        , cacheWrite1hInputTokens = int64 <$> oneHour
        , outputTokens = int64 row.output
        , reasoningOutputTokens = int64 <$> reasoningTokens row
        }
  where
    ModelId modelText = row.model
    (agent, parent) = case row.agent of
        Lead -> (Nothing, Nothing)
        Subagent own spawner -> (Just own, spawner)
    (sourceName, effort) = case row.source of
        Otel e -> ("otel", e)
        Hook e _ -> ("hook", e)
        Plugin _ -> ("plugin", Nothing)
    (fiveMinutes, oneHour) = case row.cacheWrite of
        Unsplit _ -> (Nothing, Nothing)
        Split {fiveMinutes = m5, oneHour = h1} -> (Just m5, Just h1)
    -- Never wraps: 'parseUsageRow' refuses a count past a SQLite INTEGER.
    int64 :: Natural -> Int64
    int64 = fromIntegral

-- | The log of a run's rows up to this seq if one is given: cut before any row is read.
loggedUntil :: Upcasts -> Maybe Natural -> [EventRow] -> Either Unread Logged
loggedUntil upcasts k =
    loggedOf upcasts
        . maybe id (\n -> takeWhile ((<= toInteger n) . toInteger . (.seq))) k

loggedOf :: Upcasts -> [EventRow] -> Either Unread Logged
loggedOf upcasts logged = do
    traverse_ Left [unread row u | (row, Unknown u) <- decoded]
    pure
        Logged
            { events = [e | (_, Known e) <- decoded]
            , seen =
                Set.fromList
                    [Hashed d | (_, Retired RetiredEvent {digest = Just d}) <- decoded]
            , rows = genericLength logged
            }
  where
    decoded = [(row, decodeRow upcasts row) | row <- logged]

-- | The rows of these events: with the run's @runs@ row when they start it.
writeOf :: NonEmpty Envelope -> Write
writeOf new@(head1 :| _) = case runRow head1 of
    Just run -> Start run (fmap eventRow new)
    Nothing -> Append (fmap eventRow new)

runIds :: [Text] -> Eff es [RunId]
runIds = traverse runIdIn

totalsOf :: Report.StoredTotals -> (SpanId, Usage)
totalsOf row =
    ( SpanId row.spanId
    , Usage row.input row.output row.cacheRead row.cacheWrite row.contextPeak
    )

runIdIn :: Text -> Eff es RunId
runIdIn raw = maybe (throwIO (unparsed raw)) pure (parseRunId raw)

-- | The id of a run read under the lock, where a decision is pure: thrown as it is forced.
idIn :: Text -> RunId
idIn raw = fromMaybe (throw (unparsed raw)) (parseRunId raw)

unparsed :: Text -> IOException
unparsed raw =
    userError ("the store holds a run id that does not parse: " <> Text.unpack raw)
