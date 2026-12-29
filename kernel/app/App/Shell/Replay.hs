-- | Runs read back from the store: the log replayed, the run of a worktree, and a log that does not read.
module App.Shell.Replay (
    standingRun,
    startedAs,
    isFleet,
    memberOf,
    lineageOf,
    replayedRun,
    wholeLog,
    logUntil,
    withinLog,
    withOwnRun,
    ownRunOf,
    startSessions,
    itemSessions,
    firstEventsOf,
    noSuchRun,
    noSuchRunAnd,
    heldIn,
    runAt,
    runHere,
    liveAt,
    heldAt,
    logsOf,
    replayed,
    replayedLeniently,
    placedStates,
    worktreeOf,
    unreadRefusal,
    unreadText,
    parentLog,
) where

import App.Command (explain, notStarted)
import App.Effects.Log (Log)
import App.Effects.Log qualified as Log
import App.Shell.Here (toplevelAt, worktreeHere)
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Either (fromRight)
import Data.Foldable (toList, traverse_)
import Data.Functor ((<&>))
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Effectful (Eff, (:>))
import Engine.Graph.Graph (Node (..), OpenGraph (..))
import Engine.Run.Stored.Event (AgentLaunch (..), Start (..))
import Facts.Roadmap.Api qualified as Roadmap
import Processes.Chief.Api (Lineage (..), Member (..))
import Processes.Chief.Api qualified as ChiefStart
import Processes.Chief.Effects.Sessions (
    SessionState (..),
    Sessions,
    sessionState,
 )
import Processes.Handover.Api (Cursor, LogPoint (..), resumeCommand)
import Processes.RoadmapCommands.Api qualified as Roadmap (StartSession (..))
import Run.Caller qualified as Caller
import Run.Event (Envelope (..), placeOf)
import Run.Fold (replay)
import Run.Fold qualified as Fold
import Run.Lifecycle qualified as Lifecycle
import Run.Place qualified as Place
import Run.Role (graphOf)
import Run.State (RunState (..))
import Run.State qualified as State
import Run.Strictness (strictness)
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.Git (Git)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.FlowName (LedFlow (Fleet))
import Shared.Stored.Fuel (unrecorded)
import Shared.Stored.Id (RunId, SessionId (..), runIdText)
import Shared.Stored.StepArtifact (RunFlow (..), runFlowName)
import Shared.Stored.Words (tshow)

{- | The top of the worktree the store places the run at ('Log.placeOf'),
while it stands: git finds none there once it is removed, its run done.
-}
standingRun ::
    (Git :> es, Log :> es, RoFileSystem :> es) => RunId -> Eff es (Maybe FilePath)
standingRun run =
    Log.placeOf run >>= \case
        Nothing -> pure Nothing
        Just top -> (top <$) <$> toplevelAt top

-- | How the run started, by its log's first line: none for a run the store lacks, or whose first line this state cannot read or is no start.
startedAs :: (Log :> es) => RunId -> Eff es (Maybe Start)
startedAs run =
    Log.firstEvent run <&> \case
        Just (Right first) -> Fold.runStart first.event
        Just (Left _) -> Nothing
        Nothing -> Nothing

-- | Whether the run was started as a fleet run.
isFleet :: (Log :> es) => RunId -> Eff es Bool
isFleet run = any ((== Leads Fleet) . (.flow)) <$> startedAs run

{- | The run and every run below it. One whose log does not read or replay is
'Unread', never left out, and the runs below it are not looked for.
-}
memberOf :: (Log :> es) => RunId -> Eff es Member
memberOf run = either (const (Unread run)) Read <$> lineageOf run

-- | The run and every run below it, or why its own log does not read or replay.
lineageOf :: (Log :> es) => RunId -> Eff es (Either Failure Lineage)
lineageOf run = runExceptT $ do
    logged <- ExceptT (wholeLog run)
    (_, state) <- except (replayed run logged)
    lift $ Lineage logged state <$> (traverse memberOf =<< Log.children run)

-- | The run's log replayed, read without the lock.
replayedRun :: (Log :> es) => RunId -> Eff es (Either Failure RunState)
replayedRun run = (>>= fmap snd . replayed run) <$> wholeLog run

{- | What is known of the session of each start of the roadmap, for
'Roadmap.endedStarts'. Only one that opened no run is asked whether it lives.
-}
startSessions ::
    (Log :> es, Sessions :> es) =>
    Roadmap.Roadmap -> Eff es (Map SessionId Roadmap.StartSession)
startSessions roadmap = sequenceA (Map.fromSet known sessions)
  where
    sessions =
        Set.fromList (foldMap (itemSessions roadmap . (.id)) (Roadmap.items roadmap))
    known session =
        ownRunOf session >>= \case
            Caller.OwnRun run ->
                fromRight Roadmap.OwnRunGoesOn . (overOrOn run =<<) <$> wholeLog run
            Caller.OwnRunUnread -> pure Roadmap.OwnRunGoesOn
            Caller.NoOwnRun -> unopened <$> sessionState session
    overOrOn run logged =
        replayed run logged <&> \(_, state) ->
            if State.over state
                then Roadmap.OwnRunOver (NonEmpty.last logged).ts
                else Roadmap.OwnRunGoesOn
    unopened = \case
        Dead -> Roadmap.NoRunAndDead
        Idle -> Roadmap.NoRunMaybeAlive
        AtWork _ -> Roadmap.NoRunMaybeAlive
        CannotTell _ -> Roadmap.NoRunMaybeAlive

-- | The session of each start of this item, while it is not merged.
itemSessions :: Roadmap.Roadmap -> Roadmap.ItemId -> [SessionId]
itemSessions roadmap item =
    [ start.session
    | Roadmap.Unmerged underway <- [Roadmap.progressOf roadmap item]
    , start <- Roadmap.allStarts underway.starts
    ]

-- | The run's whole log, read without the lock: one that does not read, or holds nothing, refuses.
wholeLog :: (Log :> es) => RunId -> Eff es (Either Failure (NonEmpty Envelope))
wholeLog run =
    fmap snd <$> logUntil (noSuchRun run) (resumeCommand (Just run)) run Nothing

{- | The run's lines up to this one, else all, and the last one's number, read
in one statement without the lock. It is cut before any line is read: a line
this state cannot read refuses only when the cut keeps it. The command prints
at a cursor what the lines are read for: a line past the last is refused with it.
A run with no lines is refused as given.
-}
logUntil ::
    (Log :> es) =>
    Failure ->
    (Maybe Cursor -> Text) ->
    RunId ->
    Maybe LogPoint ->
    Eff es (Either Failure (LogPoint, NonEmpty Envelope))
logUntil absent command run point =
    Log.readUntil run ((.seq) <$> point) <&> \stored' -> do
        stored <- Bifunctor.first (unreadRefusal run) stored'
        logged <- maybe (Left absent) Right (nonEmpty stored.events)
        let end = LogPoint stored.rows
        withinLog command run end point
        pure (end, logged)

-- | That the log, which ends at the first point, holds the second.
withinLog ::
    (Maybe Cursor -> Text) ->
    RunId ->
    LogPoint ->
    Maybe LogPoint ->
    Either Failure ()
withinLog command run end =
    traverse_ (Left . pastLogEnd command run end) . Monad.mfilter (> end)

pastLogEnd :: (Maybe Cursor -> Text) -> RunId -> LogPoint -> LogPoint -> Failure
pastLogEnd command run end point =
    Failure
        BadInput
        ("run " <> runIdText run <> " has no line " <> tshow point.seq)
        ("its log ends at line " <> tshow end.seq)
        (pure (command Nothing))

withOwnRun :: (Log :> es) => AgentLaunch -> Eff es ChiefStart.Launched
withOwnRun launch = ChiefStart.Launched launch <$> ownRunOf launch.session

-- | The run this launched session started for itself, as its log tells.
ownRunOf :: (Log :> es) => SessionId -> Eff es Caller.OwnRun
ownRunOf session = Caller.ownRun session <$> firstEventsOf session

-- | The first event of each run the session started or bound, oldest first, as 'Caller.ownRun' takes them.
firstEventsOf ::
    (Log :> es) => SessionId -> Eff es [Either Log.Unread Envelope]
firstEventsOf session =
    catMaybes <$> (traverse Log.firstEvent =<< Log.ofSession session)

noSuchRun :: RunId -> Failure
noSuchRun = noSuchRunAnd ""

-- | The refusal of a run the store lacks, its reason ending in this.
noSuchRunAnd :: Text -> RunId -> Failure
noSuchRunAnd more run =
    Failure
        BadInput
        ("run " <> runIdText run)
        ("no such run in the run store" <> more)
        (pure "state show")

{- | The live runs among these logs, with their notes: one that does not read
or replay holds no worktree, as a dead run must never block one.
-}
heldIn :: [(RunId, Either Log.Unread Log.Logged)] -> [Place.Held]
heldIn logs =
    [ Place.Held state.run state.start.notes
    | (state, Lifecycle.RunActive, _) <- placedStates logs
    ]

{- | The run here: the live run the store places at this worktree's top,
else the run it placed there last, which ended.
-}
runAt :: (Log :> es) => FilePath -> Eff es (Maybe RunId)
runAt top = liveAt top >>= maybe (Log.lastAt top) (pure . Just)

-- | The run of the worktree here ('runAt'): none in no worktree.
runHere :: (Git :> es, Log :> es) => Eff es (Maybe RunId)
runHere = worktreeHere >>= either (const (pure Nothing)) runAt

-- | The live run the store places at this worktree's top ('heldIn'), read without the lock.
liveAt :: (Log :> es) => FilePath -> Eff es (Maybe RunId)
liveAt top = fmap (.run) . listToMaybe <$> heldAt top

-- | The live runs the store places at this worktree's top, read without the lock.
heldAt :: (Log :> es) => FilePath -> Eff es [Place.Held]
heldAt top = heldIn <$> (logsOf =<< Log.activeAt top)

-- | Each run's log, read without the lock.
logsOf ::
    (Log :> es) => [RunId] -> Eff es [(RunId, Either Log.Unread Log.Logged)]
logsOf = traverse (\run -> (run,) <$> Log.readUntil run Nothing)

{- | A log replayed under the flow its first line starts, with the graph
that replays it, which its appends then walk: the flow's current graph. A log
it refuses tells why.
-}
replayed :: RunId -> NonEmpty Envelope -> Either Failure (OpenGraph, RunState)
replayed = replayedBy replay

{- | 'replayed', each line the flow's graph has no edge for dropped
('Fold.replayLenient'): only a line that needs no edge, as a gap's status or
source does, may be appended to the run it reaches.
-}
replayedLeniently ::
    RunId -> NonEmpty Envelope -> Either Failure (OpenGraph, RunState)
replayedLeniently = replayedBy Fold.replayLenient

replayedBy ::
    (OpenGraph -> NonEmpty Envelope -> Either State.Refusal RunState) ->
    RunId ->
    NonEmpty Envelope ->
    Either Failure (OpenGraph, RunState)
replayedBy replaying run logged@(first :| _) = do
    start <-
        maybe (Left (unreplayed run notStarted)) Right (Fold.runStart first.event)
    let current = graphOf (runFlowName start.flow)
        -- Any Fuel: only what and why are read.
        told = explain current (strictness start) unrecorded Out
    state <- Bifunctor.first (unreplayed run . told) (replaying current logged)
    Right (current, state)

-- | Each run's state, standing and the worktree its log places it at; one that does not read or replay is none.
placedStates ::
    [(RunId, Either Log.Unread Log.Logged)] ->
    [(RunState, Lifecycle.Standing, AbsPath)]
placedStates logs =
    [ (state, State.standingOf state, worktreeOf state.start (first :| rest))
    | (run, Right Log.Logged {events = first : rest}) <- logs
    , Right (_, state) <- [replayed run (first :| rest)]
    ]

-- | The worktree the run's log last names: the last it moved to, else its start's.
worktreeOf :: (Foldable t) => Start -> t Envelope -> AbsPath
worktreeOf start logged = fst (placeOf start logged)

{- | A run holding a row this state cannot read: every append to it is refused.
A newer state reads what a newer state wrote, but none reads a dropped version.
-}
unreadRefusal :: RunId -> Log.Unread -> Failure
unreadRefusal run unread =
    Failure
        BadInput
        ("run " <> runIdText run <> " has an event this state cannot read")
        (unreadText unread)
        (pure fix)
  where
    fix = case Log.droppedFor unread of
        Nothing -> "upgrade state"
        Just _ -> "state dump " <> runIdText run

unreadText :: Log.Unread -> Text
unreadText unread =
    "seq "
        <> tshow unread.seq
        <> ", type "
        <> unread.eventType
        <> " (schema_version "
        <> tshow unread.schemaVersion
        <> ")"
        <> foldMap (", dropped: " <>) (Log.droppedFor unread)

-- | A log whose events read but the flow refuses: written by another kernel, or edited by hand.
unreplayed :: RunId -> Failure -> Failure
unreplayed run refusal =
    Failure
        BadInput
        ("run " <> runIdText run <> " does not replay")
        (refusal.what <> " - " <> refusal.why)
        ( pure
            ( "state dump "
                <> runIdText run
                <> " prints its events; state init --notes <a new dir> starts afresh"
            )
        )

-- | The log of the run that started a review, read without the lock: none with no parent.
parentLog :: (Log :> es) => Maybe RunId -> Eff es (Either Failure [Envelope])
parentLog = \case
    Nothing -> pure (Right [])
    Just parent -> fmap toList <$> wholeLog parent
