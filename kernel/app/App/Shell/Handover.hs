-- | A run handed over to a fresh agent, the relay that starts it, and the waits of @state wake@.
module App.Shell.Handover (
    handOver,
    relaySuccessor,
    SuccessorFolder (..),
    successorFolder,
    relayEnded,
    relayAwait,
    wake,
    awaitResumes,
) where

import App.Command (NextFormat (..), WakeStep (..))
import App.Effects.Log (Appending (..), eventsOnly)
import App.Next (deliver)
import App.Next qualified as Advice
import App.Resume (missingOf)
import App.Resume qualified as Resume
import App.Shell.Artifacts (
    Reread (..),
    artifactsWritten,
    recordedWithBlobs,
    rereadable,
    resnapshotted,
 )
import App.Shell.Commit (
    Loaded (..),
    LockedRun (..),
    Output (..),
    Plan (..),
    Stamp (..),
    Written (..),
    commit,
    keptEvents,
    keptLines,
    loggedAll,
    loggedOnRun,
    nextLine,
    printed,
    record,
    recordedLines,
 )
import App.Shell.Here (
    commonDirAt,
    isWorktree,
    launchFolder,
    relayLauncher,
    toplevelAt,
    userHome,
    whyNotAdded,
    worktreeAdded,
 )
import App.Shell.OnRun (
    Ran (..),
    appendingOn,
    onLog,
    onRun,
    onRunLog,
    orNoRun,
    orNoSuchRun,
 )
import App.Shell.Program (Shell, Told (..), saying)
import App.Shell.Reading (
    Beside (..),
    awaitFor,
    awaitPoll,
    besideHere,
    incomplete,
    packetInput,
    resumedRun,
 )
import App.Shell.Replay (worktreeOf)
import App.Shell.Settled (relayEnding)
import App.Shell.Takeover (afterPages, nextStep)
import Control.Exception (IOException)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Either (fromRight)
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.List (partition, sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (utctDay), addUTCTime, diffUTCTime)
import Data.Traversable (for)
import Effectful (Eff, (:>))
import Effectful.Exception (try)
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (Child (..))
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Parent (..),
    Principal (..),
 )
import Engine.Run.Stored.Span qualified as Event (
    AgentGone (..),
    HandoverReason (..),
 )
import Facts.Notes.Api (artifactLine, tiersFor)
import Facts.Review.Api (ReviewEvent (..), ReviewerMove (..))
import Facts.Workgraph.Api (WorkgraphEvent (..), recordGone)
import Facts.Workgraph.Api qualified as Task
import Numeric.Natural (Natural)
import Processes.Handbacks.Api (failedPipe)
import Processes.Handbacks.Api qualified as Handback
import Processes.Handover.Api (
    GoneUp (..),
    Handover (..),
    ItemRef (..),
    LastCommand (..),
    LaunchSite (..),
    Leaving (..),
    LeavingRow (..),
    LogPoint (..),
    Note (..),
    Review (..),
    SelfResume (..),
    Successor (..),
    costText,
    drainPace,
    itemName,
    itemSeq,
    leavingList,
    relayOutcome,
    relayPoll,
    resumePages,
    shortName,
    stillAtWork,
 )
import Processes.Handover.Api qualified as Relay
import Processes.Hooks.Api (drainOf, loggedAlready)
import Processes.Hooks.Api qualified as Hook
import Processes.Hooks.Api qualified as Observation
import Run.Commands (failedHandback, resumeInit)
import Run.Event (Envelope (..), Event (..), Source (..))
import Run.Fold qualified as Fold
import Run.Lifecycle qualified as Lifecycle
import Run.Place qualified as Place
import Run.Stall (stallAfter)
import Run.State (RunState (..))
import Run.State qualified as State
import Run.Strictness (strictness)
import Run.Table (Steps)
import Run.Title (titleCommand)
import Run.Wake qualified as Wake
import Shared.Console (Failure (..))
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Stored.Artifact (
    AbsPath,
    FileArtifact (..),
    absPath,
    absPathText,
    fileKindText,
    pathText,
    uriText,
    urlKindText,
 )
import Shared.Stored.Id (RunId, SpanId (..), numberedText, runIdText)
import Shared.Stored.StepArtifact (mainBranch, runFlowName, trackingBranch)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (OneLine, flattened)
import Shared.Stored.Tier (Tier (..))
import Shared.Stored.Words (tshow)

{- | @state handover@: the worktree's run handed over to a fresh agent. Each
registered file whose bytes changed is registered again first, in the same
append; one gone or unreadable is skipped and named, and never refuses the
handover (R7). A packet that lacks what a fresh agent needs ('missingOf') is
refused first, one fix line per item. A context handover not yet reviewed
only prints what can move ('leavingOf') and logs nothing, exit 0.
-}
handOver ::
    (Shell es) => Steps -> Handover -> Review -> Eff es (Either Failure Text)
handOver steps handover review = runExceptT $ do
    reads' <- lift (HandoverReads <$> rereadable <*> besideHere <*> relayLauncher)
    (text, gone) <-
        ExceptT . fmap orNoRun . appendingOn $ \stamp run ->
            goneAlong run handover.reason $
                handoverSettled steps reads' handover review (LockedRun stamp run)
    lift ((text <>) <$> maybe (pure "") goneUp gone)

-- | What a handover reads before the lock.
data HandoverReads = HandoverReads
    { again :: Reread
    , beside :: (Beside, [Text])
    -- ^ What the packet reads beside the log, to size its core, and the log's rows.
    , launcher :: Maybe Text
    }

{- | The handover as the locked run takes it, or why it does not. A refusal of
its own logs no Refused event: the check guards no edge of the run's flow, so
the log has nothing to warn of, and the agent reruns once it is fixed.
-}
handoverSettled ::
    Steps ->
    HandoverReads ->
    Handover ->
    Review ->
    LockedRun ->
    (Appending, Either Failure Output)
handoverSettled steps reads' handover review (LockedRun stamp run) =
    case nonEmpty (missingOf run.state run.logged) of
        Just missing -> refusing (incomplete missing)
        Nothing -> case handover.reason of
            Event.Context -> byContext
            Event.User -> accepted
            Event.Crash -> accepted
  where
    refusing failure = (eventsOnly [], Left failure)
    accepted = recordedWithBlobs reads'.again [] stamp run (Right plan)
    byContext = case drain of
        Relay.Busy agents
            -- A fresh session would lose the agents at work: the run drains first (#649).
            | Relay.draining (keptEvents run) ->
                refusing (drainsWhileAtWork pace run.state agents)
            -- Called before the warn limit: a lead whose drain would hold it leads
            -- on; one that paces its own may hand over at any size, so it waits.
            | otherwise -> refusing $ case pace of
                Relay.HoldsNewWork -> leadsWhileAtWork agents
                Relay.LeadPaces -> drainsWhileAtWork pace run.state agents
        Relay.Drained -> case review of
            Reviewed -> accepted
            Unreviewed typed -> case commit stamp run (map (Cli,) plan.events) of
                Right _ -> (eventsOnly [], Right (listed typed))
                -- A handover the fold refuses is refused as the accept does, logged.
                Left _ -> accepted
    listed = printed . Text.unlines . leavingList . leavingOf asItStands
    asItStands = uncurry packetInput reads'.beside run.state run.logged
    drain = drainOf steps run.state
    pace = drainPace run.state.start.flow
    plan =
        resnapshotted
            stamp
            reads'.again
            run
            (handoverPlan reads'.launcher run drain handover)

{- | The handover's own events, a finished drain's end first: it finished only
once no agent is at work, whatever the reason.
-}
handoverPlan :: Maybe Text -> Loaded -> Relay.Drain -> Handover -> Plan
handoverPlan launcher run drain handover =
    Plan
        (drained <> [HandedOver handover])
        (\after -> printed . handoverTold launcher run handover.reason after)
  where
    drained =
        [ SelfResumed DrainFinished
        | Relay.draining (keptEvents run)
        , Relay.Drained <- [drain]
        ]

-- | What a handover prints: the files it registered, its own line and what to run next.
handoverTold ::
    Maybe Text -> Loaded -> Event.HandoverReason -> RunState -> [Written] -> Text
handoverTold launcher run reason after written =
    foldMap (uncurry (artifactLine run.state.run)) (artifactsWritten written)
        <> foldMap
            (\w -> "handover " <> numberedText run.state.run w.envelope.seq <> "\n")
            [w | w <- written, HandedOver _ <- [w.envelope.event]]
        <> handedOverAdvice after.run after.start ending' reason
  where
    ending' =
        relayEnding
            launcher
            after
            (worktreeOf run.state.start run.logged)
            (keptEvents run <> map (.envelope.event) written)

{- | A handover's output, and the parent it tells the run's agent is gone:
only a tasked child's parent counts its agent at work, and no child's
handover starts a successor, so its parent resumes it whatever the reason.
-}
goneAlong ::
    Loaded ->
    Event.HandoverReason ->
    (Appending, Either Failure Output) ->
    (Appending, Either Failure (Text, Maybe GoneUp))
goneAlong run reason (new, result) =
    (new, (\out -> (out.text, goneUpOf =<< handoverSeq)) <$> result)
  where
    handoverSeq = listToMaybe [e.seq | e <- new.events, HandedOver _ <- [e.event]]
    goneUpOf at = case run.state.start.principal of
        ByRole parent _ _ -> case parent.link of
            InFan (Tasked _) -> Just (GoneUp parent.run run.state.run at reason)
            InFan Untasked -> Nothing
            Direct -> Nothing
        ByUser _ -> Nothing
        ByCaller _ -> Nothing

{- | The child's agent gone, appended to its parent's log under the parent's
lock by an id hashed from the child's run and its handover's line: the same
handover is appended once. A refusal or an outage does not fail the
handover; the child prints the lead's fix, as nothing in the parent would
notice the agent gone.
-}
goneUp :: (Shell es) => GoneUp -> Eff es Text
goneUp up =
    try (onLog append up.parent) <&> \case
        Right (Right ()) -> handback
        Right (Left failure) -> handback <> told (failure.what <> " - " <> failure.why)
        Left (e :: IOException) -> handback <> told (tshow e)
  where
    handback =
        "hand back these lines as written: your parent resumes the task with a fresh agent\n"
            <> Handback.handoverHandback up.child up.reason
    source = Hook.goneSource up.child up.at
    append stamp run
        | loggedAlready run.logged [source] = ([], Right ())
        | otherwise = case record stamp run [source] (Right (Plan [gone] mempty)) of
            -- The child tells its refusal; the parent's log does not keep it.
            (_, Left failure) -> ([], Left failure)
            (written, Right _) -> (written, Right ())
    gone = OfWorkgraph (Gone up.child (Event.HandoverBy up.reason))
    told why =
        "parent: "
            <> why
            <> "\nfix: hand back the lines above, with this line for your lead to run: "
            <> recordGone up.child
            <> "\n"

{- | What the agent may move before it hands over ('leavingList'), numbered by
the log as it stands: a file changed on disk keeps the line its snapshot has, so
'retier' takes every number shown. A row is an item that may take a tier other
than its own ('tiersFor'); the archive is a count, its digests in it.
-}
leavingOf :: Resume.Input -> Text -> Leaving
leavingOf input typed =
    Leaving
        { run = input.state.run
        , coreTokens = Resume.coreSize input
        , corePages =
            length . resumePages input.state.run (LogPoint (NonEmpty.last input.logged).seq) $
                Resume.coreSections input
        , rows = map row (sortOn (itemSeq . (.ref)) shown)
        , archived = length archive + length (foldMap (.digests) archive)
        , titleCommand
        , lastCommand =
            LastCommand {typed, withSlots = Relay.handoverCommand <> " --reviewed"}
        }
  where
    (archive, shown) = partition ((== Archive) . (.tier)) (filter moves (Resume.indexOf input))
    moves item =
        any
            (any (/= item.tier) . tiersFor)
            (State.movableAt input.state (itemSeq item.ref))
    row item =
        LeavingRow
            { seq = itemSeq item.ref
            , tier = item.tier
            , name = leavingName item.ref
            , cost = costText item.cost
            , digests = map (.seq) item.digests
            }

-- | An item's kind and its short name.
leavingName :: ItemRef -> OneLine
leavingName ref = flattened $ case ref of
    NoteItem _ note -> "note " <> shortName note.topic
    FileItem _ file ->
        fileKindText file.kind
            <> " "
            <> shortName (itemName ref)
    UrlItem _ kind uri -> urlKindText kind <> " " <> shortName (uriText uri)
    InstructionItem _ _ -> itemName ref
    SpanItem _ -> itemName ref
    MessageItem _ _ -> itemName ref
    FactItem _ _ -> itemName ref

{- | What a handover says to run next. A context handover whose launcher
starts the successor ends with the launch line @state next@ prints, so the
lead runs it with no second call: a lead under @-p@ skipped that call (live
run 11). Without a launcher it ends with 'nextLine', not a @resume with:@
line: that misled a predecessor into taking its own run over. A user's handover
leaves the session leading, so it names the init a fresh agent runs.
-}
handedOverAdvice ::
    RunId -> Start -> Relay.Ending -> Event.HandoverReason -> Text
handedOverAdvice run start ending' = \case
    Event.Context -> case ending' of
        Relay.Launches _ -> deliver Map.empty start (Advice.handedOn ending') <> "\n"
        Relay.UserResumes _ -> nextLine
        Relay.EndsByHand -> nextLine
    Event.User -> resumeLine
    Event.Crash -> resumeLine
  where
    resumeLine = "resume with: " <> resumeInit run <> "\n"

{- | A context handover refused while agents are at work, in handover mode or,
for a lead that paces its own drain, at any size: exit 2. The lead spawns
only what 'Relay.drainRule' says and hands over once they hand back, or
releases each agent that ended without a hand-back: a worker's no hook
recorded, a child's. A lead that paces its drain is told not to release a
live one: its result would be lost.
-}
drainsWhileAtWork ::
    Relay.DrainPace -> RunState -> NonEmpty Relay.AtWork -> Failure
drainsWhileAtWork pace state agents =
    stillAtWork
        "a fresh session would lose them, so the run drains first"
        ( opening
            <> Relay.drainRule pace
            <> "; rerun state handover once these agents hand back: "
            <> agentsNamed agents
            <> releasing
        )
        (foldMap released agents)
  where
    (opening, releasing) = case pace of
        Relay.HoldsNewWork -> ("you are in handover mode: ", "")
        Relay.LeadPaces ->
            ( ""
            , ". Run a line below only for one that ended with no hand-back, never for one still at work"
            )
    released = \case
        Relay.WorkerAtWork worker ->
            [ failedHandback
                (strictness state.start)
                (failedPipe (Advice.workerHandback worker))
            ]
        Relay.ChildLeadAtWork task ->
            [ recordGone child.child.run
            | Just child <- [Work.runningOn Task.kind task (Fold.taskFan state task)]
            ]

{- | A context handover refused before the context guard's warning, while
agents are at work: exit 2. Nothing drains yet, so the lead leads on. Not
for a lead that paces its own drain: it may hand over at any size.
-}
leadsWhileAtWork :: NonEmpty Relay.AtWork -> Failure
leadsWhileAtWork agents =
    stillAtWork
        "a fresh session would lose them, and the context is under its handover limit"
        ( "hand over only at the context guard's warning; keep leading. At work: "
            <> agentsNamed agents
        )
        []

agentsNamed :: NonEmpty Relay.AtWork -> Text
agentsNamed = Text.intercalate ", " . map Advice.atWorkName . toList

{- | @state relay successor@: whether a successor session may take the
worktree's run on ("Processes.Handover.Logic.Relay"), and the launch or refusal
logged. A refusal exits 2, as does a run with no handover left to relay.
A launch names the successor's session ('Relay.sessionTitle') and the
directory it starts in ('successorFolder').
-}
relaySuccessor ::
    (Shell es) => Steps -> LaunchSite -> Eff es (Either Failure Text)
relaySuccessor steps site = do
    relayed <- orNoRun <$> onRun relaying
    for relayed $ \((run, origin, worktree), text) ->
        (text <>) . folderLines <$> successorFolder run origin worktree
  where
    folderLines folder = folder.notes <> "successor dir: " <> pathText folder.dir <> "\n"
    -- A refusal to relay is told, and what the relay decided is logged all the same.
    relaying stamp run =
        (*> ((starting,) <$> relayOutcome run.state.run title decided))
            <$> loggedAll
                stamp
                run
                [(Cli, SelfResumed step) | step <- Relay.relayLogged successor decided events]
      where
        starting = (run.state.run, Relay.origin events, worktreeOf started run.logged)
        events = keptEvents run
        decided = Relay.relay (State.standingOf run.state) (drainOf steps run.state) events
        started = run.state.start
        title =
            Relay.titleText
                . Relay.sessionTitle
                    (runFlowName started.flow)
                    started.notes
                    ((.name) <$> started.repo)
                    run.state.run
                    (utctDay stamp.ts)
        successor restart = Successor (title restart) site.tmux site.platform

-- | Where a successor starts.
data SuccessorFolder = SuccessorFolder
    { dir :: AbsPath
    , notes :: Text
    -- ^ A line for each thing git could not do for it, empty for none.
    }

{- | The directory a successor starts in, as 'Place.successorDir' decides it
from what git finds at the run's origin, the repo it names and the run's
worktree. The relay's own worktree is added where it starts there, or found
from an earlier restart, which reuses it as it is and asks origin nothing.
-}
successorFolder ::
    (Environment :> es, Git :> es, RoFileSystem :> es) =>
    RunId -> Maybe AbsPath -> AbsPath -> Eff es SuccessorFolder
successorFolder run launched worktree = do
    origin <- maybe (pure Place.NoOrigin) originOf launched
    repo <- maybe (pure Nothing) repoAt (Place.originRepo origin)
    common <- commonDirAt worktree
    case Place.successorDir run (Place.RunWorktree worktree common) origin repo of
        Place.AtOrigin dir -> pure (asItIs dir)
        Place.AtRunWorktree dir -> pure (asItIs dir)
        Place.AtRelay root dir ->
            FileSystem.inDirectory (absPathText root) $
                isWorktree dir >>= \case
                    True -> pure (asItIs dir)
                    False -> relayWorktreeAdded worktree dir
  where
    asItIs dir = SuccessorFolder {dir, notes = ""}
    originOf dir =
        Place.originAt
            <$> userHome
            <*> (Place.Launch dir <$> launchFolder dir)
            <*> topAt dir
    topAt dir = (absPath =<<) <$> toplevelAt (absPathText dir)
    repoAt root =
        isWorktree root >>= \case
            False -> pure Nothing
            True -> fmap (Place.Repo root) <$> commonDirAt root

{- | The relay's own worktree added at this path, in the repo here, at the
latest of origin's default branch. Best effort: where the fetch fails, it
starts at the branch as the last fetch left it; where git cannot add it, the
successor starts in the run's worktree, the first path. The notes say so.
-}
relayWorktreeAdded ::
    (Git :> es, RoFileSystem :> es) => AbsPath -> AbsPath -> Eff es SuccessorFolder
relayWorktreeAdded worktree relayDir = do
    -- Why origin named no default is not told: the fetch asks the same origin next, and tells
    -- why it cannot. Known gap: where only the first ask fails, main is taken without a word.
    branch <- fromRight mainBranch <$> Git.defaultBranch
    let base = trackingBranch branch
    fetched <- either (startsAtLocal base) (const "") <$> Git.fetchBranch branch
    added <- worktreeAdded relayDir =<< Git.commitAt base
    pure $ case added of
        Right () -> SuccessorFolder {dir = relayDir, notes = fetched}
        Left notAdded ->
            SuccessorFolder
                { dir = worktree
                , notes = fetched <> note ("not added: " <> whyNotAdded base notAdded)
                }
  where
    startsAtLocal base why =
        note $
            "starts at the local "
                <> Artifact.branchText base
                <> ", as its fetch failed: "
                <> why
    note what = "relay worktree " <> pathText relayDir <> " " <> what <> "\n"

{- | @state relay ended <run>@: the predecessor session ended, logged once per
successor launched. By the run's id: the predecessor's worktree may be gone
once it ended.
-}
relayEnded :: (Shell es) => RunId -> Eff es (Either Failure Text)
relayEnded named = orNoSuchRun named <$> onRunLog end named
  where
    end stamp run =
        fmap (endedText . fst)
            <$> loggedAll
                stamp
                run
                [(Cli, SelfResumed step) | step <- Relay.predecessorEnded (keptEvents run)]
    endedText = \case
        [] -> "no successor launched since the last predecessor ended: nothing recorded\n"
        written -> recordedLines written

{- | @state relay await bound|idle --seconds N [--run <run>]@: polls the run,
else the worktree's, every 'relayPoll' until what the relay's end step waits for holds
('Relay.endWaitHolds'), exit 0, or the seconds run out, exit 1. It logs
nothing. Each poll takes the run's lock and releases it before it sleeps:
the sessions it waits on log meanwhile.
-}
relayAwait ::
    (Shell es) =>
    Relay.EndWait -> Natural -> Maybe RunId -> Eff es (Either Failure Told)
relayAwait wait seconds named =
    runExceptT . poll . addUTCTime (fromIntegral seconds) =<< Clock.now
  where
    poll ends =
        ExceptT (maybe (orNoRun <$> onRun holding) (onLog holding) named) >>= \case
            True -> pure (Said (held <> "\n"))
            False -> do
                at <- lift Clock.now
                if at >= ends
                    then pure (Unwatched (notYet <> " in " <> tshow seconds <> "s\n"))
                    else lift (Clock.sleep (min relayPoll (diffUTCTime ends at))) *> poll ends
    holding _ run = ([], Right (Relay.endWaitHolds wait (keptLines run)))
    (held, notYet) = case wait of
        Relay.Bound -> ("the successor bound the run", "the successor did not bind the run")
        Relay.Idle -> ("the predecessor's turn ended", "the predecessor's turn did not end")

{- | @state wake arm|ended|check@, on the run 'resumedRun' names: the
session's, else the worktree's. Arming logs @wake_armed@ in a live run; a run
over, or none, needs no sleeper and logs nothing. @ended@ logs nothing, as a
sleeper polls it: it names the span 'Wake.childEnded' finds, else exits 1. A
check logs its @wake_checked@ in any run, and wakes the lead when 'Wake.wake'
says so.
-}
wake :: (Shell es) => WakeStep -> Eff es (Either Failure Told)
wake step =
    runExceptT $
        ExceptT resumedRun >>= \case
            Nothing -> pure (Unwatched "no run here: no lead to wake\n")
            Just found -> ExceptT (ranOn found <$> onRunLog act found)
  where
    ranOn found = \case
        NoRun ->
            Right
                (Unwatched ("run " <> runIdText found <> " logged nothing: no lead to wake\n"))
        Ran result -> result
    act stamp run = case step of
        Arm -> case State.standingOf run.state of
            Lifecycle.RunActive -> logged stamp run (Observation.WakeArmed (quietOf stallAfter)) Said
            Lifecycle.RunStopped _ -> ([], Right (Unwatched (ended run "is stopped")))
            Lifecycle.RunFinished -> ([], Right (Unwatched (ended run "finished")))
        Poll -> ([], Right (polled run.state.run (Wake.childEnded run.logged)))
        Check ->
            let quiet = quietOf (Wake.quietFor stamp.ts run.logged)
                decision =
                    Wake.wake
                        stamp.ts
                        stallAfter
                        ( Wake.WakeInputs
                            (State.standingOf run.state)
                            (Advice.waitedOn run.state)
                            run.logged
                        )
             in logged stamp run (Observation.WakeChecked decision quiet) $ \line ->
                    case decision of
                        Observation.Woke reason -> Woken (Wake.reminder quiet reason <> "\n")
                        Observation.Slept _ -> Said line
    polled run = \case
        Just (SpanId spanSeq) -> Said ("span " <> tshow spanSeq <> " ended since the wake armed\n")
        Nothing ->
            Unwatched
                ( "run "
                    <> runIdText run
                    <> ": no span the lead spawned ended since the wake armed\n"
                )
    logged stamp run observation told =
        (told (Observation.observationLine observation <> "\n") <$)
            <$> loggedOnRun stamp run (Observed observation)
    ended run how = "run " <> runIdText run.state.run <> " " <> how <> ": no lead to wake\n"
    quietOf = Observation.Quiet . floor

{- | @state await@: polls the worktree's run while a reviewer's resume is
awaited ('Advice.awaitStep'), for at most 'awaitFor', then prints the next
step as @state next@ does, but for each RESUME: the lead sent those
before it awaits, so it awaits again ('Advice.resumesSent'). A resume
past its window is stopped first, a @reviewer_stopped@ per reviewer, so
that step sends its successor. Each poll takes the run's lock and releases
it before it sleeps: the resumed agent's hooks append its hand-back
meanwhile. A page of a takeover the caller has due goes out before any wait
('afterPages').
-}
awaitResumes :: (Shell es) => Steps -> Eff es (Either Failure Told)
awaitResumes steps =
    saying . afterPages $ Clock.now >>= runExceptT . poll . addUTCTime awaitFor
  where
    poll ends =
        ExceptT (orNoRun <$> onRun polled) >>= \case
            Just stopped -> (stopped <>) <$> next
            Nothing -> do
                at <- lift Clock.now
                if at >= ends
                    then next
                    else lift (Clock.sleep (min awaitPoll (diffUTCTime ends at))) *> poll ends
    next = ExceptT (nextStep steps Advice.resumesSent NextLines)
    polled stamp run = case Advice.awaitStep stamp.ts run.logged run.state of
        Advice.Landed -> ([], Right (Just ""))
        Advice.InWindow -> ([], Right Nothing)
        Advice.Expired slots ->
            fmap (Just . recordedLines . fst)
                <$> loggedAll
                    stamp
                    run
                    [(Cli, OfReview (ReviewerMoved slot ReviewerStopped)) | slot <- toList slots]
