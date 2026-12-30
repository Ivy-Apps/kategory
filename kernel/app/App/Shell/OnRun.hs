-- | A command on a run, locked: found, loaded, then its hand-back or answer sent on to the parent or the child.
module App.Shell.OnRun (
    listenOn,
    handingBack,
    endedBy,
    leaving,
    onRun,
    appendingOn,
    onLog,
    onRunLog,
    onLogAt,
    loadedBy,
    Ran (..),
    orNoRun,
    orNoSuchRun,
    noRun,
    noRunAware,
    runWorktreesRemoved,
    holds,
    loadedThen,
) where

import App.Command (initFix)
import App.Effects.Log (Appending (..), Log, eventsOnly)
import App.Effects.Log qualified as Log
import App.Route (cdThen)
import App.Route qualified as Route
import App.Shell.Commit (
    Loaded (..),
    Output (..),
    Over (..),
    Plan (..),
    Stamp (..),
    downOf,
    handbackPlan,
    keptEvents,
    loggedAll,
    nextAsk,
    now,
    record,
    recorded,
    sentEvent,
    unlogged,
 )
import App.Shell.Here (
    isWorktree,
    launchFolder,
    ownWorktree,
    stateHomeHere,
    stateSession,
    worktreeHere,
 )
import App.Shell.Program (Shell, Told (..))
import App.Shell.Replay (
    heldAt,
    heldIn,
    noSuchRun,
    replayed,
    runAt,
    standingRun,
    unreadRefusal,
 )
import Control.Exception (IOException)
import Control.Monad qualified as Monad
import Data.Bifunctor qualified as Bifunctor
import Data.Functor ((<&>))
import Data.List (genericLength)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Traversable (for)
import Effectful (Eff, (:>))
import Effectful.Error.Static (throwError)
import Effectful.Exception (try)
import Engine.Graph.Graph (OpenGraph (..))
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Principal (Link (..), Parent (..), Principal (..))
import Facts.Questions.Api (Down (..), Question (..), Sent (..))
import Processes.Chief.Workflows.ChiefStart (byChief)
import Processes.Handbacks.Api (
    Handback (..),
    Typed (..),
    Up (..),
    handbackFailure,
    parseHandback,
    refusalText,
    typeDirectHandback,
 )
import Processes.Handbacks.Api qualified as Handback
import Processes.Handover.Api qualified as Relay
import Processes.Hooks.Api (
    LeadSkill (..),
    ParentChild (..),
    Port,
    loggedAlready,
    portText,
 )
import Processes.Hooks.Api qualified as Hook
import Processes.Hooks.Effects.Listener (Ended (..))
import Processes.Hooks.Effects.Listener qualified as Listener
import Processes.Hooks.Workflows.Slot (skillBegun, slotBinding, slotFor)
import Run.Event (Envelope (..))
import Run.Fold (replay)
import Run.Place qualified as Place
import Run.Role (RoleDef (..))
import Run.Role qualified as Role
import Run.State (RunState (..))
import Run.State qualified as State
import Run.Table (Steps)
import Shared.Arguments (rerunWith)
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Clock (Clock)
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Stored.Artifact (AbsPath, absPathText, pathText)
import Shared.Stored.Id (Key (..), RunId, runIdText)
import Shared.Stored.QId (qidText)
import Shared.Stored.StepArtifact (runFlowName)
import Shared.Stored.Words (tshow)

{- | @state listener@ until it stops. Its start opens the store as every
call does, migrating it and rebuilding stale projections. Each batch's open
after rebuilds none ("Processes.Hooks.Effects.Listener"), and its refusal stops it here.
-}
listenOn :: (Shell es) => Port -> Eff es (Either Failure Told)
listenOn port = do
    Log.open
    Listener.listen port >>= \case
        Idled -> pure (Right (Said ""))
        Unbound e -> pure (Left (unbound e))
        StoreRefused refusal -> throwError refusal
  where
    unbound e =
        Failure
            Outage
            ("port " <> portText port)
            ("cannot listen on 127.0.0.1:" <> portText port <> ": " <> tshow e)
            (pure "stop what holds the port, or pass --port")

{- | 'onRun' for a command that may hand back or answer. A hand-back it
delivers under a parent is recorded in the parent's run too, and an answer
it gives is written down to the child that asked, once this run's lock is
released, as init's spawn is ('App.Shell.Init.spawnedIn').
-}
handingBack ::
    (Shell es) =>
    Steps ->
    (Stamp -> Loaded -> (Appending, Either Failure Output)) ->
    Eff es (Ran Text)
handingBack steps act =
    appendingOn locked >>= \case
        NoRun -> pure NoRun
        Ran result -> Ran <$> traverse released result
  where
    locked stamp run =
        let (new, result) = endedBy act stamp run
            handed (out, ended) = (out.text, upOf run new.events =<< out.handback, out.down, ended)
         in (new, handed <$> result)
    released (text, up, down, ended) = do
        above <- maybe (pure "") (handedUp steps) up
        below <- maybe (pure "") answeredDown down
        -- Last: it may remove the directory this command runs in.
        gone <- maybe (pure "") runWorktreesRemoved ended
        pure (text <> above <> below <> gone)

{- | The command, also telling its run when its worktrees go
('leaving'): its own when it hands the run back, its relay worktree when
it leaves the run over.
-}
endedBy ::
    (Stamp -> Loaded -> (Appending, Either Failure Output)) ->
    Stamp ->
    Loaded ->
    (Appending, Either Failure (Output, Maybe Over))
endedBy act stamp run =
    let (new, result) = act stamp run
        lead out = maybe Place.LeadWorks (const Place.LeadHandsBack) out.handback
     in (new, (\out -> (out, leaving (lead out) run new.events)) <$> result)

{- | The run and which of its worktrees go once these events are in: its
own by what its lead did ('Place.ownWorktreeGoes'), its relay worktree
once the run is over ('Place.relayWorktreeGoes'). The one decision of
every path that ends a run, each of which then removes them
('runWorktreesRemoved').
-}
leaving :: Place.Lead -> Loaded -> [Envelope] -> Maybe Over
leaving lead run new = do
    after <-
        either (const Nothing) Just (replay run.g (NonEmpty.appendList run.logged new))
    let standing = State.standingOf after
        own = Place.ownWorktreeGoes lead standing
        launch = do
            Monad.guard (Place.relayWorktreeGoes standing)
            Relay.origin (keptEvents run <> map (.event) new)
    Monad.guard (own || isJust launch)
    Just Over {run = run.state.run, own, launch}

{- | A question is handed up once, whatever the child's log grew by since,
as @state next@ delivers it again until its answer comes; any other
hand-back once per line of the child's log, so a CI awaited again after a
resume is news.
-}
upOf :: Loaded -> [Envelope] -> Text -> Maybe Up
upOf run new text = case run.state.start.principal of
    ByUser _ -> Nothing
    -- Its caller holds no run to record the hand-back in: the agent reads it from the reply.
    ByCaller _ -> Nothing
    ByRole parent _ _ ->
        Just
            ( Up
                parent
                run.state.run
                (Role.role (runFlowName run.state.start.flow)).name
                once
                text
            )
  where
    once =
        maybe
            (tshow (run.rows + genericLength new))
            qidText
            (asks =<< either (const Nothing) (.token) (parseHandback text))
    asks = \case
        Handback.NeedsDecision (Handback.Asks question) -> Just question.qid
        Handback.NeedsDecision (Handback.StuckOn _) -> Nothing
        Handback.NeedsDecision (Handback.PlanWrong _) -> Nothing
        Handback.NeedsDecision (Handback.Untyped _) -> Nothing
        Handback.Ready _ -> Nothing
        Handback.Await _ _ -> Nothing
        Handback.AwaitHandover _ -> Nothing
        Handback.Blocked _ -> Nothing
        Handback.Failed _ -> Nothing

{- | The child's hand-back, appended to its parent's log under the parent's
lock by ids hashed from the child's run and what makes the hand-back one: a
repeated command appends it once. The ids alone skip only events typed alike: typed again
against a parent that moved on, a repeat would refuse or add others. A refusal or an outage does not fail the child's command,
which tells it; the parent's @state next@ names a child that ended unrecorded.
The parent's registered files are not read, so a parent this ends
re-snapshots none (a known gap).
-}
handedUp :: (Shell es) => Steps -> Up -> Eff es Text
handedUp steps up =
    try (onLog append up.parent.run) <&> \case
        Right (Right ()) -> ""
        Right (Left failure) -> told (failure.what <> " - " <> failure.why)
        Left (e :: IOException) -> told (tshow e)
  where
    sources = Hook.handedUpSources up.child up.once
    append stamp run
        | loggedAlready run.logged sources = ([], Right ())
        | otherwise = case record stamp run sources (unlogged (planned stamp run)) of
            -- The child tells its refusal; the parent's log does not keep it.
            (_, Left failure) -> ([], Left failure)
            (new, Right _) -> (new, Right ())
    told why =
        "parent: "
            <> why
            <> "\nfix: hand back as printed; the parent's state next catches it\n"
    planned stamp run = case up.parent.link of
        InFan _ ->
            Bifunctor.first
                (handbackFailure run.state up.role (Just up.child))
                ( handbackPlan
                    steps
                    stamp.head
                    run.g
                    run.state
                    (nextAsk run)
                    up.role
                    Nothing
                    (Just up.child)
                    Nothing
                    up.text
                )
        Direct -> directPlan run.state up.child up.text

-- | A direct child's hand-back as its parent records it: its question, if it asks one.
directPlan :: RunState -> RunId -> Text -> Either Failure Plan
directPlan state child message = do
    typed <-
        Bifunctor.first
            unread
            (typeDirectHandback state child =<< parseHandback message)
    Right (Plan typed.events (\_ new -> recorded new))
  where
    unread refusal = Failure BadInput "the hand-back" (refusalText refusal) (pure "state help")

{- | The answer, appended to the asking child's log under its lock by ids
hashed from both runs and the question, so a retry appends it once; then on
down from that child, to the run that asked it first. A refusal or an
outage below does not fail the answer, which tells it with the command that
writes it there by hand: from the child's worktree, which the route hook
lets its parent's answer reach.
-}
answeredDown :: (Shell es) => Down -> Eff es Text
answeredDown down =
    try (onLog write down.child) >>= \case
        Right (Right (before, below)) -> maybe (pure "") answeredDown (downOf before below down.qid)
        Right (Left failure) -> told (failure.what <> " - " <> failure.why) <$> Log.placeOf down.child
        Left (e :: IOException) -> told (tshow e) <$> Log.placeOf down.child
  where
    (event, byHand) = sentEvent down
    source = case down.sent of
        Replied _ _ -> Hook.answeredDownSource link down.qid
        ParkedFor why -> Hook.parkedDownSource link down.qid why
    link = ParentChild {parent = down.above, child = down.child}
    -- The answering run tells a refusal; the child's log does not keep it.
    write stamp run =
        fmap (\(_, after) -> (run.state, after.state))
            <$> loggedAll stamp run [(source, event)]
    -- Not the fan's stored worktree: @state move@ leaves it stale.
    told why top =
        "child "
            <> runIdText down.child
            <> ": "
            <> why
            <> "\nfix: "
            <> maybe
                (byHand <> ", in run " <> runIdText down.child <> "'s worktree")
                (`cdThen` byHand)
                top
            <> "\n"

-- | The worktree's run, locked for one command.
onRun ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    (Stamp -> Loaded -> ([Envelope], Either Failure a)) -> Eff es (Ran a)
onRun act = appendingOn (\stamp run -> Bifunctor.first eventsOnly (act stamp run))

-- | 'onRun' for a command that appends blobs beside its events.
appendingOn ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    (Stamp -> Loaded -> (Appending, Either Failure a)) -> Eff es (Ran a)
appendingOn act =
    worktreeHere >>= \case
        Left failure -> pure (Ran (Left failure))
        Right top -> runAt top >>= maybe (pure NoRun) (appendingLog act)

-- | The run, locked for one command.
onLog ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    (Stamp -> Loaded -> ([Envelope], Either Failure a)) ->
    RunId ->
    Eff es (Either Failure a)
onLog act run = orNoRun <$> onRunLog act run

onRunLog ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    (Stamp -> Loaded -> ([Envelope], Either Failure a)) -> RunId -> Eff es (Ran a)
onRunLog act = appendingLog (\stamp loaded -> Bifunctor.first eventsOnly (act stamp loaded))

-- | 'onRunLog' for a command that appends blobs beside its events.
appendingLog ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    (Stamp -> Loaded -> (Appending, Either Failure a)) -> RunId -> Eff es (Ran a)
appendingLog act run = do
    stamp <- now
    Log.appending run (loadedThen run (act stamp))

{- | 'onRunLog', the command also given the live runs the store places at
this worktree, read under the same lock ('Log.appendingBeside').
-}
onLogAt ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    AbsPath ->
    ([Place.Held] -> Stamp -> Loaded -> ([Envelope], Either Failure a)) ->
    RunId ->
    Eff es (Ran a)
onLogAt top act run = do
    stamp <- now
    Log.appendingBeside (Log.PlacedAt (absPathText top)) run $ \others ->
        loadedThen run (Bifunctor.first eventsOnly . act (heldIn others) stamp)

-- | A decision over the run's log, loaded and replayed; a log that does not read or replay decides nothing.
loadedThen ::
    RunId ->
    (Loaded -> (Appending, Either Failure a)) ->
    Either Log.Unread Log.Logged ->
    (Appending, Ran a)
loadedThen = loadedBy replayed

-- | 'loadedThen', the log replayed so.
loadedBy ::
    (RunId -> NonEmpty Envelope -> Either Failure (OpenGraph, RunState)) ->
    RunId ->
    (Loaded -> (Appending, Either Failure a)) ->
    Either Log.Unread Log.Logged ->
    (Appending, Ran a)
loadedBy replaying run act stored = case loaded of
    Left failure -> (eventsOnly [], Ran (Left failure))
    Right Nothing -> (eventsOnly [], NoRun)
    Right (Just found) -> Ran <$> act found
  where
    loaded = do
        logged <- Bifunctor.first (unreadRefusal run) stored
        for (nonEmpty logged.events) $ \events -> do
            (g, state) <- replaying run events
            Right (Loaded g state {seen = state.seen <> logged.seen} events logged.rows)

-- | A run command's outcome: no run to command, or the command's own.
data Ran a = NoRun | Ran (Either Failure a)

orNoRun :: Ran a -> Either Failure a
orNoRun = \case
    NoRun -> Left noRun
    Ran result -> result

-- | 'orNoRun' for a run the command names, wherever it runs.
orNoSuchRun :: RunId -> Ran a -> Either Failure a
orNoSuchRun run = \case
    NoRun -> Left (noSuchRun run)
    Ran result -> result

noRun :: Failure
noRun =
    Failure
        BadInput
        "no run in this worktree"
        "no state init ran here"
        (pure initFix)

{- | A command that found no run here ('noRun') fixed by what the session
@STATE_SESSION@ names: its bound run's worktree, else the init its lead skill
begins. Only @main@ knows the command line, so the fix is named there.
-}
noRunAware ::
    (Shell es) => [Text] -> Eff es (Either Failure a) -> Eff es (Either Failure a)
noRunAware argv act =
    act >>= \case
        Left failure
            | failure == noRun ->
                Left . (\unbound -> failure {fixes = Route.initFixes unbound})
                    <$> unboundHere (rerunWith [] argv)
        result -> pure result

-- | What the session knows with no run here, for this command ('Route.Unbound').
unboundHere :: (Shell es) => Text -> Eff es Route.Unbound
unboundHere command = do
    slot <- stateSession >>= (`slotFor` Main)
    slotBinding slot >>= \case
        Just run -> maybe (Route.BoundGone run) (`Route.BoundAt` command) <$> standingRun run
        Nothing -> Route.NewRun . fromMaybe EngineerSkill <$> skillBegun slot

{- | The worktrees of a run that is over removed: its own with its
changes, and its relay worktree only while it has none ('Git.IfClean': no
ignored file, no commit only its HEAD reaches), as a session the relay
started there may have left work in it. Run it last, as it may
remove the directory the command runs in.
-}
runWorktreesRemoved ::
    (Environment :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    Over -> Eff es Text
runWorktreesRemoved over = do
    home <- stateHomeHere
    own <-
        maybe
            (pure "")
            (\at -> worktreeRemoved over.run at Git.Forced)
            (Monad.guard over.own *> ownWorktree home over.run)
    settled <- traverse launchFolder over.launch
    relay <-
        maybe
            (pure "")
            (\at -> worktreeRemoved over.run at Git.IfClean)
            ((`Place.launchRelayWorktree` over.run) =<< settled)
    pure (own <> relay)

{- | A worktree of a run that is over removed: nothing for one already
gone. It stays while another live run works there ('Place.heldBy'), as one
resumed or started in it after this run ended does. The lock chief put on it
to keep it for the run goes first; any other lock keeps it. That and what git
refused are told, never failing the command that ended the run. Git runs
inside the worktree, as it removes one only from a repo that has it, and
the command may run in another, as a 10x run's lead does in its own.

The live runs are read without the lock: a run taking the worktree over
during the removal is a race too rare to lock git's removal for.
-}
worktreeRemoved ::
    (Git :> es, Log :> es, RoFileSystem :> es) =>
    RunId -> AbsPath -> Git.Removal -> Eff es Text
worktreeRemoved run at removal =
    isWorktree at >>= \case
        False -> pure ""
        True -> do
            live <- heldAt (absPathText at)
            case Place.heldBy run live of
                Just other -> pure (stays (holds other))
                Nothing ->
                    FileSystem.inDirectory
                        (absPathText at)
                        ( Git.worktreeUnlock byChief (absPathText at)
                            >>= either
                                (pure . Left)
                                (const (Git.worktreeRemove (absPathText at) removal))
                        )
                        <&> either stays (const "")
  where
    stays why = "worktree " <> pathText at <> " stays: " <> why <> "\n"

-- | Why a worktree is held: by the live run, whose notes are named.
holds :: Place.Held -> Text
holds held =
    "the worktree holds unfinished run "
        <> runIdText held.run
        <> " in "
        <> Text.pack held.notes
