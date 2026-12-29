-- | Commands that print where a run is: the next step, the tasks, a stored artifact, a dump, the resume packet.
module App.Shell.Reading (
    nextStep,
    awaitFor,
    awaitPoll,
    incomplete,
    showArtifact,
    storedArtifact,
    StoredArtifact (..),
    NoneStored (..),
    artifactOf,
    tasks,
    dump,
    resumePacket,
    Beside (..),
    besideHere,
    packetInput,
    resumedRun,
    rendered,
) where

import App.Command (Block (..), NextFormat (..), Until (..), initLineOf)
import App.Effects.Log (Log, eventsOnly)
import App.Effects.Log qualified as Log
import App.Next (Advice (..), deliver)
import App.Next qualified as Advice
import App.Render qualified as Render
import App.Render.Mermaid (mermaid)
import App.Resume (Missing (..), missingFix)
import App.Resume qualified as Resume
import App.Shell.Commit (Loaded (..), loggedAll, printed, recordedLines)
import App.Shell.Gather (gatheredHere, readFacts, stillAtGather)
import App.Shell.Here (harnessTools, stateSession, worktreeHere)
import App.Shell.OnRun (Ran (..), handingBack, noRun, onLog, onRun, orNoRun)
import App.Shell.PlanOf (untaken)
import App.Shell.Program (Shell)
import App.Shell.Reads (Stored (..), storedLine)
import App.Shell.Replay (
    isFleet,
    noSuchRun,
    replayed,
    replayedRun,
    runAt,
    runHere,
    startSessions,
    startedAs,
    unreadRefusal,
 )
import App.Shell.Settled (adviceOf, fuelSetText, gatheredText, readyOf)
import App.Show qualified as View
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (toList)
import Data.Functor (($>), (<&>))
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Effectful (Eff, (:>))
import Engine.Graph.Stored.StateName (stateNameText)
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (Child (..))
import Engine.Run.Stored.Event (Start (..))
import Facts.Notes.Api (NoteEvent (..))
import Facts.Review.Api (exampleBlock, renderBlock)
import Processes.Handover.Api (utf8Bytes)
import Processes.Hooks.Workflows.Slot (slotBinding, slotFor)
import Processes.RoadmapCommands.Api qualified as Roadmap (
    StartSession,
    hubLines,
 )
import Run.Event (Envelope (..), Event (..), Source (..), eventType)
import Run.Fold qualified as Fold
import Run.Role (RoleDef (..), graphOf)
import Run.Role qualified as Role
import Run.State (RunState (..), askedAt)
import Run.State qualified as State
import Run.Table (Steps)
import Shared.Artifact (Blob (..))
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Console qualified as Console
import Shared.Effects.Git qualified as Git
import Shared.Show (jsonText)
import Shared.Stored.Artifact (
    Artifact (..),
    FileArtifact (..),
    FileRef (..),
    Sha256,
    Uri,
    digestText,
    pathText,
    uriText,
 )
import Shared.Stored.FlowName (FlowName (..), flowText)
import Shared.Stored.Id (
    EventRef (..),
    Key (..),
    RunId,
    SessionId,
    eventRefText,
    runIdText,
 )
import Shared.Stored.StepArtifact (runFlowName)

{- | @state next@: records what is due, then prints the next step's advice,
as 'shown' leaves it, or the ready list.
-}
nextStep ::
    (Shell es) =>
    Steps -> (Advice -> Advice) -> NextFormat -> Eff es (Either Failure Text)
nextStep steps shown format = do
    -- Read before the lock: GitHub may take its whole timeout.
    (facts, told) <- readFacts
    starts <- startsHere
    top <- either (const Nothing) Just <$> Git.toplevel
    tools <- harnessTools
    -- Next reads no registered file: what it decides comes from the fold.
    runExceptT $ do
        (gathered, gatherTold) <- ExceptT gatheredHere
        let shownAfter stamp written after = case format of
                NextLines ->
                    let (new, advice, out) =
                            adviceOf
                                steps
                                shown
                                facts
                                (told <> gatherTold <> chiefsHub starts after.state)
                                top
                                tools
                                stamp
                                after
                     in ( new
                        , Right
                            ( printed (recordedLines written)
                                <> out
                                <> printed (fuelSetText after)
                                <> printed (gatheredText advice.gathered)
                            )
                        )
                ReadyList ->
                    fmap (printed . (<> "\n") . jsonText) <$> readyOf steps facts stamp after
        ExceptT . fmap orNoRun . handingBack steps $ \stamp run -> case untaken stamp run of
            Just failure -> (eventsOnly [], Left failure)
            Nothing -> case loggedAll stamp run (map (Cli,) (stillAtGather run.state gathered)) of
                (logged, Left failure) -> (eventsOnly logged, Left failure)
                (logged, Right (written, after)) ->
                    Bifunctor.first (eventsOnly . (logged <>)) (shownAfter stamp written after)

{- | The sessions of the starts in the roadmap of chief's run here, read without
the lock. Any other run has no hub to show them, so its log is not replayed. A
log that does not replay has none: the locked read tells it.
-}
startsHere :: (Shell es) => Eff es (Map SessionId Roadmap.StartSession)
startsHere = runHere >>= maybe (pure mempty) startsOf
  where
    startsOf run =
        isFleet run >>= \case
            True ->
                either (const (pure mempty)) (startSessions . (.roadmap)) =<< replayedRun run
            False -> pure mempty

-- | Where chief's roadmap stands and what each item needs next, in chief's own run alone.
chiefsHub :: Map SessionId Roadmap.StartSession -> RunState -> [Text]
chiefsHub starts state
    | Fold.leadsFleet state =
        Roadmap.hubLines state.roadmap starts (State.autonomousNow state)
    | otherwise = []

{- | The longest one @state await@ blocks: under a typical agent shell's
foreground timeout, so the call returns in the foreground and the lead
calls it again.
-}
awaitFor :: NominalDiffTime
awaitFor = 100

-- | How long @state await@ sleeps between two polls of the run.
awaitPoll :: NominalDiffTime
awaitPoll = 5

-- | A handover refused for what its packet lacks: exit 2, a fix line per item.
incomplete :: NonEmpty Missing -> Failure
incomplete missing =
    Showing
        { exit = BadInput
        , what =
            "the packet lacks "
                <> Text.intercalate " and " (toList (missingName <$> missing))
        , why = "a fresh agent resumes from the packet alone"
        , shown = ""
        , fixes = missingFix <$> missing
        }
  where
    missingName = \case
        NoGoal -> "the run's goal"
        NoPlan _ -> "the plan file"

{- | @state artifact show <run:seq>@: the stored bytes of a file artifact,
once the store checked they hash to its key, or a URL artifact's URL. A file
whose bytes were not stored exits 3 and a line that is no artifact 4
(#552's Appendix B E). The bytes go out as stored, in no encoding.
-}
showArtifact :: (Shell es) => EventRef -> Eff es (Either Failure Text)
showArtifact ref =
    storedArtifact ref >>= traverse shown
  where
    shown = \case
        StoredUrl uri -> pure (uriText uri <> "\n")
        StoredFile (Blob bytes) -> Console.outBytes bytes $> ""

-- | What an artifact line's artifact reads as from the store alone.
data StoredArtifact = StoredUrl Uri | StoredFile Blob

{- | The artifact a line names, read from the store: any run's, from any
worktree. Refused as 'showArtifact' says.
-}
storedArtifact ::
    (Shell es) => EventRef -> Eff es (Either Failure StoredArtifact)
storedArtifact ref = Bifunctor.first refused <$> artifactOf ref
  where
    refused = \case
        LogUnread unread -> unreadRefusal ref.run unread
        NoArtifact why ->
            Failure
                NotAnArtifact
                ("artifact " <> eventRefText ref)
                why
                (pure "state resume")
        BytesUnstored file ->
            Failure
                NotStored
                (pathText file.path)
                ( digestText file.sha256
                    <> ", its bytes not stored: a transcript, or over the cap"
                )
                (pure ("read the file at " <> pathText file.path))

-- | Why a line gives no artifact to read.
data NoneStored
    = LogUnread Log.Unread
    | -- | The line is no artifact, or there is none, and why.
      NoArtifact Text
    | -- | The file was logged by its path and digest alone.
      BytesUnstored FileRef

artifactOf ::
    (Shell es) => EventRef -> Eff es (Either NoneStored StoredArtifact)
artifactOf ref = runExceptT $ do
    stored <- ExceptT (Bifunctor.first LogUnread <$> storedLine ref)
    artifact <- except . Bifunctor.first NoArtifact $ case stored of
        NoSuchRun -> Left "no such run in the run store"
        NoSuchLine -> Left "the run has no such line"
        StoredLine line ->
            maybe
                (Left ("it is a " <> eventType line.event <> " line"))
                Right
                ( listToMaybe
                    [artifact | OfNote (ArtifactLogged artifact _ _ _ _) <- [line.event]]
                )
    case artifact of
        Url _ uri -> pure (StoredUrl uri)
        File file ->
            ExceptT $
                maybe (Left (BytesUnstored file.ref)) (Right . StoredFile)
                    <$> Log.blob file.ref.sha256

{- | @state tasks@: the worktree's run's reviewers, then a line per child
run in the store, with how long ago it last logged an event. Only a child
whose agent ended with no hand-back gets resume advice: the store links no
other's agent to its run.
-}
tasks :: (Shell es) => Eff es (Either Failure Text)
tasks = do
    time <- Clock.now
    runExceptT $ do
        state <- ExceptT (orNoRun <$> onRun (\_ run -> ([], Right run.state)))
        children <- lift (Log.children state.run)
        lines' <- lift (traverse (childLine time state.start) children)
        pure . Text.unlines $
            ("notes " <> Text.pack state.start.notes)
                : map ("reviewer " <>) (View.reviewerLines state)
                    <> lines'
  where
    childLine time start child =
        either (\failure -> "child " <> runIdText child <> ": " <> failure.why) id
            <$> onLog
                ( \_ run ->
                    ( []
                    , Right
                        (childTold start (View.minutesSince time (NonEmpty.last run.logged).ts) run.state)
                    )
                )
                child

{- | A child run's line in @state tasks@, its last event this long ago: under
the parent's start, the resume advice of one whose agent ended first.
-}
childTold :: Start -> Text -> RunState -> Text
childTold parent since child = case (State.over child, child.agentEnded) of
    (True, _) -> line <> " over at " <> at
    (False, Nothing) -> line <> " at " <> at
    (False, Just _) ->
        line
            <> " stopped, no hand-back at "
            <> at
            <> "\n  "
            <> deliver
                Map.empty
                parent
                ( Advice.resumeFresh
                    child.run
                    "stopped, no hand-back"
                    (Role.role flow).name
                    ("from its notes " <> Text.pack child.start.notes)
                )
  where
    flow = runFlowName child.start.flow
    line = "child " <> runIdText child.run <> " " <> flowText flow
    at = stateNameText (askedAt child) <> ", last event " <> since <> " ago"

{- | @state dump <run>@: the run's rows as stored, one JSON Lines line each in
seq order, read in one statement without the lock. A row of any type or
version prints, so dump never fails on a row.
-}
dump :: (Log :> es) => RunId -> Eff es (Either Failure Text)
dump run =
    Log.rows run <&> \case
        [] -> Left (noSuchRun run)
        lines' -> Right (dumpText lines')

-- | The rows as @state dump@ prints them: one line each.
dumpText :: [Text] -> Text
dumpText = foldMap (<> "\n")

{- | @state resume [<run>] [--until <seq>]@: the packet a fresh agent takes
the run up from ("App.Resume"), of the run named, else the run the
session (@STATE_SESSION@) is bound to, else the worktree's. Read in one
statement without the lock, and cut at @--until@ before any line is read: a
line this state cannot read refuses the packet only when the cut keeps it.
Each child run's notes dir is read from its first line alone, so a child's
unreadable line refuses nothing here.
-}
resumePacket ::
    (Shell es) => Maybe RunId -> Maybe Until -> Eff es (Either Failure Text)
resumePacket named k = runExceptT $ do
    run <-
        maybe (except . maybe (Left noRun) Right =<< ExceptT resumedRun) pure named
    stored <-
        ExceptT
            (Bifunctor.first (unreadRefusal run) <$> Log.readUntil run ((.seq) <$> k))
    logged <- except (maybe (Left (noSuchRun run)) Right (nonEmpty stored.events))
    (_, state) <- except (replayed run logged)
    beside <- lift (besideOf state logged)
    dumped <- maybe id (take . fromIntegral . (.seq)) k <$> lift (Log.rows run)
    pure (Resume.packet (packetInput beside dumped state logged))

{- | What a packet reads beside its log: each child run's notes dir, from its
first line, and the stored bytes of the core files, under their keys.
-}
data Beside = Beside {notesDirs :: Map RunId FilePath, blobs :: Map Sha256 Blob}

besideOf :: (Shell es) => RunState -> NonEmpty Envelope -> Eff es Beside
besideOf state logged = do
    notesDirs <-
        found
            (\child -> fmap ((child,) . (.notes)) <$> startedAs child)
            [c.child.run | fan <- Map.elems state.fans, c <- fan.children]
    blobs <-
        found
            (\(_, file) -> fmap (file.ref.sha256,) <$> Log.blob file.ref.sha256)
            (Resume.coreFiles state logged)
    pure Beside {notesDirs, blobs}
  where
    found read' = fmap (Map.fromList . catMaybes) . traverse read'

{- | 'besideOf' the worktree's run, and its rows as @state dump@ prints them,
read before the lock: none with no run, whose handover the lock refuses.
-}
besideHere :: (Shell es) => Eff es (Beside, [Text])
besideHere =
    onRun (\_ run -> ([], Right run)) >>= \case
        Ran (Right run) ->
            (,) <$> besideOf run.state run.logged <*> Log.rows run.state.run
        Ran (Left _) -> pure (Beside mempty mempty, [])
        NoRun -> pure (Beside mempty mempty, [])

{- | The packet's input over this log and these rows: each core file prints
the bytes stored under its key, if read.
-}
packetInput :: Beside -> [Text] -> RunState -> NonEmpty Envelope -> Resume.Input
packetInput beside rows state logged =
    Resume.Input
        { state
        , logged
        , notesDirs = beside.notesDirs
        , bodies =
            Map.fromList
                [ (n, blob)
                | (n, file) <- Resume.coreFiles state logged
                , Just blob <- [Map.lookup file.ref.sha256 beside.blobs]
                ]
        , logBytes = utf8Bytes (dumpText rows)
        }

-- | The run the session is bound to, else the worktree's run, if any.
resumedRun :: (Shell es) => Eff es (Either Failure (Maybe RunId))
resumedRun =
    stateSession
        >>= (`slotFor` Main)
        >>= slotBinding
        >>= \case
            Just run -> pure (Right (Just run))
            Nothing -> worktreeHere >>= traverse runAt

rendered :: Steps -> Block -> FlowName -> Text
rendered steps block flow = case block of
    States -> Render.states g steps
    Mermaid -> mermaid g
    Kinds -> Render.kinds
    StopRule -> Render.stopRule
    PlanWrong -> Render.planWrong
    HooksRule -> Render.hooksRule
    Gaps -> Render.gaps
    ReviewHandback -> renderBlock exampleBlock
    SeverityCaps -> Render.severityCaps
    InitLine -> initLineOf flow <> "\n"
  where
    g = graphOf flow
