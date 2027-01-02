-- | Commands that print where a run is: the next step, the tasks, a stored artifact, a dump, its decisions, the resume packet.
module App.Shell.Reading (
    stepHere,
    awaitFor,
    awaitPoll,
    incomplete,
    showLine,
    showSummary,
    showPart,
    storedArtifact,
    StoredArtifact (..),
    NoneStored (..),
    artifactOf,
    tasks,
    dump,
    decisionsBlock,
    resumedPage,
    resumeInput,
    Beside (..),
    besideHere,
    packetInput,
    resumedRun,
    rendered,
) where

import App.Command (Block (..), NextFormat (..), initLineOf)
import App.Effects.Log (Log, eventsOnly)
import App.Effects.Log qualified as Log
import App.LineText (LineText (..), agentText, lineText, unreadText, voidMark)
import App.Next (Advice (..), deliver)
import App.Next qualified as Advice
import App.Render qualified as Render
import App.Render.Mermaid (mermaid)
import App.Resume (Missing (..), missingFix)
import App.Resume qualified as Resume
import App.RunPart (Part, partCommand, summaryCommand)
import App.Shell.Commit (Loaded (..), loggedAll, printed, recordedLines)
import App.Shell.Gather (gatheredHere, readFacts, stillAtGather)
import App.Shell.Here (harnessTools, stateSession, worktreeHere)
import App.Shell.OnRun (Ran (..), handingBack, noRun, onLog, onRun, orNoRun)
import App.Shell.PlanOf (untaken)
import App.Shell.Program (Shell)
import App.Shell.Reads (Stored (..), storedLine)
import App.Shell.Replay (
    isFleet,
    logUntil,
    noSuchRun,
    noSuchRunAnd,
    replayed,
    replayedRun,
    runAt,
    runHere,
    startSessions,
    startedAs,
    unreadRefusal,
    withinLog,
 )
import App.Shell.Settled (adviceOf, fuelSetText, gatheredText, readyOf)
import App.Show qualified as View
import App.ShowTarget (lineCommand)
import App.Summary (partSections, summary)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (toList, traverse_)
import Data.Functor (($>), (<&>))
import Data.List (genericLength, genericTake)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Effectful (Eff, (:>))
import Effectful.Exception (IOException, try)
import Engine.Graph.Stored.StateName (stateNameText)
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (Child (..))
import Engine.Run.Stored.Event (Start (..))
import Facts.Notes.Api (NoteEvent (..))
import Facts.Review.Api (exampleBlock, renderBlock)
import Processes.Chief.Api (mergeGoOf)
import Processes.Chief.Workflows.ReadNow (approverNamed)
import Processes.Handover.Api (
    Cursor (..),
    LogPoint (..),
    PageNo (..),
    pagedBy,
    resumeCommand,
 )
import Processes.Hooks.Workflows.Slot (slotBinding, slotFor)
import Processes.RoadmapCommands.Api qualified as Roadmap (
    MergeGo (ByApprover),
    hubLines,
 )
import Run.Commands (resumeInit)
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
import Shared.Layout qualified as Layout
import Shared.Show (controlsEscaped, jsonText, utf8Bytes)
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
    eventRefText,
    runIdText,
 )
import Shared.Stored.StepArtifact (runFlowName)
import Shared.Stored.Words (tshow)

{- | The run's next step under the lock, no page looked for: records what is
due, then prints the advice, as 'shown' leaves it, or the ready list.
-}
stepHere ::
    (Shell es) =>
    Steps -> (Advice -> Advice) -> NextFormat -> Eff es (Either Failure Text)
stepHere steps shown format = do
    -- Read before the lock: GitHub may take its whole timeout.
    (facts, told) <- readFacts
    hub <- chiefsHub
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
                                (told <> gatherTold <> hub after.state)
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

{- | Where chief's roadmap stands and what each item needs next, in chief's own
run alone, from the run as the locked read gives it. What the log does not hold
is read here, without the lock: the sessions of the roadmap's starts and who
approves. Any other run has no hub, so its log is not replayed. A log that does
not replay has no starts: the locked read tells it.
-}
chiefsHub :: (Shell es) => Eff es (RunState -> [Text])
chiefsHub = runHere >>= maybe (pure noHub) hubOf
  where
    noHub = const []
    hubOf run =
        isFleet run >>= \case
            False -> pure noHub
            True -> do
                starts <-
                    either (const (pure mempty)) (startSessions . (.roadmap)) =<< replayedRun run
                -- An approver file that cannot be read stops no next: nobody is the strict case.
                go <-
                    either (\(_ :: IOException) -> Roadmap.ByApprover) mergeGoOf
                        <$> try approverNamed
                pure (linesOf go starts)
    linesOf go starts state
        | Fold.leadsFleet state =
            Roadmap.hubLines go state.roadmap starts (State.autonomousNow state)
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

{- | @state show <run:seq>@: any run's line in full, from any worktree. A
file's stored bytes, once the store checked they hash to its key, go out as
stored, in no encoding; any other line prints as "App.LineText" says. A file
whose bytes were not stored exits 3 and a line no run stores 4. A voided line
says so on stderr. In a run with a row this state cannot read, no line does, and
an agent's hand-back is not known. All but a file prints with its control
characters escaped, in pages, from the log as it was at the cursor, so a later
line changes no page.
-}
showLine ::
    (Shell es) => EventRef -> Maybe Cursor -> Eff es (Either Failure Text)
showLine ref cursor = runExceptT $ do
    end <- lift (LogPoint . genericLength <$> Log.rows ref.run)
    let at = maybe end (.at) cursor
        paged text = except $ do
            withinLog command ref.run end (Just at)
            pageOr
                command
                at
                cursor
                (Layout.Section Nothing (Text.lines (controlsEscaped text)) :| [])
        row = paged =<< ExceptT (storedRow ref)
    whole <-
        lift $
            either (const Nothing) (Just . Fold.unvoided . (.events))
                <$> Log.readUntil ref.run (Just at.seq)
    stored <- lift (storedLine ref)
    lift $
        traverse_
            (Console.err . ("state show: " <>) . (<> "\n"))
            (voidMark ref . snd =<< whole)
    case stored of
        Left unread -> maybe row paged (unreadText ref.run unread.eventType)
        -- A retired row is no line of the log, yet it is stored.
        Right NoSuchRun -> row
        Right NoSuchLine -> row
        Right (StoredLine line) -> case lineText line of
            AnArtifact artifact ->
                ExceptT (Bifunctor.first bytesUnstored <$> artifactBytes artifact) >>= \case
                    StoredUrl uri -> paged (uriText uri <> "\n")
                    StoredFile (Blob bytes) -> do
                        except (traverse_ (Left . pagedFile) cursor)
                        lift (Console.outBytes bytes $> "")
            InWords text -> paged text
            AnAgent spanId start -> paged (agentText spanId start whole)
            AsRow -> row
  where
    command = lineCommand ref
    pagedFile given =
        Failure
            BadInput
            (command (Just given))
            "a file goes out whole, as stored, in no pages"
            (pure (command Nothing))

-- | @state show <run>@: one page about any run, one that no longer replays too.
showSummary :: (Log :> es) => RunId -> Eff es (Either Failure Text)
showSummary run =
    fmap (summary . snd)
        <$> logUntil (noRunToShow run) (const (summaryCommand run)) run Nothing

-- | @state show <run> <part>@: a page of that part of any run, one that no longer replays too.
showPart ::
    (Log :> es) => RunId -> Part -> Maybe Cursor -> Eff es (Either Failure Text)
showPart run part cursor =
    logUntil (noRunToShow run) command run ((.at) <$> cursor) <&> \stored -> do
        (at, logged) <- stored
        pageOr command at cursor (partSections part logged)
  where
    command = partCommand run part

-- | 'noSuchRun' for @state show@, which also prints a run nobody names.
noRunToShow :: RunId -> Failure
noRunToShow =
    noSuchRunAnd ", and state show alone prints the worktree's run"

-- | The row of this seq as @state dump@ prints it, of any type or version.
storedRow :: (Log :> es) => EventRef -> Eff es (Either Failure Text)
storedRow ref =
    Log.rows ref.run <&> \case
        [] -> noLine "no such run in the run store"
        rows ->
            maybe
                (noLine "the run has no such line")
                (Right . dumpText . pure)
                (lookup ref.seq (zip [1 ..] rows))
  where
    noLine = Left . notThatLine ("line " <> eventRefText ref)

-- | No line, or none of the kind asked for: exit 4.
notThatLine :: Text -> Text -> Failure
notThatLine what why = Failure NotAnArtifact what why (pure "state resume")

-- | What an artifact line's artifact reads as from the store alone.
data StoredArtifact = StoredUrl Uri | StoredFile Blob

{- | The artifact a line names, read from the store: any run's, from any
worktree. A line that is no artifact is refused, exit 4, and a file as
'bytesUnstored' says.
-}
storedArtifact ::
    (Shell es) => EventRef -> Eff es (Either Failure StoredArtifact)
storedArtifact ref = Bifunctor.first refused <$> artifactOf ref
  where
    refused = \case
        LogUnread unread -> unreadRefusal ref.run unread
        NoArtifact why -> notThatLine ("artifact " <> eventRefText ref) why
        BytesUnstored file -> bytesUnstored file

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
    ExceptT (Bifunctor.first BytesUnstored <$> artifactBytes artifact)

-- | An artifact's URL or stored bytes, or the file whose bytes were not stored.
artifactBytes ::
    (Log :> es) => Artifact -> Eff es (Either FileRef StoredArtifact)
artifactBytes = \case
    Url _ uri -> pure (Right (StoredUrl uri))
    File file ->
        maybe (Left file.ref) (Right . StoredFile)
            <$> Log.blob file.ref.sha256

-- | A file whose bytes were not stored: exit 3.
bytesUnstored :: FileRef -> Failure
bytesUnstored file =
    Failure
        NotStored
        (pathText file.path)
        ( digestText file.sha256
            <> ", its bytes not stored: a transcript, or over the cap"
        )
        (pure ("read the file at " <> pathText file.path))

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

{- | @state report decisions --run <run> --pr@. It refuses a run the store does
not hold: a mistyped id would print "None logged." for a PR.
-}
decisionsBlock :: (Log :> es) => RunId -> Eff es (Either Failure Text)
decisionsBlock run =
    Log.exists run >>= \case
        False -> pure (Left (noSuchRun run))
        True -> Right <$> Log.decisionsBlock run

{- | @state resume [<run>] [--page <n>@<seq>]@: a page of the packet a fresh
agent takes the run up from, of the run named, else the run the session
(@STATE_SESSION@) is bound to, else the worktree's. With no cursor, page 1 of
the packet as the log stands: the seq it prints keeps the later pages there.
-}
resumedPage ::
    (Shell es) => Maybe RunId -> Maybe Cursor -> Eff es (Either Failure Text)
resumedPage named cursor = runExceptT $ do
    run <-
        maybe (except . maybe (Left noRun) Right =<< ExceptT resumedRun) pure named
    (at, input) <- ExceptT (resumeInput run ((.at) <$> cursor))
    except . pageOr (resumeCommand (Just run)) at cursor $
        Resume.packetSections input

-- | The page of a text the cursor names, else page 1 of it at this point of the log.
pageOr ::
    (Maybe Cursor -> Text) ->
    LogPoint ->
    Maybe Cursor ->
    NonEmpty Layout.Section ->
    Either Failure Text
pageOr command at cursor =
    Bifunctor.first (pastLastPage command asked) . pagedBy command asked
  where
    asked = fromMaybe Cursor {page = PageNo 1, at} cursor

{- | The run's packet as it was after this line of its log, else after its
last, and that line's seq ("App.Resume"), for @state resume@ and for each page
of a takeover ('takeoverAt'), read by 'logUntil'. Each child run's notes dir is
read from its first line alone, so a child's unreadable line refuses nothing here.
-}
resumeInput ::
    (Shell es) =>
    RunId -> Maybe LogPoint -> Eff es (Either Failure (LogPoint, Resume.Input))
resumeInput run point = runExceptT $ do
    (end, logged) <-
        ExceptT (logUntil (noSuchRun run) (resumeCommand (Just run)) run point)
    (_, state) <-
        except
            (Bifunctor.first (maybe id (cutUnreplayed run) point) (replayed run logged))
    beside <- lift (besideOf state logged)
    -- Cut here too: a line logged since the first read is none of this packet's.
    rows <- genericTake end.seq <$> lift (Log.rows run)
    pure (end, packetInput beside rows state logged)

-- | A log cut after this line that does not replay: the whole one may, as a later line can void the one refused.
cutUnreplayed :: RunId -> LogPoint -> Failure -> Failure
cutUnreplayed run point refusal =
    refusal
        { what = refusal.what <> " up to line " <> tshow point.seq
        , fixes = pure (resumeInit run)
        }

pastLastPage :: (Maybe Cursor -> Text) -> Cursor -> PageNo -> Failure
pastLastPage command asked total =
    Failure
        BadInput
        (command Nothing <> " has no page " <> tshow asked.page.no)
        ("its last page is " <> tshow total.no)
        (pure (command (Just asked {page = PageNo 1})))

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
