-- | A run opened: @state init@, a run taken over, moved or reopened, and the child of a spawn.
module App.Shell.Init (
    initRun,
    placeRefused,
    takeOverRun,
    relocatedIf,
    moveRun,
    reopenedFirst,
) where

import App.Command (
    CommandRefusal (..),
    InitArgs (..),
    Origin (..),
    pathWord,
    untargetedReview,
 )
import App.Shell.Artifacts (keptFiles)
import App.Shell.Commit (
    Loaded (..),
    Plan (..),
    Stamp (..),
    Unplanned (..),
    commit,
    explainIn,
    keptLines,
    nextAsk,
    nextLine,
    now,
    record,
    stamped,
    unlogged,
 )
import App.Shell.Here (
    cdLine,
    isWorktree,
    newRunId,
    noStateHome,
    originRepoHere,
    ownWorktree,
    ownWorktreeAdded,
    runDeadline,
    stateHomeHere,
    toolsOffered,
    topPath,
    worktreeAt,
 )
import App.Shell.OnRun (
    holds,
    noRun,
    onLog,
    onLogAt,
    onRun,
    orNoRun,
    orNoSuchRun,
 )
import App.Shell.PlanOf (retryPlan)
import App.Shell.Program (Shell)
import App.Shell.Reading (resumePacket)
import App.Shell.Replay (heldIn, logsOf, placedStates, runAt, worktreeOf)
import App.Store.Log (Log, eventsOnly)
import App.Store.Log qualified as Log
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor (bimap)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (for_, toList)
import Data.Functor (($>), (<&>))
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (absurd)
import Effectful (Eff, (:>))
import Engine.Graph.Graph (OpenGraph (..))
import Engine.Graph.Stored.Step.Fuel (Outcome (LevelSet))
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (stopText)
import Engine.Run.Stored.Child (Child (..))
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Parent (..),
    Principal (..),
 )
import Engine.Run.Stored.Principal qualified as Ask (Op (..))
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (GoalInstruction),
    NoteEvent (..),
 )
import Facts.Workgraph.Api (Retrying (..), WorkgraphEvent (..))
import Facts.Workgraph.Api qualified as Event (WorkgraphEvent (..))
import Facts.Workgraph.Api qualified as Task
import Processes.Hooks.Api (ParentChild (..), renderBinding)
import Processes.Hooks.Api qualified as Hook
import Processes.Steps.Api qualified as Steps
import Run.Catalog (outcome)
import Run.Commands (reopenInit, resumeInit)
import Run.Event (Envelope (..), Event (..), Source (..))
import Run.Fold qualified as Fold
import Run.Lifecycle qualified as Lifecycle
import Run.Place (Relocation (Moves, Stays), relocate)
import Run.Place qualified as Place
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Stored.Artifact (
    AbsPath,
    Blob (..),
    FileArtifact (..),
    FileRef (..),
    absPathText,
    pathText,
 )
import Shared.Stored.FlowName (defaultLed, fixedFuel, flowKind, flowText)
import Shared.Stored.Fuel (Fuel)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.StepArtifact (
    PlanCall (ChildConfirms, ParentDecided),
    RunFlow (..),
    Shape (..),
    Task (..),
    TaskId,
    runFlowName,
    shellPathText,
    shellWord,
    taskIdText,
 )
import Shared.Stored.Text (OneLine, Verbatim, oneLineText)
import System.FilePath (equalFilePath, takeDirectory)

{- | @state init@: idempotent, as a retried brief runs it again: the live
run in these notes at this worktree, or at its own ('Place.childWorktree'),
resumes. A child names its parent's run, which must exist before this one
starts. A worktree holds one live run: init places one beside another
('Place.place') in a worktree of its own, or refuses it, deciding under the
store's write lock over the live runs it reads there, so two inits at once
never both start.

On success it prints two lines, the second the interface a hook parses,
the run's binding ('renderBinding'), then, for a run in a worktree of its
own, the @cd@ to it, where every later command runs:

> started <id>            (or: resumed <id>)
> run <id>
> cd <its worktree>
-}
initRun :: (Shell es) => FilePath -> InitArgs -> Eff es (Either Failure Text)
initRun here args = do
    -- Every read before the first write, the first refusal told.
    inThese <- placedStates <$> (logsOf =<< Log.inNotes notes)
    began <- startOf args
    repo <- originRepoHere
    home <- stateHomeHere
    budget <- runDeadline
    offered <- toolsOffered
    runExceptT $ do
        worktree <- except (topPath here)
        Begin {principal, flow, fuel} <- except began
        deadline <- except budget
        held <- except (heldByNotes notes home worktree inThese)
        lift (FileSystem.createDirectory notes)
        stamp <- lift now
        (verb, run, at) <- case held of
            -- A retry after the parent's spawned or the worktree's add failed does it now.
            Just (run, at) -> pure ("resumed", run, at)
            Nothing -> do
                fresh <- lift newRunId
                let start at =
                        Start
                            { flow
                            , notes = notes
                            , principal
                            , interface = interfaceOf principal <> offered
                            , worktree = at
                            , repo
                            , deadline
                            }
                at <-
                    ExceptT $
                        startedAt
                            here
                            stamp
                            fresh
                            (placed principal worktree (ownWorktree home fresh))
                            (firstEvents args.goal fuel . start)
                pure ("started", fresh, at)
        -- Its own worktree added before the parent takes the child, as the parent's spawned names it.
        next <-
            if Just at == ownWorktree home run
                then cdLine at <$ ExceptT (ownWorktreeAdded at stamp.head)
                else pure nextLine
        -- The run line only once the parent took the child: a refused child binds nothing.
        ExceptT (takenBy principal run at)
        pure (runLines verb run <> next)
  where
    notes = shellPathText args.notes
    -- Where the new run starts, by 'Place.place': its own worktree needs the kernel's directory.
    placed principal worktree own held = case Place.place principal held of
        Place.Here -> Right worktree
        Place.Own -> maybe (Left noStateHome) Right own
        Place.Refuse holder -> Left (initRefused principal ("--notes " <> Text.pack notes) holder)

{- | The live run in these notes at this worktree or at its own, and where it
works; none where they are free. The refusal names the run that keeps them:
one live elsewhere, or one that ended here.
-}
heldByNotes ::
    FilePath ->
    Maybe Place.StateHome ->
    AbsPath ->
    [(RunState, Lifecycle.Standing, AbsPath)] ->
    Either Failure (Maybe (RunId, AbsPath))
heldByNotes notes home worktree runs =
    case ( [(state, at) | (state, Lifecycle.RunActive, at) <- runs, atThis state at]
         , [(state, at) | (state, Lifecycle.RunActive, at) <- runs, at /= worktree]
         , [ (state, refusal)
           | (state, standing, at) <- runs
           , atThis state at
           , Just refusal <- [Place.ended state.run standing]
           ]
         ) of
        ((state, at) : _, _, _) -> Right (Just (state.run, at))
        -- Live elsewhere: init --resume takes it over, in its worktree while that is one, else here.
        ([], (state, at) : _, _) ->
            Left
                ( Failure
                    BadInput
                    ("--notes " <> Text.pack notes)
                    ("unfinished run " <> runIdText state.run <> " keeps them in " <> pathText at)
                    (pure (resumeInit state.run))
                )
        -- One that ended leaves its notes to no other start here: a 10x's next round gives its engineer a fresh dir.
        ([], [], (state, refusal) : _) ->
            Left
                ( placeRefused
                    ("--notes " <> Text.pack notes <> ", run " <> runIdText state.run)
                    refusal
                )
        ([], [], []) -> Right Nothing
  where
    atThis state at = at == worktree || Just at == ownWorktree home state.run

{- | What the kernel itself offers a run of this principal. A subagent has no
wakes, notifications or background of its own (#351 s4). Hooks run in it, but
a child's hand-back is its own state's to record in the parent.
-}
interfaceOf :: Principal -> Set Ask.Op
interfaceOf = \case
    ByUser _ -> Set.fromList [Ask.AskUser, Ask.Await, Ask.Notify, Ask.Hooks, Ask.Background]
    ByRole {} -> Set.empty
    ByCaller _ -> Set.empty

{- | The new run's first events. The goal is the user's first instruction. The
run starts at its root's Fuel step: a Fuel given takes it at once.
-}
firstEvents :: Maybe Verbatim -> Maybe Fuel -> Start -> [Event]
firstEvents goal fuel start =
    concat
        [ [OfEngine (Started start)]
        , [ OfNote (Instructed (Instruction GoalInstruction text Nothing) Nothing)
          | text <- toList goal
          ]
        , [Took mempty (outcome (LevelSet level)) | level <- toList fuel]
        ]

{- | The new run's first events written, where the live runs beside it, read
under the store's write lock, leave it a place; its worktree is returned.
-}
startedAt ::
    (Shell es) =>
    FilePath ->
    Stamp ->
    RunId ->
    (Maybe Place.Held -> Either Failure AbsPath) ->
    (AbsPath -> [Event]) ->
    Eff es (Either Failure AbsPath)
startedAt here stamp fresh placed events =
    Log.appendingBeside (Log.PlacedAt here) fresh $ \others -> \case
        Right Log.Logged {rows = 0} -> case placed (Place.heldBy fresh (heldIn others)) of
            Right at ->
                (eventsOnly (zipWith (stamped stamp Cli fresh) [1 ..] (events at)), Right at)
            Left failure -> (eventsOnly [], Left failure)
        -- Eight random hex digits may meet a run of the same id.
        _ ->
            ( eventsOnly []
            , Left
                ( Failure
                    Outage
                    ("run id " <> runIdText fresh)
                    "another run in the store has it"
                    (pure "retry the same state init")
                )
            )

-- | The started child told to the parent task that spawned it; nothing for any other run.
takenBy ::
    (Shell es) => Principal -> RunId -> AbsPath -> Eff es (Either Failure ())
takenBy principal run at = case principal of
    ByRole parent _ _ -> case parent.link of
        InFan task -> spawnedIn parent.run run task (absPathText at)
        -- No fan-out to tell: the store's runs.parent links it.
        Direct -> pure (Right ())
    ByUser _ -> pure (Right ())
    ByCaller _ -> pure (Right ())

{- | Why a run may not start at this worktree another live run holds: a
child of another parent is told where it gets one of its own.
-}
initRefused :: Principal -> Text -> Place.Held -> Failure
initRefused principal what held = case principal of
    ByRole parent _ _ ->
        Failure
            BadInput
            what
            (holds held)
            ( pure
                ( "run this init from run "
                    <> runIdText parent.run
                    <> "'s worktree, where its child gets a worktree of its own, or from a worktree no run holds"
                )
            )
    ByUser _ -> placeRefused what (Place.HeldBy held)
    ByCaller _ -> placeRefused what (Place.HeldBy held)

{- | Why a run may not work at this worktree, with the fix: the one builder
of the refusals of init, init --resume and move, told of what the call
named: an init's notes dir, the run taken over, a move's target.
-}
placeRefused :: Text -> Place.Refusal -> Failure
placeRefused what = \case
    Place.Stopped run stop ->
        Failure
            BadInput
            what
            ("it stopped: " <> stopText stop <> ", so it works in no worktree")
            (pure (reopenInit run "\"<why>\"" <> " takes it over where it stopped"))
    Place.Finished ->
        Failure
            BadInput
            what
            "it finished, so it works in no worktree"
            (pure "state init --notes <a new dir> starts a new run")
    Place.HeldBy held ->
        Failure
            BadInput
            what
            (holds held)
            (pure "state next goes on with it, or state stop <reason> <why> ends it")

{- | @state init --resume <run>@: the run taken over, a stopped one reopened
when @--reopen@ says why ('relocated'). It stays at the worktree its log
places it in while that still is one, which the @cd@ line names, whichever
worktree the caller is in: only @state move@ moves a run whose worktree
stands. A run whose worktree is gone moves to this one, but a child's own
worktree under the state home is told how to add it back. Then its
registered files the notes dir lost are restored ('restored'), its run line
printed, which binds the caller ('Hook.bindOf'), then its resume packet and
the run line again: the bind survives a @head@ or a @tail@ of the long
output.
-}
takeOverRun ::
    (Shell es) => RunId -> Maybe Text -> FilePath -> Eff es (Either Failure Text)
takeOverRun run reopen here = do
    own <- (`ownWorktree` run) <$> stateHomeHere
    at <-
        onLog
            (\_ loaded -> ([], Right (worktreeOf loaded.state.start loaded.logged)))
            run
    case at of
        Right placed ->
            isWorktree placed >>= \case
                True -> takenOver (Right placed) (cdLine placed)
                False | Just placed == own -> pure (Left (ownGone placed))
                False -> takenOverHere
        Left _ -> takenOverHere
  where
    takenOverHere = takenOver (topPath here) ""
    takenOver top cd = runExceptT $ do
        loaded <-
            ExceptT . relocated ("run " <> runIdText run) run reopen =<< except top
        files <- lift (restored loaded)
        text <- ExceptT (resumePacket (Just run) Nothing)
        pure
            (runLines "resumed" run <> files <> cd <> text <> renderBinding run <> "\n")
    ownGone path =
        Failure
            BadInput
            ("run " <> runIdText run)
            ("its own worktree " <> pathText path <> " is gone")
            -- Git still records a worktree whose directory was deleted, and refuses its path until pruned.
            ( pure
                ( "git worktree prune && git worktree add --detach "
                    <> pathWord (absPathText path)
                    <> ", then "
                    <> maybe (resumeInit run) (reopenInit run . shellWord) reopen
                )
            )

-- | What init prints of its run: the verb and the run, then the binding line a hook parses ('Hook.bindOf').
runLines :: Text -> RunId -> Text
runLines verb run =
    Text.unlines [verb <> " " <> runIdText run, renderBinding run]

{- | The run placed at this worktree, under the store's write lock over the
live runs there ('relocate'): reopened first when a why is given, then its
move logged when it was elsewhere, in one append. The fold alone refuses a
reopen: of a run that did not stop, or that finished. Its log as it was
before.
-}
relocated ::
    (Shell es) =>
    Text -> RunId -> Maybe Text -> AbsPath -> Eff es (Either Failure Loaded)
relocated what run reopen top =
    fmap (either absurd id) <$> relocatedIf (const (Right ())) what run reopen top

{- | 'relocated', if this check of the run's log allows it, read under the same
lock: its refusal is the inner one, and logs nothing.
-}
relocatedIf ::
    (Shell es) =>
    (Loaded -> Either refusal ()) ->
    Text ->
    RunId ->
    Maybe Text ->
    AbsPath ->
    Eff es (Either Failure (Either refusal Loaded))
relocatedIf check what run reopen top = do
    repo <- FileSystem.inDirectory (absPathText top) originRepoHere
    onLogAt
        top
        ( \held stamp loaded -> case check loaded of
            Left refusal -> ([], Right (Left refusal))
            Right () -> fmap Right <$> moved repo held stamp loaded
        )
        run
        <&> orNoSuchRun run
  where
    moved repo held stamp loaded =
        case commit stamp loaded (map (Cli,) reopening) of
            Left refusal ->
                (loaded <$)
                    <$> record stamp loaded [] (Left (Refusing (StepRefused (Steps.ByFold refusal))))
            Right (_, reopened) ->
                case relocate
                    run
                    (State.standingOf reopened.state)
                    (worktreeOf loaded.state.start loaded.logged)
                    top
                    held of
                    Stays -> logging reopening
                    Moves -> logging (reopening <> [OfEngine (WorktreeMoved top repo)])
                    Place.Refused refusal -> ([], Left (placeRefused what refusal))
      where
        reopening = maybe [] (pure . OfEngine . Reopened) reopen
        logging events =
            (loaded <$)
                <$> record stamp loaded (repeat Cli) (Right (Plan events (\_ _ -> mempty)))

{- | The files the run registered under its notes dir, of a kind that keeps
its bytes, each written from its newest snapshot where the notes dir lacks
it: a file there wins, as it may be newer. Each restored is named.
-}
restored :: (Shell es) => Loaded -> Eff es Text
restored loaded = do
    FileSystem.createDirectory notes
    Text.concat <$> traverse restore files
  where
    notes = loaded.state.start.notes
    files =
        filter
            (equalFilePath notes . takeDirectory . absPathText . (.ref.path))
            (keptFiles loaded.logged)
    restore file =
        Log.blob file.ref.sha256 >>= \case
            Nothing -> pure ""
            Just (Blob bytes) ->
                FileSystem.writeNew (absPathText file.ref.path) bytes <&> \case
                    True -> "restored " <> pathText file.ref.path <> "\n"
                    False -> ""

{- | @state move@: the worktree's run moves to the worktree the directory is
in, as a run started in the wrong worktree must. Its notes stay, so the
parent's and the children's logs still name them; the parent's record of the
child's worktree goes stale, which nothing reads. Only the move is logged:
hooks and commands find the run where the store places it.
-}
moveRun :: (Shell es) => FilePath -> FilePath -> Eff es (Either Failure Text)
moveRun here target = do
    -- Every read before the first write, the first refusal told.
    run <- runAt here
    to <- worktreeAt target
    runExceptT $ do
        moving <- except (maybe (Left noRun) Right run)
        toTop <- except (topPath =<< elsewhere =<< to)
        ExceptT (relocated (Text.pack target) moving Nothing toTop)
            $> "moved "
                <> runIdText moving
                <> " to "
                <> pathText toTop
                <> "\n"
                <> nextLine
  where
    elsewhere toTop
        | equalFilePath toTop here =
            Left
                ( Failure
                    BadInput
                    (Text.pack target)
                    "it is this worktree, which holds the run already"
                    (pure "state next")
                )
        | otherwise = Right toTop

{- | The child's @spawned@, appended to its parent's log under the parent's
lock, by an id hashed from both runs: a retried init appends it once. Its
task is named beside the parent's breakdown that holds it.
-}
spawnedIn ::
    (Shell es) =>
    RunId -> RunId -> ChildTask TaskId -> FilePath -> Eff es (Either Failure ())
spawnedIn parent child task worktree =
    Monad.void
        <$> onLog
            ( \stamp run ->
                record
                    stamp
                    run
                    [source]
                    ( unlogged
                        ( Bifunctor.bimap
                            (explainIn run.g run.state)
                            (\ref -> Plan [OfWorkgraph (Spawned (Child child ref worktree))] (\_ _ -> mempty))
                            (traverse (Fold.taskRefIn run.state) task)
                        )
                    )
            )
            parent
  where
    source = Hook.childSpawnedSource ParentChild {parent, child}

{- | A reopen's first write: the child's @reopened@, before the lead's
records of it, as init writes the child before its parent ('spawnedIn').
The lead's plan is folded first, unwritten, so one it refuses writes
nothing. Keyed on both runs and the child's stop, a rerun after a crash
writes it once and goes on to the lead's records. A reopen that already
holds writes nothing here.
-}
reopenedFirst :: (Shell es) => TaskId -> OneLine -> Eff es (Either Failure ())
reopenedFirst task why = runExceptT $ do
    target <-
        ExceptT (orNoRun <$> onRun (\stamp run -> ([], reopenTarget stamp run)))
    for_ target $ \(parent, child) -> ExceptT (onLog (childReopened parent) child)
  where
    reopenTarget stamp run = do
        plan <- retryPlan run.state (nextAsk run) task Reopen why
        Bifunctor.bimap
            (explainIn run.g run.state)
            ( const
                ( listToMaybe
                    [ (run.state.run, child)
                    | OfWorkgraph (Event.Resumed child _) <- plan.events
                    ]
                )
            )
            (commit stamp run (map (Cli,) plan.events))
    childReopened parent stamp run =
        record
            stamp
            run
            [ Hook.childReopenedSource
                ParentChild {parent, child = run.state.run}
                (lastStop (keptLines run))
            ]
            (Right (Plan [OfEngine (Reopened (oneLineText why))] (\_ _ -> mempty)))
            <&> (() <$)
    lastStop logged =
        listToMaybe
            (reverse [line.seq | line <- logged, OfEngine (Stopped _) <- [line.event]])

-- | Who starts a run, its flow, and the Fuel given it: a child's task gives one, the 10x's is fixed, a user's other run takes one at its Fuel step.
data Begin = Begin
    { principal :: Principal
    , flow :: RunFlow
    , fuel :: Maybe Fuel
    }

{- | Who starts the run, and its flow: a child runs its task's flow, at its
task's Fuel, the task read from the parent's log.
-}
startOf :: (Shell es) => InitArgs -> Eff es (Either Failure Begin)
startOf args = case args.origin of
    FromUser shape -> pure (Right (atFixedFuel (ByUser shape)))
    FromCaller shape -> pure (Right (atFixedFuel (ByCaller shape)))
    FromParent parent ->
        runExceptT $ do
            ExceptT (parentStarts parent)
            ExceptT $
                onLog (\_ run -> ([], childStart parent args.flow run.g run.state)) parent.run
  where
    atFixedFuel principal = atItsFuel principal (namedOrDefault args.flow)

-- | The flow an init names, else the default one.
namedOrDefault :: Maybe RunFlow -> RunFlow
namedOrDefault = fromMaybe (Leads defaultLed)

-- | A run that settles its own Fuel, unless its flow fixes one.
atItsFuel :: Principal -> RunFlow -> Begin
atItsFuel principal flow = Begin principal flow (fixedFuel (runFlowName flow))

-- | The parent run must have started.
parentStarts :: (Log :> es) => Parent -> Eff es (Either Failure ())
parentStarts parent =
    Log.exists parent.run <&> \case
        True -> Right ()
        False ->
            Left
                ( Failure
                    BadInput
                    ("--parent " <> runIdText parent.run)
                    "no such run in the run store"
                    (pure initLineFix)
                )

{- | The child's principal, its flow and its Fuel. A fan-out's child takes
its task's shape, flow and Fuel. A child with no task, of a parent at the
fork of @route.delegate@, is handed the request whole: its plan is
the parent's, so it runs on past confirm. Else it is a direct child, of a
parent at no fan-out. Either opens its own PR, runs the flow named (else the
default) and settles its own Fuel; a direct child its plan too, as a user's
run does.
-}
childStart ::
    Parent -> Maybe RunFlow -> OpenGraph -> RunState -> Either Failure Begin
childStart parent named g state = case parent.link of
    InFan (Tasked taskId) -> do
        task <- childTask g taskId state
        flow <- childFlow named task
        Right (Begin (ByRole parent task.shape task.plan) flow (Just task.fuel))
    InFan Untasked -> taskless
    Direct -> taskless
  where
    -- A child naming no task: the parent's position decides its link.
    taskless = case (Fold.forkingAt g state, State.fanAt state.at) of
        (Just _, _) -> untasked (InFan Untasked) ParentDecided
        (Nothing, Just _) ->
            Left
                ( Failure
                    BadInput
                    ("--parent " <> runIdText parent.run)
                    "its run is at a fan-out: a child takes one of its tasks"
                    (pure initLineFix)
                )
        (Nothing, Nothing) -> untasked Direct ChildConfirms
    untasked link plan =
        Right
            ( atItsFuel
                (ByRole (Parent parent.run link) OwnPr plan)
                (namedOrDefault named)
            )

-- | The parent's task the child runs: the parent must have it in a breakdown.
childTask :: OpenGraph -> TaskId -> RunState -> Either Failure Task
childTask g taskId state = maybe (Left notOne) (Right . (.held)) (Fold.taskHolder state taskId)
  where
    notOne =
        Failure
            BadInput
            ("--task " <> taskIdText taskId)
            ( explainIn
                g
                state
                (State.FanRefused (Task.WorkRefused (Work.ChildGraph (Work.Unknown taskId))))
            ).why
            (pure initLineFix)

{- | The task's flow; a @--flow@ named must be that one, and a review
task's names what it reviews.
-}
childFlow :: Maybe RunFlow -> Task -> Either Failure RunFlow
childFlow named task = case named of
    Nothing -> bimap untargetedReview Leads (flowKind task.flow)
    Just asked
        | runFlowName asked == task.flow -> Right asked
        | otherwise ->
            Left
                ( Failure
                    BadInput
                    ("--flow " <> flowText (runFlowName asked))
                    ( "task "
                        <> taskIdText task.id
                        <> " runs the "
                        <> flowText task.flow
                        <> " flow"
                    )
                    ( pure
                        ( "state brief "
                            <> flowText task.flow
                            <> " --task "
                            <> taskIdText task.id
                            <> ", in the parent's worktree, prints the init line"
                        )
                    )
                )

initLineFix :: Text
initLineFix = "state brief engineer, in the parent's worktree, prints the init line"
