{- | What the e2e specs drive the binaries through: 'Act' and 'drive', the
runs they set up, and the paths they walk.
-}
module App.E2E.Drive (
    workerAt,
    childEngineer,
    relaySuccessor,
    handedOverLaunchedApart,
    bridgeWorktree,
    relayedTenX,
    relayedTenXFrom,
    handedOverTenX,
    ownRepoRun,
    relayWorktreeOf,
    claudeWorktree,
    lawRuns,
    tenXAtFanOut,
    Stopped (..),
    stoppedChildren,
    reopenOf,
    fleetRun,
    openRows,
    flowRun,
    childRun,
    childOn,
    startedApart,
    directChild,
    childAtWork,
    childQuestion,
    Tree (..),
    treeOfRuns,
    brokenDown,
    brokenDownTo,
    briefedChild,
    briefedInit,
    briefedLine,
    childRunForks,
    reachingFork,
    initLineRunsIn,
    fixOf,
    followed,
    askedQid,
    writtenPlan,
    taskAdd,
    relay,
    Act (..),
    spawnsOnPrompt,
    drive,
    driveOn,
    startAt,
    pipedBack,
    reviewedIn,
    strictlyReviewed,
    strictlyAtPlan,
    Subagent (..),
    workedThrough,
    spawnBoundWith,
    contextHandover,
    researched,
    toImplement,
    atImplement,
    toSliceStep,
    throughDerisk,
    refinePasses,
    toSimplifyPr,
    balancedPath,
    balancedTranscript,
    cleanPath,
    cleanTranscript,
    lowPath,
    lowTranscript,
    roundPath,
    roundUrlString,
    atReview,
    childRound,
    reviewRound,
    fixSlice,
    fixed,
) where

import App.E2E.Harness
import App.Show qualified as View
import App.Testlib.World (
    childHandback,
    keeping,
    oneSliceTranscript,
    ownWorktreeNamed,
    plantedReviewers,
    ready,
    reviewed,
    reviewerRole,
    simplified,
 )
import Control.Monad (void)
import Data.Aeson (Value (Null))
import Data.Foldable (for_, traverse_)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Traversable (for)
import Engine.Graph.Flow (qualify)
import Engine.Graph.Graph (Node (At), OpenGraph (..), Place (..), placeName)
import Engine.Graph.Stored.AgentRole (AgentRole)
import Engine.Graph.Stored.StateName (stateNameText)
import Facts.Workgraph.Api (breakdownName, fanOuts)
import Run.Fold qualified as Fold
import Run.Role (graphOf, runnerRole)
import Run.State qualified as State
import Run.Testlib.RunGen (refinedTranscript)
import Shared.List (lastMaybe)
import Shared.Stored.FlowName (FlowName (..))
import Shared.Stored.StepArtifact (Task (flow))
import Shared.Testlib.TaskFixtures (breakdownArgs, plainTask, taskAddArgs)
import System.Directory (createDirectory, doesDirectoryExist)
import System.Environment (getEnv)
import System.FilePath ((</>))
import Test.Hspec (expectationFailure, shouldReturn, shouldSatisfy)

{- | This agent spawns a researcher @w@, bound by the spawn's PostToolUse, which
hands back its report; every hook fires in the repo's worktree. What the
hand-back's hook replied.
-}
workerAt :: FilePath -> Repo -> Value -> Text -> IO [Text]
workerAt hookBin repo agent w = do
    spawnBound hookBin repo agent "researcher" w
    hooked
        hookBin
        repo
        "handback"
        (reportedBy repo (worker w "researcher") researched)

{- | A 10x run at its fan-out in the repo's worktree, and the engineer @e1@ it
spawned for task @t1@, whose hooks fire in the 10x's worktree: it ran its
brief's @cd <w1> && state init ...@ there, its notes in @n1@. The engineer,
and its worktree @w1@.
-}
childEngineer :: FilePath -> FilePath -> Repo -> IO (Value, Repo)
childEngineer bin hookBin repo = do
    parent <- tenXAtFanOut bin repo
    -- Inside the parent's checkout, as Claude Code puts a worktree: a path prefix of none.
    w1 <- worktreeAt repo (claudeWorktree repo.work "w1") "w1"
    let engineer = worker "e1" "engineer"
    _ <-
        initBound
            bin
            hookBin
            repo
            engineer
            w1
            ["--notes", repo.root </> "n1", "--parent", Text.unpack parent, "--task", "t1"]
    pure (engineer, w1)

-- | What a launcher asks before it starts a successor.
relaySuccessor :: [String]
relaySuccessor =
    [ "relay"
    , "successor"
    , "--tmux-session"
    , "r1"
    , "--platform"
    , "linux"
    ]

{- | A run in the repo's worktree, handed over, whose lead was launched in a
worktree apart: that worktree.
-}
handedOverLaunchedApart :: FilePath -> FilePath -> Repo -> IO Repo
handedOverLaunchedApart bin hookBin repo = do
    launched <- worktreeAt repo (repo.root </> "launched") "launched"
    _ <-
        initBound
            bin
            hookBin
            launched
            Null
            repo
            ["--notes", repo.notes, "--goal", "ship it"]
    _ <- called bin repo contextHandover
    pure launched

{- | A worktree of the repo where Claude Code's remote control puts one for
a session, @<repo>/.claude/worktrees/bridge-<session>@: that worktree.
-}
bridgeWorktree :: Repo -> IO Repo
bridgeWorktree repo =
    worktreeAt repo (claudeWorktree repo.work "bridge-cse_x") "bridge-cse_x"

{- | A 10x run in a repo of its own, as @~/.10x/<run>@ is, its lead
launched in a bridge worktree of the repo, relayed once: its repo and the
relay worktree its successor starts in, in the repo.
-}
relayedTenX :: FilePath -> FilePath -> Repo -> IO (Repo, FilePath)
relayedTenX bin hookBin repo =
    relayedTenXFrom bin hookBin repo =<< bridgeWorktree repo

-- | 'relayedTenX', its lead launched in this folder instead.
relayedTenXFrom :: FilePath -> FilePath -> Repo -> Repo -> IO (Repo, FilePath)
relayedTenXFrom bin hookBin repo launched = do
    (tenX, run) <- handedOverTenXFrom bin hookBin repo launched
    let relayDir = relayWorktreeOf repo run
    relayed <- called bin tenX relaySuccessor
    relayed `shouldSatisfy` elem ("successor dir: " <> Text.pack relayDir)
    pure (tenX, relayDir)

{- | A 10x run in a repo of its own, as @~/.10x/<run>@ is, its lead
launched in a bridge worktree of the repo, handed over: its repo, the
bridge and its id.
-}
handedOverTenX :: FilePath -> FilePath -> Repo -> IO (Repo, Repo, Text)
handedOverTenX bin hookBin repo = do
    bridge <- bridgeWorktree repo
    (tenX, run) <- handedOverTenXFrom bin hookBin repo bridge
    pure (tenX, bridge, run)

-- | 'handedOverTenX', its lead launched in this folder instead.
handedOverTenXFrom :: FilePath -> FilePath -> Repo -> Repo -> IO (Repo, Text)
handedOverTenXFrom bin hookBin repo launched = do
    (tenX, run) <- ownRepoRun bin hookBin repo launched ["--goal", "ship it"]
    _ <- called bin tenX contextHandover
    pure (tenX, run)

{- | A run started with these options in a repo of its own, as @~/.10x/<run>@
is, its lead @s1@ launched in this folder: its repo and its id.
-}
ownRepoRun ::
    FilePath -> FilePath -> Repo -> Repo -> [String] -> IO (Repo, Text)
ownRepoRun bin hookBin repo launched options = do
    let own = repo {work = repo.root </> "tenx"}
    createDirectory own.work
    git own ["init", "-q"]
    run <-
        initBound bin hookBin launched Null own (["--notes", own.work] <> options)
    pure (own, run)

-- | The relay's own worktree of the run in the repo, @<repo>/.claude/worktrees/relay-<run>@.
relayWorktreeOf :: Repo -> Text -> FilePath
relayWorktreeOf repo run = claudeWorktree repo.work ("relay-" <> Text.unpack run)

-- | Where Claude Code puts a worktree of this name in the repo with this top.
claudeWorktree :: FilePath -> FilePath -> FilePath
claudeWorktree top name = top </> ".claude" </> "worktrees" </> name

{- | The runs the projection law holds on, each set up in a fresh repo: an
engineer's that ran its path, with a gap and a stopgap, and a 10x's at its
fan-out, with tasks.
-}
lawRuns :: [(String, FilePath -> Repo -> IO ())]
lawRuns =
    [
        ( "an engineer run"
        , \bin repo -> do
            -- A stopgap is work, which a finished run refuses; a gap logs.
            _ <-
                drive
                    bin
                    repo
                    (Record ["stopgap", "a.b", "\"x\"", "--reason", "r"] : balancedPath)
            void
                ( called
                    bin
                    repo
                    ["record", "gap", "--source", "harness", "the plan step was slow"]
                )
        )
    , ("a 10x run at its fan-out", \bin repo -> void (tenXAtFanOut bin repo))
    ]

{- | A 10x run at its fan-out with tasks @t1@ and @t2@, @t2@ depending on
@t1@; the run's id.
-}
tenXAtFanOut :: FilePath -> Repo -> IO Text
tenXAtFanOut bin repo = do
    run <- flowRun bin repo "10x"
    for_
        (brokenDownTo [plainTask "t1" [], plainTask "t2" ["t1"]])
        (called bin repo)
    pure run

-- | A child of a lead: its task, its worktree, its run's id, and its next action before it stopped.
data Stopped = Stopped {task :: Text, at :: Repo, run :: Text, going :: [Text]}

{- | A 10x lead shaped like 168e3d54 once its session died: an engineer
worker spawned on the lead and a child run per task, the lead's session
restarted, each child stopped to re-plan, then the lead stopped and
reopened. The lead's id and its stopped children.
-}
stoppedChildren ::
    FilePath -> FilePath -> Repo -> [Text] -> IO (Text, [Stopped])
stoppedChildren bin hookBin repo tasks = do
    parent <- flowRun bin repo "10x"
    for_
        (brokenDownTo [plainTask task [] | task <- tasks])
        (called bin repo)
    children <- for tasks $ \task -> do
        let engineer = "e-" <> task
        spawnBound hookBin repo Null "engineer" engineer
        at <- worktree repo ("w-" <> Text.unpack task)
        run <- childRun bin at parent ("n-" <> Text.unpack task) task
        Stopped task at run <$> called bin at ["next"]
    _ <- hooked hookBin repo "resume" (sessionFrom "resume" repo)
    for_ children $ \child -> called bin child.at ["stop", "replan", "the", "lead", "died"]
    _ <- called bin repo ["stop", "replan", "the", "lead", "died"]
    _ <-
        called
            bin
            repo
            ["init", "--resume", Text.unpack parent, "--reopen", "a new epic goes on"]
    pure (parent, children)

-- | The lead's reopen of this task's stopped child.
reopenOf :: Text -> [String]
reopenOf task = ["retry", Text.unpack task, "--reopen", "--why", "the plan holds"]

-- | A fleet run of the user's, bound by the session @s1@.
fleetRun :: FilePath -> FilePath -> Repo -> IO Text
fleetRun bin hookBin repo =
    leadRun bin hookBin repo ["--flow", "fleet"]

{- | The rows of this kind that @state chief open@ prints for the session @s1@,
which leads the fleet run. It exits 1 here, as no @CHIEF_SESSIONS@ tells the
live sessions, and its other rows hold.
-}
openRows :: FilePath -> Repo -> Text -> IO [[Text]]
openRows bin repo kind =
    filter ((== [kind]) . take 1) . map (Text.splitOn "\t") . (.out)
        <$> state bin (exporting "STATE_SESSION" "s1" repo) ["chief", "open"]

-- | A run of this flow in the repo's own notes; its id.
flowRun :: FilePath -> Repo -> String -> IO Text
flowRun bin repo flow = startedIn bin repo ["--notes", repo.notes, "--flow", flow]

-- | The child run a parent's brief starts for this task, its notes in @dir@ under the repo's root; its id.
childRun :: FilePath -> Repo -> Text -> FilePath -> Text -> IO Text
childRun bin repo parent dir task =
    startedIn
        bin
        repo
        [ "--notes"
        , repo.root </> dir
        , "--parent"
        , Text.unpack parent
        , "--task"
        , Text.unpack task
        ]

{- | The parent's child on this task, the @n@th by its worktree and its notes:
that worktree and the child's id.
-}
childOn :: FilePath -> Repo -> Text -> Int -> Text -> IO (Repo, Text)
childOn bin repo parent n task = do
    at <- worktree repo ("w" <> show n)
    (at,) <$> childRun bin at parent ("n" <> show n) task

-- | A direct child of a parent at no fan-out, its notes in @dir@ under the repo's root; its id.
directChild :: FilePath -> Repo -> Text -> FilePath -> IO Text
directChild bin repo parent dir =
    startedIn
        bin
        repo
        ["--notes", repo.root </> dir, "--parent", Text.unpack parent]

-- | A 10x run at its fan-out with task t1's child started in its own worktree; the child's run id.
childAtWork :: FilePath -> Repo -> IO Text
childAtWork bin repo = do
    parent <- tenXAtFanOut bin repo
    snd <$> childOn bin repo parent 1 "t1"

-- | A child run of a 10x fan-out in its own worktree, asking a Pick; that worktree and the question's id.
childQuestion :: FilePath -> Repo -> IO (Repo, Text)
childQuestion bin repo = do
    parent <- tenXAtFanOut bin repo
    (w1, _) <- childOn bin repo parent 1 "t1"
    (w1,) <$> askedQid bin w1 "Pick" ["which", "lib?"]

{- | Three runs, each in its own worktree and notes: the top 10x at its
fan-out, a 10x child on its task t1, at its own fan-out, and an engineer
grandchild on the child's task g1. Each child starts by its parent's brief
line.
-}
data Tree = Tree
    { top :: Text
    , mid :: Repo
    , midRun :: Text
    , midSpawn :: [Text]
    , grand :: Repo
    , grandRun :: Text
    , grandFirst :: [Text]
    }

treeOfRuns :: FilePath -> Repo -> IO Tree
treeOfRuns bin repo = do
    top <- flowRun bin repo "10x"
    _ <- brokenDown bin repo [(plainTask "t1" []) {flow = TenXFlow}]
    w1 <- worktree repo "w1"
    let mid = w1 {notes = repo.root </> "n1"}
    midRun <- briefedRun bin repo "10x" "t1" mid
    midSpawn <- brokenDown bin mid [plainTask "g1" []]
    w2 <- worktree repo "w2"
    let grand = w2 {notes = repo.root </> "n2"}
    grandRun <- briefedRun bin mid "engineer" "g1" grand
    grandFirst <- called bin grand ["next"]
    pure Tree {top, mid, midRun, midSpawn, grand, grandRun, grandFirst}

-- | A 10x run's breakdown of these tasks, agreed and recorded; the @next@ after it.
brokenDown :: FilePath -> Repo -> [Task] -> IO [Text]
brokenDown bin repo tasks = do
    for_ (brokenDownTo tasks) (called bin repo)
    called bin repo ["next"]

-- | The calls that record an agreed breakdown of these tasks ('breakdownArgs').
brokenDownTo :: [Task] -> [[String]]
brokenDownTo = map (map Text.unpack) . breakdownArgs

-- | The child run the parent's brief for this role and task starts in the child's notes, by the brief's init line; its id.
briefedRun :: FilePath -> Repo -> String -> String -> Repo -> IO Text
briefedRun bin parent role task child = do
    brief <- called bin parent ["brief", role, "--task", task]
    case map Text.unpack . Text.words <$> lastMaybe brief of
        Just ("state" : "init" : flags) ->
            startedIn
                bin
                child
                [if flag == "<dir>" then child.notes else flag | flag <- flags]
        other -> fail ("no init line: " <> show other)

{- | The child run the parent's brief starts, by these @state@ arguments,
from this directory ('briefedInit'). The child's id, and the worktree of its
own its @cd@ line names, where it runs.
-}
briefedChild ::
    FilePath -> Repo -> [String] -> Repo -> FilePath -> IO (Text, Repo)
briefedChild bin parent briefArgs from notes =
    startedApart parent notes =<< briefedInit bin parent briefArgs from notes

{- | The run a @state init@ from the parent's worktree started, of what it
printed: its id, and the worktree of its own it names, with these notes.
-}
startedApart :: Repo -> FilePath -> [Text] -> IO (Text, Repo)
startedApart parent notes = \case
    [line, _, next]
        | Just run <- Text.stripPrefix "started " line
        , Just top <- ownWorktreeNamed next ->
            pure (run, parent {work = Text.unpack top, notes})
    other -> fail ("not started in a worktree of its own: " <> show other)

-- | What the parent's brief's one @state init@ line prints, run by @sh@ from this directory.
briefedInit :: FilePath -> Repo -> [String] -> Repo -> FilePath -> IO [Text]
briefedInit bin parent briefArgs from notes =
    succeeded =<< shellLine bin from =<< briefedLine bin parent briefArgs notes

{- | The parent's brief's one @state init@ line as written, its @<dir>@ these
notes and its @<branch>@ @main@: a line that names where it starts works from
any directory.
-}
briefedLine :: FilePath -> Repo -> [String] -> FilePath -> IO Text
briefedLine bin parent briefArgs notes = do
    said <- called bin parent briefArgs
    case filter ("state init " `Text.isInfixOf`) said of
        [one] ->
            pure . Text.replace "<dir>" (Text.pack notes) . Text.replace "<branch>" "main" $
                one
        _ -> fail ("not one init line: " <> show said)

{- | Every fork a run of each flow reaches whose children each start a run
of their own, as the brief's init line starts it ('View.forkedFlowOf'):
child runs, or agents whose role leads a flow, as the architect's
review-leads. The run's flow, the fork's place, the children's role and
their flow.
-}
childRunForks :: [(FlowName, Place, AgentRole, FlowName)]
childRunForks =
    [ (flow, place, role, child)
    | flow <- [minBound .. maxBound]
    , let g = graphOf flow
    , place <- Map.keys g.groupStates
    , Just runner <- [Fold.forkingRunner g (At place)]
    , let role = runnerRole runner
    , Just child <- [View.forkedFlowOf g (At place) role]
    ]

{- | How a run of this graph gets to the fork at this place, and what
@state brief@ then takes: a fan-out's fork by its breakdown of task @t1@,
whose brief it names; any other by an override.
-}
reachingFork :: OpenGraph -> Place -> ([[Text]], [Text])
reachingFork g place = case Fold.childFork g place of
    Just (_, scoped)
        | scoped.fan `elem` fanOuts ->
            let breakdown = stateNameText . qualify place.scope . breakdownName $ scoped.fan
             in (
                    [ ["override", breakdown, "the", "plan", "is", "agreed"]
                    , taskAddArgs (plainTask "t1" [])
                    , ["record", breakdown <> ".done"]
                    ]
                , ["--task", "t1"]
                )
    _ ->
        ( [["override", stateNameText (placeName place), "the", "test", "starts", "here"]]
        , []
        )

{- | Where the lead runs a child's init line of this flow, from this repo:
a review run's line names the parent's worktree and cds there, so it runs
from outside it; any other starts where it runs, in the parent's worktree.
-}
initLineRunsIn :: FlowName -> Repo -> Repo
initLineRunsIn child repo = case child of
    ReviewFlow -> repo {work = repo.root}
    PrReviewFlow -> repo {work = repo.root}
    EngineerFlow -> repo
    TenXFlow -> repo
    ArchitectFlow -> repo
    UpgraderFlow -> repo
    FleetFlow -> repo

-- | The fix a refused command prints, after what it refused and why.
fixOf :: FilePath -> Repo -> [String] -> IO Text
fixOf bin repo argv =
    state bin repo argv >>= \case
        Ran 2 [] [_, line] | Just fix <- Text.stripPrefix "fix: " line -> pure fix
        other ->
            fail
                ("not refused with a fix: " <> show (argv, other.code, other.out, other.err))

-- | A command the fix names by its verb, run in this worktree: it succeeds.
followed :: FilePath -> Text -> Repo -> [String] -> IO ()
followed bin fix repo argv = do
    take 1 argv
        `shouldSatisfy` all (\verb -> ("state " <> Text.pack verb) `Text.isInfixOf` fix)
    void (called bin repo argv)

-- | @state ask --kind <kind> <question>@; the id it prints.
askedQid :: FilePath -> Repo -> String -> [String] -> IO Text
askedQid bin repo kind question = do
    asked <- called bin repo (["ask", "--kind", kind] <> question)
    case foldMap Text.words (take 1 asked) of
        ["asked", qid] -> pure qid
        _ -> fail ("no question asked: " <> show asked)

-- | The plan the lead writes to the notes dir; its path.
writtenPlan :: Repo -> IO FilePath
writtenPlan repo = plan <$ writeFile plan "the plan"
  where
    plan = repo.notes </> "plan.md"

-- | @state task add@ of this task, every option given ('taskAddArgs').
taskAdd :: Task -> [String]
taskAdd = map Text.unpack . taskAddArgs

-- | Records in the parent a hand-back a child made by hand, not by its state, as the 10x pipes it in.
relay :: FilePath -> Repo -> [Text] -> IO ()
relay bin parent output = case dropWhile (not . ("HANDBACK " `Text.isPrefixOf`)) output of
    handback : run : _
        | Just report <- Text.stripPrefix "HANDBACK " handback ->
            void . pipedBack bin parent ["engineer"] . Text.unlines $ [report, run]
    _ -> expectationFailure ("no hand-back in " <> show output)

-- | What a scenario does between two @state next@ calls.
data Act
    = Record [String]
    | -- | A role's hand-back on stdin, given the worktree's HEAD.
      Handback String (Text -> Text)
    | -- | A commit of one changed line.
      Commit
    | -- | The draft PR the scripted @gh@ reports from now on: @next@ records @draft.done@ from it.
      OpenPr
    | Override String
    | -- | The lead spawns a subagent of this role, as the spawn hook sees it.
      Spawn Text
    | -- | A subagent of this role hands back this message, as the hand-back hook sees it.
      HandsBack Text Text
    | -- | The lead asks the user a question of this kind, and the user answers it.
      AskUser String [String]
    | -- | The lead writes its plan to the notes dir and records @plan.done@.
      Planned
    | -- | @state slice@ with these arguments.
      Slicing [String]
    | -- | This slice's implementer's hand-back on stdin, given the worktree's HEAD.
      SliceHandback String (Text -> Text)
    | -- | This fix slice's fixer's hand-back on stdin, given the worktree's HEAD.
      FixerHandback String (Text -> Text)
    | -- | The lead merged this slice's branch: @state slice merged@ at the worktree's HEAD.
      Merged String
    | -- | The lead merged every fix slice: @state record fix.done@ at the worktree's HEAD.
      FixJoined
    | {- | A child review run of the run, with no hook: its requirement
      groups, the findings it keeps, then its triage's other arguments
      ('childReview').
      -}
      ChildReview [String] Int [String]

-- | An architect's engineer prompt picked to spawn on and written to the notes dir: the run is at the fork, no confirm.
spawnsOnPrompt :: Repo -> [Act]
spawnsOnPrompt repo =
    [ Record ["architect.prompt"]
    , Record ["prompt_kind.engineer"]
    , Record ["prompt_how.spawn"]
    , Record ["spawn/brief.written", repo.notes </> "prompt-store.md"]
    ]

{- | Starts the run, then each act and a @state next@ after it, every call
exiting 0. The @recorded@ lines they print, without their sequence numbers:
the run's path, the steps @next@ records itself included.
-}
drive :: FilePath -> Repo -> [Act] -> IO [Text]
drive bin repo acts = startedRun bin repo *> driveOn bin repo acts

-- | 'drive' on a run started already, such as a child its parent's brief started.
driveOn :: FilePath -> Repo -> [Act] -> IO [Text]
driveOn bin repo acts = do
    first <- next
    rest <- traverse (\act -> (<>) <$> perform act <*> next) acts
    pure (recorded (concat (first : rest)))
  where
    next = called bin repo ["next"]
    perform = \case
        Record argv -> called bin repo ("record" : argv)
        Handback role report -> backAtHead [role] report
        Commit -> [] <$ commitLine repo
        OpenPr -> [] <$ writeFile repo.prJson (pullRequest True "OPEN")
        Override to ->
            called bin repo (startAt to)
        -- The spawn's PreToolUse, then its PostToolUse, which binds the worker.
        Spawn role ->
            (<>)
                <$> fired "spawn" (spawned repo role)
                <*> fired "bind" (spawnResult repo Null role "a1")
        HandsBack role message -> fired "handback" (reportedBack repo role message)
        AskUser kind question -> do
            qid <- askedQid bin repo kind question
            called bin repo ["answer", Text.unpack qid, "yes"]
        Planned -> do
            path <- writtenPlan repo
            called bin repo ["record", "plan.done", path]
        Slicing argv -> called bin repo ("slice" : argv)
        SliceHandback slice report -> backAtHead ["implementer", "--slice", slice] report
        FixerHandback slice report -> backAtHead ["fixer", "--slice", slice] report
        Merged slice -> calledAtHead ["slice", "merged", slice]
        FixJoined -> calledAtHead ["record", "fix.done"]
        ChildReview groups kept judgement -> [] <$ childReview bin repo groups kept judgement
    backAtHead from report = pipedBack bin repo from . report =<< revision repo "HEAD"
    calledAtHead argv = do
        sha <- revision repo "HEAD"
        called bin repo (argv <> [Text.unpack sha])
    -- The context a hook replies with, line by line, as the CLI prints it.
    fired name event = do
        hookBin <- getEnv "STATE_HOOK_BIN"
        said <- hooked hookBin repo name event
        pure (foldMap contextLines said)
    contextLines reply =
        foldMap
            (map (unstated . aboutNoRun) . Text.lines)
            (replyField "context" [reply])

-- | This report piped into @state handback@ with these arguments, which must succeed: what it printed.
pipedBack :: FilePath -> Repo -> [String] -> Text -> IO [Text]
pipedBack bin repo from report =
    succeeded =<< stateIn bin repo (Text.unpack report) ("handback" : from)

{- | A child review run of the worktree's run, at its review fork, with no
hook: started by its brief's init line, run as written in the parent's
worktree, then reviewed ('reviewedIn') in the worktree of its own that
init names. Its @state next@ past @handback@ hands it back, which settles
the parent's await, and removes that worktree.
-}
childReview :: FilePath -> Repo -> [String] -> Int -> [String] -> IO ()
childReview bin repo groups kept judgement = do
    (_, lead) <-
        briefedChild
            bin
            repo
            ["brief", "review-lead"]
            repo
            (repo.root </> "review-notes")
    _ <- reviewedIn bin lead groups kept judgement
    doesDirectoryExist lead.work `shouldReturn` False

{- | The review run here, past its start: at Low, moved past its gather,
on a code tier, these requirement groups recorded, each reviewer it plants
sent and handed back by the lead's records, its blockers reviewer raising
this many findings ('childHandback'), triaged with these @triage.done@
arguments, each finding kept, then @handback.done@; what its @state next@
then prints.
-}
reviewedIn :: FilePath -> Repo -> [String] -> Int -> [String] -> IO [Text]
reviewedIn bin lead groups kept judgement = do
    let run = called bin lead
    traverse_
        run
        [ ["record", "fuel.set", "low"]
        , ["override", "review_plan", "the sources are gathered"]
        , ["record", "review_plan.done", "code"] <> groups
        ]
    tasks <- run ["tasks"]
    let reviewers = plantedReviewers tasks
    for_ reviewers $ \reviewer ->
        run ["reviewer", "spawned", Text.unpack reviewer]
    for_ reviewers $ \reviewer ->
        pipedBack
            bin
            lead
            [Text.unpack (reviewerRole reviewer), "--reviewer", Text.unpack reviewer]
            (childHandback kept tasks reviewer)
    traverse_
        run
        [ ["record", "triage.done"] <> map Text.unpack (keeping kept) <> judgement
        , ["record", "handback.done"]
        ]
    run ["next"]

{- | A review run the user started here, past its start, moved by legal
moves alone, as a strict run must be: at Low, its gather ended by its
records, one requirement R1 in one group, on a code tier, each reviewer it
plants spawned and handed back clean by its hooks, triaged with
R1 met, then @handback.done@;
what its @state next@ then prints.
-}
strictlyReviewed :: FilePath -> Repo -> IO [Text]
strictlyReviewed bin repo = do
    hookBin <- getEnv "STATE_HOOK_BIN"
    let run = called bin repo
    _ <- strictlyAtPlan bin repo "READY\nThe facts.\n"
    -- A review with no parent plans on a live requirement.
    _ <- run ["requirement", "add", "--source", "plan", "The change holds"]
    _ <- run ["record", "review_plan.done", "code", "R1"]
    tasks <- run ["tasks"]
    for_ (plantedReviewers tasks) $ \reviewer ->
        workedThrough
            hookBin
            repo
            Subagent
                { role = reviewerRole reviewer
                , agent = "a-" <> reviewer
                , prompt = "Reviewer: " <> reviewer <> "\nReview it.\n"
                , report = childHandback 0 tasks reviewer
                }
    traverse_
        run
        [["record", "triage.done", "--verdict", "R1=met"], ["record", "handback.done"]]
    run ["next"]

-- | The override that sets a run at this step.
startAt :: String -> [String]
startAt step = ["override", step, "the", "test", "starts", "here"]

{- | A review run the user started here, past its start, at Low, moved by
legal moves alone to @review_plan@: its risk loop's skeptic hands back
this report by its hooks, a strict review planning on research. What its
@state next@ then prints.
-}
strictlyAtPlan :: FilePath -> Repo -> Text -> IO [Text]
strictlyAtPlan bin repo report = do
    hookBin <- getEnv "STATE_HOOK_BIN"
    let run = called bin repo
    traverse_
        run
        [["record", "fuel.set", "low"], ["next"], ["record", "risk.research"]]
    workedThrough
        hookBin
        repo
        Subagent
            { role = "skeptic"
            , agent = "a-skeptic"
            , prompt = "Research it.\n"
            , report
            }
    traverse_ run [["record", "risk.enough"], ["record", "risk/notes.done"]]
    run ["next"]

-- | A subagent of the lead's: the prompt it is spawned with, and the message it hands back.
data Subagent = Subagent {role :: Text, agent :: Text, prompt :: Text, report :: Text}

-- | The lead spawns this subagent, its result binds it, and it hands back, each by its hook.
workedThrough :: FilePath -> Repo -> Subagent -> IO ()
workedThrough hookBin repo Subagent {role, agent, prompt, report} = do
    spawnBoundWith hookBin repo role agent prompt
    void $
        hooked hookBin repo "handback" (reportedBy repo (worker agent role) report)

-- | The lead spawns this child of this role with this prompt, and its result binds it.
spawnBoundWith :: FilePath -> Repo -> Text -> Text -> Text -> IO ()
spawnBoundWith hookBin repo role child prompt = do
    _ <- hooked hookBin repo "spawn" (spawnedWith repo role child prompt)
    void $ hooked hookBin repo "bind" (spawnResult repo Null role child)

unstated :: Text -> Text
unstated line = fromMaybe line (Text.stripPrefix "state: " line)

-- | A hook's line without the run it names, @run <id>: @.
aboutNoRun :: Text -> Text
aboutNoRun line = case Text.stripPrefix "run " line of
    Just rest
        | (_, after) <- Text.breakOn ": " rest
        , not (Text.null after) ->
            Text.drop 2 after
    _ -> line

-- | A context handover, its index reviewed.
contextHandover :: [String]
contextHandover =
    [ "handover"
    , "--reason"
    , "context"
    , "--summary"
    , "s"
    , "--next"
    , "go on"
    , "--reviewed"
    ]

-- | A researcher's report as its skill shapes it: no token on line 1.
researched :: Text
researched = "The Index, ranked\n1. src/State.hs:12 - the fold\n"

-- | From the start through the draft PR, a first commit on it, one slice built and merged.
toImplement :: [Act]
toImplement = atImplement <> built

-- | One slice drawn, its implementer sent, done and merged: from @slice@ past the slices' await.
oneSlice :: [Act]
oneSlice = drawn <> built

-- | Slice s1 drawn and its implementer sent: from @slice@ to the slices' await.
drawn :: [Act]
drawn =
    [ Slicing ["add", "s1", "Build", "it"]
    , Record ["slice.done"]
    , Slicing ["spawned", "s1"]
    ]

-- | Slice s1's implementer done and its branch merged.
built :: [Act]
built = [SliceHandback "s1" ready, Merged "s1"]

-- | From the start to the slices' await: the draft PR, a first commit, one slice drawn and its implementer sent.
atImplement :: [Act]
atImplement = toSliceStep <> drawn

-- | From the start to @slice@: the plan confirmed, the draft PR and a first commit on it.
toSliceStep :: [Act]
toSliceStep =
    [ Record ["gather.research"]
    , Spawn "researcher"
    , Record ["gather.interview"]
    , AskUser "Scope" ["which", "scope?"]
    , Record ["interview.asked"]
    , HandsBack "researcher" researched
    ]
        <> throughDerisk
        <> [Planned]
        <> refinePasses
        <> [Record ["confirm.confirmed"], OpenPr, Commit]

-- | Each refine pass hands back, then the lead presents the plan: from @plan@'s done to @confirm@.
refinePasses :: [Act]
refinePasses =
    [ Handback "simplify-plan" ready
    , Handback "generalizer" ready
    , Handback "standards-plan" ready
    , Handback "align-plan" ready
    , Record ["present.done"]
    ]

-- | The gather, then derisk, ended with no researcher open: each await goes on by itself to its notes, then on to @plan@.
throughDerisk :: [Act]
throughDerisk =
    [ Record ["gather.enough"]
    , Record ["gather/notes.done"]
    , Record ["derisk.enough"]
    , Record ["derisk/notes.done"]
    ]

-- | A Balanced run to its first Simplify of the PR.
toSimplifyPr :: [Act]
toSimplifyPr = toSimplifyPrKeeping 1

-- | 'toSimplifyPr', its child review keeping this many findings.
toSimplifyPrKeeping :: Int -> [Act]
toSimplifyPrKeeping kept =
    Record ["fuel.set", "balanced"]
        : toImplement
            <> [ ChildReview [] kept []
               , Record ["pick.final"]
               , Handback "pr-describer" ready
               , Handback "pr-visualizer" ready
               ]

balancedPath :: [Act]
balancedPath = balancedKeeping 1

-- | A Balanced run to its end, its child review keeping this many findings.
balancedKeeping :: Int -> [Act]
balancedKeeping kept =
    toSimplifyPrKeeping kept
        <> [ Handback "pr-simplifier" simplified
           , Record ["await_ci.green"]
           , Record ["ready.done", prUrlString]
           , Record ["gaps.done"]
           ]

balancedTranscript :: [Text]
balancedTranscript =
    [ "fuel.set -> gather"
    , "gather.research -> gather/research"
    , "gather/research.spawned -> gather"
    , "gather.interview -> interview"
    , "interview.asked -> gather"
    , "gather/research.handed_back -> gather"
    , "span_ended -> gather"
    , "gather.enough -> gather/notes"
    , "gather/notes.done -> skip_derisk"
    , "skip_derisk.run -> derisk"
    , "derisk.enough -> derisk/notes"
    , "derisk/notes.done -> plan"
    ]
        <> refinedTranscript
        <> ["confirm.confirmed -> draft"]
        <> oneSliceTranscript
        <> [ "skip_refactor.skip -> spawn_review"
           , "pick.final -> describe"
           , "describe.done -> skip_polish"
           , "skip_polish.run -> visual"
           , "visual.done -> simplify_pr"
           , "simplify_pr.done -> await_ci"
           , "await_ci.green -> ready"
           , "ready.done -> gaps"
           , "gaps.done -> out"
           ]

-- | Balanced, its child review clean: the pick takes final, so no fix loop.
cleanPath :: [Act]
cleanPath = balancedKeeping 0

-- | A clean child review moves the parent as one with a finding does.
cleanTranscript :: [Text]
cleanTranscript = balancedTranscript

{- | Low: its one researcher, then the kernel skips derisk (so no skeptic),
the refine passes, the refactor and the PR's polish (visual, simplify_pr).
-}
lowPath :: [Act]
lowPath =
    lowPlanned
        <> [OpenPr]
        <> lowBuilt
        <> [Record ["ready.done", prUrlString], Record ["gaps.done"]]

-- | 'lowPath' from its Fuel to the plan confirmed.
lowPlanned :: [Act]
lowPlanned =
    [ Record ["fuel.set", "low"]
    , Record ["gather.research"]
    , Spawn "researcher"
    , HandsBack "researcher" researched
    , Record ["gather.enough"]
    , Record ["gather/notes.done"]
    , Planned
    , Record ["present.done"]
    , Record ["confirm.confirmed"]
    ]

-- | 'lowPath' from its first commit to CI green.
lowBuilt :: [Act]
lowBuilt =
    Commit
        : oneSlice
            <> [ ChildReview [] 0 []
               , Record ["pick.final"]
               , Handback "pr-describer" ready
               , Record ["await_ci.green"]
               ]

-- | Each step Low skips is a skip the kernel records, never a step it visits.
lowTranscript :: [Text]
lowTranscript =
    [ "fuel.set -> gather"
    , "gather.research -> gather/research"
    , "gather/research.spawned -> gather"
    , "gather/research.handed_back -> gather"
    , "span_ended -> gather"
    , "gather.enough -> gather/notes"
    , "gather/notes.done -> skip_derisk"
    , "skip_derisk.skip -> plan"
    , "artifact -> plan"
    , "plan.done -> skip_refine"
    , "skip_refine.skip -> present"
    , "present.done -> confirm"
    , "confirm.confirmed -> draft"
    ]
        <> oneSliceTranscript
        <> [ "skip_refactor.skip -> spawn_review"
           , "pick.final -> describe"
           , "describe.done -> skip_polish"
           , "skip_polish.skip -> await_ci"
           , "await_ci.green -> ready"
           , "ready.done -> gaps"
           , "gaps.done -> out"
           ]

{- | 'lowPath' as a round on 'roundUrlString': no draft PR opened, as
GitHub has the round's, and no ready, which the round skips, then its gaps.
-}
roundPath :: [Act]
roundPath = lowPlanned <> lowBuilt <> [Record ["gaps.done"]]

-- | The PR a user's round names, which the scripted @gh@ reports by URL alone.
roundUrlString :: String
roundUrlString = "https://github.com/o/r/pull/7"

-- | Balanced, moved to the review's fork by override.
atReview :: [Act]
atReview = [Record ["fuel.set", "balanced"], Override "spawn_review"]

{- | The child review run's round: it keeps one finding, its row
('childFindings'), and the lead's pick, typing none, takes its judgement:
a loop on the row, fixed by fix slice @f1@.
-}
childRound :: [Act]
childRound =
    [ Commit
    , ChildReview [] 1 []
    , fixSlice "f1" ["--row", "1.blockers.1"]
    , Record ["pick.loop"]
    ]

{- | A re-review back with its rows, and the lead's picks: a loop on this
row, fixed by this fix slice.
-}
reviewRound :: String -> String -> [String] -> [Act]
reviewRound slice label verdicts =
    [ Commit
    , Handback "review-lead" reviewed
    , fixSlice slice ["--row", label]
    , Record (["pick.loop", "--row", label] <> verdicts)
    ]

-- | A fix slice of this id drawn at the pick, fixing these problems as @--row@ and @--unmet@ flags.
fixSlice :: String -> [String] -> Act
fixSlice slice problems = Slicing (["add", slice] <> problems <> ["Fix", "it"])

-- | This fix slice's fixer sent, done and merged, then the fix's join: from the fixers' await to @re_review@.
fixed :: String -> [Act]
fixed slice =
    [Slicing ["spawned", slice], FixerHandback slice ready, Merged slice, FixJoined]
