-- | Runs of the engineer flow, for the specs that read a run's state.
module Run.Testlib.RunGen (
    g,
    graphed,
    tenXGraph,
    architectGraph,
    upgraderGraph,
    fleetGraph,
    reviewGraph,
    ticketUrl,
    finalized,
    ticketWritten,
    givenPrompt,
    spawnPrompt,
    childSpawned,
    leadSpawn,
    leadSpan,
    agentBegan,
    securityGraph,
    securityScope,
    scopedIn,
    forkGraph,
    flowGraph,
    tenXAt,
    tenXReplay,
    tenXLog,
    plainTask,
    roundTask,
    breakdownJson,
    taskJson,
    taskAddArgs,
    resumeTail,
    childLead,
    breakdownArgs,
    childOf,
    refTo,
    sha,
    mergeSha,
    commit,
    happyPath,
    toSlice,
    oneSliceMerged,
    refined,
    refinedTranscript,
    researchedIn,
    spawnedIn,
    enoughIn,
    toPlan,
    skipOf,
    runOf,
    pickOf,
    runAt,
    runUnder,
    replayedOn,
    loadSteps,
    loadStepsWith,
    genAccepted,
    genAcceptedOn,
    outcomeOf,
) where

import Control.Monad (foldM)
import Data.Aeson (eitherDecodeFileStrict, encode)
import Data.Aeson.Encoding (Encoding, encodingToLazyByteString, list)
import Data.ByteString.Lazy qualified as LBS
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Engine.Graph.Combinator (parallel)
import Engine.Graph.Flow (
    Flow (..),
    Group (..),
    Name (..),
    Runner,
    ScopePath,
    scopePath,
    unqualify,
 )
import Engine.Graph.Graph (
    Edge (..),
    LoopAt (..),
    Node (..),
    OpenGraph (..),
    Place (..),
    graph,
    outOf,
    placeName,
 )
import Engine.Graph.Graph qualified as Graph
import Engine.Graph.Path (awaitDone, landing, unrecorded)
import Engine.Graph.Step (
    EventName (..),
    OutcomeName (..),
    stateNameText,
 )
import Engine.Graph.Ty (NotSum, TyOf (..))
import Facts.Delivery.Data.Stored.Step.Ship (Outcome (..))
import Facts.Planning.Data.Stored.Step.Gather (Outcome (..))
import Facts.Planning.Data.Stored.Step.Plan (Outcome (..))
import Facts.Planning.Data.Stored.Step.Ticket (Outcome (..))
import Facts.Review.Data.Stored.Step.Review (Outcome (..))
import Facts.Workgraph.Data.Stored.Slice (SliceEnding (..), SliceMove (..))
import Facts.Workgraph.Data.Stored.Step.Build (Outcome (..), Sing (Refactor))
import Facts.Workgraph.Data.Stored.Step.Fan (Outcome (..), engineers)
import Flows.Architect.Logic.Flow (architect)
import Flows.Blocks.Logic.Block (prReview, review, reviewRun)
import Flows.Blocks.Testlib.Collect (Sing (Collect))
import Flows.Chief.Logic.Flow (fleet)
import Flows.Engineer.Logic.Flow (engineer)
import Flows.Tenx.Logic.Flow (tenX)
import Flows.Upgrader.Logic.Flow (upgrader)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Run.Catalog (outcome)
import Run.Catalog qualified as Catalog
import Run.Event
import Run.Event qualified as Event (Start (..))
import Run.Fold (
    Append (..),
    Refusal,
    RunState (..),
    append,
    childFork,
    replay,
 )
import Run.Role (drawnOutcomes)
import Run.Table (Steps, parseRoles, parseSteps)
import Run.Testlib.EventGen (
    fromRight',
    fuelSet,
    genOutcomeNamed,
    line,
    listedOf,
    logOf,
    runId,
    sliceId,
    sliceOf,
    start,
    started,
    titled,
 )
import Shared.Stored.FlowName (flowText)
import Shared.Stored.Fuel (Fuel (..), fuelName)
import Shared.Stored.StepArtifact (
    baseText,
    branchText,
    nonBlankText,
    planName,
    repoText,
    shellPathText,
    taskEncoding,
    taskIdText,
    topicText,
    urlText,
 )
import System.Environment (getEnv)

g :: OpenGraph
g = graphed engineer

-- | The flow's graph, which a test's flow always has.
graphed :: (NotSum i, NotSum o) => Flow s i e o -> OpenGraph
graphed = fromRight' . graph

-- | A review, then the same review again inside the @security@ scope.
securityGraph :: OpenGraph
securityGraph = graphed (review :> Scope "security" review)

-- | The @security@ scope.
securityScope :: ScopePath
securityScope = scopePath "security"

-- | A whole flow run inline, under a scope named after it.
scopedIn :: (NotSum o) => Name -> Flow s 'Ctx 'Nothing o -> OpenGraph
scopedIn name = graphed . Scope name

{- | A fork of the runner's children straight from the start, at state
@kids@, joined at collect.
-}
forkGraph :: Runner -> OpenGraph
forkGraph runner =
    graphed (parallel (Group "kids" runner) Id :> Do Collect :> Do Refactor)

tenXGraph :: OpenGraph
tenXGraph = graphed tenX

reviewGraph :: OpenGraph
reviewGraph = graphed reviewRun

prReviewGraph :: OpenGraph
prReviewGraph = graphed prReview

architectGraph :: OpenGraph
architectGraph = graphed architect

upgraderGraph :: OpenGraph
upgraderGraph = graphed upgrader

fleetGraph :: OpenGraph
fleetGraph = graphed fleet

-- | The ticket an architect run writes its design into.
ticketUrl :: Url
ticketUrl = Url "https://github.com/o/r/issues/1"

{- | The talk's design finalized into this file: derisk's enough, the plan
refined and confirmed, then adopted back into the talk at @deliver@.
-}
finalized :: FilePath -> [Event]
finalized path =
    Took mempty (pickOf "architect" "finalize")
        : enoughIn "derisk"
            <> plannedAt path
            <> [Took mempty (outcome AdoptDone)]

-- | A design finalized and delivered as the ticket at 'ticketUrl': the run is back at the pick.
ticketWritten :: [Event]
ticketWritten =
    finalized "design.md"
        <> [Took mempty (pickOf "deliver" "issue"), stepTook (TicketWritten ticketUrl)]

-- | An engineer's prompt written and given to the user: the run is back at the pick.
givenPrompt :: [Event]
givenPrompt = enginePrompt "give" <> [stepTook (BriefWritten "/n/prompt.md")]

-- | An engineer's prompt written to spawn a child on, with no confirm: the run is at the fork.
spawnPrompt :: [Event]
spawnPrompt =
    enginePrompt "spawn"
        <> [tookIn (scopePath "spawn") (BriefWritten "/n/prompt-store.md")]

-- | The child engineer an architect spawns on 'spawnPrompt'.
childSpawned :: Event
childSpawned = Spawned (Child (runId "c1") Untasked "/wt/c1")

-- | The lead's own spawn of this role: its span under no other.
leadSpawn :: AgentRole -> Event
leadSpawn = leadSpan Fresh

-- | A span of the lead's own, begun this way.
leadSpan :: SpanOrigin -> AgentRole -> Event
leadSpan origin role = agentBegan origin role "Work."

-- | A span of this role, begun this way with this brief, its parent and model unreported.
agentBegan :: SpanOrigin -> AgentRole -> Text -> Event
agentBegan origin role brief =
    SpanStarted
        SpanStart
            { role
            , family = role
            , harness = Harness "claude-code"
            , brief
            , parent = Nothing
            , model = Nothing
            , step = Nothing
            , checkout = NoRepo
            , origin
            }

-- | The talk's picks of an engineer's prompt, to give or spawn on.
enginePrompt :: Text -> [Event]
enginePrompt how =
    [ Took mempty (pickOf "architect" "prompt")
    , Took mempty (pickOf "prompt_kind" "engineer")
    , Took mempty (pickOf "prompt_how" how)
    ]

-- | The graph a run of this flow walks.
flowGraph :: FlowName -> OpenGraph
flowGraph = \case
    EngineerFlow -> g
    TenXFlow -> tenXGraph
    ArchitectFlow -> architectGraph
    UpgraderFlow -> upgraderGraph
    FleetFlow -> fleetGraph
    ReviewFlow -> reviewGraph
    PrReviewFlow -> prReviewGraph

{- | A 10x run, by the user, at its fan-out with these
tasks, then these events.
-}
tenXAt :: NonEmpty Task -> [Event] -> RunState
tenXAt tasks = replayedOn tenXGraph . tenXLog tasks

-- | 'tenXAt', or the fold's refusal of an event.
tenXReplay :: NonEmpty Task -> [Event] -> Either Refusal RunState
tenXReplay tasks = replay tenXGraph . tenXLog tasks

-- | The log 'tenXReplay' replays.
tenXLog :: NonEmpty Task -> [Event] -> NonEmpty Envelope
tenXLog tasks events = logOf (Started tenXStart :| toFanOut <> events)
  where
    tenXStart = start {Event.flow = Leads TenX}
    toFanOut =
        [ fuelSet Balanced
        , Overridden (StateName "breakdown") "the plan is agreed"
        , stepTook (BreakdownDone engineers (listedOf tasks))
        ]

-- | A task on its own branch off main, Balanced, light, after these tasks.
plainTask :: Text -> [Text] -> Task
plainTask name deps =
    Task
        { id = TaskId name
        , title = titled ("Task " <> name)
        , deps = map TaskId deps
        , base = OnDefault
        , branch = Branch name
        , fuel = Balanced
        , qa = False
        , heavy = False
        , security = Set.empty
        , shape = OwnPr
        , plan = ChildConfirms
        , repo = Nothing
        , worktree = Nothing
        , flow = EngineerFlow
        }

-- | A round on the existing PR @pr@: a plain task otherwise.
roundTask :: Text -> Text -> Task
roundTask name pr = (plainTask name []) {shape = RoundOn (Url pr)}

-- | The breakdown file the 10x writes for these tasks, in this order.
breakdownJson :: [Task] -> Text
breakdownJson = encoded . list taskEncoding

{- | The calls that record an agreed breakdown of these tasks, in this
order: the override past the plan's agreement, a @state task add@ per task,
then @breakdown.done@.
-}
breakdownArgs :: [Task] -> [[Text]]
breakdownArgs tasks =
    ["override", "breakdown", "the", "plan", "is", "agreed"]
        : map taskAddArgs tasks
            <> [["record", "breakdown.done"]]

-- | What a @RESUME@ line ends with: the child's record, then its resume.
resumeTail :: Text -> Text
resumeTail child =
    " - run state record resumed " <> child <> ", then resume it as your skill says"

-- | A fan-out child's lead, which can do nothing of its own.
childLead :: Start
childLead =
    start
        { principal = ByRole (Parent (runId "p1") Direct) OwnPr ChildConfirms
        , interface = Set.empty
        }

{- | @state task add@'s arguments for this task, every option given, so the
task it records is this one whole.
-}
taskAddArgs :: Task -> [Text]
taskAddArgs task =
    ["task", "add", taskIdText task.id, nonBlankText task.title]
        <> ["--base", baseText task.base, "--branch", branchText task.branch]
        <> ["--fuel", fuelName task.fuel]
        <> ["--after", names (map taskIdText task.deps)]
        <> ["--qa", yesNo task.qa, "--heavy", yesNo task.heavy]
        <> ["--security", names (map topicText (Set.toList task.security))]
        <> ["--shape", shapeArg task.shape, "--plan", planName task.plan]
        <> foldMap (\repo -> ["--repo", repoText repo]) task.repo
        <> foldMap (\path -> ["--worktree", Text.pack (shellPathText path)]) task.worktree
        <> ["--flow", flowText task.flow]
  where
    names = \case
        [] -> "none"
        listed -> Text.intercalate "," listed
    yesNo = \case
        True -> "yes"
        False -> "no"
    shapeArg = \case
        OwnPr -> "own_pr"
        RoundOn url -> "round_on:" <> urlText url

-- | A task as the log spells it.
taskJson :: Task -> Text
taskJson = encoded . taskEncoding

encoded :: Encoding -> Text
encoded = decodeUtf8 . LBS.toStrict . encodingToLazyByteString

{- | The task of this id, as an event names it. The fold reads a task event
by its id alone, so a test of the fold names any breakdown: the seq here.
The shell's writers name the right one, which their own tests check.
-}
refTo :: Text -> TaskRef
refTo name = TaskRef (TaskId name) 1

-- | The child run of this id, for this task.
childOf :: Text -> Text -> Child
childOf child task = Child (runId child) (Tasked (refTo task)) (Text.unpack child)

sha :: Sha
sha = Sha "abc123"

-- | A full commit sha, as a slice's merge records it.
mergeSha :: Sha
mergeSha = Sha (Text.replicate 4 "0123456789")

commit :: Commit
commit = Commit sha Set.empty

-- | An engineer run from its gather to its end: one researcher, the plan confirmed, a clean review, the PR ready, its gaps triaged.
happyPath :: [Event]
happyPath =
    toSlice
        <> oneSliceMerged
        <> map
            (Took mempty)
            [ runOf "refactor"
            , outcome (RefactorDone sha)
            , outcome (ReviewClean sha)
            , outcome (DescribeDone sha)
            , outcome (VisualDone sha)
            , outcome (SimplifyPrDone sha)
            , outcome (AwaitCiGreen sha)
            , outcome (ReadyDone (Url "u"))
            , outcome GapsDone
            ]

-- | From the gather to @slice@: one researcher, the plan confirmed, the draft PR open.
toSlice :: [Event]
toSlice =
    researchedIn "gather"
        <> toPlan
        <> plannedAt "plan.md"
        <> [ Took mempty . outcome . DraftDone $
                DraftPr (Url "u") (Branch "main") (Branch "b")
           ]

-- | The plan written into this file, refined and confirmed.
plannedAt :: FilePath -> [Event]
plannedAt path =
    map
        (Took mempty)
        (outcome (PlanDone path) : refined <> [outcome ConfirmConfirmed])

{- | One slice drawn at @slice@, its implementer done and its branch merged:
from @slice@ past the slices' await, which the merge leaves, and its join.
-}
oneSliceMerged :: [Event]
oneSliceMerged =
    [ SliceAdded (sliceOf "s1" [])
    , Took mempty (outcome SliceDone)
    , SliceMoved (sliceId "s1") (WorkerSent 1)
    , SliceMoved (sliceId "s1") (WorkerEnded 1 BriefDone Set.empty)
    , SliceMoved (sliceId "s1") (SliceMerged mergeSha Nothing)
    ]

-- | A plan's refine passes run, then its presentation: from @plan@'s done to @confirm@.
refined :: [AnyOutcome]
refined =
    [ runOf "refine"
    , outcome SimplifyPlanDone
    , outcome GeneralizePlanDone
    , outcome StandardsPlanDone
    , outcome AlignPlanDone
    , outcome PresentDone
    ]

-- | 'refined' as @state next@ walks it, one transition line per event.
refinedTranscript :: [Text]
refinedTranscript =
    [ "artifact -> plan"
    , "plan.done -> skip_refine"
    , "skip_refine.run -> simplify_plan"
    , "simplify_plan.done -> generalize_plan"
    , "generalize_plan.done -> standards_plan"
    , "standards_plan.done -> align_plan"
    , "align_plan.done -> present"
    , "present.done -> confirm"
    ]

-- | A researcher spawned from this choice's pick, then its hand-back: the run is back at the pick.
researchedIn :: Text -> [Event]
researchedIn choice = spawnedIn choice <> [stepTook ResearchHandedBack]

-- | A researcher spawned from this choice's pick, in the background: the run is back at the pick.
spawnedIn :: Text -> [Event]
spawnedIn choice =
    [ Took mempty (pickOf choice "research")
    , tookIn (scopePath (Name choice)) ResearchSpawned
    ]

-- | This choice's enough with no researcher open: past its await, the notes merged.
enoughIn :: Text -> [Event]
enoughIn choice =
    [ Took mempty (pickOf choice "enough")
    , tookIn (scopePath (Name choice)) NotesDone
    ]

-- | The gather's then derisk's enough, no researcher open: from the gather's pick to @plan@.
toPlan :: [Event]
toPlan = enoughIn "gather" <> enoughIn "derisk"

-- | The outcome that skips the flows' optional block of this name.
skipOf :: Text -> AnyOutcome
skipOf = skipStep "skip"

-- | The outcome that runs the flows' optional block of this name.
runOf :: Text -> AnyOutcome
runOf = skipStep "run"

skipStep :: Text -> Text -> AnyOutcome
skipStep way block = drawn ("skip_" <> block) way

-- | The outcome of the flows' pick of this name that takes this label.
pickOf :: Text -> Text -> AnyOutcome
pickOf = drawn

-- | The flows' drawn outcome of this event: a skip's or a pick's.
drawn :: Text -> Text -> AnyOutcome
drawn step way =
    fromMaybe
        (error ("no drawn " <> Text.unpack step <> "." <> Text.unpack way))
        ( find
            ((== EventName (StateName step) (OutcomeName way)) . Catalog.outcomeEvent)
            drawnOutcomes
        )

{- | Up to 300 tries at an event on an edge out of where the run is, or a
researcher's hand-back while one is open, any Fuel at a Fuel step, keeping
those the fold accepts. An await's edges take no event: the run goes on by
itself once its group handed back. Edges into a loop that leave none
are likelier, so loops run out of rounds: a review with rows enters the fix
loop rather than exiting clean.
-}
genAccepted :: Gen [Event]
genAccepted = genAcceptedOn [] g

{- | 'genAccepted' on any graph: an edge inside a scope is taken in its
place's scope. The outcomes given are the flow's own picks and skips, which
no role's flow draws (a generated term's), found before the drawn ones.
-}
genAcceptedOn :: [AnyOutcome] -> OpenGraph -> Gen [Event]
genAcceptedOn own on = do
    steps <- Gen.int (Range.linear 0 300)
    first <- either (fail . show) pure (replay on (logOf (started :| [])))
    go steps first 1
  where
    go :: Int -> RunState -> Natural -> Gen [Event]
    go 0 _ _ = pure []
    go k state n = case state.at of
        -- At a fan-out's await, only the 10x's own events, which this draws none of, move the run.
        At place ->
            Gen.frequency
                ( handBack place
                    : sliced place
                        <> pastChildRuns place
                        <> [ (if staysInLoop on place edge then 5 else 1, tookBy place name)
                           | isNothing (unrecorded on place)
                           , (name, edge) <- outOf place on.edges
                           ]
                )
                >>= taken k state n
        Out -> pure []
        Graph.Exit -> pure []
    taken k state n took = case appendedAll on state n took of
        Just (next, m) -> (took <>) <$> go (k - 1) next m
        Nothing -> go (k - 1) state n
    {- A researcher in the background may hand back wherever the run is, which
    closes nothing. No span is logged: a span's end names its start's seq, and
    a generated run stays free of seq references, so a property may splice
    lines into it (a stopgap, a turn away) and replay it unchanged.
    -}
    handBack place = (1, pure [Took place.scope (outcome ResearchHandedBack)])
    {- The engineer's slices, so its run gets past @slice@ and their await:
    a slice drawn at the one, merged at the other. A second is refused.
    -}
    sliced place = case placeName place of
        StateName "slice" -> [(5, pure [SliceAdded (sliceOf "s1" [])])]
        StateName "implementers" -> [(5, pure oneMerged)]
        _ -> []
    oneMerged = [e | e@(SliceMoved _ _) <- oneSliceMerged]
    {- Past a fork of child runs, such as the engineer's review: a child's
    spawn and hand-back would name a run the store lacks, which a property
    storing the log refuses, so an override moves the run to where the
    await's done lands.
    -}
    pastChildRuns place =
        [ (5, pure [Overridden (placeName after) "past the child runs"])
        | Just after <- [childRunsLanding on place]
        ]
    -- The edge is named in the place's scope; the outcome is its step's own.
    tookBy place name =
        pure . Took place.scope
            <$> outcomeIn own (EventName (unscoped name.step) name.outcome)
    unscoped = StateName . snd . unqualify . stateNameText

-- | Where the run lands once the child runs forked at this place are all done.
childRunsLanding :: OpenGraph -> Place -> Maybe Place
childRunsLanding on place = do
    (spawn, _) <- childFork on place
    awaited <- atPlace spawn.to
    done <- awaitDone on awaited
    atPlace (landing on done.to)
  where
    atPlace = \case
        At to -> Just to
        Out -> Nothing
        Graph.Exit -> Nothing

-- | Each event accepted, in order: the run after them and the next seq; none when one is refused or logged already.
appendedAll ::
    OpenGraph -> RunState -> Natural -> [Event] -> Maybe (RunState, Natural)
appendedAll on state n = foldM step (state, n)
  where
    step (before, at) event = case append on before (line at event) of
        Right (Appended next) -> Just (next, at + 1)
        Right AlreadyLogged -> Nothing
        Left _ -> Nothing

-- | Whether the edge out of this place ends in a loop and leaves none.
staysInLoop :: OpenGraph -> Place -> Edge Node -> Bool
staysInLoop on place edge = case edge.to of
    At to ->
        all
            (\loop -> not (Set.member place loop.body) || Set.member to loop.body)
            on.loops
            && any (Set.member to . (.body)) on.loops
    Out -> False
    Graph.Exit -> False

outcomeOf :: EventName -> Gen AnyOutcome
outcomeOf = outcomeIn []

-- | 'outcomeOf', one of these outcomes first.
outcomeIn :: [AnyOutcome] -> EventName -> Gen AnyOutcome
outcomeIn own name =
    maybe
        (fromMaybe Gen.discard (genOutcomeNamed name))
        pure
        (find ((== name) . Catalog.outcomeEvent) own)

-- | The run after these events, from 'started'; the events must be a log the fold accepts.
runAt :: [Event] -> RunState
runAt = runUnder start

-- | 'runAt' for a run started so.
runUnder :: Start -> [Event] -> RunState
runUnder from events = replayedOn g . logOf $ Started from :| events

-- | The run after this log on this graph; it must be one the fold accepts.
replayedOn :: OpenGraph -> NonEmpty Envelope -> RunState
replayedOn on = fromRight' . replay on

-- | The flows' step table and the roles' families the build exports as STATE_STEPS and STATE_ROLES (kernel/default.nix).
loadSteps :: IO Steps
loadSteps = loadStepsWith Map.empty

-- | 'loadSteps' with these roles, each named with its family, added to the build's list.
loadStepsWith :: Map Text Text -> IO Steps
loadStepsWith members = do
    listed <- either fail pure =<< eitherDecodeFileStrict =<< getEnv "STATE_ROLES"
    table <- LBS.readFile =<< getEnv "STATE_STEPS"
    either
        (fail . Text.unpack . Text.unlines)
        pure
        (parseRoles (encode (Map.union members listed)) >>= (`parseSteps` table))
