-- | Runs of the engineer flow, for the specs that read a run's state.
module Run.Testlib.RunGen (
    g,
    graphed,
    tenXGraph,
    architectGraph,
    upgraderGraph,
    fleetGraph,
    reviewGraph,
    finalized,
    ticketWritten,
    givenPrompt,
    spawnPrompt,
    securityGraph,
    securityScope,
    scopedIn,
    forkGraph,
    flowGraph,
    tenXAt,
    tenXReplay,
    tenXLog,
    resumeTail,
    childLead,
    happyPath,
    toSlice,
    oneSliceMerged,
    refined,
    refinedTranscript,
    researchedIn,
    spawnedIn,
    enoughIn,
    toPlan,
    toPick,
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
import Data.ByteString.Lazy qualified as LBS
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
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
import Engine.Graph.Step (EventName (..))
import Engine.Graph.Stored.StateName (StateName (..), stateNameText)
import Engine.Graph.Ty (NotSum, TyOf (..))
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Principal (Link (..), Parent (..), Principal (..))
import Facts.Delivery.Api (Outcome (..))
import Facts.Planning.Api (Outcome (..))
import Facts.Review.Api (Outcome (..))
import Facts.Workgraph.Api (
    Outcome (..),
    Sing (Refactor),
    SliceEnding (..),
    SliceMove (..),
    WorkgraphEvent (..),
    engineers,
 )
import Facts.Workgraph.Testlib.SliceGen (sliceOf)
import Flows.Architect.Api (architect)
import Flows.Blocks.Api (review, reviewRun)
import Flows.Blocks.Testlib.Collect (Sing (Collect))
import Flows.Chief.Api (fleet)
import Flows.Engineer.Api (engineer)
import Flows.Review.Api (prReview)
import Flows.Tenx.Api (tenX)
import Flows.Upgrader.Api (upgrader)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Run.Catalog (AnyOutcome, outcome)
import Run.Catalog qualified as Catalog
import Run.Event
import Run.Fold (Append (..), append, childFork, replay)
import Run.State (Refusal, RunState (..))
import Run.Table (Steps, parseRoles, parseSteps)
import Run.Testlib.EventGen (genOutcomeNamed)
import Run.Testlib.LogLines (fuelSet, line, logOf, start, started)
import Run.Testlib.Outcomes (pickOf, runOf)
import Shared.Stored.FlowName (FlowName (..), LedFlow (..))
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    DraftPr (..),
    PlanCall (..),
    RunFlow (..),
    Shape (..),
    Task (..),
    Url (..),
 )
import Shared.Testlib.Spelled (fromRight', listedOf, runId, sliceId)
import Shared.Testlib.TaskFixtures (mergeSha, sha, ticketUrl)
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
tenXLog tasks events = logOf (OfEngine (Started tenXStart) :| toFanOut <> events)
  where
    tenXStart = start {Event.flow = Leads TenX}
    toFanOut =
        [ fuelSet Balanced
        , OfEngine (Overridden (StateName "breakdown") "the plan is agreed")
        , stepTook (BreakdownDone engineers (listedOf tasks))
        ]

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
    [ OfWorkgraph (SliceAdded (sliceOf "s1" []))
    , Took mempty (outcome SliceDone)
    , OfWorkgraph (SliceMoved (sliceId "s1") (WorkerSent 1))
    , OfWorkgraph (SliceMoved (sliceId "s1") (WorkerEnded 1 BriefDone Set.empty))
    , OfWorkgraph (SliceMoved (sliceId "s1") (SliceMerged mergeSha Nothing))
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

-- | From the gather to the first review's pick, its one slice merged and the review with rows.
toPick :: [Event]
toPick =
    toSlice
        <> oneSliceMerged
        <> [ Took mempty (runOf "refactor")
           , stepTook (RefactorDone sha)
           , stepTook (ReviewRows sha)
           ]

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
        StateName "slice" -> [(5, pure [OfWorkgraph (SliceAdded (sliceOf "s1" []))])]
        StateName "implementers" -> [(5, pure oneMerged)]
        _ -> []
    oneMerged = [e | e@(OfWorkgraph (SliceMoved _ _)) <- oneSliceMerged]
    {- Past a fork of child runs, such as the engineer's review: a child's
    spawn and hand-back would name a run the store lacks, which a property
    storing the log refuses, so an override moves the run to where the
    await's done lands.
    -}
    pastChildRuns place =
        [ (5, pure [OfEngine (Overridden (placeName after) "past the child runs")])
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
runUnder from events = replayedOn g . logOf $ OfEngine (Started from) :| events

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
