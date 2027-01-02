module Run.FoldSpec (spec) where

import Control.Monad (foldM, void)
import Data.Bifunctor (bimap)
import Data.Either (isLeft, isRight)
import Data.Foldable (for_, toList)
import Data.Functor ((<&>))
import Data.List (
    find,
    genericLength,
    inits,
    intercalate,
    isPrefixOf,
    mapAccumL,
 )
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Combinator qualified as Combinator
import Engine.Graph.Flow (
    Flow (..),
    Group (..),
    Name (..),
    Runner (..),
    scopePath,
    unqualify,
 )
import Engine.Graph.Graph (
    Arrow (..),
    Cap (..),
    Edge (..),
    Node (..),
    OpenGraph (..),
    Place (..),
    graph,
    placeName,
    places,
 )
import Engine.Graph.Graph qualified as Graph
import Engine.Graph.Meter (someMeterName)
import Engine.Graph.Path (ty, unrecorded)
import Engine.Graph.Step (
    EventName (..),
    OutcomeName (..),
    StepSet (stepName),
    spawnedOutcome,
 )
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..), stateNameText)
import Engine.Graph.Stored.Step.Fuel (Outcome (LevelSet), Sing (Fuel))
import Engine.Graph.Stored.Waiting (Waiting (Ci))
import Engine.Plan.Work qualified as Work
import Engine.Run.Rung qualified as Role (Rung (..))
import Engine.Run.Stored.Child (
    Child (..),
    Said (..),
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Event (
    EngineEvent (..),
    Note (..),
    RefusalCode (..),
    Session (..),
    Start (..),
 )
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Parent (..),
    Principal (..),
 )
import Engine.Run.Stored.Span (
    Checkout (..),
    Harness (..),
    SpanEnding (..),
    SpanStart (..),
    TokenWord (..),
    Told (..),
    toldWord,
    unreported,
 )
import Engine.Run.Stored.Span qualified as Event (SpanOrigin (Continues, Fresh))
import Engine.Run.Stored.Weight (Weight (..))
import Engine.Testlib.ChildGen (childOf, genSaid, genStop)
import Engine.Testlib.SpanGen (genSpanEnding, genTold)
import Facts.Delivery.Api (Outcome (..), Sing (SimplifyPR))
import Facts.Feedback.Api (FeedbackEvent (..))
import Facts.Gaps.Api (GapEvent (..), Tracked (..))
import Facts.Gaps.Api qualified as Gap
import Facts.Gaps.Testlib.GapGen (bareGap)
import Facts.Notes.Api (
    Bound (CurrentFleetGoal, NewestPlan),
    Instruction (..),
    InstructionKind (..),
    NoteEvent (..),
    RankedBy (..),
    Retier (..),
    tiersFor,
 )
import Facts.Planning.Api (
    Outcome (..),
    PlanningEvent (..),
    Sing (PlanS),
    correctionText,
 )
import Facts.Questions.Api (
    Above (..),
    Asker (..),
    Asking (..),
    Basis (..),
    Decider (..),
    Decision (..),
    Kind (Design, Fact, Pick, Security),
    Need (..),
    Pending (..),
    Proposal (..),
    Question (..),
    QuestionEvent (..),
    Reading (..),
    Refusal (ConfirmedRules, MayNotRule, MustAnswer, NoBasis),
    Waits (..),
    deliver,
    handback,
 )
import Facts.Questions.Api qualified as Ask
import Facts.Questions.Testlib.QuestionGen (
    genProposal,
    genQuestion,
    genReading,
    genReply,
 )
import Facts.Review.Api (
    DiffFacts (..),
    Outcome (..),
    ReviewEvent (..),
    Reviewer (Grouped),
    ReviewerId (GroupId),
    ReviewerMove (..),
    ShardRef (WholeDiff),
    Sing (HandBack),
    Slot (..),
    Tier (Code),
    Tiered (..),
    skeptic,
    wholeDiff,
 )
import Facts.Review.Api qualified as Cause
import Facts.Review.Api qualified as Log
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as Reviewer
import Facts.Review.Testlib.FindingGen (
    genDecision,
    genFinding,
    genFindingId,
    genLocation,
    genVerification,
 )
import Facts.Review.Testlib.Fixtures qualified as Review
import Facts.Review.Testlib.SourceGen (genSource, genSourceOf)
import Facts.Roadmap.Api qualified as Roadmap (
    Item (..),
    Refusal (NoPr),
    Source (TakenFrom),
    Taken (..),
    Writer (AnyRun),
    emptyRoadmap,
    items,
    loggedBy,
    roadmapEventType,
    take,
 )
import Facts.Roadmap.Testlib.Fixtures qualified as Roadmap (
    added,
    addedUpper,
    itemOf,
    leftOpenThere,
    lower,
    seenMerged,
 )
import Facts.Roadmap.Testlib.RoadmapGen qualified as Roadmap (
    Accepted (..),
    genAccepted,
 )
import Facts.Workgraph.Api (
    Outcome (..),
    Sing (Breakdown, Merge, Refactor),
    Slice (..),
    SliceEnding (..),
    SliceJob (..),
    SliceMove (..),
    TaskState (..),
    TaskWork,
    WorkgraphEvent (..),
    engineers,
    implementers,
    reviewAgents,
 )
import Facts.Workgraph.Api qualified as Task
import Facts.Workgraph.Testlib.SliceGen (genTaskState, sliceOf)
import Flows.Blocks.Api qualified as Block
import Flows.Blocks.Testlib.Collect (Sing (Collect))
import Flows.Engineer.Api (engineer)
import Flows.Review.Api (prReview)
import Hedgehog (
    Gen,
    PropertyT,
    annotate,
    annotateShow,
    assert,
    cover,
    discard,
    evalEither,
    evalMaybe,
    failure,
    forAll,
    success,
    (/==),
    (===),
 )
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event qualified as Chief
import Run.Catalog (
    AnyOutcome (..),
    Layer (PickLayer),
    flowOutcomes,
    outcome,
    outcomeEvent,
    termSteps,
    unrecordedEvents,
 )
import Run.Event
import Run.Fold
import Run.Fold qualified as Fold
import Run.Lifecycle (Barred (..))
import Run.Role (drawnOutcomes)
import Run.Role qualified as Role
import Run.State hiding (Answer (..), Untriaged (..))
import Run.State qualified as State
import Run.Testlib.ChiefGen (genAct, genItemKey)
import Run.Testlib.ContextRun qualified as ContextRun
import Run.Testlib.EventGen (
    answeredHere,
    asksAt,
    corrected,
    genDecider,
    genEnvelope,
    genEvent,
    genInstruction,
    outcomeNames,
 )
import Run.Testlib.FlowGen (
    AnyFlow (..),
    builds,
    composes,
    genFlow,
    genWalk,
    threeWay,
    threeWayGraph,
    threeWayPick,
 )
import Run.Testlib.LogLines (
    fuelSet,
    hookLine,
    line,
    lineOf,
    logOf,
    started,
    unlabelled,
    untiered,
 )
import Run.Testlib.ObservationGen (genObservation)
import Run.Testlib.Outcomes (pickOf, runOf, skipOf)
import Run.Testlib.RunGen (
    architectGraph,
    childLead,
    enoughIn,
    finalized,
    fleetGraph,
    flowGraph,
    forkGraph,
    g,
    genAccepted,
    genAcceptedOn,
    givenPrompt,
    graphed,
    happyPath,
    outcomeOf,
    refined,
    researchedIn,
    reviewGraph,
    securityGraph,
    securityScope,
    spawnPrompt,
    spawnedIn,
    tenXAt,
    tenXGraph,
    ticketWritten,
    toPlan,
    toSlice,
    upgraderGraph,
 )
import Run.Testlib.SessionGen (launchIn)
import Run.Testlib.SpanLines (agentBegan, childSpawned)
import Shared.Artifact (Snapshot (..), register)
import Shared.Stored.Artifact qualified as Registry
import Shared.Stored.FlowName (FlowName (..), LedFlow (..))
import Shared.Stored.Fuel (Area, Fuel (..), everyArea)
import Shared.Stored.Id (
    AgentId (..),
    Digest (..),
    EventId (..),
    EventRef (EventRef),
    RunId,
    SessionId (..),
    SpanId (..),
 )
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.QId (QId (..), qidText)
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.StepArtifact (
    BreakdownTasks (..),
    Check (..),
    Commit (..),
    Judgement (..),
    Label (..),
    Picks (..),
    PlanCall (..),
    RunFlow (..),
    Shape (..),
    Task (..),
    TaskId (..),
    Url (..),
    VerdictKey (..),
    nonBlankText,
 )
import Shared.Stored.Text (oneLineText)
import Shared.Stored.Tier (Tier (..))
import Shared.Stored.Trigger (Trigger (ByInit))
import Shared.Testlib.IdGen (genVerdicts)
import Shared.Testlib.Spelled (
    absolutePath,
    listedOf,
    oneLine,
    requirementId,
    run,
    runId,
    shardId,
    sliceId,
    titled,
    uri,
    verbatim,
 )
import Shared.Testlib.TaskFixtures (
    commit,
    mergeSha,
    plainTask,
    refTo,
    roundTask,
    sha,
    ticketUrl,
 )
import Shared.Testlib.TaskGen (genRunFlow)
import Shared.Testlib.TextGen (genNonBlank, genOneLine, genText)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "Run.Fold" $ do
    describe "touchedSince, the union of a fix round's Touches" $ do
        it "law: the union is the same in any order of the fixers' hand-backs"
            . hedgehog
            $ do
                logged <- forAll (genLinesAt 0 20)
                shuffled <- forAll (Gen.shuffle logged)
                touchedSince 10 shuffled === touchedSince 10 logged

        it "law: a fixer's hand-back naming no Touches adds nothing" . hedgehog $ do
            logged <- forAll (genLinesAt 0 20)
            at <- forAll (Gen.integral (Range.linear 10 20))
            touchedSince 10 (logged <> [handbackAt at Set.empty]) === touchedSince 10 logged

        it "law: an earlier round's hand-backs never change this round's union"
            . hedgehog
            $ do
                earlier <- forAll (genLinesAt 0 9)
                logged <- forAll (genLinesAt 10 20)
                touchedSince 10 (earlier <> logged) === touchedSince 10 logged

        it "holds every area a fixer of this round named" . hedgehog $ do
            logged <- forAll (genLinesAt 0 20)
            areas <- forAll genAreas
            at <- forAll (Gen.integral (Range.linear 10 20))
            assert
                (areas `Set.isSubsetOf` touchedSince 10 (logged <> [handbackAt at areas]))

    it
        "names every edge of the engineer, 10x, architect, upgrader and review flows by exactly one kind of outcome"
        $
        -- A fan-out's stays are its children's events, as is a fork of child runs' spawn: the
        -- child's init. A scope's are named bare. An await and a pure join go on by no event, a
        -- researcher or review-lead hands back by no edge, wherever the run is, and an
        -- implementer's done is its slice's, a reviewer's its reviewer's.
        foldr
            Set.delete
            outcomeNames
            ( map
                outcomeEvent
                -- The engineer's own first review is historical: no flow draws it.
                [ outcome ResearchHandedBack
                , outcome DeriskResearchHandedBack
                , outcome ReviewCodeHandedBack
                , outcome (ReviewClean sha)
                , outcome (ReviewRows sha)
                ]
                <> unrecordedEvents
            )
            `shouldBe` Set.fromList
                [ event
                | flow <- [g, tenXGraph, architectGraph, upgraderGraph, fleetGraph, reviewGraph]
                , ((place, name), edge) <- Map.toList flow.edges
                , edge.arrow /= Stay
                , isNothing (unrecorded flow place)
                , isNothing (childFork flow place)
                , let event =
                        EventName (StateName (snd (unqualify (stateNameText name.step)))) name.outcome
                , -- The review's gather.done is an edge the shell records, never the lead.
                event `notElem` unrecordedEvents
                ]

    describe "a review's log" $ do
        let reviewed = fmap (.review) . replayRun g
            fid = Review.findingId "1.blockers.1"
            raisedAt location =
                OfReview
                    ( FindingRaised
                        (Log.At (Log.ThisRound Log.WholeDiff Nothing))
                        (Review.findingAt "1.blockers.1" location Review.Major)
                    )
            raised = raisedAt (Review.InFile (Review.path "src/Main.hs"))
        it "refuses a decision on a finding the review never raised" $
            reviewed [OfReview (FindingTriaged fid (Review.Kept Review.Minor Review.Other))]
                `shouldBe` Left (ReviewRefused (Log.UnknownFinding fid))
        it "refuses a drop of a locked reviewer" $
            let slot = Slot (Review.LaneId Review.RegressionsLane) WholeDiff
             in reviewed
                    [ OfReview (ReviewerPlanted (wholeDiff Review.regressions))
                    , OfReview (ReviewerDropped slot)
                    ]
                    `shouldBe` Left (ReviewerRefused (Reviewer.KeptLocked slot))
        it "refuses another finding under a raised finding's id" $
            reviewed
                [raised, raisedAt (Review.atLine (Review.path "src/Main.hs") (Review.line 3))]
                `shouldBe` Left (ReviewRefused (Log.FindingTaken fid))
        it "takes the same finding raised again as a no-op that keeps its decision" $
            reviewed
                [ raised
                , OfReview (FindingTriaged fid (Review.Kept Review.Minor Review.Other))
                , raised
                ]
                `shouldBe` reviewed
                    [raised, OfReview (FindingTriaged fid (Review.Kept Review.Minor Review.Other))]
        it "refuses a verdict on a finding the review never raised" . hedgehog $ do
            verification <- forAll genVerification
            reviewed [OfReview (FindingVerified fid verification)]
                === Left (ReviewRefused (Log.UnknownFinding fid))
        it "keeps the latest verdict on each raised finding" . hedgehog $ do
            verdicts <- forAll (Gen.nonEmpty (Range.linear 1 5) genVerification)
            ( Map.lookup fid . (.verifications)
                    <$> reviewed (raised : map (OfReview . FindingVerified fid) (toList verdicts))
                )
                === Right (Just (NonEmpty.last verdicts))
        let api = shardId "api"
            plannedFor file =
                OfReview
                    ( ShardPlanned
                        ( Log.Shard
                            api
                            (titled "the API")
                            (titled "its handlers change together")
                            (Review.path file :| [])
                            []
                            []
                            Log.Whole
                        )
                    )
        it "refuses another shard under a planned shard's id" $
            reviewed [plannedFor "src/Api.hs", plannedFor "src/Ui.hs"]
                `shouldBe` Left (ReviewRefused (Log.ShardTaken api))
        it "takes the same shard planned again as a no-op" $
            reviewed [plannedFor "src/Api.hs", plannedFor "src/Api.hs"]
                `shouldBe` reviewed [plannedFor "src/Api.hs"]
        let readIn shard = OfReview (FileReviewed (GroupId 1) shard (Review.path "src/Api.hs"))
            raisedIn = raisedInAs "1.blockers.1"
            raisedInAs fid' shard =
                OfReview
                    ( FindingRaised
                        (Log.At (Log.ThisRound shard Nothing))
                        (Review.findingAt fid' (Review.InFile (Review.path "src/Api.hs")) Review.Major)
                    )
        it "refuses a file read in a shard the lead never planned" $
            reviewed [readIn (Log.Planned api)]
                `shouldBe` Left (ReviewRefused (Log.UnknownShard api))
        it "refuses a finding raised in a shard the lead never planned" $
            reviewed [raisedIn (Log.Planned api)]
                `shouldBe` Left (ReviewRefused (Log.UnknownShard api))
        it "takes a file read and a finding raised in a planned shard" $
            Map.keys . (.found)
                <$> reviewed
                    [plannedFor "src/Api.hs", readIn (Log.Planned api), raisedIn (Log.Planned api)]
                `shouldBe` Right [fid]
        it "refuses a file read in the whole diff once a shard is planned" $
            reviewed [plannedFor "src/Api.hs", readIn Log.WholeDiff]
                `shouldBe` Left (ReviewRefused Log.MixedShards)
        it "refuses a finding raised in the whole diff once a shard is planned" $
            reviewed [plannedFor "src/Api.hs", raisedIn Log.WholeDiff]
                `shouldBe` Left (ReviewRefused Log.MixedShards)
        it "refuses a shard planned after a file read in the whole diff" $
            reviewed [readIn Log.WholeDiff, plannedFor "src/Api.hs"]
                `shouldBe` Left (ReviewRefused Log.MixedShards)
        it "refuses a shard planned after a finding raised in the whole diff" $
            reviewed [raisedIn Log.WholeDiff, plannedFor "src/Api.hs"]
                `shouldBe` Left (ReviewRefused Log.MixedShards)
        it "takes an earlier round's finding beside planned shards, in either order" $ do
            let
                -- Raised in the round past the earlier one's.
                raisedIn' = raisedInAs "2.blockers.1"
                earlier =
                    OfReview
                        ( FindingRaised
                            (Log.At (Log.PostedIn (Review.round' 1)))
                            ( Review.findingAt
                                "1.tests.1"
                                (Review.InFile (Review.path "src/Api.hs"))
                                Review.Minor
                            )
                        )
            Map.keys . (.found)
                <$> reviewed [earlier, plannedFor "src/Api.hs", raisedIn' (Log.Planned api)]
                `shouldBe` Right [Review.findingId "1.tests.1", Review.findingId "2.blockers.1"]
            Map.keys . (.found) <$> reviewed [plannedFor "src/Api.hs", earlier]
                `shouldBe` Right [Review.findingId "1.tests.1"]
        it "gather_is_total" . hedgehog $ do
            let every = [minBound .. maxBound]
            kinds <- forAll (Gen.choice [pure every, Gen.subsequence every])
            gathered <-
                forAll
                    ( Gen.shuffle
                        =<< traverse (\kind -> (,) <$> Gen.enumBounded <*> genSourceOf kind) kinds
                    )
            -- A repo with no ADR logs no index: a gather is whole without it.
            let optional = [Log.BodyOf Log.AdrIndex]
                missing = filter (`notElem` (kinds <> optional)) every
            cover 5 "every required kind" (null missing)
            cover 5 "no optional kind" (all (`notElem` kinds) optional)
            log' <-
                evalEither
                    (reviewed (map (OfReview . uncurry ReviewGathered) gathered))
            Log.gatherComplete log'
                === maybe (Right ()) (Left . Log.GatherIncomplete) (nonEmpty missing)
        it "a_round_gathering_the_same_source_again_logs_it_once" . hedgehog $ do
            origin <- forAll Gen.enumBounded
            source <- forAll genSource
            let once = [OfReview (ReviewGathered origin source)]
            reviewed (once <> once) === reviewed once
        it "a_round_never_gathers_a_kind_twice" . hedgehog $ do
            kind <- forAll Gen.enumBounded
            let ofKind = (,) <$> Gen.enumBounded <*> genSourceOf kind
            earlier <- forAll ofKind
            later <- forAll (Gen.filter (/= earlier) ofKind)
            reviewed
                (map (OfReview . uncurry ReviewGathered) [earlier, later])
                === Left (ReviewRefused (Log.GatheredTwice kind))

    describe "a triage's judgement (picksFrom)" $ do
        -- Each finding raised once, under its own id, in an earlier round: any decision takes.
        let genFindings =
                Map.elems . Map.fromList . map (\f -> (f.id, f))
                    <$> Gen.list (Range.linear 0 5) (genFinding genFindingId genLocation)
            settledBy findings decisions =
                either (error . show) id $
                    foldM
                        (flip (Log.raised (Log.PostedIn (Review.round' 1))))
                        Log.empty
                        findings
                        >>= \log' ->
                            foldM (\l (fid, d) -> Log.triaged fid d l) log' decisions
                                >>= Log.settled
            decideEach = traverse (\f -> (f.id,) <$> genDecision)
        it "a_later_triage_wins_on_each_finding_it_decides_and_keeps_the_rest"
            . hedgehog
            $ do
                findings <- forAll genFindings
                first' <- forAll (decideEach findings)
                later <- forAll (decideEach =<< Gen.subsequence findings)
                verdicts <- forAll genVerdicts
                cover 10 "a later decision" (not (null later))
                picksFrom verdicts (settledBy findings (first' <> later))
                    === picksFrom
                        verdicts
                        ( settledBy
                            findings
                            (Map.toList (Map.union (Map.fromList later) (Map.fromList first')))
                        )
        it "a_triage_of_no_finding_has_no_row_and_its_verdicts" . hedgehog $ do
            verdicts <- forAll genVerdicts
            picksFrom verdicts (settledBy [] []) === Picks Set.empty verdicts
        it "rows_each_kept_finding_by_its_id_and_keeps_the_verdicts"
            . hedgehog
            $ do
                findings <- forAll genFindings
                decisions <- forAll (decideEach findings)
                verdicts <- forAll genVerdicts
                let picks = picksFrom verdicts (settledBy findings decisions)
                    kept = [Label (Review.findingIdText fid) | (fid, Review.Kept _ _) <- decisions]
                cover 10 "a kept finding" (not (null kept))
                (picks.rows, picks.verdicts) === (Set.fromList kept, verdicts)

    describe "a review's gather" $ do
        let replayed = replayRun reviewGraph . gatheredOn reviewGraph
            gathered events = (.review.sources) <$> replayed events
            -- The sources a review's shell reads itself.
            mechanical =
                OfReview
                    ( ReviewGathered
                        Log.Gathered
                        ( Log.DiffIndex
                            Log.Diff
                                { base = Nothing
                                , headSha = Nothing
                                , lastPosted = Nothing
                                , files = []
                                , lines = Nothing
                                }
                        )
                    )
                    : [ OfReview (ReviewGathered Log.Gathered (Log.Body kind ""))
                      | kind <-
                            [Log.PrBody, Log.LinkedIssue, Log.RepoRules, Log.SimilarPrs, Log.EarlierThreads]
                      ]
            -- The gather's write of a review with no parent.
            ownWrite = Fold.gatherWrite mempty [] mechanical
            researcher = AgentRole "researcher"
            -- The spawn and its span, logged together, then its hand-back: the span is seq n.
            handedBackBy = handedBackAs (Told ReadyWord)
            handedBackAs told spawn role n text =
                [ spawn
                , agentSpawned role "Read it."
                , spanEnded n (WithHandback told text)
                ]
            -- A parent's log, its start seq 0: each loop's researcher spawned, then handed back.
            parentOf flow events = toList (logOf (OfEngine (Started (startOf flow (ByUser OwnPr))) :| events))
            inGather = handedBackBy (tookIn (scopePath Block.gatherName) ResearchSpawned) researcher
            inDerisk = handedBackBy (tookIn (scopePath Block.deriskName) DeriskResearchSpawned)
            inDeriskAs told = handedBackAs told (tookIn (scopePath Block.deriskName) DeriskResearchSpawned)
            -- An engineer parent's derisk researchers, each handing back as told, spans at seq 2, 5, 8 ...
            derisked handbacks =
                parentOf
                    Engineer
                    ( concat
                        [ inDeriskAs told researcher n text
                        | ((told, text), n) <- zip handbacks [2, 5 ..]
                        ]
                    )
            -- Each source a review under this parent inherits, by kind.
            inheritedFrom parent =
                [ (kind, text)
                | OfReview (ReviewGathered Log.Inherited (Log.Body kind text)) <-
                    Fold.gatherWrite mempty parent []
                ]
            -- The risk an engineer child inherits, none read as empty.
            inheritedRisk parent = Text.concat [text | (Log.Risk, text) <- inheritedFrom parent]
            -- A hand-back whose token carries research: facts, a decision or a blocker.
            research told = toldWord told `elem` [ReadyWord, NeedsDecisionWord, BlockedWord]
            -- The risk loop's picks: no flow but the review draws them.
            pick way =
                fromMaybe
                    (error ("no pick risk." <> way))
                    ( find
                        ((== EventName (StateName "risk") (OutcomeName (Text.pack way))) . outcomeEvent)
                        (foldMap flowOutcomes (termSteps Block.reviewRun))
                    )
            enough = [Took mempty (pick "enough"), tookIn (scopePath "risk") NotesDone]
            -- The risk loop's researcher, its span at seq n, then the loop's end.
            riskResearched n = riskBy researcher n "READY a risk"
            riskBy role n text =
                Took mempty (pick "research")
                    : handedBackBy (tookIn (scopePath "risk") DeriskResearchSpawned) role n text
                        <> enough
            -- The causes a replay lists, by id and title, and the skeptics that listed none.
            listedBy events =
                ( \state ->
                    ( [ (Cause.causeIdText cause.id, nonBlankText cause.title)
                      | cause <- Cause.causes state.review.causes
                      ]
                    , state.review.causes.silent
                    )
                )
                    <$> replayed events
            -- The pr-review graph, each write as the shell logs it.
            prGraph = graphed prReview
            prReplayed = replayRun prGraph . gatheredOn prGraph
            skepticSpawn = tookIn (scopePath "risk") DeriskResearchSpawned
            -- The skeptic spawned at seq 10, its span 11, handing back after the plan or before it.
            -- As the shell logs it: the skeptic joins the researchers' family.
            skepticRun =
                [ skepticSpawn
                , OfEngine
                    ( SpanStarted
                        ( SpanStart
                            skeptic
                            researcher
                            (Harness "claude-code")
                            "Read it."
                            Nothing
                            Nothing
                            Nothing
                            NoRepo
                            Event.Fresh
                        )
                    )
                , spanEnded 11 (WithHandback (Told ReadyWord) "READY\nC1. a lock is taken twice")
                ]
            plan =
                tookIn
                    mempty
                    (ReviewPlanDone (Tiered Code (DiffFacts False False)) [])
            prNotes = tookIn (scopePath "risk") NotesDone
            prCauses st = [Cause.causeIdText c.id | c <- Cause.causes st.review.causes]
            owned = tookIn mempty OwnersDone
            regroup = tookIn mempty TriageRegroup
            -- One reviewer planted by the plan, sent and handed back.
            reviewedRound =
                [ OfReview (ReviewerPlanted (wholeDiff (Grouped 1 (requirementId 1 :| []))))
                , plan
                , prNotes
                , owned
                , OfReview (ReviewerMoved (Slot (GroupId 1) WholeDiff) ReviewerSent)
                , OfReview
                    ( ReviewerMoved
                        (Slot (GroupId 1) WholeDiff)
                        (ReviewerHandedBack (Told ReadyWord) Nothing)
                    )
                ]
            -- How many times the writes log the risk.
            prRisks events =
                length
                    [ ()
                    | OfReview (ReviewGathered _ (Log.Body Log.Risk _)) <- gatheredOn prGraph events
                    ]
        it "pr-review: the lead plans while the skeptic works, then awaits it" $
            atName <$> prReplayed (ownWrite <> take 2 skepticRun <> [plan])
                `shouldBe` Right (Just (StateName "risk/researchers"))
        it
            "pr-review: the skeptic's hand-back during the plan lands on its fork, its causes listed at notes"
            $ ( (\st -> (atName st, prCauses st))
                    <$> prReplayed (ownWrite <> skepticRun <> [plan, prNotes])
              )
                `shouldBe` Right (Just (StateName "owners"), ["C1"])
        it
            "pr-review: the skeptic's hand-back after the plan lands on its fork, its causes listed at notes"
            $ ( (\st -> (atName st, prCauses st))
                    <$> prReplayed
                        (ownWrite <> take 2 skepticRun <> [plan] <> drop 2 skepticRun <> [prNotes])
              )
                `shouldBe` Right (Just (StateName "owners"), ["C1"])
        it
            "pr-review: a regroup round passes the skeptic's await at once, its risk logged once"
            $ let regrouped = ownWrite <> skepticRun <> reviewedRound <> [regroup, plan]
               in ( atName <$> prReplayed regrouped
                  , (\st -> (atName st, prCauses st)) <$> prReplayed (regrouped <> [prNotes])
                  , prRisks (regrouped <> [prNotes])
                  )
                    `shouldBe` ( Right (Just (StateName "risk/notes"))
                               , Right (Just (StateName "owners"), ["C1"])
                               , 1
                               )
        it
            "logs the risk loop's hand-backs as its risk at its notes, and ends with every kind"
            $ fmap
                (Map.lookup (Log.BodyOf Log.Risk))
                (gathered (ownWrite <> riskResearched 12))
                `shouldBe` Right (Just (Log.Gathered, Log.Body Log.Risk "## researcher\n\nREADY a risk"))
        it "refuses the gather's end while any kind of source is missing" $
            gathered (Fold.gatherWrite mempty [] (drop 1 mechanical) <> enough)
                `shouldBe` Left (ReviewRefused (Log.GatherIncomplete (Log.DiffIndexKind :| [])))
        it "logs an empty code context for a review with no engineer parent" $
            fmap
                (Map.lookup (Log.BodyOf Log.CodeContext))
                (gathered ownWrite)
                `shouldBe` Right (Just (Log.Gathered, Log.Body Log.CodeContext ""))
        it "leaves a review with no engineer parent at its risk loop's pick" $
            atName <$> replayed ownWrite `shouldBe` Right (Just (StateName "risk"))
        -- 'mechanical' holds no ADR index, as an older kernel's gather logged none.
        it
            "takes an engineer child's risk loop to its end in the gather's write, with no ADR index logged"
            $ atName
                <$> replayed (Fold.gatherWrite mempty (parentOf Engineer []) mechanical)
                `shouldBe` Right (Just (StateName "review_plan"))
        it "keeps the ADR index a gather logged" $ do
            let adrIndex = Log.Body Log.AdrIndex "- docs/adrs/0001-x.md - X"
            Map.lookup (Log.BodyOf Log.AdrIndex)
                <$> gathered
                    ( Fold.gatherWrite
                        mempty
                        (parentOf Engineer [])
                        (mechanical <> [OfReview (ReviewGathered Log.Gathered adrIndex)])
                    )
                `shouldBe` Right (Just (Log.Gathered, adrIndex))
        it
            "inherits an engineer's gather hand-backs as code context and its derisk ones as risk"
            $ inheritedFrom
                ( parentOf
                    Engineer
                    ( inGather 2 "READY callers of parse"
                        <> inDerisk (AgentRole "skeptic") 5 "READY it breaks on empty input"
                        <> inDerisk researcher 8 "READY empty input is rejected upstream"
                    )
                )
                `shouldBe` [ (Log.CodeContext, "## researcher\n\nREADY callers of parse")
                           ,
                               ( Log.Risk
                               , "## skeptic\n\nREADY it breaks on empty input\n\n## researcher\n\nREADY empty input is rejected upstream"
                               )
                           ]
        it "inherits an engineer's loop with no hand-back as an empty source" $
            inheritedFrom
                ( parentOf
                    Engineer
                    ( take 2 (inGather 2 "READY never handed back")
                        <> inDerisk researcher 4 "READY a risk"
                    )
                )
                `shouldBe` [(Log.CodeContext, ""), (Log.Risk, "## researcher\n\nREADY a risk")]
        it "inherits no FAILED hand-back as a source" $
            inheritedRisk
                ( derisked
                    [(Told FailedWord, "FAILED no access"), (Told ReadyWord, "READY a risk")]
                )
                `shouldBe` "## researcher\n\nREADY a risk"
        it "inherits no blank hand-back as a source" $
            inheritedRisk
                (derisked [(Told ReadyWord, " \n"), (Told ReadyWord, "READY a risk")])
                `shouldBe` "## researcher\n\nREADY a risk"
        it
            "lists an engineer's skeptics' causes, numbered across them, and no researcher's"
            $ listedBy
                ( Fold.gatherWrite
                    mempty
                    ( parentOf
                        Engineer
                        ( inDerisk skeptic 2 "READY 1 cause\nC1. empty input crashes - verified"
                            <> inDerisk researcher 5 "READY\nC1. a researcher's line"
                            <> inDerisk skeptic 8 "READY\n- **C1.** the cache is stale - unchecked"
                        )
                    )
                    mechanical
                )
                `shouldBe` Right
                    (
                        [ ("C1", "empty input crashes - verified")
                        , ("C2", "the cache is stale - unchecked")
                        ]
                    , 0
                    )
        it "lists the causes its own risk loop's skeptic handed back" $
            listedBy (ownWrite <> riskBy skeptic 12 "READY\nC1. a lock is taken twice")
                `shouldBe` Right ([("C1", "a lock is taken twice")], 0)
        it "counts a skeptic that listed no cause line" $
            listedBy (ownWrite <> riskBy skeptic 12 "READY 1. **a lock is taken twice**")
                `shouldBe` Right ([], 1)
        it "logs no causes for a risk no skeptic handed back" $
            [ listed
            | OfReview (CausesListed listed) <-
                gatheredOn reviewGraph (ownWrite <> riskBy researcher 12 "READY\nC1. a fact")
            ]
                <> [ listed
                   | OfReview (CausesListed listed) <-
                        Fold.gatherWrite mempty (derisked [(Told ReadyWord, "C1. a fact")]) mechanical
                   ]
                `shouldBe` []
        it "replays a log older than causes, its skeptic's lines listing none" $
            listedBy
                ( filter
                    (\case OfReview (CausesListed _) -> False; _ -> True)
                    ( Fold.gatherWrite
                        mempty
                        (parentOf Engineer (inDerisk skeptic 2 "READY\nC1. empty input crashes"))
                        mechanical
                    )
                )
                `shouldBe` Right ([], 0)
        it "an_inherited_source_holds_each_research_hand-back_with_text_and_no_other"
            . hedgehog
            $ do
                handbacks <- forAll (Gen.list (Range.linear 0 8) ((,) <$> genTold <*> Gen.bool))
                let marker i = "<fact " <> Text.pack (show i) <> ">"
                    risk =
                        inheritedRisk
                            ( derisked
                                [ (told, if blank then " \n" else marker i)
                                | (i, (told, blank)) <- zip [0 :: Int ..] handbacks
                                ]
                            )
                cover
                    10
                    "a research hand-back with text"
                    (any (\(told, blank) -> research told && not blank) handbacks)
                cover 10 "a FAILED or AWAIT hand-back" (not (all (research . fst) handbacks))
                for_ (zip [0 :: Int ..] handbacks) $ \(i, (told, blank)) ->
                    (marker i `Text.isInfixOf` risk) === (research told && not blank)
        it "an_inherited_source_of_hand-backs_in_turn_joins_each_part's" . hedgehog $ do
            let handbacks =
                    Gen.list
                        (Range.linear 0 4)
                        ((,) <$> genTold <*> Gen.choice [genText, Gen.element ["", " \n"]])
            earlier <- forAll handbacks
            later <- forAll handbacks
            inheritedRisk (derisked (earlier <> later))
                === Text.intercalate
                    "\n\n"
                    ( filter
                        (not . Text.null)
                        [inheritedRisk (derisked earlier), inheritedRisk (derisked later)]
                    )
        it "a_FAILED_or_AWAIT_hand-back_never_qualifies,_whatever_its_text" . hedgehog $ do
            told <- forAll (Gen.filter (not . research) genTold)
            withFacts <- forAll Gen.bool
            line1 <- forAll genText
            let text = if withFacts then Text.takeWhile (/= '\n') line1 <> "\nThe facts." else line1
            cover 30 "facts after line 1" withFacts
            assert (not (qualifies (WithHandback told text)))
        it "qualifies a NEEDS_DECISION or BLOCKED hand-back with facts after its line 1" $
            map
                qualifies
                [ WithHandback (Told NeedsDecisionWord) "NEEDS_DECISION\nWhich store?\n"
                , WithHandback (Told BlockedWord) "BLOCKED\nNo shell.\n"
                ]
                `shouldBe` [True, True]
        it "inherits_only_from_an_engineer_parent" . hedgehog $ do
            flow <- forAll Gen.enumBounded
            cover 10 "an engineer" (flow == Engineer)
            let inherited =
                    inheritedFrom
                        ( parentOf
                            flow
                            (inGather 2 "READY callers" <> inDerisk researcher 5 "READY a risk")
                        )
            case flow of
                Engineer -> length inherited === 2
                TenX -> inherited === []
                Architect -> inherited === []
                Upgrader -> inherited === []
                Fleet -> inherited === []
        it "a_loop's_notes_never_replace_a_kind_already_gathered" . hedgehog $ do
            origin <- forAll Gen.enumBounded
            text <- forAll genText
            let earlier = OfReview (ReviewGathered origin (Log.Body Log.Risk text))
            fmap
                (Map.lookup (Log.BodyOf Log.Risk))
                (gathered (earlier : ownWrite <> riskResearched 13))
                === Right (Just (origin, Log.Body Log.Risk text))

    describe "the 10x's fan-out" $ do
        let tenXLog events = logOf (byUser TenX :| events)
            tenXRun = replay tenXGraph . tenXLog
            toEngineers =
                [ OfEngine (Overridden (StateName "breakdown") "the plan is agreed")
                , brokenInto (plainTask "t1" [])
                ]
            child = childOf "c1" "t1"
            childFinished =
                OfWorkgraph
                    (HandedBack (runId "c1") Nothing (Finished (oneLine "PR #1") Routine))
            rePlan =
                [ OfEngine (Overridden (StateName "breakdown") "re-plan")
                , brokenInto (plainTask "t2" [])
                ]
        it "refuses a child's spawn off the fan-out's await, at its merge" $
            tenXRun
                ( toEngineers
                    <> [ OfEngine (Overridden (StateName "merge") "to the merge")
                       , OfWorkgraph (Spawned child)
                       ]
                )
                `shouldSatisfy` refusedNoEdge
        it "logs a child's spawn and hand-back at the fan-out, staying there" $
            atName
                <$> tenXRun
                    ( toEngineers
                        <> [ OfWorkgraph (Spawned child)
                           , OfWorkgraph (HandedBack (runId "c1") Nothing (AsksUp (QId (runId "c1") 1)))
                           ]
                    )
                `shouldBe` Right (Just (StateName "engineers"))
        it "waits at the engineers' await while a task is unsettled" $
            atName <$> tenXRun (toEngineers <> [OfWorkgraph (Spawned child)])
                `shouldBe` Right (Just (StateName "engineers"))
        it "waits at the engineers' await while a task's PR is in CI" $
            atName
                <$> tenXRun
                    ( toEngineers
                        <> [ OfWorkgraph (Spawned child)
                           , OfWorkgraph (TaskMoved (refTo "t1") (InCi (Url "pr")))
                           , childFinished
                           ]
                    )
                `shouldBe` Right (Just (StateName "engineers"))
        it "goes on to the merge by itself once every task is settled" $
            atName
                <$> tenXRun
                    ( toEngineers
                        <> [ OfWorkgraph (Spawned child)
                           , childFinished
                           ]
                    )
                `shouldBe` Right (Just (StateName "merge"))
        it "refuses a task the breakdown lacks" $
            tenXRun (toEngineers <> [OfWorkgraph (Held (refTo "t9") (Url "u"))])
                `shouldBe` Left
                    (FanRefused (Task.WorkRefused (Work.ChildGraph (Work.Unknown (TaskId "t9")))))
        it "takes a stop at the merge once every task is parked" $ do
            let allParked = Stop (Gave Blocked) "all tasks parked"
            (.stopped)
                <$> tenXRun
                    ( toEngineers
                        <> [ OfWorkgraph (TaskMoved (refTo "t1") (Parked "out of scope" Nothing))
                           , OfEngine (Stopped allParked)
                           ]
                    )
                `shouldBe` Right (Just allParked)
        it "refuses a new breakdown while a child is at work" $
            tenXRun (toEngineers <> [OfWorkgraph (Spawned child)] <> rePlan)
                `shouldBe` Left (FanRefused (Task.WorkRefused (Work.Busy (TaskId "t1" :| []))))
        it "starts a fresh fan-out at a new breakdown once every child handed back" $
            fmap (.id) . Work.nodesOf Task.kind . currentFan
                <$> tenXRun
                    ( toEngineers
                        <> [ OfWorkgraph (Spawned child)
                           , childFinished
                           ]
                        <> rePlan
                    )
                `shouldBe` Right [TaskId "t2"]
        it "adds a task mid-run, one the merge then awaits" $ do
            let fix = plainTask "fix" []
                withFix = toEngineers <> [OfWorkgraph (TaskAdded 1 fix)]
            fmap (.id) . Work.nodesOf Task.kind . currentFan <$> tenXRun withFix
                `shouldBe` Right [TaskId "t1", TaskId "fix"]
            tenXRun
                ( withFix
                    <> [ OfWorkgraph (TaskMoved (refTo "t1") (Merged (Url "pr")))
                       , OfWorkgraph (TaskMoved (refTo "fix") (InReview (Url "fix-pr")))
                       , stepTook (MergeDone engineers (Url "pr"))
                       ]
                )
                `shouldBe` Left (FanRefused (Task.Unmerged (TaskId "fix" :| [])))
        it "refuses an added task under an id the fan-out has" $
            tenXRun (toEngineers <> [OfWorkgraph (TaskAdded 1 (plainTask "t1" []))])
                `shouldBe` Left (FanRefused (Task.Taken (TaskId "t1") 2))
        it "frees every agent at a restart, so its child waits on the run" $
            fmap (.child.run) . Work.waiting Task.kind . currentFan
                <$> tenXRun (toEngineers <> [OfWorkgraph (Spawned child), OfEngine Restarted])
                `shouldBe` Right [runId "c1"]
        it
            "takes a child's hand-back, a merge, a held wake, a spawn and an added task while the run re-plans"
            $ do
                let fix = plainTask "fix" []
                    t1 = TaskId "t1"
                (\state -> (atName state, map facts (Map.elems state.fans)))
                    <$> tenXRun
                        ( toEngineers
                            <> [ OfWorkgraph (Spawned child)
                               , OfEngine (Overridden (StateName "plan") "re-plan")
                               , childFinished
                               , OfWorkgraph (TaskMoved (refTo "t1") (Merged (Url "pr")))
                               , OfWorkgraph (Held (refTo "t1") (Url "pull/2"))
                               , OfWorkgraph (TaskAdded 1 fix)
                               , OfWorkgraph (Spawning (refTo "fix"))
                               , OfWorkgraph (Spawned (childOf "c2" "fix"))
                               ]
                        )
                    `shouldBe` Right
                        ( Just (StateName "plan")
                        ,
                            [
                                ( [t1, TaskId "fix"]
                                , Map.fromList [(t1, Merged (Url "pr"))]
                                , [(t1, Url "pull/2")]
                                , [runId "c1", runId "c2"]
                                )
                            ]
                        )
        it "keeps_every_merge_head_try_and_held_wake_through_any_re_plan" . hedgehog $ do
            events <- concat <$> forAll (Gen.list (Range.linear 1 30) genReplanning)
            start <- evalEither (tenXRun toEngineers)
            let taken now (n, event) = case append tenXGraph now (line n event) of
                    Right (Appended next) -> next
                    Right AlreadyLogged -> now
                    Left _ -> now
                -- The log so far: started, then the breakdown's two lines.
                states = scanl taken start (zip [3 ..] events)
                off state = nameAt state `notElem` map Just ["breakdown", "engineers", "merge"]
            cover
                10
                "a breakdown replaced"
                (not (all (all (null . (.replaced)) . (.fans)) states))
            cover 10 "a step off every fan-out's state" (any off states)
            for_ (zip states (drop 1 states)) $ \(before, after) -> do
                let (merged, heads, tries, held) = everKept before
                    (merged', heads', tries', held') = everKept after
                annotateShow (after.at, after.fans)
                assert
                    ( all (`elem` merged') merged
                        && all (`elem` heads') heads
                        && Map.isSubmapOfBy (<=) tries tries'
                        && all (`elem` held') held
                    )
        it
            "refuses a child's hand-back at its fan-out's breakdown: only the await takes it"
            $ tenXRun
                ( toEngineers
                    <> [ OfWorkgraph (Spawned child)
                       , OfEngine (Overridden (StateName "breakdown") "re-plan")
                       , childFinished
                       ]
                )
                `shouldSatisfy` refusedNoEdge
        it
            "reopens the fan-out at its merge for a parked task's child resumed or sent an agent, unparked"
            $ map
                (fmap (\state -> (atName state, Work.statuses (currentFan state))) . tenXRun)
                [ toEngineers
                    <> [ OfWorkgraph (Spawned child)
                       , OfWorkgraph (HandedBack (runId "c1") Nothing (Awaits Ci (oneLine "PR #1")))
                       , OfWorkgraph (TaskMoved (refTo "t1") (Parked "later" Nothing))
                       , OfWorkgraph (Resumed (runId "c1") (Just (refTo "t1")))
                       ]
                , toEngineers
                    <> [ OfWorkgraph (TaskMoved (refTo "t1") (Parked "later" Nothing))
                       , OfWorkgraph (Spawning (refTo "t1"))
                       ]
                ]
                `shouldBe` replicate 2 (Right (Just (StateName "engineers"), Map.empty))
        it
            "refuses a ruling on a Stuck question once its task spent its one retry, but forwards it"
            $ do
                let again = QId (runId "r") 2
                    spent = toEngineers <> retrySpent (QId (runId "r") 1) again
                map
                    (void . tenXRun . (spent <>) . pure)
                    [OfQuestion (RuledOn again retry), OfQuestion (Forwarded again TheUser)]
                    `shouldBe` [ Left (NotAllowed (MayNotRule again Role.Orchestrator Ask.Stuck))
                               , Right ()
                               ]
        it
            "reopens the fan-out at its merge for a parked task sent an agent, so its child's init joins"
            $ atName
                <$> tenXRun
                    ( toEngineers
                        <> [ OfWorkgraph (TaskMoved (refTo "t1") (Parked "later" Nothing))
                           , OfWorkgraph (Spawning (refTo "t1"))
                           , OfWorkgraph (Spawned child)
                           ]
                    )
                `shouldBe` Right (Just (StateName "engineers"))
        it
            "keeps the old breakdown's tasks as finished history at a new breakdown, spawning none of them"
            $ ( \state ->
                    ( map (facts . Work.asWork) (foldMap (.replaced) state.fans)
                    , map (.id) (Work.ready Task.kind [] (currentFan state))
                    )
              )
                <$> tenXRun
                    ( toEngineers
                        <> [ OfWorkgraph (Spawned child)
                           , childFinished
                           , OfWorkgraph (TaskMoved (refTo "t1") (Merged (Url "pr")))
                           , OfWorkgraph (Held (refTo "t1") (Url "pull/2"))
                           ]
                        <> rePlan
                    )
                `shouldBe` Right
                    (
                        [
                            ( [TaskId "t1"]
                            , Map.fromList [(TaskId "t1", Merged (Url "pr"))]
                            , [(TaskId "t1", Url "pull/2")]
                            , [runId "c1"]
                            )
                        ]
                    , [TaskId "t2"]
                    )

    describe "the slices' await" $ do
        -- Drafted, two slices drawn, each implementer sent and handed back done.
        let toImplement =
                fuelSet Balanced
                    : take 16 happyPath
                        <> [ OfWorkgraph (SliceAdded (sliceOf "s1" []))
                           , OfWorkgraph (SliceAdded (sliceOf "s2" []))
                           , stepTook SliceDone
                           ]
                        <> foldMap handedBack [s1, s2]
            handedBack slice =
                [ OfWorkgraph (SliceMoved slice (WorkerSent 1))
                , OfWorkgraph (SliceMoved slice (WorkerEnded 1 BriefDone Set.empty))
                ]
            merged slice = OfWorkgraph (SliceMoved slice (SliceMerged mergeSha Nothing))
            implementDone = stepTook (ImplementDone (Commit sha everyArea))
            at = fmap atName . replayRun g
            s1 = sliceId "s1"
            s2 = sliceId "s2"
        it "leaves the await and joins at the merge that settles the last live slice" $
            at (toImplement <> [merged s1, merged s2])
                `shouldBe` Right (Just (StateName "skip_refactor"))
        it "leaves the await at the drop that settles the last live slice" $
            at (toImplement <> [merged s1, OfWorkgraph (SliceDropped s2)])
                `shouldBe` Right (Just (StateName "skip_refactor"))
        it
            "goes from the slices' join to the refactor's choice at every Fuel"
            $ [ atName <$> engineerAt level (take 21 happyPath)
              | level <- [minBound .. maxBound]
              ]
                `shouldBe` replicate 3 (Right (Just (StateName "skip_refactor")))
        it "stays at the await while another live slice is unmerged" $
            at (toImplement <> [merged s1])
                `shouldBe` Right (Just (StateName "implementers"))
        it "stays at slice for a merge before the slices are drawn" $
            at (take 18 toImplement <> handedBack s1 <> [merged s1])
                `shouldBe` Right (Just (StateName "slice"))
        it "replays an old log's implement.done after the last merge as a no-op" $
            unseen
                <$> replayRun g (toImplement <> [merged s1, merged s2, implementDone])
                `shouldBe` unseen <$> replayRun g (toImplement <> [merged s1, merged s2])
        it
            "takes an old log's implement.done at the await as a no-op: the run still awaits"
            $ at (toImplement <> [merged s1, implementDone])
                `shouldBe` Right (Just (StateName "implementers"))

    describe "an await over span work" $ do
        -- A fork of span workers straight from the start, joined at collect.
        let awaiting = awaitingBy implementer
            awaitingBy role name =
                graphed
                    ( Combinator.parallel (Group name (Agents role)) Id
                        :> Do Collect
                        :> Do Refactor
                    )
            implementer = AgentRole "implementer"
            after name = fmap atName . replayRun (awaiting name)
            s1 = sliceId "s1"
            s2 = sliceId "s2"
            g1 = Slot (GroupId 1) WholeDiff
            g2 = Slot (GroupId 2) WholeDiff
            sliced =
                [ OfWorkgraph (SliceAdded (sliceOf "s1" []))
                , OfWorkgraph (SliceAdded (sliceOf "s2" []))
                ]
            planted =
                [ OfReview (ReviewerPlanted (wholeDiff (Grouped 1 (requirementId 1 :| []))))
                , OfReview (ReviewerPlanted (wholeDiff (Grouped 2 (requirementId 2 :| []))))
                ]
            reviewed reviewer =
                [ OfReview (ReviewerMoved reviewer ReviewerSent)
                , OfReview (ReviewerMoved reviewer (ReviewerHandedBack (Told ReadyWord) Nothing))
                ]
            reviewerSpan origin =
                agentBegan origin (AgentRole "reviewer") "Review it.\nReviewer: G2\n"
            -- After planted and g1 reviewed: G2's span 5 hands over, then its agent is resumed as span 7.
            upToResume = upToAwait <> [reviewerSpan (Event.Continues (SpanId 5))]
            upToAwait =
                planted
                    <> reviewed g1
                    <> [ reviewerSpan Event.Fresh
                       , spanEnded 5 (WithHandback (Told AwaitWord) "AWAIT files left")
                       ]
            stateAfter = replayRun (awaitingBy (AgentRole "reviewer") reviewAgents)
            doneAfter events =
                (\state -> Reviewer.lifecycle Balanced state.reviewers g2) <$> stateAfter events
            continuationEnds n word =
                spanEnded n (WithHandback (Told word) "READY reviewed")
        it "stays at the implementers' await while a slice is unsettled" $
            after
                implementers
                (sliced <> [OfWorkgraph (SliceMoved s1 (SliceMerged mergeSha Nothing))])
                `shouldBe` Right (Just (StateName "implementers"))
        it "leaves the implementers' await once every slice settles" $
            after
                implementers
                ( sliced
                    <> [ OfWorkgraph (SliceMoved s1 (SliceMerged mergeSha Nothing))
                       , OfWorkgraph (SliceDropped s2)
                       ]
                )
                `shouldBe` Right (Just (StateName "refactor"))
        it "stays at the review agents' await while a reviewer is unsettled" $
            after reviewAgents (planted <> reviewed g1)
                `shouldBe` Right (Just (StateName "review_agents"))
        it "leaves the review agents' await once every reviewer settles" $
            after reviewAgents (planted <> reviewed g1 <> reviewed g2)
                `shouldBe` Right (Just (StateName "refactor"))
        it
            "leaves the review agents' await once a reviewer took its 4 workers, settled as dropped"
            $ let rejected times =
                    concat
                        ( replicate
                            times
                            [ OfReview (ReviewerMoved g2 ReviewerSent)
                            , OfReview
                                ( ReviewerMoved
                                    g2
                                    (ReviewerHandedBack (Rejected (titled "no ## Coverage")) Nothing)
                                )
                            ]
                        )
               in map (after reviewAgents . ((planted <> reviewed g1) <>) . rejected) [3, 4]
                    `shouldBe` [Right (Just (StateName "review_agents")), Right (Just (StateName "refactor"))]
        it
            "refuses a lead's 5th worker on a slot as it records it, though a replay of an old log takes it"
            $ let failed =
                    concat
                        ( replicate
                            4
                            [ OfReview (ReviewerMoved g2 ReviewerSent)
                            , OfReview (ReviewerMoved g2 (ReviewerHandedBack (Told FailedWord) Nothing))
                            ]
                        )
                  fifth = OfReview (ReviewerMoved g2 ReviewerSent)
                  replayed events = replayRun (awaiting reviewAgents) (planted <> events)
               in ( isLeft . (`reviewerRefused` fifth) <$> replayed failed
                  , atName <$> replayed (failed <> [fifth])
                  )
                    `shouldBe` (Right True, Right (Just (StateName "review_agents")))
        it
            "leaves the review agents' await at a real hand-back that replaces an end with none"
            $ let reviewer = AgentRole "reviewer"
                  briefed =
                    agentSpawned reviewer "Review it.\nReviewer: G2\n"
                  closed message =
                    planted
                        <> reviewed g1
                        <> [briefed, spanEnded 5 (NoHandback message)]
                  reviewing events =
                    atName <$> replayRun (awaitingBy reviewer reviewAgents) events
               in [ ( reviewing (closed message)
                    , reviewing
                        ( closed message
                            <> [ spanEnded 5 (WithHandback (Told ReadyWord) "READY reviewed")
                               ]
                        )
                    )
                  | message <- [Nothing, Just "Looks fine."]
                  ]
                    `shouldBe` replicate
                        2
                        (Right (Just (StateName "review_agents")), Right (Just (StateName "refactor")))
        it "leaves an agents' await at a reopen when its spans all ended while stopped" $
            let briefed =
                    agentSpawned implementer "fix it"
                endedStopped =
                    [ briefed
                    , OfEngine (Stopped (Stop (Gave Blocked) "why"))
                    , spanEnded 1 (WithHandback (Told ReadyWord) "READY fixed")
                    ]
             in ( after "others" endedStopped
                , after "others" (endedStopped <> [OfEngine (Reopened "fixed")])
                )
                    `shouldBe` (Right (Just (StateName "others")), Right (Just (StateName "refactor")))
        it "leaves another group's await whatever slices and reviewers are open" $
            after "others" (sliced <> planted)
                `shouldBe` Right (Just (StateName "refactor"))
        it "counts a slice its open worker is at work on once" $
            ( \state ->
                [ awaitedOpen (awaiting implementers) state place
                | place <- Set.toList (places (awaiting implementers))
                , place.name == StateName "implementers"
                ]
            )
                <$> replayRun
                    (awaiting implementers)
                    ( sliced
                        <> [ OfWorkgraph (SliceMoved s1 (WorkerSent 1))
                           , agentSpawned implementer "Slice: s1\nBrief: v1\n"
                           ]
                    )
                `shouldBe` Right [2]
        it "does a reviewer by its resumed worker's hand-back" $
            doneAfter (upToResume <> [continuationEnds 7 ReadyWord])
                `shouldBe` Right Reviewer.Done
        it "halts a resumed reviewer the kernel stopped, so a successor may follow" $
            doneAfter
                (upToResume <> [OfReview (ReviewerMoved g2 ReviewerStopped)])
                `shouldBe` Right Reviewer.PlannedSlot
        it "moves nothing by a stopped resumed reviewer's late hand-back" $
            doneAfter
                ( upToResume
                    <> [OfReview (ReviewerMoved g2 ReviewerStopped), continuationEnds 7 ReadyWord]
                )
                `shouldBe` Right Reviewer.PlannedSlot
        it
            "leaves the successor of a stopped resumed reviewer running at its late hand-back"
            $
            -- The successor is span 9; the late hand-back ends span 7.
            doneAfter
                ( upToResume
                    <> [ OfReview (ReviewerMoved g2 ReviewerStopped)
                       , reviewerSpan Event.Fresh
                       , continuationEnds 7 ReadyWord
                       ]
                )
                `shouldBe` Right Reviewer.Running
        it
            "logs no rejection on its slot for a stopped resumed reviewer's late hand-back"
            $ ( (\state -> Map.lookup g2 state.review.rejected)
                    <$> stateAfter
                        ( upToResume
                            <> [ OfReview (ReviewerMoved g2 ReviewerStopped)
                               , spanEnded 7 (WithHandback (Rejected (titled "no Coverage")) "READY")
                               ]
                        )
              )
                `shouldBe` Right Nothing
        it
            "keeps the sent span whose resume the kernel stopped, though its continuation never started"
            $ ( (.stoppedSpans)
                    <$> stateAfter
                        (upToAwait <> [OfReview (ReviewerMoved g2 ReviewerStopped)])
              )
                `shouldBe` Right (Set.singleton (SpanId 5))
        it
            "moves nothing by a continuation that starts after the kernel stopped its resume"
            $
            -- The stop is event 7, the continuation span 8.
            doneAfter
                ( upToAwait
                    <> [ OfReview (ReviewerMoved g2 ReviewerStopped)
                       , reviewerSpan (Event.Continues (SpanId 5))
                       , continuationEnds 8 ReadyWord
                       ]
                )
                `shouldBe` Right Reviewer.PlannedSlot
        it
            "replays an older log whose lead recorded a resumed reviewer's spawn and hand-back after it ended"
            $ doneAfter
                ( upToResume
                    <> [continuationEnds 7 ReadyWord]
                    <> reviewed g2
                )
                `shouldBe` Right Reviewer.Done

    describe "a lead's spans" $ do
        let fixer = AgentRole "fixer"
            explorer = AgentRole "Explore"
            started' role =
                agentSpawned role "fix it"
            ended n =
                spanEnded n (WithHandback (Told ReadyWord) "READY fixed")
            closed n =
                spanEnded n (NoHandback (Just "Done, all green."))
            bare n = spanEnded n (NoHandback Nothing)
            reviewer = AgentRole "reviewer"
            reviewing slot =
                agentSpawned reviewer ("Reviewer: " <> slot <> "\nReview it.\n")
            groupSlot n = Slot (GroupId n) WholeDiff
            afterLog = replayFlow Engineer g
            open events =
                map (\worker -> (worker.role, worker.spawnedAt)) . (.workers)
                    <$> afterLog events
        it "opens a span of every role at its start, by the seq of its span_started" $
            open [started' fixer, started' explorer]
                `shouldBe` Right [(fixer, 1), (explorer, 2)]
        it "closes the span its end names, and no other" $
            open [started' fixer, started' fixer, ended 2] `shouldBe` Right [(fixer, 1)]
        it "refuses the end of a span ended already" $
            open [started' fixer, ended 1, ended 1] `shouldBe` Left (SpanNotOpen (SpanId 1))
        it "refuses the end of a line that starts no span" $
            open [fuelSet Balanced, ended 1] `shouldBe` Left (SpanNotOpen (SpanId 1))
        it "forgets every span at a restart, so its end is refused" $
            open [started' fixer, OfEngine Restarted, ended 1]
                `shouldBe` Left (SpanNotOpen (SpanId 1))
        it "forgets a span whose start is voided, so its lead may hand back" $
            open [started' fixer, started' fixer, OfEngine (Voided 1 "lost at a crash")]
                `shouldBe` Right [(fixer, 2)]
        it "ends by role the oldest span open since the restart, never one before it" $
            (\state -> returnOf state fixer Nothing Nothing (NoHandback Nothing))
                <$> afterLog [started' fixer, OfEngine Restarted, started' fixer]
                `shouldBe` Right (Just (spanEnded 3 (NoHandback Nothing)))
        it "ends no span by role for a hand-back naming its agent" $
            ( \state -> returnOf state fixer (Just (AgentId "a1")) Nothing (NoHandback Nothing)
            )
                <$> afterLog [started' fixer]
                `shouldBe` Right Nothing
        it "ends the span of the slice a hand-back by hand names, not an older one's" $
            let implementer = AgentRole "implementer"
                briefed slice =
                    agentSpawned implementer ("Slice: " <> slice <> "\nBrief: v1\n")
             in ( \state ->
                    returnOf
                        state
                        implementer
                        Nothing
                        (Just (OnSlice (sliceId "s2")))
                        (NoHandback Nothing)
                )
                    <$> afterLog [briefed "s1", briefed "s2"]
                    `shouldBe` Right (Just (spanEnded 2 (NoHandback Nothing)))
        it
            "opens a continuation of a slice's ended span on no plan node, as the same worker again"
            $ let implementer = AgentRole "implementer"
                  briefed origin =
                    agentBegan origin implementer "Slice: s1\nBrief: v1\n"
               in (`State.spanNode` SpanId 3)
                    <$> afterLog [briefed Event.Fresh, ended 1, briefed (Event.Continues (SpanId 1))]
                    `shouldBe` Right (Just OnNoNode)
        it
            "ends the span of the reviewer a hand-back by hand names, not an older slot's"
            $ ( \state ->
                    returnOf
                        state
                        reviewer
                        Nothing
                        (Just (OnReviewer (groupSlot 2)))
                        (NoHandback Nothing)
              )
                <$> afterLog [reviewing "G1", reviewing "G2"]
                `shouldBe` Right (Just (spanEnded 2 (NoHandback Nothing)))
        it
            "ends the newest span of a reviewer slot two spans hold, its live respawn's"
            $ ( \state ->
                    returnOf
                        state
                        reviewer
                        Nothing
                        (Just (OnReviewer (groupSlot 2)))
                        (NoHandback Nothing)
              )
                <$> afterLog [reviewing "G2", reviewing "G2"]
                `shouldBe` Right (Just (spanEnded 2 (NoHandback Nothing)))
        it "a_reviewer_span_ends_once_whoever_ends_it_and_however_often" . hedgehog $ do
            enders <- forAll (Gen.list (Range.linear 1 6) Gen.enumBounded)
            let told = WithHandback (Told ReadyWord) "READY reviewed"
                -- What each writer of the end logs, from the run as it reads it.
                endBy state = \case
                    ByLead -> returnOf state reviewer Nothing (Just (OnReviewer (groupSlot 2))) told
                    ByHook -> endSpan state (SpanId 2) told unreported Nothing
                step events ender =
                    (\state -> events <> maybeToList (endBy state ender)) <$> afterLog events
            events <- evalEither (foldM step [reviewing "G1", reviewing "G2"] enders)
            cover 20 "the lead ended it first" (take 1 enders == [ByLead])
            cover 20 "the hook ended it first" (take 1 enders == [ByHook])
            cover 20 "ended again" (length enders > 1)
            -- A second end of the span would fail the replay ('SpanNotOpen').
            open events === Right [(reviewer, 1)]
        it "ends no span for a role not at work" $
            (\state -> returnOf state explorer Nothing Nothing (NoHandback Nothing))
                <$> afterLog [started' fixer]
                `shouldBe` Right Nothing
        it "ends an open span when asked, and none it does not hold" $
            ( \state ->
                ( endSpan state (SpanId 1) (NoHandback Nothing) unreported Nothing
                , endSpan state (SpanId 2) (NoHandback Nothing) unreported Nothing
                )
            )
                <$> afterLog [started' fixer, started' fixer, ended 2]
                `shouldBe` Right
                    (Just (spanEnded 1 (NoHandback Nothing)), Nothing)
        it "a_span_is_running_or_ended_never_ended_twice" . hedgehog $ do
            starts <- forAll (Gen.int (Range.linear 1 5))
            ends <-
                forAll
                    ( Gen.list
                        (Range.linear 0 8)
                        (Gen.integral (Range.linear 1 (fromIntegral starts)))
                    )
            let result = open (replicate starts (started' fixer) <> map ended ends)
                twice = [n | (i, n) <- zip [0 :: Int ..] ends, n `elem` take i ends]
            cover 20 "a span ended twice" (not (null twice))
            cover 20 "every span ended once at most" (null twice)
            case twice of
                n : _ -> result === Left (SpanNotOpen (SpanId n))
                [] ->
                    result
                        === Right [(fixer, n) | n <- [1 .. fromIntegral starts], n `notElem` ends]
        it "ends a span on its agent's closing message, which a real hand-back replaces" $
            open [started' fixer, closed 1, ended 1] `shouldBe` Right []
        it
            "ends a span with no hand-back and no message, which a real hand-back replaces"
            $ open [started' fixer, bare 1, ended 1] `shouldBe` Right []
        it "refuses any end after a real hand-back replaced the closing message" $
            open [started' fixer, closed 1, ended 1, ended 1]
                `shouldBe` Left (SpanNotOpen (SpanId 1))
        it "forgets a closing message at a restart, so no hand-back replaces it" $
            open [started' fixer, closed 1, OfEngine Restarted, ended 1]
                `shouldBe` Left (SpanNotOpen (SpanId 1))
        it
            "ends a span with no hand-back again for a real hand-back alone, never for no hand-back"
            $ map
                ( fmap
                    ( \state ->
                        ( endSpan
                            state
                            (SpanId 1)
                            (WithHandback (Told ReadyWord) "READY fixed")
                            unreported
                            Nothing
                        , endSpan state (SpanId 1) (NoHandback Nothing) unreported Nothing
                        , endSpan state (SpanId 1) (NoHandback (Just "again")) unreported Nothing
                        )
                    )
                    . afterLog
                )
                [[started' fixer, closed 1], [started' fixer, bare 1]]
                `shouldBe` replicate 2 (Right (Just (ended 1), Nothing, Nothing))
        it "a_span_ends_once_but_an_end_with_no_handback_once_more_by_a_real_hand_back"
            . hedgehog
            $ do
                endings <- forAll (Gen.list (Range.linear 1 3) genSpanEnding)
                let result =
                        open
                            ( started' fixer
                                : [spanEnded 1 ending | ending <- endings]
                            )
                    taken = case endings of
                        [_] -> True
                        [NoHandback _, WithHandback _ _] -> True
                        _ -> False
                cover 5 "an end with no hand-back replaced" (taken && length endings == 2)
                cover 20 "an end refused" (not taken)
                result === if taken then Right [] else Left (SpanNotOpen (SpanId 1))
        it
            "a_late_handback_lands_as_if_the_span_had_no_end_before_it_and_ends_it_for_good"
            . hedgehog
            $ do
                message <- forAll (Gen.choice [pure Nothing, Just <$> genText])
                text <- forAll genText
                let briefed =
                        agentSpawned (AgentRole "implementer") "Slice: s1\nBrief: v1\n"
                    handedBack = spanEnded 1 (WithHandback (Told ReadyWord) text)
                    after events =
                        ( \state ->
                            ( state.workers
                            , state.endedNoHandback
                            , state.endedUnreported
                            , [ endSpan state (SpanId 1) ending unreported Nothing
                              | ending <- [NoHandback message, WithHandback (Told ReadyWord) text]
                              ]
                            )
                        )
                            <$> afterLog events
                cover 20 "with a closing message" (isJust message)
                cover 20 "with none" (isNothing message)
                after
                    [ briefed
                    , spanEnded 1 (NoHandback message)
                    , handedBack
                    ]
                    === after [briefed, handedBack]
        it "holds a slice's worker's closing message until a real hand-back replaces it" $
            let briefed =
                    agentSpawned (AgentRole "implementer") "Slice: s1\nBrief: v1\n"
                unreportedAfter events = (.endedUnreported) <$> afterLog events
             in map
                    unreportedAfter
                    [ [briefed, spanEnded 1 (NoHandback Nothing)]
                    , [briefed, closed 1]
                    , [briefed, closed 1, ended 1]
                    , [briefed, bare 1, ended 1]
                    ]
                    `shouldBe` [ Right (Map.singleton (sliceId "s1") Nothing)
                               , Right (Map.singleton (sliceId "s1") (Just "Done, all green."))
                               , Right Map.empty
                               , Right Map.empty
                               ]

    describe "a child run's agent" $ do
        let endedAfter events =
                (.agentEnded)
                    <$> replayFlow Engineer g events
        it "holds the agent that ended with no hand-back" $
            endedAfter [fuelSet Balanced, OfEngine (AgentEnded (AgentId "e1"))]
                `shouldBe` Right (Just (AgentId "e1"))
        it "forgets it once a step moves the run again, as a fresh agent resumed it" $
            endedAfter [OfEngine (AgentEnded (AgentId "e1")), fuelSet Balanced]
                `shouldBe` Right Nothing
        it
            "holds none on a log that never ended an agent, as one written before agents ended"
            $ endedAfter [fuelSet Balanced]
                `shouldBe` Right Nothing

    describe "a fork's children" $ do
        let joinedAt runner =
                [ (.fan) . snd <$> childFork (forkGraph runner) place
                | (place, Graph.Forking _) <- Map.toList (forkGraph runner).groupStates
                ]
        it "joins a child run of a flow to its group's await" $
            joinedAt (ChildRuns ReviewFlow) `shouldBe` [Just "kids"]
        it "takes no child run at a fork of agents" $
            joinedAt (Agents (AgentRole "review-lead")) `shouldBe` [Nothing]

    describe "two fan-outs in one flow" $ do
        let twoFansRun = replayFlow TenX twoFans
            t1 = TaskId "t1"
            firstDone =
                [ brokenInto (plainTask "t1" [])
                , OfWorkgraph (Spawned (childOf "c1" "t1"))
                , OfWorkgraph
                    (HandedBack (runId "c1") Nothing (Finished (oneLine "PR #1") Routine))
                ]
            bothDone = firstDone
        it "passes the second, empty fan-out by itself" $
            atName <$> twoFansRun bothDone `shouldBe` Right (Just (StateName "merge"))
        it "refuses the first fan-out's merge while its task is unmerged" $
            twoFansRun (bothDone <> [stepTook (MergeDone engineers (Url "pr"))])
                `shouldBe` Left (FanRefused (Task.Unmerged (t1 :| [])))
        it "credits a task's move at a merge to that merge's fan-out" $
            (.at)
                <$> twoFansRun
                    ( bothDone
                        <> [ OfWorkgraph (TaskMoved (refTo "t1") (Merged (Url "pr")))
                           , stepTook (MergeDone engineers (Url "pr"))
                           ]
                    )
                `shouldBe` Right Graph.Exit
        it
            "takes a task's held wake off every fan-out's state, in the fan-out holding the task"
            $ fmap (.notes.held) . Map.elems . (.fans)
                <$> twoFansRun
                    (bothDone <> [OfWorkgraph (Held (refTo "t1") (Url "pr2"))])
                `shouldBe` Right [[(t1, Url "pr2")]]

    describe "a flow with a scoped copy" $ do
        let securityRun = replayRun securityGraph
            -- An old log's own reviews: each lands at its block's pick.
            toSecurity =
                [ stepTook (ReviewRows sha)
                , stepTook (PickFinal noPicks)
                , tookIn securityScope (ReviewRows sha)
                ]
        it "takes the copy's outcome in its scope, to the copy's next state" $
            atName <$> securityRun toSecurity
                `shouldBe` Right (Just (StateName "security/pick"))
        it
            "records the copy's outcome named bare in the copy's scope, where only the copy takes it"
            $ (\state -> inScope securityGraph state (stepTook (PickFinal noPicks)))
                <$> securityRun toSecurity
                `shouldBe` Right (tookIn securityScope (PickFinal noPicks))
        it "records an outcome named bare as named where an edge takes it so" $
            (\state -> inScope securityGraph state (stepTook (PickFinal noPicks)))
                <$> securityRun [stepTook (ReviewRows sha)]
                `shouldBe` Right (stepTook (PickFinal noPicks))
        it "refuses the copy's outcome named bare: it is the other review's" $
            securityRun (toSecurity <> [stepTook (PickFinal noPicks)])
                `shouldSatisfy` refusedNoEdge

    describe "a review's hand-back" $ do
        let handBackGraph = graphed (Do HandBack)
            handedBack assessment =
                (.assessment)
                    <$> replayRun handBackGraph [stepTook (HandBackDone assessment)]
        it "keeps the assessment it gives, for the report" $
            handedBack (Just (Review.text "the limiter is sound"))
                `shouldBe` Right (Just (Review.text "the limiter is sound"))
        it "keeps none when it gives none" $
            handedBack Nothing `shouldBe` Right Nothing

    describe "a choice's pick" $ do
        let scopedRoute = graphed (Scope "x" threeWay)
            x = scopePath "x"
            picked scope = Took scope . threeWayPick . OutcomeName
        it "moves into the branch the pick names" $
            atName <$> replayRun threeWayGraph [picked mempty "big"]
                `shouldBe` Right (Just (StateName "big/refactor"))
        it "refuses a pick of a label the choice lacks" $
            replayRun threeWayGraph [Took mempty (pickOf "architect" "explain")]
                `shouldSatisfy` refusedNoEdge
        it "runs a scoped choice from its scoped pick to the end" $
            (.at) <$> replayRun scopedRoute [picked x "small", tookIn x (DescribeDone sha)]
                `shouldBe` Right Out

    it "runs a scoped choice's actions, then leaves it by its scoped enough" $ do
        let scopedGather = graphed (Scope "x" Block.gather)
            x = scopePath "x"
            inGather = scopePath "x/gather"
        (.at)
            <$> replayRun
                scopedGather
                [ Took x (pickOf "gather" "research")
                , tookIn inGather ResearchSpawned
                , tookIn inGather ResearchHandedBack
                , Took x (pickOf "gather" "enough")
                , tookIn inGather NotesDone
                ]
            `shouldBe` Right Out

    describe "two scoped copies of one fan-out" $ do
        let copiesRun = replayFlow TenX scopedFans
            inA = tookIn (scopePath "a")
            settled =
                [ inA (BreakdownDone engineers (listedOf (plainTask "t1" [] :| [])))
                , OfWorkgraph (Spawned (childOf "c1" "t1"))
                , OfWorkgraph
                    (HandedBack (runId "c1") Nothing (Finished (oneLine "PR #1") Routine))
                , OfWorkgraph (TaskMoved (refTo "t1") (Merged (Url "pr")))
                , inA (MergeNextRound engineers)
                , stepTook (PlanDone "plan.md")
                ]
        it "starts the second copy with none of the first's tasks" $
            (\state -> (atName state, map (.id) (Work.nodesOf Task.kind (currentFan state))))
                <$> copiesRun settled
                `shouldBe` Right (Just (StateName "b/breakdown"), [])

    it "runs the engineer flow's happy path to its end" $
        (.at) <$> engineerAt Balanced happyPath
            `shouldBe` Right Out

    it "every_accepted_log_is_a_path" . hedgehog $ do
        events <- forAll genCandidate
        case replayRun g events of
            Left _ -> cover 10 "refused" True
            Right state -> do
                cover 20 "accepted" True
                cover 5 "reached the end" (state.at == Out)
                path <- evalMaybe (ty g (foldMap pathOf events))
                assert (composes path)

    it "records_every_event_as_named_outside_any_scope" . hedgehog $ do
        flow <- forAll (Gen.element [g, tenXGraph])
        events <- forAll (genAcceptedOn [] flow)
        state <- evalEither (replayRun flow events)
        event <- forAll (Gen.element (events <> happyPath))
        inScope flow state event === event

    it "a_log_that_traces_traces_the_same_leniently" . hedgehog $ do
        flow <- forAll (Gen.element [g, tenXGraph])
        events <- forAll (genAcceptedOn [] flow)
        let logged = logOf (started :| events)
        traced <- evalEither (trace flow logged)
        traceLenient flow logged === Right traced

    -- A step from anywhere in a walk: where it has no edge, the lenient trace drops it.
    it "a_lenient_trace_never_refuses_for_want_of_an_edge" . hedgehog $ do
        events <- forAll genCandidate
        let logged = logOf (started :| events)
        cover 10 "refused" (isLeft (trace g logged))
        case traceLenient g logged of
            Left (NoEdge at name) -> annotateShow (at, name) >> failure
            _ -> success

    it "every_accepted_log_of_a_scoped_flow_is_a_path" . hedgehog $ do
        AnyFlow f <- forAll (Gen.filter builds genFlow)
        flow <- evalEither (graph f)
        events <- forAll (genAcceptedOn (foldMap flowOutcomes (termSteps f)) flow)
        cover
            10
            "a step's outcome inside a scope"
            (or [scope /= mempty | Took scope _ <- events])
        path <-
            evalMaybe
                (ty flow [tookEvent scope took | Took scope took <- events, not (handsBack took)])
        assert (composes path)

    it "never_spends_past_a_cap" . hedgehog $ do
        events <- forAll genAccepted
        states <-
            traverse (evalEither . replay g . logOf) . NonEmpty.inits1 $ started :| events
        let held = [budget | state <- toList states, budget <- Map.elems (budgets g state)]
        cover 1 "a used-up budget" (any usedUp held)
        for_ held $ \budget -> assert (all (budget.spent <=) budget.allows)

    {- Feedback and an observation are logged only: at any reachable state,
    a refused or stopped run's included, each leaves the run as it was, its
    line's id seen.
    -}
    it "a_logged_only_event_leaves_the_run_state_unchanged" . hedgehog $ do
        flow <- forAll (Gen.element [g, tenXGraph])
        events <- forAll (genAcceptedOn [] flow)
        -- A generated run is over only after its last event: a stop lands while it is live.
        cut <- forAll (Gen.int (Range.linear 0 (max 0 (length events - 1))))
        settled <-
            forAll
                ( Gen.element
                    [ []
                    , [OfEngine (Refused (Note (RefusalCode "no_edge") "no edge" "state next"))]
                    , [OfEngine (Stopped (Stop (Gave Blocked) "why"))]
                    ]
                )
        let walked = take cut events <> settled
        state <- evalEither (replayRun flow walked)
        loggedOnly <-
            forAll
                ( Gen.choice
                    [ OfFeedback <$> (FedBack <$> Gen.enumBounded <*> genNonBlank)
                    , Observed <$> genObservation
                    , HandedOut <$> Gen.enumBounded
                    , OfEngine . Titled <$> genOneLine
                    ]
                )
        case append flow state (line (fromIntegral (length walked) + 1) loggedOnly) of
            Right (Appended after) -> after {seen = state.seen} === state
            other -> annotateShow other >> failure

    -- At the pick, before the fixer runs, so the run can still take the loop's exit.
    it "refuses a re-review past Low's one at the loop pick" $
        engineerAt Low (toReview <> reviewRounds [[], []])
            `shouldSatisfy` outOf "Re-reviews" 1

    it "takes the loop's exit at Low's used-up pick" $
        atName
            <$> engineerAt
                Low
                ( toReview
                    <> reviewRounds [[]]
                    <> fixedAndReReviewed
                    <> [stepTook (PickFinal noPicks)]
                )
            `shouldBe` Right (Just (StateName "describe"))

    -- An Unverified requirement is a verdict, never a row (#440).
    it "takes a final pick with no row and an Unverified verdict to describe" $
        atName
            <$> engineerAt
                Balanced
                ( toReview
                    <> [ stepTook (ReviewRows sha)
                       , stepTook . PickFinal . Picks Set.empty $
                            Map.singleton (Legacy "R1") Unverified
                       ]
                )
            `shouldBe` Right (Just (StateName "describe"))

    describe "a stuck review loop" $ do
        let stuckAtFix = toReview <> reviewRounds [["A"], ["A"]]
            askStuck =
                asksAt
                    (StateName "fix")
                    "the fix loop repeats A"
                    (QId run 1)
                    Ask.Stuck
                    Itself
            pickedA = Picks (Set.singleton (Label "A")) Map.empty
            final = stepTook (PickFinal pickedA)
        it "exits by pick.final at fix once Stuck was asked there" $
            atName
                <$> engineerAt Balanced (stuckAtFix <> [askStuck, final])
                `shouldBe` Right (Just (StateName "describe"))

        it "refuses pick.final at fix before Stuck was asked" $
            engineerAt Balanced (stuckAtFix <> [final])
                `shouldSatisfy` refusedNoEdge

        it "exits by pick.final at re_review once Stuck was asked at fix in this round" $
            atName
                <$> engineerAt
                    Balanced
                    (stuckAtFix <> [askStuck, stepTook (FixDone commit), final])
                `shouldBe` Right (Just (StateName "describe"))

        it "refuses pick.final once the next round started after the Stuck ask" $
            engineerAt
                Balanced
                ( stuckAtFix
                    <> [askStuck]
                    <> fixedAndReReviewed
                    <> [stepTook (PickLoop noPicks), final]
                )
                `shouldSatisfy` refusedNoEdge

        -- A Stuck ask at the fixers' await of a round counts at its fix too, once its slice is dropped.
        let fixA = sliceId "f1"
            stuckAtFixers =
                toReview
                    <> reviewRounds [["A"]]
                    <> fixedAndReReviewed
                    <> [ OfWorkgraph
                            (SliceAdded (Slice fixA [] (titled "fix A") (Fixes (Row (Label "A") :| []))))
                       , stepTook (PickLoop pickedA)
                       , askStuck
                       , OfWorkgraph (SliceDropped fixA)
                       ]
        it
            "exits by pick.final at fix once Stuck was asked at the fixers' await in this round"
            $ atName
                <$> engineerAt Balanced (stuckAtFixers <> [final])
                `shouldBe` Right (Just (StateName "describe"))

        it
            "refuses pick.final once the next round started after a Stuck ask at the fixers' await"
            $ engineerAt
                Balanced
                ( stuckAtFixers
                    <> fixedAndReReviewed
                    <> [stepTook (PickLoop noPicks), final]
                )
                `shouldSatisfy` refusedNoEdge

    it "stuck_after_two_same_rounds" . hedgehog $ do
        -- Up to 5 re-reviews, under Max's cap of 8, each a pick of the loop.
        rows <- forAll (Gen.list (Range.linear 1 5) (Gen.subsequence ["A", "B", "C"]))
        state <-
            evalEither . engineerAt Max $ toReview <> reviewRounds rows
        let expected = case reverse rows of
                current : previous : _ ->
                    Set.map
                        (Row . Label)
                        (Set.fromList current `Set.intersection` Set.fromList previous)
                _ -> Set.empty
        cover 10 "stuck" (not (Set.null expected))
        stuck state === [Stuck "fix" expected | not (Set.null expected)]

    it "is not stuck on rows alternating A, B, A, B: only rounds in a row count" $
        stuck
            <$> engineerAt Max (toReview <> reviewRounds [["A"], ["B"], ["A"], ["B"]])
            `shouldBe` Right []

    it "is stuck on one failing check in two CI rounds in a row" $
        stuck
            <$> engineerAt Balanced (toCi <> lintRedTwice)
            `shouldBe` Right [Stuck "ci" (Set.singleton (Failing (Check "lint")))]

    -- Green is CI's own outcome: a stuck CI loop never claims it without CI.
    it "refuses await_ci.green at fix_pr once Stuck was asked there" $ do
        let askStuck =
                asksAt
                    (StateName "fix_pr")
                    "the ci loop repeats lint"
                    (QId run 1)
                    Ask.Stuck
                    Itself
        engineerAt
            Balanced
            (toCi <> lintRedTwice <> [askStuck, stepTook (AwaitCiGreen sha)])
            `shouldSatisfy` refusedNoEdge

    it "forgets a loop's rounds once the run leaves it" $
        stuck
            <$> engineerAt
                Max
                ( toReview
                    <> reviewRounds [["A"], ["A"]]
                    <> [stepTook (FixDone commit), stepTook (ReReviewClean sha)]
                )
            `shouldBe` Right []

    it
        "restarts gathering in each round of the plan loop: entered afresh, then back at its pick once"
        $ do
            let gather = spawnedIn "gather" <> [stepTook ResearchHandedBack]
                gathered =
                    concat (replicate 4 gather)
                        <> toPlan
                        <> map
                            (Took mempty)
                            ( [outcome (PlanDone "p")]
                                <> refined
                                <> [outcome ConfirmAdjusted, outcome (AdjustDone (corrected "fewer files"))]
                            )
                        <> gather
            Map.map length . (.rounds)
                <$> engineerAt Balanced gathered
                `shouldBe` Right (Map.fromList [("gather", 2), ("plan", 2)])

    gatherBudgets
    proposeWalk
    tenXRounds
    architectRun
    taskIds

    it "append_is_idempotent_by_id" . hedgehog $ do
        events <- forAll genAccepted
        let logged = logOf (started :| events)
        state <- evalEither (replay g logged)
        again <- forAll (Gen.element (NonEmpty.toList logged))
        append g state again === Right AlreadyLogged

    it
        "labels_move_no_run: a log replays to the run it replays to with its labels dropped"
        . hedgehog
        $ do
            logged <- forAll (genAccepted >>= ContextRun.asking)
            cover 20 "a label" (not (all (Set.null . labelsOf . (.event)) logged))
            replay g (fmap (\e -> e {event = unlabelled e.event}) logged)
                === replay g logged

    it "logs a hook record fired twice once" $ do
        let atFork =
                [line 1 (fuelSet Balanced), line 2 (Took mempty (pickOf "gather" "research"))]
            hook n = hookLine "ab12" n (tookIn (scopePath "gather") ResearchSpawned)
            spawned hooks =
                (\state -> (state.at, state.meters))
                    <$> replay g (line 0 started :| atFork <> hooks)
        spawned [hook 3, hook 4] `shouldSatisfy` isRight
        spawned [hook 3, hook 4] `shouldBe` spawned [hook 3]

    {- One pure handler per effect serves a live run and its replay: live
    makes the event and appends it to the log so far, as the shell's commit
    does ('appendTo'), and a replay folds the same events. The log written
    live holds voids and hooks fired again, where 'appendTo' is no 'append'.
    -}
    describe "effects, live and replayed" $ do
        it "live_appends_reach_the_run_the_log_replays" . hedgehog $ do
            (flow, written, live) <- forAll genShellLog
            let events = map (.event) (NonEmpty.toList written)
            cover 30 "a pick" (or [isPick took | Took _ took <- events])
            cover 10 "a question" (or [True | OfQuestion (Asked _ _) <- events])
            cover 20 "a void" (or [True | OfEngine (Voided _ _) <- events])
            replay flow written === Right live

        it "replaying_a_prefix_then_appending_the_rest_is_replaying_the_whole"
            . hedgehog
            $ do
                (flow, written, _) <- forAll genShellLog
                k <- forAll (Gen.int (Range.linear 1 (length written)))
                let (before, rest) = NonEmpty.splitAt k written
                prefix <- evalMaybe (NonEmpty.nonEmpty before)
                (replay flow prefix >>= \state -> appendAll flow prefix state rest)
                    === replay flow written

        it "a_pick_replayed_off_its_choice_is_refused" . hedgehog $ do
            flow <- forAll (Gen.element roleGraphs)
            events <- forAll (genAcceptedOn [] flow)
            let picks =
                    [ (take k events, scope, took, drop (k + 1) events)
                    | (k, Took scope took) <- zip [0 :: Int ..] events
                    , isPick took
                    ]
            (before, scope, took, after) <-
                if null picks then discard else forAll (Gen.element picks)
            other <-
                forAll
                    ( Gen.element
                        [ o
                        | o <- drawnOutcomes
                        , isPick o
                        , (outcomeEvent o).step /= (outcomeEvent took).step
                        ]
                    )
            case replayRun flow (before <> [Took scope other] <> after) of
                Left (NoEdge _ _) -> success
                refused -> annotateShow refused >> failure

        it "the_answer_that_came_down_is_the_answer_the_run_holds" . hedgehog $ do
            (state, logged) <- forAll genAskLog
            let answers =
                    [(qid, reply) | OfQuestion (Answered qid reply _ _) <- NonEmpty.toList logged]
            cover 5 "an answer" (not (null answers))
            map (heldAnswer state . fst) answers === map (Just . snd) answers

        it
            "a_park_keeps_its_forwarded_question_open_and_an_answer_then_closes_it_touching_no_other"
            . hedgehog
            $ do
                (state, logged) <- forAll genAskLog
                let forwarded =
                        [p | p <- state.pending, p.waits /= ForTriage, isNothing state.stopped]
                open <- if null forwarded then discard else forAll (Gen.element forwarded)
                why <- forAll genOneLine
                reply <- forAll genReply
                let qid = open.asking.question.qid
                    asksIt = (== qid) . (.asking.question.qid)
                    others = filter (not . asksIt)
                    parkedLog = logged <> pure (OfQuestion (QuestionParked qid why))
                cover 10 "a forwarded question parked" (open.waits == ForAnswer)
                parkedState <- evalEither (replay g (logOf parkedLog))
                map (.waits) (filter asksIt parkedState.pending) === [ForLater why]
                others parkedState.pending === others state.pending
                answeredState <-
                    evalEither . replay g . logOf $
                        parkedLog <> pure (answeredHere qid reply (deliver state.start.principal))
                (filter asksIt answeredState.pending, heldAnswer answeredState qid)
                    === ([], Just reply)
                others answeredState.pending === others state.pending

        it "a_question_in_triage_is_refused_a_park_as_it_is_an_answer" . hedgehog $ do
            (state, logged) <- forAll genAskLog
            let inTriage =
                    [ p.asking.question.qid
                    | p <- state.pending
                    , p.waits == ForTriage
                    , isNothing state.stopped
                    ]
            qid <- if null inTriage then discard else forAll (Gen.element inTriage)
            why <- forAll genOneLine
            case replay g (logOf (logged <> pure (OfQuestion (QuestionParked qid why)))) of
                Left (NotForwarded refused) -> refused === qid
                parkedInTriage -> annotateShow parkedInTriage >> failure

        it "an_answer_to_a_question_never_asked_is_refused" . hedgehog $ do
            (state, logged) <- forAll genAskLog
            let unasked = QId run 1000
            case replay g (logOf (logged <> pure (answeredHere unasked (Chose "yes") TheUser))) of
                Left (NotPending qid) -> qid === unasked
                Left (Barred _ (AfterStop _)) -> state.stopped /== Nothing
                refused -> annotateShow refused >> failure

    describe "a void" $ do
        it "a_void_replays_as_the_line_never_logged" . hedgehog $ do
            events <- forAll (genAccepted >>= retiering)
            let logged = logOf (started :| events)
                lastSeq = fromIntegral (length events)
                retiered = [item | OfNote (Retiered item _) <- events]
            -- The last line, logged in error just now, is the void a run makes most.
            target <-
                forAll
                    ( Gen.frequency
                        ( [(1, pure lastSeq), (4, Gen.integral (Range.linear 0 lastSeq))]
                            <> [(2, Gen.element items) | Just items <- [nonEmpty retiered]]
                        )
                    )
            state <- evalEither (replay g logged)
            let kept = NonEmpty.filter ((/= target) . (.seq)) logged
                -- The line that breaks is the last of the shortest prefix that does not replay.
                brokenAt =
                    [ BreaksAt (NonEmpty.last prefix).seq refusal
                    | Just prefix <- map NonEmpty.nonEmpty (inits kept)
                    , Left refusal <- [replay g prefix]
                    ]
            without <- case NonEmpty.nonEmpty kept of
                Just whole | target /= 0 -> case (replay g whole, brokenAt) of
                    (Right after, _) -> pure (Right after)
                    (Left _, broke : _) -> pure (Left broke)
                    (Left refusal, []) -> annotateShow refusal >> failure
                _ -> pure (Left StartGone)
            let voided =
                    appendTo
                        g
                        state
                        logged
                        (line (lastSeq + 1) (OfEngine (Voided target "logged in error")))
            cover 5 "the log without it replays" (isRight without)
            cover 5 "the log without it does not" (not (isRight without))
            cover 5 "it voids a retiered item" (target `elem` retiered)
            let breaks = \case
                    StartGone -> Nothing
                    BreaksAt later why -> Just (why, later)
                broken = \case
                    StartVoided n | n == target -> pure Nothing
                    VoidBreaks n why (later :| _) | n == target -> pure (Just (why, later))
                    other -> annotateShow other >> failure
            told <- either (fmap Left . broken) (pure . Right . unseenIn) voided
            told === bimap breaks (Appended . unseen) without
        it "refuses a seq no line the run replays has: none, a voided one, a void" $ do
            let logged =
                    line 0 started
                        :| [line 1 (fuelSet Max), line 2 (OfEngine (Voided 1 "set by mistake"))]
            state <- either (fail . show) pure (replay g logged)
            [appendTo g state logged (line 3 (OfEngine (Voided n "why"))) | n <- [9, 1, 2]]
                `shouldBe` map (Left . NotVoidable) [9, 1, 2]
        it "keeps a voided hook line's id, so the hook fired again logs nothing" $ do
            let hooked = hookLine "ab12" 1 (stepTook ResearchSpawned)
                logged =
                    line 0 started
                        :| [hooked, line 2 (OfEngine (Voided 1 "fired at the wrong run"))]
            state <- either (fail . show) pure (replay g logged)
            (Right state.at, append g state hooked {seq = 3})
                `shouldBe` ((.at) <$> replay g (line 0 started :| []), Right AlreadyLogged)
        it "reads the agents it launched in log order, a voided launch gone" $ do
            let logged =
                    logOf
                        ( started
                            :| map (OfEngine . Launched . launchIn . SessionId) ["s1", "s2", "s3"]
                            <> [OfEngine (Voided 2 "that session never started")]
                        )

            (.at) <$> replay g logged `shouldBe` (.at) <$> replayRun g []
            launches (map (.event) (fst (unvoided (toList logged))))
                `shouldBe` map (launchIn . SessionId) ["s1", "s3"]

    it
        "takes a line of chief's inbox at any point a run is live, and leaves the run as it was, a refusal it warns of too"
        . hedgehog
        $ do
            (before, _) <- liveCut
            act <- forAll genAct
            items <- (:| []) <$> forAll genItemKey
            refused <- forAll Gen.bool
            let logged =
                    before <> [OfEngine (Refused (Note (RefusalCode "barred") "no" "do")) | refused]
                inbox =
                    [ Chief
                        (Chief.ItemsShown ((\key -> Chief.Shown key [] Nothing Nothing) <$> items))
                    , Chief (Chief.Acted act)
                    ]
            plain <- evalEither (replayRun g logged)
            after <- evalEither (replayRun g (logged <> inbox))
            unseen after === unseen plain

    {- A stop then a reopen at any point a generated run is live: the
    run is frozen as it stood (law Freeze), and goes on as if never stopped. -}
    it "a_stop_then_reopen_leaves_the_run_as_it_was" . hedgehog $ do
        (before, rest) <- liveCut
        stopping <- forAll genStop
        live <- evalEither (replayRun g before)
        frozen <- evalEither (replayRun g (before <> [OfEngine (Stopped stopping)]))
        reopened <-
            evalEither . replayRun g $
                before <> [OfEngine (Stopped stopping), OfEngine (Reopened "fixed")]
        (unseen frozen) {stopped = Nothing} === unseen live
        unseen reopened === unseen live
        -- The spliced lines shift every later seq, which rounds record: compare where it ends.
        fmap (.at) (replay g (logOf (spliced before stopping rest)))
            === fmap (.at) (replayRun g (before <> rest))

    it "a_log_with_a_stop_and_reopen_is_a_fold" . hedgehog $ do
        (before, rest) <- liveCut
        stopping <- forAll genStop
        let whole = logOf (spliced before stopping rest)
        split <- forAll (Gen.int (Range.linear 1 (length whole)))
        let (start, after) = NonEmpty.splitAt split whole
        firstPart <- evalMaybe (NonEmpty.nonEmpty start)
        (replay g firstPart >>= \state -> fold g state after) === replay g whole

    it "while_stopped_no_event_the_run_takes_moves_it" . hedgehog $ do
        (before, _) <- liveCut
        let walked = before <> [OfEngine (Stopped (Stop (Gave Blocked) "why"))]
        state <- evalEither (replayRun g walked)
        event <- forAll genEvent
        case append g state (line (fromIntegral (length walked) + 1) event) of
            Right (Appended after) -> after.at === state.at
            Right AlreadyLogged -> success
            Left _ -> success

    it "state_is_a_fold" . hedgehog $ do
        events <- forAll genAccepted
        split <- forAll (Gen.int (Range.linear 1 (length events + 1)))
        let (before, after) = NonEmpty.splitAt split (logOf (started :| events))
        firstPart <- evalMaybe (NonEmpty.nonEmpty before)
        (replay g firstPart >>= \state -> fold g state after)
            === replayRun g events

    it "refuses a log whose first line is not started" $
        replay g (logOf (stepTook ResearchSpawned :| [])) `shouldBe` Left NotStarted

    it "refuses an event with no edge where the run is" $
        engineerAt Balanced [stepTook (ReviewClean sha)]
            `shouldBe` Left (NoEdge (At gatherPlace) (outcomeEvent (outcome (ReviewClean sha))))

    it "sets the run's Fuel at its root's Fuel step, then gathers" $
        (\state -> (fuelOf state, state.at))
            <$> engineerAt Low []
            `shouldBe` Right (Low, At gatherPlace)

    it "refuses a Fuel anywhere but a Fuel step, as any event with no edge there" $
        [ replayRun
            flow
            [fuelSet Max, OfEngine (Overridden (placeName place) "moved"), fuelSet Low]
        | flow <- [g, tenXGraph]
        , place <- Set.toList (places flow)
        , placeName place /= stepName Fuel
        ]
            `shouldSatisfy` all
                ( either
                    ( \case
                        NoEdge _ event -> event == outcomeEvent (outcome (LevelSet Low))
                        _ -> False
                    )
                    (const False)
                )

    it "takes no event after a stop" $
        engineerAt Balanced [OfEngine (Stopped stop), stepTook ResearchSpawned]
            `shouldBe` Left (Barred run (AfterStop stop))

    it "logs a refusal after a stop" $
        (.refused)
            <$> engineerAt Balanced [OfEngine (Stopped stop), OfEngine (Refused note)]
            `shouldBe` Right (Just note)

    it "goes on where it stopped after a reopen" $
        (.at)
            <$> engineerAt
                Balanced
                [OfEngine (Stopped stop), OfEngine (Reopened "fixed"), stepTook ResearchSpawned]
            `shouldBe` (.at)
                <$> engineerAt Balanced [stepTook ResearchSpawned]

    it "refuses a reopen of a run that did not stop" $
        engineerAt Balanced [OfEngine (Reopened "why")]
            `shouldBe` Left (Barred run NotStopped)

    it "refuses a second stop, naming the first" $
        engineerAt
            Balanced
            [OfEngine (Stopped stop), OfEngine (Stopped (Stop (Gave Failed) "again"))]
            `shouldBe` Left (Barred run (AfterStop stop))

    it "takes an answer coming down after a stop, the run still stopped" $
        (\state -> (state.pending, state.stopped))
            <$> engineerAt
                Balanced
                [ asksAt (StateName "implement") "a question" asked Design Itself
                , OfQuestion (Forwarded asked TheUser)
                , OfEngine (Stopped stop)
                , answeredHere asked (Chose "yes") TheUser
                ]
            `shouldBe` Right ([], Just stop)

    it "takes no stop, override or reopen after the run finished" $
        map
            afterFinish
            [ OfEngine (Stopped stop)
            , OfEngine (Overridden (StateName "gather") "back")
            , OfEngine (Reopened "why")
            ]
            `shouldBe` replicate 3 (Left (Barred run AfterFinish))

    it "logs a note after the run finished, still at out" $
        (.at) <$> afterFinish (OfNote (Noted "outcome" "shipped" mempty Useful))
            `shouldBe` Right Out

    it "logs a session's start and its restart after the run finished, still at out" $
        map
            (fmap (.at) . afterFinish)
            [ OfEngine
                ( SessionStarted
                    (Session (Harness "claude-code") Nothing Nothing (ByInit Nothing) Nothing)
                )
            , OfEngine Restarted
            ]
            `shouldBe` replicate 2 (Right Out)

    it "keeps a span's end after the run finished, closing the span" $
        (\state -> (state.at, state.workers))
            <$> engineerAt
                Balanced
                (spanOf "review-lead" : happyPath <> [spanEnded 2 (NoHandback Nothing)])
            `shouldBe` Right (Out, [])

    it "keeps a span's start and end after a stop, the run still stopped" $
        (\state -> (state.stopped, state.workers))
            <$> engineerAt
                Balanced
                [OfEngine (Stopped stop), spanOf "fixer", spanEnded 3 (NoHandback Nothing)]
            `shouldBe` Right (Just stop, [])

    it "warns of a refusal until the next event" $
        (.refused)
            <$> engineerAt
                Balanced
                [OfEngine (Refused note), Took mempty (pickOf "gather" "research")]
            `shouldBe` Right Nothing

    it "refuses a line of another run" $
        replay
            g
            (line 0 started :| [ofRun (runId "other") (line 1 (stepTook ResearchSpawned))])
            `shouldBe` Left (OtherRun (runId "other"))

    it "overrides to a named state" $
        atName
            <$> engineerAt Balanced [OfEngine (Overridden (StateName "fix") "why")]
            `shouldBe` Right (Just (StateName "fix"))

    it "refuses an override to a state the flow does not have" $
        engineerAt Balanced [OfEngine (Overridden (StateName "nowhere") "why")]
            `shouldBe` Left (NoSingleState (StateName "nowhere"))

    questions
    userFacts
  where
    note = Note (RefusalCode "no_edge") "no edge" "state next"
    stop = Stop (Gave Blocked) "why"
    asked = QId run 1
    {- A generated run cut where it is still live, the events before and
    after: it is over only after its last event, so the cut stops short of it. -}
    liveCut :: PropertyT IO ([Event], [Event])
    liveCut = do
        events <- forAll genAccepted
        cut <- forAll (Gen.int (Range.linear 0 (max 0 (length events - 1))))
        pure (splitAt cut events)
    spliced before stopping rest =
        started :| before
            <> [OfEngine (Stopped stopping), OfEngine (Reopened "fixed")]
            <> rest
    {- A note or an artifact and its retier, spliced into a generated run at
    any two points in order: 'genAccepted' holds no seq reference, so every
    other line replays unchanged. A log with none stays possible. -}
    retiering :: [Event] -> Gen [Event]
    retiering events = Gen.frequency [(1, pure events), (3, retierSpliced events)]
    retierSpliced events = do
        i <- Gen.int (Range.linear 0 (length events))
        j <- Gen.int (Range.linear i (length events))
        item <-
            Gen.element
                [ OfNote (Noted "traps" "cold cache" mempty Core)
                , OfNote
                    ( ArtifactLogged
                        (Registry.Url Registry.Doc (uri "https://example.com/d"))
                        Nothing
                        Nothing
                        mempty
                        Useful
                    )
                ]
        tier <- Gen.enumBounded
        let (before, rest) = splitAt i events
            (between, after) = splitAt (j - i) rest
        -- The first line, @started@, is seq 0: the item lands at seq i + 1.
        pure $
            before
                <> [item]
                <> between
                <> [OfNote (Retiered (fromIntegral i + 1) (Ranked tier BySorting))]
                <> after
    -- The event, logged once the run walked its happy path to out.
    afterFinish event =
        engineerAt Balanced (happyPath <> [event])
    spanOf role = agentSpawned (AgentRole role) "do it"

-- | These events after the fixtures' start.
replayRun :: OpenGraph -> [Event] -> Either State.Refusal RunState
replayRun on = replay on . logOf . (started :|)

-- | An engineer run's events after its start and this Fuel.
engineerAt :: Fuel -> [Event] -> Either State.Refusal RunState
engineerAt fuel = replayRun g . (fuelSet fuel :)

-- | These events after the user's start of a run of the flow.
replayFlow :: LedFlow -> OpenGraph -> [Event] -> Either State.Refusal RunState
replayFlow flow on = replay on . logOf . (byUser flow :|)

-- | The user's start of a run of the flow, on its own PR.
byUser :: LedFlow -> Event
byUser flow = OfEngine (Started (startOf flow (ByUser OwnPr)))

{- | A review's events as its shell logs them, after its Fuel: the risk loop's
notes after the risk its hand-backs make.
-}
gatheredOn :: OpenGraph -> [Event] -> [Event]
gatheredOn on = foldl' write [fuelSet Balanced]
  where
    write logged event = logged <> risk logged event <> [event]
    risk logged =
        Fold.gatheredBy
            (either (error . show) (.review.sources) (replayRun on logged))
            (toList (logOf (started :| logged)))
            (genericLength logged + 1)

-- | Claude Code spawned an agent of this role with this brief.
agentSpawned :: AgentRole -> Text -> Event
agentSpawned = agentBegan Event.Fresh

-- | This span ended so, its tokens and head unreported.
spanEnded :: Natural -> SpanEnding -> Event
spanEnded n ending = OfEngine (SpanEnded (SpanId n) ending unreported Nothing)

-- | A breakdown into this one task, for the engineers.
brokenInto :: Task -> Event
brokenInto task = stepTook (BreakdownDone engineers (listedOf (task :| [])))

{- | t1's child stopped and asked whether to retry, its one retry was ruled,
then the retry's child stopped and asked the same.
-}
retrySpent :: QId -> QId -> [Event]
retrySpent asked again =
    stoppedAsking "c1" asked
        <> [OfQuestion (RuledOn asked retry)]
        <> stoppedAsking "c2" again
  where
    stoppedAsking child qid =
        [ OfWorkgraph (Spawned (childOf child "t1"))
        , OfWorkgraph
            (HandedBack (runId child) Nothing (Ended (Stop Blocked "no access")))
        , asksAt
            (StateName "engineers")
            "retry?"
            qid
            Ask.Stuck
            (ChildRun (runId child))
        ]

-- | The ruling that spends a stuck task's one retry.
retry :: Proposal
retry =
    Proposal
        (oneLine "retry")
        (oneLine "a hint")
        (oneLine "a child")
        Nothing
        Routine

-- | Refused as an event no edge takes where the run is.
refusedNoEdge :: Either State.Refusal a -> Bool
refusedNoEdge = \case
    Left (NoEdge _ _) -> True
    _ -> False

-- | The engineer's gather, past its Fuel step.
gatherPlace :: Place
gatherPlace = Set.findMin (Set.filter ((== StateName "gather") . placeName) (places g))

ofRun :: RunId -> Envelope -> Envelope
ofRun other (Envelope source n ts _ sha' session event) = Envelope source n ts other sha' session event

-- | From the start to the first review.
toReview :: [Event]
toReview = take 23 happyPath

-- | From the start to the first CI result.
toCi :: [Event]
toCi =
    take 23 happyPath
        <> map
            (Took mempty)
            [ outcome (ReviewClean sha)
            , outcome (DescribeDone sha)
            , outcome (VisualDone sha)
            , outcome (SimplifyPrDone sha)
            ]

-- | Fix rounds that pick these rows, as 'pickRounds'.
reviewRounds :: [[Text]] -> [Event]
reviewRounds = pickRounds . map (\rows -> Picks (Set.fromList (map Label rows)) Map.empty)

-- | A review with rows, then a round per pick, fixed and re-reviewed before the next; the last ends at its pick.
pickRounds :: [Picks] -> [Event]
pickRounds = \case
    [] -> []
    picks ->
        stepTook (ReviewRows sha)
            : intercalate
                fixedAndReReviewed
                [[stepTook (PickLoop p)] | p <- picks]

-- | A round's fix and its re-review, which finds rows again.
fixedAndReReviewed :: [Event]
fixedAndReReviewed = [stepTook (FixDone commit), stepTook (ReReviewRows sha)]

-- | A pick that fixes no row and gives no verdict.
noPicks :: Picks
noPicks = Picks Set.empty Map.empty

-- | CI red on lint, fixed, and red on it again.
lintRedTwice :: [Event]
lintRedTwice = [red, stepTook (FixPrDone sha), red]
  where
    red = stepTook (AwaitCiRed sha (Check "lint" :| []))

-- | The state the run is at, by its name.
nameAt :: RunState -> Maybe Text
nameAt = fmap stateNameText . atName

-- | Refused as a spend past the named meter's cap, which allows this many at the run's Fuel.
outOf :: Text -> Natural -> Either State.Refusal a -> Bool
outOf meter most = \case
    Left (OutOfBudget cap n) -> someMeterName cap.meter == meter && n == most
    _ -> False

{- | Any Fuel, then a walk to the end, sometimes with an event from anywhere
in the flow. The walk takes no skip its Fuel never makes, which the fold
refuses: a walk's shortest way on is a skip, so most walks would be refused.
The level is set first, in place of the walk's own Fuel step; an await's
edges take no event, and each researcher hands back at once.
-}
genCandidate :: Gen [Event]
genCandidate = do
    fuel <- Gen.enumBounded
    walk <-
        filter (`Set.notMember` unwalked) <$> genWalk (Role.fuelGraph fuel g)
    noise <- Gen.element (Set.toList outcomeNames)
    at <- Gen.int (Range.linear 0 (length walk))
    names <- Gen.element [walk, take at walk <> [noise] <> drop at walk]
    events <- concat <$> traverse took names
    pure (fuelSet fuel : foldMap handedBackAtOnce events)
  where
    -- Every level's Fuel step takes one edge name: the level is the outcome's data.
    unwalked = Set.insert (outcomeEvent (outcome (LevelSet Balanced))) awaitNames
    -- A child review run's spawn is its init, which hands back at once.
    took name
        | Set.member name childSpawns =
            pure
                [ OfWorkgraph (Spawned reviewChild)
                , OfWorkgraph
                    (HandedBack reviewChild.run Nothing (Finished (oneLine "READY") Routine))
                ]
        | otherwise =
            let (scope, bare) = unqualify (stateNameText name.step)
             in pure . Took scope <$> outcomeOf (EventName (StateName bare) name.outcome)
    reviewChild = Child (runId "c1") Untasked "c1"
    awaitNames =
        Set.fromList
            [name | ((from, name), _) <- Map.toList g.edges, isJust (unrecorded g from)]
    handedBackAtOnce event = case event of
        Took _ spawned
            | outcomeEvent spawned == outcomeEvent (outcome ResearchSpawned) ->
                [event, stepTook ResearchHandedBack]
        _ -> [event]

{- | The events a path walks: each outcome but a researcher's hand-back,
and a child run's init as its fork's spawn.
-}
pathOf :: Event -> [EventName]
pathOf = \case
    Took scope took | not (handsBack took) -> [tookEvent scope took]
    OfWorkgraph (Spawned _) -> Set.toList childSpawns
    _ -> []

-- | The engineer's forks of child runs, by their spawn: its review's.
childSpawns :: Set EventName
childSpawns =
    Set.fromList
        [ name
        | ((from, name), _) <- Map.toList g.edges
        , isJust (childFork g from)
        , name.outcome == spawnedOutcome
        ]

-- | A researcher's hand-back: it closes its fork wherever the run is, by no edge, so a path leaves it out.
handsBack :: AnyOutcome -> Bool
handsBack took = outcomeEvent took == outcomeEvent (outcome ResearchHandedBack)

{- | The gather's choice: researchers spawned in the background and
questions asked, as the agent picks; neither budget spends the other,
@extend@ grants both again, each entry into the choice starts both afresh,
and @enough@ waits at the researchers' await for every one to hand back,
then merges their notes.
-}
gatherBudgets :: Spec
gatherBudgets = describe "the gather's choice" $ do
    it "asks 20 questions at Balanced, spending no researcher" $
        gathering Balanced (spawns 5 <> asks 1 20)
            `shouldSatisfy` isRight

    it "refuses the question past Balanced's 60" $
        gathering Balanced (asks 1 61)
            `shouldSatisfy` outOf "Interview questions" 60

    it "takes a Stuck question past the questions, as asking whether to go on" $
        gathering
            Balanced
            (interviewed ([askAt i Fact | i <- [1 .. 60]] <> [askAt 61 Ask.Stuck]))
            `shouldSatisfy` isRight

    it
        "refuses the interview's pick once its questions are used up, as the advice offers it no more"
        $ gathering Balanced (asks 1 60 <> interviewed [])
            `shouldSatisfy` outOf "Interview questions" 60

    it "counts no question asked off the gather" $
        gathering Balanced (toPlan <> [askAt i Fact | i <- [1 .. 61]])
            `shouldSatisfy` isRight

    for_ [(Low, 1), (Balanced, 10)] $ \(fuel, allowed) ->
        it
            ( "spawns "
                <> show allowed
                <> " researchers at "
                <> show fuel
                <> " and refuses the next"
            )
            $ do
                gathering fuel (spawns allowed)
                    `shouldSatisfy` isRight
                gathering fuel (spawns (allowed + 1))
                    `shouldSatisfy` outOf "Researchers" (fromIntegral allowed)

    it
        "spawns a researcher per group of the plan at Max, as many as the agent counts"
        $ gathering Max (spawns 12) `shouldSatisfy` isRight

    it "takes hand-backs in any order between questions, then leaves by enough" $
        atName
            <$> gathering
                Balanced
                ( spawns 2
                    <> asks 1 2
                    <> [handedBack]
                    <> spawns 1
                    <> asks 3 1
                    <> [handedBack, handedBack]
                    <> toPlan
                )
            `shouldBe` Right (Just (StateName "plan"))

    it
        "takes a researcher's hand-back while the interview asks, as the researcher runs in the background"
        $ atName
            <$> gathering
                Balanced
                (spawns 1 <> [pickInterview, askAt 1 Fact, handedBack, askAt 2 Fact])
            `shouldBe` Right (Just (StateName "interview"))

    it
        "waits at the researchers' await after enough while one is open, then merges the notes once it hands back"
        $ do
            let waiting = spawns 2 <> [handedBack, pickEnough]
            map
                (fmap atName . gathering Balanced)
                [waiting, waiting <> [handedBack], waiting <> [handedBack, notesDone]]
                `shouldBe` map
                    (Right . Just . StateName)
                    ["gather/researchers", "gather/notes", "skip_derisk"]

    it "refuses the notes while a researcher is open" $
        gathering Balanced (spawns 2 <> [handedBack, pickEnough, notesDone])
            `shouldSatisfy` isLeft

    it
        "reaches the same await, rounds and ledgers in whatever order the researchers hand back"
        . hedgehog
        $ do
            n <- forAll (Gen.int (Range.linear 1 5))
            early <- forAll (Gen.int (Range.linear 0 n))
            interleaved <- forAll (genHandBacks n early 0)
            let gathered events =
                    (\state -> (state.at, problems state, state.meters))
                        <$> gathering Balanced events
            annotate (show interleaved)
            gathered (interleaved <> [pickEnough] <> replicate (n - early) handedBack)
                === gathered (spawns n <> [pickEnough] <> replicate n handedBack)

    it
        "takes a researcher's hand-back before its span starts, which closes nothing: its span's end does"
        $ do
            let early = spawnedIn "gather" <> [stepTook ResearchHandedBack, bind, pickEnough]
            map
                (fmap atName . gathering Balanced)
                [early, early <> [handedBack]]
                `shouldBe` map (Right . Just . StateName) ["gather/researchers", "gather/notes"]

    it
        "completes the researchers' await iff every researcher it waits on returned, whatever the order of other roles' events"
        . hedgehog
        $ do
            n <- forAll (Gen.int (Range.linear 1 4))
            others <-
                forAll . Gen.list (Range.linear 0 4) $
                    Gen.element [AgentRole "implementer", AgentRole "fixer", AgentRole "refactorer"]
            let opened = spawns n <> map spanStart others
                -- Each span by the seq of its start: 0 is the run's start, 1 its Fuel.
                spans = [(at, start.role) | (at, OfEngine (SpanStarted start)) <- zip [2 ..] opened]
            after <-
                forAll . merged $
                    [[spanEnded at (NoHandback Nothing)] | (at, _) <- spans]
                        <> [[stepTook ResearchHandedBack] | _ <- [1 .. n]]
            for_ (inits after) $ \prefix -> do
                state <- evalEither (gathering Balanced (opened <> [pickEnough] <> prefix))
                let open =
                        n
                            - length
                                [ ()
                                | OfEngine (SpanEnded ended _ _ _) <- prefix
                                , (at, role) <- spans
                                , SpanId at == ended
                                , role == researcher
                                ]
                atName state
                    === Just (StateName (if open > 0 then "gather/researchers" else "gather/notes"))

    it "takes a researcher's hand-back anywhere, closing nothing" $
        atName
            <$> gathering
                Balanced
                ( spawns 1
                    <> [stepTook ResearchHandedBack, stepTook ResearchHandedBack, pickEnough]
                )
            `shouldBe` Right (Just (StateName "gather/researchers"))

    it
        "grants another 10 researchers and 60 questions after extend, keeping the open ones"
        $ do
            let extended = spent <> [OfEngine (Extended "the user goes on")] <> asks 61 60 <> spawns 10
            gathering Balanced (extended <> interviewed [askAt 121 Fact])
                `shouldSatisfy` outOf "Interview questions" 60
            gathering Balanced (extended <> spawns 1)
                `shouldSatisfy` outOf "Researchers" 10
            atName
                <$> gathering Balanced (extended <> replicate 19 handedBack <> [pickEnough])
                `shouldBe` Right (Just (StateName "gather/researchers"))
            atName
                <$> gathering Balanced (extended <> replicate 20 handedBack <> toPlan)
                `shouldBe` Right (Just (StateName "plan"))

    describe "at derisk, after the gather spent all of Balanced's" $ do
        let derisked events =
                gathering
                    Balanced
                    (spent <> replicate 10 handedBack <> enoughIn "gather" <> events)
            deriskSpawns n =
                concat . replicate n $
                    [ Took mempty (pickOf "derisk" "research")
                    , tookIn (scopePath "derisk") DeriskResearchSpawned
                    , bind
                    ]
            deriskAsks n =
                Took mempty (pickOf "derisk" "interview")
                    : [ asksAt (StateName "derisk_interview") "a question" (QId run i) Fact Itself
                      | i <- [61 .. 60 + n]
                      ]
        it
            "spawns half the gather's 10 researchers and asks half the plan's 20 questions, counted from zero"
            $ derisked (deriskSpawns 5 <> deriskAsks 10) `shouldSatisfy` isRight
        it "refuses the 6th researcher" $
            derisked (deriskSpawns 6)
                `shouldSatisfy` outOf "Derisk researchers" 5
        it "refuses the 11th question" $
            derisked (deriskAsks 11) `shouldSatisfy` outOf "Derisk questions" 10

    it
        "starts both budgets afresh when the run gathers again after an adjusted plan"
        $ do
            let adjusted =
                    spent
                        <> replicate 10 handedBack
                        <> toPlan
                        <> [stepTook (PlanDone "p")]
                        <> map (Took mempty) refined
                        <> [stepTook ConfirmAdjusted, stepTook (AdjustDone (corrected "fewer files"))]
            gathering Balanced (adjusted <> asks 61 60 <> spawns 10)
                `shouldSatisfy` isRight

    it
        "keeps each gap recorded with its line's seq, oldest first, and stays where it is"
        $ do
            let at = fuelSet Balanced : take 9 happyPath
            fmap
                (\state -> (state.at, state.gaps))
                ( replayRun
                    g
                    (at <> [OfGap (Gapped (bareGap "one")), OfGap (Gapped (bareGap "two"))])
                )
                `shouldBe` fmap
                    ( \state ->
                        ( state.at
                        , [(11, Tracked (bareGap "one") Gap.Open), (12, Tracked (bareGap "two") Gap.Open)]
                        )
                    )
                    (replayRun g at)

    it "refuses extend outside the gather" $
        gathering Balanced (take 16 happyPath <> [OfEngine (Extended "why")])
            `shouldBe` Left NothingToExtend
  where
    -- Each spawn starts its span next, as the spawn hook logs it: its entry in the ledger.
    spawns n = concat (replicate n spawnBound)
    spawnBound = spawnedIn "gather" <> [bind]
    bind = spanStart researcher
    spanStart role = agentSpawned role "research"
    {- A researcher's return ends its span: the oldest of its role, as a
    hand-back by hand names no agent id ('returnOf'). Its span is known only
    once the lines are numbered, so it names seq 0, the run's start, which
    no span has, and 'logged' names the span.
    -}
    handedBack = spanEnded 0 (NoHandback Nothing)
    gathering fuel = replay g . logged fuel
    -- The run's lines after its Fuel, each return ending the oldest researcher span open.
    logged fuel events = logOf (started :| fuelSet fuel : returned [] 2 events)
    returned :: [Natural] -> Natural -> [Event] -> [Event]
    returned open n = \case
        [] -> []
        event : rest -> case event of
            OfEngine (SpanStarted start)
                | start.role == researcher -> event : returned (open <> [n]) (n + 1) rest
            OfEngine (SpanEnded (SpanId 0) ending usage head')
                | oldest : others <- open ->
                    OfEngine (SpanEnded (SpanId oldest) ending usage head')
                        : returned others (n + 1) rest
            OfEngine (SpanEnded (SpanId ended) _ _ _) -> event : returned (filter (/= ended) open) (n + 1) rest
            _ -> event : returned open (n + 1) rest
    researcher = AgentRole "researcher"
    pickInterview = Took mempty (pickOf "gather" "interview")
    pickEnough = Took mempty (pickOf "gather" "enough")
    notesDone = tookIn (scopePath "gather") NotesDone
    -- Balanced's researchers and questions, all used.
    spent = spawns 10 <> asks 1 60
    asks from n = interviewed [askAt i Fact | i <- [from .. from + n - 1]]
    askAt n kind = asksAt (StateName "interview") "a question" (QId run n) kind Itself
    -- The lanes' events merged in any order, each lane's in its own.
    merged :: [[Event]] -> Gen [Event]
    merged lanes = case filter (not . null) lanes of
        [] -> pure []
        open -> do
            i <- Gen.int (Range.constant 0 (length open - 1))
            case splitAt i open of
                (before, (next : rest) : after) -> (next :) <$> merged (before <> (rest : after))
                _ -> pure []
    -- These spawns and hand-backs in any order a run may record them: a hand-back only while one is open.
    genHandBacks :: Int -> Int -> Int -> Gen [Event]
    genHandBacks toSpawn toHandBack open = case (toSpawn > 0, toHandBack > 0 && open > 0) of
        (False, False) -> pure []
        (True, False) -> spawned
        (False, True) -> handed
        (True, True) -> Gen.choice [spawned, handed]
      where
        spawned =
            (spawnBound <>)
                <$> genHandBacks (toSpawn - 1) toHandBack (open + 1)
        handed = (handedBack :) <$> genHandBacks toSpawn (toHandBack - 1) (open - 1)

-- | The interview picked at the gather, these questions asked at it, then back at the pick.
interviewed :: [Event] -> [Event]
interviewed asked =
    Took mempty (pickOf "gather" "interview") : asked <> [stepTook InterviewAsked]

{- | The architect's run: one discussion, the agent's pick each round, a
design finalized and delivered at any point, any number of times; @enough@
ends it, with or without a ticket.
-}
architectRun :: Spec
architectRun = describe "the architect's run" $ do
    it
        "finalizes and writes the ticket before any research or question, and ends on enough with its url"
        $ (\state -> (state.at, state.ticket))
            <$> architect (ticketWritten <> enoughIn "architect")
            `shouldBe` Right (Out, Just ticketUrl)

    it "edits the ticket at a later finalize, keeping the url recorded last" $ do
        let edited = Url "https://github.com/o/r/issues/2"
            discussed = [Took mempty (pickOf "architect" "discuss"), stepTook DiscussAsked]
        (\state -> (nameAt state, state.ticket))
            <$> architect
                ( ticketWritten
                    <> researchedIn "architect"
                    <> discussed
                    <> finalized "design-b.md"
                    <> [Took mempty (pickOf "deliver" "issue"), stepTook (TicketWritten edited)]
                )
            `shouldBe` Right (Just "architect", Just edited)

    it
        "walks finalize through skip_derisk, derisk, plan, refine, present and confirm to adopt, then deliver"
        $ map nameAt
            <$> traverse
                architect
                [ [Took mempty (pickOf "architect" "finalize")]
                , take 3 (finalized "design.md")
                , take 10 (finalized "design.md")
                , init (finalized "design.md")
                , finalized "design.md"
                , finalized "design.md" <> [Took mempty (pickOf "deliver" "notes")]
                ]
            `shouldBe` Right
                [ Just "skip_derisk"
                , Just "plan"
                , Just "confirm"
                , Just "adopt"
                , Just "deliver"
                , Just "architect"
                ]

    it
        "meets its own Design question confirmed from confirm to adopt, then asks the user again"
        $ do
            let ownAsks at = asksAt (StateName at) "which store?" qid Design Itself
                qid = QId run 9
            [ architect (init (finalized "design.md") <> [ownAsks "adopt"])
                    >>= (`forwardRefused` qid)
                , architect (finalized "design.md" <> [ownAsks "deliver"])
                    >>= (`forwardRefused` qid)
                ]
                `shouldBe` [Left (NotAllowed (ConfirmedRules qid Design)), Right ()]

    it
        "ends any number of finalizes as one: its own Design question goes to the user, a forked child's it rules"
        $ hedgehog
        $ do
            rounds <- forAll (Gen.int (Range.linear 1 4))
            let finalizes :: Int -> [Event]
                finalizes n =
                    concat
                        [ finalized ("design-" <> show i <> ".md")
                            <> [Took mempty (pickOf "deliver" "notes")]
                        | i <- [1 .. n]
                        ]
                asks =
                    [ asksAt (StateName "architect") "own?" (QId run 900) Design Itself
                    , asksAt
                        (StateName "architect")
                        "child's?"
                        (QId run 901)
                        Design
                        (ChildRun (runId "c1"))
                    ]
                forwards n =
                    (\state -> map (forwardRefused state) [QId run 900, QId run 901])
                        <$> architect (spawnedChild <> finalizes n <> asks)
            forwards rounds === forwards 1
            forwards 1
                === Right [Right (), Left (NotAllowed (ConfirmedRules (QId run 901) Design))]

    it "ends on enough with no ticket" $
        (\state -> (state.at, state.ticket))
            <$> architect (researchedIn "architect" <> enoughIn "architect")
            `shouldBe` Right (Out, Nothing)

    it
        "rules on its child's Design question once its prompt is written, and refuses its forward to the user"
        $ do
            let qid = QId run 9
                childAsks =
                    asksAt
                        (StateName "architect")
                        "which store?"
                        qid
                        Design
                        (ChildRun (runId "c1"))
                briefed = spawnedChild <> [childAsks]
                ruling =
                    Proposal
                        (oneLine "sqlite")
                        (oneLine "one file")
                        (oneLine "none")
                        Nothing
                        Routine
            let ruled = void (architect (briefed <> [OfQuestion (RuledOn qid ruling)]))
                forward = architect briefed >>= (`forwardRefused` qid)
            [ruled, forward]
                `shouldBe` [Right (), Left (NotAllowed (ConfirmedRules qid Design))]

    it "gives any number of engineer prompts in one run with no extend" . hedgehog $ do
        n <- forAll (Gen.int (Range.linear 2 5))
        evalEither (architect (spawnedChild <> concat (replicate n givenPrompt)))
            *> success

    it "refuses a second spawned engineer until the user extends" $ do
        ( outOf "Spawned engineers" 1 (architect (spawnedChild <> spawnPrompt))
            , void
                ( architect
                    (spawnedChild <> [OfEngine (Extended "the user goes on")] <> spawnPrompt)
                )
            )
            `shouldBe` (True, Right ())
  where
    spawnedChild = spawnPrompt <> [childSpawned]
    architect = replayFlow Architect architectGraph . (fuelSet Balanced :)

{- | #527: a task id is used once per run. Breakdowns follow one another
by re-plans, each adding its tasks at the breakdown step.
-}
taskIds :: Spec
taskIds = describe "a run's task ids" $ do
    it "never_refuses_adds_under_ids_no_breakdown_named" . hedgehog $ do
        plans <- forAll genPlans
        evalEither (tenXRun (foldMap snd (planned plans))) *> success

    it "refuses_an_add_under_an_id_an_earlier_breakdown_names" . hedgehog $ do
        plans <- forAll genPlans
        let breakdowns = planned plans
        (held, again) <-
            forAll
                ( Gen.element
                    [ (n, task) | (n, events) <- breakdowns, OfWorkgraph (TaskAdded _ task) <- events
                    ]
                )
        tenXRun
            ( foldMap snd breakdowns
                <> [ OfEngine (Overridden (StateName "breakdown") "re-plan")
                   , OfWorkgraph (TaskAdded 0 again)
                   ]
            )
            === Left (FanRefused (Task.Taken again.id held))
  where
    tenXRun = replayFlow TenX tenXGraph . (fuelSet Balanced :)
    -- One to four breakdowns of one to four tasks each, every id fresh.
    genPlans :: Gen [Int]
    genPlans = Gen.list (Range.linear 1 4) (Gen.int (Range.linear 1 4))
    {- Each breakdown's events beside its seq, that of its first add: the
    start is seq 0 and the Fuel seq 1, then per breakdown its override, its
    adds and its close. -}
    planned :: [Int] -> [(Natural, [Event])]
    planned sizes =
        [ ( fromIntegral (2 + sum (map (+ 2) (take k sizes)) + 1)
          , OfEngine (Overridden (StateName "breakdown") "re-plan")
                : [ OfWorkgraph
                        (TaskAdded 0 (plainTask ("b" <> Text.show k <> "t" <> Text.show i) []))
                  | i <- [1 .. size]
                  ]
                    <> [stepTook (BreakdownDone engineers TasksAdded)]
          )
        | (k, size) <- zip [0 :: Int ..] sizes
        ]

{- | A written plan's way to confirm: its refine passes in order, which Low
alone may skip, on a plan settled without the user too, then its
presentation. An old settled plan's stored skip still folds.
-}
proposeWalk :: Spec
proposeWalk = describe "the propose block" $ do
    for_ [minBound .. maxBound] $ \fuel ->
        it ("walks the refine passes, then present, to confirm at " <> show fuel) $
            atName <$> planned (ByUser OwnPr) fuel refined
                `shouldBe` Right (Just (StateName "confirm"))

    it "takes an adjusted plan to adjust, whose correction gathers again" $
        map
            (fmap atName . engineerAt Balanced)
            [ toConfirm <> [stepTook ConfirmAdjusted]
            , toConfirm <> adjustedOnce
            ]
            `shouldBe` [Right (Just (StateName "adjust")), Right (Just (StateName "gather"))]

    describe "a plan change" $ do
        let changed = OfPlanning (PlanChanged (verbatim "use Postgres\nkeep the rest"))

        for_
            [ (Engineer, g, "gather")
            , (TenX, tenXGraph, "gather")
            , (Architect, architectGraph, "skip_derisk")
            , (Upgrader, upgraderGraph, "skip_derisk")
            ]
            $ \(flow, on, landing) ->
                it
                    ( "takes "
                        <> show flow
                        <> " to "
                        <> Text.unpack landing
                        <> " for the user's words, before the confirm and after it"
                    )
                    $ map
                        ( fmap (\s -> (nameAt s, correctionText <$> correction s))
                            . replayFlow flow on
                            . ([fuelSet Balanced, OfEngine (Overridden (StateName "confirm") "planned")] <>)
                        )
                        [[changed], [stepTook ConfirmConfirmed, changed]]
                        `shouldBe` replicate
                            2
                            (Right (Just landing, Just "use Postgres\nkeep the rest"))

        for_
            [ ("review", reviewGraph)
            , ("pr-review", flowGraph PrReviewFlow)
            , ("fleet", fleetGraph)
            ]
            $ \(flow, on) ->
                it ("is refused in " <> flow <> ", which plans nothing") $
                    nameAt <$> replayRun on [changed]
                        `shouldBe` Left (NothingToReplan (verbatim "use Postgres\nkeep the rest"))

        it
            "holds an old 10x task until the new breakdown is at work, and takes the hand-back of one begun"
            $ do
                let task = OfWorkgraph . TaskAdded 1 . (`plainTask` [])
                    spawned child = OfWorkgraph . Spawned . childOf child
                    built = OfEngine . (`Overridden` "the plan is agreed") . StateName
                    begun =
                        [ built "breakdown"
                        , brokenInto (plainTask "t1" [])
                        , task "t2"
                        , spawned "c1" "t1"
                        , changed
                        ]
                    doneBy child =
                        OfWorkgraph
                            (HandedBack (runId child) Nothing (Finished (oneLine "PR #1") Routine))
                    tried events = nameAt <$> replay tenXGraph (logOf (byUser TenX :| events))
                map
                    (tried . (begun <>))
                    [ [spawned "c2" "t2"]
                    , [OfWorkgraph (Spawning (refTo "t2"))]
                    , [built "breakdown", doneBy "c1"]
                    ,
                        [ built "breakdown"
                        , doneBy "c1"
                        , brokenInto (plainTask "t3" [])
                        , spawned "c3" "t3"
                        ]
                    ]
                    `shouldBe` [ Left (TaskHeld (TaskId "t2"))
                               , Left (TaskHeld (TaskId "t2"))
                               , Right (Just "breakdown")
                               , Right (Just "engineers")
                               ]

        it "spends no plan round: an 11th round is refused, a plan change is not" $
            atName <$> afterTenAdjusts [changed]
                `shouldBe` Right (Just (StateName "gather"))

    it "takes questions back to present, then confirm again" $
        map
            (fmap atName . engineerAt Balanced)
            [ toConfirm <> [stepTook ConfirmQuestions]
            , toConfirm <> [stepTook ConfirmQuestions, stepTook PresentDone]
            ]
            `shouldBe` [Right (Just (StateName "present")), Right (Just (StateName "confirm"))]

    it
        "refuses an 11th adjusted plan's correction at Balanced: ten plan rounds, then a stop"
        $ ( atName <$> afterTenAdjusts []
          , outOf "Plan rounds" 10 (afterTenAdjusts adjustedOnce)
          )
            `shouldBe` (Right (Just (StateName "confirm")), True)

    it
        "refuses a 21st question at Balanced until extended, which leaves Plan rounds alone"
        $ do
            let questioned n = concat (replicate n [stepTook ConfirmQuestions, stepTook PresentDone])
                extended = questioned 20 <> [OfEngine (Extended "the user goes on")] <> questioned 20
            ( outOf "Questions" 20 (afterTenAdjusts (questioned 21))
                , atName <$> afterTenAdjusts extended
                , outOf "Plan rounds" 10 (afterTenAdjusts (extended <> adjustedOnce))
                )
                `shouldBe` (True, Right (Just (StateName "confirm")), True)

    for_ [minBound .. maxBound] $ \fuel ->
        it
            ( "still folds a stored refine skip, of an own plan or a settled one, straight to present, at "
                <> show fuel
            )
            $ [ atName <$> planned principal fuel [skipOf "refine"]
              | principal <- [ByUser OwnPr, settled]
              ]
                `shouldBe` replicate 2 (Right (Just (StateName "present")))

    it "refuses a new refine skip, of an own plan or a settled one, above Low" $
        [ pastPlan principal fuel (Took mempty (skipOf "refine"))
        | principal <- [ByUser OwnPr, settled]
        , fuel <- [minBound .. maxBound]
        ]
            `shouldBe` (concat . replicate 2)
                [Right (), Left (NotSkippable "refine"), Left (NotSkippable "refine")]

    it "refuses a new refine run at Low, which always skips it" $
        pastPlan (ByUser OwnPr) Low (Took mempty (runOf "refine"))
            `shouldSatisfy` refusedNoEdge

    for_ [minBound .. maxBound] $ \fuel ->
        it
            ( "refuses a new first refine pass at skip_refine, which only a stored log implies the run of, at "
                <> show fuel
            )
            $ pastPlan (ByUser OwnPr) fuel (stepTook SimplifyPlanDone)
                `shouldSatisfy` refusedNoEdge

    it
        "folds a stored first refine pass at skip_refine as its implied run, as a log from before the skip did"
        $ atName <$> planned (ByUser OwnPr) Balanced [outcome SimplifyPlanDone]
            `shouldBe` Right (Just (StateName "generalize_plan"))
  where
    toConfirm = take 14 happyPath
    -- The engineer's run at its 11th confirm, ten plans adjusted, then these events.
    afterTenAdjusts events =
        engineerAt Balanced $
            concat (replicate 10 (toConfirm <> adjustedOnce)) <> toConfirm <> events
    adjustedOnce = [stepTook ConfirmAdjusted, stepTook (AdjustDone (corrected "fewer files"))]
    settled =
        ByRole (Parent (runId "p1") (InFan (Tasked (TaskId "t1")))) OwnPr ParentDecided
    -- The engineer's run past its plan's done, then these outcomes.
    planned principal fuel outcomes =
        replay g . logOf $
            OfEngine (Started (startOf Engineer principal)) :| fuelSet fuel
                : take 8 happyPath <> map (Took mempty) outcomes
    -- This new event right past its plan's done, checked as a skip.
    pastPlan principal fuel event =
        planned principal fuel [] >>= \state -> skipRefused g state 9 event

{- | The 10x's rounds: a round task keeps its PR open, the merge ends the run
or loops back to gather for the next round, with fresh budgets.
-}
tenXRounds :: Spec
tenXRounds = describe "the 10x's rounds" $ do
    it
        "keeps an engineer's child run in the ledger while it runs or asks up, until it hands back its end"
        $ do
            let asking = OfWorkgraph (HandedBack (runId "c1") Nothing (AsksUp (QId run 1)))
                ledgerAfter events =
                    ledger
                        tenXGraph
                        ( tenXAt
                            (plainTask "t1" [] :| [])
                            (OfWorkgraph (Spawned (childOf "c1" "t1")) : events)
                        )
            map
                ledgerAfter
                [ []
                , [asking]
                ,
                    [ OfWorkgraph
                        (HandedBack (runId "c1") Nothing (Finished (oneLine "READY") Routine))
                    ]
                ]
                `shouldBe` [ [Open (RunChild (runId "c1")) (AgentRole "engineer")]
                           , [Open (RunChild (runId "c1")) (AgentRole "engineer")]
                           , []
                           ]

    for_ [minBound .. maxBound] $ \fuel ->
        it ("lets a round on an existing PR skip ready at " <> show fuel) $
            (.at) <$> engineerRun (ByRole parent (RoundOn pr) ChildConfirms) fuel
                `shouldBe` Right Out

    for_ [Balanced, Max] $ \fuel ->
        it ("refuses an ordinary task's skip of ready at " <> show fuel) $
            engineerRun (ByRole parent OwnPr ChildConfirms) fuel
                `shouldBe` Left (NotSkippable "ready")

    it "triages the run's gaps once its tasks merged by merge done" $
        atName
            <$> tenXRun
                (settled (plainTask "t1" []) (Merged pr) <> [stepTook (MergeDone engineers pr)])
            `shouldBe` Right (Just (StateName "gaps"))

    it "ends a run whose tasks merged by merge done, then gaps done" $
        (.at)
            <$> tenXRun
                ( settled (plainTask "t1" []) (Merged pr)
                    <> [stepTook (MergeDone engineers pr), stepTook GapsDone]
                )
            `shouldBe` Right Out

    it "ends a run whose tasks are only kept by merge done, then gaps done" $
        (.at)
            <$> tenXRun
                (settled onPr (Kept pr) <> [stepTook (MergeDone engineers pr), stepTook GapsDone])
            `shouldBe` Right Out

    it "goes back to gather at a fresh round by next_round" $
        fmap (\state -> (atName state, Map.map length state.rounds)) (tenXRun round1)
            `shouldBe` Right
                ( Just (StateName "gather")
                , Map.fromList [("gather", 1), ("plan", 1), ("round", 2)]
                )

    it "confirms a round's plan, and plans anew at the next round" $
        map (fmap (.agreed) . tenXRun) [toRound1Engineers, round1]
            `shouldBe` [Right PlanAgreed, Right NothingAgreed]

    it
        "rules on a child's Stuck question once the round's plan is confirmed, its retry spent, and refuses its forward to the user"
        $ do
            -- Past the interview's questions 1 to 60.
            let again = QId run 102
                spentRetry = toRound1Engineers <> retrySpent (QId run 101) again
                ruled = void (tenXRun (spentRetry <> [OfQuestion (RuledOn again retry)]))
                forward = tenXRun spentRetry >>= (`forwardRefused` again)
            [ruled, forward]
                `shouldBe` [Right (), Left (NotAllowed (ConfirmedRules again Ask.Stuck))]

    it "starts both gather budgets afresh in the next round" $ do
        let spentAgain = round1 <> spent 61
        tenXRun spentAgain `shouldSatisfy` isRight
        tenXRun (spentAgain <> interviewed [askAt 121])
            `shouldSatisfy` outOf "Interview questions" 60

    it "spawns the next round's task, added under a fresh id" $
        atName
            <$> tenXRun
                (round1 <> agreedOn "t1r2" <> [OfWorkgraph (Spawned (childOf "c2" "t1r2"))])
            `shouldBe` Right (Just (StateName "engineers"))

    it "refuses the next round's task under the id of the round before's" $
        tenXRun (round1 <> agreedOn "t1")
            `shouldBe` Left (FanRefused (Task.Taken t1 106))

    it "refuses to keep an ordinary task's PR" $
        tenXRun
            ( toEngineers (plainTask "t1" [])
                <> [OfWorkgraph (TaskMoved (refTo "t1") (Kept pr))]
            )
            `shouldBe` Left (FanRefused (Task.NotARound t1))

    it "refuses to keep a PR other than the round's own" $
        tenXRun
            ( toEngineers onPr
                <> [OfWorkgraph (TaskMoved (refTo "t1") (Kept (Url "https://pr/2")))]
            )
            `shouldBe` Left (FanRefused (Task.NotItsRound t1 pr))

    it "goes back to the fan-out for a task added at the merge, and spawns it" $ do
        let added =
                settled (plainTask "t1" []) (Merged pr)
                    <> [OfWorkgraph (TaskAdded 1 (plainTask "fix" []))]
        atName <$> tenXRun added `shouldBe` Right (Just (StateName "engineers"))
        atName <$> tenXRun (added <> [OfWorkgraph (Spawned (childOf "c2" "fix"))])
            `shouldBe` Right (Just (StateName "engineers"))

    it "refuses a park of a merged task" $
        tenXRun
            ( toEngineers (plainTask "t1" [])
                <> [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                   , OfWorkgraph (TaskMoved (refTo "t1") (Merged pr))
                   , OfWorkgraph (TaskMoved (refTo "t1") (Parked "out of scope" Nothing))
                   ]
            )
            `shouldBe` Left (FanRefused (Task.TaskMerged t1 pr))
  where
    pr = Url "https://pr/1"
    t1 = TaskId "t1"
    parent = Parent (runId "p1") (InFan (Tasked t1))
    engineerRun principal fuel =
        replay g . logOf $
            OfEngine (Started (startOf Engineer principal)) :| fuelSet fuel
                : take (length happyPath - 2) happyPath
                    <> [stepTook (ReadySkipped pr), stepTook GapsDone]
    tenXRun = replayFlow TenX tenXGraph . (fuelSet Balanced :)
    -- A next round agreed on this task, added at its breakdown.
    agreedOn task =
        spawnedIn "gather"
            <> [stepTook ResearchHandedBack]
            <> confirmed
            <> [ OfWorkgraph (TaskAdded 0 (roundTask task "https://pr/1"))
               , stepTook (BreakdownDone engineers TasksAdded)
               ]
    planned = confirmed <> [brokenInto onPr]
    confirmed =
        toPlan
            <> [stepTook (PlanDone "p")]
            <> map (Took mempty) refined
            <> [stepTook ConfirmConfirmed]
    onPr = roundTask "t1" "https://pr/1"
    toEngineers task =
        [ OfEngine (Overridden (StateName "breakdown") "the plan is agreed")
        , brokenInto task
        ]
    settled task moved =
        toEngineers task
            <> finishedAs moved
    -- t1's child ran and handed back, and the task moved so.
    finishedAs moved =
        [ OfWorkgraph (Spawned (childOf "c1" "t1"))
        , OfWorkgraph
            (HandedBack (runId "c1") Nothing (Finished (oneLine "READY") Routine))
        , OfWorkgraph (TaskMoved (refTo "t1") moved)
        ]
    -- The first round spends Balanced's 10 researchers and 60 questions, then loops.
    round1 =
        toRound1Engineers
            <> finishedAs (Kept pr)
            <> [stepTook (MergeNextRound engineers)]
    toRound1Engineers = spent 1 <> [stepTook ResearchHandedBack] <> planned
    -- Balanced's 10 researchers, all but one handed back before the round ends, and 60 questions.
    spent from =
        concat (replicate 10 (spawnedIn "gather"))
            <> replicate 9 (stepTook ResearchHandedBack)
            <> interviewed (map askAt [from .. from + 59])
    askAt n = asksAt (StateName "interview") "a question" (QId run n) Fact Itself

-- | The ask events, on the engineer flow's graph: they never move the run.
questions :: Spec
questions = describe "questions" $ do
    it
        "keeps a question pending, oldest first, until it is ruled on or its answer comes down"
        $ map (\pending -> (pending.asking.question.qid, pending.waits)) . (.pending)
            <$> engineerAt
                Balanced
                [ ask 3 Design
                , ask 1 Design
                , ask 2 Pick
                , ask 4 Design
                , OfQuestion (RuledOn (q 2) proposal)
                , OfQuestion (Forwarded (q 1) TheUser)
                , OfQuestion (Forwarded (q 4) TheUser)
                , answeredHere (q 4) yes TheUser
                ]
            `shouldBe` Right [(q 3, ForTriage), (q 1, ForAnswer)]

    it "keeps a parked question open, parked and why, until an answer closes it" $ do
        let parkedQ =
                [ ask 1 Design
                , OfQuestion (Forwarded (q 1) TheUser)
                , OfQuestion (QuestionParked (q 1) (oneLine "after the release"))
                ]
        map (\pending -> (pending.asking.question.qid, pending.waits)) . (.pending)
            <$> engineerAt Balanced parkedQ
            `shouldBe` Right [(q 1, ForLater (oneLine "after the release"))]
        (.pending)
            <$> engineerAt Balanced (parkedQ <> [answeredHere (q 1) yes TheUser])
            `shouldBe` Right []

    it "refuses a ruling or a forward of a parked question: only its answer is left" $
        map
            ( \closing ->
                engineerAt
                    Balanced
                    [ ask 1 Design
                    , OfQuestion (Forwarded (q 1) TheUser)
                    , OfQuestion (QuestionParked (q 1) (oneLine "later"))
                    , closing
                    ]
            )
            [OfQuestion (RuledOn (q 1) proposal), OfQuestion (Forwarded (q 1) TheUser)]
            `shouldBe` replicate 2 (Left (IsParked (q 1)))

    it "keeps an Other reply apart from a chosen one" $
        map
            ( \reply ->
                fmap (.given) . (.answers)
                    <$> engineerAt
                        Balanced
                        [ ask 1 Design
                        , OfQuestion (Forwarded (q 1) TheUser)
                        , answeredHere (q 1) reply TheUser
                        ]
            )
            [yes, Other "a new request"]
            `shouldBe` [Right [yes], Right [Other "a new request"]]

    it
        "keeps the run at its step while a question waits, the step named in the log (law Resume)"
        $ ( (.at)
                <$> engineerAt Balanced [ask 1 Design, OfQuestion (Forwarded (q 1) TheUser)]
          , map (.asking.step) . (.pending)
                <$> engineerAt Balanced [ask 1 Design]
          )
            `shouldBe` ( (.at) <$> engineerAt Balanced []
                       , Right [StateName "implement"]
                       )

    it "keeps every pending question, forwarded or not, at a stop" $
        map (\p -> (p.asking.question.qid, p.waits)) . (.pending)
            <$> engineerAt
                Balanced
                [ ask 1 Design
                , OfQuestion (Forwarded (q 1) TheUser)
                , ask 2 Pick
                , OfEngine (Stopped halt)
                ]
            `shouldBe` Right [(q 1, ForAnswer), (q 2, ForTriage)]

    it "refuses a ruling where the run's row forwards" $
        engineerAt Balanced [ask 1 Design, OfQuestion (RuledOn (q 1) proposal)]
            `shouldBe` Left (NotAllowed (MayNotRule (q 1) Role.Lead Design))

    it
        "rules on a question its row forwards once the plan is confirmed, and refuses its forward to the user"
        $ [ void (confirmedAsk [OfQuestion (RuledOn (q 1) proposal)])
          , confirmedAsk [] >>= (`forwardRefused` q 1)
          ]
            `shouldBe` [Right (), Left (NotAllowed (ConfirmedRules (q 1) Design))]

    it "replays an old log's forward to the user after the plan was confirmed" $
        map (.waits) . (.pending)
            <$> confirmedAsk [OfQuestion (Forwarded (q 1) TheUser)]
            `shouldBe` Right [ForAnswer]

    it "still forwards a confirmed child run's question to its parent" $
        map (.waits) . (.pending)
            <$> engineerOf
                underParent
                (toSlice <> [ask 1 Design, OfQuestion (Forwarded (q 1) parent)])
            `shouldBe` Right [ForAnswer]

    it
        "rules in a run under a parent on what the plan settles, whoever asked it, at any step"
        $ [ map (.qid) . (.rulings)
                <$> engineerOf underParent (before <> [put] <> after <> [ruledWith planLine])
          | kind <- [Design, Ask.Scope]
          , from <- [Itself, Subagent (AgentRole "implementer")]
          , let put = asksAt (StateName "implement") "a question" (q 1) kind from
          , (before, after) <- [(toSlice, []), ([], toSlice)]
          ]
            `shouldBe` replicate 8 (Right [q 1])

    it "refuses a ruling on what the plan settles that names no event settling it" $
        [ void (engineerOf underParent [ask 1 kind, ruledWith basis])
        | kind <- [Design, Ask.Scope]
        , basis <- [Nothing, Just (Obvious (oneLine "the plan says so"))]
        ]
            `shouldBe` [ Left (NotAllowed (NoBasis (q 1) kind))
                       | kind <- [Design, Ask.Scope]
                       , _ <- [1 .. 2 :: Int]
                       ]

    it
        "refuses a question's own line as what settles it, whatever id names the line"
        $ [ void . replay g $
                NonEmpty.appendList
                    (logOf (OfEngine (Started (startOf Engineer underParent)) :| [fuelSet Balanced]))
                    [ (line 2 (asksAt (StateName "implement") "a question" qid Design from)) {source}
                    , line 3 (OfQuestion (RuledOn qid proposal {basis = Just (AnsweredBy basis)}))
                    ]
          | (qid, from, source, ids) <-
                [
                    ( q 2
                    , Subagent (AgentRole "implementer")
                    , Hook (Digest "d1")
                    , [Hashed (Digest "d1"), Numbered run 2]
                    )
                ,
                    ( QId (runId "c1") 7
                    , ChildRun (runId "c1")
                    , Cli
                    , [Numbered run 2, Numbered (runId "c1") 7]
                    )
                ]
          , basis <- ids
          ]
            `shouldBe` [ Left (NotAllowed (NoBasis qid Design))
                       | qid <- [q 2, QId (runId "c1") 7]
                       , _ <- [1 .. 2 :: Int]
                       ]

    it
        "still takes a question's own line as the basis where no event has to settle it"
        $ map
            ( \basis -> void (engineerAt Balanced (toSlice <> [ask at Design, ruledAt at basis]))
            )
            [Nothing, Just (AnsweredBy (Numbered run at))]
            `shouldBe` replicate 2 (Right ())

    it
        "refuses a ruling on a Design or Scope question with no parent run to see it, whatever its basis"
        $ [ void (engineerOf principal (steps <> [ask 1 kind, ruledWith basis]))
          | (principal, steps) <-
                [(ByUser OwnPr, []), (ByCaller OwnPr, []), (ByCaller OwnPr, toSlice)]
          , kind <- [Design, Ask.Scope]
          , basis <- [Nothing, planLine]
          ]
            `shouldBe` [ Left (NotAllowed (MayNotRule (q 1) Role.Lead kind))
                       | _ <- [1 .. 3 :: Int]
                       , kind <- [Design, Ask.Scope]
                       , _ <- [1 .. 2 :: Int]
                       ]

    it
        "refuses a child run's ruling on a Security question, asked so or raised to it"
        $ [ void (engineerOf underParent (raised <> [ruledWith planLine]))
          | raised <-
                [[ask 1 Security], [ask 1 Design, OfQuestion (RetaggedSecurity (q 1))]]
          ]
            `shouldBe` replicate
                2
                (Left (NotAllowed (MayNotRule (q 1) Role.Lead Security)))

    it
        "refuses a forward of a question the run's row must answer, so no Fact climbs"
        $ engineerAt Balanced [ask 1 Fact, OfQuestion (Forwarded (q 1) TheUser)]
            `shouldBe` Left (NotAllowed (MustAnswer (q 1) Role.Lead Fact))

    it "refuses a ruling on a question retagged Security that names no basis" $
        replayFlow
            TenX
            g
            [ ask 1 Design
            , OfQuestion (RetaggedSecurity (q 1))
            , OfQuestion (RuledOn (q 1) proposal)
            ]
            `shouldBe` Left (NotAllowed (NoBasis (q 1) Security))

    it
        "refuses a ruling whose basis names no line this run logged, and takes another run's line"
        $ map
            ( \basis ->
                void
                    . replay g
                    . NonEmpty.appendList asked
                    $ [ line 3 (OfQuestion (RuledOn (q 1) (proposal {basis = Just (AnsweredBy basis)})))
                      ]
            )
            [ Numbered run 1
            , Hashed (Digest "d1")
            , Numbered (runId "p1") 9
            , Numbered run 9
            , Hashed (Digest "00000000deadbeef")
            ]
            `shouldBe` [ Right ()
                       , Right ()
                       , Right ()
                       , Left (UnknownBasis (q 1) (Numbered run 9))
                       , Left (UnknownBasis (q 1) (Hashed (Digest "00000000deadbeef")))
                       ]

    it "refuses a forward to another than whoever started the run" $
        engineerAt Balanced [ask 1 Design, OfQuestion (Forwarded (q 1) parent)]
            `shouldBe` Left (NotAbove (q 1) parent)

    it "refuses an answer to a question the run never forwarded" $
        engineerAt Balanced [ask 1 Design, answeredHere (q 1) yes TheUser]
            `shouldBe` Left (NotForwarded (q 1))

    it "refuses a retag once the question is forwarded" $
        engineerAt
            Balanced
            [ ask 1 Design
            , OfQuestion (Forwarded (q 1) TheUser)
            , OfQuestion (RetaggedSecurity (q 1))
            ]
            `shouldBe` Left (AlreadyForwarded (q 1))

    it "refuses an event on a question not pending" $
        engineerAt
            Balanced
            [ ask 1 Pick
            , OfQuestion (RuledOn (q 1) proposal)
            , OfQuestion (RuledOn (q 1) proposal)
            ]
            `shouldBe` Left (NotPending (q 1))

    it "refuses asking a pending question again" $
        engineerAt Balanced [ask 1 Pick, ask 1 Pick]
            `shouldBe` Left (AskedTwice (q 1))

    it "refuses asking a ruled question again, so a retried relay is ruled once" $
        engineerAt
            Balanced
            [ask 1 Pick, OfQuestion (RuledOn (q 1) proposal), ask 1 Pick]
            `shouldBe` Left (AskedTwice (q 1))

    it "takes an answer it holds again as no news, and refuses another" $ do
        let answered =
                [ ask 1 Design
                , OfQuestion (Forwarded (q 1) TheUser)
                , answeredHere (q 1) yes TheUser
                ]
        map
            (fmap (.answers) . engineerAt Balanced . (answered <>))
            [[], [answeredHere (q 1) yes TheUser]]
            `shouldBe` replicate
                2
                ( Right
                    [ State.Answer
                        (Question (q 1) Design (oneLine "a question"))
                        yes
                        (StateName "implement")
                        InAgentSession
                    ]
                )
        engineerAt Balanced (answered <> [answeredHere (q 1) (Chose "no") TheUser])
            `shouldBe` Left (AnsweredOtherwise (q 1) yes)

    it "an_answer_repeated_by_the_agent_keeps_who_decided_it" . hedgehog $ do
        decider <- forAll genDecider
        cover 40 "relayed or proven" (decider /= InAgentSession)
        state <-
            evalEither . engineerAt Balanced $
                [ ask 1 Design
                , OfQuestion (Forwarded (q 1) TheUser)
                , OfQuestion (Answered (q 1) yes TheUser decider)
                ]
        map (.decider) state.answers === [decider]
        append g state (line 100 (answeredHere (q 1) yes TheUser))
            === Right AlreadyLogged

    it "refuses asking an answered question again" $
        engineerAt
            Balanced
            [ ask 1 Design
            , OfQuestion (Forwarded (q 1) TheUser)
            , answeredHere (q 1) yes TheUser
            , ask 1 Design
            ]
            `shouldBe` Left (AskedTwice (q 1))

    it "every_ruling_is_in_show_and_in_the_handback" . hedgehog $ do
        (state, logged) <- forAll genAskLog
        let events = NonEmpty.toList logged
        let ruled = [(qid, ruling) | OfQuestion (RuledOn qid ruling) <- events]
            sent = Text.lines (handback "READY ref" state.run state.rulings)
        -- About 37% of runs: a 100-test run misses 15% on about 1 seed in 3 million.
        cover 15 "a ruling" (not (null ruled))
        map (\ruling -> (ruling.qid, ruling.proposal)) state.rulings === ruled
        for_ ruled $ \(qid, ruling) ->
            let parts =
                    qidText qid <> " "
                        : map oneLineText [ruling.answer, ruling.why, ruling.cost]
             in assert (any (\sentLine -> all (`Text.isInfixOf` sentLine) parts) sent)

    it "no_event_retags_security" . hedgehog $ do
        (state, logged) <- forAll genAskLog
        let events = NonEmpty.toList logged
        let security =
                Set.fromList $
                    [ asking.question.qid
                    | OfQuestion (Asked asking _) <- events
                    , asking.question.kind == Security
                    ]
                        <> [qid | OfQuestion (RetaggedSecurity qid) <- events]
            kinds =
                [ pending.asking.question.kind
                | pending <- state.pending
                , Set.member pending.asking.question.qid security
                ]
                    <> [ruling.kind | ruling <- state.rulings, Set.member ruling.qid security]
        -- About 10% of runs: a 100-test run misses 1% on about 1 seed in 40,000.
        cover
            1
            "a Security question ruled"
            (any (\ruling -> Set.member ruling.qid security) state.rulings)
        kinds === map (const Security) kinds

    it "every_ask_ends_answered_or_frozen_by_a_stop" . hedgehog $ do
        (asker, rungs) <- forAll genChain
        question <- forAll genQuestion
        rung0 <- evalMaybe (NonEmpty.nonEmpty rungs)
        let first = QId (NonEmpty.head rung0).run 1
        (logs, end) <- climb asker (Question first question.kind question.text) rungs
        -- About 13% of runs: a 100-test run misses 1% on about 1 seed in a million.
        cover 1 "stopped" (end == Halt)
        cover 10 "reached the user" (any (elem TheUser . forwardedTo) logs)
        cover
            10
            "ruled below the user"
            (any (\events -> not (null [qid | OfQuestion (RuledOn qid _) <- events])) logs)
        for_ (zip rungs logs) $ \(rung, events) -> do
            state <- evalEither (replay g (runLog rung events))
            -- A stop freezes the question where it stood, for a reopen.
            map (.asking.question.qid) state.pending === case end of
                Answer _ -> []
                Halt -> [first]
            -- An answer that came down, given again, is no news; another is refused.
            for_ [(qid, answer, by) | OfQuestion (Answered qid answer by _) <- events] $ \(qid, answer, by) -> do
                again <-
                    evalEither (replay g (runLog rung (events <> [answeredHere qid answer by])))
                (again.answers, again.pending) === (state.answers, state.pending)
                replay g (runLog rung (events <> [answeredHere qid (orNot answer) by]))
                    === Left (AnsweredOtherwise qid answer)
  where
    q = QId run
    yes = Chose "yes"
    orNot = \case
        Chose answer -> Chose (answer <> " or not")
        Other answer -> Other (answer <> " or not")
    ask n kind = asksAt (StateName "implement") "a question" (q n) kind Itself
    proposal =
        Proposal
            (oneLine "yes")
            (oneLine "reversible")
            (oneLine "an hour")
            Nothing
            Routine
    -- A question asked on a hook's line, after the run's own lines 0 and 1.
    asked =
        line 0 started
            :| [line 1 (fuelSet Balanced), (line 2 (ask 1 Pick)) {source = Hook (Digest "d1")}]
    parent = ParentRun (runId "p1")
    underParent = childLead.principal
    engineerOf principal events =
        replay g . logOf $
            OfEngine (Started (startOf Engineer principal)) :| fuelSet Balanced : events
    -- A line the run logged, whatever its log holds.
    planLine = Just (AnsweredBy (Numbered run 0))
    ruledWith = ruledAt 1
    ruledAt n basis = OfQuestion (RuledOn (q n) proposal {basis})
    -- The seq a line after 'toSlice' takes, after the run's own lines 0 and 1.
    at = fromIntegral (length toSlice) + 2
    forwardedTo events = [to | OfQuestion (Forwarded _ to) <- events]
    -- The engineer's own Design question once its plan is confirmed, then these lines.
    confirmedAsk closing =
        engineerAt Balanced (toSlice <> [ask 1 Design] <> closing)

halt :: Stop StopCause
halt = Stop (Gave Blocked) "no way on"

-- | The user's instructions in force and the needs owed to the user.
userFacts :: Spec
userFacts = describe "the user's instructions and needs" $ do
    it "keeps every instruction in force, by its seq" . hedgehog $ do
        told <- forAll (Gen.list (Range.linear 0 6) genRecorded)
        fmap (.instructions) (replayed (instructed told))
            === Right (Map.fromList (zip [1 ..] told))

    it "retires the replaced instruction, keeping the others" . hedgehog $ do
        told <- forAll (Gen.list (Range.linear 1 6) genRecorded)
        old <- forAll (Gen.integral (Range.linear 1 (fromIntegral (length told))))
        newer <- forAll genRecorded
        before <- evalEither ((.instructions) <$> replayed (instructed told))
        after <-
            evalEither $
                (.instructions)
                    <$> replayed (instructed told <> [OfNote (Instructed newer (Just old))])
        let n = fromIntegral (length told) + 1
        Map.lookup old after === Nothing
        Map.lookup n after === Just newer
        Map.delete n after === Map.delete old before

    it "refuses a replace of an instruction not in force no_active_instruction" $
        map
            replayed
            [ [OfNote (Instructed goal (Just 1))]
            ,
                [ OfNote (Instructed goal Nothing)
                , OfNote (Instructed rule (Just 1))
                , OfNote (Instructed goal (Just 1))
                ]
            , [OfNote (Noted "topic" "text" mempty Useful), OfNote (Instructed goal (Just 1))]
            ]
            `shouldBe` [ Left (NoActiveInstruction 1 GoalInstruction [])
                       , Left (NoActiveInstruction 1 GoalInstruction [2])
                       , Left (NoActiveInstruction 1 GoalInstruction [])
                       ]

    it "keeps a need open until its done, which closes it" $
        map
            (fmap (Map.keys . (.needs)) . replayed)
            [ [OfQuestion (UserNeeded need)]
            ,
                [ OfQuestion (UserNeeded need)
                , OfQuestion (UserNeeded need)
                , OfQuestion (UserNeededDone 1 Nothing)
                ]
            ]
            `shouldBe` [Right [1], Right [2]]

    it "refuses a done of a need not open no_open_need" $
        map
            replayed
            [ [OfQuestion (UserNeededDone 1 Nothing)]
            ,
                [ OfQuestion (UserNeeded need)
                , OfQuestion (UserNeededDone 1 Nothing)
                , OfQuestion (UserNeededDone 1 Nothing)
                ]
            ,
                [ OfNote (Noted "topic" "text" mempty Useful)
                , OfQuestion (UserNeededDone 1 Nothing)
                ]
            ]
            `shouldBe` [Left (NoOpenNeed 1 []), Left (NoOpenNeed 1 []), Left (NoOpenNeed 1 [])]

    it "takes a need's done after the run stopped" $
        (.needs)
            <$> replayed
                [ OfQuestion (UserNeeded need)
                , OfEngine (Stopped halt)
                , OfQuestion (UserNeededDone 1 Nothing)
                ]
            `shouldBe` Right Map.empty

    it "names the autonomous line in force, and none once a rule replaced it" $
        map
            (fmap autonomousNow . inChiefsRun)
            [ [OfNote (Instructed goal Nothing)]
            , [OfNote (Instructed goal Nothing), OfNote (Instructed autonomous Nothing)]
            , [OfNote (Instructed autonomous Nothing), OfNote (Instructed rule (Just 1))]
            ]
            `shouldBe` [Right Nothing, Right (Just 2), Right Nothing]

    describe "the autonomous mode" $ do
        it "ends its older line by a newer one, whatever the newer one replaces" $
            map
                (fmap (Map.keys . (.instructions)) . inChiefsRun)
                [ [OfNote (Instructed autonomous Nothing), OfNote (Instructed autonomous Nothing)]
                ,
                    [ OfNote (Instructed autonomous Nothing)
                    , OfNote (Instructed autonomous (Just 1))
                    ]
                ,
                    [ OfNote (Instructed rule Nothing)
                    , OfNote (Instructed autonomous Nothing)
                    , OfNote (Instructed autonomous (Just 1))
                    ]
                ]
                `shouldBe` [Right [2], Right [2], Right [3]]

        it "goes on when a goal, a scope or a permission names its line as replaced" $
            map
                ( \kind ->
                    inChiefsRun
                        [ OfNote (Instructed autonomous Nothing)
                        , OfNote (Instructed (Instruction kind (verbatim "stop it") Nothing) (Just 1))
                        ]
                )
                [GoalInstruction, ScopeInstruction, PermissionInstruction]
                `shouldBe` map
                    (\kind -> Left (NoActiveInstruction 1 kind []))
                    [GoalInstruction, ScopeInstruction, PermissionInstruction]

        it "is left out of what a wrong --replaces may name" $
            inChiefsRun
                [ OfNote (Instructed goal Nothing)
                , OfNote (Instructed autonomous Nothing)
                , OfNote (Instructed rule (Just 9))
                ]
                `shouldBe` Left (NoActiveInstruction 9 RuleInstruction [1])

        it "is refused in a run that is not chief's" $
            replayed [OfNote (Instructed autonomous Nothing)] `shouldBe` Left NotChiefsRun

        it "is not turned on again by a void" $
            map
                (modeAfterVoid 2)
                [ [OfNote (Instructed autonomous Nothing), OfNote (Instructed rule (Just 1))]
                , [OfNote (Instructed autonomous Nothing), OfNote (Instructed autonomous Nothing)]
                ]
                `shouldBe` [Left (RevivesMode 2 1), Left (RevivesMode 2 1)]

        it "ends by a void of its own line, and outlives a void of another" $
            map
                (modeAfterVoid 1)
                [ [OfNote (Instructed autonomous Nothing)]
                , [OfNote (Instructed goal Nothing), OfNote (Instructed autonomous Nothing)]
                ]
                `shouldBe` [Right Nothing, Right (Just 2)]

        it "replays a logged void that turned it on again" $
            autonomousNow
                <$> inChiefsRun
                    [ OfNote (Instructed autonomous Nothing)
                    , OfNote (Instructed rule (Just 1))
                    , OfEngine (Voided 2 "logged in error")
                    ]
                `shouldBe` Right (Just 1)

        it
            "one_mode_line: whatever instructions and voids chief's run is given, at most one mode line is in force"
            . hedgehog
            $ do
                begun <- evalEither (replay g (chiefsLog []))
                tried <- forAll (genTelling begun)
                let states = [after | (_, _, Right after) <- attempts begun tried]
                cover 20 "a newer mode line" $
                    or
                        [ isJust (autonomousNow before)
                        | (before, OfNote (Instructed told _), Right _) <- attempts begun tried
                        , told.kind == AutonomousInstruction
                        ]
                filter ((> 1) . length) (map modeLines states) === []

        it
            "no_void_turns_it_on: after a void the mode's line in force is the one before, or none"
            . hedgehog
            $ do
                begun <- evalEither (replay g (chiefsLog []))
                tried <- forAll (genTelling begun)
                let voids =
                        [ (before, n, taken)
                        | (before, OfEngine (Voided n _), taken) <- attempts begun tried
                        ]
                    refusedOf kind =
                        or
                            [ ((.kind) <$> Map.lookup n before.instructions) == Just kind
                            | (before, n, Left (RevivesMode _ _)) <- voids
                            ]
                cover 5 "a void of the rule that ended it" (refusedOf RuleInstruction)
                cover 5 "a void of its newer line" (refusedOf AutonomousInstruction)
                cover 20 "a void taken" (or [True | (_, _, Right _) <- voids])
                for_ voids $ \(before, _, taken) ->
                    for_ taken $ \after ->
                        assert (autonomousNow after `elem` [autonomousNow before, Nothing])

    describe "the roadmap" $ do
        it "holds an item once it is added" $
            Roadmap.items . (.roadmap) <$> replayed [Roadmap Roadmap.added]
                `shouldBe` Right [Roadmap.itemOf Roadmap.lower]

        it "tells a run that takes an item which line of which run added it" $
            fmap (map (.source) . (.adds))
                . (`Roadmap.take` Roadmap.emptyRoadmap)
                . (.roadmap)
                <$> replayed [Roadmap Roadmap.added]
                `shouldBe` Right (Right [Roadmap.TakenFrom (EventRef run 1)])

        it "refuses an event the roadmap does not take" $
            void (inChiefsRun [Roadmap Roadmap.added, Roadmap Roadmap.leftOpenThere])
                `shouldBe` Left (RoadmapRefused (Roadmap.NoPr Roadmap.lower))

        it "takes chief's own facts in chief's run alone" $
            map
                (void . replayed . (Roadmap Roadmap.added :) . pure . Roadmap)
                [Roadmap.leftOpenThere, Roadmap.seenMerged]
                `shouldBe` [Left NotChiefsRun, Left NotChiefsRun]

        it
            "chiefs_facts_in_chiefs_run: a roadmap chief's run takes whole, another run takes up to chief's first own fact"
            . hedgehog
            $ do
                most <- forAll (Gen.int (Range.linear 1 12))
                events <- forAll (take most . (.events) <$> Roadmap.genAccepted)
                flow <- forAll (Gen.filter (/= Leads Fleet) genRunFlow)
                let anyRuns event = Roadmap.loggedBy (Roadmap.roadmapEventType event) == Roadmap.AnyRun
                    edits = all anyRuns events
                cover 5 "edits alone" (edits && not (null events))
                cover 20 "a fact of chief's own" (not edits)
                void (inChiefsRun (map Roadmap events)) === Right ()
                void (replayedAs flow (map Roadmap events))
                    === if edits then Right () else Left NotChiefsRun

        it
            "mode_leaves_the_roadmap: chief's log folds to one roadmap with the mode's lines and without them"
            . hedgehog
            $ do
                events <- forAll ((.events) <$> Roadmap.genAccepted)
                logged <- forAll (chiefsLog <$> genSwitching events)
                let ofRoadmap told = case told.event of Roadmap _ -> True; _ -> False
                    begun = NonEmpty.head logged
                    lines' = NonEmpty.tail logged
                    foldedRoadmap = fmap (.roadmap) . replay g . (begun :|)
                cover 40 "an item's line after one of the mode's" $
                    any ofRoadmap (dropWhile ofRoadmap lines')
                switched <- evalEither (foldedRoadmap lines')
                -- Each line keeps its seq, which the roadmap holds of an item's first.
                foldedRoadmap (filter ofRoadmap lines') === Right switched

        it "takes no event after a stop" $
            void (replayed [OfEngine (Stopped halt), Roadmap Roadmap.added])
                `shouldBe` Left (Barred run (AfterStop halt))

        it "warns of a refusal through a sighting, until the next edit" $
            map
                ( fmap (.refused)
                    . inChiefsRun
                    . ([Roadmap Roadmap.added, OfEngine (Refused warned)] <>)
                )
                [[Roadmap Roadmap.seenMerged], [Roadmap Roadmap.addedUpper]]
                `shouldBe` [Right (Just warned), Right Nothing]

    it
        "keeps each note's and artifact's tier, the latest retier winning, after a stop too"
        $ (.tiers)
            <$> replayed
                [ OfNote (Noted "traps" "cold cache" mempty Core)
                , OfNote (ArtifactLogged doc Nothing Nothing mempty Archive)
                , OfNote (Retiered 1 (Ranked Archive BySorting))
                , OfEngine (Stopped halt)
                , OfNote (Retiered 1 (Ranked Useful BySorting))
                , OfNote (Retiered 2 (Ranked Archive BySorting))
                ]
            `shouldBe` Right (Map.fromList [(1, Useful), (2, Archive)])

    it "takes an old log's move of its newest plan off core, and no new one" $ do
        path <- maybe (fail "no path") pure (Registry.absPath "/p.md")
        let plan = Registry.File (register Registry.Plan path "plan").file
            logged = logOn ownFlow [OfNote (ArtifactLogged plan Nothing Nothing mempty Core)]
            move = line 2 (OfNote (Retiered 1 (Ranked Archive BySorting)))
        fmap (.tiers) (replay g (logged <> pure move))
            `shouldBe` Right (Map.singleton 1 Archive)
        (replay g logged >>= \state -> void (appendTo g state logged move))
            `shouldBe` Left (TierRefused 1 (pure NewestPlan) Archive)

    it "refuses a retier of a seq that logged no live line to move unknown_item" $
        map
            ( either (\case UnknownItem _ n _ -> Just n; _ -> Nothing) (const Nothing)
                . replayed
            )
            [ [OfNote (Retiered 1 (Ranked Core BySorting))]
            , [OfQuestion (UserNeeded need), OfNote (Retiered 1 (Ranked Core BySorting))]
            ,
                [ OfNote (Noted "traps" "cold cache" mempty Core)
                , OfEngine (Voided 1 "wrong run")
                , OfNote (Retiered 1 (Ranked Core BySorting))
                ]
            ]
            `shouldBe` [Just 1, Just 1, Just 1]

    it
        "retier_moves_only_its_item: the latest retier of a live item wins, and nothing else changes"
        . hedgehog
        $ do
            logged <- forAll (genAccepted >>= ContextRun.asking)
            let events = map (.event) (toList logged)
            cover 5 "a retier logged" (or [True | OfNote Retiered {} <- events])
            state <- evalEither (replay g logged)
            cover 20 "an item to retier" (not (Map.null state.tiers))
            for_ (nonEmpty (Map.keys state.tiers)) $ \items -> do
                n <- forAll (Gen.element items)
                moves <- forAll (Gen.integral (Range.linear 1 3))
                -- Each move is drawn from what the line may take once the last one is made.
                let retier (before, _) seq' = do
                        movable <- evalMaybe (movableAt before n)
                        tier <- forAll (Gen.element (tiersFor movable))
                        after <-
                            evalEither
                                (append g before (line seq' (OfNote (Retiered n (Ranked tier BySorting)))))
                        case after of
                            Appended moved -> pure (moved, Just tier)
                            AlreadyLogged -> failure
                (after, latest) <-
                    foldM retier (state, Nothing) (take moves [(NonEmpty.last logged).seq + 1 ..])
                after.tiers === maybe id (Map.insert n) latest state.tiers
                after {memory = state.memory, seen = state.seen, refused = state.refused}
                    === state

    it
        "retier_of_no_item_is_refused: a seq no live note, artifact or instruction has is refused unknown_item"
        . hedgehog
        $ do
            logged <- forAll (genAccepted >>= ContextRun.asking)
            state <- evalEither (replay g logged)
            n <-
                forAll
                    (Gen.filter (`Map.notMember` state.tiers) (Gen.integral (Range.linear 0 200)))
            tier <- forAll Gen.enumBounded
            append
                g
                state
                ( line
                    ((NonEmpty.last logged).seq + 1)
                    (OfNote (Retiered n (Ranked tier BySorting)))
                )
                === Left (UnknownItem state.run n (Map.keys state.instructions))

    it
        "retier_takes_what_the_line_may: a current goal is never useful, only a fleet's goal is archived, and each stays in force"
        . hedgehog
        $ do
            flow <- forAll (Gen.frequency [(2, pure (Leads Fleet)), (1, genRunFlow)])
            let anyGoal =
                    (\(Instruction _ text about) -> Instruction GoalInstruction text about)
                        <$> genInstruction
            told <-
                forAll (Gen.nonEmpty (Range.linear 1 6) (Gen.choice [genRecorded, anyGoal]))
            (n, instruction) <- forAll (Gen.element (NonEmpty.zip (1 :| [2 ..]) told))
            tier <- forAll Gen.enumBounded
            let goals = [seq' | (seq', i) <- zip [1 ..] (toList told), i.kind == GoalInstruction]
                isGoal = instruction.kind == GoalInstruction
                isCurrent = isGoal && n == maximum (n : goals)
                taken = case tier of
                    Core -> True
                    Useful -> not isCurrent
                    Archive -> isGoal && flow == Leads Fleet
            cover 3 "a fleet goal archived" (taken && tier == Archive)
            cover 3 "a current goal refused useful" (isCurrent && tier == Useful)
            before <- evalEither (replayedAs flow (instructed (toList told)))
            case replayedAs
                flow
                (instructed (toList told) <> [OfNote (Retiered n (Ranked tier BySorting))]) of
                Right after -> do
                    taken === True
                    after.instructions === before.instructions
                    after.tiers === Map.insert n tier before.tiers
                Left (TierRefused refused _ to) -> (taken, refused, to) === (False, n, tier)
                Left other -> annotateShow other >> failure

    it "moves an archived goal back, and drops a replaced one's tier" $
        map
            (fmap (.tiers) . replayedAs (Leads Fleet))
            [
                [ OfNote (Instructed goal Nothing)
                , OfNote (Retiered 1 (Ranked Archive BySorting))
                , OfNote (Retiered 1 (Ranked Core BySorting))
                ]
            ,
                [ OfNote (Instructed goal Nothing)
                , OfNote (Retiered 1 (Ranked Archive BySorting))
                , OfNote (Instructed goal (Just 1))
                ]
            ]
            `shouldBe` [Right (Map.singleton 1 Core), Right (Map.singleton 3 Core)]

    it "replays a fleet goal archived, then useful, then core" $
        (.tiers)
            <$> replayedAs
                (Leads Fleet)
                [ OfNote (Instructed goal Nothing)
                , OfNote (Retiered 1 (Ranked Archive BySorting))
                , OfNote (Retiered 1 (Ranked Useful BySorting))
                , OfNote (Retiered 1 (Ranked Core BySorting))
                ]
            `shouldBe` Right (Map.singleton 1 Core)

    it "refuses useful for a goal that a newer goal's archiving made current again" $
        replayedAs
            (Leads Fleet)
            [ OfNote (Instructed goal Nothing)
            , OfNote (Instructed goal Nothing)
            , OfNote (Retiered 1 (Ranked Useful BySorting))
            , OfNote (Retiered 2 (Ranked Archive BySorting))
            , OfNote (Retiered 1 (Ranked Core BySorting))
            , OfNote (Retiered 1 (Ranked Useful BySorting))
            ]
            `shouldBe` Left (TierRefused 1 (pure CurrentFleetGoal) Useful)

    it
        "a_retier_and_its_way_back_change_nothing: where both are accepted the run is as before, and the same tier twice equals once"
        . hedgehog
        $ do
            (flow, events) <- forAll genMoved
            before <- evalEither (replayedAs flow events)
            for_ (nonEmpty (ContextRun.movesIn before)) $ \moves -> do
                move <- forAll (Gen.element moves)
                (n, tier) <- case move of
                    OfNote (Retiered n (Ranked tier BySorting)) -> pure (n, tier)
                    other -> annotateShow other >> failure
                was <- evalMaybe (Map.lookup n before.tiers)
                once <- evalEither (replayedAs flow (events <> [move]))
                let back =
                        replayedAs flow (events <> [move, OfNote (Retiered n (Ranked was BySorting))])
                    twice = replayedAs flow (events <> [move, move])
                cover 20 "a tier changed, then changed back" (tier /= was && isRight back)
                for_ back $ \after -> unseen after === unseen before
                -- An archived goal moved to useful may be current again, so not useful twice.
                cover 50 "the same tier taken twice" (isRight twice)
                for_ twice $ \after -> unseen after === unseen once

    -- 100 runs miss a cover on some seeds.
    modifyMaxSuccess (const 400)
        . it
            "a_printed_void_fix_replays: each void it names is taken in turn, and the target is gone"
        . hedgehog
        $ do
            (flow, events) <- forAll genMoved
            target <-
                forAll . Gen.choice $
                    Gen.integral (Range.linear 1 (fromIntegral (length events)))
                        : [pure 3 | chained `isPrefixOf` events]
            let gone = printedVoids flow events target
            cover 10 "one line in the way" (length gone == 2)
            cover 5 "more lines in the way" (length gone > 2)
            cover
                1
                "a line in the way whose own void needs a newer one first"
                (chained `isPrefixOf` events && target == 3)
            NonEmpty.last gone === target
            after <- evalEither (voidedInTurn flow events (toList gone))
            kept <-
                evalMaybe . nonEmpty $
                    NonEmpty.filter ((`notElem` gone) . (.seq)) (logOn flow events)
            (unseen <$> replay g kept) === Right (unseen after)

    it "voids a line with every move and replacement in its way, newest first" $
        [ (NonEmpty.toList voids, (.tiers) <$> voidedInTurn flow events (toList voids))
        | (flow, events, target) <-
            [ -- Moved twice.

                ( ownFlow
                ,
                    [ OfNote (Instructed rule Nothing)
                    , OfNote (Retiered 1 (Ranked Useful BySorting))
                    , OfNote (Retiered 1 (Ranked Core BySorting))
                    ]
                , 1
                )
            , -- Moved, then replaced.

                ( ownFlow
                ,
                    [ OfNote (Instructed rule Nothing)
                    , OfNote (Retiered 1 (Ranked Useful BySorting))
                    , OfNote (Instructed rule (Just 1))
                    ]
                , 1
                )
            , -- Replaced by a line itself moved.

                ( ownFlow
                ,
                    [ OfNote (Instructed rule Nothing)
                    , OfNote (Instructed rule (Just 1))
                    , OfNote (Retiered 2 (Ranked Useful BySorting))
                    ]
                , 1
                )
            , -- The current goal, after an older goal moved.

                ( ownFlow
                ,
                    [ OfNote (Instructed goal Nothing)
                    , OfNote (Instructed goal Nothing)
                    , OfNote (Retiered 1 (Ranked Useful BySorting))
                    ]
                , 2
                )
            , -- An archived goal's move, whose own void alone leaves the older goal current.

              (Leads Fleet, chained, 3)
            ]
        , let voids = printedVoids flow events target
        ]
            `shouldBe` [ ([3, 2, 1], Right Map.empty)
                       , ([3, 2, 1], Right Map.empty)
                       , ([3, 2, 1], Right Map.empty)
                       , ([3, 2], Right (Map.singleton 1 Core))
                       , ([5, 4, 3], Right (Map.fromList [(1, Core), (2, Core)]))
                       ]

    it
        "reads_untiered_items_as_useful: a log written before tiers folds each item it never retiered to useful"
        . hedgehog
        $ do
            logged <- forAll (genAccepted >>= ContextRun.asking)
            let events = map (.event) (toList logged)
                retiered = Set.fromList [n | OfNote (Retiered n _) <- events]
                -- Core since the kernel gives them a tier, in an old log too.
                decisions =
                    Set.fromList . flip foldMap logged $ \e -> case e.event of
                        OfQuestion Answered {} -> [e.seq]
                        OfQuestion RuledOn {} -> [e.seq]
                        _ -> []
                others = (`Map.withoutKeys` (retiered <> decisions))
            cover
                5
                "an item"
                ( any
                    (\case OfNote Noted {} -> True; OfNote ArtifactLogged {} -> True; _ -> False)
                    events
                )
            tiered <- evalEither ((.tiers) <$> replay g logged)
            untiered' <-
                evalEither . fmap (.tiers) . replay g $
                    fmap (\e -> e {event = untiered e.event}) logged
            Map.keysSet untiered' === Map.keysSet tiered
            others untiered' === (Useful <$ others tiered)
  where
    -- A run of these events after its start, at seq 0.
    replayed = replayRun g
    instructed told = [OfNote (Instructed i Nothing) | i <- told]
    -- The same for a run of this flow: no event here moves the graph.
    replayedAs flow = replay g . logOn flow
    logOn flow events = logOf (OfEngine (Started (startOfAny flow (ByUser OwnPr))) :| events)
    ownFlow = Leads TenX
    -- The seqs the fix of a void of this line names, in the order it runs them.
    printedVoids flow events target =
        case voidIn (logOn flow events) target of
            Left (VoidBreaks n _ inTheWay) -> NonEmpty.reverse (n :| toList inTheWay)
            _ -> pure target
    voidedInTurn flow events targets =
        foldM voidIn (logOn flow events) targets >>= replay g
    -- The log with a void of this line, if the run takes it.
    voidIn logged target = do
        state <- replay g logged
        let void' = line ((NonEmpty.last logged).seq + 1) (OfEngine (Voided target "wrong"))
        (logged <> pure void') <$ appendTo g state logged void'
    -- A run's flow and events: instructions and notes, each moved and replaced as it may be.
    genMoved = do
        -- Random events alone draw the chained moves about once in 10,000 logs.
        (flow, first) <-
            Gen.frequency
                [ (2, (,[]) <$> Gen.frequency [(2, pure (Leads Fleet)), (1, genRunFlow)])
                , (1, pure (Leads Fleet, chained))
                ]
        size <- Gen.int (Range.linear 1 (10 - length first))
        (flow,)
            <$> foldM
                (\events _ -> (events <>) . pure <$> genNext flow events)
                first
                [1 .. size]
    {- A void of line 3 needs line 4 gone, and a void of 4 alone leaves goal 2
    archived and goal 1 current, so line 5 refuses. -}
    chained =
        [ OfNote (Instructed goal Nothing)
        , OfNote (Instructed goal Nothing)
        , OfNote (Retiered 2 (Ranked Archive BySorting))
        , OfNote (Retiered 2 (Ranked Useful BySorting))
        , OfNote (Retiered 1 (Ranked Useful BySorting))
        ]
    {- No line of the autonomous mode: only chief's run takes one, and once a rule
    replaced it, the void of a later line may be refused as 'RevivesMode', so
    the voids a fix prints are not all taken. -}
    genNext flow events =
        Gen.frequency
            ( [ (2, OfNote . (`Instructed` Nothing) <$> genRecorded)
              , (1, OfNote . Noted "topic" "text" mempty <$> Gen.enumBounded)
              ]
                <> [ (5, Gen.element moves)
                   | Right state <- [replayedAs flow events]
                   , Just moves <- [nonEmpty (ContextRun.movesIn state)]
                   ]
                <> [ ( 2
                     , (\a b -> OfNote (Instructed a b))
                        <$> genRecorded
                        <*> (Just <$> Gen.element olds)
                     )
                   | Right state <- [replayedAs flow events]
                   , Just olds <- [nonEmpty (Map.keys state.instructions)]
                   ]
            )
    goal = Instruction GoalInstruction (verbatim "ship it") Nothing
    rule = Instruction RuleInstruction (verbatim "no new verb") Nothing
    autonomous = Instruction AutonomousInstruction (verbatim "decide for me") Nothing
    inChiefsRun = replayedAs (Leads Fleet)
    -- The kinds any run takes: the mode's line is chief's alone.
    genRecorded = Gen.filter ((/= AutonomousInstruction) . (.kind)) genInstruction
    -- The mode's line in force once a new void of this seq is taken.
    modeAfterVoid n events = do
        let logged = chiefsLog events
        state <- replay g logged
        autonomousNow
            <$> takenNext (state, logged) (OfEngine (Voided n "logged in error"))
    -- The run once its log takes this event as its next line.
    takenNext (state, logged) event = appendAll g logged state [nextLine logged event]
    nextLine logged = line (fromIntegral (length logged))
    -- Each event given in turn to the run, with the run before it and what came of it.
    attempts begun events =
        [ (fst before, event, takenNext before event)
        | (before, event) <- zip (scanl advanced (begun, chiefsLog []) events) events
        ]
    -- The run and its log after the event: as they were where it is refused.
    advanced before@(_, logged) event =
        either
            (const before)
            (,logged <> pure (nextLine logged event))
            (takenNext before event)
    -- Instructions and voids for chief's run, most naming a line in force, the newest first of all.
    genTelling begun = do
        tries <- Gen.int (Range.linear 1 90)
        reverse . fst <$> foldM told ([], (begun, chiefsLog [])) (replicate tries ())
      where
        told (events, now) () = do
            event <- genTellingNow (Map.keys (fst now).instructions)
            pure (event : events, advanced now event)
    genTellingNow inForce =
        Gen.choice
            [ OfNote . Instructed autonomous <$> replaces
            , fmap OfNote . Instructed <$> Gen.element [goal, rule] <*> replaces
            , OfEngine . (`Voided` "logged in error")
                <$> maybe (pure 1) genNamed (nonEmpty inForce)
            ]
      where
        replaces = Gen.choice [pure Nothing, traverse genNamed (nonEmpty inForce)]
        genNamed seqs = Gen.frequency [(2, pure (NonEmpty.last seqs)), (1, Gen.element seqs)]
    -- Chief's events with the user's switches of the mode, on then off in turn, at any place among them.
    genSwitching events = do
        switches <-
            Gen.list (Range.singleton (length events + 1)) (Gen.integral (Range.linear 0 2))
        let slots =
                zipWith
                    (<>)
                    (map (`replicate` Nothing) switches)
                    (map (pure . Just) events <> [[]])
        pure . snd . mapAccumL switchedBy Nothing . zip [1 ..] . concat $ slots
    -- The line of this seq, a switch where it is no roadmap event, and the mode's line in force after it.
    switchedBy mode (n, told) = case (told, mode) of
        (Just event, _) -> (mode, Roadmap event)
        (Nothing, Nothing) -> (Just n, OfNote (Instructed autonomous Nothing))
        (Nothing, Just on) -> (Nothing, OfNote (Instructed rule (Just on)))
    modeLines :: RunState -> [Natural]
    modeLines state =
        Map.keys (Map.filter ((== AutonomousInstruction) . (.kind)) state.instructions)
    chiefsLog = logOn (Leads Fleet)
    warned = Note (RefusalCode "no_edge") "no edge" "state next"
    need = Need (titled "add the deploy key") Set.empty Nothing
    doc = Registry.Url Registry.Doc (uri "https://example.com/d")

{- | One fan-out twice, inside scopes @a@ and @b@: each copy is its own
fan-out, with its own tasks and children.
-}
scopedFans :: OpenGraph
scopedFans =
    graphed (Scope "a" fanned :> Do PlanS :> Scope "b" fanned)
  where
    fanned =
        Do (Breakdown engineers)
            :> Combinator.parallel (Group engineers (ChildRuns EngineerFlow)) engineer
            :> Do (Merge engineers)

{- | A flow with two fan-outs, the second a scoped copy that runs on the
first's PRs. No step goes from a PR back to a plan, so the second has no
breakdown of its own.
-}
twoFans :: OpenGraph
twoFans =
    graphed $
        Do (Breakdown engineers)
            :> Combinator.parallel (Group engineers (ChildRuns EngineerFlow)) engineer
            :> Scope
                "second"
                (Combinator.parallel (Group engineers (ChildRuns EngineerFlow)) (Do SimplifyPR))
            :> Do (Merge engineers)

{- | Events of a 10x re-planning with its children at work: theirs, the
tasks', a task added, a step moved by hand, a new breakdown once every child
handed back, a restart.
-}
genReplanning :: Gen [Event]
genReplanning =
    Gen.frequency
        [ (2, pure . OfWorkgraph . Spawning . refTo <$> task)
        , (2, (\c t -> [OfWorkgraph (Spawned (childOf c t))]) <$> child <*> task)
        ,
            ( 2
            , (\c said -> [OfWorkgraph (HandedBack (runId c) Nothing said)])
                <$> child
                <*> genSaid
            )
        ,
            ( 2
            , (\t moved -> [OfWorkgraph (TaskMoved (refTo t) moved)])
                <$> task
                <*> genTaskState
            )
        , (1, (\t -> [OfWorkgraph (Held (refTo t) (Url "pull/9"))]) <$> task)
        , (1, (\t -> [OfWorkgraph (TaskHead (refTo t) sha)]) <$> task)
        ,
            ( 1
            , (\t -> [OfWorkgraph (TaskAdded 1 (plainTask t []))])
                <$> Gen.element ["t3", "t4"]
            )
        ,
            ( 3
            , (\to -> [OfEngine (Overridden (StateName to) "re-plan")])
                <$> Gen.element ["plan", "breakdown", "engineers", "merge"]
            )
        ,
            ( 2
            , pure
                ( [ OfWorkgraph (HandedBack (runId c) Nothing (Finished (oneLine "PR") Routine))
                  | c <- children
                  ]
                    <> [ OfEngine (Overridden (StateName "breakdown") "re-plan")
                       , stepTook
                            (BreakdownDone engineers (listedOf (plainTask "t1" [] :| [plainTask "t2" []])))
                       ]
                )
            )
        , (1, pure [OfEngine Restarted])
        ]
  where
    task = Gen.element ["t1", "t2", "t3", "t4"]
    child = Gen.element children
    children = ["c1", "c2", "c3", "c4", "c5"]

{- | Every merge, head, try and held wake of each of the run's breakdowns,
current or replaced, by the breakdown's seq: a merge and a held wake by
their URL, a head by its task, a try counted.
-}
everKept ::
    RunState ->
    ( [(Natural, TaskId, Url)]
    , [(Natural, TaskId)]
    , Map.Map (Natural, TaskId) Int
    , [(Natural, TaskId, Url)]
    )
everKept state =
    ( [ (listed.seq, task, url)
      | (listed, fan) <- each
      , (task, Merged url) <- Map.toList (Work.statuses fan)
      ]
    , [(listed.seq, task) | (listed, fan) <- each, task <- Map.keys fan.notes.heads]
    , Map.fromList
        [ ((listed.seq, task.id), Work.tries Task.kind fan task.id)
        | (listed, fan) <- each
        , task <- Work.nodesOf Task.kind fan
        ]
    , [(listed.seq, task, url) | (listed, fan) <- each, (task, url) <- fan.notes.held]
    )
  where
    each =
        [ (listed, fan)
        | current <- Map.elems state.fans
        , fan <- map Work.asWork current.replaced <> [current]
        , Just listed <- [fan.breakdown]
        ]

-- | A fan-out's tasks, their moves, its held wakes and its children, as a caller sees them.
facts ::
    TaskWork -> ([TaskId], Map.Map TaskId TaskState, [(TaskId, Url)], [RunId])
facts fan =
    ( map (.id) (Work.nodesOf Task.kind fan)
    , Work.statuses fan
    , fan.notes.held
    , map (.child.run) fan.children
    )

-- | Who ends a reviewer's span: the lead piping its hand-back in, or the hook seeing it.
data Ender = ByLead | ByHook
    deriving stock (Eq, Show, Enum, Bounded)

-- | The state a run is at, if it is at one.
atName :: RunState -> Maybe StateName
atName state = case state.at of
    At place -> Just (placeName place)
    Out -> Nothing
    Graph.Exit -> Nothing

{- | Each loop's rounds by their problems: two logs that reach the same
rounds open them at lines of their own seqs.
-}
problems :: RunState -> Map.Map Name (NonEmpty (Set Problem))
problems s = Map.map (fmap (.found)) s.rounds

-- | A run of this led flow under this principal, with no ops.
startOf :: LedFlow -> Principal -> Start
startOf = startOfAny . Leads

-- | A run of this flow, a review's too, under this principal, with no ops.
startOfAny :: RunFlow -> Principal -> Start
startOfAny flow principal =
    Start
        flow
        "notes"
        principal
        Set.empty
        (absolutePath "/work")
        Nothing
        Nothing

{- | Up to 60 tries at an ask event on a run of the engineer or the 10x flow,
one per rung that rules, under the user or a parent, keeping those the fold
accepts: the run state and its log, @started@ first.
-}
genAskLog :: Gen (RunState, NonEmpty Event)
genAskLog = do
    flow <- Gen.element [Engineer, TenX]
    principal <-
        Gen.element
            [ ByUser OwnPr
            , ByRole (Parent (runId "p1") (InFan (Tasked (TaskId "t1")))) OwnPr ChildConfirms
            ]
    let begun = OfEngine (Started (startOf flow principal))
    first <- either (fail . show) pure (replay g (logOf (begun :| [])))
    tries <- Gen.int (Range.linear 0 60)
    fmap (begun :|) <$> go tries first 1 0
  where
    go :: Int -> RunState -> Natural -> Natural -> Gen (RunState, [Event])
    go 0 state _ _ = pure (state, [])
    go k state n fresh = do
        {- Each ask takes a fresh id; the rest mostly name an open question,
        so forwards and answers land, else any id so far, or the next.
        -}
        let open = [p.asking.question.qid | p <- state.pending]
            known =
                Gen.frequency
                    ( (1, QId run <$> Gen.integral (Range.constant 0 fresh))
                        : [(4, Gen.element open) | not (null open)]
                    )
            -- Whoever started the run: another's forward or answer is refused, which 'NotAbove''s test pins.
            above = pure (deliver state.start.principal)
            same = fmap (,fresh)
        (event, next) <-
            Gen.frequency
                [
                    ( 30
                    , ( \kind text ->
                            ( OfQuestion
                                ( Asked
                                    (Asking (Question (QId run fresh) kind text) (StateName "implement") Itself)
                                    mempty
                                )
                            , fresh + 1
                            )
                      )
                        <$> Gen.enumBounded
                        <*> genOneLine
                    )
                , (10, same (OfQuestion . RetaggedSecurity <$> known))
                , (40, same (OfQuestion <$> (RuledOn <$> known <*> genProposal)))
                , (30, same (OfQuestion <$> (Forwarded <$> known <*> above)))
                ,
                    ( 20
                    , same
                        ( OfQuestion
                            <$> ( Answered
                                    <$> known
                                    <*> genReply
                                    <*> above
                                    <*> genDecider
                                )
                        )
                    )
                , (10, same (OfQuestion <$> (QuestionParked <$> known <*> genOneLine)))
                , (1, same (pure (OfEngine (Stopped halt))))
                ]
        case append g state (line n event) of
            Right (Appended later) -> fmap (event :) <$> go (k - 1) later (n + 1) next
            Right AlreadyLogged -> go (k - 1) state n fresh
            Left _ -> go (k - 1) state n fresh

-- | A run on the chain a question climbs: its id and how it started.
data Rung = Rung {run :: RunId, start :: Start}
    deriving stock (Show)

-- | How a climb ended for the runs it passed.
data End = Answer Reply | Halt
    deriving stock (Eq, Show)

data Try = Rule Proposal | Pass

{- | Who asks, then the runs above it, bottom first: an engineer, a 10x, or an
engineer under a 10x. The user is above the top run.
-}
genChain :: Gen (Asker, [Rung])
genChain =
    (,)
        <$> Gen.element [Itself, Subagent (AgentRole "implementer")]
        <*> Gen.element
            [ [rung "e1" Engineer (ByUser OwnPr)]
            , [rung "x1" TenX (ByUser OwnPr)]
            ,
                [ rung
                    "e1"
                    Engineer
                    (ByRole (Parent (runId "x1") (InFan (Tasked (TaskId "t1")))) OwnPr ChildConfirms)
                , rung "x1" TenX (ByUser OwnPr)
                ]
            ]
  where
    rung name flow principal = Rung (runId name) (startOf flow principal)

{- | A question climbing the chain, each run reading it as an LLM might and
taking the other choice where the fold refuses its first, or stopping; the
answer comes down to every run below. Each run's log, bottom first.
-}
climb :: Asker -> Question -> [Rung] -> PropertyT IO ([[Event]], End)
climb from question = \case
    [] -> do
        annotate "the user is never asked a Fact"
        question.kind /== Fact
        pure ([], Answer (Chose "the user's answer"))
    rung : above -> do
        reading <- forAll genReading
        stops <- forAll (Gen.frequency [(9, pure False), (1, pure True)])
        fallback <- forAll genProposal
        let asked = [OfQuestion (Asked (Asking question (StateName "implement") from) mempty)]
            retag =
                [ OfQuestion (RetaggedSecurity question.qid)
                | reading.kind == Security
                , question.kind /= Security
                ]
            raised =
                Question
                    question.qid
                    (if null retag then question.kind else Security)
                    question.text
            up = deliver rung.start.principal
            event = \case
                Rule ruling -> OfQuestion (RuledOn question.qid ruling)
                Pass -> OfQuestion (Forwarded question.qid up)
            tries = case reading.choice of
                RuleOn ruling -> [Rule ruling, Pass]
                PassOn -> [Pass, Rule fallback {basis = Just (Obvious (oneLine "the user said so"))}]
            taken = asked <> retag
        case ( stops
             , filter
                (\choice -> isRight (replay g (runLog rung (taken <> [event choice]))))
                tries
             ) of
            (True, _) -> pure ([asked <> [OfEngine (Stopped halt)]], Halt)
            (False, []) -> do
                annotate "the run may neither rule nor forward"
                failure
            (False, Rule ruling : _) ->
                pure
                    ([taken <> [event (Rule ruling)]], Answer (Chose (oneLineText ruling.answer)))
            (False, Pass : _) -> do
                (logs, end) <- climb (ChildRun rung.run) raised above
                let closing = case end of
                        Answer answer -> answeredHere question.qid answer up
                        Halt -> OfEngine (Stopped halt)
                pure ((taken <> [event Pass, closing]) : logs, end)

runLog :: Rung -> [Event] -> NonEmpty Envelope
runLog rung events =
    NonEmpty.zipWith
        (lineOf rung.run)
        (0 :| [1 ..])
        (OfEngine (Started rung.start) :| events)

-- | The state less the ids it has seen, which a void keeps.
unseen :: RunState -> RunState
unseen state = state {seen = Set.empty}

unseenIn :: Append -> Append
unseenIn = \case
    Appended state -> Appended (unseen state)
    AlreadyLogged -> AlreadyLogged

-- | The graphs of the engineer, 10x and architect flows.
roleGraphs :: [OpenGraph]
roleGraphs = [g, tenXGraph, architectGraph]

{- | An accepted log with the graph it replays on: a role's steps and
picks, or the engineer's questions. Picks come from the first only, so it
is drawn twice as often: a pick in about 60% of logs, far over the 30% its
cover needs on any seed.
-}
genEffectLog :: Gen (OpenGraph, NonEmpty Event)
genEffectLog =
    Gen.frequency
        [
            ( 2
            , Gen.element roleGraphs >>= \flow -> (flow,) . (started :|) <$> genAcceptedOn [] flow
            )
        , (1, (g,) . snd <$> genAskLog)
        ]

-- | Whether the outcome is a choice's pick.
isPick :: AnyOutcome -> Bool
isPick = \case
    AnyOutcome PickLayer _ -> True
    AnyOutcome _ _ -> False

{- | A line the shell is sent: a new event, a void of the line logged @k@
lines back, or the hook of the line logged @k@ lines back fired again.
-}
data Sent = Fresh Event | VoidBack Int | Refire Int
    deriving stock (Show)

{- | A run's flow, the log the shell writes for it and the run the shell
holds. Between a run's events the shell also meets: a line voided just
after it is logged, its hook fired again and the event logged anew; a hook
fired twice; a void of an older line, which the run may refuse.
-}
genShellLog :: Gen (OpenGraph, NonEmpty Envelope, RunState)
genShellLog = do
    (flow, begun :| events) <- genEffectLog
    sends <- concat <$> traverse withExtras events
    (written, live) <- either (fail . show) pure (shellLog flow begun sends)
    pure (flow, written, live)
  where
    withExtras event =
        (Fresh event :)
            <$> Gen.frequency
                [ (6, pure [])
                , (1, pure [VoidBack 0, Refire 1, Fresh event])
                , (1, pure . Refire <$> Gen.int (Range.linear 0 5))
                , (1, pure . VoidBack <$> Gen.int (Range.linear 0 10))
                ]

{- | Each sent line numbered and appended to the log so far ('appendTo'), as
the shell's commit appends it ('App.Shell' exports none): a line
refused or logged already is not written. Each new line is a hook's, so a
hook fired again is the same line.
-}
shellLog ::
    OpenGraph ->
    Event ->
    [Sent] ->
    Either State.Refusal (NonEmpty Envelope, RunState)
shellLog flow begun sends = do
    let first = line 0 begun
    state <- replay flow (first :| [])
    Right (foldl' send (first :| [], state) sends)
  where
    send (logged, state) sent = case appendTo flow state logged envelope of
        Right (Appended later) -> (logged <> pure envelope, later)
        Right AlreadyLogged -> (logged, state)
        Left _ -> (logged, state)
      where
        next = fromIntegral (length logged)
        back k = NonEmpty.reverse logged NonEmpty.!! min k (length logged - 1)
        envelope = case sent of
            Fresh event -> hookLine (Text.pack ("d" <> show next)) next event
            VoidBack k -> line next (OfEngine (Voided (back k).seq "logged in error"))
            Refire k -> (back k) {seq = next}

-- | The lines appended one by one to the log so far, as the shell appends them.
appendAll ::
    OpenGraph ->
    NonEmpty Envelope ->
    RunState ->
    [Envelope] ->
    Either State.Refusal RunState
appendAll flow logged state = fmap snd . foldM step (logged, state)
  where
    step (sofar, now) envelope =
        appendTo flow now sofar envelope <&> \case
            Appended later -> (sofar <> pure envelope, later)
            AlreadyLogged -> (sofar, now)

{- | Up to 8 lines logged at seqs from one to the other: each any event, or a
fixer's slice hand-back naming some areas.
-}
genLinesAt :: Natural -> Natural -> Gen [Envelope]
genLinesAt from to = Gen.list (Range.linear 0 8) (genLineAt (Range.linear from to))

-- | One line of 'genLinesAt', at a seq in the range.
genLineAt :: Range.Range Natural -> Gen Envelope
genLineAt seqs = do
    at <- Gen.integral seqs
    Gen.choice
        [ (\envelope -> envelope {seq = at}) <$> genEnvelope
        , handbackAt at <$> genAreas
        ]

-- | A fixer's slice hand-back at this seq, its @Touches:@ these areas.
handbackAt :: Natural -> Set Area -> Envelope
handbackAt at areas =
    line
        at
        (OfWorkgraph (SliceMoved (sliceId "s1") (WorkerEnded 1 BriefDone areas)))

genAreas :: Gen (Set Area)
genAreas = Set.fromList <$> Gen.subsequence [minBound .. maxBound]
