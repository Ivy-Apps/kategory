module Processes.Steps.Logic.CheckSpec (spec) where

import Control.Monad (when)
import Data.Either (isLeft, isRight)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (Name (..), scopePath)
import Engine.Graph.Graph (OpenGraph)
import Engine.Graph.Step (EventName (..), OutcomeName (..))
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Child (
    Stop (..),
    StopCause (Gave),
    StopReason (Failed),
 )
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Principal (Principal)
import Engine.Run.Stored.Span (SpanEnding (..), unreported)
import Facts.Delivery.Api (Outcome (GapsDone))
import Facts.Planning.Api (
    Outcome (ConfirmConfirmed, DeriskResearchSpawned, NotesDone),
 )
import Facts.Questions.Api (
    Above (TheUser),
    Asker (..),
    Kind (Confirm, Design),
    QuestionEvent (Forwarded, QuestionParked),
    Waits (..),
 )
import Facts.Requirements.Api (RequirementEvent (..), Requirements)
import Facts.Requirements.Testlib.Edits (Edit (Add), edited, plan)
import Facts.Review.Api (
    Decision (..),
    DiffFacts (..),
    Discard (..),
    DiscardReason (..),
    DropReason (..),
    Lane (BlockersLane),
    LaneSlot (..),
    Listing (..),
    Outcome (..),
    Owner (OwnedBy),
    PastCap (..),
    ReviewEvent (..),
    ReviewerId (LaneId),
    ReviewerMove (ReviewerSent),
    ShardRef (WholeDiff),
    Slot (..),
    Tier (Code),
    Tiered (..),
    TriageRefusal (DuplicateNotKept),
    Undecided (OnFinding),
    Unowned (NoOwner),
 )
import Facts.Review.Testlib.CauseGen (causeId)
import Facts.Review.Testlib.Fixtures (findingId)
import Facts.Review.Testlib.ShardGen (planShard)
import Facts.Workgraph.Api (
    Outcome (..),
    Slice (..),
    SliceJob (..),
    SliceMove (..),
    WorkgraphEvent (..),
 )
import Facts.Workgraph.Testlib.SliceGen (sliceOf)
import Hedgehog (cover, forAllWith, (===))
import Hedgehog.Gen qualified as Gen
import Processes.Steps.Logic.Check
import Processes.Steps.Logic.Pick (
    FixSlicing (..),
    fixSlicing,
    unmetWithReReviewLeft,
 )
import Processes.Steps.View.Refusal (FixLines (..), explain)
import Run.Commands (ownersDone, reviewPlanDone)
import Run.Event (Envelope, Event (..), stepTook, tookIn)
import Run.Fold (RequirementsAt (..))
import Run.Fold qualified as Fold
import Run.State (RunState)
import Run.Strictness (Strictness (..))
import Run.Testlib.EventGen (asksWhich, genEvent, userAnswered)
import Run.Testlib.LogLines (fuelSet, logOf, start)
import Run.Testlib.Outcomes (pickOf, skipOf)
import Run.Testlib.RunGen (
    childLead,
    flowGraph,
    g,
    replayedOn,
    reviewGraph,
    toPick,
    toSlice,
 )
import Run.Testlib.SpanLines (leadSpawn)
import Shared.Console (Failure (..))
import Shared.Stored.FlowName (
    FlowName (ArchitectFlow, PrReviewFlow),
    LedFlow (Architect),
    ReviewedFlow (..),
 )
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.Id (SpanId (..))
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (Chose))
import Shared.Stored.RequirementId (Version (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    Judgement (..),
    Label (..),
    Picks (..),
    ReviewTarget (..),
    RunFlow (..),
    VerdictKey (..),
 )
import Shared.Testlib.Spelled (
    oneLine,
    requirementId,
    runId,
    shardId,
    sliceId,
    titled,
 )
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "a step's checks" $ do
    describe "checked refuses" $ do
        it "a strict review's enough with no researcher's facts" $
            refusalOf Strict atPlan OwnLog (Took mempty (pickOf "risk" "enough"))
                `shouldBe` Just (UnreadyResearch (Name "risk"))
        it "a gather's research past its respawns" $
            refusalOf Lenient spent OwnLog (Took mempty (pickOf "risk" "research"))
                `shouldBe` Just (ResearchSpent 3)
        it "another worker's job on a slice whose worker was sent" $
            refusalOf Lenient sentSlice OwnLog (OfWorkgraph (SliceChanged (fixSlice "s1")))
                `shouldBe` Just (SliceJobFixed (fixSlice "s1"))
        it "a final pick with a requirement not met and a Re-review left" $
            refusalOf Lenient judgedPick OwnLog finalNotMet
                `shouldBe` Just (ReReviewLeft (requirementId 1 :| []))
        it "a final pick while a fix slice is live" $
            refusalOf Lenient fixDrawn OwnLog finalPick
                `shouldBe` Just (FixSliceRefused (FixSlicesLive (sliceId "f1" :| [])))
        it "a review's plan with no requirement to judge" $
            refusalOf Lenient atPlan OwnLog planDone `shouldBe` Just NoRequirement
        it "a plan whose reviewers are past the cap" $
            refusalOf Lenient manyShards noneAbove planDone
                `shouldBe` Just (ReviewersPastCap (PastCap 26 24) 9)
        it "a plan that leaves a cause with no owner" $
            refusalOf Lenient causeListed noneAbove planDone
                `shouldBe` Just (UnownedCauses reviewPlanDone (NoOwner (causeId 1) :| []) [])
        it "a pr-review's owners that leave a cause with no owner" $
            refusalOf Lenient atOwners OwnLog (stepTook OwnersDone)
                `shouldBe` Just (UnownedCauses ownersDone (NoOwner (causeId 1) :| []) [])

    describe
        "checked refuses a confirm while the run's own Confirm waits, and names the command that closes it"
        $ for_
            [
                ( "for this run to rule"
                , []
                , ForTriage
                , "state rule r1:3 --answer \"<answer>\" --why \"<why>\" --cost \"<cost>\""
                )
            , ("for its answer", [sentUp], ForAnswer, "state answer r1:3 \"<answer>\"")
            ,
                ( "for an answer later"
                , [sentUp, OfQuestion (QuestionParked openQid later)]
                , ForLater later
                , "state answer r1:3 \"<answer>\""
                )
            ]
        $ \(name, since, waits, fix) -> it name $ do
            let refused = refusalOf Lenient (confirming (ownConfirm : since)) OwnLog confirmed
            refused `shouldBe` Just (ConfirmUnanswered openQid waits)
            map (Text.strip . Text.takeWhile (/= '#')) (foldMap fixesOf refused)
                `shouldBe` [fix]

    describe "checked takes a confirm"
        $ for_
            [ ("with no Confirm asked", [])
            ,
                ( "while a child's Confirm waits"
                , [asksWhich openQid Confirm (ChildRun (runId "c1"))]
                )
            ,
                ( "once its Confirm is answered"
                , [ownConfirm, sentUp, userAnswered openQid (Chose "yes")]
                )
            ]
        $ \(name, asked) ->
            it name $
                refusalOf Lenient (confirming asked) OwnLog confirmed `shouldBe` Nothing

    describe
        "checked refuses the outcome that ends the run while a question waits for triage"
        $ for_
            [ (run <> ", asked by " <> by, logged, asker)
            | (run, logged) <-
                [("a root run", atGaps), ("a child run", atGapsOf childLead.principal)]
            , (by, asker) <-
                [ ("the run", Itself)
                , ("a worker", Subagent (AgentRole "researcher"))
                , ("a child run", ChildRun (runId "c1"))
                ]
            ]
        $ \(name, logged, asker) ->
            it name $
                refusalOf Lenient (logged [asksWhich openQid Design asker]) OwnLog gapsDone
                    `shouldBe` Just (EndsInTriage (EventName (StateName "gaps") (OutcomeName "done")) openQid)

    it
        "checked refuses an architect's notes while a question waits for triage, its awaits all empty"
        $ refusalOf Lenient (atNotes [ownDesign]) OwnLog notesDone
            `shouldBe` Just
                ( EndsInTriage
                    (EventName (StateName "architect/notes") (OutcomeName "done"))
                    openQid
                )

    describe "checked takes"
        $ for_
            [ ("the run's last outcome with no question asked", atGaps [], gapsDone)
            , ("an architect's notes with no question asked", atNotes [], notesDone)
            , ("it once the question is forwarded", atGaps [ownDesign, sentUp], gapsDone)
            ,
                ( "it once the question is parked"
                , atGaps [ownDesign, sentUp, OfQuestion (QuestionParked openQid later)]
                , gapsDone
                )
            ,
                ( "an outcome that is not the last, a question in triage"
                , confirming [ownDesign]
                , confirmed
                )
            ]
        $ \(name, logged, event) ->
            it name $ refusalOf Lenient logged OwnLog event `shouldBe` Nothing

    it
        "checked leaves a stopped run's last outcome to the fold, a question in triage"
        $ refusalOf Lenient (atGaps [ownDesign, stopped]) OwnLog gapsDone
            `shouldBe` Nothing

    it "checked leaves a pick that lacks a verdict to the fold" $
        refusalOf Lenient judgedPick OwnLog finalPick `shouldBe` Nothing

    describe "outsidePlanStep refuses" $ do
        it "a shard dropped away from the plan step" $
            outsidePlanStep
                []
                (stateOf judgedPick)
                (OfReview (ShardDropped (shardId "api")))
                `shouldBe` Just ShardOutsidePlan
        it "a cause's owner named away from the plan step" $
            outsidePlanStep
                []
                (stateOf judgedPick)
                (OfReview (CauseOwned (causeId 1) blockers))
                `shouldBe` Just OwnerOutsidePlan

    it "triageRefused refuses a duplicate of a finding not kept" $
        triageRefused noneLive [] (stateOf atPlan) [(copy, duplicate)] []
            `shouldBe` Just (TriageRefused (DuplicateNotKept (OnFinding copy) kept))

    modifyMaxSuccess (const 500)
        . it "each single rule lets through what checked lets through"
        . hedgehog
        $ do
            ((name, log'), event) <-
                forAllWith (\((at, _), event) -> at <> ": " <> show event) $
                    Gen.frequency
                        [ (3, Gen.element refusable)
                        , (1, (,) <$> Gen.element logs <*> Gen.choice [Gen.element events, genEvent])
                        ]
            strict <- forAllWith show (Gen.element [Lenient, Strict])
            reviewing <-
                forAllWith show (Gen.element [OwnLog, noneAbove, ParentLog oneAbove])
            let state = stateOf log'
                graph = fst log'
                kept' = toList (snd log')
                own = reviewRequirements reviewing state
                n = fromIntegral (length kept')
                taken = isRight (checked graph strict kept' reviewing state n event)
                foldTakes = isRight (Fold.reviewHolds own n event)
                refusing =
                    [
                        ( "unready research"
                        , strict == Strict && isJust (Fold.unreadyResearch kept' event)
                        )
                    , ("spent research", isJust (Fold.spentResearch kept' event))
                    , ("skip", isLeft (Fold.skipRefused graph state n event))
                    , ("reviewer", isLeft (Fold.reviewerRefused state event))
                    , ("parent's requirements", reviewing /= OwnLog && not foldTakes)
                    , ("slice job", isJust (jobChanged state event))
                    , ("groups", isLeft (Fold.groupsWithinCap own state n event))
                    , ("ends in triage", isJust (endsInTriage graph state n event))
                    , ("unmet", foldTakes && not (null (unmetWithReReviewLeft graph state event)))
                    , ("fix slices", foldTakes && isJust (fixSlicing graph state event))
                    ]
            cover 10 "taken" taken
            for_ refusing $ \(rule, refuses) -> cover 1 (fromString rule) refuses
            when taken $
                [name <> ": " <> rule | (rule, True) <- refusing] === []
  where
    kept = findingId "1.blockers.1"
    copy = findingId "1.blockers.2"
    duplicate = Dropped (Discarded (Discard (Duplicate kept) Nothing))
    noneLive = edited []
    blockers = OwnedBy (LaneSlot BlockersLane WholeDiff)
    confirmed = stepTook ConfirmConfirmed
    ownConfirm = asksWhich openQid Confirm Itself
    stopped = OfEngine (Stopped (Stop (Gave Failed) "no access"))
    sentUp = OfQuestion (Forwarded openQid TheUser)
    later = oneLine "it can wait"
    fixesOf = toList . (.fixes) . explain noFixLines (error "no fold refusal here")
    noFixLines = FixLines "" "" "" id (const "")

-- | The question 'confirming' or 'atGaps' logs first.
openQid :: QId
openQid = QId (runId "r1") 3

-- | A run's graph and its log.
type Logged = (OpenGraph, NonEmpty Envelope)

stateOf :: Logged -> RunState
stateOf = uncurry replayedOn

refusalOf ::
    Strictness -> Logged -> RequirementsAt Requirements -> Event -> Maybe Refusal
refusalOf strict (graph, log') reviewing =
    either Just (const Nothing)
        . checked
            graph
            strict
            (toList log')
            reviewing
            (replayedOn graph log')
            (fromIntegral (length log'))

noneAbove :: RequirementsAt Requirements
noneAbove = ParentLog (edited [])

oneAbove :: Requirements
oneAbove = edited [Add (plan "it builds")]

logs :: [(String, Logged)]
logs =
    [ ("at the plan", atPlan)
    , ("research spent", spent)
    , ("a slice's worker sent", sentSlice)
    , ("at the pick", judgedPick)
    , ("a fix slice drawn", fixDrawn)
    , ("many shards", manyShards)
    , ("a cause listed", causeListed)
    , ("at the owners", atOwners)
    ]

-- | For each single rule, a log and an event it refuses there.
refusable :: [((String, Logged), Event)]
refusable =
    [ (("research not ready", atPlan), enough)
    , (("research spent", spent), research)
    , (("a skip Balanced never makes", atPlan), Took mempty (skipOf "refine"))
    , (("a reviewer not planted", atPlan), reviewerSent)
    , (("a requirement not judged", judgedPick), finalPick)
    , (("a slice's worker sent", sentSlice), jobChange)
    , (("a requirement in no group", judgedPick), planDone)
    , (("a Re-review left", judgedPick), finalNotMet)
    , (("a fix slice live", fixDrawn), finalPick)
    , (("the last step, a question in triage", atGaps [ownDesign]), gapsDone)
    ]

events :: [Event]
events =
    [ enough
    , research
    , jobChange
    , reviewerSent
    , finalNotMet
    , finalPick
    , planDone
    , stepTook OwnersDone
    , gapsDone
    ]

-- | The run's own question, in triage.
ownDesign :: Event
ownDesign = asksWhich openQid Design Itself

-- | The engineer flow's last outcome.
gapsDone :: Event
gapsDone = stepTook GapsDone

-- | The outcome that ends an architect's talk, and the run where no child works.
notesDone :: Event
notesDone = tookIn (scopePath "architect") NotesDone

enough, research, jobChange, reviewerSent :: Event
enough = Took mempty (pickOf "risk" "enough")
research = Took mempty (pickOf "risk" "research")
jobChange = OfWorkgraph (SliceChanged (fixSlice "s1"))
reviewerSent =
    OfReview (ReviewerMoved (Slot (LaneId BlockersLane) WholeDiff) ReviewerSent)

planDone, finalPick, finalNotMet :: Event
planDone = stepTook (ReviewPlanDone (Tiered Code (DiffFacts False False)) [])
finalPick = stepTook (PickFinal (Picks Set.empty Map.empty))
finalNotMet =
    stepTook . PickFinal . Picks Set.empty $
        Map.singleton (Keyed (requirementId 1) (Version 1)) NotMet

atPlan, spent, manyShards, causeListed, atOwners :: Logged
atPlan = reviewAt Review "review_plan" []
spent = reviewAt Review "risk" (foldMap missedFrom [3, 7, 11, 15])
  where
    -- The pick to research at this seq, then a researcher that ended with no facts.
    missedFrom n =
        [ Took mempty (pickOf "risk" "research")
        , tookIn (scopePath "risk") DeriskResearchSpawned
        , leadSpawn (AgentRole "researcher")
        , OfEngine (SpanEnded (SpanId (n + 2)) (NoHandback Nothing) unreported Nothing)
        ]
manyShards =
    reviewAt
        Review
        "review_plan"
        [ OfReview (ShardPlanned (planShard s [s <> ".hs"]))
        | s <- "seams" : map Text.singleton ['a' .. 'i']
        ]
causeListed = reviewAt Review "review_plan" [oneCause]
atOwners = reviewAt PrReview "owners" [oneCause]

oneCause :: Event
oneCause = OfReview (CausesListed (Listing [titled "empty input crashes"] 0))

-- | A review run moved to this step, then these events, from seq 3.
reviewAt :: ReviewedFlow -> Text -> [Event] -> Logged
reviewAt reviewed step events' =
    ( graphOf reviewed
    , logOf $
        OfEngine (Started start {flow = Reviews reviewed (ReviewsFrom (Branch "main"))})
            :| fuelSet Balanced
            : OfEngine (Overridden (StateName step) "a test's move")
            : events'
    )
  where
    graphOf = \case
        Review -> reviewGraph
        PrReview -> flowGraph PrReviewFlow

sentSlice, judgedPick, fixDrawn :: Logged
sentSlice =
    engineer $
        toSlice
            <> [ OfWorkgraph (SliceAdded (sliceOf "s1" []))
               , stepTook SliceDone
               , OfWorkgraph (SliceMoved (sliceId "s1") (WorkerSent 1))
               ]
judgedPick =
    engineer $
        toPick
            <> [OfRequirement (RequirementAdded (requirementId 1) (plan "it builds"))]
fixDrawn = engineer $ toPick <> [OfWorkgraph (SliceAdded (fixSlice "f1"))]

-- | An engineer at its confirm, then these events, from seq 3.
confirming :: [Event] -> Logged
confirming = engineer . movedTo "confirm"

-- | A root engineer at its last step, then these events, from seq 3.
atGaps :: [Event] -> Logged
atGaps = atGapsOf start.principal

-- | 'atGaps' of a run this principal started.
atGapsOf :: Principal -> [Event] -> Logged
atGapsOf principal = engineerOf principal . movedTo "gaps"

-- | An architect at its talk's notes, then these events, from seq 3.
atNotes :: [Event] -> Logged
atNotes events' =
    ( flowGraph ArchitectFlow
    , logOf $
        OfEngine (Started start {flow = Leads Architect})
            :| fuelSet Balanced
            : movedTo "architect/notes" events'
    )

movedTo :: Text -> [Event] -> [Event]
movedTo step = (OfEngine (Overridden (StateName step) "a test's move") :)

engineer :: [Event] -> Logged
engineer = engineerOf start.principal

engineerOf :: Principal -> [Event] -> Logged
engineerOf principal after =
    (g, logOf (OfEngine (Started start {principal}) :| fuelSet Balanced : after))

fixSlice :: Text -> Slice
fixSlice name = Slice (sliceId name) [] (titled "fix") (Fixes (Row (Label "A") :| []))
