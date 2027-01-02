{- | Each refusal's code: one per constructor, stable, never @other@; and
each refusal's fix: shell lines that run as written once the agent's own
slots are filled.
-}
module App.CodeSpec (spec) where

import App.Command (
    Command (OnRun),
    CommandRefusal (..),
    RunCommand (Record),
    explainRefusal,
    hatchOf,
    refusalCode,
 )
import App.Record (Recording (Plain))
import App.Route (stateCommands)
import App.Testlib.Continues (continues)
import App.Testlib.SlotFill (fill)
import Data.Char (isAsciiLower)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (Name (..))
import Engine.Graph.Graph (Node (..), OpenGraph (..), places)
import Engine.Graph.Step (EventName (..), OutcomeName (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Rung (Rung (..))
import Engine.Run.Stored.Child (Stop (..), StopCause (Gave), StopReason (..))
import Engine.Run.Stored.Event (RefusalCode (..))
import Engine.Store.Query (SqlRefusal (..))
import Engine.Store.Relation (Relation (..))
import Facts.Gaps.Api qualified as Gap
import Facts.Gaps.Api qualified as GapCluster
import Facts.Notes.Api (
    Bound (..),
    InstructionKind (AutonomousInstruction, GoalInstruction),
 )
import Facts.Questions.Api (Above (..), Kind (..))
import Facts.Questions.Api qualified as Ask
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (
    ConcernId,
    Lane (BlockersLane),
    LineCount (..),
    Location (InFile),
    ReviewEvent (ShardPlanned),
    ReviewerId (LaneId),
    ShardRef (Planned, WholeDiff),
    Slot (..),
    Undecided (OnConcern, OnFinding),
    VerifierGroup (..),
 )
import Facts.Review.Api qualified as Cause
import Facts.Review.Api qualified as Log
import Facts.Review.Api qualified as Reviewer
import Facts.Review.Testlib.CauseGen (causeId)
import Facts.Review.Testlib.Fixtures qualified as Review
import Facts.Review.Testlib.ShardGen (genShard)
import Facts.Roadmap.Api qualified as Roadmap (
    Refusal (..),
    TakeRefusal (..),
 )
import Facts.Roadmap.Testlib.Fixtures qualified as Roadmap (
    buildBroke,
    loggingIn,
    lower,
    onePr,
    other,
    upper,
 )
import Facts.Workgraph.Api qualified as Epic
import Facts.Workgraph.Api qualified as Slice
import Facts.Workgraph.Api qualified as Task
import Hedgehog (Gen, annotateShow, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.RoadmapCommands.Api qualified as Roadmap (
    BriefFault (..),
    BriefTaker (..),
    EditRefusal (..),
    Input (AfterFlag, ItemName, RoleFlag),
    InputRefusal (..),
    TakeStop (..),
 )
import Processes.Steps.Api qualified as Steps
import Run.Commands (ownersDone, reviewPlanDone)
import Run.Event (Event (OfReview))
import Run.Lifecycle (Barred (..))
import Run.State (Refusal (..), RunState (..))
import Run.Strictness (Hatch (..), Strictness (..))
import Run.Table (Steps)
import Run.Testlib.LogLines (fuelSet)
import Run.Testlib.RunGen (flowGraph, g, loadSteps, runAt)
import Shared.Console (Failure (..))
import Shared.FixLine (slotName)
import Shared.ShellCommand (Segment (..), segments)
import Shared.Stored.FilePath (Path, pathText)
import Shared.Stored.FlowName (FlowName (ReviewFlow))
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.Id (
    Digest (..),
    EventId (..),
    EventRef (..),
    RunId,
    SliceId,
    SpanId (..),
    sliceIdText,
 )
import Shared.Stored.Problem qualified as Problem
import Shared.Stored.QId (QId (..), qidText)
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.RequirementId (Version (..))
import Shared.Stored.RequirementId qualified as Requirement (RequirementId)
import Shared.Stored.StepArtifact (
    EpicName,
    Label (..),
    TaskId (..),
    Url (..),
    VerdictKey (..),
 )
import Shared.Stored.Tier (Tier (..))
import Shared.Testlib.Golden (golden)
import Shared.Testlib.IdGen (genSliceId, genTaskId)
import Shared.Testlib.Spelled (
    absolutePath,
    epicNamed,
    oneLine,
    requirementId,
    runId,
    shardId,
    sliceId,
    titled,
    uri,
    verbatim,
 )
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    steps <- runIO loadSteps
    describe "refusalCode" $ do
        it "names each refusal constructor by its code" $
            golden "refusal-codes.txt" . Text.unlines . nubOrd . map codeOf $
                samplesWith ids

        it "gives no two constructors the same code" $
            let codes = map refusalCode (constructorSamples ids)
             in nubOrd codes `shouldBe` codes

        it "never names a refusal other" $
            map refusalCode (samplesWith ids) `shouldSatisfy` notElem (RefusalCode "other")

        it "spells every code in snake_case" $
            map codeOf (samplesWith ids)
                `shouldSatisfy` all (Text.all (\c -> isAsciiLower c || c == '_'))

        it "gives a wrapped refusal its inner code" $
            map
                (refusalCode . StepRefused . Steps.ByFold)
                [NotAllowed (Ask.NoBasis ids.qid Security), childRefused (Work.AtWork ids.task)]
                `shouldBe` [RefusalCode "no_basis", RefusalCode "at_work"]

        it "names a void that breaks the log void_breaks, whatever it breaks" $
            ( refusalCode
                . StepRefused
                . Steps.ByFold
                . (\why -> VoidBreaks 3 why (pure 4))
                . childGraphRefused
            )
                (Work.Unknown ids.task)
                `shouldBe` RefusalCode "void_breaks"

    describe "explainRefusal's fix" $ do
        it "prints each code's fix lines" $
            golden "refusal-fixes.txt" (Text.unlines (foldMap fixLines (samplesWith ids)))

        it
            "runs as written once the agent's slots are filled: state commands, cd and && alone"
            $ foldMap (problems steps) (samplesWith ids) `shouldBe` []

        it "law: a fix line re-adding a shard adds the same shard, its scope too"
            . hedgehog
            $ do
                let missing = Review.path "gone/Old.hs"
                shard <-
                    forAll
                        -- As the parser reads it: paths it keeps, none of them the missing port.
                        ( Gen.filter
                            ( \shard ->
                                all shardPathRoundTrips (toList shard.assigned <> shard.context <> shard.ports)
                                    && missing `notElem` shard.ports
                            )
                            genShard
                        )
                -- The fix drops the missing port, giving back the shard as drawn.
                let refused =
                        StepRefused . Steps.ByFold . ReviewRefused $
                            Log.PortsMissing shard {Log.ports = shard.ports <> [missing]} (missing :| [])
                [ event
                  | fix <- toList (fixesOf refused)
                  , (_, _, OnRun (Record (Plain event)), _) <-
                        stateCommands steps Nothing (fill fix)
                  ]
                    === [OfReview (ShardPlanned shard)]

        it "runs as written, and names the run's ids, whatever they are" . hedgehog $ do
            drawn <- forAll genIds
            foldMap (problems steps) (samplesWith drawn) === []
            let missing =
                    [ (code, fix)
                    | refusal <- constructorSamples drawn
                    , let code = codeOf refusal
                    , (named, idText) <-
                        [ (namesQid, qidText drawn.qid)
                        , (namesTask, (\(TaskId t) -> t) drawn.task)
                        , (namesSlice, sliceIdText drawn.slice)
                        ]
                    , code `elem` named
                    , fix <- toList (fixesOf refusal)
                    , not (idText `Text.isInfixOf` fix)
                    , not ("state next" `Text.isPrefixOf` fix)
                    ]
            annotateShow missing
            assert (null missing)

        it
            "fills each argument of a step's events with a slot, at every state of every flow"
            $ concat
                [ problemsAt steps graph (At place) refusal
                | flow <- [minBound .. maxBound]
                , let graph = flowGraph flow
                , place <- Set.toList (places graph)
                , refusal <-
                    NoEdge Out (EventName (StateName "nowhere") (OutcomeName "done"))
                        : [OutOfBudget cap 1 | cap <- Map.elems graph.caps]
                ]
                `shouldBe` []

        it
            "never names a hatch in a strict review run, at any place of its graph"
            $ concat
                [ hatchesIn steps (At place) refusal
                | place <- Set.toList (places review)
                , refusal <- samplesWith ids
                , reachableWhenStrict refusal
                ]
                `shouldBe` []

        it "names each slot in lowercase words joined by dashes, in angle brackets" $
            map slotName [minBound .. maxBound]
                `shouldSatisfy` all (Text.all (\c -> isAsciiLower c || c `elem` ['-', '<', '>']))

-- | The review flow's graph: a strict run is a review run.
review :: OpenGraph
review = flowGraph ReviewFlow

{- | Each fix line of a refusal told at this place of a strict review run
that runs a hatch ('hatchOf'), with the hatch: none in a run with no dead end.
-}
hatchesIn :: Steps -> Node -> CommandRefusal -> [(Text, Text, Hatch)]
hatchesIn steps at refusal =
    [ (codeOf refusal, fix, hatch)
    | fix <- toList (explainRefusal review Strict Balanced at refusal).fixes
    , (_, _, command, _) <- stateCommands steps Nothing (fill fix)
    , Just hatch <- [hatchOf command]
    ]

{- | Whether a strict review run can meet this refusal: not one only a hatch
meets, which the run refuses first (an override's, a void's), nor a slice's,
a task's or a roadmap's, which a review run has none of.
-}
reachableWhenStrict :: CommandRefusal -> Bool
reachableWhenStrict = \case
    StepRefused (Steps.ByFold refusal) -> foldReachableWhenStrict refusal
    FileUnreadable {} -> True
    UnknownEvent {} -> True
    OutsideRunTree {} -> True
    SqlRefused {} -> True
    StepRefused (Steps.ReReviewLeft {}) -> True
    StepRefused (Steps.FixSliceRefused {}) -> False
    StepRefused (Steps.SliceJobFixed {}) -> False
    StepRefused (Steps.ReviewersPastCap {}) -> True
    StepRefused Steps.NoRequirement -> True
    StepRefused (Steps.ConfirmUnanswered {}) -> False
    StepRefused (Steps.EndsInTriage {}) -> True
    StepRefused (Steps.UnownedCauses {}) -> True
    StepRefused Steps.ShardOutsidePlan -> True
    StepRefused Steps.OwnerOutsidePlan -> True
    StrictHatch {} -> True
    StepRefused (Steps.UnreadyResearch {}) -> True
    StepRefused (Steps.ResearchSpent {}) -> True
    StepRefused (Steps.TriageRefused {}) -> True
    LinkRefused {} -> True
    RoadmapInputRefused {} -> False
    RoadmapEditRefused {} -> False
    RoadmapTakeRefused {} -> False

-- | 'reachableWhenStrict' of the fold's refusal.
foldReachableWhenStrict :: Refusal -> Bool
foldReachableWhenStrict = \case
    NoSingleState {} -> False
    NotVoidable {} -> False
    StartVoided {} -> False
    VoidBreaks {} -> False
    SliceRefused {} -> False
    FanRefused {} -> False
    RoadmapRefused {} -> False
    NotChiefsRun -> False
    RevivesMode {} -> False
    NotStarted -> True
    StartedTwice -> True
    OtherRun {} -> True
    Barred {} -> True
    NoEdge {} -> True
    NotSkippable {} -> True
    OutOfBudget {} -> True
    StillOpen {} -> True
    NothingToExtend -> True
    NothingToReplan {} -> True
    SliceHeld {} -> True
    TaskHeld {} -> True
    AskedTwice {} -> True
    NotPending {} -> True
    AlreadyForwarded {} -> True
    NotForwarded {} -> True
    IsParked {} -> True
    AnsweredOtherwise {} -> True
    NotAllowed {} -> True
    NotAbove {} -> True
    UnknownBasis {} -> True
    NoSlice -> True
    RequirementRefused {} -> True
    ReviewerRefused {} -> True
    VerifierUnbriefed {} -> True
    ReviewRefused {} -> True
    Unjudged {} -> True
    Ungroupable {} -> True
    NotAtFan -> True
    UnknownGap {} -> True
    GapClosed {} -> True
    GapLinked {} -> True
    GapPending {} -> True
    SpanNotOpen {} -> True
    EpicRefused {} -> True
    NoActiveInstruction {} -> True
    NoOpenNeed {} -> True
    UnknownItem {} -> True
    TierRefused {} -> True
    MergeRefused {} -> True

{- | What is wrong with each fix line of a refusal, once its slots are
filled: nothing for a line that runs as written. Read by the gate hook's own
shell reader, every segment is a @cd@ or a @state@ command that parses.
-}
problems :: Steps -> CommandRefusal -> [(Text, Text, Text)]
problems steps refusal = linesProblems steps refusal (fixesOf refusal)

-- | 'problems' of a fold's refusal told at this node of this graph.
problemsAt :: Steps -> OpenGraph -> Node -> Refusal -> [(Text, Text, Text)]
problemsAt steps graph at refusal =
    linesProblems
        steps
        (StepRefused (Steps.ByFold refusal))
        (explainRefusal graph Lenient Balanced at (StepRefused (Steps.ByFold refusal))).fixes

linesProblems ::
    Steps -> CommandRefusal -> NonEmpty Text -> [(Text, Text, Text)]
linesProblems steps refusal fixes =
    [ (code, fix, problem)
    | fix <- toList fixes
    , problem <- lineProblems (fill fix)
    ]
  where
    code = codeOf refusal
    lineProblems line = case segments line of
        Nothing -> ["the shell reader leaves it be"]
        Just found ->
            [ "a segment is neither cd nor a state command that parses"
            | length found
                /= length (filter isCd found) + length (stateCommands steps Nothing line)
            ]
                <> ["it runs no command" | null found, code `notElem` exceptions]
                <> ["a placeholder is left" | any (placeholder . snd) (Text.breakOnAll "<" line)]
                <> ["a $ outside \"$PWD\"" | "$" `Text.isInfixOf` Text.replace "\"$PWD\"" "" line]
                <> ["a bare view" | [only] <- [found], isView only, code `notElem` exceptions]
                <> [ "state next off the list"
                   | map (.tokens) found == [["state", "next"]]
                   , code `notElem` continues
                   ]
    isCd segment = take 1 segment.tokens == ["cd"]
    -- A slot's @<name>@, not a redirection's @<@.
    placeholder = any (isAsciiLower . fst) . Text.uncons . Text.drop 1
    isView segment = case segment.tokens of
        "state" : sub : _ -> sub `elem` ["show", "pending", "resume", "dump", "requirements", "sql"]
        _ -> False

{- | The codes whose fix may be a bare view, or no command. A refused
query's fix is a query that runs; an event no run stores is found in the
run's lines, and a retier's item in its notes and artifacts, which no
refusal holds; a missing file is written by the agent.
-}
exceptions :: [Text]
exceptions =
    [ "sql_not_read_only"
    , "sql_not_one_statement"
    , "sql_error"
    , "sql_unknown_name"
    , "unknown_event"
    , "file_unreadable"
    , "unknown_item"
    ]

-- | The codes whose every fix but @state next@ names the refusal's question, task or slice.
namesQid, namesTask, namesSlice :: [Text]
namesQid =
    [ "already_forwarded"
    , "not_forwarded"
    , "is_parked"
    , "may_not_rule"
    , "must_answer"
    , "no_basis"
    , "not_above"
    , "unknown_basis"
    ]
namesTask =
    [ "unknown_task"
    , "task_exists"
    , "task_cycle"
    , "task_needed"
    , "not_a_round"
    , "not_its_round"
    ]
namesSlice =
    [ "unknown_slice"
    , "slice_exists"
    , "slice_cycle"
    , "slice_needed"
    , "unstopped"
    , "version_done"
    , "out_of_retries"
    , "out_of_successors"
    , "out_of_attempts"
    , "never_sent"
    , "fix_problem_unpicked"
    , "fix_slices_overlap"
    , "too_many_fix_slices"
    , "slice_job_fixed"
    ]

-- | The code, then each fix line, as the golden lists them.
fixLines :: CommandRefusal -> [Text]
fixLines refusal = codeOf refusal : map ("  fix: " <>) (toList (fixesOf refusal))

codeOf :: CommandRefusal -> Text
codeOf = (.codeText) . refusalCode

{- | The fixes at a run past its Fuel step, where the run takes the gather's
events: a refusal's fix is told where the run is.
-}
fixesOf :: CommandRefusal -> NonEmpty Text
fixesOf = (.fixes) . explainRefusal g Lenient Balanced (runAt [fuelSet Balanced]).at

-- | The ids a refusal names: the run's, its question, task, slice and reviewer.
data Ids = Ids
    { run :: RunId
    , qid :: QId
    , task :: TaskId
    , slice :: SliceId
    , reviewer :: Slot
    }
    deriving stock (Show)

ids :: Ids
ids =
    Ids
        (runId "r7f2")
        (QId (runId "r7f2") 2)
        (TaskId "t1")
        (sliceId "s1")
        (Slot (LaneId BlockersLane) WholeDiff)

{- | Ids as the kernel mints them. A run id from a hand-edited log may hold
any text but a colon or a line break; a fix naming such a one is not quoted.
-}
genIds :: Gen Ids
genIds = do
    run <- runId . ("r" <>) <$> Gen.text (Range.linear 1 8) Gen.alphaNum
    seq' <- Gen.integral (Range.linear 0 1000)
    Ids run (QId run seq')
        <$> genTaskId
        <*> genSliceId
        <*> pure (Slot (LaneId BlockersLane) WholeDiff)

{- | Every refusal: one per constructor, then the reviewer's of the codes a
slice shares, then those with nothing open to name.
-}
samplesWith :: Ids -> [CommandRefusal]
samplesWith given =
    constructorSamples given
        <> childVariants given
        <> sourceVariants given
        <> voidVariants given
        <> tierVariants
        <> reviewerVariants given
        <> noneOpen given
        <> hatchVariants
        <> ownersVariants
        <> basisVariants given
        <> confirmVariants given
        <> roadmapVariants given

-- | The refusals that share a code with a constructor sample: a pr-review's @owners.done@ with a cause unowned.
ownersVariants :: [CommandRefusal]
ownersVariants =
    [ StepRefused $
        Steps.UnownedCauses ownersDone (Cause.NoOwner (causeId 2) :| []) []
    ]

-- | The refusals that share a code with a constructor sample: a ruling on what the plan settles, with no event named.
basisVariants :: Ids -> [CommandRefusal]
basisVariants given =
    map
        (StepRefused . Steps.ByFold . NotAllowed . Ask.NoBasis given.qid)
        [Design, Ask.Scope]

-- | The refusals that share a code with a constructor sample: a confirm whose question went up, or is parked.
confirmVariants :: Ids -> [CommandRefusal]
confirmVariants given =
    map
        (StepRefused . Steps.ConfirmUnanswered given.qid)
        [Ask.ForAnswer, Ask.ForLater (oneLine "it can wait")]

{- | The refusals that share a code with a constructor sample: a roadmap's of
another shape, and those of a take, whose fixes name the run it takes from.
-}
roadmapVariants :: Ids -> [CommandRefusal]
roadmapVariants given =
    map
        (StepRefused . Steps.ByFold . RoadmapRefused)
        [ Roadmap.ItemGraph (Work.Cycle (pure Roadmap.lower))
        , Roadmap.NoUserStep Roadmap.lower Nothing
        ]
        <> map
            (RoadmapTakeRefused given.run . Roadmap.NotTaken . Roadmap.NotAdded)
            [ Roadmap.ItemGraph (Work.Exists Roadmap.lower)
            , Roadmap.ItemGraph (Work.Dropped Roadmap.lower)
            , Roadmap.PrOfAnother Roadmap.upper Roadmap.onePr Roadmap.lower
            ]
        <> [RoadmapTakeRefused given.run Roadmap.BringsPark]

-- | The refusals that share a code with a constructor sample: every other hatch a strict run refuses.
hatchVariants :: [CommandRefusal]
hatchVariants = [StrictHatch hatch | hatch <- [minBound .. maxBound], hatch /= Override]

-- | The refusals that share a code with a constructor sample: a child's agent at work is @at_work@.
childVariants :: Ids -> [CommandRefusal]
childVariants given =
    [ StepRefused . Steps.ByFold . childRefused $
        Work.ChildAtWork given.task given.run
    ]

-- | The refusals that share a code with a constructor sample: a gap's source on a seq that is no gap is @unknown_gap@.
sourceVariants :: Ids -> [CommandRefusal]
sourceVariants given =
    [ StepRefused . Steps.ByFold $
        UnknownGap 5 (Gap.Sources Gap.Code) [EventRef given.run 4]
    ]

{- | The refusals that share a code with a constructor sample: a void of the
started line, and one with several lines in its way, are @void_breaks@.
-}
voidVariants :: Ids -> [CommandRefusal]
voidVariants given =
    map
        (StepRefused . Steps.ByFold)
        [StartVoided 0, VoidBreaks 4 (UnknownItem given.run 4 []) (5 :| [7, 9])]

-- | The refusals that share a code with a constructor sample: every other line kept from a tier.
tierVariants :: [CommandRefusal]
tierVariants =
    map
        (StepRefused . Steps.ByFold)
        ( [ TierRefused 9 (pure CurrentFleetGoal) Useful
          , TierRefused 9 (pure Rule) Archive
          ]
            <> [TierRefused 9 (pure bound) Archive | bound <- [Decided ..]]
            <> [MergeRefused 9 4 why | why <- [succ minBound ..]]
        )

{- | One refusal per constructor, in declaration order, but a fan-out's in
the order the golden first listed them, each new one after them. A constructor added
without a sample here goes unchecked for a distinct code: the no-@_@ case of
'refusalCode' proves only that it has one.
-}
constructorSamples :: Ids -> [CommandRefusal]
constructorSamples given =
    map (StepRefused . Steps.ByFold) folds
        <> [ FileUnreadable (absolutePath "/work/gone.md")
           , UnknownEvent (EventRef given.run 9)
           , OutsideRunTree
                (EventRef given.run 10)
                (runId "a1b2")
                [EventRef (runId "a1b2") 3]
           , SqlRefused SqlNotReadOnly
           , SqlRefused SqlNotOneStatement
           , SqlRefused (SqlError "near \"FORM\": syntax error")
           , SqlRefused
                (SqlUnknownName "no such table: nope" [Relation "runs" ["id", "flow"]])
           , StepRefused . Steps.ReReviewLeft $ requirementId 2 :| []
           , StepRefused Steps.NoRequirement
           , StepRefused (Steps.ConfirmUnanswered given.qid Ask.ForTriage)
           , StepRefused (Steps.EndsInTriage ownersDone given.qid)
           , StepRefused $ Steps.ReviewersPastCap (Reviewer.PastCap 9 8) 1
           , StepRefused $
                Steps.UnownedCauses
                    reviewPlanDone
                    ( Cause.NoOwner (causeId 2)
                        :| [ Cause.NotPlanted
                                (causeId 4)
                                (Cause.LaneSlot BlockersLane (Planned (shardId "api")))
                           ]
                    )
                    [
                        ( Slot (LaneId BlockersLane) (Planned (shardId "ui"))
                        , Just (shardId "ui" :| [])
                        )
                    ]
           , StepRefused Steps.ShardOutsidePlan
           , StepRefused Steps.OwnerOutsidePlan
           , StrictHatch Override
           , StepRefused . Steps.UnreadyResearch $ Name "risk"
           , StepRefused . Steps.ResearchSpent $ 4
           , StepRefused . Steps.TriageRefused $
                Log.NoLiveRequirement (OnFinding finding2) (requirementId 9)
           , StepRefused . Steps.TriageRefused $
                Log.DuplicateNotKept (OnFinding finding2) finding1
           , StepRefused . Steps.TriageRefused $
                Log.NotInDiff finding2 (InFile (Review.path "src/Api.hs"))
           , StepRefused . Steps.TriageRefused $
                Log.NoFileAtHead (OnConcern concern) (Review.path "src/Gone.hs")
           , StepRefused . Steps.TriageRefused $
                Log.PastFileEnd
                    (OnFinding finding2)
                    (Review.path "src/Api.hs")
                    (Review.line 40)
                    (LineCount 12)
           , unsliced
                [(slice, row "F1" :| [unmet 2]), (other, row "F2" :| [])]
                (Requirement.NotLive (unmet 2 :| []))
           , unsliced
                [(other, row "F1" :| [row "F2"]), (slice, row "F2" :| [])]
                (Requirement.Overlapping (row "F2" :| []))
           , unsliced
                [(slice, row "F1" :| [])]
                (Requirement.Ungrouped (row "F3" :| [unmet 4]))
           , unsliced
                [(slice, row "F1" :| []), (other, row "F2" :| [])]
                (Requirement.TooManyGroups 2 1)
           , StepRefused . Steps.FixSliceRefused $ Steps.FixSlicesLive (slice :| [other])
           , StepRefused $
                Steps.SliceJobFixed
                    (Slice.Slice slice [] (titled "Fix it") (Slice.Fixes (row "F1" :| [unmet 2])))
           , linkRefused GapCluster.UnknownRoot
           , linkRefused $
                GapCluster.ClosedRoot (EventRef (runId "a1b2") 2) (Gap.Fixed (uri pull7))
           , linkRefused GapCluster.Cycle
           , RoadmapInputRefused (Roadmap.UnknownItem Roadmap.ItemName "nope")
           , RoadmapInputRefused $
                Roadmap.SeveralItems
                    Roadmap.AfterFlag
                    "LOWER"
                    (Roadmap.lower :| [Roadmap.upper])
           , RoadmapInputRefused (Roadmap.BadNewItem "a b" "it holds a space")
           , RoadmapInputRefused (Roadmap.NotAForm Roadmap.RoleFlag "boss")
           , RoadmapInputRefused Roadmap.BlankWhy
           , briefNotStored Roadmap.AtUrl
           , briefNotStored Roadmap.BytesNotKept
           , briefNotStored (Roadmap.NotAnArtifact "it is a started line")
           , RoadmapEditRefused (Roadmap.NothingToChange Roadmap.lower)
           , RoadmapEditRefused (Roadmap.NotFailed Roadmap.lower)
           , RoadmapEditRefused (Roadmap.NothingToLeaveOpen Roadmap.lower)
           , RoadmapTakeRefused run . Roadmap.NotTaken $
                Roadmap.StartedThere (Roadmap.lower :| [Roadmap.upper])
           , RoadmapTakeRefused run Roadmap.OwnRoadmap
           ]
  where
    unsliced groups = StepRefused . Steps.FixSliceRefused . Steps.Unsliced groups
    briefNotStored =
        RoadmapInputRefused . Roadmap.BriefNotStored Roadmap.AddedItem (EventRef run 4)
    linkRefused = LinkRefused (EventRef run 5) (EventRef (runId "a1b2") 3)
    task = given.task
    slice = given.slice
    other = sliceId "s9"
    finding1 = Review.findingId "1.blockers.1"
    finding2 = Review.findingId "1.blockers.2"
    api = shardId "api"
    row = Problem.Row . Label
    unmet n = Problem.Unmet (Keyed (requirementId n) (Version 1))
    qid = given.qid
    run = given.run
    folds =
        [ NotStarted
        , StartedTwice
        , OtherRun run
        , Barred run (AfterStop (Stop (Gave Blocked) "why"))
        , Barred run NotStopped
        , Barred run AfterFinish
        , NoEdge Out (EventName (StateName "plan") (OutcomeName "done"))
        , NotSkippable "engineer/ready"
        , OutOfBudget cap 3
        , StillOpen 2
        , NothingToExtend
        , NothingToReplan (verbatim "it's read-only")
        , SliceHeld (sliceId "s1")
        , TaskHeld (TaskId "t1")
        , NoSingleState (StateName "nowhere")
        , AskedTwice qid
        , NotPending qid
        , AlreadyForwarded qid
        , NotForwarded qid
        , IsParked qid
        , AnsweredOtherwise qid (Chose "yes")
        , NotAllowed (Ask.MayNotRule qid Lead Design)
        , NotAllowed (Ask.MustAnswer qid Worker Fact)
        , NotAllowed (Ask.NeverAskedOf User Stuck)
        , NotAllowed (Ask.NoBasis qid Security)
        , NotAllowed (Ask.ConfirmedRules qid Ask.Design)
        , NotAbove qid TheUser
        , UnknownBasis qid (Hashed (Digest "00000000deadbeef"))
        , childGraphRefused (Work.Unknown task)
        , childRefused (Work.StillRunning task run)
        , childRefused (Work.SpawnedTwice run)
        , childRefused (Work.UnknownChild run [runId "c4d5"])
        , childRefused (Work.ChildOver run)
        , childRefused (Work.AtWork task)
        , childRefused (Work.StopUntriaged run)
        , childRefused (Work.AwaitsUser run)
        , childRefused (Work.Busy (task :| []))
        , FanRefused (Task.Unmerged (task :| []))
        , FanRefused (Task.NotARound task)
        , FanRefused (Task.NotItsRound task (Url pull7))
        , childGraphRefused (Work.Exists task)
        , FanRefused (Task.TaskMerged task (Url pull7))
        , FanRefused Task.NoTaskAdded
        , FanRefused (Task.Taken task 3)
        , childRefused (Work.NotTasked run)
        , childGraphRefused (Work.Cycle (task :| []))
        , childGraphRefused (Work.Dropped task)
        , childGraphRefused (Work.Needed task (TaskId "t9" :| []))
        , sliceGraphRefused (Work.Unknown slice)
        , sliceGraphRefused (Work.Exists slice)
        , sliceGraphRefused (Work.Cycle (slice :| []))
        , sliceGraphRefused (Work.Dropped slice)
        , sliceGraphRefused (Work.Needed slice (other :| []))
        , SliceRefused (Work.Unsettled (slice :| []))
        , SliceRefused (Work.Full 8)
        , SliceRefused (Work.Unstopped slice)
        , SliceRefused (Work.NotLive slice (Work.Revision 2))
        , SliceRefused (Work.VersionDone slice (Work.Revision 1))
        , SliceRefused (Work.OutOfRetries slice (Work.Revision 1))
        , SliceRefused (Work.OutOfSuccessors slice (Work.Revision 1))
        , SliceRefused (Work.OutOfAttempts slice 4)
        , SliceRefused (Work.NeverSent slice (Work.Revision 1))
        , SliceRefused (Work.EndedAlready slice (Work.Revision 1))
        , NoSlice
        , RequirementRefused (Requirement.Unknown requirement)
        , RequirementRefused (Requirement.Dropped requirement)
        , RequirementRefused (Requirement.Taken requirement)
        , ReviewerRefused (Reviewer.KeptLocked given.reviewer)
        , reviewerGraphRefused (Work.Unknown given.reviewer)
        , reviewerGraphRefused (Work.Exists given.reviewer)
        , reviewerGraphRefused (Work.Dropped given.reviewer)
        , VerifierUnbriefed (VerifierGroup 1)
        , ReviewRefused (Log.UnknownFinding finding1)
        , ReviewRefused (Log.FindingTaken finding1)
        , ReviewRefused (Log.ShardTaken api)
        , ReviewRefused (Log.UnknownShard api)
        , ReviewRefused Log.MixedShards
        , ReviewRefused (Log.ShardReviewed api (given.reviewer :| []))
        , ReviewRefused (Log.Unassigned (Review.path "src/Api.hs" :| []))
        , ReviewRefused (Log.Unmatched (Review.path "src/Gone.hs" :| []))
        , ReviewRefused . Log.SeamsMissing $
            shardOf "api" ["src/Api.hs"] :| [shardOf "ui" ["src/Ui.hs"]]
        , ReviewRefused $
            Log.SeamsTests (shardOf "seams" ["src/Wire.hs"]) {Log.scope = Log.TestsOnly}
        , ReviewRefused $
            Log.ShardTooLarge
                (Log.ReadShard (shardOf "api" ["src"]))
                ( Review.path "src/F1.hs"
                    :| [Review.path ("src/F" <> Text.pack (show n) <> ".hs") | n <- [2 .. 13 :: Int]]
                )
        , ReviewRefused $
            Log.PortsMissing
                (shardOf "api" ["src/Api.hs"]) {Log.ports = [Review.path "src/Old.hs"]}
                (Review.path "src/Old.hs" :| [])
        , ReviewRefused (Log.NothingToDefer (Review.path "gen"))
        , ReviewRefused (Log.DeferredTwice (Review.path "src"))
        , ReviewRefused (Log.GatheredTwice (Log.BodyOf Log.Risk))
        , ReviewRefused (Log.GatherIncomplete (Log.DiffIndexKind :| []))
        , ReviewRefused (Log.NotThisRound (Review.findingId "2.blockers.1"))
        , ReviewRefused (Log.NotNew finding1)
        , ReviewRefused . Log.Unsettled $
            OnFinding finding1
                :| [OnFinding (Review.findingId "1.G1.2"), OnConcern concern]
        , ReviewRefused (Log.UnknownConcern concern)
        , ReviewRefused (Log.ConcernSettled concern)
        , ReviewRefused (Log.UnknownCause (causeId 3))
        , Unjudged
            (EventName (StateName "pick") (OutcomeName "final"))
            (requirement :| [])
        , Ungroupable live (Requirement.NotLive (requirementId 9 :| []))
        , Ungroupable live (Requirement.Overlapping (requirement :| []))
        , Ungroupable live (Requirement.Ungrouped (requirement :| []))
        , Ungroupable live (Requirement.TooManyGroups 2 1)
        , NotAtFan
        , NotVoidable 4
        , VoidBreaks 4 StartedTwice (pure 5)
        , UnknownGap
            5
            (Gap.Moves . Gap.Close . Gap.WontFix $ oneLine "it's out of scope")
            [EventRef run 4]
        , GapClosed (EventRef run 5) Gap.Code (Gap.WontFix (oneLine "out of scope"))
        , GapLinked
            (EventRef run 5)
            (EventRef run 3)
            (Gap.Moving . Gap.Close . Gap.Fixed $ uri pull7)
        , GapPending (EventRef run 5) (uri pull7)
        , SpanNotOpen (SpanId 6)
        , EpicRefused (Epic.EpicExists epic)
        , EpicRefused (Epic.EpicNotOpen epic)
        , EpicRefused (Epic.EpicNotReady epic)
        , EpicRefused (Epic.UnknownEpic epic)
        , EpicRefused (Epic.EpicUnmerged epic)
        , NoActiveInstruction 7 GoalInstruction [3, 6]
        , NoOpenNeed 8 [EventRef run 2]
        , UnknownItem given.run 9 [3, 6]
        , TierRefused 9 (pure CurrentGoal) Useful
        , MergeRefused 9 4 minBound
        , NotChiefsRun
        , RevivesMode 6 4
        ]
            <> map RoadmapRefused roadmaps
    roadmaps =
        map
            Roadmap.ItemGraph
            [ Work.Unknown Roadmap.lower
            , Work.Exists Roadmap.lower
            , Work.Dropped Roadmap.lower
            , Work.Cycle (Roadmap.lower :| [Roadmap.upper])
            , Work.Needed Roadmap.lower (Roadmap.upper :| [Roadmap.other])
            ]
            <> [ Roadmap.AlreadyMerged Roadmap.lower
               , Roadmap.BaseNotNeeded Roadmap.upper (pure Roadmap.lower)
               , Roadmap.BaseTakenOut Roadmap.upper (pure Roadmap.lower)
               , Roadmap.CodeInBranch Roadmap.upper (Roadmap.lower :| [Roadmap.other])
               , Roadmap.BaseMerged Roadmap.upper (pure Roadmap.lower)
               , Roadmap.NotABase Roadmap.upper Roadmap.lower
               , Roadmap.PrOfAnother Roadmap.upper Roadmap.onePr Roadmap.lower
               , Roadmap.PrClosed Roadmap.lower Roadmap.onePr
               , Roadmap.AlreadyStarted Roadmap.lower Roadmap.onePr
               , Roadmap.AlreadyDone Roadmap.lower
               , Roadmap.UserStepOpen Roadmap.lower Roadmap.loggingIn
               , Roadmap.FailureOpen Roadmap.lower Roadmap.buildBroke
               , Roadmap.NoPr Roadmap.lower
               , Roadmap.NoUserStep Roadmap.lower (Just Roadmap.buildBroke)
               , Roadmap.NotMerged Roadmap.lower
               , Roadmap.EndsAtMerge Roadmap.lower
               ]
    live = [requirement, requirementId 2]
    cap = case Map.elems g.caps of
        first : _ -> first
        [] -> error "the engineer's graph has no cap"

-- | The reviewer's refusals of the codes a slice's share: the same code, its own fix.
reviewerVariants :: Ids -> [CommandRefusal]
reviewerVariants given =
    map
        (StepRefused . Steps.ByFold . ReviewerRefused . Reviewer.SpanRefused)
        [ Work.Unsettled (given.reviewer :| [])
        , Work.Full 3
        , Work.Unstopped given.reviewer
        , Work.NotLive given.reviewer (Work.Revision 2)
        , Work.VersionDone given.reviewer (Work.Revision 1)
        , Work.OutOfRetries given.reviewer (Work.Revision 1)
        , Work.OutOfSuccessors given.reviewer (Work.Revision 1)
        , Work.OutOfAttempts given.reviewer 4
        , Work.NeverSent given.reviewer (Work.Revision 1)
        , Work.EndedAlready given.reviewer (Work.Revision 1)
        ]

-- | The refusals that name what is open, with none open.
noneOpen :: Ids -> [CommandRefusal]
noneOpen given =
    [ StepRefused . Steps.ByFold $
        UnknownGap 5 (Gap.Moves . Gap.Propose $ uri pull7) []
    , StepRefused . Steps.ByFold $ NoActiveInstruction 7 GoalInstruction []
    , StepRefused . Steps.ByFold $
        NoActiveInstruction 7 AutonomousInstruction [3]
    , StepRefused . Steps.ByFold $ NoOpenNeed 8 []
    , OutsideRunTree (EventRef given.run 10) (runId "a1b2") []
    , StepRefused . Steps.ByFold $
        Ungroupable [] (Requirement.NotLive (requirement :| []))
    ]

-- | The fold's refusal of a task's child run.
childRefused :: Work.ChildRefusal TaskId -> Refusal
childRefused = FanRefused . Task.WorkRefused

-- | The fold's refusal of an edit of the task plan.
childGraphRefused :: Work.Refusal TaskId -> Refusal
childGraphRefused = childRefused . Work.ChildGraph

-- | The fold's refusal of an edit of the slice plan.
sliceGraphRefused :: Work.Refusal SliceId -> Refusal
sliceGraphRefused = SliceRefused . Work.SpanGraph

-- | The fold's refusal of an edit of the reviewers' plan.
reviewerGraphRefused :: Work.Refusal Slot -> Refusal
reviewerGraphRefused = ReviewerRefused . Reviewer.SpanRefused . Work.SpanGraph

pull7 :: Text
pull7 = "https://github.com/o/r/pull/7"

requirement :: Requirement.RequirementId
requirement = requirementId 1

concern :: ConcernId
concern = Review.concernId "1.blockers.c1"

epic :: EpicName
epic = epicNamed "auth"

-- | Whether @state shard add@ reads the path back as written: no @.@ or @..@ segment.
shardPathRoundTrips :: Path -> Bool
shardPathRoundTrips path = Log.shardPath (pathText path) == Just path

-- | A shard under this id, assigning these paths.
shardOf :: Text -> [Text] -> Log.Shard
shardOf id' assigned =
    Log.Shard
        (shardId id')
        (titled ("the " <> id'))
        (titled "its files change together")
        (Review.path <$> NonEmpty.fromList assigned)
        []
        []
        Log.Whole
