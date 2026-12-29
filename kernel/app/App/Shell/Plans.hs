-- | The plan of one command: a question asked, ruled, answered or parked, a triage, an edit held already.
module App.Shell.Plans (
    requirementsEdited,
    filedRef,
    similarLines,
    reviewerAlready,
    raisedFrom,
    askOwnPlan,
    askFromPlan,
    rulePlan,
    forwardPlan,
    answerPlan,
    parkPlan,
    stopPlan,
    parentsEdit,
    recordedAlready,
    triageOf,
    decisionsOf,
) where

import App.Command (CommandRefusal (..), answeredQid, notOpenYet, openQid)
import App.Next (Action (AwaitAnswer, Triage), deliver, ownAsk)
import App.Next qualified as Advice
import App.Record (Recording (..))
import App.Shell.Commit (
    Loaded (..),
    Output (..),
    Plan (..),
    Unplanned (..),
    Written (..),
    askedLine,
    explainIn,
    heldAlready,
    nextAsk,
    nextLine,
    printed,
    recorded,
    sliceAlready,
    unlogged,
    writtenDown,
 )
import App.Shell.Settled (delivered)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Child qualified as Event (Stop (..), StopCause (..))
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Event qualified as Event (EngineEvent (..))
import Engine.Run.Stored.Principal (Principal (..))
import Facts.Gaps.Api (OpenRoot (..), Scored (..), gapSameLine)
import Facts.Gaps.Api qualified as Event (GapEvent (..))
import Facts.Gaps.Api qualified as Gap
import Facts.Questions.Api (
    Above (ParentRun),
    Asker (..),
    Asking (..),
    Decider (..),
    Pending (asking, waits),
    Proposal (..),
    Question (..),
    QuestionEvent (..),
    Raise (..),
    Waits (..),
    kindName,
 )
import Facts.Questions.Api qualified as Ask
import Facts.Requirements.Api (RequirementEvent (..))
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (
    ConcernId,
    ReviewEvent (..),
    ReviewerMove (..),
    concernIdText,
    concernRaiseCommand,
    findingBlocks,
    slotText,
 )
import Facts.Review.Api qualified as Adr
import Facts.Review.Api qualified as Finding
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as ReviewLog
import Facts.Review.Api qualified as Reviewer
import Facts.Workgraph.Api (taskStateArgs)
import Facts.Workgraph.Logic.Slice qualified as Slice
import Processes.Handbacks.Api qualified as Attempt
import Processes.Steps.Api qualified as Steps
import Run.Event (Envelope (..), Event (..))
import Run.Fold (RequirementsAt (..))
import Run.Fold qualified as Fold
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.Stored.Id (EventRef (..), eventRefText, runIdText, shardIdText)
import Shared.Stored.QId (QId (..), qidText)
import Shared.Stored.Reply qualified as Ask (Reply (..))
import Shared.Stored.RequirementId qualified as Requirement (requirementIdText)
import Shared.Stored.RunLabel (RunLabel)
import Shared.Stored.StepArtifact (NonBlank, RunFlow (..), taskIdText)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (OneLine)
import Shared.Stored.Words (tshow)

{- | Each requirement these lines edit, as it stands after them: @R1 (v2):
<text>@ or @R1 dropped@, so the lead learns the id an add took.
-}
requirementsEdited :: RunState -> [Written] -> Output
requirementsEdited after =
    printed . foldMap standing . foldMap (editedBy . (.envelope.event))
  where
    standing = foldMap (<> "\n") . Requirement.statusLine after.requirements
    editedBy event =
        [rid | OfRequirement (RequirementAdded rid _) <- [event]]
            <> [rid | OfRequirement (RequirementChanged rid _) <- [event]]
            <> [rid | OfRequirement (RequirementDropped rid) <- [event]]

-- | The gap these lines logged, if they logged one.
filedRef :: [Written] -> Maybe EventRef
filedRef written =
    listToMaybe
        [ EventRef w.envelope.run w.envelope.seq
        | w <- written
        , OfGap (Event.Gapped _) <- [w.envelope.event]
        ]

{- | An open gap the new one may repeat, @similar: <run:seq> <score> <text>@,
and the link that makes it the new gap's root.
-}
similarLines :: EventRef -> Scored -> Text
similarLines new scored =
    "similar: "
        <> eventRefText scored.root.ref
        <> " "
        <> scoreText scored.score
        <> " "
        <> Gap.gapTextText scored.root.text
        <> "\nfix: "
        <> gapSameLine new scored.root.ref
        <> "\n"

-- | A score in [0, 1] with two decimals, rounded half to even, as @0.25@.
scoreText :: Rational -> Text
scoreText score = tshow whole <> "." <> Text.justifyRight 2 '0' (tshow hundredths)
  where
    (whole, hundredths) = (round (score * 100) :: Integer) `divMod` 100

{- | A reviewer's move that holds already, recorded by a hook and the lead
both: it logs nothing. A hand-back holds once no worker runs: the recorded
one's word may differ from this one's, so it names neither. When the
recorded one was rejected, its reason is given (the slot's latest, from
'ReviewLog.rejected'), and the lead's way on is the retry @state next@ names.
-}
reviewerAlready ::
    Map Review.Slot NonBlank -> Review.Slot -> ReviewerMove -> Plan
reviewerAlready rejected reviewer move = case (move, Map.lookup reviewer rejected) of
    (ReviewerSent, _) -> heldAlready (named "spawned")
    (ReviewerStopped, _) -> heldAlready (named "has no worker running to stop")
    (ReviewerHandedBack _ _, Nothing) -> heldAlready (named "has no worker running, its hand-back recorded")
    (ReviewerHandedBack _ _, Just why) ->
        Plan
            []
            ( \_ _ ->
                printed
                    ( named "has no worker running, its last hand-back rejected: "
                        <> Artifact.nonBlankText why
                        <> "\nspawn the retry state next names, never pipe it again: nothing written\n"
                        <> nextLine
                    )
            )
  where
    named what = "reviewer " <> slotText reviewer <> " " <> what

{- | The findings the lead raises from a concern, read strictly
('findingBlocks'), each naming it, as 'ReviewLog.raiseFrom' places them,
each followed by the kernel's drop of it, if any ('Attempt.kernelDrop').
Refused, writing nothing, for blocks that do not all read, and as
'ReviewLog.raiseFrom' refuses.
-}
raisedFrom ::
    RunFlow -> ReviewLog.ReviewLog -> ConcernId -> Text -> Either Unplanned Plan
raisedFrom flow review cid input = do
    findings <- Bifunctor.first (Told . unreadable) (findingBlocks diffPaths input)
    raises <-
        Bifunctor.first
            (Refusing . StepRefused . Steps.ByFold . State.ReviewRefused)
            (ReviewLog.raiseFrom cid findings review)
    Right (Plan (foldMap logged raises) (const recorded))
  where
    unreadable why =
        Failure
            BadInput
            ("the findings of " <> concernIdText cid)
            why
            (pure (concernRaiseCommand (concernIdText cid)))
    logged (raise, finding) =
        OfReview (FindingRaised raise finding)
            : toList
                ( Attempt.kernelDrop
                    flow
                    (ReviewLog.gatheredHunks review)
                    finding.id
                    finding.location
                )
    diffPaths = Set.fromList (map (.path) (ReviewLog.diffFiles review))

-- | The run's own question, sent by its row's rules or to the user, unless one like it is open.
askOwnPlan ::
    Loaded ->
    Ask.Kind ->
    Ask.Route ->
    OneLine ->
    Set RunLabel ->
    Either Unplanned Plan
askOwnPlan run kind how text labels = do
    unlogged (notOpenYet run.state Itself text)
    (question, events, line) <-
        Bifunctor.first
            (Told . notSent)
            (ownAsk run.state (nextAsk run) how kind text labels)
    Right (Plan events (\after _ -> askedLine question <> delivered after line))
  where
    notSent refusal =
        Failure
            BadInput
            ("--to user on a " <> kindName kind <> " question")
            (explainIn run.g run.state (State.NotAllowed refusal)).why
            ( pure
                ( "state ask --kind "
                    <> kindName kind
                    <> " <question>, without --to: the run answers it"
                )
            )

-- | A question a worker or a child run put to the run, for its triage, unless it is open already.
askFromPlan :: RunState -> Asking -> Set RunLabel -> Either Unplanned Plan
askFromPlan state asking labels =
    Plan [OfQuestion (Asked asking labels)] say
        <$ unlogged (notOpenYet state asking.from question.text)
  where
    question = asking.question
    say after _ =
        askedLine question
            <> delivered
                after
                (deliver Map.empty after.start (Triage question (Fold.triaging after asking)))

-- | The run's ruling on an open question, retagged first when it is raised to security.
rulePlan :: RunState -> Text -> Raise -> Proposal -> Either Unplanned Plan
rulePlan state raw raise proposal =
    unlogged (openQid state raw) <&> \qid ->
        Plan
            (retagging raise qid <> [OfQuestion (RuledOn qid proposal)])
            ( \after _ -> printed ("ruled " <> qidText qid <> "\n") <> writtenDown state after qid
            )

-- | An open question sent up, checked as the kind it goes on as.
forwardPlan :: RunState -> Text -> Raise -> Either Unplanned Plan
forwardPlan state raw raise = do
    qid <- unlogged (openQid state raw)
    raised <- case raise of
        AsAsked -> Right state
        ToSecurity ->
            Bifunctor.first
                (Refusing . StepRefused . Steps.ByFold)
                (Fold.retagged state qid)
    forwardable raised qid
    Right
        ( Plan
            ( retagging raise qid
                <> [OfQuestion (Forwarded qid (Ask.deliver state.start.principal))]
            )
            ( \after _ ->
                printed ("forwarded " <> qidText qid <> "\n")
                    <> mconcat
                        [ delivered after (deliver Map.empty after.start (AwaitAnswer p.asking.question))
                        | p <- after.pending
                        , p.asking.question.qid == qid
                        ]
            )
        )

-- | The line that makes a question a security one, when it is raised to that.
retagging :: Raise -> QId -> [Event]
retagging raise qid = case raise of
    AsAsked -> []
    ToSecurity -> [OfQuestion (RetaggedSecurity qid)]

-- | The answer that came down to a question, and what a reply outside its options asks for.
answerPlan ::
    RunState -> Text -> Ask.Reply -> Maybe Above -> Either Unplanned Plan
answerPlan state raw reply by = do
    qid <- unlogged (answeredQid state raw)
    events <- answerEvents state qid reply by
    Right
        ( Plan
            events
            ( \after _ ->
                printed
                    ( "answered "
                        <> qidText qid
                        <> "\n"
                        <> Text.unlines (otherNotes qid after.answers)
                    )
                    <> writtenDown state after qid
            )
        )
  where
    otherNotes qid answers =
        [ note
        | answer <- answers
        , answer.about.qid == qid
        , Just note <- [Ask.otherNote answer.about.kind answer.given]
        ]

-- | An open question left for a later answer, forwarded first when it still waits for triage.
parkPlan :: RunState -> Text -> OneLine -> Either Unplanned Plan
parkPlan state raw why = do
    qid <- unlogged (openQid state raw)
    forward <- forwardedFirst state qid
    Right
        ( Plan
            (forward <> [OfQuestion (QuestionParked qid why)])
            ( \after _ -> printed ("parked " <> qidText qid <> "\n") <> writtenDown state after qid
            )
        )

-- | The run stopped, and what its principal is told.
stopPlan :: Event.Stop Event.StopCause -> Plan
stopPlan stop =
    Plan
        [OfEngine (Event.Stopped stop)]
        ( \after _ ->
            printed "stopped\n"
                <> delivered after (deliver Map.empty after.start (Advice.Stopped stop))
        )

-- | A review run under a parent reviews the parent's requirements: it edits none of its own.
parentsEdit :: RequirementsAt a -> Recording -> Maybe Failure
parentsEdit reviewing recording = case reviewing of
    OwnLog -> Nothing
    ParentLog _ -> case recording of
        AddsRequirement _ -> Just refused
        Plain (OfRequirement (RequirementChanged _ _)) -> Just refused
        Plain (OfRequirement (RequirementDropped _)) -> Just refused
        Plain _ -> Nothing
        AtHead _ -> Nothing
        NamesFile {} -> Nothing
        Filing _ -> Nothing
        OnTask _ _ -> Nothing
        OnChild _ _ -> Nothing
        AddsTask _ -> Nothing
        ChangesTask _ _ -> Nothing
        HeadOf _ _ -> Nothing
        OnTasks _ _ -> Nothing
        NeedDone _ _ -> Nothing
        MovesTask _ _ -> Nothing
        AddsSlice {} -> Nothing
        ChangesSlice {} -> Nothing
        MovesSlice _ _ -> Nothing
        Judging _ _ -> Nothing
        JoinsFix _ -> Nothing
        Triaging {} -> Nothing
        Picking {} -> Nothing
  where
    refused =
        Failure
            BadInput
            "a requirement's edit"
            "a review run under a parent run reviews the parent's requirements: it keeps none of its own"
            (pure "state requirement add|change|drop in the parent run's worktree")

{- | The plan of a recording whose goal holds already: it logs nothing, so a
merge typed again is undone by voiding the one merge, and a worker's spawn or
stop, recorded by the hook and the lead both, is logged once.
-}
recordedAlready :: RunState -> Recording -> Maybe Plan
recordedAlready state = \case
    Plain (OfReview (ShardDropped shard))
        | Map.notMember shard state.review.plan ->
            Just (heldAlready ("shard " <> shardIdText shard <> " dropped"))
    MovesTask task moved
        | Fold.holdsAlready state task moved ->
            Just
                (heldAlready ("task " <> taskIdText task <> " " <> taskStateArgs moved))
    MovesSlice slice move
        | let moved = move (Slice.liveVersion state.slices slice)
        , Slice.holds (State.fuelOf state) slice moved state.slices ->
            Just (sliceAlready slice moved)
    Plain (OfReview (ReviewerMoved reviewer move))
        | Reviewer.holds (State.fuelOf state) reviewer move state.reviewers ->
            Just (reviewerAlready state.review.rejected reviewer move)
    Plain (OfRequirement (RequirementChanged rid text))
        | Requirement.changed rid text state.requirements == Right state.requirements ->
            Just
                ( heldAlready
                    ("requirement " <> Requirement.requirementIdText rid <> " at this text")
                )
    Plain (OfRequirement (RequirementDropped rid))
        | Requirement.dropped rid state.requirements == Right state.requirements ->
            Just
                (heldAlready ("requirement " <> Requirement.requirementIdText rid <> " dropped"))
    -- Any other event, or a goal above that does not hold yet, is logged.
    Plain _ -> Nothing
    MovesTask _ _ -> Nothing
    MovesSlice _ _ -> Nothing
    AtHead _ -> Nothing
    NamesFile {} -> Nothing
    Filing _ -> Nothing
    OnTask _ _ -> Nothing
    OnChild _ _ -> Nothing
    AddsTask _ -> Nothing
    ChangesTask _ _ -> Nothing
    HeadOf _ _ -> Nothing
    OnTasks _ _ -> Nothing
    NeedDone _ _ -> Nothing
    AddsSlice {} -> Nothing
    ChangesSlice {} -> Nothing
    AddsRequirement _ -> Nothing
    Judging _ _ -> Nothing
    JoinsFix _ -> Nothing
    Triaging {} -> Nothing
    Picking {} -> Nothing

{- | What a triage decides, in the order given: each finding's decision, and
each concern's drop. No other recording decides any.
-}
triageOf ::
    Recording ->
    Maybe ([(Finding.FindingId, Finding.Decision)], [(ConcernId, Finding.Discard)])
triageOf = \case
    Triaging findings concerns _ _ -> Just (findings, concerns)
    Plain _ -> Nothing
    AtHead _ -> Nothing
    NamesFile {} -> Nothing
    Filing _ -> Nothing
    OnTask _ _ -> Nothing
    AddsTask _ -> Nothing
    ChangesTask _ _ -> Nothing
    OnChild _ _ -> Nothing
    HeadOf _ _ -> Nothing
    OnTasks _ _ -> Nothing
    NeedDone _ _ -> Nothing
    MovesTask _ _ -> Nothing
    AddsSlice {} -> Nothing
    ChangesSlice {} -> Nothing
    MovesSlice _ _ -> Nothing
    AddsRequirement _ -> Nothing
    Judging _ _ -> Nothing
    JoinsFix _ -> Nothing
    Picking {} -> Nothing

{- | The decisions a triage logs before its outcome, each its own event, in
the order given: the findings', then the concerns' drops.
-}
decisionsOf :: Recording -> [Event]
decisionsOf = foldMap decided . triageOf
  where
    decided (findings, concerns) =
        map (OfReview . uncurry FindingTriaged) findings
            <> map (OfReview . uncurry ConcernDropped) concerns

-- | The events of an answer: forwarded first if still in triage, so one command takes it from triage to closed.
answerEvents ::
    RunState -> QId -> Ask.Reply -> Maybe Above -> Either Unplanned [Event]
answerEvents state qid reply by = do
    above <- unlogged (answeredBy state.start.principal qid by)
    forward <- forwardedFirst state qid
    Right (forward <> [OfQuestion (Answered qid reply above InAgentSession)])

{- | Who an answer is from: whoever @--by@ names, else whoever relays it to
the run's agent, the user or the caller. A parent run writes its answer down
itself, so the agent of a run under one gives none: it would close here a
question the parent still holds open.
-}
answeredBy :: Principal -> QId -> Maybe Above -> Either Failure Above
answeredBy principal qid = \case
    Just above -> Right above
    Nothing -> case Ask.deliver principal of
        Ask.TheUser -> Right Ask.TheUser
        Ask.TheCaller -> Right Ask.TheCaller
        ParentRun parent ->
            Left
                ( Failure
                    BadInput
                    ("the answer to " <> qidText qid)
                    ("the parent run " <> runIdText parent <> " answers it")
                    ( pure
                        "hand it back as state next prints; the parent's answer comes down to this run"
                    )
                )

{- | A question still in triage is forwarded first, to whoever answers it,
before this run answers or parks it. A row that must answer it itself
refuses the forward ('Ask.passOn'), and so does a confirmed run one bound
for the user ('forwardable').
-}
forwardedFirst :: RunState -> QId -> Either Unplanned [Event]
forwardedFirst state qid = case (.waits) <$> State.pendingAt state qid of
    Just ForTriage ->
        [OfQuestion (Forwarded qid (Ask.deliver state.start.principal))]
            <$ forwardable state qid
    Just ForAnswer -> Right []
    Just (ForLater _) -> Right []
    Nothing -> Right []

{- | The shell's refusal of a forward the fold would replay: once the run's
plan is confirmed, the run rules on a question bound for the user.
-}
forwardable :: RunState -> QId -> Either Unplanned ()
forwardable state =
    Bifunctor.first (Refusing . StepRefused . Steps.ByFold)
        . Fold.forwardRefused state
