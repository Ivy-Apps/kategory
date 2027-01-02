{- | The rules an event a command records meets before the fold's own. Each
needs the log or several facts at once, and the fold takes what most of them
refuse, so every stored log replays.
-}
module Processes.Steps.Logic.Check (
    Refusal (..),
    checked,
    reviewRequirements,
    jobChanged,
    endsInTriage,
    triageRefused,
    outsidePlanStep,
) where

import Control.Applicative ((<|>))
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Graph.Flow (Name)
import Engine.Graph.Graph (OpenGraph, atStepOf)
import Engine.Graph.Step (EventName, SomeOutcome (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Event qualified as Event (EngineEvent (..))
import Facts.Feedback.Api qualified as Event (FeedbackEvent (..))
import Facts.Gaps.Api qualified as Event (GapEvent (..))
import Facts.Notes.Api qualified as Event (NoteEvent (..))
import Facts.Planning.Api (Outcome (ConfirmConfirmed))
import Facts.Planning.Api qualified as Event (PlanningEvent (..))
import Facts.Questions.Api (
    Asker (Itself),
    Asking (..),
    Kind (Confirm),
    Pending (..),
    Question (..),
    Waits (ForTriage),
 )
import Facts.Questions.Api qualified as Event (QuestionEvent (..))
import Facts.Requirements.Api (Requirements)
import Facts.Requirements.Api qualified as Event (RequirementEvent (..))
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (ReviewEvent (ReviewerPlanted))
import Facts.Review.Api qualified as Cause
import Facts.Review.Api qualified as Event (ReviewEvent (..))
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as ReviewLog
import Facts.Review.Api qualified as Reviewer
import Facts.Workgraph.Api (WorkgraphEvent (SliceChanged))
import Facts.Workgraph.Api qualified as Event (WorkgraphEvent (..))
import Facts.Workgraph.Api qualified as Slice
import Numeric.Natural (Natural)
import Processes.Steps.Logic.Pick qualified as Pick
import Run.Catalog (AnyOutcome (..), Layer (PlanLayer))
import Run.Commands (ownersDone, reviewPlanDone)
import Run.Edits qualified as Edits
import Run.Event (Envelope, Event (..))
import Run.Event qualified as Event
import Run.Fold (RequirementsAt (..))
import Run.Fold qualified as Fold
import Run.Lifecycle (Standing (..))
import Run.State (RunState (..))
import Run.State qualified as State
import Run.Strictness (Strictness (..))
import Shared.Stored.FilePath (Path)
import Shared.Stored.Id (ShardId)
import Shared.Stored.QId (QId)
import Shared.Stored.RequirementId qualified as Requirement (RequirementId)

-- | Why a command's event is refused before the run takes it.
data Refusal
    = -- | The fold's own rule, asked early or of the parent's requirements.
      ByFold State.Refusal
    | {- | A final pick judging these requirements not met while a Re-review
      is left. The fold takes it, so a log that holds one still replays.
      -}
      ReReviewLeft (NonEmpty Requirement.RequirementId)
    | {- | A pick that does not fit the fix slices live now
      ('Pick.fixSlicing'). The fold takes it, so a log that holds one still
      replays.
      -}
      FixSliceRefused Pick.FixSlicing
    | {- | A slice change to another worker's role once a worker was sent
      to the slice ('jobChanged'). The fold takes it, so a log that
      holds one still replays.
      -}
      SliceJobFixed Slice.Slice
    | {- | A @review_plan.done@ of a review run with no parent while no
      requirement is live: its verdict would judge nothing.
      -}
      NoRequirement
    | {- | A @review_plan.done@ whose plants leave more live reviewers than
      the cap at the run's Fuel, and how many shards a plan may have within
      it ('Reviewer.shardsFit'). The fold takes them, so a log planted past
      today's cap still replays.
      -}
      ReviewersPastCap Reviewer.PastCap Natural
    | {- | The step's end, a review's @review_plan.done@ or a pr-review's
      @owners.done@, that leaves these skeptics' causes with no reviewer
      to answer for them ('Cause.unownedCauses'), and the slots planted on
      the lanes their owners name, each with the shards it reads
      ('ReviewLog.slotShards'). The fold takes it, so a log older than owners
      still replays.
      -}
      UnownedCauses
        EventName
        (NonEmpty Cause.Unowned)
        [(Review.Slot, Maybe (NonEmpty ShardId))]
    | {- | A shard added or dropped, or a path deferred, away from
      @review_plan@: its reviewers are planted as that step ends, so a plan
      changed later has none.
      -}
      ShardOutsidePlan
    | {- | A cause's owner named away from @review_plan@: @review_plan.done@
      checks each owner against its plants, so an owner named later is
      never checked.
      -}
      OwnerOutsidePlan
    | {- | A strict review's research loop's @enough@ while none of its
      researchers handed back @READY@ with facts ('Fold.qualifies'): the loop.
      -}
      UnreadyResearch Name
    | {- | A review's research loop's @research@, a respawn, once its gather
      made this many, its cap ('Fold.researchRespawnCap'): the run stops.
      -}
      ResearchSpent Natural
    | {- | A triage's decision that does not hold: a keep on no live
      requirement, a duplicate of a finding not kept, or a false positive
      whose line the reviewed head lacks. The fold takes it, so every log
      replays.
      -}
      TriageRefused ReviewLog.TriageRefusal
    | {- | A @confirm.confirmed@ while the run's own Confirm question is
      pending ('confirmOpen'), and what that waits on. The fold takes it, so
      a log that holds one still replays.
      -}
      ConfirmUnanswered QId Waits
    | {- | The outcome that ends the run while this question waits for its
      triage ('endsInTriage'). The fold takes it, so a log that holds one
      still replays.
      -}
      EndsInTriage EventName QId
    deriving stock (Eq, Show)

{- | What the event at seq @n@ plants, once the run takes it by the checks a
command makes before the fold's own. The first that refuses is told.
-}
checked ::
    OpenGraph ->
    Strictness ->
    [Envelope] ->
    RequirementsAt Requirements ->
    RunState ->
    Natural ->
    Event ->
    Either Refusal (Maybe Fold.Plants)
checked g strict kept reviewing state n event = do
    -- A strict review plans on research: a loop's enough waits for a READY researcher with facts.
    case strict of
        Strict -> traverse_ (Left . UnreadyResearch) (Fold.unreadyResearch kept event)
        Lenient -> Right ()
    -- A review's gather that spent its misses spawns no researcher again: the run stops.
    traverse_ (Left . ResearchSpent) (Fold.spentResearch kept event)
    byFold (Fold.skipRefused g state n event)
    byFold (Fold.reviewerRefused state event)
    traverse_ Left (confirmOpen state.pending event)
    traverse_ Left (endsInTriage g state n event)
    -- The fold checks a run's own requirements as it appends; a parent's, this check.
    case reviewing of
        OwnLog -> Right ()
        ParentLog parent -> byFold (Fold.reviewHolds parent n event)
    traverse_ (Left . SliceJobFixed) (jobChanged state event)
    -- The groups' cap is the command's: the fold takes any count, so a log under a looser cap replays.
    byFold (Fold.groupsWithinCap reviewed state n event)
    {- Only a pick the fold takes: the fold refuses, and logs, one
    lacking a verdict. -}
    case ( Fold.reviewHolds reviewed n event
         , Pick.unmetWithReReviewLeft g state event
         , Pick.fixSlicing g state event
         ) of
        (Right (), rid : more, _) -> Left (ReReviewLeft (rid :| more))
        (Right (), [], Just unfit) -> Left (FixSliceRefused unfit)
        (Right (), [], Nothing) -> Right ()
        (Left _, _, _) -> Right ()
    -- The plan's laws and cap are the command's: the fold takes any plan, so every log replays.
    traverse_ Left (planRefusal reviewing state =<< plants)
    traverse_ Left (ownersRefusal state event)
    Right plants
  where
    reviewed = reviewRequirements reviewing state
    byFold = Bifunctor.first ByFold
    plants = Fold.plantedBy g state n event

-- | The requirements the run's review is checked against.
reviewRequirements :: RequirementsAt Requirements -> RunState -> Requirements
reviewRequirements at state = case at of
    OwnLog -> state.requirements
    ParentLog parent -> parent

{- | Why a @confirm.confirmed@ is refused: the run's own Confirm question is
pending. Not a child's, which confirms the child's plan, and none when no
Confirm was asked: the user may have confirmed in chat.
-}
confirmOpen :: [Pending] -> Event -> Maybe Refusal
confirmOpen pending event =
    listToMaybe
        [ ConfirmUnanswered open.asking.question.qid open.waits
        | Took _ (AnyOutcome PlanLayer (SomeOutcome _ _ ConfirmConfirmed)) <- [event]
        , open <- pending
        , open.asking.question.kind == Confirm
        , open.asking.from == Itself
        ]

{- | Why an outcome that ends the run is refused: a question, whoever asked it,
waits for this run's triage, and no command settles one once the run is over.
The run as the fold leaves it, past each await with no child left. None for an
event the fold refuses, as any of a stopped run. A child's hand-back that
closes the last await is not judged: no outcome of this run's ends it.
-}
endsInTriage :: OpenGraph -> RunState -> Natural -> Event -> Maybe Refusal
endsInTriage g state n event =
    listToMaybe
        [ EndsInTriage (Event.tookEvent scope outcome) open.asking.question.qid
        | Took scope outcome <- [Fold.inScope g state event]
        , Right after <- [Fold.applyEvent g state n event]
        , State.standingOf after == RunFinished
        , open <- state.pending
        , open.waits == ForTriage
        ]

{- | The slice as a change would leave it, when that gives it another
worker's role once a worker was sent to it: its job names that role
('Slice.roleOf'), so the role holds from the first send on. None for another
event. The fold takes such a change, so a log that holds one still replays.
-}
jobChanged :: RunState -> Event -> Maybe Slice.Slice
jobChanged state event =
    listToMaybe
        [ slice
        | OfWorkgraph (SliceChanged slice) <- [event]
        , not (null (Work.attemptsOf state.slices slice.id))
        , Just old <- [Work.lookupNode Slice.sliceKind state.slices slice.id]
        , Slice.roleOf old.job /= Slice.roleOf slice.job
        ]

{- | Why a @review_plan.done@ planting these reviewers is refused: its plan
of shards breaks a law ('ReviewLog.planHolds'), a review with no parent
has no live requirement to judge, its plants leave more live reviewers
than the cap at the run's Fuel, or a skeptic's cause has no reviewer to
answer for it among the slots planted so far and these plants.
-}
planRefusal ::
    RequirementsAt a -> RunState -> Fold.Plants -> Maybe Refusal
planRefusal reviewing state plants = case ReviewLog.planHolds state.review of
    Left broken -> Just (ByFold (State.ReviewRefused broken))
    Right ()
        | OwnLog <- reviewing
        , null (Requirement.live state.requirements) ->
            Just NoRequirement
        | otherwise ->
            ( (`ReviewersPastCap` plants.shardsFit)
                <$> Reviewer.pastCap
                    (State.fuelOf state)
                    (Edits.slotEdits plants.events)
                    state.reviewers
            )
                <|> unownedAt reviewPlanDone state planted
  where
    planted =
        Set.fromList
            ( Reviewer.liveSlots state.reviewers
                <> [Review.placedSlot placed | OfReview (ReviewerPlanted placed) <- plants.events]
            )

{- | Why a pr-review's @owners.done@ is refused: a skeptic's cause, listed
at the risk notes after the plan, has no owner among the slots the plan
planted.
-}
ownersRefusal :: RunState -> Event -> Maybe Refusal
ownersRefusal state = \case
    Took scope took
        | Event.tookEvent scope took == ownersDone ->
            unownedAt ownersDone state (Set.fromList (Reviewer.liveSlots state.reviewers))
        | otherwise -> Nothing
    OfEngine Event.Started {} -> Nothing
    OfEngine Event.Extended {} -> Nothing
    OfGap Event.Gapped {} -> Nothing
    OfEngine Event.Stopped {} -> Nothing
    OfEngine Event.Reopened {} -> Nothing
    OfEngine Event.Overridden {} -> Nothing
    OfEngine Event.Refused {} -> Nothing
    OfQuestion Event.Asked {} -> Nothing
    OfQuestion Event.RetaggedSecurity {} -> Nothing
    OfQuestion Event.RuledOn {} -> Nothing
    OfQuestion Event.Forwarded {} -> Nothing
    OfQuestion Event.Answered {} -> Nothing
    OfQuestion Event.QuestionParked {} -> Nothing
    OfWorkgraph Event.Spawning {} -> Nothing
    OfWorkgraph Event.Spawned {} -> Nothing
    OfWorkgraph Event.Resumed {} -> Nothing
    OfWorkgraph Event.Gone {} -> Nothing
    OfWorkgraph Event.HandedBack {} -> Nothing
    OfWorkgraph Event.TaskMoved {} -> Nothing
    OfWorkgraph Event.Held {} -> Nothing
    OfWorkgraph Event.ActedOn {} -> Nothing
    OfWorkgraph Event.TaskAdded {} -> Nothing
    OfWorkgraph Event.TaskChanged {} -> Nothing
    OfWorkgraph Event.TaskDropped {} -> Nothing
    OfEngine Event.Restarted {} -> Nothing
    OfEngine Event.WorkerHandedBack {} -> Nothing
    OfEngine Event.AgentEnded {} -> Nothing
    OfEngine Event.Voided {} -> Nothing
    OfEngine Event.WorktreeMoved {} -> Nothing
    OfNote Event.ArtifactLogged {} -> Nothing
    OfNote Event.Noted {} -> Nothing
    OfNote Event.Retiered {} -> Nothing
    Event.HandedOver {} -> Nothing
    OfEngine Event.SessionStarted {} -> Nothing
    OfGap Event.GapMoved {} -> Nothing
    OfGap Event.GapSourced {} -> Nothing
    OfGap Event.GapSame {} -> Nothing
    OfEngine Event.SpanStarted {} -> Nothing
    OfEngine Event.SpanEnded {} -> Nothing
    OfEngine Event.SpanBound {} -> Nothing
    OfWorkgraph Event.EpicMoved {} -> Nothing
    OfWorkgraph Event.TaskHead {} -> Nothing
    OfWorkgraph Event.TaskBaseChanged {} -> Nothing
    OfNote Event.Instructed {} -> Nothing
    OfEngine Event.Launched {} -> Nothing
    OfQuestion Event.UserNeeded {} -> Nothing
    OfQuestion Event.UserNeededDone {} -> Nothing
    OfNote Event.StopgapSet {} -> Nothing
    OfNote Event.StopgapUnset {} -> Nothing
    OfNote Event.UserMessage {} -> Nothing
    OfNote Event.FactLogged {} -> Nothing
    OfPlanning Event.PlanChanged {} -> Nothing
    OfWorkgraph Event.SliceAdded {} -> Nothing
    OfWorkgraph Event.SliceChanged {} -> Nothing
    OfWorkgraph Event.SliceDropped {} -> Nothing
    OfWorkgraph Event.SliceMoved {} -> Nothing
    OfRequirement Event.RequirementAdded {} -> Nothing
    OfRequirement Event.RequirementChanged {} -> Nothing
    OfRequirement Event.RequirementDropped {} -> Nothing
    OfFeedback Event.FedBack {} -> Nothing
    OfReview Event.ReviewerMoved {} -> Nothing
    OfReview Event.ReviewerPlanted {} -> Nothing
    OfReview Event.ReviewerDropped {} -> Nothing
    OfReview Event.ReviewGathered {} -> Nothing
    OfReview Event.CausesListed {} -> Nothing
    OfReview Event.CauseOwned {} -> Nothing
    OfReview Event.ShardPlanned {} -> Nothing
    OfReview Event.ShardDropped {} -> Nothing
    OfReview Event.FileDeferred {} -> Nothing
    OfReview Event.FileReviewed {} -> Nothing
    OfReview Event.ConcernDropped {} -> Nothing
    OfReview Event.FindingRaised {} -> Nothing
    OfReview Event.FindingTriaged {} -> Nothing
    OfReview Event.FindingVerified {} -> Nothing
    OfReview Event.VerifierPlanted {} -> Nothing
    OfReview Event.VerifiersPastCap {} -> Nothing
    OfReview Event.RequirementJudged {} -> Nothing
    Event.Observed {} -> Nothing
    Event.SelfResumed {} -> Nothing
    Event.HandedOut {} -> Nothing
    Event.OfEngine Event.Titled {} -> Nothing
    Event.Chief {} -> Nothing
    Event.Roadmap {} -> Nothing

{- | The causes the step's end @done@ leaves with no owner among @planted@,
and each planted slot on a lane they name, with the shards it reads.
-}
unownedAt :: EventName -> RunState -> Set Review.Slot -> Maybe Refusal
unownedAt done state planted =
    (\unowned -> UnownedCauses done unowned (sameLane unowned))
        <$> nonEmpty
            ( Cause.unownedCauses
                (Cause.causes state.review.causes)
                state.review.owners
                planted
            )
  where
    -- Descending, as 'ReviewLog.shardOrder' lists the shards.
    sameLane unowned =
        [ (slot, fmap (.id) <$> ReviewLog.slotShards state.review slot)
        | slot <- Set.toDescList planted
        , Just on <- [Cause.laneSlot slot]
        , on.lane `elem` [owner.lane | Cause.NotPlanted _ owner <- toList unowned]
        ]

-- | Why a triage is refused, of the requirements its review is checked against.
triageRefused ::
    Requirements ->
    [ReviewLog.LineAtHead] ->
    RunState ->
    [(Review.FindingId, Review.Decision)] ->
    [(Review.ConcernId, Review.Discard)] ->
    Maybe Refusal
triageRefused reviewed atHead state findings concerns =
    TriageRefused
        <$> ReviewLog.triageRefusal
            state.start.flow
            (map fst (Requirement.live reviewed))
            state.review
            findings
            concerns
            atHead

{- | Why an edit of a review's plan is refused: made away from its plan step,
before whose end its shards are planned and its reviewers planted, or one the
plan does not take, given the ported paths the checkout lacks. A cause's
owner is named there too, or at a pr-review's owners, whose end checks it
against the plants.
-}
outsidePlanStep ::
    [Path] -> RunState -> Event -> Maybe Refusal
outsidePlanStep absent state = \case
    OfReview (Event.CauseOwned _ _)
        | not (atPlan || atStepOf ownersDone state.at) -> Just OwnerOutsidePlan
        | otherwise -> Nothing
    OfReview (Event.ShardPlanned shard) ->
        outside
            <|> refusedBy (ReviewLog.plannable (`notElem` absent) shard state.review)
    OfReview (Event.ShardDropped _) -> outside
    OfReview (Event.FileDeferred path _) ->
        outside <|> refusedBy (ReviewLog.deferrable path state.review)
    Took _ _ -> Nothing
    OfEngine Event.Started {} -> Nothing
    OfEngine Event.Extended {} -> Nothing
    OfGap Event.Gapped {} -> Nothing
    OfEngine Event.Stopped {} -> Nothing
    OfEngine Event.Reopened {} -> Nothing
    OfEngine Event.Overridden {} -> Nothing
    OfEngine Event.Refused {} -> Nothing
    OfQuestion Event.Asked {} -> Nothing
    OfQuestion Event.RetaggedSecurity {} -> Nothing
    OfQuestion Event.RuledOn {} -> Nothing
    OfQuestion Event.Forwarded {} -> Nothing
    OfQuestion Event.Answered {} -> Nothing
    OfQuestion Event.QuestionParked {} -> Nothing
    OfWorkgraph Event.Spawning {} -> Nothing
    OfWorkgraph Event.Spawned {} -> Nothing
    OfWorkgraph Event.Resumed {} -> Nothing
    OfWorkgraph Event.Gone {} -> Nothing
    OfWorkgraph Event.HandedBack {} -> Nothing
    OfWorkgraph Event.TaskMoved {} -> Nothing
    OfWorkgraph Event.Held {} -> Nothing
    OfWorkgraph Event.ActedOn {} -> Nothing
    OfWorkgraph Event.TaskAdded {} -> Nothing
    OfWorkgraph Event.TaskChanged {} -> Nothing
    OfWorkgraph Event.TaskDropped {} -> Nothing
    OfEngine Event.Restarted {} -> Nothing
    OfEngine Event.WorkerHandedBack {} -> Nothing
    OfEngine Event.AgentEnded {} -> Nothing
    OfEngine Event.Voided {} -> Nothing
    OfEngine Event.WorktreeMoved {} -> Nothing
    OfNote Event.ArtifactLogged {} -> Nothing
    OfNote Event.Noted {} -> Nothing
    OfNote Event.Retiered {} -> Nothing
    Event.HandedOver {} -> Nothing
    OfEngine Event.SessionStarted {} -> Nothing
    OfGap Event.GapMoved {} -> Nothing
    OfGap Event.GapSourced {} -> Nothing
    OfGap Event.GapSame {} -> Nothing
    OfEngine Event.SpanStarted {} -> Nothing
    OfEngine Event.SpanEnded {} -> Nothing
    OfEngine Event.SpanBound {} -> Nothing
    OfWorkgraph Event.EpicMoved {} -> Nothing
    OfWorkgraph Event.TaskHead {} -> Nothing
    OfWorkgraph Event.TaskBaseChanged {} -> Nothing
    OfNote Event.Instructed {} -> Nothing
    OfEngine Event.Launched {} -> Nothing
    OfQuestion Event.UserNeeded {} -> Nothing
    OfQuestion Event.UserNeededDone {} -> Nothing
    OfNote Event.StopgapSet {} -> Nothing
    OfNote Event.StopgapUnset {} -> Nothing
    OfNote Event.UserMessage {} -> Nothing
    OfNote Event.FactLogged {} -> Nothing
    OfPlanning Event.PlanChanged {} -> Nothing
    OfWorkgraph Event.SliceAdded {} -> Nothing
    OfWorkgraph Event.SliceChanged {} -> Nothing
    OfWorkgraph Event.SliceDropped {} -> Nothing
    OfWorkgraph Event.SliceMoved {} -> Nothing
    OfRequirement Event.RequirementAdded {} -> Nothing
    OfRequirement Event.RequirementChanged {} -> Nothing
    OfRequirement Event.RequirementDropped {} -> Nothing
    OfFeedback Event.FedBack {} -> Nothing
    OfReview Event.ReviewerMoved {} -> Nothing
    OfReview Event.ReviewerPlanted {} -> Nothing
    OfReview Event.ReviewerDropped {} -> Nothing
    OfReview Event.ReviewGathered {} -> Nothing
    OfReview Event.CausesListed {} -> Nothing
    OfReview Event.FileReviewed {} -> Nothing
    OfReview Event.ConcernDropped {} -> Nothing
    OfReview Event.FindingRaised {} -> Nothing
    OfReview Event.FindingTriaged {} -> Nothing
    OfReview Event.FindingVerified {} -> Nothing
    OfReview Event.VerifierPlanted {} -> Nothing
    OfReview Event.VerifiersPastCap {} -> Nothing
    OfReview Event.RequirementJudged {} -> Nothing
    Event.Observed {} -> Nothing
    Event.SelfResumed {} -> Nothing
    Event.HandedOut {} -> Nothing
    Event.OfEngine Event.Titled {} -> Nothing
    Event.Chief {} -> Nothing
    Event.Roadmap {} -> Nothing
  where
    atPlan = atStepOf reviewPlanDone state.at
    outside = if atPlan then Nothing else Just ShardOutsidePlan
    refusedBy = either (Just . ByFold . State.ReviewRefused) (const Nothing)
