-- | What a worker's hand-back finishes: its slice's version, or its step.
module Processes.Handbacks.Logic.Done (
    sliceEnded,
    HandsBack (..),
    Commits (..),
    doneOf,
) where

import Control.Monad (mfilter)
import Data.Foldable (fold, traverse_)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Graph.Flow (ScopePath)
import Engine.Graph.Step (Outcome, Sing, SomeStep (..), StepSet, stepName)
import Engine.Graph.Stored.AgentRole (AgentRole, roleText)
import Engine.Graph.Stored.StateName (stateNameText)
import Engine.Plan.Work (Kind (..))
import Engine.Plan.Work qualified as Work
import Facts.Delivery.Api (Outcome (..))
import Facts.Delivery.Api qualified as Ship
import Facts.Planning.Api (Outcome (..))
import Facts.Planning.Api qualified as Gather
import Facts.Planning.Api qualified as Plan
import Facts.Planning.Api qualified as Ticket
import Facts.Review.Api (Outcome (..))
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as ReviewRun
import Facts.Workgraph.Api (
    Outcome (..),
    Slice (..),
    SliceEnding (..),
    SliceJob (..),
    SliceMove (..),
    WorkgraphEvent (SliceMoved),
 )
import Facts.Workgraph.Api qualified as Build
import Facts.Workgraph.Api qualified as Fan
import Facts.Workgraph.Api qualified as Slice
import Processes.Handbacks.Data.Derived.Handback (Handback (..), Token (..))
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Run.Catalog (AnyStep (..), KnownLayer, Layer (..))
import Run.Event (Event (OfWorkgraph), tookIn)
import Run.State (RunState (..))
import Shared.Stored.Id (SliceId, sliceIdText)
import Shared.Stored.StepArtifact (Sha)

{- | The slice's worker ended by its hand-back, at the version its @Brief:@
line names, else the one its latest running worker was briefed at: @READY@
does the version, @FAILED@ or @BLOCKED@ fails it, and a @Remaining:@ line,
a question or an @AWAIT@ hands it over unfinished. A fix slice's fixer's
@Touches:@ line is kept, none when it has none. Only the slice's job's
worker, by the agent's family ('Slice.roleOf'), works a slice; any other
role's hand-back ends none. An implementer works only a slice, while a
fixer also works outside one: the 10x's fixer of a PR's requested changes.
-}
sliceEnded ::
    RunState ->
    AgentRole ->
    AgentRole ->
    Maybe SliceId ->
    Handback ->
    Either Refusal [Event]
sliceEnded state family agent slice handback = case (Set.member family Slice.sliceKind.workers, slice) of
    (False, _) -> Right []
    (True, Nothing)
        | family == Slice.roleOf Builds ->
            Left . Why $
                "an implementer's hand-back ends its slice: state handback "
                    <> roleText agent
                    <> " --slice <id>"
        | otherwise -> Right []
    (True, Just named) -> do
        let job = (.job) <$> Work.lookupNode Slice.sliceKind state.slices named
            version = fromMaybe (Slice.briefedAt state.slices named) handback.brief
        traverse_ (Left . workedBy named) . mfilter (/= family) $ Slice.roleOf <$> job
        ending <- sliceEnding handback.remaining handback.token
        Right
            [OfWorkgraph (SliceMoved named (WorkerEnded version ending (touched job)))]
  where
    -- A slice the plan lacks touches nothing: its record is refused by name.
    touched = \case
        Just (Fixes _) -> fold handback.touches
        Just Builds -> Set.empty
        Nothing -> Set.empty

-- | The refusal of a slice's hand-back from another role than its worker's.
workedBy :: SliceId -> AgentRole -> Refusal
workedBy slice worker =
    Why $
        Slice.sliceText slice
            <> " is worked by its "
            <> roleText worker
            <> ": state handback "
            <> roleText worker
            <> " --slice "
            <> sliceIdText slice

-- | How a slice's worker ended, by its @Remaining:@ line, else its token.
sliceEnding :: Maybe Text -> Maybe Token -> Either Refusal SliceEnding
sliceEnding remaining token = case (remaining, token) of
    (Just _, _) -> Right BriefHandedOver
    (Nothing, Just (Ready _)) -> Right BriefDone
    (Nothing, Just (Failed _)) -> Right BriefFailed
    (Nothing, Just (Blocked _)) -> Right BriefFailed
    (Nothing, Just (NeedsDecision _)) -> Right BriefHandedOver
    (Nothing, Just (Await _ _)) -> Right BriefHandedOver
    (Nothing, Just (AwaitHandover _)) -> Right BriefHandedOver
    (Nothing, Nothing) -> Left NoToken

{- | How a step's worker hands back: a report in its own shape, which needs
no token (a reviewer's table, a refine pass's findings), or a token line.
-}
data HandsBack = AsReport | WithToken

{- | The commits a step's done may name: the worktree's HEAD, and those the
hand-back's own lines name.
-}
data Commits = Commits
    { worktreeHead :: Maybe Sha
    , reviewedHead :: Maybe Sha
    , simplified :: Maybe Sha
    }

{- | One arm per layer, each total over its steps: how the step's worker
hands back, and its outcome in the step's scope.
-}
doneOf :: Commits -> ScopePath -> AnyStep -> (HandsBack, Either Refusal [Event])
doneOf commits scope (AnyStep l (SomeStep s)) = case l of
    GatherLayer -> case s of
        Gather.Research -> tokened (took Gather.ResearchHandedBack)
        Gather.Interview -> inline s
        Gather.DeriskResearch -> tokened (took Gather.DeriskResearchHandedBack)
        Gather.DeriskInterview -> inline s
        Gather.Discuss -> inline s
        Gather.Notes -> inline s
        Gather.Detect -> inline s
    PlanLayer -> case s of
        Plan.SimplifyP -> reported (took SimplifyPlanDone)
        Plan.GeneralizeP -> reported (took GeneralizePlanDone)
        Plan.StandardsP -> reported (took StandardsPlanDone)
        Plan.AlignP -> reported (took AlignPlanDone)
        Plan.PlanS -> inline s
        Plan.Present -> inline s
        Plan.Confirm -> inline s
        Plan.Adjust -> inline s
        Plan.Adopt -> inline s
    BuildLayer -> case s of
        -- A forked child: a hand-back ends its slice's worker alone ('sliceEnded'), and the slices' await moves on by itself.
        Build.ImplementSlice -> tokened (Right [])
        Build.Implement -> inline s
        Build.Refactor -> tokened (took . RefactorDone =<< atHead)
        Build.Draft -> inline s
        Build.SliceS -> inline s
    ReviewLayer -> case s of
        -- Historical: no flow draws it, so no worker hands it back.
        Review.Review -> inline s
        -- The child review run's hand-back settles the review await, then this join passes.
        Review.Judged -> inline s
        -- A forked child: a hand-back ends its fix slice's fixer alone ('sliceEnded'), and the fixers' await moves on by itself.
        Review.FixSlice -> tokened (Right [])
        -- The join: the lead records it once every fixer's branch is merged.
        Review.Fix -> inline s
        Review.PickRows -> inline s
        Review.ReReview ->
            reported
                (took . ReReviewRows =<< required "Reviewed head: <sha>" commits.reviewedHead)
    -- The review-lead runs each of its run's steps itself, but the forked one.
    ReviewRunLayer -> case s of
        -- A forked child: a hand-back ends its reviewer's worker alone, and the reviewers' await moves on by itself.
        ReviewRun.ReviewGroup -> reported (Right [])
        -- A verifier's hand-back ends its group's worker alone, and the verifiers' await moves on by itself.
        ReviewRun.Verify -> reported (Right [])
        -- The kernel takes these: verify_plan in triage.done's write, verified as the await leaves.
        ReviewRun.VerifyPlan -> inline s
        ReviewRun.Verified -> inline s
        ReviewRun.GatherSources -> inline s
        ReviewRun.ReviewPlanS -> inline s
        ReviewRun.Owners -> inline s
        ReviewRun.TriageS -> inline s
        ReviewRun.HandBack -> inline s
    ShipLayer -> case s of
        Ship.Describe -> tokened (took . DescribeDone =<< atHead)
        Ship.Visual -> tokened (took . VisualDone =<< atHead)
        Ship.SimplifyPR ->
            tokened
                ( took . SimplifyPrDone
                    =<< maybe (Left (NoSimplified commits.worktreeHead)) Right commits.simplified
                )
        Ship.FixPR -> tokened (took . FixPrDone =<< atHead)
        Ship.AwaitCi -> inline s
        Ship.Ready -> inline s
        Ship.Gaps -> inline s
    TicketLayer -> case s of
        Ticket.WriteTicket -> inline s
        Ticket.Explain -> inline s
        Ticket.Doc -> inline s
        Ticket.Brief -> inline s
        Ticket.ReviewCode -> reported (took Ticket.ReviewCodeHandedBack)
    FanLayer -> case s of
        Fan.Breakdown _ -> inline s
        Fan.Merge _ -> inline s
    PickLayer -> inline s
    FuelLayer -> inline s
  where
    took :: (KnownLayer k) => Outcome (s :: k) l -> Either Refusal [Event]
    took outcome = Right [tookIn scope outcome]
    reported events = (AsReport, events)
    tokened events = (WithToken, events)
    inline :: (StepSet k) => Sing (s :: k) -> (HandsBack, Either Refusal [Event])
    inline step =
        ( WithToken
        , Left . Why $
            stateNameText (stepName step) <> " has no done a subagent hands back"
        )
    atHead = required "HEAD (run it in the worktree)" commits.worktreeHead
    required :: Text -> Maybe a -> Either Refusal a
    required what = maybe (Left . Why $ "no " <> what) Right
