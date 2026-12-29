-- | The pr-review flow: a review of any pull request, run by CI.
module Flows.Review.Logic.Flow (prReview, PrReviewS) where

import Engine.Graph.Combinator (ParallelS, parallel, upTo, upToByFuel)
import Engine.Graph.Effect (Eff (PickE), Handler (PickHandler))
import Engine.Graph.Flow (
    CapTarget (..),
    Flow (..),
    Group (..),
    Runner (..),
    Shape (..),
 )
import Engine.Graph.Meter (AtCap (..))
import Engine.Graph.Stored.Step.Fuel (FuelStep (Fuel), Sing (Fuel))
import Engine.Graph.Ty (TyOf (..))
import Facts.Planning.Data.Stored.Step.Gather (GatherStep (..), Sing (..))
import Facts.Review.Data.Stored.Step.ReviewRun (
    ReviewRunStep (..),
    Sing (..),
    riskLoop,
 )
import Facts.Review.Data.Stored.Step.ReviewRun qualified as Roles (
    reviewer,
    verifier,
 )
import Facts.Workgraph.Data.Stored.Step.Fan qualified as Fan
import Flows.Blocks.Api (MergedS, ResearchersS, researchers)

{- | The pr-review flow, led by the review-lead. One skeptic forks in the
risk scope as the run starts and works while the lead plans: its spawn is
the risk research's, so the skeptic comes first ("App.Ready").
Each regroup round awaits it, so its hand-back lists the causes at the risk
notes, then the @owners@ step names each cause's owner reviewer before the
reviewers spawn. On a later round the await passes at once. Once triage is
done a verifier checks each group of kept findings the kernel planted
("Facts.Review.Logic.Verifiers"), then the lead hands back.
-}
prReview :: Flow PrReviewS 'Ctx 'Nothing 'Findings
prReview =
    Handle PickHandler $
        Do Fuel
            :> Do GatherSources
            -- Outside the loop, so the skeptic's hand-back routes to this fork.
            :> Scope riskLoop (upTo 1 Stop (ForkOf researchers DeriskResearch))
            :> Loop
                "regroup"
                ( Do ReviewPlanS
                    :> Scope riskLoop (Await researchers :> Do Notes)
                    :> Do Owners
                    :> parallel reviewers (Do ReviewGroup)
                    -- Stop, as 'Flows.Blocks.Logic.Block.reviewCore' says.
                    :> Capped (upToByFuel 1 2 3) Stop (Step TriageS)
                )
            -- The kernel takes verify_plan in triage.done's write: the groups are its list.
            :> Do VerifyPlan
            :> parallel verifiers (Do Verify)
            :> Do Verified
            :> Do HandBack
  where
    reviewers = Group Fan.reviewAgents (Agents Roles.reviewer)
    -- The run's verifiers: the await waits on its planted groups too ('Fan.awaitedNamed').
    verifiers = Group Fan.verifiers (Agents Roles.verifier)

type PrReviewS =
    HandleS
        PickE
        ( DoS Fuel
            :>> DoS GatherSources
            :>> ResearchersS DeriskResearch
            :>> LoopS
                    ( DoS ReviewPlanS
                        :>> MergedS
                        :>> DoS Owners
                        :>> ParallelS (DoS ReviewGroup)
                        :>> CappedS (DoS TriageS)
                    )
            :>> DoS VerifyPlan
            :>> ParallelS (DoS Verify)
            :>> DoS Verified
            :>> DoS HandBack
        )
