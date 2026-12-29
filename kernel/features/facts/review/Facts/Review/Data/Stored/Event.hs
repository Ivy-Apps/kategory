-- | What a run logs of its review: the plan, the sources read, the findings and their verdicts.
module Facts.Review.Data.Stored.Event (
    ReviewEvent (..),
    reviewEventType,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Facts.Review.Data.Stored.Cause (CauseId, Listing, Owner)
import Facts.Review.Data.Stored.Finding (
    ConcernId,
    Decision,
    Discard,
    Finding,
    FindingId,
 )
import Facts.Review.Data.Stored.Raise (Raise)
import Facts.Review.Data.Stored.Reviewer (ReviewerId)
import Facts.Review.Data.Stored.ReviewerMove (ReviewerMove (..))
import Facts.Review.Data.Stored.Shard (Shard)
import Facts.Review.Data.Stored.Slot (Placed, ShardRef, Slot)
import Facts.Review.Data.Stored.Source (Source, SourceOrigin)
import Facts.Review.Data.Stored.Verification (Verification, VerifierGroup)
import Shared.Stored.FilePath (Path)
import Shared.Stored.Id (ShardId)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (Judgement, NonBlank)

data ReviewEvent
    = {- | A reviewer joins the review's plan on a shard: a locked one the
      kernel's rule seeded, or a requirement group's.
      -}
      ReviewerPlanted Placed
    | -- | A group's reviewer's slot leaves the plan: a tombstone, its id never used again.
      ReviewerDropped Slot
    | {- | The lead recorded a slot's worker by hand (@state reviewer
      spawned@, @state handback reviewer --reviewer@): a hook missed it.
      -}
      ReviewerMoved Slot ReviewerMove
    | -- | A source the review's reviewers read: gathered by this run, or inherited.
      ReviewGathered SourceOrigin Source
    | {- | The causes the skeptics of the review's risk listed, logged with
      the risk: once a run, as the risk is gathered once.
      -}
      CausesListed Listing
    | -- | A listed cause's owner, the lead's: the latest per cause stands.
      CauseOwned CauseId Owner
    | -- | A shard joins the review's plan: the same shard again is a no-op.
      ShardPlanned Shard
    | {- | A shard leaves the review's plan before its reviewers are planted
      (@state shard drop@): dropping one the plan lacks is a no-op.
      -}
      ShardDropped ShardId
    | {- | The lead leaves the diff's files under this path out of the plan,
      for this reason (@state shard defer@): they stay in the coverage count.
      -}
      FileDeferred Path NonBlank
    | -- | A reviewer read a file of the diff, in its shard.
      FileReviewed ReviewerId ShardRef Path
    | {- | A finding raised by a reviewer in its shard, posted by an earlier
      round, or raised by the lead from a reviewer's concern (@state concern
      raise@), which settles the concern: the same again is a no-op, another
      under its id is refused.
      -}
      FindingRaised Raise (Finding FindingId)
    | -- | The lead's call on a raised finding from here on: the latest wins.
      FindingTriaged FindingId Decision
    | {- | A verifier's verdict on a finding from here on: the latest wins. The
      check side refuses a verdict on a finding triage did not keep, before it
      is logged.
      -}
      FindingVerified FindingId Verification
    | {- | A verifier group joins the run on these kept findings: the kernel
      plants it as triage is done, within the cap at the run's Fuel.
      -}
      VerifierPlanted VerifierGroup (NonEmpty FindingId)
    | -- | Kept findings no verifier group took, as the cap was spent: they stay not checked.
      VerifiersPastCap (NonEmpty FindingId)
    | -- | The lead discarded an open concern at the triage, for this reason, which settles it.
      ConcernDropped ConcernId Discard
    | {- | A reviewer's judgement of a requirement in its slot, and its
      reason: the latest per requirement wins.
      -}
      RequirementJudged Slot RequirementId Judgement NonBlank
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
reviewEventType :: ReviewEvent -> Text
reviewEventType = \case
    ReviewerPlanted _ -> "reviewer_planted"
    ReviewerDropped _ -> "reviewer_dropped"
    ReviewerMoved _ move -> case move of
        ReviewerSent -> "reviewer_spawned"
        ReviewerHandedBack _ _ -> "reviewer_handed_back"
        ReviewerStopped -> "reviewer_stopped"
    ReviewGathered _ _ -> "gathered"
    CausesListed _ -> "causes_listed"
    CauseOwned _ _ -> "cause_owned"
    ShardPlanned _ -> "shard"
    ShardDropped _ -> "shard_dropped"
    FileDeferred _ _ -> "file_deferred"
    FileReviewed {} -> "file_reviewed"
    FindingRaised {} -> "finding"
    FindingTriaged _ _ -> "triaged"
    FindingVerified _ _ -> "verified"
    VerifierPlanted _ _ -> "verifier_planted"
    VerifiersPastCap _ -> "verifiers_past_cap"
    ConcernDropped _ _ -> "concern_dropped"
    RequirementJudged {} -> "requirement_judged"
