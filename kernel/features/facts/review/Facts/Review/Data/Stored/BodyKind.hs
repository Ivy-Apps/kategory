{- | The kinds of text a review gathers, and who reads which. Its own module
so "Facts.Review.Data.Stored.Step.ReviewRun" can name them without reaching the run layer that
"Facts.Review.Logic.Log" imports.
-}
module Facts.Review.Data.Stored.BodyKind (
    BodyKind (..),
    bodyKindText,
    requiredAtGather,
    Reader (..),
    readBy,
    Budget (..),
    sourceBudget,
    kindBudget,
    fenceRoom,
    bodyCap,
    claimCap,
) where

import Data.Text (Text)
import Shared.Stored.PrSource (linkedIssueName, prBodyName)

{- | A source the log holds as its text, which may be empty: none was found.
Not every kind is always logged: a gather may leave an optional kind out
('requiredAtGather').

The constructor order is the reading priority: a reader under a cap reads
the kinds in this order, so the first are the last cut. The log names a
kind by its text, never by its place, so the order is free to change.
-}
data BodyKind
    = PrBody
    | Risk
    | RepoRules
    | CodeContext
    | LinkedIssue
    | SimilarPrs
    | EarlierThreads
    | {- | The ADRs at the PR head, one line each. Last, so a cap never cuts
      an older kind for it.
      -}
      AdrIndex
    deriving stock (Eq, Ord, Show, Enum, Bounded)

bodyKindText :: BodyKind -> Text
bodyKindText = \case
    PrBody -> prBodyName
    LinkedIssue -> linkedIssueName
    RepoRules -> "repo_rules"
    SimilarPrs -> "similar_prs"
    EarlierThreads -> "earlier_threads"
    CodeContext -> "code_context"
    Risk -> "risk"
    AdrIndex -> "adr_index"

{- | Whether a gather is whole only once it logged this kind. An optional
kind is logged only when found, so a log an older kernel wrote, which never
knew it, still replays.
-}
requiredAtGather :: BodyKind -> Bool
requiredAtGather = \case
    PrBody -> True
    Risk -> True
    RepoRules -> True
    CodeContext -> True
    LinkedIssue -> True
    -- A repo with no ADR logs none.
    AdrIndex -> False
    SimilarPrs -> True
    EarlierThreads -> True

{- | Who reads the gathered sources: the lead at @review_plan@, which writes
the requirements and shards from them, a reviewer, in its packet, or a
verifier, in its brief.
-}
data Reader = PlanLead | ReviewerSlot | Verifier
    deriving stock (Eq, Show)

-- | The kinds this reader is shown, in reading priority.
readBy :: Reader -> [BodyKind]
readBy reader = filter (readsSource reader) [minBound .. maxBound]

-- | Whether this reader is shown this kind of source.
readsSource :: Reader -> BodyKind -> Bool
readsSource = \case
    PlanLead -> \case
        PrBody -> True
        Risk -> True
        RepoRules -> True
        CodeContext -> True
        LinkedIssue -> True
        AdrIndex -> True
        SimilarPrs -> True
        -- What reviewers and humans said in earlier rounds shapes the requirements.
        EarlierThreads -> True
    ReviewerSlot -> \case
        PrBody -> True
        Risk -> True
        RepoRules -> True
        CodeContext -> True
        LinkedIssue -> True
        AdrIndex -> True
        -- Planning reads them; in a reviewer's packet they cost tokens and found nothing (#838).
        SimilarPrs -> False
        EarlierThreads -> True
    {- A verifier checks a finding against the rules it may cite, what the
    PR means to do and what trusted humans said of it; the rest it reads in
    the diff. The description only when its author is trusted: its brief
    drops any other. Our and app bots' earlier comments reach it labelled
    unverified automated claims: only a quoted code line proves a finding.
    -}
    Verifier -> \case
        PrBody -> True
        Risk -> False
        RepoRules -> True
        CodeContext -> False
        LinkedIssue -> False
        AdrIndex -> True
        SimilarPrs -> False
        EarlierThreads -> True

-- | How many characters of fenced source lines a reader may take.
data Budget = Unbounded | Capped Int
    deriving stock (Eq, Show)

-- | The characters of source lines this reader is shown at most.
sourceBudget :: Reader -> Budget
sourceBudget = \case
    {- A harness that cuts a long output keeps its tail (OpenCode past 50
    KiB), so the action line after the sources must survive.
    -}
    PlanLead -> Capped 16000
    ReviewerSlot -> Unbounded
    {- The review-lead pastes the brief into every group's prompt: its cost
    counts once per group. So it is no more than every kind at its share.
    -}
    Verifier -> framedShares Verifier

{- | Every kind this reader reads at its 'kindBudget', each in its fence:
no kind is cut for another. Unbounded when any share is.
-}
framedShares :: Reader -> Budget
framedShares reader = foldr (add . kindBudget reader) (Capped 0) (readBy reader)
  where
    add share rest = case (share, rest) of
        (Capped chars, Capped others) -> Capped (chars + fenceRoom + others)
        (Unbounded, _) -> Unbounded
        (_, Unbounded) -> Unbounded

{- | The most characters one kind's heading and fence add around its text.
A text holding closing tags grows when escaped: such a kind may still be cut.
-}
fenceRoom :: Int
fenceRoom = 200

{- | The most characters one body keeps, its truncation mark included: a
long description or comment would crowd out the rest of the source.
-}
bodyCap :: Int
bodyCap = 4000

{- | The most characters one automated claim keeps in a verifier's view, its
truncation mark included: our earlier comment or an app bot's. Short, so a
claim never crowds out what humans said.
-}
claimCap :: Int
claimCap = 600

{- | The characters of one kind's text this reader is shown at most, before
'sourceBudget' frames them all.
-}
kindBudget :: Reader -> BodyKind -> Budget
kindBudget = \case
    PlanLead -> \case
        PrBody -> Unbounded
        Risk -> Unbounded
        RepoRules -> Unbounded
        CodeContext -> Unbounded
        LinkedIssue -> Unbounded
        SimilarPrs -> Unbounded
        -- A long conversation must not crowd out the ADR index after it.
        EarlierThreads -> Capped 8000
        AdrIndex -> Unbounded
    ReviewerSlot -> const Unbounded
    -- Each kind a verifier reads takes a share, so 'framedShares' bounds its brief.
    Verifier -> \case
        PrBody -> Capped verifierDescription
        Risk -> Unbounded
        RepoRules -> Capped verifierShare
        CodeContext -> Unbounded
        LinkedIssue -> Unbounded
        SimilarPrs -> Unbounded
        -- A busy conversation must not cut out the ADR index after it.
        EarlierThreads -> Capped verifierShare
        AdrIndex -> Capped verifierShare

{- | The most characters of sources a verifier's brief holds, fences
included: the review-lead pastes it into every group's prompt.
-}
verifierSources :: Int
verifierSources = 12600

{- | A verifier's characters of the PR's description, its title first: what
the PR means to do, taken from the other kinds' shares.
-}
verifierDescription :: Int
verifierDescription = 1500

-- | A verifier's characters of each other kind it reads: what the description leaves.
verifierShare :: Int
verifierShare = (verifierSources - kinds * fenceRoom - verifierDescription) `div` (kinds - 1)
  where
    kinds = length (readBy Verifier)
