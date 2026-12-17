{- | The kinds of text a review gathers, and who reads which. Its own module
so "State.Step.ReviewRun" can name them without reaching the run layer that
"State.Review.Log" imports.
-}
module State.Review.BodyKind (
    BodyKind (..),
    bodyKindText,
    requiredAtGather,
    Reader (..),
    readBy,
) where

import Data.Text (Text)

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
    | {- | The ADRs at the PR head, one line each. After the older kinds, so a
      cap never cuts one of them for it.
      -}
      AdrIndex
    | SimilarPrs
    | EarlierThreads
    deriving stock (Eq, Ord, Show, Enum, Bounded)

bodyKindText :: BodyKind -> Text
bodyKindText = \case
    PrBody -> "pr_body"
    LinkedIssue -> "linked_issue"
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
        -- Reviewers weigh the diff against these; planning does not.
        EarlierThreads -> False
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
    -- A verifier checks a finding against the ADRs it may cite as a rule; the rest it reads in the diff.
    Verifier -> \case
        PrBody -> False
        Risk -> False
        RepoRules -> False
        CodeContext -> False
        LinkedIssue -> False
        AdrIndex -> True
        SimilarPrs -> False
        EarlierThreads -> False
