-- | The head of a verifier's brief and of a reviewer's, as its worker reads it.
module Facts.Review.View.Brief (verifierHead, reviewerHead) where

import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Derived.ReviewLog (
    Logged (..),
    ReviewLog (..),
    Triage (..),
 )
import Facts.Review.Data.Derived.Work (ReviewerWork, VerifyGroup (..))
import Facts.Review.Data.Stored.BodyKind (Reader (Verifier))
import Facts.Review.Data.Stored.Finding (
    Confidence (..),
    Decision (..),
    Finding (..),
    Stated (..),
    categoryConfidence,
    exposureText,
    findingIdText,
    locationPath,
    locationText,
    severityText,
 )
import Facts.Review.Data.Stored.Reviewer (ReviewerId (..), originText)
import Facts.Review.Data.Stored.Slot (
    Placed (..),
    Slot (..),
    placedSlot,
    slotText,
 )
import Facts.Review.Data.Stored.Source (Diff (..))
import Facts.Review.Data.Stored.Tier (Tier)
import Facts.Review.Logic.Evolve qualified as Reviewer
import Facts.Review.Logic.Fence (fenced)
import Facts.Review.Logic.Log qualified as Log
import Facts.Review.Logic.Verifiers (
    briefMarker,
    groupText,
    verifierBriefPrefix,
 )
import Facts.Review.View.Packet (readerSources, verifierText)
import Shared.Stored.FlowName (ReviewedFlow (..))
import Shared.Stored.Id (RunId)
import Shared.Stored.StepArtifact (
    NonBlank,
    RunFlow (..),
    branchText,
    nonBlankText,
    shaText,
 )

{- | A verifier's brief above its step: the @Verifier:@ line its spawn
and hand-back hooks read, where it reads the diff, the security references
(above the findings, so a cut paste keeps them), on a retry why the last
hand-back was rejected, then each finding of the group with no verdict yet. A
finding's id, place and kept severity stay outside the fence; its title, why and fix are a reviewer's words, so they sit in an
@untrusted-data@ fence (OWASP LLM01:2025). So does the whole rejection: it
quotes the verifier's own lines and quotes, which can carry PR text. Then the
gathered sources a verifier reads, fenced as a reviewer's
('readerSources'): the description when its author is
trusted, and the conversation with its threads on the group's files before
its timeline, our and app bots' comments labelled unverified automated
claims and fitted to its share ('Facts.Review.Logic.Conversation.forVerifier',
'Facts.Review.Logic.Conversation.fitView').
-}
verifierHead ::
    -- | The lines that name the security references.
    [Text] ->
    RunId ->
    -- | Why the group's last hand-back was rejected.
    Maybe NonBlank ->
    ReviewLog ->
    VerifyGroup ->
    Text
verifierHead references run rejected review planted =
    Text.unlines
        ( [verifierBriefPrefix <> " " <> groupText planted.group]
            <> reviewDirLine (Log.diffOf review)
            <> ( "For a security finding, read the reference whose \"read when\" matches before you rule on it:"
                    : references
               )
            <> concat
                [ "The last hand-back was rejected:"
                    : Text.lines (fenced "rejection" (nonBlankText why))
                | Just why <- [rejected]
                ]
            <> [ ""
               , briefMarker
               , -- A verdict line has no Exposure slot: an extra word there fails its parse.
                 "Check the Exposure too: its cap is a ceiling, never a target, so rate by the bar's impact, and never write Exposure in the verdict line."
               ]
            <> foldMap
                findingLines
                ( filter
                    ((`Map.notMember` review.verifications) . (.finding.id))
                    groupFindings
                )
            <> case readerSources Verifier run (verifierText groupPaths review) of
                [] -> []
                gathered -> "" : gathered
        )
  where
    groupFindings = mapMaybe (`Map.lookup` review.found) (toList planted.findings)
    -- GitHub's thread path and a finding's are both repo-relative: they match exactly.
    groupPaths = Set.fromList (map (locationPath . (.finding.location)) groupFindings)

{- | A reviewer's brief above its packet: the @Reviewer:@ line its
spawn and hand-back hooks read, what it reviews, where it reads the diff, in
a pr-review which lines a finding may name, a group's requirements file, the
duties it carries for lanes the plan left out ('Reviewer.duties').
-}
reviewerHead ::
    -- | The run's flow.
    RunFlow ->
    -- | The path of the requirements file.
    Text ->
    -- | The review's tier, once the run recorded it.
    Maybe Tier ->
    ReviewLog ->
    ReviewerWork ->
    Placed ->
    Text
reviewerHead flow requirements reviewTier review work placed =
    Text.unlines
        ( [ Reviewer.briefPrefix <> " " <> slotText slot
          , "Reviews: " <> originText placed.reviewer
          ]
            <> reviewDirLine (Log.diffOf review)
            <> onDiffLine flow
            <> requirementsLine slot.reviewer
            <> map
                dutyLine
                (foldMap (\tier -> Reviewer.duties tier origin live slot) reviewTier)
            <> [""]
        )
  where
    slot = placedSlot placed
    live = Reviewer.liveSlots work
    origin = Log.researchOrigin review
    requirementsLine = \case
        GroupId _ -> ["The requirements file: " <> requirements]
        LaneId _ -> []
    -- A pr-review drops a finding placed outside the diff's hunks.
    onDiffLine = \case
        Reviews PrReview _ ->
            [ "Give each finding a line of the new file the diff shows; for a deleted line, the nearest line left in its hunk. When the diff breaks code elsewhere, give the changed line and name the broken place in the why."
            ]
        Reviews Review _ -> []
        Leads _ -> []

-- | One finding as its verifier reads it: the kernel's facts, then the reviewer's words in a fence.
findingLines :: Logged -> [Text]
findingLines logged =
    [ ""
    , Text.unwords
        [ findingIdText logged.finding.id
        , locationText logged.finding.location
        , severityText keptSeverity
        ]
    , exposureLine logged.finding.exposure
    ]
        <> proofLine
        <> Text.lines
            ( fenced
                "finding"
                ( Text.unlines
                    [ nonBlankText logged.finding.title
                    , nonBlankText logged.finding.why
                    , "Fix: " <> nonBlankText logged.finding.fix
                    ]
                )
            )
  where
    -- Only kept findings are planted: the raised severity stands for no other call.
    keptSeverity = case logged.triage of
        Triaged (Kept severity _) -> severity
        Triaged (Dropped _) -> logged.finding.severity
        Untriaged -> logged.finding.severity
    -- From the parsed enum, never the reviewer's raw word: it sits outside the fence.
    exposureLine = \case
        Stated exposure -> "Exposure: " <> exposureText exposure
        Unstated -> "Exposure: unstated"
    -- A Potential finding is proven only with the line its assumption holds at, so the verifier must know it is one.
    proofLine =
        [ "Proof: Potential"
        | Triaged (Kept _ category) <- [logged.triage]
        , Just Potential <- [categoryConfidence category]
        ]

-- | Where a reviewer or verifier reads the diff, once the review recorded it.
reviewDirLine :: Maybe Diff -> [Text]
reviewDirLine = \case
    Just Diff {base = Just base, headSha = Just head'} ->
        [ "The review directory `$D`: line 1 of what `ctx diff "
            <> branchText base
            <> " "
            <> shaText head'
            <> "` prints."
        ]
    _ -> []

-- | What a reviewer is told of a duty it carries for a lane the plan left out.
dutyLine :: Reviewer.Duty -> Text
dutyLine = \case
    Reviewer.RegressionsSteps ->
        "No regressions reviewer runs: you cover the `regressions` lane too. Follow the Regressions steps in your instructions and put those findings in your one `## Findings` list, never a `## Regressions` section."
    Reviewer.RedFirstTest ->
        "No tests reviewer runs: also ask whether each bug fix comes with a test that was red before it."
    -- The categories follow Google's code review guide, "Complexity" and
    -- "Comments": https://google.github.io/eng-practices/review/reviewer/looking-for.html
    Reviewer.UnaskedScope ->
        "Unasked scope: open the plan file the `plan:` line at the head of the requirements file names, then read the goal and decisions under that line and every requirement in the file, not only yours. Then read the whole `$D/diff`. Raise a Minor finding for each hunk that no goal, decision, requirement or ruling asks for and that adds an extra feature or option, unneeded back-compat, dead code, handling of one odd case, or a comment that narrates the change. Name the hunk and say why. Never flag tests of in-scope code, a generalization the plan chose, or what the repo's rules require. These findings may pass your word cap."
