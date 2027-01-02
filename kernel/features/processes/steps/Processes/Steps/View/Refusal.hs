-- | A step's refusal in words: what, why, and the commands to run instead.
module Processes.Steps.View.Refusal (
    FixLines (..),
    explain,
    triageFlagsItHad,
) where

import Data.Foldable (toList)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (nameText)
import Engine.Graph.Step (eventText)
import Engine.Graph.Stored.AgentRole (roleText)
import Facts.Questions.Api (Waits (..), answerCommand, ruleCommand)
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (
    LineCount (..),
    Undecided,
    causeOwnerCommand,
    causeSettledCommand,
    findingIdText,
    locationText,
    shardDropCommand,
    slotText,
    undecidedText,
 )
import Facts.Review.Api qualified as Cause
import Facts.Review.Api qualified as Log
import Facts.Workgraph.Api (Slice (..), SliceJob (..))
import Facts.Workgraph.Api qualified as Slice
import Processes.Steps.Logic.Check (Refusal (..))
import Processes.Steps.Logic.Pick qualified as Pick
import Run.Fold qualified as Fold
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (Slot (..), commented, goOn, slot)
import Shared.Stored.FilePath (lineText, pathText)
import Shared.Stored.Id (SliceId, sliceIdText)
import Shared.Stored.Problem (Problem)
import Shared.Stored.Problem qualified as Problem
import Shared.Stored.QId (qidText)
import Shared.Stored.RequirementId qualified as Requirement (requirementIdText)
import Shared.Stored.StepArtifact (Label (..), judgementText)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Words (tshow)

-- | The commands a fix names that the command line spells, as the run stands.
data FixLines = FixLines
    { addRequirement :: Text
    , planAgain :: Text
    -- ^ The review's plan step recorded again.
    , stopRun :: Text
    , triageAgain :: Text -> Text
    -- ^ The triage recorded again with this flag.
    , decide :: Undecided -> Text
    -- ^ The flag that decides this finding or concern.
    }

-- | A refusal as the reader acts on it, the fold's own in the fold's words.
explain :: FixLines -> (State.Refusal -> Failure) -> Refusal -> Failure
explain fixes byFold = \case
    ByFold refusal -> byFold refusal
    ReReviewLeft rids ->
        let unmet = Text.unwords (map Requirement.requirementIdText (toList rids))
         in Failure
                BadInput
                "pick.final"
                ( "a Re-review is left and the pick judges "
                    <> unmet
                    <> " not met: a Not met requirement is fixed and reviewed again"
                )
                ( pure
                    ( Text.unwords
                        ( "state record pick.loop"
                            : [ "--verdict "
                                    <> Requirement.requirementIdText rid
                                    <> "="
                                    <> judgementText Artifact.NotMet
                              | rid <- toList rids
                              ]
                        )
                        `commented` "with the same --row flags: a fixer fixes them, then a re_review checks the fix"
                    )
                )
    FixSliceRefused refusal -> fixSlicingRefused refusal
    SliceJobFixed slice ->
        Failure
            BadInput
            ("slice change " <> sliceIdText slice.id)
            ( "a worker was sent to it, and this job takes a "
                <> roleText (Slice.roleOf slice.job)
                <> ": a slice keeps its worker's role once one was sent"
            )
            ( pure
                ( Slice.dropCommand slice.id
                    <> " && "
                    <> sliceAdd (jobProblems slice.job)
                        `commented` "a new slice takes the new job"
                )
            )
    ConfirmUnanswered qid waits ->
        Failure
            BadInput
            "confirm.confirmed"
            ("the run's Confirm question " <> qidText qid <> " has no answer yet")
            ( pure
                ( ( case waits of
                        ForTriage -> ruleCommand qid
                        ForAnswer -> answerCommand qid
                        ForLater _ -> answerCommand qid
                  )
                    `commented` "once the answer is yes, record confirm.confirmed again"
                )
            )
    EndsInTriage name qid ->
        Failure
            BadInput
            (eventText name)
            ( "it ends the run, and question "
                <> qidText qid
                <> " still waits for this run's triage"
            )
            (pure goOn)
    NoRequirement ->
        Failure
            BadInput
            "review_plan.done"
            "no requirement is live, and a review with no parent run judges the diff against its own"
            ( pure
                ( fixes.addRequirement
                    `commented` "one per thing the change must do, from the PR's text and linked issue"
                )
            )
    ReviewersPastCap past shardsFit ->
        Failure
            BadInput
            "review_plan.done"
            ( "its plants leave "
                <> tshow past.slots
                <> " live reviewers, past the cap of "
                <> tshow past.cap
                <> " at the run's Fuel: "
                <> case shardsFit of
                    0 -> "no plan of shards fits it"
                    _ ->
                        tshow (shardsFit * fromIntegral Log.maxShardFiles)
                            <> " files fit, in "
                            <> case shardsFit of
                                1 -> "1 shard"
                                _ -> tshow shardsFit <> " shards"
                            <> " of "
                            <> tshow Log.maxShardFiles
            )
            ( ( fixes.planAgain
                    `commented` "with fewer requirement groups after it, and the switches it had"
              )
                :| [ shardDropCommand (slot IdSlot)
                        `commented` "fewer shards, as each takes every lane; then record review_plan.done again"
                   ]
            )
    UnownedCauses ending unowned sameLane ->
        Failure
            BadInput
            (eventText ending)
            ( "each skeptic's cause needs a planted lane's reviewer to answer for it, or a reason none does, and these lack one: "
                <> Text.intercalate ", " (map unownedText (toList unowned))
                <> case sameLane of
                    [] -> ""
                    _ : _ ->
                        "; planted on the same lane: "
                            <> Text.intercalate ", " (map (uncurry Log.slotReadsText) sameLane)
            )
            ( unowned >>= \cause ->
                let cid = Cause.causeIdText (unownedId cause)
                 in ( causeOwnerCommand cid
                        `commented` ( "a lane state show lists, @shard after it on a planned shard; then record "
                                        <> eventText ending
                                        <> " again"
                                    )
                    )
                        :| [ causeSettledCommand cid
                                `commented` ("when no lane answers for it; then record " <> eventText ending <> " again")
                           ]
            )
    ShardOutsidePlan ->
        Failure
            BadInput
            "a shard or deferral"
            "a review adds, drops and defers at review_plan, before review_plan.done plants its reviewers"
            (pure (goOn `commented` "a plan changed later gets no reviewer"))
    OwnerOutsidePlan ->
        Failure
            BadInput
            "a cause's owner"
            "a review names each cause's owner at review_plan, a pr-review at owners, whose done checks it against the planted reviewers"
            (pure (goOn `commented` "an owner named later is never checked"))
    UnreadyResearch loop ->
        Failure
            BadInput
            (nameText loop <> ".enough")
            "a review the user started plans on research: no researcher of the loop handed back READY with its facts after line 1"
            ( pure
                ( goOn
                    `commented` ( "no research yet: record "
                                    <> nameText loop
                                    <> ".research to spawn a researcher, or end your turn while one runs"
                                )
                )
            )
    ResearchSpent respawns ->
        Failure
            BadInput
            "the research"
            (Fold.researchSpentText respawns <> ": it spawns none again")
            (pure fixes.stopRun)
    TriageRefused refusal -> triageRefused fixes refusal

-- | An unowned cause as the refusal names it: @C2@, @C4 (blockers\@api not planted)@.
unownedText :: Cause.Unowned -> Text
unownedText = \case
    Cause.NoOwner cid -> Cause.causeIdText cid
    Cause.NotPlanted cid owner ->
        Cause.causeIdText cid
            <> " ("
            <> slotText (Cause.laneSlotOf owner)
            <> " not planted)"

unownedId :: Cause.Unowned -> Cause.CauseId
unownedId = \case
    Cause.NoOwner cid -> cid
    Cause.NotPlanted cid _ -> cid

{- | A refused decision, its fix the triage again with that decision
corrected: never a move past the triage.
-}
triageRefused :: FixLines -> Log.TriageRefusal -> Failure
triageRefused fixes = \case
    Log.NoLiveRequirement target rid ->
        Failure
            BadInput
            (undecidedText target)
            ( "a requirement category names a live requirement the review checks, and "
                <> Requirement.requirementIdText rid
                <> " is none"
            )
            ( pure
                ( redecided target
                    `commented` ( "an id that state requirements lists, or another category; "
                                    <> triageFlagsItHad
                                )
                )
            )
    Log.DuplicateNotKept target original ->
        Failure
            BadInput
            (undecidedText target)
            ( "a duplicate names a finding kept, in this triage or an earlier one, and "
                <> findingIdText original
                <> " is not kept"
            )
            ( pure
                ( redecided target
                    `commented` ( "a duplicate of a kept finding, or another reason; "
                                    <> triageFlagsItHad
                                )
                )
            )
    Log.NotInDiff fid location ->
        Failure
            BadInput
            (findingIdText fid)
            ( locationText location
                <> " is outside the PR's diff, and a pr-review only drops such a finding"
            )
            ( pure
                ( fixes.triageAgain ("--decide " <> findingIdText fid <> "=dropped:outside_diff")
                    `commented` triageFlagsItHad
                )
            )
    Log.NoFileAtHead target path ->
        Failure
            BadInput
            (undecidedText target)
            ( "a false positive names a line of a file at the reviewed head, and "
                <> pathText path
                <> " is no file there"
            )
            (pure (redecided target `commented` lineOrReason))
    Log.PastFileEnd target path line (LineCount count) ->
        Failure
            BadInput
            (undecidedText target)
            ( pathText path
                <> " has "
                <> tshow count
                <> " lines at the reviewed head: line "
                <> lineText line
                <> " is past its end"
            )
            (pure (redecided target `commented` lineOrReason))
  where
    redecided target = fixes.triageAgain (fixes.decide target)
    lineOrReason =
        "a path and line the reviewed head holds, or another reason; "
            <> triageFlagsItHad

triageFlagsItHad :: Text
triageFlagsItHad = "with the other --decide, --note and --verdict flags it had"

{- | A pick that does not fit the live fix slices, with the slice edits that
make it fit: each fix line one command chain the lead runs before the pick
again.
-}
fixSlicingRefused :: Pick.FixSlicing -> Failure
fixSlicingRefused = \case
    Pick.Unsliced live grouping -> case grouping of
        Requirement.NotLive extra ->
            loop
                ("the fix slices hold " <> problemsText extra <> ", which the pick does not pick")
                ( refit (\_ problem -> problem `notElem` extra) live
                    `commented` "so they fix only what the pick picks"
                )
        Requirement.Overlapping twice ->
            loop
                ( problemsText twice
                    <> " sit in more than one fix slice: each sits in exactly one"
                )
                ( refit (flip notElem) live
                    `commented` "so each stays in its first fix slice only"
                )
        Requirement.Ungrouped left ->
            loop
                (problemsText left <> " sit in no fix slice: each picked problem sits in one")
                ( sliceAdd (toList left)
                    `commented` "or add them to a live fix slice with state slice change"
                )
        Requirement.TooManyGroups count _ ->
            loop
                ( tshow count
                    <> " fix slices for "
                    <> problemsText (foldMap (toList . snd) live)
                    <> ": "
                    <> tshow Pick.oneFixerUpTo
                    <> " problems or fewer take one, as a fixer's start costs more than the split saves"
                )
                (merged live `commented` "so one fix slice holds them all")
    Pick.FixSlicesLive ids ->
        Failure
            BadInput
            "pick.final"
            ( "fix slices "
                <> Text.unwords (map sliceIdText (toList ids))
                <> " are live: a final pick fixes nothing"
            )
            ( ( Text.intercalate
                    " && "
                    (map Slice.dropCommand (toList ids))
                    `commented` "a final pick needs no fixer"
              )
                :| [ "state record pick.loop"
                        `commented` "with the same flags: their fixers fix them"
                   ]
            )
  where
    loop why fix = Failure BadInput "pick.loop" why (pure fix)

{- | The slice edits that leave each live fix slice the problems the
predicate keeps, given the problems of the slices before it: a change, or a
drop once none is left. The slices it keeps whole are left alone.
-}
refit :: ([Problem] -> Problem -> Bool) -> [(SliceId, NonEmpty Problem)] -> Text
refit keeps = Text.intercalate " && " . concat . snd . List.mapAccumL edit []
  where
    edit before (one, held) =
        let problems = toList held
            kept = filter (keeps before) problems
         in (before <> problems, [sliceEdit one kept | kept /= problems])

-- | The first live fix slice takes every problem, the rest are dropped.
merged :: [(SliceId, NonEmpty Problem)] -> Text
merged live =
    Text.intercalate
        " && "
        (zipWith sliceEdit (map fst live) (foldMap (toList . snd) live : repeat []))

-- | A new slice for these problems, its id and brief slots: one that builds when none.
sliceAdd :: [Problem] -> Text
sliceAdd problems =
    Text.unwords
        (["state slice add", slot IdSlot] <> problemFlags problems <> [slot BriefSlot])

-- | The slice holds these problems from now on: a drop when none.
sliceEdit :: SliceId -> [Problem] -> Text
sliceEdit one = \case
    [] -> Slice.dropCommand one
    problems ->
        Text.unwords ("state slice change" : sliceIdText one : problemFlags problems)

-- | The problems a slice of this job fixes: none when it builds.
jobProblems :: SliceJob -> [Problem]
jobProblems = \case
    Builds -> []
    Fixes problems -> toList problems

-- | The @--row@ and @--unmet@ flags that name these problems to a fix slice.
problemFlags :: [Problem] -> [Text]
problemFlags = foldMap $ \case
    Problem.Row (Label label) -> ["--row", Artifact.shellWord label]
    Problem.Unmet (Artifact.Keyed rid _) -> ["--unmet", Requirement.requirementIdText rid]
    -- A legacy verdict or a failing check: no pick picks one, no fix slice holds one.
    Problem.Unmet (Artifact.Legacy _) -> []
    Problem.Failing _ -> []

problemsText :: (Foldable t) => t Problem -> Text
problemsText = Text.intercalate ", " . map Problem.problemText . toList
