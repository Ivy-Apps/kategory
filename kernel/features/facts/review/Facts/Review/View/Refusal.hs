-- | Why a review's event or a reviewer's is refused, in words, and the commands that fix it.
module Facts.Review.View.Refusal (
    explainReview,
    explainReviewer,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Plan.Work (versionText)
import Engine.Plan.Work qualified as Work
import Facts.Review.Data.Stored.Cause (causeIdText)
import Facts.Review.Data.Stored.Finding (
    Undecided (..),
    concernIdText,
    findingIdText,
    undecidedText,
 )
import Facts.Review.Data.Stored.Shard (Shard (..), ShardScope (..))
import Facts.Review.Data.Stored.Slot (slotText)
import Facts.Review.Data.Stored.Slot qualified as Reviewer (Slot)
import Facts.Review.Data.Stored.Source (sourceKindText)
import Facts.Review.Logic.Decide (maxShardFiles)
import Facts.Review.Logic.Evolve (ReviewerRefusal (..))
import Facts.Review.Logic.Log (ReadOf (..), Refusal (..))
import Facts.Review.View.FixLines (shardDeferCommand, shardDropCommand)
import Shared.Console (Exit (BadInput), Failure (Failure), choose, refused)
import Shared.FixLine (Slot (..), commented, endedAlreadyWhy, goOn, slot)
import Shared.Stored.FilePath (Path, pathText)
import Shared.Stored.Id (ShardId, seamsShard, shardIdText)
import Shared.Stored.StepArtifact (nonBlankText, shellWord)
import Shared.Stored.Words (tshow)

{- | A refused move of the review's log. The settle fixes are the run's
commands that decide the findings and concerns given.
-}
explainReview :: (NonEmpty Undecided -> NonEmpty Text) -> Refusal -> Failure
explainReview settleFixes = \case
    -- No command writes a review event yet: its steps' writers fix what they log.
    UnknownFinding fid ->
        refused
            "unknown_finding"
            ( "the review raised no finding "
                <> findingIdText fid
                <> ": a decision names a raised one"
            )
            goOn
    FindingTaken fid ->
        refused
            (findingIdText fid)
            "another finding holds this id already: a finding id is raised once"
            goOn
    ShardTaken shard ->
        refused
            (shardIdText shard)
            "another shard holds this id already: a shard id is planned once"
            goOn
    UnknownShard shard ->
        refused
            (shardIdText shard)
            "the review planned no such shard: a file is read or a finding raised in a planned one"
            goOn
    MixedShards ->
        refused
            "the whole diff"
            "the review reads the diff whole or in planned shards, never both"
            goOn
    ShardReviewed shard sitting ->
        refused
            (shardIdText shard)
            ( "reviewers sit on it: "
                <> Text.intercalate ", " (map slotText (toList sitting))
                <> ". A shard its reviewers were planted on stays"
            )
            ( goOn
                `commented` "keep it: a locked reviewer is never dropped, so its shard stays"
            )
    Unassigned paths ->
        refused
            "review_plan.done"
            ( "every file of the diff but a filtered, deferred or deleted one is in some shard, and these are in none: "
                <> pathList paths
            )
            ( shardAdd paths
                `commented` "a shard assigning them, or drop a shard and add it again with them too"
            )
    Unmatched paths ->
        refused
            "review_plan.done"
            ("these assigned paths cover no file of the diff: " <> pathList paths)
            ( shardDropCommand (slot IdSlot)
                `commented` "the shard assigning one, then add it again with paths the diff index lists"
            )
    SeamsMissing others ->
        refused
            "review_plan.done"
            ( "a plan of two or more shards holds shard "
                <> shardIdText seamsShard
                <> " for the files where they meet, and it has none beside: "
                <> shardIds (fmap (.id) others)
            )
            ( shardAddAs
                (shardIdText seamsShard)
                (NonEmpty.head (NonEmpty.head others).assigned :| [])
                `commented` "an --assign per file where the shards meet, this one a path the plan assigns"
            )
    SeamsTests shard ->
        refused
            (shardIdText shard.id)
            "it reviews whole where the shards meet, so it is never tests-only"
            (shardAddOf shard {scope = Whole} `commented` "without --tests")
    ShardTooLarge read' files ->
        let (subject, holding, split) = case read' of
                ReadWhole ->
                    ( "review_plan.done"
                    , "no shard is planned, and the diff has "
                    , shardAdd (firstFiles files)
                    )
                ReadShard shard ->
                    ( shardIdText shard.id
                    , "it covers "
                    , shardAddOf shard {assigned = firstFiles files}
                    )
         in choose
                subject
                ( holding
                    <> tshow (length files)
                    <> " files to plan, past the "
                    <> tshow maxShardFiles
                    <> " a reviewer reads whole: "
                    <> pathList files
                )
                ( ( split
                        `commented` ( "its first "
                                        <> tshow maxShardFiles
                                        <> "; then another shard for the rest, "
                                        <> tshow maxShardFiles
                                        <> " files at most each"
                                    )
                  )
                    :| [ shardDeferCommand (shellWord (pathText (NonEmpty.last files)))
                            `commented` "this or another file or directory no reviewer needs to read, so it leaves the plan"
                       ]
                )
    PortsMissing shard missing ->
        refused
            (shardIdText shard.id)
            ( "it ports from paths neither in the checkout nor deleted by the diff: "
                <> Text.unwords (map pathText (toList missing))
            )
            ( shardAddOf shard {ports = filter (`notElem` missing) shard.ports}
                `commented` "each --port a path as the repository's root names it, in the checkout or deleted by the diff"
            )
    NothingToDefer path ->
        refused
            (pathText path)
            "it covers no file of the diff a reviewer would read: none, or only filtered or deleted ones"
            ( goOn
                `commented` "then defer a path the diff index lists, not filtered nor deleted"
            )
    DeferredTwice path ->
        refused
            (pathText path)
            "it is deferred already for another reason: a path is deferred once"
            (goOn `commented` "keep its first reason")
    GatheredTwice kind ->
        refused
            (sourceKindText kind)
            "the round gathered this kind of source already: a kind is gathered once"
            goOn
    GatherIncomplete missing ->
        refused
            "the sources gathered"
            ( "a review reads every kind of source, and these are missing: "
                <> Text.unwords (map sourceKindText (toList missing))
            )
            goOn
    NotThisRound fid ->
        refused
            (findingIdText fid)
            "a finding raised now is this round's: its id names the current round"
            goOn
    NotNew fid ->
        refused
            (findingIdText fid)
            "it was raised this round, so nothing fixed or refuted it: keep it or reject it"
            (NonEmpty.head (settleFixes (OnFinding fid :| [])))
    Unsettled open ->
        Failure
            BadInput
            "the findings decided"
            ( "the review decides every finding and concern, and these have no decision: "
                <> Text.unwords (map undecidedText (toList open))
            )
            (settleFixes open)
    UnknownConcern cid ->
        refused
            (concernIdText cid)
            "no reviewer's hand-back left this concern: state next lists each open one at the triage"
            goOn
    ConcernSettled cid ->
        refused
            (concernIdText cid)
            "the lead settled this concern already: it is raised or dropped once"
            goOn
    UnknownCause cid ->
        refused
            (causeIdText cid)
            "the review's skeptics listed no such cause: state next lists each one at review_plan"
            goOn

-- | A new shard's add assigning these paths.
shardAdd :: NonEmpty Path -> Text
shardAdd = shardAddAs (slot IdSlot)

shardAddAs :: Text -> NonEmpty Path -> Text
shardAddAs id' paths =
    Text.unwords
        ( [ "state shard add"
          , id'
          , "--title"
          , slot TitleSlot
          , "--why"
          , slot WhySlot
          ]
            <> ["--assign " <> shellWord (pathText path) | path <- toList paths]
        )

-- | The shard's own add, as the lead wrote it.
shardAddOf :: Shard -> Text
shardAddOf shard =
    Text.unwords
        ( [ "state shard add"
          , shardIdText shard.id
          , "--title"
          , shellWord (nonBlankText shard.title)
          , "--why"
          , shellWord (nonBlankText shard.why)
          ]
            <> [ "--assign " <> shellWord (pathText path)
               | path <- toList shard.assigned
               ]
            <> ["--context " <> shellWord (pathText path) | path <- shard.context]
            <> ["--port " <> shellWord (pathText path) | path <- shard.ports]
            <> case shard.scope of
                Whole -> []
                TestsOnly -> ["--tests"]
        )

firstFiles :: NonEmpty Path -> NonEmpty Path
firstFiles (file :| rest) = file :| take (maxShardFiles - 1) rest

shardIds :: NonEmpty ShardId -> Text
shardIds = Text.intercalate ", " . map shardIdText . toList

pathList :: NonEmpty Path -> Text
pathList = Text.unwords . map pathText . toList

{- | A refused move of a reviewer: its plan is the kernel's, so its fix waits
on the review, but a group's reviewer is dropped. Whether a spawn may be
recorded by hand is the run's to say: a strict one records it by its hook alone.
-}
explainReviewer :: Bool -> ReviewerRefusal -> Failure
explainReviewer handSpawn = \case
    KeptLocked one ->
        refused
            (reviewer one)
            "locked reviewers cannot be dropped: the kernel's rule seeded it"
            (goOn `commented` "only a group's reviewer is dropped")
    SpanRefused inner -> case inner of
        Work.SpanGraph graph -> case graph of
            Work.Unknown one ->
                refused
                    "unknown_reviewer"
                    (reviewer one <> " is not in the review's plan")
                    goOn
            Work.Exists one ->
                refused
                    (reviewer one)
                    "the plan has a reviewer of that id already"
                    goOn
            Work.Dropped one ->
                refused
                    (reviewer one)
                    "it was dropped, and a dropped reviewer's id is never used again"
                    goOn
            -- A reviewer waits on none, so neither of these is met yet.
            Work.Cycle ring ->
                refused
                    "reviewer_cycle"
                    (reviewers ring <> " would wait on each other in a cycle")
                    goOn
            Work.Needed one needing ->
                refused
                    ("dropping " <> reviewer one)
                    (reviewers needing <> " wait on it")
                    goOn
        Work.Unsettled open ->
            refused "the reviewers' end" (reviewers open <> " are not done") goOn
        Work.Full cap ->
            refused
                "a new reviewer"
                ("the plan holds its cap of " <> tshow cap <> " live reviewers at the run's Fuel")
                ( "state reviewer drop "
                    <> slot IdSlot
                        `commented` "a group's reviewer the review no longer needs"
                )
        Work.Unstopped one ->
            refused
                ("dropping " <> reviewer one)
                "its worker runs: its stop is recorded first"
                (goOn `commented` "until its worker stops, then drop it")
        Work.NotLive one v ->
            refused
                ("version " <> versionText v <> " of " <> reviewer one)
                "it is not the reviewer's live version"
                goOn
        Work.VersionDone one v ->
            refused
                ("a worker for " <> reviewer one)
                ("version " <> versionText v <> " is done")
                goOn
        Work.OutOfRetries one v ->
            refused
                ("a retry of " <> reviewer one)
                ("version " <> versionText v <> " spent its retries at the run's Fuel")
                goOn
        Work.OutOfSuccessors one v ->
            refused
                ("a successor for " <> reviewer one)
                ("version " <> versionText v <> " spent its successors at the run's Fuel")
                goOn
        Work.OutOfAttempts one most ->
            refused
                ("a worker for " <> reviewer one)
                ("it failed: it took its " <> tshow most <> " workers, the first included")
                goOn
        Work.NeverSent one v ->
            refused
                ("the hand-back of " <> reviewer one)
                ("no worker of version " <> versionText v <> " was sent")
                ( if handSpawn
                    then
                        "state reviewer spawned "
                            <> slotText one
                                `commented` "if its spawn went unrecorded"
                    else
                        goOn
                            `commented` "the reviewer counts unsent: spawn the reviewer its SPAWN names"
                )
        Work.EndedAlready one v ->
            refused
                ("the hand-back of " <> reviewer one)
                ("its worker of version " <> versionText v <> " ended already")
                (goOn `commented` endedAlreadyWhy)

reviewer :: Reviewer.Slot -> Text
reviewer = ("reviewer " <>) . slotText

reviewers :: NonEmpty Reviewer.Slot -> Text
reviewers = ("reviewers " <>) . Text.unwords . map slotText . toList
