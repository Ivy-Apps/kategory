-- | The slices as the lead reads them: each one's line, and the await they are built at.
module Facts.Workgraph.View.Slices (
    atSlicesLine,
    drawnSliceLine,
    heldSliceLine,
    sliceLine,
    capSpentText,
    closedOn,
    sliceMoveText,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Plan.Work qualified as Work
import Facts.Workgraph.Data.Derived.SliceWork (
    Count (..),
    Sending (..),
    SliceWork,
    Spent (..),
    Standing (..),
 )
import Facts.Workgraph.Data.Stored.Codec (sliceEndingText)
import Facts.Workgraph.Data.Stored.Slice (Slice (..), SliceMove (..))
import Facts.Workgraph.Logic.Slice (sliceText)
import Facts.Workgraph.Logic.Slice qualified as Slice
import Shared.Show (clippedLine)
import Shared.Stored.Artifact (absPathText)
import Shared.Stored.Fuel (Fuel)
import Shared.Stored.Id (SliceId, sliceIdText)
import Shared.Stored.StepArtifact (shaText, shortSha)
import Shared.Stored.Words (tshow)

{- | The lines at a slices' await, then how to record by hand what a hook
missed there, with any slice in the plan.
-}
atSlicesLine ::
    -- | A line that opens with the await's name.
    (Text -> Text) ->
    -- | How the ready slices are spawned, all at once.
    [Text] ->
    -- | The hint for a missed hook, by the spawn's command and the hand-back's words.
    (Text -> Text -> Text) ->
    -- | The role of a slice's worker.
    Text ->
    -- | The slice SPAWN names, or the slot to fill.
    Text ->
    -- | The slices' workers running, on a live slice or not.
    Int ->
    SliceWork ->
    (NonEmpty Text, Maybe Text)
atSlicesLine atPlace batch missedHook role sliceWord running work = case slices of
    [] -> (atPlace ("no slice in the plan" <> stillRunning) :| [], Nothing)
    _ : _ ->
        ( atPlace
            ( tshow (length (filter merged slices))
                <> " of "
                <> tshow (length slices)
                <> " slices merged"
            )
            :| "next: the await ends by itself once every live slice is merged or dropped"
            : batch
        , Just $
            missedHook
                ("state slice spawned " <> sliceWord)
                (role <> " --slice " <> sliceWord)
        )
  where
    slices = Work.nodesOf Slice.sliceKind work
    -- A slice's merge is the status that frees the slices waiting on it.
    merged slice = Work.enabled Slice.sliceKind work slice.id
    stillRunning = case running of
        0 -> " - add one"
        1 -> ", 1 slice worker still running"
        n -> ", " <> tshow n <> " slice workers still running"

-- | A slice as the lead reads it while drawing the plan, at @slice@: what it waits on.
drawnSliceLine :: Slice -> Text
drawnSliceLine slice =
    sliceText slice.id <> ": " <> case NonEmpty.nonEmpty slice.deps of
        Nothing -> "starts at once"
        Just deps -> "waits on " <> sliceList deps <> " to merge"

{- | A slice as the lead reads it past @slice@: where it stands, in words. A
version shows only once a change made one past the first.
-}
sliceLine ::
    -- | The command that pipes its worker's hand-back in by hand.
    Text ->
    Fuel ->
    Map SliceId (Maybe Text) ->
    SliceWork ->
    Slice ->
    Text
sliceLine pipeHandback fuel unreported work slice =
    sliceText slice.id
        <> ": "
        <> maybe
            standingText
            endedText
            (Slice.handbackMissing unreported slice.id standing)
  where
    endedText closing =
        "its worker ended with no hand-back recorded: pipe it in with "
            <> pipeHandback
            <> closedOn closing
    standingText = case standing of
        MergedAt sha -> "merged at " <> shortSha sha
        Built -> "done" <> briefed <> "; merge its branch into the PR branch"
        RunsLive -> "running" <> briefed
        RunsStale ->
            "running; its brief changed while running, so its worker must hand back for brief "
                <> version
        Waits deps -> "waits on " <> sliceList deps
        Sendable Fresh -> "ready, spawn it now"
        Sendable Rebriefed ->
            "its brief changed to "
                <> version
                <> " after its worker took an older one: spawn a successor now, from that worker's commit"
        Sendable (Retry count) ->
            "its worker failed or was stopped: spawn retry " <> countText count <> " now"
        Sendable (Successor count) ->
            "its worker handed it back unfinished: spawn successor "
                <> countText count
                <> " now, from its commit"
        Spent spent ->
            capSpentText spent <> "; ask the user, then change its brief or drop it"
    standing = Slice.standing fuel work slice
    live = Slice.liveVersion work slice.id
    version = "v" <> tshow live
    briefed = if live > 1 then " at brief " <> version else ""
    countText count = tshow count.nth <> " of " <> tshow count.cap

{- | 'sliceLine' while a plan change holds the run back: a slice that could
take a worker waits for the new plan.
-}
heldSliceLine ::
    Text -> Fuel -> Map SliceId (Maybe Text) -> SliceWork -> Slice -> Text
heldSliceLine pipeHandback fuel unreported work slice =
    case Slice.standing fuel work slice of
        Sendable _ -> held
        Waits _ -> held
        MergedAt _ -> asEver
        Built -> asEver
        RunsLive -> asEver
        RunsStale -> asEver
        Spent _ -> asEver
  where
    asEver = sliceLine pipeHandback fuel unreported work slice
    held =
        sliceText slice.id
            <> ": held until the new plan's slice.done; the plan keeps, reworks or drops it"

-- | Slices by their ids: @a, b and c@.
sliceList :: NonEmpty SliceId -> Text
sliceList ids = case NonEmpty.reverse (NonEmpty.map sliceIdText ids) of
    only :| [] -> only
    final :| rest -> Text.intercalate ", " (reverse rest) <> " and " <> final

-- | A slice's spent cap, in words.
capSpentText :: Spent -> Text
capSpentText = \case
    RetriesOut cap -> "out of retries, all " <> tshow cap <> " used at this Fuel"
    SuccessorsOut cap -> "out of successors, all " <> tshow cap <> " used at this Fuel"
    AttemptsOut cap -> "out of attempts, all " <> tshow cap <> " used"

{- | A worker's closing message, its first line cut short: the lead reads
whether it is the report before it pipes it in, or the words of a worker that
only waits on its own background task.
-}
closedOn :: Maybe Text -> Text
closedOn = foldMap $ \closing ->
    "; it closed on: "
        <> clippedLine closingWidth closing
        <> "; if it waits there on a task of its own, leave it: it hands back once that ends"

-- | The characters of a closing message 'closedOn' shows.
closingWidth :: Int
closingWidth = 120

-- | A slice's move as @state slice@ spells it, its version after a spawn.
sliceMoveText :: SliceMove -> Text
sliceMoveText = \case
    WorkerSent version -> "spawned v" <> tshow version
    WorkerStopped -> "stopped"
    WorkerEnded version end _ ->
        "handed back v" <> tshow version <> " " <> sliceEndingText end
    SliceMerged sha _ -> "merged " <> shaText sha
    WorktreeCut worktree -> "worktree " <> Text.pack (absPathText worktree)
