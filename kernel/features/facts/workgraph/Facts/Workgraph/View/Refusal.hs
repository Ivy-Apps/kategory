-- | Why a task, a slice or an epic is refused, in words, and the commands that fix it.
module Facts.Workgraph.View.Refusal (
    explainTask,
    explainSlice,
    noSlice,
    explainEpic,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Plan.Work (versionText)
import Engine.Plan.Work qualified as Work
import Facts.Workgraph.Data.Stored.Codec (taskStateArgs)
import Facts.Workgraph.Data.Stored.TaskState (TaskState (Kept))
import Facts.Workgraph.Logic.Epic qualified as Epic
import Facts.Workgraph.Logic.Slice (sliceText)
import Facts.Workgraph.Logic.Task (Refusal (..))
import Facts.Workgraph.View.FixLines (recordGone)
import Shared.Console (Failure, choose, refused)
import Shared.FixLine (
    Slot (..),
    commented,
    endedAlreadyWhy,
    goOn,
    override,
    slot,
    slotName,
 )
import Shared.Stored.Fuel (Fuel, fuelName)
import Shared.Stored.Id (SliceId, runIdText, sliceIdText)
import Shared.Stored.StepArtifact (TaskId, epicNameText, taskIdText, urlText)
import Shared.Stored.Words (tshow)

{- | A refused move of the fan-out's plan. A new task's fix names the run's
Fuel. The state is the breakdown's of the fan the run stands in, if any.
-}
explainTask :: Fuel -> Maybe Text -> Refusal -> Failure
explainTask fuel fan = \case
    WorkRefused inner -> case inner of
        Work.ChildGraph graph -> case graph of
            Work.Unknown task ->
                refused
                    "unknown_task"
                    ( "task "
                        <> taskIdText task
                        <> " is not in the breakdown"
                    )
                    (taskAdd fuel (taskIdText task) `commented` "only if it is a new task")
            Work.Exists task ->
                refused
                    ("task " <> taskIdText task)
                    "the fan-out has a task of that id already"
                    ( "state task change "
                        <> taskIdText task
                        <> " --title "
                        <> slot TitleSlot
                            `commented` "to change it instead"
                    )
            Work.Dropped task ->
                refused
                    ("task " <> taskIdText task)
                    "it was dropped, and a dropped task's id is never used again"
                    (taskAdd fuel (slot IdSlot) `commented` "under a new id")
            Work.Cycle ring ->
                refused
                    "task_cycle"
                    ( "tasks "
                        <> Text.unwords (map taskIdText (toList ring))
                        <> " would build on each other in a cycle, by their bases and dependencies"
                    )
                    ( taskOnNone (NonEmpty.head ring)
                        `commented` "so it builds on no task of the cycle"
                    )
            Work.Needed task needing ->
                refused
                    ("dropping task " <> taskIdText task)
                    ( "tasks "
                        <> Text.unwords (map taskIdText (toList needing))
                        <> " build on it"
                    )
                    ( Text.intercalate
                        " && "
                        (map taskOnNone (toList needing) <> ["state task drop " <> taskIdText task])
                        `commented` "so none builds on it"
                    )
        Work.StillRunning task child ->
            refused
                ("a child for task " <> taskIdText task)
                ("child " <> runIdText child <> " still runs it")
                goOn
        Work.SpawnedTwice child -> refused ("child " <> runIdText child) "it was spawned already" goOn
        Work.UnknownChild child runningChildren ->
            refused
                ("the hand-back of " <> runIdText child)
                "no such child was spawned"
                ( goOn `commented` case runningChildren of
                    [] -> "no child runs"
                    _ ->
                        "the children running: "
                            <> Text.intercalate ", " (map runIdText runningChildren)
                )
        Work.ChildOver child ->
            refused
                ("the hand-back of " <> runIdText child)
                "the child finished or stopped already"
                goOn
        Work.AtWork task -> atWork task []
        Work.ChildAtWork task child -> atWork task [recordGone child]
        Work.NotTasked child ->
            refused
                ("child " <> runIdText child <> "'s agent gone")
                "it took no task, so no agent of it is counted at work: its hand-back ends it"
                goOn
        Work.StopUntriaged child ->
            refused
                ("a retry of child " <> runIdText child)
                "its stop is not triaged yet"
                ("state ask --kind Stuck --from " <> runIdText child <> " " <> slot QuestionSlot)
        Work.AwaitsUser child ->
            refused
                ("a retry of child " <> runIdText child)
                "its question is open: the retry waits for the answer"
                goOn
        Work.Busy tasks ->
            refused
                "a new breakdown"
                ( "an agent is at work on tasks: "
                    <> Text.unwords (map taskIdText (toList tasks))
                )
                ( case fan of
                    Just state ->
                        override state
                            `commented` "then edit the breakdown in place: add, change, drop or park a task"
                    -- Never met: a breakdown is recorded at its fan-out's breakdown state.
                    Nothing -> goOn
                )
    Unmerged tasks ->
        refused
            "the round's end"
            ( "tasks neither merged, kept, delivered nor parked: "
                <> Text.unwords (map taskIdText (toList tasks))
            )
            goOn
    NotARound task ->
        choose
            ("task " <> taskIdText task <> " kept")
            "only a round on an existing PR is kept: merge or park it"
            ( ( "state record task "
                    <> taskIdText task
                    <> " merged "
                    <> slot PrSlot `commented` "once its PR merged"
              )
                :| ["state record task " <> taskIdText task <> " parked " <> slot WhySlot]
            )
    NotItsRound task url ->
        refused
            ("task " <> taskIdText task <> " kept")
            ("its round is on " <> urlText url <> ": only that PR is kept")
            ( "state record task "
                <> taskIdText task
                <> " "
                <> taskStateArgs (Kept url)
            )
    NoTaskAdded ->
        refused
            "breakdown.done"
            "no task was added at this breakdown step: the plan would have none"
            ( taskAdd fuel (slot IdSlot)
                <> " && state record breakdown.done"
                    `commented` "add each task before the breakdown is done"
            )
    Taken task listed ->
        refused
            ("task " <> taskIdText task)
            ( "breakdown "
                <> tshow listed
                <> " of the run names a task "
                <> taskIdText task
                <> " already: an id is used once per run, a replaced or dropped task's too"
            )
            (taskAdd fuel (slot IdSlot) `commented` "under an id no breakdown names")
    TaskMerged task url ->
        refused
            "task_merged"
            ( "task "
                <> taskIdText task
                <> " merged already by "
                <> urlText url
                <> ": a merged task moves no more"
            )
            (goOn `commented` "the run goes on without moving it")

-- | Likeliest first: its child hands back, its agent ended without one, its child's run cannot go on.
atWork :: TaskId -> [Text] -> Failure
atWork task gone =
    choose
        ("an agent for task " <> taskIdText task)
        "one works on it already, until its child hands back"
        ( (goOn `commented` "until its child hands back")
            :| gone
            <> [ "state retry "
                    <> taskIdText task
                    <> " --why "
                    <> slot WhySlot
                        `commented` "if its child's run cannot go on: once its stop is recorded in the child's worktree"
               ]
        )

taskAdd :: Fuel -> Text -> Text
taskAdd fuel task =
    Text.unwords
        [ "state task add"
        , task
        , slot TitleSlot
        , "--base on_default --branch"
        , slot BranchSlot
        , "--fuel"
        , fuelName fuel
        ]

taskOnNone :: TaskId -> Text
taskOnNone task =
    "state task change "
        <> taskIdText task
        <> " --base on_default --after none"

-- | A refused move of the slices' plan.
explainSlice :: Work.SpanRefusal SliceId -> Failure
explainSlice = \case
    Work.SpanGraph graph -> case graph of
        Work.Unknown one ->
            refused
                "unknown_slice"
                (sliceText one <> " is not in the plan")
                (sliceAdd (sliceIdText one))
        Work.Exists one ->
            refused
                (sliceText one)
                "the plan has a slice of that id already"
                (sliceChange one `commented` "to change it instead")
        Work.Dropped one ->
            refused
                (sliceText one)
                "it was dropped, and a dropped slice's id is never used again"
                (sliceAdd (slot IdSlot) `commented` "under a new id")
        Work.Cycle ring ->
            refused
                "slice_cycle"
                ("slices " <> slices ring <> " would wait on each other in a cycle")
                ( sliceOnNone (NonEmpty.head ring)
                    `commented` "so it waits on no slice of the cycle"
                )
        Work.Needed one needing ->
            refused
                ("dropping " <> sliceText one)
                ("slices " <> slices needing <> " wait on it")
                ( Text.intercalate
                    " && "
                    (map sliceOnNone (toList needing) <> ["state slice drop " <> sliceIdText one])
                    `commented` "so none waits on it"
                )
    Work.Unsettled open ->
        refused
            "the slices' end"
            ("slices not merged: " <> slices open)
            goOn
    Work.Full cap ->
        choose
            "a new slice"
            ("the plan holds its cap of " <> tshow cap <> " live slices at the run's Fuel")
            ( ( "state slice drop "
                    <> slot IdSlot `commented` "a slice the plan no longer needs"
              )
                :| [ "state slice change "
                        <> slot IdSlot
                        <> " "
                        <> slot BriefSlot
                            `commented` "to fold the new work into a slice"
                   ]
            )
    Work.Unstopped one ->
        refused
            ("dropping " <> sliceText one)
            "its worker runs: its stop is recorded first"
            ( "state slice stopped "
                <> sliceIdText one
                <> " && state slice drop "
                <> sliceIdText one
                    `commented` "once its worker is stopped"
            )
    -- A refusal names no job: the SPAWN line names the role the slice's job takes.
    Work.NotLive one v ->
        refused
            ("version " <> versionText v <> " of " <> sliceText one)
            "it is not the slice's live version: its brief changed since"
            ( goOn
                `commented` "its SPAWN line briefs the slice's worker at the live version"
            )
    Work.VersionDone one v ->
        choose
            ("a worker for " <> sliceText one)
            ("version " <> versionText v <> " is done: a change makes a new one")
            ( ( "state slice merged "
                    <> sliceIdText one
                    <> " "
                    <> slot ShaSlot `commented` "once it merged"
              )
                :| [sliceChange one `commented` "for more work"]
            )
    Work.OutOfRetries one v ->
        choose
            ("a retry of " <> sliceText one)
            ("version " <> versionText v <> " spent its retries at the run's Fuel")
            (replan one)
    Work.OutOfSuccessors one v ->
        choose
            ("a successor for " <> sliceText one)
            ("version " <> versionText v <> " spent its successors at the run's Fuel")
            (replan one)
    Work.OutOfAttempts one most ->
        choose
            ("a worker for " <> sliceText one)
            ("it took its " <> tshow most <> " workers, the first included")
            (replan one)
    Work.NeverSent one v ->
        refused
            ("the hand-back of " <> sliceText one)
            ("no worker of version " <> versionText v <> " was sent")
            ( "state slice spawned "
                <> sliceIdText one `commented` "if its spawn went unrecorded"
            )
    Work.EndedAlready one v ->
        refused
            ("the hand-back of " <> sliceText one)
            ("its worker of version " <> versionText v <> " ended already")
            (goOn `commented` endedAlreadyWhy)
  where
    slices = Text.unwords . map sliceIdText . toList

-- | The slices done with none in the plan.
noSlice :: Failure
noSlice =
    refused
        "slice.done"
        "the plan holds no live slice: implement awaits the slices drawn here"
        (sliceAdd (slot IdSlot))

replan :: SliceId -> NonEmpty Text
replan one =
    (sliceChange one `commented` "to re-plan it")
        :| [ "state slice drop "
                <> sliceIdText one `commented` "if the plan no longer needs it"
           ]

sliceAdd :: Text -> Text
sliceAdd one = "state slice add " <> one <> " " <> slot BriefSlot

sliceChange :: SliceId -> Text
sliceChange one = "state slice change " <> sliceIdText one <> " " <> slot BriefSlot

sliceOnNone :: SliceId -> Text
sliceOnNone one = "state slice change " <> sliceIdText one <> " --after none"

-- | A refused move of an epic.
explainEpic :: Epic.EpicRefusal -> Failure
explainEpic = \case
    Epic.EpicExists epic ->
        refused
            "epic_exists"
            ("the run opened epic " <> epicNameText epic <> " already")
            (goOn `commented` "the epic stays open")
    Epic.EpicNotOpen epic ->
        refused
            "epic_not_open"
            ( "epic "
                <> epicNameText epic
                <> " merged already: a merged epic takes no new final PR"
            )
            (epicOpen (slot IdSlot) `commented` "a next epic")
    Epic.EpicNotReady epic ->
        refused
            "epic_not_ready"
            ( "epic "
                <> epicNameText epic
                <> " is not ready for review: it is open still"
            )
            ( "state epic ready "
                <> epicNameText epic
                <> " --pr "
                <> slot PrSlot
                    `commented` "once its final PR is open"
            )
    Epic.UnknownEpic epic ->
        refused
            "unknown_epic"
            ("the run never opened epic " <> epicNameText epic)
            (epicOpen (epicNameText epic))
    Epic.EpicUnmerged epic ->
        refused
            "epic_unmerged"
            ( "epic "
                <> epicNameText epic
                <> " has not merged: its final PR takes the merge loop as the lead's own step, never a task, and the run ends after it merges"
            )
            ( "state epic merged "
                <> epicNameText epic
                    `commented` "once its final PR merged, then merge.done again"
            )

epicOpen :: Text -> Text
epicOpen name =
    Text.unwords
        [ "state epic open"
        , name
        , "--repo"
        , "\"" <> slotName OwnerSlot <> "/" <> slotName RepoSlot <> "\""
        , "--branch"
        , slot BranchSlot
        ]
