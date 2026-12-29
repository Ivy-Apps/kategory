-- | A run's work as it prints it: its epics, its tasks, their held wakes and child runs.
module Facts.Workgraph.View.Lines (
    owedMerges,
    epics,
    epicRow,
    tasks,
    heldWakes,
    childRuns,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Plan.Work (
    Breakdown (..),
    ChildRun (..),
    Work (..),
    asWork,
    latest,
 )
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (stopToken, tokenWordName)
import Engine.Run.Stored.Child (
    Child (..),
    Said (..),
    Stop (..),
    StopCause (..),
 )
import Engine.Run.Stored.Principal (ChildTask (..))
import Engine.Run.Stored.Span (TokenWord (..))
import Facts.Workgraph.Data.Derived.Epic (Epic (..), ReadyEpic (..))
import Facts.Workgraph.Data.Derived.TaskWork (Notes (..), TaskWork)
import Facts.Workgraph.Data.Stored.Codec (taskStateKind)
import Facts.Workgraph.Data.Stored.TaskState (TaskState (Parked))
import Facts.Workgraph.Logic.Epic (epicBranch, epicPr, epicRepo, stageName)
import Facts.Workgraph.Logic.Task (childTaskId, pullRequest)
import Facts.Workgraph.Logic.Task qualified as Task
import Shared.Layout (Section, capped, table, titled)
import Shared.List (lastMaybe)
import Shared.Stored.Id (RunId, numberedText, runIdText)
import Shared.Stored.StepArtifact (
    EpicName,
    Task (..),
    baseText,
    branchText,
    epicNameText,
    repoText,
    shortSha,
    taskIdText,
    urlText,
 )
import Shared.Stored.Words (tshow)

-- | Each ready epic's final PR, which the user owes the run a merge of.
owedMerges :: Map EpicName Epic -> [Text]
owedMerges byName =
    [ "- merge epic "
        <> epicNameText name
        <> " ("
        <> stageName epic
        <> ", "
        <> urlText ready.pr
        <> ")"
    | (name, epic@(Ready ready)) <- Map.toList byName
    ]

-- | The run's epics by name, each at its stage.
epics :: Map EpicName Epic -> [Section]
epics byName =
    titled "epics:" [epicRow name epic | (name, epic) <- Map.toList byName]

{- | An epic as a row: its name, repo, branch, stage and its final PR once
it has one, as the resume packet's @epics@ section lists it.
-}
epicRow :: EpicName -> Epic -> Text
epicRow name epic =
    Text.unwords
        ( [ epicNameText name
          , repoText (epicRepo epic)
          , branchText (epicBranch epic)
          , stageName epic
          ]
            <> foldMap (pure . urlText) (epicPr epic)
        )

{- | The tasks of each fan-out's breakdown, in its order, with the columns
the fold knows: first those of each breakdown a later one replaced, as
they stood then.
-}
tasks :: RunId -> [TaskWork] -> [Section]
tasks run fans =
    concat
        [ titled
            (title listed.seq)
            ( table
                ( ["id", "status", "at_work", "base", "pr", "head", "child run"]
                    : map (taskRow fan) (Work.nodesOf Task.kind fan)
                )
            )
        | current <- fans
        , (title, fan) <-
            map ((replacedTitle,) . asWork) current.replaced <> [(currentTitle, current)]
        , Just listed <- [fan.breakdown]
        ]
  where
    currentTitle n = "tasks (breakdown " <> numberedText run n <> ", in breakdown order):"
    replacedTitle n = "tasks (breakdown " <> numberedText run n <> ", replaced by a later one):"

{- | A task's row. Its status is Appendix B section F's: a task an agent
took is running until a @task@ event moves it, and planned again once a
restart leaves it no child run.
-}
taskRow :: TaskWork -> Task -> [Text]
taskRow fan task =
    [ taskIdText task.id
    , status
    , if atWork then "yes" else "no"
    , baseText task.base
    , maybe "-" urlText (pullRequest fan task.id)
    , -- A short sha, as git abbreviates one.
      maybe "-" shortSha (Map.lookup task.id fan.notes.heads)
    , maybe "-" (runIdText . (.child.run)) (lastMaybe children)
    ]
        <> extra
  where
    atWork = task.id `elem` fan.atWork
    children = Work.childrenOf Task.kind fan task.id
    (status, extra) = case (Work.statusOf fan task.id, null children && not atWork) of
        (Just moved@(Parked why _), _) -> (taskStateKind moved, ["reason: " <> why])
        (Just moved, _) -> (taskStateKind moved, [])
        (Nothing, True) ->
            ( "planned"
            , ["after " <> Text.unwords (map taskIdText task.deps) | not (null task.deps)]
            )
        (Nothing, False) -> ("running", [])

-- | The CI wakes held for tasks, newest first.
heldWakes :: RunId -> [TaskWork] -> [Section]
heldWakes run fans =
    titled
        ("held wakes (" <> tshow (length held) <> "):")
        (capped ("state dump " <> runIdText run) (reverse held))
  where
    held =
        [ taskIdText task <> " " <> urlText url
        | fan <- fans
        , (task, url) <- fan.notes.held
        ]

-- | Every child run of the run's fan-outs, with its notes dir and the command that resumes it.
childRuns ::
    -- | The command that resumes a run.
    (RunId -> Text) ->
    Map RunId FilePath ->
    [TaskWork] ->
    [Section]
childRuns resume notesDirs fans =
    titled
        "child runs:"
        ( concat
            [ [ Text.unwords
                    [ runIdText childRun.child.run
                    , case childTaskId childRun.child of
                        Tasked task -> taskIdText task
                        Untasked -> "-"
                    , standing
                    , token
                    , "notes dir"
                    , maybe "-" Text.pack (Map.lookup childRun.child.run notesDirs)
                    ]
              , "  load: " <> resume childRun.child.run
              ]
            | fan <- fans
            , childRun <- fan.children
            , let (standing, token) = said (latest childRun)
            ]
        )
  where
    said = \case
        Nothing -> ("active", "-")
        Just (Finished _ _) -> ("finished", word ReadyWord)
        Just (AsksUp _) -> ("active", word NeedsDecisionWord)
        Just (Awaits _ _) -> ("active", word AwaitWord)
        Just (Ended stop) -> ("stopped", word (fst (stopToken (Gave stop.reason))))
    word = tokenWordName
