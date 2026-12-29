-- | A task's brief as its child engineer reads it: the task's fields, then its first command.
module Facts.Workgraph.View.Brief (briefWith) where

import Data.Bool (bool)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Workgraph.Data.Derived.Epic (Epic)
import Facts.Workgraph.Logic.Epic (epicBranch)
import Shared.Stored.Fuel (fuelLabel)
import Shared.Stored.StepArtifact (
    Base (..),
    EpicName,
    Shape (..),
    Task (..),
    baseText,
    branchText,
    nonBlankText,
    shellPathText,
    taskIdText,
    topicText,
    urlText,
 )

{- | The task's fields, then this init line, in the task's worktree when the
breakdown names one. The base names the epic's branch, the one the child's
PR targets: a child given @on_epic:<name>@ opened its PR on @main@.
-}
briefWith :: Map EpicName Epic -> Task -> Text -> Text
briefWith epics found taskInit =
    Text.unlines taskLines
        <> "\n"
        <> maybe
            ""
            (\path -> "cd " <> Text.pack (shellPathText path) <> " && ")
            found.worktree
        <> taskInit
  where
    taskLines =
        [ "Task: " <> taskIdText found.id
        , "Title: " <> nonBlankText found.title
        , "Fuel: " <> fuelLabel found.fuel
        , "Base: " <> baseBranchText epics found.base
        , "Branch: " <> branchText found.branch
        , "Depends on: " <> listed (map taskIdText found.deps)
        , "QA: " <> yesNo found.qa
        , "Heavy: " <> yesNo found.heavy
        , "Security-sensitive: " <> listed (map topicText (Set.toList found.security))
        ]
            <> case found.shape of
                OwnPr -> []
                RoundOn url -> ["Round on PR: " <> urlText url]
    listed = \case
        [] -> "none"
        items -> Text.intercalate ", " items
    yesNo = bool "no" "yes"

{- | A base as a brief names it: an epic's by its branch, which the epic
holds from its opening on, any other as 'baseText' spells it.
-}
baseBranchText :: Map EpicName Epic -> Base -> Text
baseBranchText epics base = case base of
    OnEpic name -> maybe (baseText base) (branchText . epicBranch) (Map.lookup name epics)
    OnDefault -> baseText base
    OnTask _ -> baseText base
