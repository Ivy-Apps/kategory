-- | The briefs of the work graph's workers: a task's child engineer's, and a slice worker's own part.
module Facts.Workgraph.View.Brief (briefWith, sliceHead) where

import Data.Bool (bool)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Plan.Work (worktreeLine)
import Facts.Workgraph.Data.Derived.Epic (Epic)
import Facts.Workgraph.Data.Stored.Slice (Slice (..), SliceJob (..))
import Facts.Workgraph.Logic.Epic (epicBranch)
import Facts.Workgraph.Logic.Slice (briefHead, briefLine)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Fuel (fuelLabel)
import Shared.Stored.Problem (problemText)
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

{- | A slice worker's brief up to its step's part: the slice and its live
version, which its hand-back names on a @Brief:@ line, its worktree once the
lead cut one, a fix slice's problems, then the slice's own brief.
-}
sliceHead ::
    -- | The slice's live version.
    Natural ->
    Maybe AbsPath ->
    Slice ->
    Text
sliceHead version worktree slice =
    Text.unlines
        ( briefHead slice.id version
            <> map worktreeLine (maybeToList worktree)
            <> fixesLine
            <> [ "Hand back with the line `"
                    <> briefLine version
                    <> "`: it says which brief you built."
               , ""
               , nonBlankText slice.brief
               , ""
               ]
        )
  where
    fixesLine = case slice.job of
        Builds -> []
        Fixes problems -> ["Fixes: " <> Text.intercalate ", " (map problemText (toList problems))]
