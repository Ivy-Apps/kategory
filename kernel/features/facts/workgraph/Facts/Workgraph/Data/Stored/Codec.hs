{- | How the log and the CLI spell a task's state, as @state record task@ names
it, and how a slice's worker ended.
-}
module Facts.Workgraph.Data.Stored.Codec (
    prStates,
    taskStateName,
    taskStateKind,
    taskStateArgs,
    sliceEndingText,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Workgraph.Data.Stored.Slice (SliceEnding (..))
import Facts.Workgraph.Data.Stored.TaskState (TaskState (..))
import Shared.Stored.StepArtifact (Url, urlText)

-- | The states that name their PR, by the name 'taskStateName' gives each: @state record task@'s.
prStates :: [(Text, Url -> TaskState)]
prStates =
    [ ("ci", InCi)
    , ("review", InReview)
    , ("merged", Merged)
    , ("kept", Kept)
    , ("round", Round)
    , ("delivered", Delivered)
    ]

-- | As @state record task@ names it.
taskStateName :: TaskState -> Text
taskStateName = \case
    InCi _ -> "ci"
    InReview _ -> "review"
    Merged _ -> "merged"
    Kept _ -> "kept"
    Round _ -> "round"
    Parked _ _ -> "parked"
    Delivered _ -> "delivered"

{- | A task state as its status (#552's Appendix B section F) and the log's
@kind@ spell it; @state record task@'s name is 'taskStateName'.
-}
taskStateKind :: TaskState -> Text
taskStateKind = \case
    InCi _ -> "in_ci"
    InReview _ -> "in_review"
    Merged _ -> "merged"
    Kept _ -> "kept"
    Round _ -> "round"
    Parked _ _ -> "parked"
    Delivered _ -> "delivered"

-- | The arguments @state record task@ takes after the task's id for this state.
taskStateArgs :: TaskState -> Text
taskStateArgs moved =
    Text.unwords $
        taskStateName moved : case moved of
            InCi pr -> [urlText pr]
            InReview pr -> [urlText pr]
            Merged pr -> [urlText pr]
            Kept pr -> [urlText pr]
            Round pr -> [urlText pr]
            Parked why pr -> why : maybe [] (\url -> ["--pr", urlText url]) pr
            Delivered pr -> [urlText pr]

-- | How a slice's worker handed back, as the log spells it.
sliceEndingText :: SliceEnding -> Text
sliceEndingText = \case
    BriefDone -> "done"
    BriefFailed -> "failed"
    BriefHandedOver -> "handed_over"
