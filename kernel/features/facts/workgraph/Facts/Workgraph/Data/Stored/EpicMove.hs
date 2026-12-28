-- | What an epic's event does.
module Facts.Workgraph.Data.Stored.EpicMove (
    EpicMove (..),
) where

import Shared.Stored.StepArtifact (Branch, Repo, Url)

-- | What an epic's event does: open it on a branch, mark it ready with its PR, or merge it.
data EpicMove = Opens Repo Branch | Readies Url | Merges
    deriving stock (Eq, Show)
