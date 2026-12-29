-- | An epic of the run, read off its moves: where it stands and what each stage knows.
module Facts.Workgraph.Data.Derived.Epic (
    Epic (..),
    OpenEpic (..),
    ReadyEpic (..),
    MergedEpic (..),
) where

import Shared.Stored.StepArtifact (Branch, Repo, Url)

-- | An epic by where it stands, each stage with what it knows.
data Epic = Open OpenEpic | Ready ReadyEpic | MergedInto MergedEpic
    deriving stock (Eq, Show)

-- | Opened on its branch of the repo: its tasks build on the branch.
data OpenEpic = OpenEpic {repo :: Repo, branch :: Branch}
    deriving stock (Eq, Show)

-- | Its final PR, of the branch into the default one, is open for review.
data ReadyEpic = ReadyEpic {repo :: Repo, branch :: Branch, pr :: Url}
    deriving stock (Eq, Show)

-- | Its final PR merged.
data MergedEpic = MergedEpic {repo :: Repo, branch :: Branch, pr :: Url}
    deriving stock (Eq, Show)
