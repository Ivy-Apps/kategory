-- | The folders the factory serves: repositories, and the homes of its own agents.
module Processes.Factory.Data.Derived.Served (Repository (..), Served (..), repositoriesOf) where

import Data.Set (Set)
import Data.Set qualified as Set
import Shared.Stored.Artifact (AbsPath)

{- | A git repository, by the real path of its common directory: a worktree of it
is the same repository.
-}
newtype Repository = Repository AbsPath
    deriving stock (Eq, Ord, Show)

data Served = Served
    { repository :: Repository
    , folder :: AbsPath
    -- ^ Where its server runs: the top folder of the worktree the user named.
    }
    deriving stock (Eq, Ord, Show)

repositoriesOf :: (Foldable f) => f Served -> Set Repository
repositoriesOf = foldMap (Set.singleton . (.repository))
