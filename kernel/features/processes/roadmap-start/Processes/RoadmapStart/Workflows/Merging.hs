-- | Merging the heads of a start's base into the item's branch on GitHub.
module Processes.RoadmapStart.Workflows.Merging (
    mergeAll,
    Outcome (..),
    Brought (..),
) where

import Shared.Github.Answer (NotDone (..), classify)
import Shared.Github.Rest (RestResponse (..), RestResult)
import Shared.Stored.HttpStatus (HttpStatus (statusCode))
import Shared.Stored.StepArtifact (Sha)

-- | How the merges ended. A start goes on after the first two, never after the last.
data Outcome
    = AllIn Brought
    | -- | This head conflicts with the branch. It and those left, in order, are for the worker to merge.
      ConflictAt Sha [Sha]
    | Stopped NotDone
    deriving stock (Eq, Show)

-- | Whether the merges changed the branch.
data Brought = NothingNew | NewCommits
    deriving stock (Eq, Show)

{- | Merges the heads in order, and stops at the first that did not go in. The
action posts one to GitHub's @/merges@, which answers 201 for a new merge
commit, 204 for a head the branch already holds and 409 for a conflict.
-}
mergeAll :: (Monad m) => (Sha -> m RestResult) -> [Sha] -> m Outcome
mergeAll post = go NothingNew
  where
    go brought = \case
        [] -> pure (AllIn brought)
        next : left ->
            post next >>= \result -> case classify result of
                Right response
                    | response.status.statusCode == 204 -> go brought left
                    | otherwise -> go NewCommits left
                Left (Failed response)
                    | response.status.statusCode == 409 -> pure (ConflictAt next left)
                Left notDone -> pure (Stopped notDone)
