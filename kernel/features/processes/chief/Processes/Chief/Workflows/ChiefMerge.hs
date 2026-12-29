-- | What changed since the user approved a pull request.
module Processes.Chief.Workflows.ChiefMerge (
    changeSince,
    standingWorktree,
) where

import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Traversable (for)
import Effectful (Eff, (:>))
import Effectful.Error.Static (runErrorNoCallStack)
import Processes.Chief.Logic.ChiefMerge (Change (..), Commits (..))
import Processes.Chief.Logic.ChiefMerge qualified as ChiefMerge
import Processes.Chief.Logic.Lineage (Member (..))
import Processes.Chief.Workflows.Failing (orStop)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git, originRepoHere)
import Shared.Effects.Git qualified as Git
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.StepArtifact (Repo)
import Shared.Stored.StepArtifact qualified as Artifact

{- | Nothing: no change. Or why it cannot be told. It is read in a worktree of
the repository that still stands, wherever this is called.
-}
changeSince ::
    (Git :> es, RoFileSystem :> es) =>
    Repo ->
    [Member] ->
    [(Repo, Artifact.Sha)] ->
    Commits ->
    Eff es (Either Text (Maybe Change))
changeSince repo members mains commits
    | commits.approved == commits.head = pure (Right Nothing)
    | otherwise = case mains of
        [(_, main')] -> runExceptT $ do
            top <- ExceptT (standingWorktree repo members)
            ExceptT . FileSystem.inDirectory (absPathText top) . runErrorNoCallStack $
                readIn main'
        _ -> pure (Left "its default branch's head is unknown")
  where
    readIn main' = do
        for_ [commits.approved, commits.head, main'] $ \sha ->
            git (Git.fetchCommit sha Git.ShaOnOrigin)
        merged <-
            git (Git.mergeTree (Git.Reapply commits.approved commits.head main'))
        headTree <- git (Git.treeOf commits.head)
        for (ChiefMerge.changedFrom merged headTree) $ \tree ->
            let diff shape =
                    ChiefMerge.underConflicts merged
                        <$> git (Git.treeDiff shape tree commits.head)
             in Change <$> diff Git.Patch <*> diff Git.Stat
    git call = call >>= orStop

-- | The first worktree of the repository that still stands, or that none does.
standingWorktree ::
    (Git :> es, RoFileSystem :> es) =>
    Repo -> [Member] -> Eff es (Either Text AbsPath)
standingWorktree repo = standing . ChiefMerge.worktreesOf repo
  where
    standing [] =
        pure (Left ("no worktree of " <> Artifact.repoText repo <> " stands here"))
    standing (path : more) = do
        let top = absPathText path
        there <- FileSystem.exists top
        origin <-
            if there then FileSystem.inDirectory top originRepoHere else pure Nothing
        if fmap Artifact.repoKey origin == Just (Artifact.repoKey repo)
            then pure (Right path)
            else standing more
