-- | What chief finds before it starts a session, and the round's worktree it places.
module Processes.Chief.Workflows.ChiefStart (
    byChief,
    repositoryNamed,
    repositoryAt,
    branchFound,
    atPath,
    roundPlaced,
) where

import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error)
import Processes.Chief.Logic.ChiefStart (NamedRepo (..))
import Processes.Chief.Logic.ChiefStart qualified as ChiefStart
import Processes.Chief.View.StartRefusal (reviveHelp, startRefused)
import Processes.Chief.Workflows.Failing (onWorktree, orGitFailed, orStop)
import Shared.Console (Failure (..))
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git, originRepoHere)
import Shared.Effects.Git qualified as Git
import Shared.Stored.Artifact (AbsPath, absPathText, pathText)
import Shared.Stored.StepArtifact (Branch (..), Repo)
import Shared.Stored.StepArtifact qualified as Artifact
import System.FilePath (takeDirectory, takeFileName)

-- | Why a worktree chief starts a session in is locked, and the one lock chief takes off.
byChief :: Git.LockReason
byChief = Git.LockReason "chief"

repositoryNamed ::
    (Error Failure :> es, Git :> es, RoFileSystem :> es) =>
    AbsPath -> Eff es NamedRepo
repositoryNamed dir =
    uncurry (NamedRepo dir) <$> (orStop =<< repositoryAt reviveHelp dir)

-- | The main checkout of the repository a directory is in, and its GitHub repo.
repositoryAt ::
    (Git :> es, RoFileSystem :> es) =>
    Text -> AbsPath -> Eff es (Either Failure (FilePath, Repo))
repositoryAt asking dir =
    FileSystem.exists (absPathText dir) >>= \case
        False -> pure (refused "no such directory")
        True -> FileSystem.inDirectory (absPathText dir) $ do
            common <- Git.commonDir
            repo <- originRepoHere
            pure $ case (common, repo) of
                (Just gitDir, Just found)
                    | takeFileName gitDir == ".git" -> Right (takeDirectory gitDir, found)
                    | otherwise ->
                        refused "its repository has no main checkout to place a worktree under"
                (Nothing, _) -> refused "it is in no git repository"
                (Just _, Nothing) -> refused "its origin is no GitHub repository"
  where
    refused = Left . startRefused asking ("--repo " <> pathText dir)

{- | Where git, run in the repository, finds the branch, and whether the
worktree it is in stands.
-}
branchFound ::
    (Error Failure :> es, Git :> es, RoFileSystem :> es) =>
    FilePath -> Branch -> Eff es ChiefStart.BranchFound
branchFound mainCheckout branch =
    Git.findBranch branch
        >>= orGitFailed ("branch " <> Artifact.branchText branch)
        >>= \case
            Git.Nowhere -> pure ChiefStart.NoBranch
            Git.NotCheckedOut -> pure ChiefStart.InNoWorktree
            Git.OnlyOnOrigin -> pure ChiefStart.InNoWorktree
            Git.InWorktree holder -> do
                mainAt <- FileSystem.resolved mainCheckout
                at <- FileSystem.resolved holder
                stands <- FileSystem.exists (absPathText at)
                pure $ case (at == mainAt, stands) of
                    (True, _) -> ChiefStart.InMainCheckout at
                    (False, True) -> ChiefStart.StandingAt at
                    (False, False) -> ChiefStart.GoneAt at

-- | What is at the path a new worktree would go to, git run in the repository.
atPath ::
    (Error Failure :> es, Git :> es, RoFileSystem :> es) =>
    AbsPath -> Eff es ChiefStart.AtPath
atPath path =
    FileSystem.exists (absPathText path) >>= \case
        True -> pure ChiefStart.Occupied
        False ->
            maybe ChiefStart.Free (const ChiefStart.Recorded)
                <$> onWorktree path Git.worktreeRecord

-- | The round's worktree, git run in the repository: the one that stands locked, or a new one made at the path.
roundPlaced ::
    (Error Failure :> es, Git :> es) =>
    AbsPath -> Branch -> ChiefStart.RoundPlacing -> Eff es AbsPath
roundPlaced path branch = \case
    ChiefStart.Reuses at -> at <$ onWorktree at (Git.worktreeLock byChief)
    ChiefStart.Places -> made
    ChiefStart.Replaces gone -> do
        onWorktree gone (`Git.worktreeRemove` Git.RecordOnly)
        made
  where
    made =
        path
            <$ onWorktree
                path
                (\at -> Git.worktreePlace byChief at (Git.Existing (Git.OnBranch branch)))
