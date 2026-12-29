-- | What only a worktree holds, read before chief archives it.
module Processes.Chief.Workflows.ChiefArchive (
    localWorkAt,
    gitIn,
) where

import Control.Monad qualified as Monad
import Data.Either (fromRight, isRight)
import Data.Functor ((<&>))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Exception (IOException, try)
import Numeric.Natural (Natural)
import Processes.Chief.Logic.ChiefArchive qualified as ChiefArchive
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.StepArtifact (Sha)
import Shared.Stored.Words (tshow)
import System.FilePath ((</>))

{- | What only this worktree holds, given the heads of merged PRs. A head this
repository cannot get is no head of its own PRs, so it is left out.
-}
localWorkAt ::
    (Git :> es, RoFileSystem :> es) =>
    [(Sha, Natural)] -> ChiefArchive.Place -> Eff es ChiefArchive.LocalWork
localWorkAt merged place =
    FileSystem.exists (absPathText place.path) >>= \case
        False -> pure ChiefArchive.LeftOut
        True -> either ChiefArchive.Unreadable id <$> gitIn place.path (Right <$> looked)
  where
    looked = case place.check of
        ChiefArchive.IfThere -> held
        ChiefArchive.IfLinked ->
            checkout >>= \case
                Just ChiefArchive.LinkedWorktree -> held
                Just ChiefArchive.MainCheckout -> pure ChiefArchive.LeftOut
                Nothing -> pure ChiefArchive.LeftOut
    -- A main checkout's own git dir is the repo's common one. None outside a repo.
    checkout = do
        top <- Git.toplevel
        fmap (checkoutOf (fromRight "" top </> ".git")) <$> Git.commonDir
    checkoutOf ownDir common
        | common == ownDir = ChiefArchive.MainCheckout
        | otherwise = ChiefArchive.LinkedWorktree
    held = do
        here <- Monad.filterM (fmap isRight . fetched) merged
        Git.localWork (map fst here) >>= \case
            Git.NoLocalWork -> pure ChiefArchive.NoLocalWork
            Git.Holds what -> pure (ChiefArchive.Holds what)
            Git.NoRemote ->
                ChiefArchive.NoRemote . fromMaybe ChiefArchive.LinkedWorktree <$> checkout
            Git.Unreadable why -> pure (ChiefArchive.Unreadable why)
    fetched (sha, number) = Git.fetchCommit sha (Git.PullHead number)

-- | What git answers in this worktree, or why it could not be entered or git not run.
gitIn ::
    (RoFileSystem :> es) =>
    AbsPath -> Eff es (Either Text a) -> Eff es (Either Text a)
gitIn path ask =
    try (FileSystem.inDirectory (absPathText path) ask)
        <&> either (\(e :: IOException) -> Left (tshow e)) id
