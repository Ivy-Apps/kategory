-- | What a run has checked out, brought out of a bridge its server removes ('Run.Place.leavesBridge').
module App.Shell.Bridge (
    PutBack,
    Unbrought (..),
    broughtFrom,
    broughtFromGone,
) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Bifunctor qualified as Bifunctor
import Data.Functor (void)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Shared.Effects.FileSystem (RoFileSystem, inDirectory)
import Shared.Effects.Git (BranchUse, Git, HeadAt (..), Removal (RecordOnly))
import Shared.Effects.Git qualified as Git
import Shared.Stored.Artifact (AbsPath, absPathText, pathText)
import Shared.Stored.StepArtifact (Branch)

-- | Both worktrees put back on what they were on.
type PutBack es = Eff es ()

{- | The second worktree switched to what the first is on, then the first
detached at its commit. Or why not, and then both are as before. Files not
committed stay in the first. Git has no transaction: a kill between the two
steps leaves both on the branch, and the same call again goes through.
-}
broughtFrom ::
    (Git :> es, RoFileSystem :> es) =>
    AbsPath -> AbsPath -> Eff es (Either Text (PutBack es))
broughtFrom from to = runExceptT $ do
    carried <- recorded from
    before <- recorded to
    commit <- ExceptT (maybe (Left noCommit) Right <$> inside from Git.headSha)
    ExceptT (switched to Git.Shared carried)
    let back = void (switched to Git.Shared before)
    lift (switched from Git.Alone (Detached commit)) >>= \case
        Right () -> pure (switched from Git.Shared carried *> back)
        Left why -> lift back *> throwE why
  where
    recorded at =
        ExceptT (inside at (Git.worktreeRecord (absPathText at)))
            >>= maybe (throwE ("git records nothing of " <> pathText at)) pure
    noCommit = pathText from <> " has no commit yet"

-- | Why the worktree is not on what a bridge that is gone was on, and what that is, where known.
data Unbrought = Unbrought {why :: Text, was :: Maybe HeadAt}

{- | The same out of a bridge whose folder is gone, as git's record of it says,
or the branch of the run's draft PR where the server took the record too. The
worktree is not switched where this says why to keep it. The record goes either
way, as it holds the branch, but last: a kill before that leaves it to read again.
-}
broughtFromGone ::
    (Git :> es, RoFileSystem :> es) =>
    AbsPath -> AbsPath -> Maybe Branch -> Maybe Text -> Eff es (Either Unbrought ())
broughtFromGone from to drafted kept =
    inside to (Git.worktreeRecord gone) >>= \case
        Left why -> pure (Left (Unbrought why onDrafted))
        Right Nothing -> broughtTo Git.Alone onDrafted
        Right (Just carried) -> do
            brought <- broughtTo Git.Shared (Just carried)
            dropped <- inside to (Git.worktreeRemove gone RecordOnly)
            pure (brought <* Bifunctor.first (`Unbrought` Just carried) dropped)
  where
    gone = absPathText from
    onDrafted = OnBranch <$> drafted
    broughtTo use was =
        Bifunctor.first (`Unbrought` was) <$> case (kept, was) of
            (Just why, _) -> pure (Left why)
            (Nothing, Just at) -> switched to use at
            (Nothing, Nothing) -> pure (Left "git no longer records which branch it was on")

switched ::
    (Git :> es, RoFileSystem :> es) =>
    AbsPath -> BranchUse -> HeadAt -> Eff es (Either Text ())
switched at use = inside at . Git.switchTo use

inside :: (RoFileSystem :> es) => AbsPath -> Eff es a -> Eff es a
inside = inDirectory . absPathText
