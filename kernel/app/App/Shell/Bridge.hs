-- | What a run has checked out, brought out of a bridge its server removes ('Run.Place.leavesBridge').
module App.Shell.Bridge (
    PutBack,
    broughtFrom,
    broughtFromGone,
) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (for_)
import Data.Functor (void)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Shared.Effects.FileSystem (RoFileSystem, inDirectory)
import Shared.Effects.Git (Git, HeadAt (..), Removal (RecordOnly))
import Shared.Effects.Git qualified as Git
import Shared.Stored.Artifact (AbsPath, absPathText, pathText)
import Shared.Stored.StepArtifact (Branch)

-- | Both worktrees put back on what they were on.
type PutBack es = Eff es ()

{- | The first worktree detached at its commit, then the second switched to what
the first was on, as git lets one worktree hold a branch. Or why not, and then
both are as before. Files not committed stay in the first. Git has no
transaction: a kill between the two steps leaves the branch in neither.
-}
broughtFrom ::
    (Git :> es, RoFileSystem :> es) =>
    AbsPath -> AbsPath -> Eff es (Either Text (PutBack es))
broughtFrom from to = runExceptT $ do
    carried <- recorded from
    before <- recorded to
    commit <- ExceptT (maybe (Left noCommit) Right <$> inside from Git.headSha)
    ExceptT (switched from (Detached commit))
    lift (switched to carried) >>= \case
        Right () -> pure (void (switched to before *> switched from carried))
        Left why -> do
            lift (switched from carried) >>= except . Bifunctor.first (stuck why)
            throwE why
  where
    recorded at =
        ExceptT (inside at (Git.worktreeRecord (absPathText at)))
            >>= maybe (throwE ("git records nothing of " <> pathText at)) pure
    noCommit = pathText from <> " has no commit yet"
    stuck why also = why <> "; and " <> pathText from <> " stays detached: " <> also

{- | The same out of a bridge whose folder is gone: git's record of it names
what it was on and holds its branch, so the record goes first. Where the server
took the record too, the branch of the run's draft PR.
-}
broughtFromGone ::
    (Git :> es, RoFileSystem :> es) =>
    AbsPath -> AbsPath -> Maybe Branch -> Eff es (Either Text ())
broughtFromGone from to drafted = runExceptT $ do
    record <- ExceptT (inside to (Git.worktreeRecord gone))
    for_ record . const . ExceptT $ inside to (Git.worktreeRemove gone RecordOnly)
    case (record, drafted) of
        (Just carried, _) -> ExceptT (switched to carried)
        (Nothing, Just branch) -> ExceptT (switched to (OnBranch branch))
        (Nothing, Nothing) -> throwE "git no longer records which branch it was on"
  where
    gone = absPathText from

switched ::
    (Git :> es, RoFileSystem :> es) => AbsPath -> HeadAt -> Eff es (Either Text ())
switched at = inside at . Git.switchTo

inside :: (RoFileSystem :> es) => AbsPath -> Eff es a -> Eff es a
inside = inDirectory . absPathText
