-- | Why git placed no worktree, and the command that does by hand.
module Processes.Chief.View.GitRefusal (
    branchUnnamed,
    commitUnnamed,
    gitCommandIn,
    worktreeFailed,
    gitFailed,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)
import Shared.Stored.Artifact (AbsPath, pathText)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.StepArtifact (Branch (..), Sha, shellWord)
import Shared.Stored.StepArtifact qualified as Artifact

{- | Why git placed no worktree at this commit, once its record of the gone one
there was dropped: the fixes name the commit again, as a retry reads no record.
-}
commitUnnamed :: RunId -> AbsPath -> AbsPath -> Sha -> Text -> Failure
commitUnnamed run dir path sha why =
    (worktreeFailed path (why <> dropped))
        { fixes =
            ( git (Text.unwords ["branch", kept, Artifact.shaText sha])
                `commented` "first, or git's garbage collection may take it"
            )
                :| [placedByHand dir path kept]
        }
  where
    dropped =
        "; git's record of the gone one is dropped, and it may have been all that named its commit "
            <> Artifact.shaText sha
    kept = "kept-" <> runIdText run
    git = gitCommandIn dir

{- | Why git placed no worktree on this branch, once its record of the gone one
there was dropped: the fix names the branch again, as a retry reads no record
and may start on another.
-}
branchUnnamed :: AbsPath -> AbsPath -> Branch -> Text -> Failure
branchUnnamed dir path branch why =
    (worktreeFailed path (why <> dropped))
        { fixes = placedByHand dir path (shellWord name) :| []
        }
  where
    dropped =
        "; git's record of the gone one is dropped, and it may have been all that named its branch "
            <> name
    name = Artifact.branchText branch

-- | The fix that places the worktree on this branch, a shell word, so that a retry finds it standing.
placedByHand :: AbsPath -> AbsPath -> Text -> Text
placedByHand dir path branch =
    gitCommandIn
        dir
        (Text.unwords ["worktree add", shellWord (pathText path), branch])
        `commented` "once what git says is fixed: then run the same command again"

-- | This git command as run in the directory from anywhere.
gitCommandIn :: AbsPath -> Text -> Text
gitCommandIn dir command = Text.unwords ["git -C", shellWord (pathText dir), command]

-- | That git failed at the worktree at this path, and why.
worktreeFailed :: AbsPath -> Text -> Failure
worktreeFailed path = gitFailed ("worktree " <> pathText path)

-- | That git failed at this, and why.
gitFailed :: Text -> Text -> Failure
gitFailed what why =
    Failure
        Outage
        what
        why
        (pure "fix what git says, then run the same command again")
