-- | What ends chief's steps: the value a step gave, or the refusal that it failed.
module Processes.Chief.Workflows.Failing (
    orStop,
    orGitFailed,
    onWorktree,
    roundAllowed,
) where

import Data.Bifunctor qualified as Bifunctor
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, throwError)
import Processes.Chief.Logic.ChiefStart qualified as ChiefStart
import Processes.Chief.View.GitRefusal (gitFailed, worktreeFailed)
import Processes.Chief.View.StartRefusal (roundHelp, roundRefused)
import Shared.Console (Failure (..))
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.StepArtifact (PrAddress (..))
import Shared.Stored.StepArtifact qualified as Artifact

-- | The value, or the failure ends the steps it is in.
orStop :: (Error e :> es, Show e) => Either e a -> Eff es a
orStop = either throwError pure

-- | What git gave, or the refusal that it failed at this.
orGitFailed :: (Error Failure :> es) => Text -> Either Text a -> Eff es a
orGitFailed what = orStop . Bifunctor.first (gitFailed what)

-- | What git gave for the worktree at this path, or the refusal that it failed there.
onWorktree ::
    (Error Failure :> es) =>
    AbsPath -> (FilePath -> Eff es (Either Text a)) -> Eff es a
onWorktree path run =
    orStop . Bifunctor.first (worktreeFailed path) =<< run (absPathText path)

roundAllowed ::
    (Error Failure :> es) =>
    PrAddress -> Either ChiefStart.RoundRefusal a -> Eff es a
roundAllowed pr = orStop . Bifunctor.first (roundRefused roundHelp (Artifact.prUrl pr))
