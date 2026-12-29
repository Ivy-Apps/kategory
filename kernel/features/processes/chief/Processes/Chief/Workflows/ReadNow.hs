-- | What chief reads now: a PR's state, its approver, a plan file.
module Processes.Chief.Workflows.ReadNow (
    prStateOf,
    approverNamed,
    planNow,
    readPulls,
) where

import Data.Bifunctor qualified as Bifunctor
import Data.Functor ((<&>))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Traversable (for)
import Effectful (Eff, (:>))
import Effectful.Error.Static (runErrorNoCallStack)
import Effectful.Exception (try)
import Processes.Chief.Effects.Sessions (Sessions)
import Processes.Chief.Logic.ChiefArchive qualified as ChiefArchive
import Processes.Chief.Logic.Inbox (PullNow (..))
import Processes.Chief.Logic.Lineage (HeldPr (..), Lineage (..))
import Processes.Chief.Logic.Pull (Approver, parseApprover)
import Processes.Chief.Logic.Pull.Query (PullsQuery (..))
import Processes.Chief.Logic.Pull.Reads qualified as Reads
import Processes.Chief.Logic.PullNow (settledBy)
import Processes.Chief.View.ChiefArchive qualified as ChiefArchive (
    parsePrState,
 )
import Processes.Chief.View.Pull.Query (parsePulls)
import Processes.Chief.Workflows.AtWork (ownersAtWork)
import Processes.Chief.Workflows.Failing (orStop)
import Processes.Chief.Workflows.GitHub (gitHubTells)
import Processes.Chief.Workflows.Runs (Runs (..))
import Shared.Artifact (Contents (..), sha256Of)
import Shared.Effects.Environment (Environment, lookupEnv)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.PlanFile qualified as ChiefEvent (PlanFile (..))
import Shared.Stored.StepArtifact (prAddress)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.StepArtifact qualified as Event (Url (..))

{- | The approver in the file @STATE_APPROVER_FILE@ names, which the installed
@state@'s wrapper sets: an agent's own value never counts.
-}
approverNamed :: (Environment :> es, RoFileSystem :> es) => Eff es Approver
approverNamed =
    lookupEnv "STATE_APPROVER_FILE"
        >>= fmap parseApprover . maybe (pure Nothing) FileSystem.readText

-- | The plan file as it is now, if it reads.
planNow ::
    (RoFileSystem :> es) =>
    AbsPath -> Eff es (Maybe ChiefEvent.PlanFile)
planNow path =
    FileSystem.readContents path <&> \case
        Readable bytes -> Just (ChiefEvent.PlanFile path (sha256Of bytes))
        Unreadable -> Nothing

-- | Where GitHub says the PR stands now; unknown when it does not answer.
prStateOf :: (Gh :> es) => Event.Url -> Eff es ChiefArchive.PrState
prStateOf url = case prAddress url of
    Nothing -> pure (ChiefArchive.PrUnknown "its URL names no pull request")
    Just pr ->
        try (Gh.graphql (ChiefArchive.prStateQuery pr)) <&> \case
            Left (Gh.GhOutage why) -> ChiefArchive.PrUnknown (Text.strip why)
            Right reply -> ChiefArchive.parsePrState reply

-- | Where these PRs stand now, or which repository GitHub did not answer for and why.
readPulls ::
    (Environment :> es, Gh :> es, RoFileSystem :> es, Sessions :> es) =>
    Runs -> [(Lineage, HeldPr)] -> Eff es (Either Text (Reads.Replied PullNow))
readPulls runs prs = do
    named <- approverNamed
    replies <- runErrorNoCallStack (traverse (uncurry asked) (Reads.pullsAsked prs))
    for (Reads.replied named prs <$> replies) $ \told ->
        (<$> told) . settledBy <$> ownersAtWork runs told.pulls
  where
    asked repo query =
        fmap (repo,)
            . orStop
            . Bifunctor.first ((Artifact.repoText repo <> ": ") <>)
            =<< gitHubTells query.request (parsePulls query.numbers)
