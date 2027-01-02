-- | What chief reads now: a PR's state, its approver, a plan file.
module Processes.Chief.Workflows.ReadNow (
    prStateOf,
    approverNamed,
    planNow,
    readPull,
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
import Processes.Chief.Logic.Pull (
    Approver (..),
    WhyNoApprover (..),
    parseApprover,
 )
import Processes.Chief.Logic.Pull.Query (PullsQuery (..))
import Processes.Chief.Logic.Pull.Reads qualified as Reads
import Processes.Chief.Logic.PullNow (HandedPr (..), foundBy)
import Processes.Chief.Logic.Snapshot (Found)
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
import System.FilePath (takeDirectory, takeFileName)

{- | The approver in the file @STATE_APPROVER_FILE@ names, which the installed
@state@'s wrapper sets: an agent's own value never counts. 'GitHubDecides' only
where the file's folder shows no such name: a broken link, a folder in its place
or no file named at all leaves nobody to approve. A folder that cannot be listed
throws.
-}
approverNamed :: (Environment :> es, RoFileSystem :> es) => Eff es Approver
approverNamed =
    lookupEnv "STATE_APPROVER_FILE" >>= \case
        Nothing -> pure (NoApprover NotNamed)
        Just file ->
            FileSystem.readText file >>= \case
                Just text -> pure (parseApprover (Just text))
                Nothing -> do
                    names <- FileSystem.listDirectory (takeDirectory file)
                    pure $
                        if takeFileName file `elem` names
                            then NoApprover NotNamed
                            else parseApprover Nothing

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

-- | Where this PR stands now, or why GitHub did not answer for its repository.
readPull ::
    (Environment :> es, Gh :> es, RoFileSystem :> es, Sessions :> es) =>
    Runs -> HandedPr -> Eff es (Either Text (Reads.Replied Found))
readPull runs handed = do
    named <- approverNamed
    replies <- runErrorNoCallStack (traverse (uncurry asked) (Reads.pullsAsked prs))
    for (Reads.replied named prs <$> replies) $ \told ->
        (<$> told) . foundBy <$> ownersAtWork runs told.pulls
  where
    prs = [(handed.by, handed)]
    asked repo query =
        fmap (repo,)
            . orStop
            . Bifunctor.first ((Artifact.repoText repo <> ": ") <>)
            =<< gitHubTells query.request (parsePulls query.numbers)
