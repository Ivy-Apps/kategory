-- | What chief reads now: a PR's state, its approver, a plan file.
module Processes.Chief.Workflows.ReadNow (
    prStateOf,
    approverNamed,
    planNow,
) where

import Data.Functor ((<&>))
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Effectful.Exception (try)
import Processes.Chief.Logic.ChiefArchive qualified as ChiefArchive
import Processes.Chief.Logic.Pull (Approver, parseApprover)
import Processes.Chief.View.ChiefArchive qualified as ChiefArchive (
    parsePrState,
 )
import Shared.Effects.Environment (Environment, lookupEnv)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.Stored.Artifact (AbsPath, Contents (..), sha256Of)
import Shared.Stored.PlanFile qualified as ChiefEvent (PlanFile (..))
import Shared.Stored.StepArtifact (prAddress)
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
