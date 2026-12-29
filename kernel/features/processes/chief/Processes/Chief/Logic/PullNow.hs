-- | Where a PR stands now, given who may be at work on it.
module Processes.Chief.Logic.PullNow (
    foundIn,
    settledBy,
) where

import Data.Maybe (fromMaybe, listToMaybe)
import Processes.Chief.Logic.Inbox (PullNow (..))
import Processes.Chief.Logic.Lineage (HeldPr (..), Lineage (..))
import Processes.Chief.Logic.Pull (
    Gated (..),
    Hold (..),
    OwnerAtWork (..),
    settle,
 )
import Processes.Chief.Logic.Pull.Reads qualified as Reads
import Processes.Chief.Logic.Snapshot (Found (..), PullRead (..))
import Shared.Stored.StepArtifact qualified as Artifact

foundIn :: Reads.Replied PullNow -> Found
foundIn = maybe NotFound (.read.found) . listToMaybe . (.pulls)

-- | The PR where it stands, given who may be at work on each approved one.
settledBy ::
    [(Artifact.Url, OwnerAtWork)] ->
    ((Lineage, HeldPr), Maybe Reads.Stands) ->
    PullNow
settledBy atWork ((owner, pr), stands) = case stands of
    Nothing -> PullNow (PullRead owner pr.url NotFound) Nothing
    Just found ->
        PullNow
            (PullRead owner pr.url (Found found.head (state found.gated)))
            found.awaited
  where
    state = \case
        Settled known -> known
        NeedsOwner approvable ->
            settle approvable (fromMaybe (OnHold SessionUnreadable) (lookup pr.url atWork))
