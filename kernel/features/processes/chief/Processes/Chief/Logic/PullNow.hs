-- | Where a PR stands now, given who may be at work on it.
module Processes.Chief.Logic.PullNow (
    HandedPr (..),
    HandedBy (..),
    foundIn,
    settledBy,
    foundBy,
    stateBy,
    stateUnder,
) where

import Data.Maybe (fromMaybe, listToMaybe)
import GHC.Records (HasField)
import Processes.Chief.Logic.Inbox (PullNow (..))
import Processes.Chief.Logic.Lineage (HeldPr (..), Lineage (..))
import Processes.Chief.Logic.Pull (
    Gated (..),
    Hold (..),
    OwnerAtWork (..),
    PullState,
    settle,
 )
import Processes.Chief.Logic.Pull.Reads qualified as Reads
import Processes.Chief.Logic.Snapshot (Found (..), PullRead (..))
import Shared.Stored.StepArtifact qualified as Artifact

-- | A PR that waits for chief's merge, and what handed it over.
data HandedPr = HandedPr {by :: HandedBy, url :: Artifact.Url}

data HandedBy
    = ByRun Lineage
    | -- | A live item of chief's roadmap, of a PR that no run holds.
      ByItem

foundIn :: Reads.Replied Found -> Found
foundIn = fromMaybe NotFound . listToMaybe . (.pulls)

-- | The PR where it stands, given who may be at work on each approved one.
settledBy ::
    [(Artifact.Url, OwnerAtWork)] ->
    ((Lineage, HeldPr), Maybe Reads.Stands) ->
    PullNow
settledBy atWork pull@((owner, pr), stands) =
    PullNow (PullRead owner pr.url (foundBy atWork pull)) ((.awaited) =<< stands)

-- | What GitHub shows of the PR, given who may be at work on each approved one.
foundBy ::
    (HasField "url" pr Artifact.Url) =>
    [(Artifact.Url, OwnerAtWork)] ->
    ((owner, pr), Maybe Reads.Stands) ->
    Found
foundBy atWork ((_, pr), stands) =
    maybe
        NotFound
        (\found -> Found found.head (stateBy atWork pr.url found.gated))
        stands

-- | How far this PR's gates let it, given who may be at work on each approved one.
stateBy :: [(Artifact.Url, OwnerAtWork)] -> Artifact.Url -> Gated -> PullState
stateBy atWork url =
    stateUnder . fromMaybe (OnHold SessionUnreadable) $ lookup url atWork

-- | How far a PR's gates let it, given who may be at work on it.
stateUnder :: OwnerAtWork -> Gated -> PullState
stateUnder owner = \case
    Settled known -> known
    NeedsOwner approvable -> settle approvable owner
