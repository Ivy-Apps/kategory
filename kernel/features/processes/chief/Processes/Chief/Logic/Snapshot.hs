-- | A PR handed over, as read on GitHub, with the run that owns it.
module Processes.Chief.Logic.Snapshot (
    PullRow (..),
    PullRead (..),
    Found (..),
    wentOnSince,
) where

import Data.Time (UTCTime)
import Engine.Run.Stored.Event (Start (..))
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Lineage (Lineage (..), lastMoved)
import Processes.Chief.Logic.Pull (PullState)
import Processes.Chief.Logic.Waiting (Ending, Root)
import Run.State (RunState (..))
import Shared.Stored.FlowName (LedFlow (..))
import Shared.Stored.Id (SessionId)
import Shared.Stored.StepArtifact (RunFlow (..), Sha, Url)

data PullRow = PullRow
    { state :: PullState
    , root :: Root
    , session :: Maybe SessionId
    -- ^ The one that leads the root run.
    , ending :: Maybe Ending
    -- ^ How the root run got over, if it did.
    , url :: Url
    , head :: Sha
    , going :: Natural
    -- ^ The seq of the line since which the root run goes on.
    }
    deriving stock (Eq, Show)

-- | A PR of 'Processes.Chief.Logic.Waiting.readyPrs', its root, and what GitHub said of it.
data PullRead = PullRead {owner :: Lineage, url :: Url, found :: Found}
    deriving stock (Show)

data Found
    = NotFound
    | -- | Its head, and where it stands.
      Found Sha PullState
    deriving stock (Eq, Show)

-- | Whether an owner that goes on shows in its log that it knows of the merge at this time.
wentOnSince :: Lineage -> UTCTime -> Bool
wentOnSince owner mergedAt = case owner.state.start.flow of
    Leads TenX -> False
    Leads Engineer -> moved
    Leads Architect -> moved
    Leads Upgrader -> moved
    Leads Fleet -> moved
    Reviews _ _ -> moved
  where
    moved = lastMoved owner.logged > mergedAt
