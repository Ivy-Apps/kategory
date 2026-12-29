-- | The root runs of the store, as chief read them.
module Processes.Chief.Workflows.Runs (
    Runs (..),
    Root (..),
    membersOf,
    unreadRootsOf,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Engine.Store.Effects.Log (Position)
import Facts.Roadmap.Api qualified as Roadmap
import Processes.Chief.Logic.ChiefStart qualified as ChiefStart
import Processes.Chief.Logic.Lineage (Lineage (..), Member (..))
import Processes.Chief.Logic.Pull.Reads qualified as Reads
import Run.Event (Envelope (..))
import Shared.Stored.Id (RunId, SessionId (..))

-- | Every root run of the store, as read at this position, chief's own log, and each agent a fleet run launched.
data Runs = Runs
    { position :: Maybe Position
    , chief :: SessionId
    , chiefLog :: NonEmpty Envelope
    , roadmap :: Roadmap.Roadmap
    -- ^ As chief's log leaves it.
    , launched :: [ChiefStart.Launched]
    , roots :: [(RunId, Root)]
    }

-- | A root run as its log reads, or its rows when it does not.
data Root = ReadRoot Lineage | UnreadableRoot Reads.UnreadRoot

membersOf :: Runs -> [Member]
membersOf runs = map (member . snd) runs.roots
  where
    member = \case
        ReadRoot root -> Read root
        UnreadableRoot root -> Unread root.run

unreadRootsOf :: Runs -> [Reads.UnreadRoot]
unreadRootsOf runs = [root | (_, UnreadableRoot root) <- runs.roots]
