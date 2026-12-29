-- | The parts @state show@ prints of any run, and the commands that print them.
module App.RunPart (
    Part (..),
    partName,
    summaryCommand,
    partCommand,
) where

import Data.Text (Text)
import Processes.Handover.Api (Cursor, atCursor)
import Shared.Stored.Id (RunId, runIdText)

-- | A part of a run that prints in full.
data Part = Decisions | Notes | Files | Agents | Events
    deriving stock (Eq, Show, Enum, Bounded)

partName :: Part -> Text
partName = \case
    Decisions -> "decisions"
    Notes -> "notes"
    Files -> "files"
    Agents -> "agents"
    Events -> "events"

summaryCommand :: RunId -> Text
summaryCommand run = "state show " <> runIdText run

-- | The command that prints a part of this run, at this cursor, or from its first page as the log stands.
partCommand :: RunId -> Part -> Maybe Cursor -> Text
partCommand run part = atCursor (summaryCommand run <> " " <> partName part)
