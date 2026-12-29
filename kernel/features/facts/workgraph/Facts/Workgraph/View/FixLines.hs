-- | The commands on tasks, slices and child runs as the advice and a fix name them.
module Facts.Workgraph.View.FixLines (
    goneCommand,
    recordGone,
    sliceAddUsage,
    fixSliceAddUsage,
) where

import Data.Text (Text)
import Shared.FixLine (Slot (..), commented, slot)
import Shared.Stored.Id (RunId, runIdText)

-- | @state record gone@ for this child run, its why a slot.
goneCommand :: Text -> Text
goneCommand child = "state record gone " <> child <> " " <> slot WhySlot

{- | The fix that releases a child run whose agent is gone while its run
does not say so: it ended without a hand-back, or its handover never
reached the parent. The lead's @state record gone@, its why the agent's to
fill.
-}
recordGone :: RunId -> Text
recordGone child =
    goneCommand (runIdText child)
        `commented` "if its agent is gone"

-- | @state slice add@ as the advice and a fix name it.
sliceAddUsage :: Text
sliceAddUsage = "state slice add <id> [--after <id>,...] \"<brief>\""

-- | @state slice add@ of a fix slice as the advice names it: a @--row@ or @--unmet@ at least.
fixSliceAddUsage :: Text
fixSliceAddUsage = "state slice add <id> [--row <label>]... [--unmet R<number>]... \"<brief>\""
