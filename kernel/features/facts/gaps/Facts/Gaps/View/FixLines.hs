-- | @state record gap@ as a fix and a usage line name it.
module Facts.Gaps.View.FixLines (
    gapSourceUsage,
    recordGapCommand,
) where

import Data.Text (Text)
import Facts.Gaps.Data.Stored.Gap (GapText, gapSourceText, gapTextText)
import Shared.Stored.Fuel (choices)
import Shared.Stored.StepArtifact (shellWord)

-- | The value @--source@ takes on a gap.
gapSourceUsage :: Text
gapSourceUsage = "<" <> choices gapSourceText <> ">"

-- | @state record gap@ of this text, its source, kind and severity slots the agent fills.
recordGapCommand :: GapText -> Text
recordGapCommand text =
    "state record gap --source "
        <> gapSourceUsage
        <> " --kind <kind> --severity <severity> "
        <> shellWord (gapTextText text)
