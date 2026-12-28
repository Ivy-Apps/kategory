-- | The door of the gaps: their events, and how the log holds them.
module Facts.Gaps.Api (
    GapEvent (..),
    gapEventType,
    gapEventData,
    gapEventReaders,
) where

import Facts.Gaps.Data.Stored.Codec (gapEventData, gapEventReaders)
import Facts.Gaps.Data.Stored.Event (GapEvent (..), gapEventType)
