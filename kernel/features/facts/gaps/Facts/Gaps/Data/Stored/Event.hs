-- | What a run logs of its gaps: each one seen, and what became of it.
module Facts.Gaps.Data.Stored.Event (
    GapEvent (..),
    gapEventType,
) where

import Data.Text (Text)
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Gap,
    GapMove (..),
    GapSource,
    linkingType,
 )
import Numeric.Natural (Natural)
import Shared.Stored.Id (EventRef)

data GapEvent
    = {- | A gap the lead saw in the flow or its tools, logged in place of a
      loose notes file: it moves nothing.
      -}
      Gapped Gap
    | {- | The gap logged at this seq of the run moves on: a fix proposed, or
      closed. Taken whatever state the run is in, a finished one too.
      -}
      GapMoved Natural GapMove
    | {- | Who owns the fix of the gap logged at this seq of the run, from here
      on: the newest wins. Taken whatever state the run is in, a finished one too.
      -}
      GapSourced Natural GapSource
    | {- | The gap logged at this seq of the run duplicates the gap named, maybe
      in another run: that gap's fix is its fix from here on. Taken whatever
      state the run is in, a finished one too.
      -}
      GapSame Natural EventRef
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
gapEventType :: GapEvent -> Text
gapEventType = \case
    Gapped _ -> "gap"
    GapMoved _ move -> case move of
        Propose _ -> "gap_fix_proposed"
        Close (Fixed _) -> "gap_fixed"
        Close (WontFix _) -> "gap_wont_fix"
    GapSourced _ _ -> "gap_sourced"
    GapSame _ _ -> linkingType
