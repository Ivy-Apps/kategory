-- | A tasked child's handover on its way to its parent.
module Processes.Handover.Data.Derived.GoneUp (
    GoneUp (..),
) where

import Engine.Run.Stored.Span qualified as Event (HandoverReason (..))
import Numeric.Natural (Natural)
import Shared.Stored.Id (RunId)

-- | A tasked child's handover on its way up: its parent, the child, its handover's line and reason.
data GoneUp = GoneUp
    { parent :: RunId
    , child :: RunId
    , at :: Natural
    , reason :: Event.HandoverReason
    }
