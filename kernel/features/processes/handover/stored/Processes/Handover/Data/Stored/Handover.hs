-- | A hand-over of a run to a fresh agent.
module Processes.Handover.Data.Stored.Handover (
    Handover (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Engine.Run.Stored.Span (HandoverReason (..))
import Numeric.Natural (Natural)
import Shared.Stored.Text (Verbatim)

-- | A hand-over to a fresh agent: why, where the work stands, and what to do next.
data Handover = Handover
    { reason :: HandoverReason
    , summary :: Verbatim
    , next :: NonEmpty Verbatim
    , changed :: Set Natural
    -- ^ The facts, by seq, whose cited lines no longer read as saved: one in doubt is left out.
    }
    deriving stock (Eq, Show)
