-- | A hand-over of a run to a fresh agent.
module Processes.Handover.Data.Stored.Handover (
    Handover (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Engine.Run.Stored.Span (HandoverReason (..))
import Shared.Stored.Text (Verbatim)

-- | A hand-over to a fresh agent: why, where the work stands, and what to do next.
data Handover = Handover
    { reason :: HandoverReason
    , summary :: Verbatim
    , next :: NonEmpty Verbatim
    }
    deriving stock (Eq, Show)
