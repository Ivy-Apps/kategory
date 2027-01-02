-- | What a run logs of its plan beside the steps that write it.
module Facts.Planning.Data.Stored.Event (
    PlanningEvent (..),
    planningEventType,
) where

import Data.Text (Text)
import Shared.Stored.Text (Verbatim)

newtype PlanningEvent
    = -- | The user changed the plan, in their own words.
      PlanChanged Verbatim
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
planningEventType :: PlanningEvent -> Text
planningEventType = \case
    PlanChanged _ -> "plan_changed"
