-- | How the log writes planning's events and reads them back.
module Facts.Planning.Data.Stored.Codec (
    planningEventData,
    planningEventReaders,
) where

import Data.Aeson (Object, (.=))
import Data.Aeson.Types (Parser, Series)
import Data.Text (Text)
import Facts.Planning.Data.Stored.Event (PlanningEvent (..))
import Shared.Stored.Codec (verbatimAt)
import Shared.Stored.Text (verbatimText)

planningEventData :: PlanningEvent -> Series
planningEventData = \case
    PlanChanged words' -> "text" .= verbatimText words'

planningEventReaders :: [(Text, Object -> Parser PlanningEvent)]
planningEventReaders = [("plan_changed", fmap PlanChanged . verbatimAt "text")]
