-- | Outcomes of a flow's picks and Fuel steps, by name.
module Run.Testlib.Outcomes (
    skipOf,
    runOf,
    skipStep,
    pickOf,
    drawn,
) where

import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Step (EventName (..), OutcomeName (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Run.Catalog (AnyOutcome)
import Run.Catalog qualified as Catalog
import Run.Role (drawnOutcomes)

-- | The outcome that skips the flows' optional block of this name.
skipOf :: Text -> AnyOutcome
skipOf = skipStep "skip"

-- | The outcome that runs the flows' optional block of this name.
runOf :: Text -> AnyOutcome
runOf = skipStep "run"

skipStep :: Text -> Text -> AnyOutcome
skipStep way block = drawn ("skip_" <> block) way

-- | The outcome of the flows' pick of this name that takes this label.
pickOf :: Text -> Text -> AnyOutcome
pickOf = drawn

-- | The flows' drawn outcome of this event: a skip's or a pick's.
drawn :: Text -> Text -> AnyOutcome
drawn step way =
    fromMaybe
        (error ("no drawn " <> Text.unpack step <> "." <> Text.unpack way))
        ( find
            ((== EventName (StateName step) (OutcomeName way)) . Catalog.outcomeEvent)
            drawnOutcomes
        )
