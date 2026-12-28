-- | A run's title: the words its lead gave it, read from the log alone.
module Run.Title (
    titleOf,
    titleCommand,
) where

import Data.Text (Text)
import Engine.Run.Stored.Event (EngineEvent (Titled))
import Run.Event (Envelope (..), Event (OfEngine))
import Run.Fold (unvoided)
import Shared.List (lastMaybe)
import Shared.Stored.Text (OneLine)

-- | The newest title no void dropped.
titleOf :: [Envelope] -> Maybe OneLine
titleOf logged = lastMaybe [title | OfEngine (Titled title) <- map (.event) kept]
  where
    (kept, _) = unvoided logged

-- | The command that titles the run, its words the agent's to fill in.
titleCommand :: Text
titleCommand = "state record title \"<words>\""
