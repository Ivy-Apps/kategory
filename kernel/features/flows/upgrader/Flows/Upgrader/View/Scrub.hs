-- | What @upgrader-scrub@ says of a redaction.
module Flows.Upgrader.View.Scrub (renderHit) where

import Data.Text (Text)
import Flows.Upgrader.Logic.Scrub (Column (..), Hit (..), Line (..), classId)
import Shared.Stored.Words (tshow)

-- | The stderr line of a hit: @<class>\\t<line>:<col>@.
renderHit :: Hit -> Text
renderHit (Hit cls (Line line) (Column column)) =
    classId cls <> "\t" <> tshow line <> ":" <> tshow column
