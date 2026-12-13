-- | What a test reads back from a review report.
module State.Review.Report.Fixtures (reviewFacts) where

import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import State.Review.Report (Format (Json), ReviewReport, printed)

-- | The verdict, shortfalls and coverage the report's JSON states.
reviewFacts :: ReviewReport -> Maybe Value
reviewFacts report = do
    Aeson.Object json <- Aeson.decodeStrictText (printed Json report)
    pure
        ( Aeson.Object
            ( KeyMap.filterWithKey
                (\key _ -> key `elem` ["verdict", "shortfalls", "coverage"])
                json
            )
        )
