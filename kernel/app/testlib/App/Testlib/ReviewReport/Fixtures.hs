-- | What a test reads back from a review report.
module App.Testlib.ReviewReport.Fixtures (reviewFacts) where

import App.ReviewReport (Format (Json), ReviewReport, printed)
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Shared.Testlib.TaskFixtures (sha)

-- | The verdict and shortfalls the report's JSON states, on any head.
reviewFacts :: ReviewReport -> Maybe Value
reviewFacts report = do
    Aeson.Object json <- Aeson.decodeStrictText (printed (Json sha) report)
    pure
        ( Aeson.Object
            ( KeyMap.filterWithKey
                (\key _ -> key `elem` ["verdict", "shortfalls"])
                json
            )
        )
