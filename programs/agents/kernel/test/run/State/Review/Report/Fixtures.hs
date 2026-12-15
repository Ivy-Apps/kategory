-- | What a test reads back from a review report.
module State.Review.Report.Fixtures (reviewFacts) where

import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import State.Review.Report (Format (Json), ReviewReport, printed)
import State.Run.RunGen (sha)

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
