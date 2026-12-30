-- | A review report as the kernel prints it, and copies of it that differ in some keys.
module Processes.Evals.Testlib.PrintedReport (finishedReport, edited) where

import Data.Aeson (Key, Value, eitherDecodeStrict, encode)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString

{- | A finished review with seven findings: an eval keeps four of them, each
saying that the limiter resets on restart.
-}
finishedReport :: IO ByteString
finishedReport = ByteString.readFile "golden/report/review-report.v3.run.json"

-- | The finished report with these keys in place of its own.
edited :: [(Key, Value)] -> IO ByteString
edited changes =
    finishedReport
        >>= either fail (pure . ByteString.toStrict . encode . (KeyMap.fromList changes <>))
            . eitherDecodeStrict
