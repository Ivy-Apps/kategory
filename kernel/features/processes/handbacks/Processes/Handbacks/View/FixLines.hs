-- | The hand-back commands as a fix names them.
module Processes.Handbacks.View.FixLines (
    failedPipe,
) where

import Data.Text (Text)
import Run.Commands (failedCommand)
import Shared.FixLine (commented)

{- | The fix that records a hook-tracked worker whose agent ended with no
hand-back while no hook saw it end: this hand-back command, fed a FAILED
line, its why the agent's to fill.
-}
failedPipe :: Text -> Text
failedPipe handback =
    failedCommand handback
        `commented` "if its agent ended with no hand-back and state next still counts it"
