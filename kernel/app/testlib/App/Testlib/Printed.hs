-- | The advice as a golden pins it: what @state next@ prints for a run.
module App.Testlib.Printed (printed) where

import App.Next (
    Advice (action, facts, gathered, prompt),
    deliver,
    deliverMore,
    deliverPrompt,
    explained,
    skippable,
 )
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Run.State (RunState (..))

{- | The advice as @state next@ prints it, less what only a live run adds: the
events it records, its refusals and its unsynced PR notes.
-}
printed :: RunState -> Advice -> Text
printed run advice =
    Text.unlines
        ( deliver Map.empty run.start advice.action
            : deliverMore Map.empty run.start advice
                <> [ "  " <> line
                   | line <- explained Map.empty run.start advice <> advice.facts <> skippable run
                   ]
                <> [deliverPrompt run.start advice | not (Text.null advice.prompt)]
                <> concat [[""] <> advice.gathered | not (null advice.gathered)]
        )
