{- | What a command checks of the event it records, over the whole run, and
the words of each refusal.
-}
module Processes.Steps.Api (
    -- * Logic
    Refusal (..),
    FixSlicing (..),
    checked,
    reviewRequirements,
    triageRefused,
    outsidePlanStep,

    -- * View
    FixLines (..),
    explain,
    triageFlagsItHad,
) where

import Processes.Steps.Logic.Check (
    Refusal (..),
    checked,
    outsidePlanStep,
    reviewRequirements,
    triageRefused,
 )
import Processes.Steps.Logic.Pick (FixSlicing (..))
import Processes.Steps.View.Refusal (FixLines (..), explain, triageFlagsItHad)
