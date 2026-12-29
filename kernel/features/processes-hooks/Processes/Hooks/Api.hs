-- | What a caller outside the hooks feature uses of it: which run logs a blocked call.
module Processes.Hooks.Api (
    Bound (..),
    denialRun,
) where

import Processes.Hooks.Logic.Denied (Bound (..), denialRun)
