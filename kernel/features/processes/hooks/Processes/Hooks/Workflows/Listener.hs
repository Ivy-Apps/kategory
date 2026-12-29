-- | The listener's port under its old module name.
module Processes.Hooks.Workflows.Listener (
    -- * For task owners: import these from their home, then drop them here
    Port,
    portText,
    defaultPort,
    parsePort,
    portRangeText,
) where

import Processes.Hooks.Data.Derived.Port (
    Port,
    defaultPort,
    parsePort,
    portRangeText,
    portText,
 )
