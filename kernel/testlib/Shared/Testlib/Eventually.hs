-- | Waiting in a test for what another process does.
module Shared.Testlib.Eventually (eventually) where

import Shared.Effects.Impl.Clock (sleepIO)
import System.Timeout (timeout)

-- | Looks until there is one. The bound is far above any wait, for a busy machine.
eventually :: String -> IO (Maybe a) -> IO a
eventually what look =
    timeout (60 * 1000000) go >>= maybe (fail ("not in 60 seconds: " <> what)) pure
  where
    go = look >>= maybe (sleepIO 0.05 *> go) pure
