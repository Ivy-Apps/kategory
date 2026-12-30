{- | The hook every suite applies to all its items: UTF-8 for the whole
process, then a time limit on each item.
-}
module Shared.Testlib.TestHook (hook, unitHook) where

import Control.Monad ((>=>))
import Shared.Effects.Impl.Console (useUtf8)
import System.Timeout (timeout)
import Test.Hspec (Spec, around_, expectationFailure, parallel, runIO)

{- | Unit items run in parallel: each has its own temp dir and database and
shares no global state. The e2e suite keeps the serial 'hook', since its items
spawn many processes and are timeout-sensitive under load (#787).

The slowest passing unit item we saw took 54s, so the limit is lower than the
e2e one.
-}
unitHook :: Spec -> Spec
unitHook = parallel . within 120

{- | The hook of the e2e suite. An e2e item's time scales with the CPU share it
gets: the 10x round item spawns hundreds of processes and takes ~14s on an idle
machine. A loaded CI runner pushed two items past a 60s limit (#787), so the
limit is far above any item, and still catches a hang.
-}
hook :: Spec -> Spec
hook = within 300

{- | UTF-8 before any spec runs: a runner may have no locale, and the C one is
ASCII, yet the specs read and write UTF-8 files and speak it to the binaries.

No item may run past the limit, in seconds. It fails here instead of hanging
the suite, for one of three causes:

- It is too slow for the limit, such as on a busy machine.
- A fold or property that never leaves a loop. 'timeout' cannot promptly stop a
  loop that never allocates.
- A bug in GHC's threaded runtime: two threads that first use one string literal
  at the same time can both wait for good. 'timeout' does stop such a wait.
  https://gitlab.haskell.org/ghc/ghc/-/issues/27272
  https://github.com/Ivy-Apps/kategory/issues/373
-}
within :: Int -> Spec -> Spec
within seconds spec = do
    runIO useUtf8
    around_ (timeout (seconds * 1000000) >=> maybe timedOut pure) spec
  where
    timedOut =
        expectationFailure $
            "timed out after "
                <> show seconds
                <> "s: too slow, an endless loop, or GHC bug #27272 (issue 373)"
