{- | The hook every suite applies to all its items: UTF-8 for the whole
process, then a time limit on each item.
-}
module TestHook (hook, unitHook) where

import Control.Monad ((>=>))
import Effects.Console (useUtf8)
import System.Timeout (timeout)
import Test.Hspec (Spec, around_, expectationFailure, parallel, runIO)

{- | Unit items run in parallel: each has its own temp dir and database and
shares no global state. The e2e suite keeps the serial 'hook', since its items
spawn many processes and are timeout-sensitive under load (#787).
-}
unitHook :: Spec -> Spec
unitHook = parallel . hook

{- | UTF-8 before any spec runs: a runner may have no locale, and the C one is
ASCII, yet the specs read and write UTF-8 files and speak it to the binaries.

No item may run past 'limitSeconds': a fold or property that never leaves
a loop fails here instead of hanging the suite. An e2e item's time scales with
the CPU share it gets: the 10x round item spawns hundreds of processes and
takes ~14s on an idle machine. A loaded CI runner pushed two items past a
60s limit (#787), so the limit is far above any item, and still catches a hang.
-}
hook :: Spec -> Spec
hook spec = do
    runIO useUtf8
    around_
        ( timeout (limitSeconds * 1000000)
            >=> maybe
                ( expectationFailure
                    ( "timed out after "
                        <> show limitSeconds
                        <> "s: a fold or property never ends"
                    )
                )
                pure
        )
        spec

limitSeconds :: Int
limitSeconds = 300
