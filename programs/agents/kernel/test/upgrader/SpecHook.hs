{- | Wraps every spec item of the suite: hspec-discover applies 'hook' to all.
The twin of test/SpecHook.hs: the suites share no test module.
-}
module SpecHook (hook) where

import Control.Monad ((>=>))
import System.Timeout (timeout)
import Test.Hspec (Spec, around_, expectationFailure)

-- | No item may run past 'limitSeconds': a hang fails instead of stalling.
hook :: Spec -> Spec
hook =
    around_
        ( timeout (limitSeconds * 1000000)
            >=> maybe
                (expectationFailure ("timed out after " <> show limitSeconds <> "s"))
                pure
        )

limitSeconds :: Int
limitSeconds = 300
