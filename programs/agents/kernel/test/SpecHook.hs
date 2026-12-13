-- | Wraps every spec item of the suite: hspec-discover applies 'hook' to all.
module SpecHook (hook) where

import Test.Hspec (Spec, parallel)
import TestHook qualified

{- | Unit items run in parallel: each has its own temp dir and database and
shares no global state. The e2e suite keeps the serial hook, since its items
spawn many processes and are timeout-sensitive under load (#787).
-}
hook :: Spec -> Spec
hook = parallel . TestHook.hook
