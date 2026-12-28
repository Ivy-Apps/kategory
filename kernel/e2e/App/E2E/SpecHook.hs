-- | Wraps every spec item of the suite: hspec-discover applies 'hook' to all.
module App.E2E.SpecHook (hook) where

import Shared.Testlib.TestHook (hook)
