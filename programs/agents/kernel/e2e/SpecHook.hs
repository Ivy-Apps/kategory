-- | Wraps every spec item of the suite: hspec-discover applies 'hook' to all.
module SpecHook (hook) where

import TestHook (hook)
