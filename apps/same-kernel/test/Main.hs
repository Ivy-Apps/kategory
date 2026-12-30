{- | The unit suite. CI's @haskell-same-kernel-tests@ runs it, and the quick
runners' GHCi session evaluates its 'spec', so it exports that too.
-}
module Main (main, spec) where

import Specs (spec)
import Test.Hspec (hspec)

main :: IO ()
main = hspec spec
