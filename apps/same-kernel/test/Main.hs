{- | The unit suite. CI's @haskell-same-kernel-tests@ runs it, and the quick
runners' GHCi session evaluates its 'spec', so it exports that too.
-}
module Main (main, spec) where

import Specs qualified
import Test.Hspec (Spec, hspec, parallel)

main :: IO ()
main = hspec spec

spec :: Spec
spec = parallel Specs.spec
