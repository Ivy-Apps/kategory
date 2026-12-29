{- | The unit suite. CI's @haskell-agent-context-tests@ runs it, and the quick
runners' GHCi session evaluates its 'spec', so it exports that too.
-}
module Main (main, spec) where

import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Specs qualified
import Test.Hspec (Spec, hspec, parallel, runIO)

main :: IO ()
main = hspec spec

-- | UTF-8 first: a red example prints texts, and a runner may have no locale.
spec :: Spec
spec = do
    runIO (setLocaleEncoding utf8)
    parallel Specs.spec
