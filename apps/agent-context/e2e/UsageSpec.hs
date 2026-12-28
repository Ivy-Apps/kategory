-- | The built @agent-context@ called wrongly.
module UsageSpec (spec) where

import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Testlib (agentContext)

spec :: Spec
spec = describe "agent-context" $
    it "exits 2 on a usage error, printing nothing on stdout" $ do
        results <-
            traverse agentContext [[], ["nope"], ["--nope"], ["split", "manifest.json"]]
        [(code, out) | (code, out, _) <- results]
            `shouldBe` replicate 4 (ExitFailure 2, "")
