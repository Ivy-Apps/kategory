-- | The built @agent-context@ called wrongly.
module UsageSpec (spec) where

import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.Process (proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "agent-context" $ do
    bin <- runIO (getEnv "AGENT_CONTEXT_BIN")
    let agentContext args = readCreateProcessWithExitCode (proc bin args) ""

    it "exits 2 on a usage error, printing nothing on stdout" $ do
        results <- traverse agentContext [[], ["nope"], ["--nope"]]
        [(code, out) | (code, out, _) <- results]
            `shouldBe` replicate 3 (ExitFailure 2, "")
