-- | The built @harness-eval@ (@$HARNESS_EVAL_BIN@), for the specs that run it.
module App.E2E.Testlib.HarnessEval (HarnessEval, findHarnessEval) where

import System.Environment (getEnv)
import System.Exit (ExitCode)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

-- | Run in this directory with these arguments: its exit code, stdout and stderr.
type HarnessEval = FilePath -> [String] -> IO (ExitCode, String, String)

-- | It runs in a locale of ASCII, as in a sandbox: the files are UTF-8 all the same.
findHarnessEval :: IO HarnessEval
findHarnessEval = do
    bin <- getEnv "HARNESS_EVAL_BIN"
    pure $ \root args ->
        readCreateProcessWithExitCode
            (proc bin args) {cwd = Just root, env = Just [("LC_ALL", "C")]}
            ""
