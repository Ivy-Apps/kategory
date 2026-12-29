{- | The @same-kernel@ command. Exit codes, as @diff@'s: 0 same, 1 different,
2 no verdict.
-}
module Main (main) where

import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

-- | It compares nothing yet, which is no verdict.
main :: IO ()
main = do
    hPutStrLn stderr "same-kernel: no verdict: it has no cases yet"
    exitWith (ExitFailure 2)
