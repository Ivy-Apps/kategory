-- | The @upgrader-detect@ command: a repository against the standard.
module Main (main) where

import Upgrader.Shell (runDetect)

main :: IO ()
main = runDetect
