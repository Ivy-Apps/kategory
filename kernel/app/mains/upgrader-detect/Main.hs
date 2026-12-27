-- | The @upgrader-detect@ command: a repository against the standard.
module Main (main) where

import App.Upgrader.Shell (runDetect)

main :: IO ()
main = runDetect
