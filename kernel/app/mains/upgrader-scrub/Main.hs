-- | The @upgrader-scrub@ command: a body redacted for a public issue.
module Main (main) where

import App.Upgrader.Shell (runScrub)

main :: IO ()
main = runScrub
