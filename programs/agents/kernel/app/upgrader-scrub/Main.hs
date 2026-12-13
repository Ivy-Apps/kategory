-- | The @upgrader-scrub@ command: a body redacted for a public issue.
module Main (main) where

import Upgrader.Shell (runScrub)

main :: IO ()
main = runScrub
