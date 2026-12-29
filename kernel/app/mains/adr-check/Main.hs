-- | The @adr-check@ command: a tree's ADR references and ADRs, checked.
module Main (main) where

import App.Upgrader.Shell (runAdrCheck)

main :: IO ()
main = runAdrCheck
