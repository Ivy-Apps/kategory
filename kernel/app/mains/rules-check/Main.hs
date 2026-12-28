-- | The @rules-check@ command: whether a Deslop rule set still sees what it forbids.
module Main (main) where

import App.RulesCheck.Shell (runRulesCheck)

main :: IO ()
main = runRulesCheck
