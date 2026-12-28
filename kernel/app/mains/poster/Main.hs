-- | The @poster@ command: posts a review's post plan on a pull request, paced and once.
module Main (main) where

import App.Shell qualified as Shell

main :: IO ()
main = Shell.runArgvIO Shell.poster
