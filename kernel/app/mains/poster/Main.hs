-- | The @poster@ command: posts a review's post plan on a pull request, paced and once.
module Main (main) where

import App.Shell.Poster (poster)
import App.Shell.Program qualified as Program

main :: IO ()
main = Program.runArgvIO poster
