-- | The @state@ command: the kernel's shell over argv.
module Main (main) where

import App.Shell qualified as Shell
import App.Shell.Program qualified as Program

main :: IO ()
main = Program.runArgvIO Shell.main
