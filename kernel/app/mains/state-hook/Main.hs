-- | The @state-hook@ command: the kernel's hooks over argv and one event on stdin.
module Main (main) where

import App.Shell qualified as Shell
import App.Shell.Program qualified as Program

main :: IO ()
main = Program.runArgvIO Shell.hook
