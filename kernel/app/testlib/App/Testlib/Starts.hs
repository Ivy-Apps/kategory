-- | What a @chief start@ over the doubles prints and places.
module App.Testlib.Starts (made, printed) where

import App.Testlib.World (Ran (..), World (..))
import Data.Aeson (
    FromJSON,
    Key,
    decodeStrict,
    withObject,
    (.:),
 )
import Data.Aeson.Types (parseMaybe)
import Data.IORef (IORef, readIORef)
import Shared.Testlib.Doubles.Git (Checkouts)

-- | The worktrees git has, and what they are on, locked by, and the branches.
made :: IORef World -> IO ([FilePath], Checkouts)
made world = (\w -> (w.others, w.checkouts)) <$> readIORef world

-- | One key of the JSON a start printed.
printed :: (FromJSON a) => Key -> Ran -> Maybe a
printed key ran = decodeStrict ran.stdout >>= parseMaybe (withObject "start" (.: key))
