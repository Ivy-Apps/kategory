{- | A directory only the user may enter. Apart from
"Shared.Effects.Impl.FileSystem", so the store can create its own without
reaching the saved types that module names.
-}
module Shared.Effects.Impl.PrivateDirectory (createPrivateDirectory) where

import Control.Exception (catch, throwIO)
import Control.Monad (unless)
import System.Directory (doesDirectoryExist)
import System.FilePath (takeDirectory)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Directory (createDirectory)
import System.Posix.Files (ownerModes)

{- | The directory and its missing parents, each created for the user only: the
mode is @mkdir@'s own, so no one can enter before it is set. Those already
there keep theirs, also one another process created first.
-}
createPrivateDirectory :: FilePath -> IO ()
createPrivateDirectory dir = do
    found <- doesDirectoryExist dir
    unless found $ do
        createPrivateDirectory (takeDirectory dir)
        createDirectory dir ownerModes `catch` \e -> do
            created <- doesDirectoryExist dir
            unless (isAlreadyExistsError e && created) (throwIO e)
