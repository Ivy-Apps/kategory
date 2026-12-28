-- | Files on the real disk: the package's, for specs that check the tree, and a path's mode.
module Shared.Testlib.Files (packageFiles, modeOf) where

import System.Directory (doesDirectoryExist, listDirectory)
import System.Posix.Files (
    accessModes,
    fileMode,
    getFileStatus,
    intersectFileModes,
 )
import System.Posix.Types (FileMode)

-- | Every file under a directory of the package; the suite runs from the package root.
packageFiles :: FilePath -> IO [FilePath]
packageFiles dir = do
    entries <- map ((dir <> "/") <>) <$> listDirectory dir
    concat <$> traverse below entries
  where
    below entry =
        doesDirectoryExist entry >>= \case
            True -> packageFiles entry
            False -> pure [entry]

-- | Who may read, write and enter the path, as @chmod@ takes it: 0o700 is its owner alone.
modeOf :: FilePath -> IO FileMode
modeOf path = intersectFileModes accessModes . fileMode <$> getFileStatus path
