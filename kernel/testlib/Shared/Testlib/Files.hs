-- | The package's files, for specs that check the tree; the suite runs from the package root.
module Shared.Testlib.Files (packageFiles) where

import System.Directory (doesDirectoryExist, listDirectory)

-- | Every file under a directory of the package.
packageFiles :: FilePath -> IO [FilePath]
packageFiles dir = do
    entries <- map ((dir <> "/") <>) <$> listDirectory dir
    concat <$> traverse below entries
  where
    below entry =
        doesDirectoryExist entry >>= \case
            True -> packageFiles entry
            False -> pure [entry]
