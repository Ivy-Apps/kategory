-- | One process at a time, by a lock on a file.
module Shared.Effects.Impl.Lock (withLock, ownFile) where

import Control.Exception (bracket)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hTryLock)
import System.IO (hClose)
import System.Posix.Files (ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO (
    OpenFileFlags (..),
    OpenMode (ReadWrite),
    defaultFileFlags,
    fdToHandle,
    openFd,
 )

{- | Runs the rest with the lock, or with False when another process has it. The
system releases it when this process ends, however it does.
-}
withLock :: FilePath -> (Bool -> IO a) -> IO a
withLock path act =
    bracket (fdToHandle =<< openFd path ReadWrite ownFile) hClose $ \file ->
        act =<< hTryLock file ExclusiveLock

-- | Closed in each child: one that outlives us would keep the lock.
ownFile :: OpenFileFlags
ownFile =
    defaultFileFlags
        { creat = Just (unionFileModes ownerReadMode ownerWriteMode)
        , cloexec = True
        }
