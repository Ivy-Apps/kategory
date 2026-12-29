{- | Files and directories other than the log, which "App.Effects.Log" owns: the
step table, the notes dir, the hooks' bindings and the
directory a hook runs in.
Split read from write, so that code which only reads cannot change the disk.
The directory 'inDirectory' names is scoped to the effect, never the process:
relative paths resolve against it, and
'Shared.Effects.Impl.FileSystem.procHere' starts a child in it.
-}
module Shared.Effects.FileSystem (
    RoFileSystem (..),
    WrFileSystem (..),
    WorkDir (..),
    readBytes,
    readText,
    absolute,
    resolved,
    readContents,
    exists,
    listDirectory,
    inDirectory,
    writeText,
    writeTextAtomic,
    writeNew,
    removeFile,
    createDirectory,
    createPrivateDirectory,
) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)
import Shared.Artifact (Contents (..))
import Shared.Stored.Artifact (AbsPath)

data RoFileSystem :: Effect where
    ReadBytes :: FilePath -> RoFileSystem m ByteString
    ReadText :: FilePath -> RoFileSystem m (Maybe Text)
    Absolute :: FilePath -> RoFileSystem m AbsPath
    Resolved :: FilePath -> RoFileSystem m AbsPath
    ReadContents :: AbsPath -> RoFileSystem m Contents
    Exists :: FilePath -> RoFileSystem m Bool
    ListDirectory :: FilePath -> RoFileSystem m [FilePath]
    InDirectory :: FilePath -> m a -> RoFileSystem m a
    WorkingDir :: RoFileSystem m WorkDir

-- | The directory relative paths resolve against and children start in.
data WorkDir
    = -- | No 'inDirectory' around: the process's own directory.
      ProcessDir
    | -- | The innermost 'inDirectory''s, as it named it, resolved against the one outside.
      Scoped FilePath

data WrFileSystem :: Effect where
    WriteText :: FilePath -> Text -> WrFileSystem m ()
    WriteTextAtomic :: FilePath -> Text -> WrFileSystem m ()
    WriteNew :: FilePath -> ByteString -> WrFileSystem m Bool
    RemoveFile :: FilePath -> WrFileSystem m ()
    CreateDirectory :: FilePath -> WrFileSystem m ()
    CreatePrivateDirectory :: FilePath -> WrFileSystem m ()

type instance DispatchOf RoFileSystem = Dynamic
type instance DispatchOf WrFileSystem = Dynamic

-- | A file's bytes; a missing file throws.
readBytes :: (RoFileSystem :> es) => FilePath -> Eff es ByteString
readBytes = send . ReadBytes

-- | A file's text in the locale's encoding, 'Nothing' when it does not exist.
readText :: (RoFileSystem :> es) => FilePath -> Eff es (Maybe Text)
readText = send . ReadText

{- | The path against the scoped directory, normalised: symlinks kept, as
the path the user named is the one registered.
-}
absolute :: (RoFileSystem :> es) => FilePath -> Eff es AbsPath
absolute = send . Absolute

{- | The path as 'absolute' gives it, but with each symlink in the part that
exists resolved, as git names a worktree's top.
-}
resolved :: (RoFileSystem :> es) => FilePath -> Eff es AbsPath
resolved = send . Resolved

{- | The file's bytes, read once, or 'Unreadable' when it does not exist or
may not be read. Any other failure throws.
-}
readContents :: (RoFileSystem :> es) => AbsPath -> Eff es Contents
readContents = send . ReadContents

-- | Whether a file or directory is at the path.
exists :: (RoFileSystem :> es) => FilePath -> Eff es Bool
exists = send . Exists

-- | The names in a directory, none when it does not exist.
listDirectory :: (RoFileSystem :> es) => FilePath -> Eff es [FilePath]
listDirectory = send . ListDirectory

{- | Run the action with this as its directory, which relative paths and
'Shared.Effects.Impl.FileSystem.procHere' read; a missing directory throws a does-not-exist 'IOError'. The
process's own directory never changes, so threads each keep their own.
-}
inDirectory :: (RoFileSystem :> es) => FilePath -> Eff es a -> Eff es a
inDirectory dir = send . InDirectory dir

-- | Replace a file's text, in the locale's encoding.
writeText :: (WrFileSystem :> es) => FilePath -> Text -> Eff es ()
writeText path = send . WriteText path

{- | Replace a file's text as 'writeText' does, but whole or not at all: a
reader running at the same time sees the old text or the new, never part.
-}
writeTextAtomic :: (WrFileSystem :> es) => FilePath -> Text -> Eff es ()
writeTextAtomic path = send . WriteTextAtomic path

{- | A new file holding these bytes, whole, or 'False' with nothing written
when the path holds a file already: never overwritten, even by a writer at
the same time, as the file appears by a hard link, which refuses an
existing path.
-}
writeNew :: (WrFileSystem :> es) => FilePath -> ByteString -> Eff es Bool
writeNew path = send . WriteNew path

-- | Remove a file; one already absent is no failure.
removeFile :: (WrFileSystem :> es) => FilePath -> Eff es ()
removeFile = send . RemoveFile

-- | The directory and its parents, those missing.
createDirectory :: (WrFileSystem :> es) => FilePath -> Eff es ()
createDirectory = send . CreateDirectory

{- | 'createDirectory' for the user only: those it creates are mode 0700, and
those already there keep theirs.
-}
createPrivateDirectory :: (WrFileSystem :> es) => FilePath -> Eff es ()
createPrivateDirectory = send . CreatePrivateDirectory
