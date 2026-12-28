{- | Files and directories other than the log, which "App.Store.Log" owns: the
step table, the notes dir, the hooks' bindings and the
directory a hook runs in.
Split read from write, so that code which only reads cannot change the disk.
The directory 'inDirectory' names is scoped to the effect, never the process:
relative paths resolve against it, and 'procHere' starts a child in it.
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
    procHere,
    keepDescriptors,
    writeText,
    writeTextAtomic,
    writeNew,
    removeFile,
    createDirectory,
    runFileSystemIO,
) where

import Control.Exception (bracket, bracketOnError, catchJust)
import Control.Monad (guard, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text.IO qualified as Text
import Effectful (
    Dispatch (Dynamic),
    DispatchOf,
    Eff,
    Effect,
    IOE,
    liftIO,
    (:>),
 )
import Effectful.Dispatch.Dynamic (interpret, localSeqUnlift, reinterpret, send)
import Effectful.Reader.Static (ask, local, runReader)
import Foreign.C.Error (Errno (Errno), eBADF)
import GHC.IO.Exception (IOException (ioe_errno))
import Shared.Stored.Artifact (AbsPath, Contents (..), absPath, absPathText)
import System.Directory (
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    renameFile,
 )
import System.Directory qualified as Directory
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose, openBinaryTempFile, openTempFile)
import System.IO.Error (
    doesNotExistErrorType,
    isAlreadyExistsError,
    isDoesNotExistError,
    isPermissionError,
    mkIOError,
 )
import System.Posix.Files (createLink)
import System.Posix.IO (FdOption (CloseOnExec), setFdOption)
import System.Process (CreateProcess (cwd), proc)
import Text.Read (readMaybe)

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
'procHere' read; a missing directory throws a does-not-exist 'IOError'. The
process's own directory never changes, so threads each keep their own.
-}
inDirectory :: (RoFileSystem :> es) => FilePath -> Eff es a -> Eff es a
inDirectory dir = send . InDirectory dir

-- | A child process of this program and arguments, started in the scoped directory.
procHere :: (RoFileSystem :> es) => FilePath -> [String] -> Eff es CreateProcess
procHere program args =
    send WorkingDir >>= \case
        ProcessDir -> pure (proc program args)
        Scoped dir -> pure (proc program args) {cwd = Just dir}

{- | Keep each descriptor this process was started with from the children it starts:
@chief watch@ holds a lock by one, which a child that outlives it would keep.
Once, at the start: 'close_fds' tries each number up to the limit, 50 ms a child.
-}
keepDescriptors :: IO ()
keepDescriptors =
    orIfAbsent [] (Directory.listDirectory "/dev/fd")
        >>= traverse_ keep . filter (> 2) . mapMaybe readMaybe
  where
    -- One closed since the listing, as the listing's own always is, reaches no child.
    keep fd =
        catchJust
            (\e -> guard (fmap Errno (ioe_errno e) == Just eBADF))
            (setFdOption fd CloseOnExec True)
            pure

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

runFileSystemIO ::
    (IOE :> es) => Eff (WrFileSystem : RoFileSystem : es) a -> Eff es a
runFileSystemIO = runRoFileSystemIO . runWrFileSystemIO

runRoFileSystemIO :: (IOE :> es) => Eff (RoFileSystem : es) a -> Eff es a
runRoFileSystemIO = reinterpret (runReader ProcessDir) $ \env -> \case
    ReadBytes path -> here path >>= liftIO . BS.readFile
    ReadText path -> here path >>= liftIO . textIfFile
    -- Both normalise: a path they give is one absPath takes.
    Absolute path -> absolutePath Directory.makeAbsolute path
    Resolved path -> absolutePath Directory.canonicalizePath path
    ReadContents path ->
        liftIO $
            catchJust
                (\e -> guard (isDoesNotExistError e || isPermissionError e))
                (Readable <$> BS.readFile (absPathText path))
                (const (pure Unreadable))
    Exists path -> here path >>= liftIO . Directory.doesPathExist
    ListDirectory path ->
        here path >>= liftIO . orIfAbsent [] . Directory.listDirectory
    -- Checked here, as chdir would: a child started in a missing directory fails less plainly.
    InDirectory path act -> do
        dir <- here path
        found <- liftIO (doesDirectoryExist dir)
        unless found $
            liftIO
                (ioError (mkIOError doesNotExistErrorType "inDirectory" Nothing (Just dir)))
        localSeqUnlift env $ \unlift -> local (const (Scoped dir)) (unlift act)
    WorkingDir -> ask
  where
    here path = (`resolve` path) <$> ask
    absolutePath made path =
        here path >>= \file ->
            liftIO $
                made file
                    >>= maybe (ioError (userError ("not absolute: " <> file))) pure . absPath

-- | The file's text in the locale's encoding, 'Nothing' when no file is there.
textIfFile :: FilePath -> IO (Maybe Text)
textIfFile file =
    doesFileExist file >>= \case
        False -> pure Nothing
        True -> Just <$> Text.readFile file

{- | The path against the scoped directory. @..@ is kept, never collapsed: the
system resolves it through symlinks, as it would after a chdir.
-}
resolve :: WorkDir -> FilePath -> FilePath
resolve = \case
    ProcessDir -> id
    Scoped dir -> (dir </>)

runWrFileSystemIO ::
    (IOE :> es, RoFileSystem :> es) => Eff (WrFileSystem : es) a -> Eff es a
runWrFileSystemIO = interpret $ \_ op -> do
    workDir <- send WorkingDir
    liftIO (written (resolve workDir) op)

-- | The write, with each path it names resolved by the first argument.
written :: (FilePath -> FilePath) -> WrFileSystem m a -> IO a
written here = \case
    WriteText path text -> Text.writeFile (here path) text
    WriteTextAtomic path text -> replaceWhole (here path) text
    WriteNew path bytes -> linkNew (here path) bytes
    RemoveFile path -> orIfAbsent () (Directory.removeFile (here path))
    CreateDirectory path -> createDirectoryIfMissing True (here path)

{- | Replace the file's text by a rename. The temp file is in the same
directory, so the rename stays on one file system.
-}
replaceWhole :: FilePath -> Text -> IO ()
replaceWhole file text =
    bracketOnError
        (openTempFile (takeDirectory file) (takeFileName file <> ".tmp"))
        (\(temp, handle) -> hClose handle >> Directory.removeFile temp)
        ( \(temp, handle) -> Text.hPutStr handle text >> hClose handle >> renameFile temp file
        )

-- | Link a new file holding these bytes; 'False' when the path holds one already.
linkNew :: FilePath -> ByteString -> IO Bool
linkNew file bytes =
    bracket
        (openBinaryTempFile (takeDirectory file) (takeFileName file <> ".tmp"))
        (\(temp, handle) -> hClose handle >> orIfAbsent () (Directory.removeFile temp))
        ( \(temp, handle) -> do
            BS.hPut handle bytes
            hClose handle
            catchJust
                (guard . isAlreadyExistsError)
                (True <$ createLink temp file)
                (const (pure False))
        )

-- | The action's result, or this when the path it names does not exist.
orIfAbsent :: a -> IO a -> IO a
orIfAbsent absent act = catchJust (guard . isDoesNotExistError) act (const (pure absent))
