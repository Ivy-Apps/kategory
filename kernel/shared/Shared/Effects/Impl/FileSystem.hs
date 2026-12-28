-- | The disk, and the children started in the directory 'inDirectory' scopes.
module Shared.Effects.Impl.FileSystem (
    procHere,
    keepDescriptors,
    createPrivateDirectory,
    runFileSystemIO,
) where

import Control.Exception (bracket, bracketOnError, catch, catchJust, throwIO)
import Control.Monad (guard, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text.IO qualified as Text
import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret, localSeqUnlift, reinterpret, send)
import Effectful.Reader.Static (ask, local, runReader)
import Foreign.C.Error (Errno (Errno), eBADF)
import GHC.IO.Exception (IOException (ioe_errno))
import Shared.Effects.FileSystem (
    RoFileSystem (..),
    WorkDir (..),
    WrFileSystem (..),
 )
import Shared.Stored.Artifact (Contents (..), absPath, absPathText)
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
import System.Posix.Directory qualified as Posix
import System.Posix.Files (createLink, ownerModes)
import System.Posix.IO (FdOption (CloseOnExec), setFdOption)
import System.Process (CreateProcess (cwd), proc)
import Text.Read (readMaybe)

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
    CreatePrivateDirectory path -> createPrivateDirectory (here path)

{- | The directory and its missing parents, each created for the user only: the
mode is @mkdir@'s own, so no one can enter before it is set. Those already
there keep theirs, also one another process created first.
-}
createPrivateDirectory :: FilePath -> IO ()
createPrivateDirectory dir = do
    found <- doesDirectoryExist dir
    unless found $ do
        createPrivateDirectory (takeDirectory dir)
        Posix.createDirectory dir ownerModes `catch` \e -> do
            created <- doesDirectoryExist dir
            unless (isAlreadyExistsError e && created) (throwIO e)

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
