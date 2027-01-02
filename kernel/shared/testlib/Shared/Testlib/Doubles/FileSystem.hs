{- | A disk in memory: files, the directories that hold them, and the current
directory relative paths resolve against. It fails as the real one does: a
missing file or directory, or one where the other must be, throws
'IOException'. The disk is a 'State' the
caller runs, so "App.Testlib.Doubles.Log" keeps its logs on the same disk.
-}
module Shared.Testlib.Doubles.FileSystem (
    Disk (..),
    runFileSystemInMemory,
    absolute,
    existingDirectory,
    ancestors,
) where

import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret, localSeqUnlift)
import Effectful.Exception (finally, throwIO)
import Effectful.State.Static.Local (State, gets, modify)
import Shared.Artifact (Contents (..))
import Shared.Effects.FileSystem (
    RoFileSystem (..),
    WorkDir (..),
    WrFileSystem (..),
 )
import Shared.Stored.Artifact (absPath, absPathText)
import System.FilePath (
    dropTrailingPathSeparator,
    normalise,
    splitDirectories,
    takeDirectory,
    (</>),
 )
import System.IO.Error (
    IOErrorType,
    doesNotExistErrorType,
    mkIOError,
    userErrorType,
 )

-- | Paths in it are absolute and normalised.
data Disk = Disk {files :: Map FilePath ByteString, dirs :: Set FilePath, cwd :: FilePath}

runFileSystemInMemory ::
    (State Disk :> es) => Eff (WrFileSystem : RoFileSystem : es) a -> Eff es a
runFileSystemInMemory = runRoFileSystemInMemory . runWrFileSystemInMemory

runRoFileSystemInMemory ::
    (State Disk :> es) => Eff (RoFileSystem : es) a -> Eff es a
runRoFileSystemInMemory = interpret $ \env -> \case
    ReadBytes path -> absolute path >>= readFile'
    Absolute path -> absolutePath "makeAbsolute" path
    -- The disk holds no symlinks: a path resolves to itself.
    Resolved path -> absolutePath "canonicalizePath" path
    -- Only absence fails a read here: the double keeps no file modes.
    ReadContents path -> do
        let file = absPathText path
        refuseNonFile file
        maybe Unreadable Readable <$> gets @Disk (Map.lookup file . (.files))
    ReadText path -> do
        file <- absolute path
        gets @Disk (Map.lookup file . (.files)) >>= traverse (decoded file)
    Exists path -> absolute path >>= gets @Disk . present
    -- A file's directories hold it, made or not, as one written outside the shell's makes them.
    ListDirectory path -> do
        dir <- absolute path
        refuseFileIn (ancestors dir)
        gets @Disk (Set.toList . Set.fromList . mapMaybe (nextBelow dir) . entries)
    InDirectory path act -> do
        dir <- absolute path
        gets @Disk (Set.member dir . (.dirs)) >>= \case
            False -> failure doesNotExistErrorType "inDirectory" dir
            True -> do
                before <- gets @Disk (.cwd)
                modify @Disk (\d -> d {cwd = dir})
                localSeqUnlift env (\unlift -> unlift act)
                    `finally` modify @Disk (\d -> d {cwd = before})
    WorkingDir -> gets @Disk (Scoped . (.cwd))
  where
    absolutePath call path =
        absolute path >>= maybe (failure userErrorType call path) pure . absPath
    readFile' file =
        gets @Disk (Map.lookup file . (.files))
            >>= maybe (failure doesNotExistErrorType "openFile" file) pure
    decoded file =
        either (const (failure userErrorType "invalid byte sequence" file)) pure
            . decodeUtf8'

-- | Every file and made directory.
entries :: Disk -> [FilePath]
entries disk = Map.keys disk.files <> Set.toList disk.dirs

-- | Whether a file or directory is at the path.
present :: FilePath -> Disk -> Bool
present path =
    -- A file is its own first ancestor; its directories hold it, made or not.
    any (elem path . ancestors) . entries

-- | The name right below a directory on the way to a path; none for a path not under it.
nextBelow :: FilePath -> FilePath -> Maybe FilePath
nextBelow dir path =
    listToMaybe =<< stripPrefix (splitDirectories dir) (splitDirectories path)

runWrFileSystemInMemory ::
    (State Disk :> es) => Eff (WrFileSystem : es) a -> Eff es a
runWrFileSystemInMemory = interpret $ \_ -> \case
    WriteText path text -> written path text
    -- One call is one step here: no reader runs between, so whole is all it can be.
    WriteTextAtomic path text -> written path text
    WriteNew path bytes -> do
        file <- absolute path
        existingDirectory file
        gets @Disk (present file) >>= \case
            True -> pure False
            False -> True <$ modify @Disk (\d -> d {files = Map.insert file bytes d.files})
    RemoveFile path -> do
        file <- absolute path
        refuseNonFile file
        modify @Disk (\d -> d {files = Map.delete file d.files})
    CreateDirectory path -> made path
    -- The double keeps no file modes.
    CreatePrivateDirectory path -> made path
  where
    made path = do
        dir <- absolute path
        refuseFileIn (ancestors dir)
        modify @Disk (\d -> d {dirs = d.dirs <> Set.fromList (ancestors dir)})
    written path text = do
        file <- absolute path
        existingDirectory file
        refuseNonFile file
        modify @Disk (\d -> d {files = Map.insert file (encodeUtf8 text) d.files})

-- | The path against the current directory: @.@ is the directory itself, as @/work/.@ is @/work@.
absolute :: (State Disk :> es) => FilePath -> Eff es FilePath
absolute path = gets @Disk (\d -> dropTrailingPathSeparator (normalise (d.cwd </> path)))

-- | Throws, as opening the file would, unless the file's directory exists.
existingDirectory :: (State Disk :> es) => FilePath -> Eff es ()
existingDirectory file =
    gets @Disk (Set.member (takeDirectory file) . (.dirs)) >>= \case
        True -> pure ()
        False -> failure doesNotExistErrorType "openFile" file

-- | Throws when the path can name no file: a directory is there, or a file is above it.
refuseNonFile :: (State Disk :> es) => FilePath -> Eff es ()
refuseNonFile path = do
    refuseFileIn (drop 1 (ancestors path))
    gets @Disk (\d -> present path d && Map.notMember path d.files) >>= \case
        True -> failure userErrorType "is a directory" path
        False -> pure ()

-- | Throws when a file is at one of these paths, each of which must be a directory or absent.
refuseFileIn :: (State Disk :> es) => [FilePath] -> Eff es ()
refuseFileIn paths =
    gets @Disk (\d -> filter (`Map.member` d.files) paths)
        >>= traverse_ (failure userErrorType "is not a directory")

failure :: IOErrorType -> String -> FilePath -> Eff es a
failure kind what file = throwIO (mkIOError kind what Nothing (Just file))

-- | The directory and each above it, up to the root.
ancestors :: FilePath -> [FilePath]
ancestors dir = case takeDirectory dir of
    parent | parent == dir -> [dir]
    parent -> dir : ancestors parent
