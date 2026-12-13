{- | The effects of @upgrader-detect [DIR]@: git's list of the tracked files,
the reads of the files a marker looks into, and the printed report. Exit 0
whatever the verdict; 1 with one line of our own when git fails.
-}
module Upgrader.Shell (runDetect) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (rights)
import Data.Foldable (traverse_)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.IO qualified as TextIO
import GHC.Foreign qualified as Foreign
import GHC.IO.Encoding (
    getFileSystemEncoding,
    setFileSystemEncoding,
    setLocaleEncoding,
 )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hSetEncoding, stderr, stdout, utf8)
import System.IO qualified as IO
import System.Process (
    CreateProcess (..),
    StdStream (..),
    createPipe,
    createProcess,
    proc,
    waitForProcess,
 )
import Upgrader.Detect (detect, render, wantsContent)
import Upgrader.Detect.Marker (RepoPath, Tree, repoPath, toFilePath, treeFrom)

runDetect :: IO ()
runDetect = do
    setLocaleEncoding utf8
    -- ROUNDTRIP keeps a path's bytes that are not UTF-8 (PEP 383), as in the
    -- kernel's runArgvIO.
    setFileSystemEncoding =<< IO.mkTextEncoding "UTF-8//ROUNDTRIP"
    traverse_ (`hSetEncoding` utf8) [stdout, stderr]
    getArgs >>= \case
        [] -> detectIn "."
        [dir] -> detectIn dir
        _ -> exitWithLine 2 "usage: upgrader-detect [DIR]"

detectIn :: FilePath -> IO ()
detectIn dir =
    readTree dir >>= \case
        Left failure -> exitWithLine 1 failure
        Right tree -> Lazy.putStr (render (detect tree))

exitWithLine :: Int -> Text -> IO ()
exitWithLine code line = TextIO.hPutStrLn stderr line >> exitWith (ExitFailure code)

readTree :: FilePath -> IO (Either Text Tree)
readTree dir =
    trackedFiles dir >>= \case
        Left failure -> pure (Left failure)
        Right paths -> Right . treeFrom paths <$> readWanted dir paths

{- | @git -C DIR ls-files -z@: NUL-separated, so git quotes no path, each
decoded as the file system's encoding decodes a path.
-}
trackedFiles :: FilePath -> IO (Either Text [RepoPath])
trackedFiles dir = do
    (outRead, outWrite) <- createPipe
    (errRead, errWrite) <- createPipe
    (_, _, _, git) <-
        createProcess
            (proc "git" ["-C", dir, "ls-files", "-z"])
                { std_out = UseHandle outWrite
                , std_err = UseHandle errWrite
                }
    -- One pipe after the other: git writes to stderr only when it fails,
    -- and then before any path.
    out <- ByteString.hGetContents outRead
    err <- ByteString.hGetContents errRead
    waitForProcess git >>= \case
        ExitSuccess -> Right . mapMaybe repoPath <$> traverse decodePath (ByteString.split 0 out)
        ExitFailure code -> pure (Left (gitFailure dir code err))

decodePath :: ByteString -> IO FilePath
decodePath bytes = do
    encoding <- getFileSystemEncoding
    ByteString.useAsCStringLen bytes (Foreign.peekCStringLen encoding)

-- | One line of our own: git's stderr can run to several.
gitFailure :: FilePath -> Int -> ByteString -> Text
gitFailure dir code err =
    "upgrader-detect: git ls-files failed in "
        <> Text.pack dir
        <> " (exit "
        <> Text.pack (show code)
        <> ")"
        <> case Text.lines (decodeUtf8Lenient err) of
            reason : _ -> ": " <> reason
            [] -> ""

{- | The files some marker looks into. One that cannot be read, such as a
tracked file deleted from the work tree, a dangling symlink or a submodule's
directory, is left unread: it has no content to match.
-}
readWanted :: FilePath -> [RepoPath] -> IO [(RepoPath, ByteString)]
readWanted dir paths =
    rights <$> traverse readOne (filter wantsContent paths)
  where
    readOne path =
        fmap (path,)
            <$> try @IOException (ByteString.readFile (dir </> toFilePath path))
