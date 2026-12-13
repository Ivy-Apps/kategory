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
import Data.Maybe (fromMaybe, mapMaybe)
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

{- | The tree of DIR's whole work tree, so a DIR below its root reports the
same as the root: @ls-files@ lists only the paths under DIR, relative to it.
-}
readTree :: FilePath -> IO (Either Text Tree)
readTree dir =
    workTreeRoot dir >>= \case
        Left failure -> pure (Left failure)
        Right root ->
            trackedFiles root
                >>= traverse (\paths -> treeFrom paths <$> readWanted root paths)

-- | @git -C DIR rev-parse --show-toplevel@, its one line without the newline.
workTreeRoot :: FilePath -> IO (Either Text FilePath)
workTreeRoot dir =
    git dir ["rev-parse", "--show-toplevel"]
        >>= traverse (\out -> decodePath (fromMaybe out (ByteString.stripSuffix "\n" out)))

{- | @git -C ROOT ls-files -z@: NUL-separated, so git quotes no path, each
decoded as the file system's encoding decodes a path.
-}
trackedFiles :: FilePath -> IO (Either Text [RepoPath])
trackedFiles root =
    git root ["ls-files", "-z"]
        >>= traverse (fmap (mapMaybe repoPath) . traverse decodePath . ByteString.split 0)

-- | @git -C DIR ARGS@: its stdout, or one line of ours when it fails.
git :: FilePath -> [String] -> IO (Either Text ByteString)
git dir args = do
    (outRead, outWrite) <- createPipe
    (errRead, errWrite) <- createPipe
    (_, _, _, process) <-
        createProcess
            (proc "git" ("-C" : dir : args))
                { std_out = UseHandle outWrite
                , std_err = UseHandle errWrite
                }
    -- One pipe after the other: git writes to stderr only when it fails,
    -- and then before any output.
    out <- ByteString.hGetContents outRead
    err <- ByteString.hGetContents errRead
    waitForProcess process >>= \case
        ExitSuccess -> pure (Right out)
        ExitFailure code -> pure (Left (gitFailure dir args code err))

decodePath :: ByteString -> IO FilePath
decodePath bytes = do
    encoding <- getFileSystemEncoding
    ByteString.useAsCStringLen bytes (Foreign.peekCStringLen encoding)

-- | One line of our own: git's stderr can run to several.
gitFailure :: FilePath -> [String] -> Int -> ByteString -> Text
gitFailure dir args code err =
    "upgrader-detect: git "
        <> Text.pack (unwords (take 1 args))
        <> " failed in "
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
