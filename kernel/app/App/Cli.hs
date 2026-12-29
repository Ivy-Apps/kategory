-- | What the commands that read a repository share: their streams, exits and processes.
module App.Cli (setUtf8, exitWithLine, exitNumber, readProcessBytes, decodePath) where

import Control.Concurrent (forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (SomeException, bracket, throwIO, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text.IO qualified as TextIO
import GHC.Foreign qualified as Foreign
import GHC.IO.Encoding (
    getFileSystemEncoding,
    setFileSystemEncoding,
    setLocaleEncoding,
 )
import System.Exit (ExitCode (..), exitWith)
import System.IO (hClose, hSetEncoding, stderr, stdout, utf8)
import System.IO qualified as IO
import System.Process (
    CreateProcess (..),
    StdStream (..),
    createPipe,
    createProcess,
    waitForProcess,
 )

setUtf8 :: IO ()
setUtf8 = do
    setLocaleEncoding utf8
    -- ROUNDTRIP keeps a path's bytes that are not UTF-8 (PEP 383), as in the
    -- kernel's runArgvIO.
    setFileSystemEncoding =<< IO.mkTextEncoding "UTF-8//ROUNDTRIP"
    traverse_ (`hSetEncoding` utf8) [stdout, stderr]

exitWithLine :: Int -> Text -> IO a
exitWithLine code line = TextIO.hPutStrLn stderr line >> exitWith (ExitFailure code)

exitNumber :: ExitCode -> Int
exitNumber = \case
    ExitSuccess -> 0
    ExitFailure code -> code

{- | Runs the process with INPUT on its stdin, and returns its exit code,
stdout and stderr. Writer and stderr reader run beside the stdout reader, so
no full pipe stalls the process; both are awaited and their failures
rethrown, and killed when this fails first.
-}
readProcessBytes ::
    CreateProcess -> ByteString -> IO (ExitCode, ByteString, ByteString)
readProcessBytes process input = do
    (inRead, inWrite) <- createPipe
    (outRead, outWrite) <- createPipe
    (errRead, errWrite) <- createPipe
    (_, _, _, handle) <-
        createProcess
            process
                { std_in = UseHandle inRead
                , std_out = UseHandle outWrite
                , std_err = UseHandle errWrite
                , -- Else the child holds its stdin's write end too, and
                  -- never reads to its end.
                  close_fds = True
                }
    beside (ByteString.hPut inWrite input >> hClose inWrite) $ \awaitWritten ->
        beside (ByteString.hGetContents errRead) $ \awaitErr -> do
            out <- ByteString.hGetContents outRead
            awaitWritten
            errBytes <- awaitErr
            exit <- waitForProcess handle
            pure (exit, out, errBytes)

{- | Runs ACTION on a thread of its own while USE runs, which gets the wait
for ACTION's result, its failure rethrown. The thread never outlives USE.
-}
beside :: IO a -> (IO a -> IO b) -> IO b
beside action use =
    bracket
        ( do
            result <- newEmptyMVar
            thread <-
                forkIOWithUnmask
                    (\unmask -> try @SomeException (unmask action) >>= putMVar result)
            pure (thread, result)
        )
        (killThread . fst)
        (\(_, result) -> use (either throwIO pure =<< readMVar result))

-- | A path git printed, decoded as the file system's encoding decodes one.
decodePath :: ByteString -> IO FilePath
decodePath bytes = do
    encoding <- getFileSystemEncoding
    ByteString.useAsCStringLen bytes (Foreign.peekCStringLen encoding)
