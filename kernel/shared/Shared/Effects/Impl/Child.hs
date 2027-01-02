-- | Programs run beside a terminal that is not theirs, and waits with a limit.
module Shared.Effects.Impl.Child (
    apart,
    runs,
    captured,
    numberOf,
    pollUntil,
    within,
) where

import Control.Concurrent.Async (concurrently)
import Control.Monad (unless, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Numeric.Natural (Natural)
import Shared.Effects.Impl.Clock (sleepIO)
import System.Exit (ExitCode (..))
import System.IO (IOMode (ReadWriteMode), openFile)
import System.Process (
    CreateProcess (..),
    StdStream (..),
    waitForProcess,
    withCreateProcess,
 )
import System.Timeout (timeout)

-- | It reads no key and draws nothing over the agent that has the terminal.
apart :: CreateProcess -> IO CreateProcess
apart process = do
    nothing <- openFile "/dev/null" ReadWriteMode
    pure
        process
            { std_in = UseHandle nothing
            , std_out = UseHandle nothing
            , std_err = UseHandle nothing
            }

runs :: CreateProcess -> IO ExitCode
runs process = withCreateProcess process $ \_ _ _ child -> waitForProcess child

-- | Its exit code, output and errors.
captured :: CreateProcess -> IO (ExitCode, ByteString, ByteString)
captured process = do
    quiet <- apart process
    withCreateProcess quiet {std_out = CreatePipe, std_err = CreatePipe} $ \_ out err child -> do
        (output, errors) <- concurrently (contents out) (contents err)
        code <- waitForProcess child
        pure (code, output, errors)
  where
    contents = foldMap ByteString.hGetContents

numberOf :: ExitCode -> Int
numberOf = \case
    ExitSuccess -> 0
    ExitFailure n -> n

-- | Looks every fifth of a second, until it holds or the time is over.
pollUntil :: Natural -> IO Bool -> IO ()
pollUntil seconds holds = void (within seconds go)
  where
    go = holds >>= \done -> unless done (sleepIO 0.2 *> go)

within :: Natural -> IO a -> IO (Maybe a)
within seconds = timeout (fromIntegral seconds * 1000000)
