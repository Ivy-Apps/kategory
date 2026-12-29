-- | The process's own stdin, stdout and stderr.
module Shared.Effects.Impl.Console (
    runConsoleIO,
    useUtf8,
) where

import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Text.IO qualified as Text
import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding)
import Shared.Effects.Console (Console (..), StdoutKind (..))
import System.IO (hFlush, hSetEncoding, mkTextEncoding, stderr, stdout, utf8)
import System.Posix.Files (getFdStatus, isNamedPipe)
import System.Posix.IO (stdOutput)

runConsoleIO :: (IOE :> es) => Eff (Console : es) a -> Eff es a
runConsoleIO = interpret $ \_ -> \case
    ReadStdin -> liftIO BS.getContents
    Out text -> liftIO (Text.putStr text *> hFlush stdout)
    OutBytes bytes -> liftIO (BS.putStr bytes)
    Err text -> liftIO (Text.hPutStr stderr text)
    StdoutKind -> liftIO (kindOf <$> getFdStatus stdOutput)
  where
    kindOf status = if isNamedPipe status then Fifo else NotFifo

{- | This process speaks UTF-8 whatever its locale, which may be none or the
ASCII C one: the locale encoding, the file system's and the standard handles'.
-}
useUtf8 :: IO ()
useUtf8 = do
    setLocaleEncoding utf8
    -- ROUNDTRIP keeps a path's bytes that are not UTF-8, as GHC's default one does (PEP 383).
    setFileSystemEncoding =<< mkTextEncoding "UTF-8//ROUNDTRIP"
    -- The standard handles took the locale's encoding when they opened.
    traverse_ (`hSetEncoding` utf8) [stdout, stderr]
