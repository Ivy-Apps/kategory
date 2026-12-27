{- | The process's standard streams: stdin read whole as bytes, text out on
stdout and stderr, in the encoding the main sets on their handles, and bytes
out on stdout as given.
-}
module Shared.Effects.Console (
    Console (..),
    readStdin,
    out,
    outBytes,
    err,
    runConsoleIO,
    useUtf8,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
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
import Effectful.Dispatch.Dynamic (interpret, send)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding)
import System.IO (hFlush, hSetEncoding, mkTextEncoding, stderr, stdout, utf8)

data Console :: Effect where
    ReadStdin :: Console m ByteString
    Out :: Text -> Console m ()
    OutBytes :: ByteString -> Console m ()
    Err :: Text -> Console m ()

type instance DispatchOf Console = Dynamic

-- | All of stdin, to its end.
readStdin :: (Console :> es) => Eff es ByteString
readStdin = send ReadStdin

-- | Text on stdout, as given: no newline is added. A reader has it even when the process is killed next.
out :: (Console :> es) => Text -> Eff es ()
out = send . Out

-- | Bytes on stdout, as given: a file's content, in no encoding.
outBytes :: (Console :> es) => ByteString -> Eff es ()
outBytes = send . OutBytes

-- | Text on stderr, as given: no newline is added.
err :: (Console :> es) => Text -> Eff es ()
err = send . Err

runConsoleIO :: (IOE :> es) => Eff (Console : es) a -> Eff es a
runConsoleIO = interpret $ \_ -> \case
    ReadStdin -> liftIO BS.getContents
    Out text -> liftIO (Text.putStr text *> hFlush stdout)
    OutBytes bytes -> liftIO (BS.putStr bytes)
    Err text -> liftIO (Text.hPutStr stderr text)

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
