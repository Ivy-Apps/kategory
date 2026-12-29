{- | The process's standard streams: stdin read whole as bytes, text out on
stdout and stderr, in the encoding the main sets on their handles, and bytes
out on stdout as given.
-}
module Shared.Effects.Console (
    Console (..),
    StdoutKind (..),
    readStdin,
    stdoutKind,
    out,
    outBytes,
    err,
) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)

data Console :: Effect where
    ReadStdin :: Console m ByteString
    Out :: Text -> Console m ()
    OutBytes :: ByteString -> Console m ()
    Err :: Text -> Console m ()
    StdoutKind :: Console m StdoutKind

type instance DispatchOf Console = Dynamic

{- | Whether stdout is a FIFO: a pipe, or a shell's @$(...)@. POSIX @S_ISFIFO@,
not @isatty@: a file and a socket are no terminal, yet no pipe either, and an
agent's shell tool often gives a file.
-}
data StdoutKind = Fifo | NotFifo
    deriving stock (Eq, Show)

-- | All of stdin, to its end.
readStdin :: (Console :> es) => Eff es ByteString
readStdin = send ReadStdin

-- | What stdout is, read anew each time.
stdoutKind :: (Console :> es) => Eff es StdoutKind
stdoutKind = send StdoutKind

-- | Text on stdout, as given: no newline is added. A reader has it even when the process is killed next.
out :: (Console :> es) => Text -> Eff es ()
out = send . Out

-- | Bytes on stdout, as given: a file's content, in no encoding.
outBytes :: (Console :> es) => ByteString -> Eff es ()
outBytes = send . OutBytes

-- | Text on stderr, as given: no newline is added.
err :: (Console :> es) => Text -> Eff es ()
err = send . Err
