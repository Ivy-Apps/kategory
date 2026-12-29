{- | The standard streams of one process: stdin given up front and read once,
as a pipe is, and what it wrote to stdout, as bytes, and stderr.
-}
module Shared.Testlib.Doubles.Console (
    Stdout (..),
    Streams (..),
    runConsoleCaptured,
    interceptingConsole,
) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough, reinterpret)
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, modify, runState, state)
import Shared.Effects.Console (Console (..), StdoutKind (..))
import System.IO.Error (fullErrorType, mkIOError)

-- | What the process's stdout goes to.
data Stdout
    = ToFile
    | ToPipe
    | -- | A file on a full disk: every write throws, and nothing of it is kept.
      ToFullDisk

data Streams = Streams {stdin :: ByteString, stdout :: ByteString, stderr :: Text}

-- | The streams after the run: stdin what is left unread.
runConsoleCaptured ::
    Stdout -> ByteString -> Eff (Console : es) a -> Eff es (a, Streams)
runConsoleCaptured to input = reinterpret (runState (Streams input "" "")) $ \_ -> \case
    ReadStdin -> state @Streams (\s -> (s.stdin, s {stdin = ""}))
    Out text -> written to (encodeUtf8 text)
    OutBytes bytes -> written to bytes
    Err text -> modify @Streams (\s -> s {stderr = s.stderr <> text})
    StdoutKind -> pure (kindOf to)

written :: (State Streams :> es) => Stdout -> ByteString -> Eff es ()
written to bytes = case to of
    ToFile -> kept
    ToPipe -> kept
    ToFullDisk -> throwIO (mkIOError fullErrorType "<stdout>: commitBuffer" Nothing Nothing)
  where
    kept = modify @Streams (\s -> s {stdout = s.stdout <> bytes})

kindOf :: Stdout -> StdoutKind
kindOf = \case
    ToFile -> NotFifo
    ToPipe -> Fifo
    ToFullDisk -> NotFifo

{- | The console as this handler answers: it takes each call, and the console
below, to pass a call on to.
-}
interceptingConsole ::
    (Console :> es) =>
    (forall m b. (Console m b -> Eff es b) -> Console m b -> Eff es b) ->
    Eff es a ->
    Eff es a
interceptingConsole handler = interpose $ \env -> handler (passthrough env)
