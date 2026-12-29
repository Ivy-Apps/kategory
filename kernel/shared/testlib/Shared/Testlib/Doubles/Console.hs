{- | The standard streams of one process: stdin given up front and read once,
as a pipe is, and what it wrote to stdout, as bytes, and stderr.
-}
module Shared.Testlib.Doubles.Console (Streams (..), runConsoleCaptured, interceptingConsole) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough, reinterpret)
import Effectful.State.Static.Local (modify, runState, state)
import Shared.Effects.Console (Console (..))

data Streams = Streams {stdin :: ByteString, stdout :: ByteString, stderr :: Text}

-- | The streams after the run: stdin what is left unread.
runConsoleCaptured :: ByteString -> Eff (Console : es) a -> Eff es (a, Streams)
runConsoleCaptured input = reinterpret (runState (Streams input "" "")) $ \_ -> \case
    ReadStdin -> state @Streams (\s -> (s.stdin, s {stdin = ""}))
    Out text -> modify @Streams (\s -> s {stdout = s.stdout <> encodeUtf8 text})
    OutBytes bytes -> modify @Streams (\s -> s {stdout = s.stdout <> bytes})
    Err text -> modify @Streams (\s -> s {stderr = s.stderr <> text})

{- | The console as this handler answers: it takes each call, and the console
below, to pass a call on to.
-}
interceptingConsole ::
    (Console :> es) =>
    (forall m b. (Console m b -> Eff es b) -> Console m b -> Eff es b) ->
    Eff es a ->
    Eff es a
interceptingConsole handler = interpose $ \env -> handler (passthrough env)
