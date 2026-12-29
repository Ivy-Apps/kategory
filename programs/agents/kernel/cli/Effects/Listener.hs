{- | @state listener@: an OTLP/HTTP logs endpoint on 127.0.0.1, where Claude
Code exports each model request; each lands one @otel@ row in the run store.
"State.Cli.Listener" decides each answer. Each batch opens the store
refusing stale projections ('RefuseStale'): a binary a newer kernel replaced
answers 503 and stops, and its next start runs the new one.
-}
module Effects.Listener (
    Listener (..),
    Ended (..),
    listen,
    runListenerIO,
    idleAfter,
    bound,
) where

import Control.Arrow ((&&&))
import Control.Concurrent.Async (race)
import Control.Concurrent.MVar (
    newEmptyMVar,
    newMVar,
    takeMVar,
    tryPutMVar,
    withMVar,
 )
import Control.Exception (IOException, bracketOnError, finally, throwIO, try)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Functor (void)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Time (NominalDiffTime)
import Effectful (
    Dispatch (Dynamic),
    DispatchOf,
    Eff,
    Effect,
    IOE,
    liftIO,
    runEff,
    (:>),
 )
import Effectful.Dispatch.Dynamic (interpret, send)
import Effectful.Error.Static (runErrorNoCallStack)
import Effects.Clock (sleepIO)
import Effects.Environment (runEnvironmentIO)
import Effects.Log (appendUsage, runLogIO, shipped)
import Effects.Store.Connection (Durability, OnStale (RefuseStale), OpenRefusal)
import GHC.Clock (getMonotonicTime)
import Network.Socket (
    Family (AF_INET),
    SockAddr (SockAddrInet),
    Socket,
    SocketOption (ReuseAddr),
    SocketType (Stream),
    defaultProtocol,
    maxListenQueue,
    setSocketOption,
    socket,
    tupleToHostAddress,
 )
import Network.Socket qualified as Socket
import Network.Wai (
    Request (..),
    Response,
    ResponseReceived,
    getRequestBodyChunk,
    responseLBS,
 )
import Network.Wai.Handler.Warp (defaultSettings, runSettingsSocket)
import Numeric.Natural (Natural)
import State.Cli.Listener (
    Answer (..),
    BodyRefusal (..),
    Head (..),
    Port,
    Refusal (..),
    Reply (..),
    Verdict (..),
    batch,
    decide,
    portNumber,
    reply,
    wireCap,
 )
import State.Protocol.Usage (OtlpUsage (..), UsageRow)
import System.IO (hPutStrLn, stderr)

data Listener :: Effect where
    -- | Serves until it stops, and says why.
    Listen :: Port -> Listener m Ended

type instance DispatchOf Listener = Dynamic

-- | Why a listener stopped.
data Ended
    = -- | No request came for the idle wait 'runListenerIO' was given.
      Idled
    | -- | The port is taken, or not ours to bind.
      Unbound IOException
    | -- | A batch's store open refused: a newer kernel's schema or projections.
      StoreRefused OpenRefusal
    deriving stock (Show)

listen :: (Listener :> es) => Port -> Eff es Ended
listen = send . Listen

{- | The listener on the network, its batches stored at this durability. It
stops once no request came for this long: 'idleAfter' outside tests.
-}
runListenerIO ::
    (IOE :> es) =>
    Durability -> NominalDiffTime -> Eff (Listener : es) a -> Eff es a
runListenerIO durability idle = interpret $ \_ (Listen port) -> liftIO (serve durability idle port)

{- | Six hours with no request, far above the lead's 31 minute wake sleep:
a session idle longer falls back to its hook rows until its next start.
-}
idleAfter :: NominalDiffTime
idleAfter = 6 * 60 * 60

serve :: Durability -> NominalDiffTime -> Port -> IO Ended
serve durability idle port =
    try (bound port) >>= \case
        Left e -> pure (Unbound e)
        Right sock -> flip finally (Socket.close sock) $ do
            stop <- newEmptyMVar
            seen <- newIORef =<< getMonotonicTime
            -- One batch at a time: `state` runs on one OS thread, and SQLite waits for
            -- its lock in C, which would also stop the batch that holds that lock.
            gate <- newMVar ()
            let store = withMVar gate . const . appended durability
                app = answering store port seen (void . tryPutMVar stop)
            race
                (either id id <$> race (takeMVar stop) (idled idle seen))
                (runSettingsSocket defaultSettings sock app)
                >>= \case
                    Left ended -> pure ended
                    Right () -> throwIO (userError "the listener's server returned")

{- | A TCP socket listening on this port of 127.0.0.1 alone: the loopback
bind is what keeps every other machine out.
-}
bound :: Port -> IO Socket
bound port = bracketOnError (socket AF_INET Stream defaultProtocol) Socket.close $ \sock -> do
    -- A restart may bind while the last one's connections linger in TIME_WAIT; a live listener still refuses it.
    setSocketOption sock ReuseAddr 1
    Socket.bind
        sock
        ( SockAddrInet
            (fromIntegral (portNumber port))
            (tupleToHostAddress (127, 0, 0, 1))
        )
    Socket.listen sock maxListenQueue
    pure sock

-- | Returns once no request came for this long.
idled :: NominalDiffTime -> IORef Double -> IO Ended
idled idle seen = do
    quiet <- realToFrac <$> (subtract <$> readIORef seen <*> getMonotonicTime)
    if quiet < idle
        then sleepIO (idle - quiet) >> idled idle seen
        else pure Idled

{- | One request answered: its batch stored before the 200. A store refusal
answers 503 first, then stops the listener.
-}
answering ::
    (NonEmpty UsageRow -> IO (Either OpenRefusal ())) ->
    Port ->
    IORef Double ->
    (Ended -> IO ()) ->
    Request ->
    (Response -> IO ResponseReceived) ->
    IO ResponseReceived
answering store port seen stop request respond = do
    writeIORef seen =<< getMonotonicTime
    (answer, ended) <- case decide port (Head request.requestMethod request.pathInfo request.requestHeaders) of
        Refuse refusal -> pure (Refused (HeadRefused refusal), Nothing)
        Accept encoding -> do
            body <- capped (getRequestBodyChunk request)
            case body >>= batch encoding of
                Left refusal -> pure (Refused (BodyRefused refusal), Nothing)
                Right usage -> (storeAnswer &&& storeEnded) <$> stored store usage
    let Reply {status, headers, body} = reply answer
    respond (responseLBS status headers body) <* traverse stop ended

-- | The body, read until it ends or passes 'wireCap'.
capped :: IO BS.ByteString -> IO (Either BodyRefusal LBS.ByteString)
capped chunk = go 0 []
  where
    go size chunks =
        chunk >>= \case
            next
                | BS.null next -> pure (Right (LBS.fromChunks (reverse chunks)))
                | size' > wireCap -> pure (Left TooLarge)
                | otherwise -> go size' (next : chunks)
              where
                size' = size + fromIntegral (BS.length next)

-- | What the store did with one batch.
data Storing
    = -- | It took the batch's rows; this many records were rejected.
      Took Natural
    | -- | Still busy past its patience, or a disk error: the exporter retries.
      Busy
    | -- | Its open refused: a newer kernel's schema or projections.
      Refusing OpenRefusal

-- | The batch's rows stored, or why the store took none.
stored ::
    (NonEmpty UsageRow -> IO (Either OpenRefusal ())) -> OtlpUsage -> IO Storing
stored store usage = case nonEmpty usage.rows of
    Nothing -> pure (Took usage.rejected)
    Just rows ->
        try (store rows) >>= \case
            Right (Right ()) -> pure (Took usage.rejected)
            Right (Left refusal) -> pure (Refusing refusal)
            Left (e :: IOException) -> do
                hPutStrLn stderr ("state listener: the run store took no batch: " <> show e)
                pure Busy

-- | The exporter retries a 503.
storeAnswer :: Storing -> Answer
storeAnswer = \case
    Took rejected -> Stored rejected
    Busy -> Refused StoreUnavailable
    Refusing _ -> Refused StoreUnavailable

-- | Only a refused open stops the listener: a newer kernel replaced this one.
storeEnded :: Storing -> Maybe Ended
storeEnded = \case
    Took _ -> Nothing
    Busy -> Nothing
    Refusing refusal -> Just (StoreRefused refusal)

appended :: Durability -> NonEmpty UsageRow -> IO (Either OpenRefusal ())
appended durability =
    runEff
        . runEnvironmentIO
        . runErrorNoCallStack
        . runLogIO shipped RefuseStale durability
        . appendUsage
