-- | The listener on the network: a server on 127.0.0.1 that stores each batch it takes.
module Processes.Hooks.Effects.Impl.Listener (
    runListenerIO,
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
import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Engine.Store.Open (OpenRefusal)
import Facts.Usage.Api (OtlpUsage (..), UsageRow)
import GHC.Clock (getMonotonicTime)
import Network.HTTP.Types (
    status200,
    status400,
    status403,
    status404,
    status405,
    status413,
    status415,
    status503,
 )
import Network.HTTP.Types qualified as HTTP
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
import Processes.Hooks.Data.Derived.Port (Port, portNumber)
import Processes.Hooks.Effects.Listener (Ended (..), Listener (..))
import Processes.Hooks.Logic.Listener (
    Answer (..),
    BodyRefusal (..),
    Head (..),
    Refusal (..),
    Verdict (..),
    batch,
    decide,
    wireCap,
 )
import Processes.Hooks.View.Listener (Reply (..), Status (..), reply)
import Shared.Effects.Impl.Clock (sleepIO)
import System.IO (hPutStrLn, stderr)

{- | The listener on the network, its batches stored at this append. It
stops once no request came for this long:
'Processes.Hooks.Effects.Listener.idleAfter' outside tests.
-}
runListenerIO ::
    (IOE :> es) =>
    -- | Stores the requests it took: the app says how.
    (NonEmpty UsageRow -> IO (Either OpenRefusal ())) ->
    NominalDiffTime ->
    Eff (Listener : es) a ->
    Eff es a
runListenerIO append idle = interpret $ \_ (Listen port) -> liftIO (serve append idle port)

serve ::
    (NonEmpty UsageRow -> IO (Either OpenRefusal ())) ->
    NominalDiffTime ->
    Port ->
    IO Ended
serve append idle port =
    try (bound port) >>= \case
        Left e -> pure (Unbound e)
        Right sock -> flip finally (Socket.close sock) $ do
            stop <- newEmptyMVar
            seen <- newIORef =<< getMonotonicTime
            -- One batch at a time: `state` runs on one OS thread, and SQLite waits for
            -- its lock in C, which would also stop the batch that holds that lock.
            gate <- newMVar ()
            let store = withMVar gate . const . append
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
answering append port seen stop request respond = do
    writeIORef seen =<< getMonotonicTime
    (answer, ended) <- case decide port (Head request.requestMethod request.pathInfo request.requestHeaders) of
        Refuse refusal -> pure (Refused (HeadRefused refusal), Nothing)
        Accept encoding -> do
            body <- capped (getRequestBodyChunk request)
            case body >>= batch encoding of
                Left refusal -> pure (Refused (BodyRefused refusal), Nothing)
                Right usage -> (storeAnswer &&& storeEnded) <$> stored append usage
    let Reply {status, headers, body} = reply answer
    respond (responseLBS (httpStatus status) headers body) <* traverse stop ended

-- | The status as HTTP writes it, its reason phrase with it.
httpStatus :: Status -> HTTP.Status
httpStatus = \case
    Status200 -> status200
    Status400 -> status400
    Status403 -> status403
    Status404 -> status404
    Status405 -> status405
    Status413 -> status413
    Status415 -> status415
    Status503 -> status503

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
stored append usage = case nonEmpty usage.rows of
    Nothing -> pure (Took usage.rejected)
    Just rows ->
        try (append rows) >>= \case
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
