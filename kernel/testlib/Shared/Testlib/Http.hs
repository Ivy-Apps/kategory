-- | HTTP over loopback, byte by byte, for the specs that meet a listener as its clients do.
module Shared.Testlib.Http (accepting, exchange, request, bomb) where

import Codec.Compression.GZip qualified as GZip
import Control.Exception (IOException, bracket, onException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Network.Socket (
    Family (AF_INET),
    PortNumber,
    SockAddr (SockAddrInet),
    Socket,
    SocketType (Stream),
    close,
    connect,
    defaultProtocol,
    socket,
    tupleToHostAddress,
 )
import Network.Socket.ByteString (recv, sendAll)
import Shared.Effects.Impl.Clock (sleepIO)
import Test.Hspec (expectationFailure)

-- | Returns once a listener accepts on this port, tried for about five seconds while it starts.
accepting :: PortNumber -> IO ()
accepting port = go (50 :: Int)
  where
    go = \case
        0 -> expectationFailure "the listener never accepted"
        n ->
            try (bracket (opened port) close (const (pure ()))) >>= \case
                Right () -> pure ()
                Left (_ :: IOException) -> sleepIO 0.1 >> go (n - 1)

{- | The whole answer to this request, on a connection of its own.
A listener may answer before the body ends and close, so a send cut short
(EPIPE, a reset) still reads the answer, and a reset ends what was received.
-}
exchange :: PortNumber -> ByteString -> IO ByteString
exchange port sent = bracket (opened port) close $ \sock -> do
    _ <- try @IOException (sendAll sock sent)
    received sock
  where
    received sock =
        try @IOException (recv sock 65536) >>= \case
            Right chunk | not (BS.null chunk) -> (chunk <>) <$> received sock
            _ -> pure BS.empty

{- | A request of this method and path, naming this host and port, with these
extra header lines and this body. Its connection closes after the answer.
-}
request ::
    ByteString ->
    ByteString ->
    PortNumber ->
    [ByteString] ->
    ByteString ->
    ByteString
request target host port extra body =
    BS8.intercalate "\r\n" $
        [ target <> " HTTP/1.1"
        , "Host: " <> host <> ":" <> BS8.pack (show port)
        , "Content-Length: " <> BS8.pack (show (BS.length body))
        , "Connection: close"
        ]
            <> extra
            <> ["", body]

-- | A small gzip body that inflates to one byte past 64 MiB, the listener's cap.
bomb :: ByteString
bomb = LBS.toStrict (GZip.compress (LBS.replicate (64 * 1024 * 1024 + 1) 32))

opened :: PortNumber -> IO Socket
opened port = do
    sock <- socket AF_INET Stream defaultProtocol
    connect sock (SockAddrInet port (tupleToHostAddress (127, 0, 0, 1)))
        `onException` close sock
    pure sock
