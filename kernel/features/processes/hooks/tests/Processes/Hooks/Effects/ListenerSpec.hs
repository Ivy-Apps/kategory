module Processes.Hooks.Effects.ListenerSpec (spec) where

import Codec.Compression.GZip qualified as GZip
import Control.Concurrent.Async (withAsync)
import Control.Exception (IOException, bracket, onException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (toLower)
import Data.Foldable (for_)
import Data.Text qualified as Text
import Effectful (runEff)
import Engine.Store.Open (OpenRefusal (StaleProjections))
import Network.Socket (
    Family (AF_INET),
    SockAddr (SockAddrInet),
    SocketType (Stream),
    close,
    connect,
    defaultProtocol,
    getSocketName,
    socket,
    tupleToHostAddress,
 )
import Network.Socket qualified as Socket
import Network.Socket.ByteString (recv, sendAll)
import Processes.Hooks.Effects.Impl.Listener (bound, runListenerIO)
import Processes.Hooks.Effects.Listener (Ended (..), listen)
import Processes.Hooks.Workflows.Listener (Port, parsePort)
import Shared.Effects.Impl.Clock (sleepIO)
import Shared.Testlib.FreePort qualified as FreePort
import Test.Hspec (
    Spec,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldReturn,
 )

spec :: Spec
spec = do
    describe "listen" $ do
        it "writes each status with its reason phrase, and its own headers as spelled" $
            for_ answers $
                \(request, answer) -> answered request `shouldReturn` answer
        it "stops as idled once no request came for its idle wait" $ do
            (port, _) <- freePort
            runEff (runListenerIO (const (pure (Right ()))) 0.05 (listen port)) >>= \case
                Idled -> pure ()
                ended -> expectationFailure ("ended " <> show ended)
    describe "bound" $ do
        it "listens on 127.0.0.1 alone, so no other machine reaches it" $ do
            (port, number) <- freePort
            bracket (bound port) close $ \sock -> do
                name <- getSocketName sock
                name `shouldBe` SockAddrInet number (tupleToHostAddress (127, 0, 0, 1))
        it "refuses a port another listener holds" $ do
            (port, _) <- freePort
            bracket (bound port) close $ \_ ->
                try (bound port >>= close) >>= \case
                    Left (_ :: IOException) -> pure ()
                    Right () -> expectationFailure "bound the port twice"
  where
    answers =
        [ (posted [] "{}", ["HTTP/1.1 200 OK", json])
        , (posted [] "nonsense", ["HTTP/1.1 400 Bad Request", json])
        , (posted ["Origin: https://evil.example"] "{}", ["HTTP/1.1 403 Forbidden", json])
        , (requesting "POST /v1/traces" [] "{}", ["HTTP/1.1 404 Not Found", json])
        ,
            ( requesting "GET /v1/logs" [] ""
            , ["HTTP/1.1 405 Method Not Allowed", json, "Allow: POST"]
            )
        ,
            ( posted ["Content-Encoding: gzip"] bomb
            , ["HTTP/1.1 413 Request Entity Too Large", json]
            )
        ,
            ( posted ["Content-Encoding: br"] "{}"
            , ["HTTP/1.1 415 Unsupported Media Type", json, "Accept-Encoding: gzip"]
            )
        , (posted [] oneRequest, ["HTTP/1.1 503 Service Unavailable", json])
        ]
    json = "Content-Type: application/json"

{- | The status line and the listener's own header lines, as they come over
the wire from a store that takes no batch.
-}
answered :: (Socket.PortNumber -> ByteString) -> IO [ByteString]
answered request = do
    (port, number) <- freePort
    let refusing = const . pure . Left $ StaleProjections "kernel.db"
    withAsync (runEff (runListenerIO refusing 60 (listen port))) . const $
        bracket (accepted number 50) close $ \sock -> do
            sendAll sock (request number)
            answer <- received sock
            case takeWhile (not . BS.null) . map (BS8.takeWhile (/= '\r')) . BS8.lines $ answer of
                status : headers -> pure (status : filter ours headers)
                [] -> fail "no answer"
  where
    ours line =
        BS8.map toLower (BS8.takeWhile (/= ':') line)
            `elem` ["content-type", "allow", "accept-encoding"]
    received sock =
        recv sock 65536 >>= \chunk ->
            if BS.null chunk then pure chunk else (chunk <>) <$> received sock

-- | A connection to the listener, tried this often while it starts.
accepted :: Socket.PortNumber -> Int -> IO Socket.Socket
accepted number tries =
    try connected >>= \case
        Right sock -> pure sock
        Left (_ :: IOException)
            | tries > 0 -> sleepIO 0.1 >> accepted number (tries - 1)
            | otherwise -> fail "the listener never accepted"
  where
    connected = do
        sock <- socket AF_INET Stream defaultProtocol
        connect sock (SockAddrInet number (tupleToHostAddress (127, 0, 0, 1)))
            `onException` close sock
        pure sock

-- | An export of this body, with these extra header lines.
posted :: [ByteString] -> ByteString -> Socket.PortNumber -> ByteString
posted = requesting "POST /v1/logs"

-- | A request of this method and path, its connection closed after the answer.
requesting ::
    ByteString -> [ByteString] -> ByteString -> Socket.PortNumber -> ByteString
requesting target extra body number =
    BS8.intercalate "\r\n" $
        [ target <> " HTTP/1.1"
        , "Host: 127.0.0.1:" <> BS8.pack (show number)
        , "Content-Length: " <> BS8.pack (show (BS.length body))
        , "Content-Type: application/json"
        , "Connection: close"
        ]
            <> extra
            <> ["", body]

-- | A small gzip body that inflates past the listener's 64 MiB cap.
bomb :: ByteString
bomb = LBS.toStrict (GZip.compress (LBS.replicate (64 * 1024 * 1024 + 1) 32))

-- | An export of one model request, so the listener opens the store for it.
oneRequest :: ByteString
oneRequest =
    "{\"resourceLogs\":[{\"scopeLogs\":[{\"logRecords\":[{\"timeUnixNano\":\"1797451137896000000\",\
    \\"body\":{\"stringValue\":\"claude_code.api_request\"},\"attributes\":[\
    \{\"key\":\"session.id\",\"value\":{\"stringValue\":\"f9e3dddf-28a3-4322-807d-48c82d520706\"}},\
    \{\"key\":\"model\",\"value\":{\"stringValue\":\"claude-opus-4-5\"}},\
    \{\"key\":\"input_tokens\",\"value\":{\"intValue\":10}},\
    \{\"key\":\"output_tokens\",\"value\":{\"intValue\":20}},\
    \{\"key\":\"cache_read_tokens\",\"value\":{\"intValue\":50}},\
    \{\"key\":\"cache_creation_tokens\",\"value\":{\"intValue\":40}},\
    \{\"key\":\"request_id\",\"value\":{\"stringValue\":\"req_011CVe2e\"}}]}]}]}]}"

-- | A port the OS had free a moment ago, as the listener's 'Port' and the socket's.
freePort :: IO (Port, Socket.PortNumber)
freePort = do
    number <- FreePort.freePort
    maybe
        (fail "no free port")
        (pure . (,number))
        (parsePort (Text.pack (show number)))
