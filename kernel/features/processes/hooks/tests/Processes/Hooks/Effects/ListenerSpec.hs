module Processes.Hooks.Effects.ListenerSpec (spec) where

import Control.Concurrent.Async (withAsync)
import Control.Exception (IOException, bracket, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Char (toLower)
import Data.Foldable (for_)
import Data.Text qualified as Text
import Effectful (runEff)
import Engine.Store.Open (OpenRefusal (StaleProjections))
import Network.Socket (
    PortNumber,
    SockAddr (SockAddrInet),
    close,
    getSocketName,
    tupleToHostAddress,
 )
import Processes.Hooks.Data.Derived.Port (Port, parsePort)
import Processes.Hooks.Effects.Impl.Listener (bound, runListenerIO)
import Processes.Hooks.Effects.Listener (Ended (..), listen)
import Shared.Testlib.FreePort qualified as FreePort
import Shared.Testlib.Http (accepting, bomb, exchange, request)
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
                \(asked, answer) -> answered asked `shouldReturn` answer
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
answered :: (PortNumber -> ByteString) -> IO [ByteString]
answered asked = do
    (port, number) <- freePort
    let refusing = const . pure . Left $ StaleProjections "kernel.db"
    withAsync (runEff (runListenerIO refusing 60 (listen port))) . const $ do
        accepting number
        answer <- exchange number (asked number)
        case takeWhile (not . BS.null) . map (BS8.takeWhile (/= '\r')) . BS8.lines $ answer of
            status : headers -> pure (status : filter ours headers)
            [] -> fail "no answer"
  where
    ours line =
        BS8.map toLower (BS8.takeWhile (/= ':') line)
            `elem` ["content-type", "allow", "accept-encoding"]

-- | An export of this body, with these extra header lines.
posted :: [ByteString] -> ByteString -> PortNumber -> ByteString
posted = requesting "POST /v1/logs"

-- | A JSON request of this method and path to the listener's own host.
requesting ::
    ByteString -> [ByteString] -> ByteString -> PortNumber -> ByteString
requesting target extra body number =
    request
        target
        "127.0.0.1"
        number
        ("Content-Type: application/json" : extra)
        body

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
freePort :: IO (Port, PortNumber)
freePort = do
    number <- FreePort.freePort
    maybe
        (fail "no free port")
        (pure . (,number))
        (parsePort (Text.pack (show number)))
