{- | @state listener@ as Claude Code's exporter meets it: real HTTP over
loopback, each scenario on its own free port and its own store.
-}
module App.E2E.ListenerSpec (spec) where

import App.E2E.Harness (Ran (..), Repo (..), state, stateSpec, storeOf)
import Codec.Compression.GZip qualified as GZip
import Control.Exception (IOException, bracket, onException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple qualified as SQLite
import Network.Socket (
    Family (AF_INET),
    SockAddr (SockAddrInet),
    SocketType (Stream),
    close,
    connect,
    defaultProtocol,
    socket,
    tupleToHostAddress,
 )
import Network.Socket qualified as Socket
import Network.Socket.ByteString (recv, sendAll)
import Shared.Effects.Impl.Clock (sleepIO)
import Shared.Testlib.FreePort (freePort)
import System.Exit (ExitCode (..))
import System.IO (hGetContents)
import System.Process (
    CreateProcess (..),
    StdStream (CreatePipe),
    proc,
    terminateProcess,
    waitForProcess,
    withCreateProcess,
 )
import Test.Hspec (
    Spec,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
 )

spec :: Spec
spec = stateSpec $ \bin _ -> describe "state listener" $ do
    it "stores each api_request once, a repeat adding no row" $ \repo ->
        listening bin repo $ \port _ -> do
            posted port exported `shouldReturn` 200
            posted port exported `shouldReturn` 200
            stored bin repo `shouldReturn` ["req_011CVe2e\totel"]

    it "answers each refused request its status and stores nothing" $ \repo ->
        listening bin repo $ \port _ -> do
            for_ (refused port) $ \(request, status) -> exchange port request `shouldReturn` status
            stored bin repo `shouldReturn` []

    it "exits 1 naming the port when another listener holds it" $ \repo ->
        listening bin repo $ \port _ -> do
            second <- state bin repo ["listener", "--port", show port]
            second.code `shouldBe` 1
            Text.unwords second.err `shouldContain'` ("port " <> Text.pack (show port))

    it "answers 503 and exits when a newer kernel's schema took the store" $ \repo ->
        listening bin repo $ \port ended -> do
            SQLite.withConnection
                (storeOf repo)
                (`SQLite.execute_` "PRAGMA user_version = 9999")
            posted port exported `shouldReturn` 503
            (code, err) <- ended
            code `shouldBe` ExitFailure 2
            err `shouldContain` "schema version 9999"

    it
        "stores each request, rebuilding nothing, when another kernel's projections took the store"
        $ \repo ->
            listening bin repo $ \port _ -> do
                SQLite.withConnection (storeOf repo) $ \conn ->
                    for_
                        [ "UPDATE projection_versions SET version = version + 1"
                        , "DROP TABLE round_problems"
                        ]
                        (SQLite.execute_ conn)
                others <- projectionsOf repo

                posted port exported `shouldReturn` 200
                posted port exported `shouldReturn` 200

                -- Before any state command: its open rebuilds the projections.
                projectionsOf repo `shouldReturn` others
                stored bin repo `shouldReturn` ["req_011CVe2e\totel"]

    it "answers 413 to a plain body past the wire cap" $ \repo ->
        listening bin repo $ \port _ ->
            posted port (BS.replicate (16 * 1024 * 1024 + 1) 32) `shouldReturn` 413
  where
    shouldContain' haystack needle = Text.unpack haystack `shouldContain` Text.unpack needle

{- | The listener on a free port of this repo's store, for one action, which
also gets a wait for its exit code and stderr. Ready once it accepts.
-}
listening :: FilePath -> Repo -> (Int -> IO (ExitCode, String) -> IO a) -> IO a
listening bin repo act = do
    port <- fromIntegral <$> freePort
    withCreateProcess
        (proc bin ["--store-durability", "unsynced", "listener", "--port", show port])
            { cwd = Just repo.work
            , env = Just repo.env
            , std_err = CreatePipe
            }
        $ \_ _ err process -> do
            accepting port (50 :: Int)
            let ended = (,) <$> waitForProcess process <*> maybe (pure "") hGetContents err
            act port ended <* terminateProcess process
  where
    accepting port = \case
        0 -> expectationFailure "the listener never accepted"
        n ->
            try (bracket (opened port) close (const (pure ()))) >>= \case
                Right () -> pure ()
                Left (_ :: IOException) -> sleepIO 0.1 >> accepting port (n - 1)

{- | The request's status line's code, its connection closed after the answer.
A listener may answer before the body ends and close, so a send cut short
(EPIPE, a reset) still reads the answer, and a reset ends what was received.
-}
exchange :: Int -> ByteString -> IO Int
exchange port request = bracket (opened port) close $ \sock -> do
    _ <- try @IOException (sendAll sock request)
    answer <- received sock
    case BS8.words (BS8.takeWhile (/= '\r') answer) of
        _ : code : _ | Just (n, _) <- BS8.readInt code -> pure n
        _ -> fail ("no status line: " <> show answer)
  where
    received sock =
        try @IOException (recv sock 65536) >>= \case
            Right chunk | not (BS.null chunk) -> (chunk <>) <$> received sock
            _ -> pure BS.empty

posted :: Int -> ByteString -> IO Int
posted port = exchange port . post port "127.0.0.1" ["Content-Type: application/json"]

-- | A POST to /v1/logs naming this host, with these extra header lines.
post :: Int -> ByteString -> [ByteString] -> ByteString -> ByteString
post port host extra body =
    BS8.intercalate "\r\n" $
        [ "POST /v1/logs HTTP/1.1"
        , "Host: " <> host <> ":" <> BS8.pack (show port)
        , "Content-Length: " <> BS8.pack (show (BS.length body))
        , "Connection: close"
        ]
            <> extra
            <> ["", body]

-- | Requests the listener refuses, each with its status; the last two store nothing though valid.
refused :: Int -> [(ByteString, Int)]
refused port =
    [
        ( post
            port
            "127.0.0.1"
            ["Content-Type: application/json", "Origin: https://evil.example"]
            exported
        , 403
        )
    , (post port "evil.example" ["Content-Type: application/json"] exported, 403)
    , (post port "127.0.0.1" ["Content-Type: text/plain"] exported, 415)
    ,
        ( post port "127.0.0.1" ["Content-Type: application/json"] "{\"resourceLogs\":{}}"
        , 400
        )
    ,
        ( post
            port
            "127.0.0.1"
            ["Content-Type: application/json", "Content-Encoding: gzip"]
            bomb
        , 413
        )
    , (post port "127.0.0.1" ["Content-Type: application/json"] otherEvent, 200)
    , (post port "127.0.0.1" ["Content-Type: application/json"] "{}", 200)
    ]

-- | A small gzip body that inflates past the listener's 64 MiB cap.
bomb :: ByteString
bomb = LBS.toStrict (GZip.compress (LBS.replicate (64 * 1024 * 1024 + 1) 32))

-- | The request ids and sources of the usage rows, one TSV line each.
stored :: FilePath -> Repo -> IO [Text]
stored bin repo =
    drop 1 . (.out)
        <$> state bin repo ["sql", "SELECT request_id, source FROM usage"]

-- | The store's projection versions and its tables, read raw: no open of the kernel's.
projectionsOf :: Repo -> IO ([(Text, Int)], [Text])
projectionsOf repo = SQLite.withConnection (storeOf repo) $ \conn ->
    (,)
        <$> SQLite.query_ conn "SELECT name, version FROM projection_versions ORDER BY name"
        <*> ( map SQLite.fromOnly
                <$> SQLite.query_
                    conn
                    "SELECT name FROM sqlite_schema WHERE type = 'table' ORDER BY name"
            )

-- | One api_request record, as Claude Code 2.1.348 exports it.
exported :: ByteString
exported = record "claude_code.api_request"

-- | Another event Claude Code exports, which holds no request's counts.
otherEvent :: ByteString
otherEvent = record "claude_code.tool_result"

record :: ByteString -> ByteString
record body =
    "{\"resourceLogs\":[{\"scopeLogs\":[{\"logRecords\":[{\"timeUnixNano\":\"1797451137896000000\",\
    \\"body\":{\"stringValue\":\""
        <> body
        <> "\"},\"attributes\":[\
           \{\"key\":\"session.id\",\"value\":{\"stringValue\":\"f9e3dddf-28a3-4322-807d-48c82d520706\"}},\
           \{\"key\":\"model\",\"value\":{\"stringValue\":\"claude-opus-4-5\"}},\
           \{\"key\":\"input_tokens\",\"value\":{\"intValue\":10}},\
           \{\"key\":\"output_tokens\",\"value\":{\"intValue\":20}},\
           \{\"key\":\"cache_read_tokens\",\"value\":{\"intValue\":50}},\
           \{\"key\":\"cache_creation_tokens\",\"value\":{\"intValue\":40}},\
           \{\"key\":\"request_id\",\"value\":{\"stringValue\":\"req_011CVe2e\"}}]}]}]}]}"

opened :: Int -> IO Socket.Socket
opened port = do
    sock <- socket AF_INET Stream defaultProtocol
    connect
        sock
        (SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1)))
        `onException` close sock
    pure sock
