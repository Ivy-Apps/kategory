{- | The built @olog@'s @render@, @publish@, @serve@ and @save@, in a temp
@XDG_DATA_HOME@.
-}
module IoSpec (spec) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.List (sort, stripPrefix)
import Data.Word (Word8)
import Network.Socket (
    Family (AF_INET),
    SockAddr (SockAddrInet),
    SocketType (Stream),
    connect,
    defaultProtocol,
    socket,
    tupleToHostAddress,
 )
import Network.Socket qualified as Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Directory (
    copyFile,
    createDirectory,
    doesDirectoryExist,
    doesFileExist,
    getCurrentDirectory,
    listDirectory,
 )
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hGetLine)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (
    CreateProcess (..),
    StdStream (CreatePipe),
    cleanupProcess,
    createProcess,
    proc,
    readCreateProcessWithExitCode,
 )
import Test.Hspec (
    Spec,
    describe,
    it,
    runIO,
    shouldBe,
    shouldContain,
    shouldReturn,
 )

spec :: Spec
spec = describe "olog's files and server" $ do
    bin <- runIO (getEnv "OLOG_BIN")
    root <- runIO getCurrentDirectory
    let fixture = root </> "test/fixtures/08b-levels.d2"
        olog dataHome args = do
            env <- dataEnv dataHome
            readCreateProcessWithExitCode (proc bin args) {env = Just env} ""
        -- A temp data dir and a work dir holding the fixture as olog.d2.
        withOlog act =
            withSystemTempDirectory "olog" $ \tmp -> do
                let work = tmp </> "work"
                    run = olog (tmp </> "data")
                createDirectory work
                copyFile fixture (work </> "olog.d2")
                act tmp work run

    it "renders the same SVG twice" $ withOlog $ \_ work run -> do
        _ <- run ["render", work]
        svg <- ByteString.readFile (work </> "olog.svg")
        _ <- run ["render", work]
        ByteString.readFile (work </> "olog.svg") `shouldReturn` svg

    it "renders a PNG, silent, exit 0" $ withOlog $ \_ work run -> do
        out <- run ["render", work]
        png <- doesFileExist (work </> "olog.png")
        (out, png) `shouldBe` ((ExitSuccess, "", ""), True)

    forM_ leaks $ \(name, tail') -> do
        it ("refuses to render an olog with " <> name <> ", drawing nothing") $
            withOlog $ \_ work run -> do
                line <- appendLines work tail'
                (code, _, err) <- run ["render", work]
                files <- listDirectory work
                (code, takeWhile (/= ' ') err, files)
                    `shouldBe` (ExitFailure 1, work </> "olog.d2:" <> show line <> ":", ["olog.d2"])

        it ("refuses to publish an olog with " <> name <> ", publishing nothing") $
            withOlog $ \tmp work run -> do
                _ <- appendLines work tail'
                (code, _, _) <- run ["publish", "levels", work]
                published <- doesDirectoryExist (tmp </> "data/olog/levels")
                (code, published) `shouldBe` (ExitFailure 1, False)

    it "publishes the source and drawing alone" $ withOlog $ \tmp work run -> do
        writeFile (work </> "reading.md") "a note"
        _ <- run ["publish", "levels", work]
        sort <$> listDirectory (tmp </> "data/olog/levels")
            `shouldReturn` ["olog.d2", "olog.svg"]

    it "prints the published olog's URL path" $ withOlog $ \_ work run ->
        run ["publish", "levels", work]
            `shouldReturn` (ExitSuccess, "/olog/levels.svg\n", "")

    it "saves a published olog into a new dir" $ withOlog $ \tmp work run -> do
        _ <- run ["publish", "levels", work]
        out <- run ["save", "levels", tmp </> "docs/levels"]
        saved <- ByteString.readFile (tmp </> "docs/levels/olog.d2")
        source <- ByteString.readFile fixture
        files <- listDirectory (tmp </> "docs/levels")
        (out, saved == source, sort files)
            `shouldBe` ((ExitSuccess, "", ""), True, ["olog.d2", "olog.svg"])

    it "refuses to save an unpublished slug, exit 1" $ withOlog $ \tmp _ run -> do
        (code, _, err) <- run ["save", "nothing", tmp </> "out"]
        (code, take 6 err) `shouldBe` (ExitFailure 1, "olog: ")

    it "refuses a dir with no olog.d2, exit 1" $ withOlog $ \tmp _ run -> do
        (code, _, err) <- run ["render", tmp]
        (code, take 6 err) `shouldBe` (ExitFailure 1, "olog: ")

    it "refuses a bad slug as a usage error, exit 2" $ withOlog $ \_ work run -> do
        codes <-
            mapM
                (\slug -> (\(c, _, _) -> c) <$> run ["publish", slug, work])
                ["..", "a/b", "-a"]
        codes `shouldBe` replicate 3 (ExitFailure 2)

    it "serves the index and a published drawing on loopback" $ withOlog $ \tmp work run -> do
        _ <- run ["publish", "levels", work]
        svg <- ByteString.readFile (work </> "olog.svg")
        withServer bin tmp [] $ \host port -> do
            index <- get loopback port "/olog/"
            drawing <- get loopback port "/olog/levels.svg"
            -- 0.0.0.0 would answer on every loopback address.
            elsewhere <- try @IOException (get otherLoopback port "/olog/")
            host `shouldBe` "127.0.0.1"
            Char8.unpack index `shouldContain` "<a href=\"levels.svg\">levels</a>"
            Char8.unpack (fst (ByteString.breakSubstring "\r\n" drawing))
                `shouldBe` "HTTP/1.0 200 OK"
            snd (ByteString.breakSubstring "\r\n\r\n" drawing)
                `shouldBe` "\r\n\r\n" <> svg
            either (const "refused") Char8.unpack elsewhere `shouldBe` "refused"

    it "serves on the --host address only" $ withOlog $ \tmp _ _ ->
        withServer bin tmp ["--host", "127.0.0.2"] $ \host port -> do
            there <- get otherLoopback port "/olog/"
            elsewhere <- try @IOException (get loopback port "/olog/")
            host `shouldBe` "127.0.0.2"
            Char8.unpack (fst (ByteString.breakSubstring "\r\n" there))
                `shouldBe` "HTTP/1.0 200 OK"
            either (const "refused") Char8.unpack elsewhere `shouldBe` "refused"

{- | Tails that would make d2 read a local file into the SVG: an icon, one
hidden from a line-by-line reader by a block string, and an import.
-}
leaks :: [(String, ByteString.ByteString)]
leaks =
    [ ("an icon", "leak: \"a leak\" {class: type; icon: /etc/hostname}\n")
    ,
        ( "a block string hiding an icon"
        , "leak: \"a leak\" {class: type; near: |x top-center #}\n\
          \# |; icon: /etc/hostname}\n"
        )
    , ("an import", "leak: \"a leak\" {class: type; near: @leak}\n")
    ]

-- | The olog in @dir@ given these last lines. Returns the first one's number.
appendLines :: FilePath -> ByteString.ByteString -> IO Int
appendLines dir tail' = do
    let file = dir </> "olog.d2"
    before <- Char8.count '\n' <$> ByteString.readFile file
    ByteString.appendFile file tail'
    pure (before + 1)

-- | The caller's environment, its XDG_DATA_HOME this dir.
dataEnv :: FilePath -> IO [(String, String)]
dataEnv dataHome =
    (("XDG_DATA_HOME", dataHome) :) . filter ((/= "XDG_DATA_HOME") . fst)
        <$> getEnvironment

{- | The @olog@ at @bin@ serving on any free port with these extra
arguments, its store in @tmp@, given the host and port its first line names.
-}
withServer ::
    FilePath -> FilePath -> [String] -> (String -> Int -> IO a) -> IO a
withServer bin tmp args act = do
    env <- dataEnv (tmp </> "data")
    let server =
            (proc bin (["serve", "--port", "0"] <> args))
                { env = Just env
                , std_out = CreatePipe
                }
    bracket (createProcess server) cleanupProcess $ \case
        (_, Just out, _, _) -> do
            line <- hGetLine out
            case break (== ':') <$> stripPrefix "olog: serving http://" line of
                Just (host, ':' : rest) -> act host (read (takeWhile (/= '/') rest))
                _ -> fail ("olog serve said: " <> line)
        _ -> fail "olog serve has no stdout"

-- | Two loopback addresses: Linux routes all of 127.0.0.0/8 to @lo@.
loopback, otherLoopback :: (Word8, Word8, Word8, Word8)
loopback = (127, 0, 0, 1)
otherLoopback = (127, 0, 0, 2)

-- | One HTTP/1.0 GET, its whole response: the server closes.
get :: (Word8, Word8, Word8, Word8) -> Int -> String -> IO ByteString.ByteString
get address port path =
    bracket (socket AF_INET Stream defaultProtocol) Socket.close $ \sock -> do
        connect sock (SockAddrInet (fromIntegral port) (tupleToHostAddress address))
        sendAll sock (Char8.pack ("GET " <> path <> " HTTP/1.0\r\n\r\n"))
        readAll sock
  where
    readAll sock =
        recv sock 65536 >>= \case
            "" -> pure ""
            chunk -> (chunk <>) <$> readAll sock
