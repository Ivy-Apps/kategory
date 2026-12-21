{- | The built @olog@'s @render@, @publish@, @serve@ and @save@, in a temp
@XDG_DATA_HOME@.
-}
module IoSpec (spec) where

import Control.Exception (bracket)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.List (sort, stripPrefix)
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
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldContain)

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

    it "renders the same SVG twice, and a PNG" $ withOlog $ \_ work run -> do
        first <- run ["render", work]
        svg <- ByteString.readFile (work </> "olog.svg")
        second <- run ["render", work]
        again <- ByteString.readFile (work </> "olog.svg")
        png <- doesFileExist (work </> "olog.png")
        (first, second, svg == again, png)
            `shouldBe` ((ExitSuccess, "", ""), (ExitSuccess, "", ""), True, True)

    it "publishes the source and drawing alone, and prints the URL path" $
        withOlog $ \tmp work run -> do
            writeFile (work </> "reading.md") "a note"
            out <- run ["publish", "levels", work]
            files <- listDirectory (tmp </> "data/olog/levels")
            (out, sort files)
                `shouldBe` ((ExitSuccess, "/olog/levels.svg\n", ""), ["olog.d2", "olog.svg"])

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

    it "serves the index and a published drawing" $ withOlog $ \tmp work run -> do
        _ <- run ["publish", "levels", work]
        svg <- ByteString.readFile (work </> "olog.svg")
        env <- dataEnv (tmp </> "data")
        let server = (proc bin ["serve", "--port", "0"]) {env = Just env, std_out = CreatePipe}
        bracket (createProcess server) cleanupProcess $ \case
            (_, Just out, _, _) -> do
                line <- hGetLine out
                case read <$> stripPrefix "olog: serving /olog/ on port " line of
                    Nothing -> fail ("olog serve said: " <> line)
                    Just port -> do
                        index <- get port "/olog/"
                        drawing <- get port "/olog/levels.svg"
                        Char8.unpack index `shouldContain` "<a href=\"levels.svg\">levels</a>"
                        Char8.unpack (fst (ByteString.breakSubstring "\r\n" drawing))
                            `shouldBe` "HTTP/1.0 200 OK"
                        snd (ByteString.breakSubstring "\r\n\r\n" drawing)
                            `shouldBe` "\r\n\r\n" <> svg
            _ -> fail "olog serve has no stdout"

-- | The caller's environment, its XDG_DATA_HOME this dir.
dataEnv :: FilePath -> IO [(String, String)]
dataEnv dataHome =
    (("XDG_DATA_HOME", dataHome) :) . filter ((/= "XDG_DATA_HOME") . fst)
        <$> getEnvironment

-- | One HTTP/1.0 GET on localhost, its whole response: the server closes.
get :: Int -> String -> IO ByteString.ByteString
get port path =
    bracket (socket AF_INET Stream defaultProtocol) Socket.close $ \sock -> do
        connect
            sock
            (SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1)))
        sendAll sock (Char8.pack ("GET " <> path <> " HTTP/1.0\r\n\r\n"))
        readAll sock
  where
    readAll sock =
        recv sock 65536 >>= \case
            "" -> pure ""
            chunk -> (chunk <>) <$> readAll sock
