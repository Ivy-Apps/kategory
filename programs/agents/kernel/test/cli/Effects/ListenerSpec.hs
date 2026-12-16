module Effects.ListenerSpec (spec) where

import Control.Exception (IOException, bracket, try)
import Data.Text qualified as Text
import Effects.Listener (bound)
import Network.Socket (
    Family (AF_INET),
    SockAddr (SockAddrInet),
    SocketType (Stream),
    close,
    defaultProtocol,
    getSocketName,
    socket,
    tupleToHostAddress,
 )
import Network.Socket qualified as Socket
import State.Cli.Listener (Port, parsePort)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "bound" $ do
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

-- | A port the OS had free a moment ago, as the listener's 'Port' and the socket's.
freePort :: IO (Port, Socket.PortNumber)
freePort = do
    number <- bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
        Socket.bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        Socket.socketPort sock
    maybe
        (fail "no free port")
        (pure . (,number))
        (parsePort (Text.pack (show number)))
