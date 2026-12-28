module Processes.Hooks.Effects.ListenerSpec (spec) where

import App.Store.Log (appendedIO)
import Control.Exception (IOException, bracket, try)
import Data.Text qualified as Text
import Effectful (runEff)
import Engine.Store.Effects.Impl.Connection (Durability (Unsynced))
import Network.Socket (
    SockAddr (SockAddrInet),
    close,
    getSocketName,
    tupleToHostAddress,
 )
import Network.Socket qualified as Socket
import Processes.Hooks.Effects.Impl.Listener (bound, runListenerIO)
import Processes.Hooks.Effects.Listener (Ended (..), listen)
import Processes.Hooks.Workflows.Listener (Port, parsePort)
import Shared.Testlib.FreePort qualified as FreePort
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = do
    describe "listen" $
        it "stops as idled once no request came for its idle wait" $ do
            (port, _) <- freePort
            runEff (runListenerIO (appendedIO Unsynced) 0.05 (listen port)) >>= \case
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

-- | A port the OS had free a moment ago, as the listener's 'Port' and the socket's.
freePort :: IO (Port, Socket.PortNumber)
freePort = do
    number <- FreePort.freePort
    maybe
        (fail "no free port")
        (pure . (,number))
        (parsePort (Text.pack (show number)))
