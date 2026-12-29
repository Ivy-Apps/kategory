-- | A loopback port for the specs that listen on one.
module Shared.Testlib.FreePort (freePort) where

import Control.Exception (bracket)
import Network.Socket (
    Family (AF_INET),
    PortNumber,
    SockAddr (SockAddrInet),
    SocketType (Stream),
    bind,
    close,
    defaultProtocol,
    socket,
    socketPort,
    tupleToHostAddress,
 )

-- | A port on 127.0.0.1 the OS had free a moment ago.
freePort :: IO PortNumber
freePort = bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
    bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
    socketPort sock
