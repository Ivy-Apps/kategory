-- | What the specs of both HERDR apps ask, and how they read what was sent.
module Processes.Relay.Testlib.HostRequests (tabIn, sent, json) where

import Data.Aeson (Value, decodeStrict)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Map.Strict qualified as Map
import Processes.Relay.Data.Derived.Backend (Command (..))
import Processes.Relay.Data.Derived.Environment (knownName)
import Processes.Relay.Data.Derived.Host (Tab (..), WorkspaceId)
import Processes.Relay.View.Host (Host, Request, requestLine)
import Shared.Testlib.Spelled (absolutePath)

tabIn :: WorkspaceId -> Tab
tabIn workspace =
    Tab
        { workspace
        , label = "relay 2"
        , folder = absolutePath "/work"
        , command = Command {program = absolutePath "/bin/prog", arguments = ["arg"]}
        , environment =
            Map.fromList [(knownName "OURS", "two\nlines"), (knownName "EMPTY", "")]
        }

-- | Each line sent, read back.
sent :: Host -> Request a -> [Maybe Value]
sent host = map decodeStrict . Char8.lines . requestLine host

-- | One line that holds this.
json :: ByteString -> [Maybe Value]
json text = [decodeStrict text]
