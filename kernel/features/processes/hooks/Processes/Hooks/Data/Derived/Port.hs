-- | The port @state listener@ binds.
module Processes.Hooks.Data.Derived.Port (
    Port,
    portNumber,
    portText,
    defaultPort,
    parsePort,
    portRangeText,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word16)
import Shared.Stored.Words (tshow)
import Text.Read (readMaybe)

-- | A TCP port the listener binds, from 1: 0 asks the OS for any.
newtype Port = Port Word16
    deriving stock (Eq, Show)

portNumber :: Port -> Int
portNumber (Port n) = fromIntegral n

portText :: Port -> Text
portText = tshow . portNumber

-- | OTLP/HTTP's default port, which the exporter's endpoint names.
defaultPort :: Port
defaultPort = Port 4318

-- | A port from its decimal text, in 'portRangeText'.
parsePort :: Text -> Maybe Port
parsePort raw = case readMaybe (Text.unpack raw) :: Maybe Integer of
    Just n | n >= bound lowestPort, n <= bound highestPort -> Just (Port (fromIntegral n))
    _ -> Nothing
  where
    bound = toInteger . portNumber

-- | The ports 'parsePort' takes, as the help and its refusal name them.
portRangeText :: Text
portRangeText = portText lowestPort <> " to " <> portText highestPort

lowestPort, highestPort :: Port
lowestPort = Port 1
highestPort = Port maxBound
