-- | The ticket file (RFC 8259). It names variables and never holds their values.
module Processes.Relay.View.Ticket (ticketBytes, readTicket) where

import Control.Monad ((>=>))
import Data.Aeson (Value, decodeStrict, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Set qualified as Set
import Processes.Relay.Data.Derived.Backend (Command (..))
import Processes.Relay.Data.Derived.Environment (nameText)
import Processes.Relay.Data.Derived.Process (
    Process (..),
    StartTime (..),
    pidNumber,
    pidOf,
 )
import Processes.Relay.Data.Derived.Ticket (
    Ticket (..),
    launchNameText,
    parseLaunchName,
 )
import Processes.Relay.View.Backend (commandOf, nameOf)
import Shared.Stored.Artifact (pathText)
import Shared.Stored.Codec (named, nonBlankAt, pathOf, runIdOf)
import Shared.Stored.Id (runIdText)
import Shared.Stored.StepArtifact (nonBlankText)

ticketBytes :: Ticket -> ByteString
ticketBytes ticket =
    Lazy.toStrict . encode $
        object
            [ "name" .= launchNameText ticket.name
            , "run" .= runIdText ticket.run
            , "runFolder" .= pathText ticket.runFolder
            , "nextFolder" .= pathText ticket.nextFolder
            , "sessionName" .= nonBlankText ticket.sessionName
            , "command" .= (pathText ticket.command.program : ticket.command.arguments)
            , "sent" .= Set.map nameText ticket.sent
            , "old" .= object ["pid" .= pidNumber ticket.old.pid, "start" .= start]
            ]
  where
    StartTime start = ticket.old.start

-- | Nothing when it is no ticket: read it whole before the claim.
readTicket :: ByteString -> Maybe Ticket
readTicket = decodeStrict >=> parseMaybe ticketOf

ticketOf :: Value -> Parser Ticket
ticketOf = withObject "ticket" $ \obj ->
    Ticket
        <$> (obj .: "name" >>= named "launch name" parseLaunchName)
        <*> (obj .: "run" >>= runIdOf)
        <*> (obj .: "runFolder" >>= pathOf)
        <*> (obj .: "nextFolder" >>= pathOf)
        <*> nonBlankAt "sessionName" obj
        <*> (obj .: "command" >>= commandOf)
        <*> (Set.fromList <$> (obj .: "sent" >>= traverse nameOf))
        <*> (obj .: "old" >>= processOf)

processOf :: Value -> Parser Process
processOf = withObject "process" $ \obj ->
    Process
        <$> (obj .: "pid" >>= maybe (fail "no process id") pure . pidOf)
        <*> (StartTime <$> obj .: "start")
