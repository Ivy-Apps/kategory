-- | The hooks' own command line and the command that serves the listener: their arguments and help.
module Processes.Hooks.View.Command (
    hookInfo,
    listenerInfo,
) where

import Control.Applicative (optional, (<**>))
import Data.Text (Text)
import Data.Text qualified as Text
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Processes.Hooks.Data.Derived.HookName (HookName, hookName, hookPurpose)
import Processes.Hooks.Data.Derived.Port (
    Port,
    defaultPort,
    parsePort,
    portRangeText,
    portText,
 )
import Shared.Arguments (parsedOr, textOption)
import Shared.Console (Failure)

-- | @state-hook@'s grammar: a subcommand per hook.
hookInfo :: ParserInfo HookName
hookInfo =
    Optparse.info
        ( Optparse.hsubparser (foldMap hookCommand [minBound .. maxBound])
            <**> Optparse.helper
        )
        (Optparse.progDesc "One hook event on stdin, its reply on stdout.")
  where
    hookCommand name =
        Optparse.command
            (Text.unpack (hookName name))
            (Optparse.info (pure name) (Optparse.progDesc (Text.unpack (hookPurpose name))))

-- | @state listener@: the port it serves.
listenerInfo :: ParserInfo (Either Failure Port)
listenerInfo =
    Optparse.info
        ( maybe (Right defaultPort) (portOf)
            <$> optional
                ( textOption
                    "port"
                    "<port>"
                    ( "the port, "
                        <> Text.unpack portRangeText
                        <> "; else "
                        <> Text.unpack (portText defaultPort)
                        <> ", OTLP/HTTP's"
                    )
                )
        )
        ( Optparse.progDesc
            "Serve OTLP/HTTP JSON logs on 127.0.0.1, storing each model request as a usage row"
        )

portOf :: Text -> Either Failure Port
portOf raw = parsedOr ("--port " <> raw) ("a port is " <> portRangeText) (parsePort raw)
