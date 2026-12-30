{- | The terminal app HERDR as a host: its variables, and the three methods of
its socket the relay needs. The socket has no formal standard. This is what
HERDR 0.9.5 answers.

A vendor exception (.claude/rules/agents-kernel.md): to open a tab the relay
has to speak the terminal app's own protocol. All of it that is no JSON-RPC is
here, so another app is another 'Host'.
-}
module Processes.Relay.View.Herdr (herdr) where

import Data.Aeson (Value (String), object, withObject, (.:), (.=))
import Data.Map.Strict qualified as Map
import Processes.Relay.Data.Derived.Answer (ErrorCode (..))
import Processes.Relay.Data.Derived.Backend (Command (..))
import Processes.Relay.Data.Derived.Environment (knownName, nameText)
import Processes.Relay.Data.Derived.Host (
    PaneId (..),
    Tab (..),
    Variables (..),
    WorkspaceId (..),
 )
import Processes.Relay.Data.Derived.Process (Pid, pidOf)
import Processes.Relay.View.Host (Host (..), Request (..))
import Shared.Stored.Artifact (pathText)
import Shared.Stored.Codec (nonBlankAt)
import Shared.Stored.StepArtifact (nonBlankText)

herdr :: Host
herdr =
    Host
        { variables =
            Variables
                { socket = knownName "HERDR_SOCKET_PATH"
                , pane = knownName "HERDR_PANE_ID"
                }
        , envelope = mempty
        , errorCode
        , rootPid
        , workspace
        , openTab
        }

errorCode :: Value -> Maybe ErrorCode
errorCode = \case
    String "pane_not_found" -> Just PaneNotFound
    String "workspace_not_found" -> Just WorkspaceNotFound
    String "layout_apply_failed" -> Just LayoutApplyFailed
    String "invalid_layout" -> Just InvalidLayout
    String "invalid_request" -> Just InvalidRequest
    String _ -> Just OtherCode
    _ -> Nothing

rootPid :: PaneId -> Request Pid
rootPid pane =
    Request
        { method = "pane.process_info"
        , params = ofPane pane
        , result = withObject "result" $ \result -> do
            info <- result .: "process_info"
            info .: "shell_pid" >>= maybe (fail "no process id") pure . pidOf
        }

workspace :: PaneId -> Request WorkspaceId
workspace pane =
    Request
        { method = "pane.get"
        , params = ofPane pane
        , result = withObject "result" $ \result ->
            WorkspaceId <$> (result .: "pane" >>= nonBlankAt "workspace_id")
        }

{- | A result does not prove that the program runs: HERDR also gives one when it
cannot start it. So none of the result is read. An error does prove that there
is no tab.
-}
openTab :: Tab -> Request ()
openTab tab =
    Request
        { method = "layout.apply"
        , params =
            object
                [ "workspace_id" .= nonBlankText space
                , "tab_label" .= tab.label
                , "focus" .= False
                , "root"
                    .= object
                        [ "type" .= String "pane"
                        , "label" .= tab.label
                        , "cwd" .= pathText tab.folder
                        , "command"
                            .= (pathText tab.command.program : tab.command.arguments)
                        , "env" .= Map.mapKeys nameText tab.environment
                        ]
                ]
        , result = const (pure ())
        }
  where
    WorkspaceId space = tab.workspace

ofPane :: PaneId -> Value
ofPane (PaneId pane) = object ["pane_id" .= nonBlankText pane]
