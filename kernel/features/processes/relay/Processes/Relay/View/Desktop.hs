{- | The desktop app HERDR as a host: the two methods of its core's socket the
relay needs, in JSON-RPC 2.0. This is what herdr-core 0.1.23 answers.

A vendor exception (.claude/rules/agents-kernel.md), as "Processes.Relay.View.Herdr"
is for the terminal app: all the relay knows of this app's protocol is here. The
variables of its tabs are in "Processes.Relay.Logic.Carried".
-}
module Processes.Relay.View.Desktop (desktop) where

import Control.Monad ((>=>))
import Data.Aeson (Key, Value (String), object, withObject, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Processes.Relay.Data.Derived.Answer (ErrorCode (..), codeOf)
import Processes.Relay.Data.Derived.Backend (commandWords)
import Processes.Relay.Data.Derived.Environment (nameText)
import Processes.Relay.Data.Derived.Host (
    PaneId (..),
    Tab (..),
    WorkspaceId (..),
 )
import Processes.Relay.Data.Derived.Process (Pid)
import Processes.Relay.View.Host (Host (..), Request (..), pidAt)
import Shared.Stored.Artifact (pathText)
import Shared.Stored.Codec (nonBlankAt)
import Shared.Stored.StepArtifact (nonBlankText)

desktop :: Host
desktop =
    Host
        { envelope = "jsonrpc" .= String "2.0"
        , errorCode
        , rootPid
        , workspace
        , openTab
        }

-- | The word is in @data.kind@, HERDR's own part: @code@ is a number for many.
errorCode :: Value -> Maybe ErrorCode
errorCode = fmap kindOf . parseMaybe (withObject "error" $ (.: "data") >=> (.: "kind"))

{- | @not_found@ is for any missing thing. The relay asks by id for its terminal
only, so it is the pane.
-}
kindOf :: Text -> ErrorCode
kindOf = \case
    "not_found" -> PaneNotFound
    kind -> codeOf kind

{- | A terminal that ended keeps its old process id. No check of its @state@: that
id is not above the relay, so the variables read as leaked, as they are.
-}
rootPid :: PaneId -> Request Pid
rootPid pane =
    Request
        { method = "terminal.get"
        , params = ofPane pane
        , result = withObject "result" (pidAt "pid")
        }

-- | Unreadable for a terminal that is in no space: it has no such label.
workspace :: PaneId -> Request WorkspaceId
workspace pane =
    Request
        { method = "terminal.get"
        , params = ofPane pane
        , result = withObject "result" $ \result ->
            WorkspaceId <$> (result .: "labels" >>= nonBlankAt spaceLabel)
        }

{- | An error does not prove that no tab started: @unavailable@ and @spawn_failed@
can come after the start. Only the ticket tells.

The label of the tab is not sent. HERDR shows the title the program sets, and a
@name@ has to be unique and short, so it could refuse the tab.
-}
openTab :: Tab -> Request ()
openTab tab =
    Request
        { method = "terminal.run"
        , params =
            object
                [ "argv" .= commandWords tab.command
                , "cwd" .= pathText tab.folder
                , "env" .= Map.mapKeys nameText tab.environment
                , "labels" .= object [spaceLabel .= nonBlankText space]
                , -- The new tab must outlive the old one.
                  "no_parent" .= True
                ]
        , result = const (pure ())
        }
  where
    WorkspaceId space = tab.workspace

-- | One key with a dot, not a nested object.
spaceLabel :: Key
spaceLabel = "herdr.space"

ofPane :: PaneId -> Value
ofPane (PaneId terminal) = object ["terminal" .= nonBlankText terminal]
