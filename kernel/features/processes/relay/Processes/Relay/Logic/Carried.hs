{- | Which variables of the old agent reach the next one. The relay sends them to
HERDR, whose tab adds them to the environment of its own server.

Both HERDR apps are meant, the terminal and the desktop one (@HC_@).

A vendor exception (.claude/rules/agents-kernel.md): it names HERDR's own
variables, as the tab's values of those must win.
-}
module Processes.Relay.Logic.Carried (
    Carried (..),
    carried,
    forAgent,
    tabVariables,
) where

import Data.ByteString (ByteString)
import Data.Either (partitionEithers)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Processes.Relay.Data.Derived.Environment (
    Name,
    RawEnvironment,
    knownName,
    nameBytes,
    parseName,
    utf8Text,
 )
import Processes.Relay.Data.Derived.Host (App (..), Variables (..))
import Shared.Show (quoted)

data Carried = Carried
    { kept :: Map Name Text
    , leftOut :: [Text]
    -- ^ The names JSON cannot carry, or whose value it cannot, quoted for a log.
    }
    deriving stock (Eq, Show)

{- | What the old side sends, given the names the backend drops. The rest passes
unchanged, so doing it twice equals doing it once.
-}
carried :: Set Name -> RawEnvironment -> Carried
carried backendDrops environment = Carried {kept = Map.fromList sent, leftOut}
  where
    (leftOut, sent) = partitionEithers (mapMaybe (sorted drops) environment)
    drops = backendDrops <> tabNames <> terminalNames

{- | What the new tab gives its agent: the names sent, and HERDR's own for this
tab. Every other name came from HERDR's server, where a variable the user has
since unset may live on.
-}
forAgent :: Set Name -> RawEnvironment -> RawEnvironment
forAgent sent = filter ((`Set.member` wanted) . fst)
  where
    wanted = Set.map nameBytes (sent <> tabNames)

-- | Nothing for a variable to drop, Left for one that is left out.
sorted ::
    Set Name -> (ByteString, ByteString) -> Maybe (Either Text (Name, Text))
sorted drops (rawName, rawValue) =
    case (parseName =<< utf8Text rawName, utf8Text rawValue) of
        (Just name, _) | Set.member name drops -> Nothing
        (Just name, Just value)
            | diesWithItsShell name value -> Nothing
            | otherwise -> Just (Right (name, value))
        _ -> Just (Left (quoted (decodeUtf8Lenient rawName)))

{- | Whether it is a temp folder that Nix removes when the old shell closes:
@nix-shell.XXXXXX@ of @nix develop@, @nix-shell-<pid>-<n>@ of @nix-shell@.
-}
diesWithItsShell :: Name -> Text -> Bool
diesWithItsShell name value =
    Set.member name tempNames
        && any ("nix-shell" `Text.isPrefixOf`) (Text.splitOn "/" value)

-- | The five names a Nix shell points at its temp folder.
tempNames :: Set Name
tempNames = names ["NIX_BUILD_TOP", "TEMP", "TEMPDIR", "TMP", "TMPDIR"]

{- | What HERDR sets in a tab of its own. The old tab's are not sent, as they
would win over the new tab's.
-}
tabNames :: Set Name
tabNames =
    foldMap (ofApp . tabVariables) [minBound ..]
        <> names
            [ "COLORTERM"
            , "HC_SCOPE"
            , "HC_SESSION"
            , "HERDR_BIN_PATH"
            , "HERDR_ENV"
            , "HERDR_TAB_ID"
            , "HERDR_WORKSPACE_ID"
            , "TERM"
            , "TERM_PROGRAM"
            , "TERM_PROGRAM_VERSION"
            ]
  where
    ofApp variables = Set.fromList [variables.socket, variables.pane]

-- | The two of 'tabNames' that tell the relay which tab it is in.
tabVariables :: App -> Variables
tabVariables = \case
    TerminalApp ->
        Variables
            { socket = knownName "HERDR_SOCKET_PATH"
            , pane = knownName "HERDR_PANE_ID"
            }
    DesktopApp ->
        Variables
            { socket = knownName "HC_TERMINAL_SOCKET"
            , pane = knownName "HC_TERMINAL_ID"
            }

{- | What else is true of the old terminal or shell only. Exact names: a prefix
such as TERM would take the user's TERMINFO_DIRS too.

Three are of the desktop app: @HC_SOCKET@ may name another core, @HC_RUNTIME@
marks a process as never cleaned up, and with @OSC7577_TOKEN@ a program can ask
HERDR to run it again.
-}
terminalNames :: Set Name
terminalNames =
    names
        [ "COLUMNS"
        , "HC_RUNTIME"
        , "HC_SOCKET"
        , "HERDR_AGENT"
        , "ITERM_SESSION_ID"
        , "KITTY_WINDOW_ID"
        , "LC_TERMINAL"
        , "LC_TERMINAL_VERSION"
        , "LINES"
        , "OLDPWD"
        , "OSC7577_TOKEN"
        , "PWD"
        , "SHLVL"
        , "STY"
        , "TMUX"
        , "TMUX_PANE"
        , "WEZTERM_PANE"
        , "WT_SESSION"
        , "ZELLIJ"
        , "ZELLIJ_PANE_ID"
        , "ZELLIJ_SESSION_NAME"
        , "_"
        ]

names :: [Text] -> Set Name
names = Set.fromList . map knownName
