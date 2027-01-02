{- | The command line of the terminal app HERDR, as version 0.9.5 answers. It
prints the JSON of its socket.

A vendor exception (.claude/rules/agents-kernel.md), as
"Processes.Relay.View.Herdr" is.
-}
module Processes.Factory.View.Herdr (
    listPanes,
    processesOf,
    getPane,
    createTab,
    runIn,
    readPanes,
    readPane,
    readHere,
    readRoot,
    isPaneGone,
) where

import Data.Aeson (Object, decodeStrict, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Factory.Data.Derived.Found
import Processes.Relay.Api (
    Command,
    ErrorCode (PaneNotFound),
    PaneId (..),
    WorkspaceId (..),
    codeOf,
    commandWords,
    pidOf,
 )
import Shared.Stored.Artifact (AbsPath, pathText)
import Shared.Stored.Codec (nonBlankAt)
import Shared.Stored.StepArtifact (nonBlankText)

listPanes :: [Text]
listPanes = ["pane", "list"]

processesOf :: PaneId -> [Text]
processesOf (PaneId pane) = ["pane", "process-info", "--pane", nonBlankText pane]

getPane :: Text -> [Text]
getPane pane = ["pane", "get", pane]

createTab :: WorkspaceId -> AbsPath -> Text -> [Text]
createTab (WorkspaceId workspace) folder label =
    [ "tab"
    , "create"
    , "--workspace"
    , nonBlankText workspace
    , "--cwd"
    , pathText folder
    , "--label"
    , label
    , "--no-focus"
    ]

{- | Typed into the pane's shell. A clean end closes the tab, and a failure stays
on its screen.
-}
runIn :: PaneId -> Command -> [Text]
runIn (PaneId pane) command =
    [ "pane"
    , "run"
    , nonBlankText pane
    , Text.unwords (map quoted (commandWords command)) <> " && exit"
    ]
  where
    quoted word = "'" <> Text.replace "'" "'\\''" word <> "'"

readPanes :: ByteString -> Maybe [PaneId]
readPanes = readResult $ \result -> result .: "panes" >>= traverse (withObject "pane" idOf)

-- | The inner Nothing: no program is in its foreground.
readPane :: ByteString -> Maybe (Maybe Pane)
readPane = readResult $ \result -> do
    info <- result .: "process_info"
    pane <- idOf info
    group <- info .:? "foreground_process_group_id"
    programs <-
        catMaybes <$> (info .:? "foreground_processes" .!= [] >>= traverse programOf)
    pure ((\group' -> Pane {pane, group = group', programs}) <$> (pidOf =<< group))
  where
    programOf = withObject "process" $ \obj -> do
        pid <- obj .: "pid"
        argv <- obj .:? "argv" .!= []
        folder <- obj .:? "cwd"
        pure ((\pid' -> Program {pid = pid', argv, folder}) <$> pidOf pid)

-- | The caller's pane now, and its workspace: the user may have moved it.
readHere :: ByteString -> Maybe (PaneId, WorkspaceId)
readHere = readResult $ \result -> do
    pane <- result .: "pane"
    (,) <$> idOf pane <*> (WorkspaceId <$> nonBlankAt "workspace_id" pane)

-- | The pane of a new tab.
readRoot :: ByteString -> Maybe PaneId
readRoot = readResult $ \result -> result .: "root_pane" >>= idOf

-- | Given its errors: a pane can close between two looks.
isPaneGone :: ByteString -> Bool
isPaneGone errors = fmap codeOf (parseMaybe code =<< decodeStrict errors) == Just PaneNotFound
  where
    code = withObject "answer" $ \obj -> obj .: "error" >>= (.: "code")

readResult :: (Object -> Parser a) -> ByteString -> Maybe a
readResult parser line = parseMaybe answer =<< decodeStrict line
  where
    answer = withObject "answer" $ \obj -> obj .: "result" >>= parser

idOf :: Object -> Parser PaneId
idOf obj = PaneId <$> nonBlankAt "pane_id" obj
