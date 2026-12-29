{- | Which run an agent works in, whatever directory its hooks fire in (#402).
A subagent's hooks fire in its spawner's directory, not in the worktree its run
is at, so each hook first reads the agent's binding to its run:

@
<root>/<session>/main                       the session's own agent
<root>/<session>/<agent id>                 a subagent
<root>/<session>/handback-<agent id>.json   a hand-back seen before its agent was bound or linked to its span
<root>/<session>/stop-<agent id>.json       a stop seen before its agent was linked to its span
<root>/<session>/span-<agent id>            the span of the agent: its run, and its span_started seq
<root>/<session>/lead-<main|agent id>       the lead skill an agent began (@engineer@)
<root>/<session>/led-<main|agent id>        the run an agent's own @state init@ bound it to
<root>/<session>/goal-<main|agent id>       the goal typed with a lead skill, until its run logs it
<root>/<session>/model-<main|agent id>      the model the session started with, for its run's bind to log
@

The root is @$XDG_STATE_HOME/state/bindings@. A binding's text is the run
id alone, the @run <id>@ line @state init@ prints, so init's output and the
store share one codec: the run store places the run at its worktree. An
agent binds itself by its @state init@; a worker, which never inits, is bound
by its spawner's hook to the spawner's run.
-}
module Processes.Hooks.Logic.Binding (
    renderBinding,
    parseBinding,
    bindingIn,
    AgentId (..),
    Key (..),
    Slot,
    storeRoot,
    slotOf,
    keyOf,
    bindingFile,
    stashFile,
    stopFile,
    SpanLink (..),
    spanLinkIn,
    renderSpanLink,
    spanFile,
    leadFile,
    ledFile,
    goalFile,
    modelFile,
    sessionDir,
    slottedAgents,
    Lookup (..),
    resolve,
    boundToOthers,
    runLines,
) where

import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.List (isPrefixOf)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Store.Path (stateHome)
import Processes.Hooks.Data.Derived.Call (Agent (..))
import Run.Event (Envelope (..), Event (..))
import Shared.Stored.Artifact (pathComponent)
import Shared.Stored.Id (
    AgentId (..),
    Key (..),
    RunId,
    SessionId (..),
    SpanId (..),
    parseRunId,
    runIdText,
 )
import Shared.Stored.Words (tshow)
import System.FilePath ((</>))
import Text.Read (readMaybe)

-- | @run <id>@: a binding's file, and the line @state init@ prints.
renderBinding :: RunId -> Text
renderBinding run = "run " <> runIdText run

-- | A line that is a whole binding, @run <id>@; any other line, one with more after the id too, is none.
parseBinding :: Text -> Maybe RunId
parseBinding line = case Text.stripPrefix "run " line of
    Just raw | not (Text.any isSpace raw) -> parseRunId raw
    _ -> Nothing

-- | The binding among a text's lines: a binding's file, or a successful @state init@'s output.
bindingIn :: Text -> Maybe RunId
bindingIn = listToMaybe . mapMaybe parseBinding . Text.lines

{- | A subagent's span: the run its spawner logged it in, and its id there.
Apart from its binding: an agent spawned outside a flow has a span but works
under no run's gates.
-}
data SpanLink = SpanLink {run :: RunId, spanId :: SpanId}
    deriving stock (Eq, Show)

-- | @span <run> <seq>@.
renderSpanLink :: SpanLink -> Text
renderSpanLink link =
    Text.unwords ["span", runIdText link.run, tshow link.spanId.spanSeq]

-- | The span link a span file's text holds; any other text holds none.
spanLinkIn :: Text -> Maybe SpanLink
spanLinkIn text = case Text.words text of
    ["span", rawRun, rawSeq] ->
        SpanLink <$> parseRunId rawRun <*> (SpanId <$> readMaybe (Text.unpack rawSeq))
    _ -> Nothing

-- | Where a key's files live: its session's directory and its own name there.
data Slot = Slot {dir :: FilePath, name :: FilePath}
    deriving stock (Eq, Show)

-- | The bindings' store's root, in 'stateHome'.
storeRoot :: Maybe FilePath -> Maybe FilePath -> Maybe FilePath
storeRoot xdgStateHome home = (</> "bindings") <$> stateHome xdgStateHome home

{- | A key's slot in its session, 'Nothing' when the session or the agent id
is no single path component: a binding is never written outside the store.
Claude Code's agent ids are hex, never @main@.
-}
slotOf :: FilePath -> SessionId -> Key -> Maybe Slot
slotOf root (SessionId session) key = Slot . (root </>) <$> pathComponent session <*> pathComponent keyName
  where
    keyName = case key of
        Main -> Text.pack mainName
        AgentKey agent -> agent.agentIdText

-- | Whose binding a call reads: a subagent's own, else the session's.
keyOf :: Maybe Agent -> Key
keyOf = \case
    Just Agent {agentId = Just agent} -> AgentKey agent
    -- The adapter gives a lead started as an agent (@--agent@) no agent at all.
    Just Agent {agentId = Nothing} -> Main
    Nothing -> Main

bindingFile :: Slot -> FilePath
bindingFile slot = slot.dir </> slot.name

stashFile :: Slot -> FilePath
stashFile slot = slot.dir </> (stashPrefix <> slot.name <> ".json")

stopFile :: Slot -> FilePath
stopFile slot = slot.dir </> (stopPrefix <> slot.name <> ".json")

-- | The agent's span ('SpanLink'), written by its spawner's hook once it knows the agent's id.
spanFile :: Slot -> FilePath
spanFile slot = slot.dir </> (spanPrefix <> slot.name)

-- | Marks a key a lead: holds the lead skill its agent began, so its writes wait for its run. Never removed.
leadFile :: Slot -> FilePath
leadFile slot = slot.dir </> (leadPrefix <> slot.name)

{- | Marks a key the lead of a run: holds the run id its own @state init@ bound
it to. A worker shares its spawner's binding, so only this tells the lead of
a child run from a worker in it. Never removed.
-}
ledFile :: Slot -> FilePath
ledFile slot = slot.dir </> (ledPrefix <> slot.name)

{- | The goal typed with a lead skill (@/engineer fix the build@), word for
word, until the bind of the agent's @state init@ logs it to the run and
removes it.
-}
goalFile :: Slot -> FilePath
goalFile slot = slot.dir </> (goalPrefix <> slot.name)

{- | The model the session's latest start asked for, as 'Processes.Hooks.View.Event.renderModel' writes
it: a harness starts the session before its @state init@ makes the run, so
the bind logs it ('Session'). A start that names none removes it. Kept past
the bind, as a later bind of the same session leads with the same model.
-}
modelFile :: Slot -> FilePath
modelFile slot = slot.dir </> (modelPrefix <> slot.name)

-- | The session's own agent's slot, and the prefixes of the files beside a slot.
mainName
    , stashPrefix
    , stopPrefix
    , spanPrefix
    , leadPrefix
    , ledPrefix
    , goalPrefix
    , modelPrefix ::
        FilePath
mainName = "main"
stashPrefix = "handback-"
stopPrefix = "stop-"
spanPrefix = "span-"
leadPrefix = "lead-"
ledPrefix = "led-"
goalPrefix = "goal-"
modelPrefix = "model-"

-- | The directory of a slot's session, whose names 'slottedAgents' reads.
sessionDir :: Slot -> FilePath
sessionDir slot = slot.dir

-- | The subagents with a slot, among the names in their session's directory: neither @main@ nor a file beside a slot.
slottedAgents :: [FilePath] -> [AgentId]
slottedAgents names =
    [ AgentId (Text.pack name)
    | name <- names
    , name /= mainName
    , not
        ( any
            (`isPrefixOf` name)
            [ stashPrefix
            , stopPrefix
            , spanPrefix
            , leadPrefix
            , ledPrefix
            , goalPrefix
            , modelPrefix
            ]
        )
    ]

-- | Where a hook finds the caller's run: the run it is bound to, or the run at the worktree a directory is in.
data Lookup = BoundRun RunId | RunAt FilePath
    deriving stock (Eq, Show)

{- | Where a hook finds the caller's run: the one it is bound to; with no
binding, the session's own agent's directory; an unbound subagent has none,
as its directory is its spawner's and may hold another run.
-}
resolve :: Key -> Maybe RunId -> FilePath -> Maybe Lookup
resolve key bound cwd = case (bound, key) of
    (Just run, _) -> Just (BoundRun run)
    (Nothing, Main) -> Just (RunAt cwd)
    (Nothing, AgentKey _) -> Nothing

-- | The spans these lines bind to an agent other than this one: theirs to keep.
boundToOthers :: (Foldable t) => Key -> t Envelope -> Set SpanId
boundToOthers key logged =
    Set.fromList
        [ spanId
        | e <- toList logged
        , OfEngine (SpanBound spanId bound) <- [e.event]
        , AgentKey bound /= key
        ]

-- | What init prints of its run: the verb and the run, then the binding line a hook parses ('Hook.bindOf').
runLines :: Text -> RunId -> Text
runLines verb run =
    Text.unlines [verb <> " " <> runIdText run, renderBinding run]
