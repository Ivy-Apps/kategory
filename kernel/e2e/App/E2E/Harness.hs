{- | The harness of the e2e specs on the built @state@ binary (@$STATE_BIN@):
each runs in a temp worktree on branch @feat@, whose base @main@ is pushed to a
bare origin, with a scripted @gh@ first on PATH. The calls of the binaries, the
hook payloads and the store reads the specs share.
-}
module App.E2E.Harness (
    stateSpec,
    Ran (..),
    state,
    stateIn,
    hook,
    called,
    ruleOn,
    hooked,
    sessionStart,
    sessionFrom,
    sessionIn,
    handedBack,
    implementerBack,
    reportedBack,
    reportedBy,
    stoppedWith,
    stoppedSaying,
    stoppedAfter,
    stoppedRequesting,
    erredWith,
    sessionEndedFor,
    spanEvents,
    eventsOf,
    field,
    worker,
    workerPrompted,
    spawned,
    spawnedWith,
    spawnedAs,
    spawnedDenied,
    spawnCall,
    spawnResult,
    spawnBound,
    initBound,
    leadRun,
    ranShell,
    ranShellIn,
    leadCalled,
    boundGoalRun,
    resumedBy,
    commandInput,
    calledShell,
    loggedTypes,
    column,
    dumped,
    dumpOf,
    runOf,
    sqlLoaded,
    storeOf,
    appendByHand,
    appendLast,
    replaceByHand,
    storedRows,
    OlderEvent (..),
    olderOf,
    olderEvent,
    itemStarted,
    prSeen,
    shouldReturnContaining,
    ranIn,
    typed,
    typedWith,
    edited,
    startedAs,
    agentStarted,
    replyField,
    transcriptOf,
    hookEvent,
    mentions,
    logLines,
    storedBrief,
    succeeded,
    startedRun,
    goalRun,
    startedIn,
    runStarted,
    shellLine,
    worktree,
    cLocale,
    worktreeAt,
    originNamed,
    recorded,
    prUrl,
    prUrlString,
    pullUrl,
    ciAwaited,
    pullRequest,
    pullRequestInto,
    Repo (..),
    exporting,
    writeExecutable,
    liveJson,
    commitLine,
    git,
    gitOut,
    revision,
    topLevel,
    keysUrl,
) where

import App.Testlib.World (ready)
import Control.Monad (void, (<=<))
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple qualified as SQLite
import Processes.Chief.Logic.LiveSessions (
    Activity (..),
    LiveSession (..),
    LiveSessions (..),
 )
import Shared.Show (jsonText)
import Shared.Stored.Artifact (absPathText)
import Shared.Stored.Id (SessionId (..))
import System.Directory (
    createDirectory,
    createDirectoryIfMissing,
    findExecutable,
    getPermissions,
    setOwnerExecutable,
    setPermissions,
 )
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (
    Spec,
    SpecWith,
    around,
    describe,
    expectationFailure,
    runIO,
    shouldContain,
 )

{- | The e2e specs' one setup: the label each scenario's path starts with, the
binaries under test from @$STATE_BIN@ and @$STATE_HOOK_BIN@, and a fresh 'Repo'
around each example.
-}
stateSpec :: (FilePath -> FilePath -> SpecWith Repo) -> Spec
stateSpec scenarios = describe "the state binary" $ do
    bin <- runIO (getEnv "STATE_BIN")
    hookBin <- runIO (getEnv "STATE_HOOK_BIN")
    around withRepo (scenarios bin hookBin)

-- | One call of the binary: its exit code and its output, line by line.
data Ran = Ran {code :: Int, out :: [Text], err :: [Text]}

state :: FilePath -> Repo -> [String] -> IO Ran
state bin repo = stateIn bin repo ""

{- | Every call's store is a throwaway temp one, so it skips the fsyncs that
would cost each call ~4ms.
-}
stateIn :: FilePath -> Repo -> String -> [String] -> IO Ran
stateIn bin repo stdin argv =
    ranOf
        <$> readCreateProcessWithExitCode
            (proc bin ("--store-durability" : "unsynced" : argv))
                { cwd = Just repo.work
                , env = Just repo.env
                }
            stdin

-- | What the process's exit code and output say of the call.
ranOf :: (ExitCode, String, String) -> Ran
ranOf (exit, out, err) = Ran code (linesOf out) (linesOf err)
  where
    code = case exit of
        ExitSuccess -> 0
        ExitFailure n -> n
    linesOf = Text.lines . Text.pack

-- | One @state-hook <name>@ call, fed the hook event on stdin.
hook :: FilePath -> Repo -> String -> String -> IO Ran
hook bin repo name stdin = stateIn bin repo stdin [name]

-- | What a @state@ call that must succeed printed.
called :: FilePath -> Repo -> [String] -> IO [Text]
called bin repo = succeeded <=< state bin repo

-- | What this hook, which must succeed, printed on the event.
hooked :: FilePath -> Repo -> String -> String -> IO [Text]
hooked hookBin repo name = succeeded <=< hook hookBin repo name

sessionStart :: Repo -> String
sessionStart = sessionFrom "startup"

-- | The lead's session starting for this reason: startup, resume, compact or clear.
sessionFrom :: Text -> Repo -> String
sessionFrom = sessionIn "s1"

-- | 'sessionFrom' in this session.
sessionIn :: Text -> Text -> Repo -> String
sessionIn session source repo =
    hookEventIn
        session
        repo
        Null
        [ "event" .= String "sessionStart"
        , "source" .= String source
        , "request_model" .= Null
        ]

-- | A subagent of this role hands back @READY@.
handedBack :: Repo -> Text -> String
handedBack repo role = reportedBack repo role (ready "")

-- | Implementer @i1@ hands back @READY@: its id apart from @a1@, a researcher the drives spawn.
implementerBack :: Repo -> String
implementerBack repo = reportedBy repo (worker "i1" "implementer") (ready "")

-- | A subagent of this role hands back this message.
reportedBack :: Repo -> Text -> Text -> String
reportedBack repo role = reportedBy repo (worker "a1" role)

-- | This subagent hands back this message, its hook firing in the repo's worktree.
reportedBy :: Repo -> Value -> Text -> String
reportedBy repo agent message =
    hookEvent
        repo
        agent
        (beforeTool "handback" Null (object ["message" .= String message]))

-- | This agent stops, these agents running in its session.
stoppedWith :: Repo -> Value -> [Text] -> String
stoppedWith repo agent running = stoppedSaying repo agent running Null

-- | 'stoppedWith', the agent leaving this closing message (@Null@: none).
stoppedSaying :: Repo -> Value -> [Text] -> Value -> String
stoppedSaying repo agent running message = stoppedAfter repo agent running message []

-- | 'stoppedSaying', after these watchdog waits in its last turn.
stoppedAfter :: Repo -> Value -> [Text] -> Value -> [Value] -> String
stoppedAfter repo agent running message waits =
    hookEvent
        repo
        agent
        [ "event" .= String "agentStop"
        , "running" .= running
        , "final_message" .= message
        , "waits" .= waits
        ]

-- | This agent (the lead: @Null@) stops, having made these model requests.
stoppedRequesting :: Repo -> Value -> [Value] -> String
stoppedRequesting repo agent requests =
    hookEvent
        repo
        agent
        [ "event" .= String "agentStop"
        , "running" .= ([] :: [Text])
        , "final_message" .= Null
        , "waits" .= ([] :: [Value])
        , "requests" .= requests
        ]

-- | This agent's request failing for good, of this neutral kind, with this text.
erredWith :: Repo -> Value -> Text -> Text -> String
erredWith repo agent kind detail =
    hookEvent
        repo
        agent
        ["event" .= String "agentError", "error_type" .= kind, "detail" .= detail]

-- | The session ending for this neutral reason, its lead's context peak 180000 tokens.
sessionEndedFor :: Repo -> Text -> String
sessionEndedFor repo reason =
    hookEvent
        repo
        Null
        [ "event" .= String "sessionEnded"
        , "reason" .= reason
        , "context_peak_tokens" .= (180000 :: Int)
        ]

-- | The run's span events, each its type and payload, in log order.
spanEvents :: Repo -> Text -> IO [(Text, Value)]
spanEvents = eventsOf ["span_started", "span_ended"]

-- | The run's events of these types, each its type and payload, in log order.
eventsOf :: [Text] -> Repo -> Text -> IO [(Text, Value)]
eventsOf kinds repo run = do
    rows <- storedRows repo run
    pure
        [ (kind, payload)
        | (_, _, kind, _, _, _, _, raw) <- rows
        , kind `elem` kinds
        , Just payload <- [Aeson.decodeStrictText raw]
        ]

-- | A key of a JSON object; none of any other value.
field :: Aeson.Key -> Value -> Maybe Value
field key = \case
    Object fields -> KeyMap.lookup key fields
    _ -> Nothing

-- | A subagent, by its id and role, as the hook payload names it.
worker :: Text -> Text -> Value
worker agentId role = object ["id" .= agentId, "role" .= role]

-- | 'worker', its hook naming the prompt it was spawned with, as the Claude Code adapter sends it.
workerPrompted :: Text -> Text -> Text -> Value
workerPrompted agentId role prompt = object ["id" .= agentId, "role" .= role, "prompt" .= prompt]

-- | The lead spawns a subagent @a1@ of this role.
spawned :: Repo -> Text -> String
spawned repo role = spawnedAs repo Null role "a1"

-- | The lead spawns a subagent of this role that will be this child, with this prompt.
spawnedWith :: Repo -> Text -> Text -> Text -> String
spawnedWith repo role child prompt = hookEvent repo Null (spawnFields role child prompt)

{- | This agent (the lead: @Null@) spawns a subagent of this role that will
be this child, by the call 'spawnCall' names.
-}
spawnedAs :: Repo -> Value -> Text -> Text -> String
spawnedAs repo agent role child =
    hookEvent repo agent (spawnFields role child "state brief")

-- | 'spawnedAs', a hook before the spawn hook having denied the call.
spawnedDenied :: Repo -> Value -> Text -> Text -> String
spawnedDenied repo agent role child =
    hookEvent
        repo
        agent
        (spawnFields role child "state brief" <> ["denied" .= True])

-- | The call that spawns a subagent of this role, this child, with this prompt.
spawnFields :: Text -> Text -> Text -> [Pair]
spawnFields role child prompt =
    beforeTool
        "delegate"
        (String (spawnCall child))
        (object ["subagent_type" .= role, "prompt" .= prompt])

-- | This tool about to run, by this call id (@Null@: none) with this input, no call before it.
beforeTool :: Text -> Value -> Value -> [Pair]
beforeTool tool call input =
    [ "event" .= String "beforeTool"
    , "tool" .= tool
    , "call" .= call
    , "input" .= input
    , "history" .= ([] :: [Text])
    ]

{- | The tool call spawning this child: its spawn and its result share it.
Named by the child, which the harness tells only in the result, so a test
pairs the two.
-}
spawnCall :: Text -> Text
spawnCall child = "toolu_" <> child

{- | This agent's spawn of a subagent of this role done, its result naming the
subagent's id: a PostToolUse on Agent (contract/fixtures/live-run.json).
-}
spawnResult :: Repo -> Value -> Text -> Text -> String
spawnResult repo agent role child =
    hookEvent
        repo
        agent
        [ "event" .= String "afterTool"
        , "tool" .= String "delegate"
        , "call" .= spawnCall child
        , "input"
            .= object
                [ "description" .= String "a worker"
                , "prompt" .= String "state brief"
                , "subagent_type" .= role
                , "run_in_background" .= False
                ]
        , "output"
            .= object ["status" .= String "completed", "agentId" .= child, "agentType" .= role]
        , "context" .= Null
        ]

-- | This agent (the lead: @Null@) spawns this child of this role, and its result binds it.
spawnBound :: FilePath -> Repo -> Value -> Text -> Text -> IO ()
spawnBound hookBin repo agent role child = do
    _ <- hooked hookBin repo "spawn" (spawnedAs repo agent role child)
    void $ hooked hookBin repo "bind" (spawnResult repo agent role child)

{- | @cd <dir> && state init <args>@, run in @dir@ by this agent, whose hooks
fire in @at@'s worktree; then its PostToolUse on Bash binds it. The run's id.
-}
initBound ::
    FilePath -> FilePath -> Repo -> Value -> Repo -> [String] -> IO Text
initBound bin hookBin at agent dir argv = do
    printed <- called bin dir ("init" : argv)
    let command = "cd " <> dir.work <> " && state init " <> unwords argv
    _ <- hooked hookBin at "bind" (ranShell at agent command printed)
    runStarted printed

-- | This agent's shell command done, printing these lines: a PostToolUse on Bash.
ranShell :: Repo -> Value -> String -> [Text] -> String
ranShell = ranShellIn "s1"

-- | 'ranShell' in this session.
ranShellIn :: Text -> Repo -> Value -> String -> [Text] -> String
ranShellIn session repo agent command printed = shellDone session repo agent command printed Null

{- | The lead's call of this tool, by this call id, with this input, done in
this session at this context size.
-}
leadCalled :: Text -> Repo -> Text -> Text -> Value -> Int -> String
leadCalled session repo call tool input tokens =
    hookEventIn
        session
        repo
        Null
        [ "event" .= String "afterTool"
        , "tool" .= tool
        , "call" .= call
        , "input" .= input
        , "output" .= object []
        , "context" .= object ["tokens" .= tokens]
        ]

-- | A run in the repo's notes with these init flags, bound to the lead's session @s1@: its id.
leadRun :: FilePath -> FilePath -> Repo -> [String] -> IO Text
leadRun bin hookBin repo flags =
    initBound bin hookBin repo Null repo (["--notes", repo.notes] <> flags)

-- | 'goalRun', its @state init@ bound to the lead's session @s1@: the run's id.
boundGoalRun :: FilePath -> FilePath -> Repo -> IO Text
boundGoalRun bin hookBin repo =
    leadRun bin hookBin repo ["--goal", "ship the fix"]

{- | @state init --resume@ of this run by this session, bound to it by its
hook: what it printed.
-}
resumedBy :: Text -> FilePath -> FilePath -> Repo -> Text -> IO [Text]
resumedBy session bin hookBin repo run = do
    printed <- called bin repo ["init", "--resume", Text.unpack run]
    let command = "state init --resume " <> Text.unpack run
    _ <- hooked hookBin repo "bind" (ranShellIn session repo Null command printed)
    pure printed

-- | A shell call's input: its command.
commandInput :: String -> Value
commandInput command = object ["command" .= command]

-- | The lead's shell command done, printing nothing, at this context size.
calledShell :: Repo -> String -> Value -> String
calledShell repo command = shellDone "s1" repo Null command []

-- | This agent's shell command done in this session, printing these lines, at this context size.
shellDone :: Text -> Repo -> Value -> String -> [Text] -> Value -> String
shellDone session repo agent command printed context =
    hookEventIn
        session
        repo
        agent
        [ "event" .= String "afterTool"
        , "tool" .= String "shell"
        , "call" .= Null
        , "input"
            .= object ["command" .= command, "description" .= String "start the run"]
        , "output"
            .= object
                [ "stdout" .= Text.unlines printed
                , "stderr" .= String ""
                , "interrupted" .= False
                ]
        , "context" .= context
        ]

-- | The event types the worktree's run holds.
loggedTypes :: FilePath -> Repo -> IO [Text]
loggedTypes bin repo = do
    rows <- dumped bin repo
    pure [kind | Just (String kind) <- map (column "type") rows]

-- | A column of a row as @state dump@ prints it.
column :: Text -> Text -> Maybe Value
column key = field (Key.fromText key) <=< Aeson.decodeStrictText

-- | The worktree's run's rows as @state dump@ prints them, one JSON object a line.
dumped :: FilePath -> Repo -> IO [Text]
dumped bin repo = runOf bin repo >>= dumpOf bin repo

-- | A run's rows as @state dump@ prints them.
dumpOf :: FilePath -> Repo -> Text -> IO [Text]
dumpOf bin repo run = called bin repo ["dump", Text.unpack run]

-- | The worktree's run's id, as @state show@ names it.
runOf :: FilePath -> Repo -> IO Text
runOf bin repo =
    called bin repo ["show"] >>= \case
        shown : _
            | Just named <- Text.stripPrefix "run: " shown ->
                pure (Text.takeWhile (/= ' ') named)
        other -> fail ("no run shown: " <> show other)

{- | The query of a packet line's @state sql "<query>"@, its shell
escapes undone: what @state sql@ would be handed.
-}
sqlLoaded :: Text -> Maybe Text
sqlLoaded packetLine = case Text.breakOn "state sql \"" packetLine of
    (_, "") -> Nothing
    (_, found) ->
        unescaped <$> (Text.stripSuffix "\"" =<< Text.stripPrefix "state sql \"" found)
  where
    unescaped raw = case Text.breakOn "\\" raw of
        (done, rest) -> case Text.uncons (Text.drop 1 rest) of
            Just (c, more) -> done <> Text.singleton c <> unescaped more
            Nothing -> done

{- | The run store's file: the environment's @XDG_STATE_HOME@ is the repo's
own, never the user's.
-}
storeOf :: Repo -> FilePath
storeOf repo = repo.root </> ".local" </> "state" </> "state" </> "kernel-v2.db"

-- | An event row written by hand, at this seq, as another kernel would write it.
appendByHand :: Repo -> Text -> Int -> OlderEvent -> IO ()
appendByHand repo run n (OlderEvent version kind payload) = SQLite.withConnection (storeOf repo) $ \c ->
    SQLite.execute
        c
        "INSERT INTO events (run_id, seq, schema_version, type, time, data) VALUES (?, ?, ?, ?, ?, ?)"
        (run, n, version, kind, "2025-11-21T00:00:00.000Z" :: Text, payload)

-- | 'appendByHand', after the run's last line.
appendLast :: FilePath -> Repo -> Text -> OlderEvent -> IO ()
appendLast bin repo run event = do
    next <- (+ 1) . length <$> dumpOf bin repo run
    appendByHand repo run next event

{- | An event row's payload version rewritten by hand, at this seq, as
another kernel's store would hold it: its append-only trigger dropped first.
-}
replaceByHand :: Repo -> Text -> Int -> Int -> IO ()
replaceByHand repo run n version = SQLite.withConnection (storeOf repo) $ \c -> do
    SQLite.execute_ c "DROP TRIGGER events_no_update"
    SQLite.execute
        c
        "UPDATE events SET schema_version = ? WHERE run_id = ? AND seq = ?"
        (version, run, n)

-- | The run's rows as stored, every column but SQLite's position.
storedRows ::
    Repo ->
    Text ->
    IO [(Int, Int, Text, Text, Maybe Text, Maybe Text, Maybe Text, Text)]
storedRows repo run = SQLite.withConnection (storeOf repo) $ \c ->
    SQLite.query
        c
        "SELECT seq, schema_version, type, time, session_id, head_sha, hook_digest, data FROM events WHERE run_id = ? ORDER BY seq"
        (SQLite.Only run)

-- | An event row's payload version, type and data.
data OlderEvent = OlderEvent Int Text Text

-- | The version, type and data of a @state dump@ line.
olderOf :: Text -> OlderEvent
olderOf line = case Aeson.decodeStrictText line of
    Just (Object row)
        | Just (Number version) <- KeyMap.lookup "schema_version" row
        , Just (String kind) <- KeyMap.lookup "type" row
        , Just payload <- KeyMap.lookup "data" row ->
            OlderEvent (round version) kind (jsonText payload)
    _ -> error ("not a dump line: " <> Text.unpack line)

-- | An event of payload version 2, which this kernel does not read.
olderEvent :: OlderEvent
olderEvent = OlderEvent 2 "fuel" "{}"

-- | Chief started an agent for this item of its roadmap, on @main@.
itemStarted :: Text -> OlderEvent
itemStarted item =
    OlderEvent 1 "roadmap_item_building" $
        "{\"item\":\""
            <> item
            <> "\",\"session_id\":\"of-"
            <> item
            <> "\",\"bases\":[]}"

-- | The watch saw the item's pull request, of this number, so.
prSeen :: Text -> Int -> Text -> OlderEvent
prSeen item number as =
    OlderEvent 1 "roadmap_pr_seen" $
        Text.concat
            [ "{\"item\":\"" <> item
            , "\",\"pr_url\":\"" <> Text.pack (pullUrl number)
            , "\",\"head_sha\":\"" <> Text.replicate 40 "a"
            , "\",\"seen\":" <> as <> "}"
            ]

-- | Each expected entry is in the list.
shouldReturnContaining :: IO [Text] -> [Text] -> IO ()
shouldReturnContaining act expected = act >>= \got -> for_ expected (\e -> got `shouldContain` [e])

-- | This agent's shell command about to run, its hook firing in the repo's worktree.
ranIn :: Repo -> Value -> Text -> String
ranIn repo agent command =
    hookEvent
        repo
        agent
        (beforeTool "shell" Null (object ["command" .= command]))

-- | The lead typing @/<skill>@.
typed :: Repo -> Text -> String
typed repo skill = typedWith repo skill Null

-- | The lead typing @/<skill> <args>@, the args as the harness gives them.
typedWith :: Repo -> Text -> Value -> String
typedWith repo skill args =
    hookEvent
        repo
        Null
        ["event" .= String "promptExpansion", "skill" .= skill, "args" .= args]

-- | This agent (the lead: @Null@) about to edit a file.
edited :: Repo -> Value -> String
edited repo agent =
    hookEvent
        repo
        agent
        (beforeTool "edit" Null (object ["file_path" .= String "README.md"]))

-- | The lead's event, its root session started as this role (@claude --agent <role>@): its @lead_role@.
startedAs :: Text -> String -> String
startedAs role event = case Aeson.decodeStrictText (Text.pack event) of
    Just (Object fields) ->
        Text.unpack . jsonText $
            Object (KeyMap.insert "lead_role" (String role) fields)
    _ -> error ("no hook event: " <> event)

-- | This subagent starting, its hook firing in the repo's worktree.
agentStarted :: Repo -> Value -> String
agentStarted repo agent = hookEvent repo agent ["event" .= String "agentStart"]

-- | A text field of the reply a hook printed.
replyField :: Aeson.Key -> [Text] -> Maybe Text
replyField key said =
    Aeson.decodeStrictText (Text.concat said) >>= field key >>= \case
        String value -> Just value
        _ -> Nothing

-- | The session's transcript, as Claude Code names it: a file of the test's own, none until a test writes it.
transcriptOf :: Repo -> FilePath
transcriptOf repo = repo.root </> "s1.jsonl"

{- | The neutral hook event of the lead's (a @Null@ agent) or a subagent's
Claude Code session in the worktree, which it was launched in.
-}
hookEvent :: Repo -> Value -> [Pair] -> String
hookEvent = hookEventIn "s1"

-- | 'hookEvent' fired in this session.
hookEventIn :: Text -> Repo -> Value -> [Pair] -> String
hookEventIn session repo agent fields =
    -- aeson's bytes are UTF-8: as characters, they reach stdin as written.
    Text.unpack . jsonText $
        object
            ( [ "session" .= String session
              , "cwd" .= repo.work
              , "agent" .= agent
              , "lead_role" .= Null
              , "harness" .= String "claude-code"
              , "transcript_path" .= transcriptOf repo
              , "launch_dir" .= repo.work
              ]
                <> fields
            )

mentions :: Text -> [Text] -> Bool
mentions needle = any (needle `Text.isInfixOf`)

logLines :: FilePath -> Repo -> IO Int
logLines bin repo = length <$> dumped bin repo

-- | A brief the worktree's run stored, as its log line names it.
storedBrief :: FilePath -> Repo -> IO Text
storedBrief bin repo = do
    writeFile (repo.work </> "brief.md") "the brief\n"
    _ <-
        called
            bin
            repo
            ["artifact", "brief.md", "--kind", "research", "--tier", "useful"]
    run <- runOf bin repo
    line <- logLines bin repo
    pure (run <> ":" <> Text.pack (show line))

-- | The output of a call that must succeed.
succeeded :: Ran -> IO [Text]
succeeded ran
    | ran.code == 0 = pure ran.out
    | otherwise =
        []
            <$ expectationFailure
                ("exit " <> show ran.code <> ": " <> Text.unpack (Text.unlines ran.err))

-- | @state rule@ on this question, with these flags, then its answer, why and cost.
ruleOn :: Text -> [String] -> String -> String -> String -> [String]
ruleOn qid flags answer why cost =
    ["rule", Text.unpack qid]
        <> flags
        <> ["--answer", answer, "--why", why, "--cost", cost]

-- | @init@ in the worktree's notes; the run's id.
startedRun :: FilePath -> Repo -> IO Text
startedRun bin repo = startedIn bin repo ["--notes", repo.notes]

-- | 'startedRun' with the user's goal, as a handover needs one.
goalRun :: FilePath -> Repo -> IO Text
goalRun bin repo = startedIn bin repo ["--notes", repo.notes, "--goal", "ship the fix"]

-- | @init@ with these arguments; the run's id.
startedIn :: FilePath -> Repo -> [String] -> IO Text
startedIn bin repo argv = runStarted =<< called bin repo ("init" : argv)

-- | The run's id, of what the @state init@ that started it printed.
runStarted :: [Text] -> IO Text
runStarted = \case
    [line, _, "next: state next"] | Just run <- Text.stripPrefix "started " line -> pure run
    other -> fail ("not started: " <> show other)

{- | A shell line run by @sh@ in the repo's worktree, @state@ on its @PATH@
as the binary with the calls' store durability ('stateIn').
-}
shellLine :: FilePath -> Repo -> Text -> IO Ran
shellLine bin repo line = do
    sh <- shPath
    let dir = repo.root </> "state-bin"
    createDirectoryIfMissing False dir
    writeExecutable (dir </> "state") . unlines $
        ["#!" <> sh, "exec '" <> bin <> "' --store-durability unsynced \"$@\""]
    ranOf
        <$> readCreateProcessWithExitCode
            (proc sh ["-c", Text.unpack line])
                { cwd = Just repo.work
                , env =
                    Just
                        [ (name, if name == "PATH" then dir <> ":" <> value else value)
                        | (name, value) <- repo.env
                        ]
                }
            ""

-- | A worktree of its own on a new branch, as a child runs in; the repo as seen from it.
worktree :: Repo -> String -> IO Repo
worktree repo name = worktreeAt repo (repo.root </> name) name

{- | The origin is GitHub's @o/<name>@ from now on, for every worktree: they
share the config, and a run's start reads it.
-}
originNamed :: Repo -> String -> IO ()
originNamed repo name =
    git
        repo
        ["config", "remote.origin.url", "https://github.com/o/" <> name <> ".git"]

-- | The repo's calls under the C locale, whose charset is ASCII.
cLocale :: Repo -> Repo
cLocale = exporting "LC_ALL" "C"

-- | A worktree at this path, on a new branch of this name.
worktreeAt :: Repo -> FilePath -> String -> IO Repo
worktreeAt repo path name = do
    git repo ["worktree", "add", "-q", "-b", name, path]
    pure repo {work = path}

{- | The @recorded <seq> <event> -> <state>@ lines of an output, and a hook's
@recorded event <seq> ...@ of a child's spawn or hand-back, without their
sequence numbers.
-}
recorded :: [Text] -> [Text]
recorded = foldMap $ \line -> case Text.words line of
    ["recorded", _, event, "->", at] -> [event <> " -> " <> at]
    ["recorded", "event", _, event, "->", at] -> [event <> " -> " <> at]
    _ -> []

prUrl :: Text
prUrl = Text.pack prUrlString

prUrlString :: String
prUrlString = pullUrl 1

pullUrl :: Int -> String
pullUrl number = "https://github.com/o/r/pull/" <> show number

-- | The top lead's CI wait on 'prUrl', as @state next@ prints it.
ciAwaited :: Text
ciAwaited =
    "AWAIT ci "
        <> prUrl
        <> " - run `pr-ci-wait "
        <> prUrl
        <> "` as a background shell task; its last line names the outcome"

-- | The branch's PR into main as @gh pr view --json@ prints it: draft or not, and its GitHub state.
pullRequest :: Bool -> String -> String
pullRequest = pullRequestInto "main"

-- | 'pullRequest' into this base branch.
pullRequestInto :: String -> Bool -> String -> String
pullRequestInto base isDraft prState =
    "{\"url\":\""
        <> prUrlString
        <> "\",\"baseRefName\":\""
        <> base
        <> "\",\"baseRefOid\":\""
        <> replicate 40 '0'
        <> "\",\"headRefName\":\"feat\",\"isDraft\":"
        <> (if isDraft then "true" else "false")
        <> ",\"state\":\""
        <> prState
        <> "\"}"

-- | The object a session program's @live@ prints for them.
liveJson :: LiveSessions -> Value
liveJson live =
    object
        ["root" .= absPathText live.root, "sessions" .= map session live.sessions]
  where
    session one =
        object $
            ["sessionId" .= sid]
                <> activity one.activity
                <> ["title" .= title | Just title <- [one.title]]
                <> ["since" .= since | Just since <- [one.since]]
      where
        SessionId sid = one.id
    activity = \case
        Resting -> [kind "idle"]
        Asking line -> [kind "idle", "question" .= line]
        AtDialog reason ->
            ["activity" .= object ["kind" .= ("waiting" :: Text), "for" .= reason]]
        Working doing -> [kind doing]
    kind :: Text -> Pair
    kind name = "activity" .= object ["kind" .= name]

-- | A temp worktree, its notes, the file the scripted @gh@ reads, and the environment of every call.
data Repo = Repo
    { root :: FilePath
    , work :: FilePath
    , notes :: FilePath
    , prJson :: FilePath
    , env :: [(String, String)]
    }

-- | This repo with this environment variable set to this value, for every call.
exporting :: String -> String -> Repo -> Repo
exporting name value Repo {root, work, notes, prJson, env} =
    Repo
        { root
        , work
        , notes
        , prJson
        , env = (name, value) : [kv | kv@(other, _) <- env, other /= name]
        }

withRepo :: (Repo -> IO ()) -> IO ()
withRepo test = withSystemTempDirectory "state-e2e" $ \root -> do
    inherited <- getEnvironment
    sh <- shPath
    let bin = root </> "bin"
        repo =
            Repo
                { root
                , work = root </> "work"
                , notes = root </> "notes"
                , prJson = root </> "pr.json"
                , env = pinnedOver inherited bin root
                }
    createDirectory bin
    writeExecutable (bin </> "gh") (scriptedGh sh repo.prJson)
    git repo {work = root} ["init", "-q", "--bare", "origin.git"]
    git repo {work = root} ["init", "-q", "-b", "main", "work"]
    git repo ["commit", "-q", "--allow-empty", "-m", "base"]
    git repo ["remote", "add", "origin", root </> "origin.git"]
    git repo ["push", "-q", "origin", "main"]
    git repo ["checkout", "-q", "-b", "feat"]
    test repo

{- | The inherited environment, what a call could read of the caller's pinned
to the test's root, its programs in @bin@ first on PATH.
-}
pinnedOver :: [(String, String)] -> FilePath -> FilePath -> [(String, String)]
pinnedOver inherited bin root =
    pinned
        <> [kv | kv@(name, _) <- inherited, name `notElem` map fst pinned <> outer]
  where
    pinned =
        [ ("PATH", bin <> maybe "" (":" <>) (lookup "PATH" inherited))
        , ("HOME", root)
        , ("XDG_STATE_HOME", root </> ".local" </> "state")
        , ("GIT_CONFIG_NOSYSTEM", "1")
        , ("GIT_AUTHOR_NAME", "e2e")
        , ("GIT_AUTHOR_EMAIL", "e2e@example.com")
        , ("GIT_COMMITTER_NAME", "e2e")
        , ("GIT_COMMITTER_EMAIL", "e2e@example.com")
        , -- ctx's store, own to the test: a darwin build shares /tmp.
          ("CTX_STORE", root </> "ctx")
        ]
    -- An agent session running the suite exports these; a test needing
    -- one sets it with `exporting`.
    outer = ["AGENT_RELAY", "STATE_SESSION", "AGENT_CONTEXT_LIMITS"]

{- | @gh pr view [<url>] --json ...@ as gh answers it, run by this @sh@: the PR
a URL names, open for review on the branch; else the branch's PR, which this
file holds, or none, and no branch's on a detached HEAD.
-}
scriptedGh :: FilePath -> FilePath -> String
scriptedGh sh prJson =
    unlines
        [ "#!" <> sh
        , "case \"$3\" in https://*) printf '{\"url\":\"%s\",\"baseRefName\":\"main\",\"baseRefOid\":\"%s\",\"headRefName\":\"feat\",\"isDraft\":false,\"state\":\"OPEN\"}' \"$3\" \"$(git rev-parse main)\"; exit 0;; esac"
        , "if ! git symbolic-ref -q HEAD >/dev/null; then echo 'could not determine current branch: failed to run git: not on any branch' >&2; exit 1; fi"
        , "if [ -f '" <> prJson <> "' ]; then cat '" <> prJson <> "'"
        , "else echo 'no pull requests found for branch \"feat\"' >&2; exit 1; fi"
        ]

shPath :: IO FilePath
shPath = fromMaybe (error "no sh on PATH") <$> findExecutable "sh"

writeExecutable :: FilePath -> String -> IO ()
writeExecutable file content = do
    writeFile file content
    setPermissions file . setOwnerExecutable True =<< getPermissions file

-- | Appends a line to one file and commits it: one changed line each time.
commitLine :: Repo -> IO ()
commitLine repo = do
    appendFile (repo.work </> "change.txt") "line\n"
    git repo ["add", "change.txt"]
    git repo ["commit", "-q", "-m", "change"]

git :: Repo -> [String] -> IO ()
git repo = void . gitOut repo

gitOut :: Repo -> [String] -> IO String
gitOut repo argv =
    readCreateProcessWithExitCode
        (proc "git" argv) {cwd = Just repo.work, env = Just repo.env}
        ""
        >>= \case
            (ExitSuccess, out, _) -> pure out
            (ExitFailure _, _, err) -> fail ("git " <> unwords argv <> ": " <> err)

-- | The sha this revision names in the repo's worktree.
revision :: Repo -> String -> IO Text
revision = revParsed

-- | The worktree's path as git names it.
topLevel :: Repo -> IO Text
topLevel repo = revParsed repo "--show-toplevel"

-- | What @git rev-parse@ prints for this argument in the repo's worktree.
revParsed :: Repo -> String -> IO Text
revParsed repo argument = Text.strip . Text.pack <$> gitOut repo ["rev-parse", argument]

-- | Where the user adds a deploy key by hand.
keysUrl :: String
keysUrl = "https://github.com/o/r/settings/keys"
