module Processes.Hooks.View.EventSpec (spec) where

import Data.Aeson (
    Object,
    Value (..),
    eitherDecode,
    eitherDecodeFileStrict,
    encode,
    object,
    toJSON,
    (.=),
 )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as LBS
import Data.Either (isLeft)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), fromGregorian)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Span (
    Harness (..),
    Model (..),
    ModelId (..),
    Provider (..),
    Response (..),
    unreported,
 )
import Engine.Testlib.SpanGen (genModel)
import Facts.Usage.Api (Reported (..))
import Facts.Usage.Api qualified as Usage
import Hedgehog (forAll, tripping)
import Processes.Hooks.Data.Derived.Call
import Processes.Hooks.Data.Derived.Event
import Processes.Hooks.Data.Derived.HookName
import Processes.Hooks.Data.Derived.Job
import Processes.Hooks.Data.Stored.Denial (
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    RuleName (..),
    ToolCallId (..),
    ToolName (..),
    Verdict (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    ErrorKind (..),
    SessionEndReason (..),
    WatchdogWait,
 )
import Processes.Hooks.Logic.Hook
import Processes.Hooks.Testlib.Fixtures (
    called,
    claudeOpened,
    fixerAgent,
    gave,
    hookRequest,
    message,
    noRequests,
    on,
    rateLimited,
    reviewLead,
    spawnInput,
    textsOf,
    transcriptFile,
 )
import Processes.Hooks.View.Event (modelIn, parseHookEvent, renderModel)
import Run.Testlib.ObservationGen (aWait)
import Run.Testlib.RunGen (loadSteps)
import Shared.Stored.Artifact (absPath)
import Shared.Stored.Id (AgentId (..), SessionId (..))
import Shared.Stored.Trigger (StartSource (..))
import System.Environment (getEnv)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the hooks" $ do
        steps <- runIO loadSteps
        vocabulary <-
            runIO
                ( either fail pure
                    =<< eitherDecodeFileStrict @Vocabulary
                    =<< getEnv "HOOK_VOCABULARY"
                )

        describe "reading an event" $ do
            it "reads a subagent's hand-back, its agent and its input" $
                parseHookEvent
                    (beforeTool "handback" fixer (object ["message" .= ("READY" :: Text)]))
                    `shouldBe` Right
                        ( BeforeTool
                            (called (Just fixerAgent))
                            HandbackTool
                            Nothing
                            (textsOf (message "READY"))
                            Nothing
                            unreported
                            ByAgentCall
                            EarlierAllowed
                            []
                        )

            it "reads a spawn's model, its input.model with the provider of it" $
                parseHookEvent
                    ( withField "provider_name" "deepseek"
                        . beforeTool "delegate" Null
                        . Object
                        $ KeyMap.insert "model" "deepseek-v4" spawnInput
                    )
                    `shouldBe` Right
                        ( BeforeTool
                            (called Nothing)
                            Delegate
                            Nothing
                            (textsOf (KeyMap.insert "model" "deepseek-v4" spawnInput))
                            (Just (Model "deepseek-v4" (Just (Provider "deepseek"))))
                            unreported
                            ByAgentCall
                            EarlierAllowed
                            []
                        )

            it "reads a beforeTool's provider left out or null as none" $
                map
                    (fmap providerOf . parseHookEvent)
                    [ without "provider_name" leadSpawns
                    , withNull "provider_name" leadSpawns
                    ]
                    `shouldBe` replicate 2 (Right Nothing)

            it "refuses a beforeTool's provider that names no input.model" $
                parseHookEvent (withField "provider_name" "deepseek" leadSpawns)
                    `shouldSatisfy` isLeft

            it "reads who made a call: the spawner by the wire's origin, else the agent" $
                map
                    (fmap originOf . parseHookEvent)
                    [ withField "origin" "spawner" leadSpawns
                    , withField "origin" "agent" leadSpawns
                    , without "origin" leadSpawns
                    , withNull "origin" leadSpawns
                    ]
                    `shouldBe` map (Right . Just) [BySpawnerTool, ByAgentCall, ByAgentCall, ByAgentCall]

            it "never reads the spawner's origin off the call's own input" $
                ( fmap originOf
                    . parseHookEvent
                    . without "origin"
                    . beforeTool "delegate" Null
                    . Object
                    $ KeyMap.insert "origin" "spawner" spawnInput
                )
                    `shouldBe` Right (Just ByAgentCall)

            it "refuses an origin it does not know" $
                parseHookEvent (withField "origin" "plugin" leadSpawns)
                    `shouldSatisfy` isLeft

            it
                "reads a call an earlier hook denied, one an older adapter sends as allowed so far"
                $ map
                    (fmap earlierOf . parseHookEvent)
                    [ withBool "denied" True leadSpawns
                    , withBool "denied" False leadSpawns
                    , without "denied" leadSpawns
                    , withNull "denied" leadSpawns
                    ]
                    `shouldBe` map
                        (Right . Just)
                        [EarlierDenied, EarlierAllowed, EarlierAllowed, EarlierAllowed]

            it "refuses a denied that is no boolean" $
                parseHookEvent (withField "denied" "yes" leadSpawns)
                    `shouldSatisfy` isLeft

            it "reads the lead, whose agent is null" $
                parseHookEvent (sessionStart "startup")
                    `shouldBe` Right
                        (SessionStart (called Nothing) (claudeOpened Startup))

            it "reads the role the lead was started as, its lead_role" $
                (.caller) . callOf
                    <$> parseHookEvent (withField "lead_role" "review-lead" (sessionStart "startup"))
                    `shouldBe` Right (Root (Just (AgentRole "review-lead")))

            it
                "refuses a subagent's event naming a lead_role, and one with no lead_role key"
                $ map
                    parseHookEvent
                    [ withField "lead_role" "review-lead" (beforeTool "handback" fixer (object []))
                    , without "lead_role" (sessionStart "startup")
                    ]
                    `shouldSatisfy` all isLeft

            it "reads an empty session as none" $
                parseHookEvent (withField "session" "" (sessionStart "startup"))
                    `shouldBe` Right
                        ( SessionStart
                            ( Call
                                Nothing
                                "/w"
                                (Root Nothing)
                                (Harness "claude-code")
                                (absPath transcriptFile)
                                (absPath "/w")
                            )
                            (claudeOpened Startup)
                        )

            it "reads a session start that names no transcript, launch dir or model" $
                parseHookEvent
                    ( withNull "request_model"
                        . withNull "provider_name"
                        . withNull "transcript_path"
                        . withNull "launch_dir"
                        . withField "harness" "opencode"
                        $ sessionStart "resume"
                    )
                    `shouldBe` Right
                        ( SessionStart
                            ( Call
                                (Just (SessionId "s"))
                                "/w"
                                (Root Nothing)
                                (Harness "opencode")
                                Nothing
                                Nothing
                            )
                            (Opened Resumed Nothing)
                        )

            it "reads a session start's provider left out as none" $
                parseHookEvent (without "provider_name" (sessionStart "startup"))
                    `shouldBe` Right
                        ( SessionStart
                            (called Nothing)
                            (Opened Startup (Just (Model "claude-opus-5-5" Nothing)))
                        )

            it "refuses a session start's provider that names no model" $
                parseHookEvent (withNull "request_model" (sessionStart "startup"))
                    `shouldSatisfy` isLeft

            it "refuses a session start that leaves its model key out" $
                parseHookEvent (without "request_model" (sessionStart "startup"))
                    `shouldSatisfy` isLeft

            it "refuses a session start whose transcript path is not absolute" $
                parseHookEvent
                    (withField "transcript_path" "p/s.jsonl" (sessionStart "startup"))
                    `shouldSatisfy` isLeft

            it "reads the directory the session was launched in, not the caller's" $
                ( (.launchDir) . callOf
                    <$> parseHookEvent (withField "cwd" "/w/sub" (sessionStart "startup"))
                )
                    `shouldBe` Right (absPath "/w")

            it "refuses a session start whose launch dir is not absolute" $
                parseHookEvent (withField "launch_dir" "w" (sessionStart "startup"))
                    `shouldSatisfy` isLeft

            it "refuses a session start that names no launch dir key" $
                parseHookEvent (without "launch_dir" (sessionStart "startup"))
                    `shouldSatisfy` isLeft

            it "refuses a session start that names no harness" $
                parseHookEvent (without "harness" (sessionStart "startup"))
                    `shouldSatisfy` isLeft

            it "refuses a session start whose harness is empty" $
                parseHookEvent (withField "harness" "" (sessionStart "startup"))
                    `shouldSatisfy` isLeft

            it "reads a subagent's start, by its agent" $
                parseHookEvent (agentStart "engineer")
                    `shouldBe` Right
                        ( AgentStart
                            ( called
                                (Just (Agent (Just (AgentId "a1")) (Just (AgentRole "engineer")) Nothing))
                            )
                        )

            it "reads a subagent's prompt, none when left out or null" $
                map
                    (fmap (fmap (.prompt) . (.agent) . callOf) . parseHookEvent . agentStartWith)
                    [ []
                    , [("prompt", Null)]
                    , [("prompt", String "Fuel: Low\nFix the parser.")]
                    ]
                    `shouldBe` [ Right (Just Nothing)
                               , Right (Just Nothing)
                               , Right (Just (Just "Fuel: Low\nFix the parser."))
                               ]

            it
                "reads a typed prompt's expansion, by the skill it names, with the words typed after it"
                $ map
                    parseHookEvent
                    [ promptExpansion "10x-engineer" (String "fix  the build\nnow")
                    , promptExpansion "engineer" Null
                    ]
                    `shouldBe` [ Right
                                    (PromptExpansion (called Nothing) "10x-engineer" (Just "fix  the build\nnow"))
                               , Right (PromptExpansion (called Nothing) "engineer" Nothing)
                               ]

            it "reads an agent's stop, with the agents still running" $
                map parseHookEvent [agentStop fixer ["a1", "b2"], agentStop Null []]
                    `shouldBe` [ Right
                                    ( AgentStop
                                        (called (Just fixerAgent))
                                        [AgentId "a1", AgentId "b2"]
                                        unreported
                                        Nothing
                                        []
                                        noRequests
                                        []
                                    )
                               , Right (AgentStop (called Nothing) [] unreported Nothing [] noRequests [])
                               ]

            it "reads an agent's stop with the closing message it left" $
                parseHookEvent (agentStopSaying fixer "Done: the build passes")
                    `shouldBe` Right
                        ( AgentStop
                            (called (Just fixerAgent))
                            []
                            unreported
                            (Just "Done: the build passes")
                            []
                            noRequests
                            []
                        )

            it
                "ignores the summed usage an older adapter still sends: v_usage sums the requests"
                $ parseHookEvent
                    ( edited
                        (KeyMap.insert "usage" (object ["input_tokens" .= (1200 :: Int)]))
                        (agentStop Null [])
                    )
                    `shouldBe` parseHookEvent (agentStop Null [])

            it
                "reads the model that answered an agent's stop or hand-back, none when left out or null, an empty one refused"
                $ map
                    (either (const Nothing) answeredBy . parseHookEvent)
                    [ withModel (String "claude-opus-4-5") (agentStop Null [])
                    , withModel (String "claude-opus-4-5") (beforeTool "handback" Null (object []))
                    , agentStop Null []
                    , withModel Null (agentStop Null [])
                    , withModel (String "") (agentStop Null [])
                    ]
                    `shouldBe` [ Just (Just (ModelId "claude-opus-4-5"))
                               , Just (Just (ModelId "claude-opus-4-5"))
                               , Just Nothing
                               , Just Nothing
                               , Nothing
                               ]

            it "refuses an agent's stop that names no final message, not even null" $
                parseHookEvent (without "final_message" (agentStop Null []))
                    `shouldSatisfy` isLeft

            it
                "reads an agent's stop with the watchdog's waits in its last turn, oldest first"
                $ parseHookEvent
                    (agentStopWaiting [Object rateLimitedWire, Object overloadedWire])
                    `shouldBe` Right
                        ( AgentStop
                            (called Nothing)
                            []
                            unreported
                            Nothing
                            [rateLimited, overloaded]
                            noRequests
                            []
                        )

            it
                "refuses an agent's stop with no waits, or a wait no attempt made or ending before it starts"
                $ map
                    parseHookEvent
                    [ without "waits" (agentStop Null [])
                    , agentStopWaiting [Object (KeyMap.insert "attempts" (Number 0) rateLimitedWire)]
                    , agentStopWaiting
                        [Object (KeyMap.insert "end_time" "2026-12-04T00:18:11.716Z" rateLimitedWire)]
                    , agentStopWaiting
                        [Object (KeyMap.insert "start_time" "2026-12-04T00:18:11Z" rateLimitedWire)]
                    ]
                    `shouldSatisfy` all isLeft

            it
                "reads the requests an agent's stop reports, a hook's and a plugin's, in their own counts"
                $ requestsIn (agentStopRequesting (toJSON [hookRequestWire, pluginRequestWire]))
                    `shouldBe` Just (Requests [hookRequest, pluginRequest] 0)

            it "reads no requests from a stop that names them null" $
                requestsIn (agentStopRequesting Null) `shouldBe` Just noRequests

            it "drops and counts each request it cannot read, keeping the rest" $
                requestsIn
                    ( agentStopRequesting
                        ( toJSON
                            [ KeyMap.delete "request_id" hookRequestWire
                            , KeyMap.insert "source" "otel" hookRequestWire
                            , KeyMap.insert "effort" "high" pluginRequestWire
                            , KeyMap.insert "output_tokens" (Number (-1)) hookRequestWire
                            , KeyMap.delete "cache_write_input_tokens" hookRequestWire
                            , hookRequestWire
                            ]
                        )
                    )
                    `shouldBe` Just (Requests [hookRequest] 5)

            it "refuses an agent's stop whose requests are no list" $
                parseHookEvent (agentStopRequesting (String "req_011CVabc"))
                    `shouldSatisfy` isLeft

            it "reads an agent's failed request, of its kind, with the harness's text" $
                map
                    parseHookEvent
                    [ agentError fixer "invalid_request" "no such model"
                    , agentError Null "rate_limited" ""
                    ]
                    `shouldBe` [ Right
                                    ( AgentError
                                        (called (Just fixerAgent))
                                        InvalidRequest
                                        "no such model"
                                    )
                               , Right (AgentError (called Nothing) RateLimited "")
                               ]

            it "refuses an agent error of a kind the vocabulary has not, or with no detail" $
                map
                    parseHookEvent
                    [ agentError fixer "rate_limit" ""
                    , withNull "detail" (agentError fixer "unknown" "")
                    ]
                    `shouldSatisfy` all isLeft

            it "reads a session's end and why" $
                parseHookEvent (sessionEnded "cleared")
                    `shouldBe` Right (SessionEnd (called Nothing) EndedByClear Nothing [])

            it "reads a session's end with its main agent's context peak" $
                parseHookEvent
                    ( edited
                        (KeyMap.insert "context_peak_tokens" (Number 180000))
                        (sessionEnded "exited")
                    )
                    `shouldBe` Right (SessionEnd (called Nothing) EndedByExit (Just 180000) [])

            it "refuses a session end that leaves its context peak out" $
                parseHookEvent (without "context_peak_tokens" (sessionEnded "exited"))
                    `shouldSatisfy` isLeft

            it "refuses a session end of a reason the vocabulary has not" $
                map (parseHookEvent . sessionEnded) ["logout", "closed_by_chief"]
                    `shouldSatisfy` all isLeft

            it
                "reads a guard's denial of a shell call: its command, the guard's name and own reason"
                $ parseHookEvent (toolDenied fixer deniedPush byWaitGuard)
                    `shouldBe` Right
                        ( ToolDenied
                            (called (Just fixerAgent))
                            (Just (ToolCallId "toolu_1"))
                            (ShellCall "git push origin main")
                            (Guard (GuardName "wait-guard"))
                            "its own text"
                        )

            it "reads a denied call of any other tool by the harness's own name of it" $
                parseHookEvent (withNull "call" (toolDenied Null deniedFetch byWaitGuard))
                    `shouldBe` Right
                        ( ToolDenied
                            (called Nothing)
                            Nothing
                            (OtherCall (ToolName "WebFetch"))
                            (Guard (GuardName "wait-guard"))
                            "its own text"
                        )

            it "reads each verdict of a reviewer, a denial with its rule or none" $
                map
                    (parseHookEvent . toolDenied Null deniedPush)
                    [ byReviewer ["verdict" .= String "denied", "rule" .= String "Push To Main"]
                    , byReviewer ["verdict" .= String "denied", "rule" .= Null]
                    , byReviewer ["verdict" .= String "no_verdict"]
                    , byReviewer ["verdict" .= String "unavailable"]
                    ]
                    `shouldBe` map
                        ( \verdict ->
                            Right
                                ( ToolDenied
                                    (called Nothing)
                                    (Just (ToolCallId "toolu_1"))
                                    (ShellCall "git push origin main")
                                    (Reviewer verdict)
                                    "its own text"
                                )
                        )
                        [ Denied (Just (RuleName "Push To Main"))
                        , Denied Nothing
                        , NoVerdict
                        , Unavailable
                        ]

            it "refuses an unknown denier, verdict or denied call, or one short of a field" $
                map
                    parseHookEvent
                    [ toolDenied Null deniedPush (object ["type" .= String "person"])
                    , toolDenied Null deniedPush (object ["type" .= String "guard"])
                    , toolDenied Null deniedPush (byReviewer ["verdict" .= String "allowed"])
                    , toolDenied Null deniedPush (byReviewer ["verdict" .= String "denied"])
                    , toolDenied Null (object ["type" .= String "read"]) byWaitGuard
                    , toolDenied Null (object ["type" .= String "shell"]) byWaitGuard
                    , toolDenied Null (object ["type" .= String "other"]) byWaitGuard
                    , without "call" (toolDenied Null deniedPush byWaitGuard)
                    , without "reason" (toolDenied Null deniedPush byWaitGuard)
                    ]
                    `shouldSatisfy` all isLeft

            it "refuses an agent's stop that lists no agents running" $
                parseHookEvent (wire Null [("event", "agentStop")])
                    `shouldSatisfy` isLeft

            it "refuses a prompt expansion that names no skill" $
                parseHookEvent (wire Null [("event", "promptExpansion")])
                    `shouldSatisfy` isLeft

            it "refuses an unknown event, tool or source" $
                map
                    parseHookEvent
                    [ withField "event" "teardown" (sessionStart "startup")
                    , beforeTool "teleport" Null (object [])
                    , sessionStart "reboot"
                    ]
                    `shouldSatisfy` all isLeft

            it "reads an afterTool's input and output" $
                parseHookEvent (encodeObject (afterToolFields "delegate"))
                    `shouldBe` Right
                        ( AfterTool
                            (called (Just reviewLead))
                            Delegate
                            Nothing
                            (textsOf KeyMap.empty)
                            (gave (String "ok"))
                            Nothing
                        )

            it "refuses an afterTool with no output, as the contract requires one" $
                parseHookEvent (encodeObject (KeyMap.delete "output" (afterToolFields "shell")))
                    `shouldBe` Left "Error in $: key \"output\" not found"

            it "tells an input that is no object, or left out, before a tool as after it" $
                [ parseHookEvent (encodeObject (change whole))
                | whole <- [beforeToolFields "shell" Null (object []), afterToolFields "shell"]
                , change <-
                    [ KeyMap.insert "input" (String "ls")
                    , KeyMap.insert "input" Null
                    , KeyMap.delete "input"
                    ]
                ]
                    `shouldBe` concat
                        ( replicate
                            2
                            [ Left
                                "Error in $.input: parsing KeyMap failed, expected Object, but encountered String"
                            , Left
                                "Error in $.input: parsing KeyMap failed, expected Object, but encountered Null"
                            , Left "Error in $: key \"input\" not found"
                            ]
                        )

            it "tells an unknown tool before a bad output, and a bad input before the tool" $
                map
                    (parseHookEvent . encodeObject)
                    [ KeyMap.delete "output" (afterToolFields "teleport")
                    , KeyMap.delete "input" (beforeToolFields "teleport" Null Null)
                    ]
                    `shouldBe` [ Left "Error in $: no tool teleport"
                               , Left "Error in $: key \"input\" not found"
                               ]

            it "reads an input's value that is no text as left out" $
                [ wants steps RouteHook
                    =<< parseHookEvent (beforeTool "shell" Null (object ["command" .= command]))
                | command <- [String "ls", Number 1, Null, object [], Bool True]
                ]
                    `shouldBe` Right (Just (Routes (RunsShell "ls"))) : replicate 4 (Right Nothing)

            it
                "reads an output that is no object, or whose value is no text, as naming nothing"
                $ [ wants steps BindHook
                        =<< parseHookEvent
                            (encodeObject (KeyMap.insert "output" output (afterToolFields "delegate")))
                  | output <-
                        [ object ["agentId" .= ("c1" :: Text)]
                        , object ["agentId" .= (1 :: Int)]
                        , String "c1"
                        , Null
                        , toJSON [object ["agentId" .= ("c1" :: Text)]]
                        ]
                  ]
                    `shouldBe` Right (Just (Binds (BindSpawned (AgentId "c1") Nothing Nothing)))
                        : replicate 4 (Right Nothing)

            it "names the events, tools and sources of vocabulary.json, in its order" $ do
                map
                    (fmap eventOf . parseHookEvent . event)
                    (vocabulary Map.! "events")
                    `shouldBe` map
                        Right
                        [ "sessionStart"
                        , "beforeTool"
                        , "afterTool"
                        , "agentStart"
                        , "promptExpansion"
                        , "agentStop"
                        , "agentError"
                        , "sessionEnded"
                        , "toolDenied"
                        ]
                map
                    (\name -> toolOf <$> parseHookEvent (beforeTool name Null (object [])))
                    (vocabulary Map.! "tools")
                    `shouldBe` map (Right . Just) [minBound .. maxBound]
                map
                    (fmap sourceOf . parseHookEvent . sessionStart)
                    (vocabulary Map.! "sources")
                    `shouldBe` map (Right . Just) [minBound .. maxBound]
                map
                    (\name -> errorOf <$> parseHookEvent (agentError fixer name ""))
                    (vocabulary Map.! "errors")
                    `shouldBe` map (Right . Just) [minBound .. maxBound]
                map
                    (fmap reasonOf . parseHookEvent . sessionEnded)
                    (vocabulary Map.! "endReasons")
                    `shouldBe` map (Right . Just) [minBound .. EndedOtherwise]

    describe "the agent-to-run binding" $
        describe "the model a session started with, in its model file" $ do
            it "model_round_trips" . hedgehog $ do
                model <- forAll genModel
                tripping model renderModel modelIn

            it "reads no model off a file that names none" $
                map modelIn ["", "{}", "deepseek", "{\"provider_name\":\"deepseek\"}"]
                    `shouldBe` replicate 4 Nothing

fixer, reviewLeadJson :: Value
fixer = object ["id" .= ("a1" :: Text), "role" .= ("fixer" :: Text)]
reviewLeadJson = object ["id" .= ("a2" :: Text), "role" .= ("review-lead" :: Text)]

-- | The lead's spawn with 'spawnInput', on the wire.
leadSpawns :: LBS.ByteString
leadSpawns = beforeTool "delegate" Null (Object spawnInput)

-- | The lead's Claude Code session starting for this reason.
sessionStart :: Text -> LBS.ByteString
sessionStart source =
    wire
        Null
        [ ("event", "sessionStart")
        , ("source", String source)
        , ("request_model", "claude-opus-5-5")
        , ("provider_name", "anthropic")
        ]

beforeTool :: Text -> Value -> Value -> LBS.ByteString
beforeTool tool agent = encodeObject . beforeToolFields tool agent

beforeToolFields :: Text -> Value -> Value -> Object
beforeToolFields tool agent input =
    common agent
        <> KeyMap.fromList
            [ ("event", "beforeTool")
            , ("tool", String tool)
            , ("call", Null)
            , ("input", input)
            , ("history", Array mempty)
            ]

afterToolFields :: Text -> Object
afterToolFields tool =
    common reviewLeadJson
        <> KeyMap.fromList
            [ ("event", "afterTool")
            , ("tool", String tool)
            , ("call", Null)
            , ("input", object [])
            , ("output", String "ok")
            , ("context", Null)
            ]

-- | A whole event of this name, as a backend sends it.
event :: Text -> LBS.ByteString
event = \case
    "sessionStart" -> sessionStart "startup"
    "beforeTool" -> beforeTool "shell" Null (object [])
    "agentStart" -> agentStart "implementer"
    "promptExpansion" -> promptExpansion "engineer" Null
    "agentStop" -> agentStop fixer ["a1"]
    "agentError" -> agentError fixer "unknown" ""
    "sessionEnded" -> sessionEnded "other"
    "toolDenied" -> toolDenied Null deniedPush byWaitGuard
    _ -> encodeObject (afterToolFields "shell")

-- | This agent's request failing for good, of this kind, with this text.
agentError :: Value -> Text -> Text -> LBS.ByteString
agentError agent kind detail =
    wire
        agent
        [ ("event", "agentError")
        , ("error_type", String kind)
        , ("detail", String detail)
        ]

-- | The session ending for this reason.
sessionEnded :: Text -> LBS.ByteString
sessionEnded reason =
    wire
        Null
        [ ("event", "sessionEnded")
        , ("reason", String reason)
        , ("context_peak_tokens", Null)
        ]

-- | This agent's call blocked, by this denier.
toolDenied :: Value -> Value -> Value -> LBS.ByteString
toolDenied agent denied denier =
    wire
        agent
        [ ("event", "toolDenied")
        , ("call", "toolu_1")
        , ("denied", denied)
        , ("denier", denier)
        , ("reason", "its own text")
        ]

deniedPush :: Value
deniedPush = object ["type" .= String "shell", "command" .= String "git push origin main"]

deniedFetch :: Value
deniedFetch = object ["type" .= String "other", "tool_name" .= String "WebFetch"]

byWaitGuard :: Value
byWaitGuard = object ["type" .= String "guard", "hook" .= String "wait-guard"]

byReviewer :: [Pair] -> Value
byReviewer verdict = object (("type" .= String "reviewer") : verdict)

-- | This agent stopping, these agents running.
agentStop :: Value -> [Text] -> LBS.ByteString
agentStop agent running = agentStopWith agent running Null

-- | An agent's stop, none running, with the closing message it left.
agentStopSaying :: Value -> Text -> LBS.ByteString
agentStopSaying agent said = agentStopWith agent [] (String said)

agentStopWith :: Value -> [Text] -> Value -> LBS.ByteString
agentStopWith agent running said =
    wire
        agent
        [ ("event", "agentStop")
        , ("running", toJSON running)
        , ("final_message", said)
        , ("waits", Array mempty)
        ]

-- | The lead's stop, none running, reporting these requests.
agentStopRequesting :: Value -> LBS.ByteString
agentStopRequesting requests = edited (KeyMap.insert "requests" requests) (agentStop Null [])

-- | The requests a stop event reports, if it reads as a stop.
requestsIn :: LBS.ByteString -> Maybe Requests
requestsIn input = case parseHookEvent input of
    Right (AgentStop _ _ _ _ _ requests _) -> Just requests
    _ -> Nothing

{- | A Claude Code request as a hook reports it: 10 input tokens past the
cache, 50 read from it, 40 written (30 for 5 minutes, 10 for an hour); 20
output, 5 of them thinking.
-}
hookRequestWire :: Object
hookRequestWire =
    KeyMap.fromList
        [ ("request_id", "req_011CVabc")
        , ("time", "2026-12-16T01:00:00.000Z")
        , ("model", "claude-opus-4-5")
        , ("source", "hook")
        , ("effort", "high")
        , ("input_tokens", Number 10)
        , ("cache_read_input_tokens", Number 50)
        , ("cache_write_input_tokens", Number 40)
        , ("cache_write_5m_input_tokens", Number 30)
        , ("cache_write_1h_input_tokens", Number 10)
        , ("output_tokens", Number 20)
        , ("reasoning_output_tokens", Number 5)
        ]

-- | An OpenCode request as a plugin reports it: no effort, no cache-write split, 7 reasoning tokens.
pluginRequestWire :: Object
pluginRequestWire =
    KeyMap.fromList
        [ ("request_id", "msg_01")
        , ("time", "2026-12-16T01:00:00.000Z")
        , ("model", "gpt-5")
        , ("source", "plugin")
        , ("input_tokens", Number 10)
        , ("cache_read_input_tokens", Number 0)
        , ("cache_write_input_tokens", Number 0)
        , ("output_tokens", Number 20)
        , ("reasoning_output_tokens", Number 7)
        ]

pluginRequest :: Reported
pluginRequest =
    Reported
        { requestId = "msg_01"
        , time = UTCTime (fromGregorian 2026 12 16) 3600
        , model = "gpt-5"
        , source = Usage.Plugin (Just 7)
        , input = 10
        , cacheRead = 0
        , cacheWrite = 0
        , cacheWrite5m = Nothing
        , cacheWrite1h = Nothing
        , output = 20
        }

-- | The lead's stop, none running, after these watchdog waits.
agentStopWaiting :: [Value] -> LBS.ByteString
agentStopWaiting waits = edited (KeyMap.insert "waits" (toJSON waits)) (agentStop Null [])

{- | A wait as @agent_hook.py@ sends it, and as it reads: 425 attempts
rate-limited, the last answered 429, over 3.5 hours.
-}
rateLimitedWire :: Object
rateLimitedWire =
    KeyMap.fromList
        [ ("start_time", "2026-12-04T00:18:11.717Z")
        , ("end_time", "2026-12-04T03:50:04.135Z")
        , ("attempts", Number 425)
        , ("http_response_status_code", Number 429)
        ]

-- | Two attempts overloaded, a 529, the turn ending in the wait.
overloadedWire :: Object
overloadedWire =
    KeyMap.fromList
        [ ("start_time", "2026-12-04T03:52:00.000Z")
        , ("end_time", "2026-12-04T03:52:30.500Z")
        , ("attempts", Number 2)
        , ("http_response_status_code", Number 529)
        ]

overloaded :: WatchdogWait
overloaded = aWait (on 13920) (on 13950.5) 2 529

-- | A subagent of this role starting.
agentStart :: Text -> LBS.ByteString
agentStart role =
    wire (object ["id" .= ("a1" :: Text), "role" .= role]) [("event", "agentStart")]

-- | An engineer starting, its agent object carrying these extra keys.
agentStartWith :: [(Key.Key, Value)] -> LBS.ByteString
agentStartWith extra =
    wire
        (Object (KeyMap.fromList ([("id", "a1"), ("role", "engineer")] <> extra)))
        [("event", "agentStart")]

-- | The lead's typed @/<skill>@ expanding, with these words typed after it.
promptExpansion :: Text -> Value -> LBS.ByteString
promptExpansion skill args =
    wire
        Null
        [("event", "promptExpansion"), ("skill", String skill), ("args", args)]

-- | An event of this agent's with these fields beside the 'common' ones.
wire :: Value -> [(Key.Key, Value)] -> LBS.ByteString
wire agent fields = encodeObject (common agent <> KeyMap.fromList fields)

common :: Value -> Object
common agent =
    KeyMap.fromList
        [ ("session", "s")
        , ("cwd", "/w")
        , ("agent", agent)
        , ("lead_role", Null)
        , ("harness", "claude-code")
        , ("transcript_path", String (Text.pack transcriptFile))
        , ("launch_dir", "/w")
        ]

withField :: Text -> Text -> LBS.ByteString -> LBS.ByteString
withField key value = edited (KeyMap.insert (Key.fromText key) (String value))

-- | The event naming this model as the one that answered.
withModel :: Value -> LBS.ByteString -> LBS.ByteString
withModel model = edited (KeyMap.insert "response_model" model)

-- | The model a hand-back or stop names as the one that answered; none for any other event.
answeredBy :: HookEvent -> Maybe (Maybe ModelId)
answeredBy = \case
    BeforeTool _ _ _ _ _ response _ _ _ -> Just response.responseModel
    AgentStop _ _ response _ _ _ _ -> Just response.responseModel
    SessionStart {} -> Nothing
    AfterTool {} -> Nothing
    AgentStart {} -> Nothing
    PromptExpansion {} -> Nothing
    AgentError {} -> Nothing
    SessionEnd {} -> Nothing
    ToolDenied {} -> Nothing

withBool :: Text -> Bool -> LBS.ByteString -> LBS.ByteString
withBool key value = edited (KeyMap.insert (Key.fromText key) (Bool value))

withNull :: Text -> LBS.ByteString -> LBS.ByteString
withNull key = edited (KeyMap.insert (Key.fromText key) Null)

without :: Text -> LBS.ByteString -> LBS.ByteString
without key = edited (KeyMap.delete (Key.fromText key))

edited :: (Object -> Object) -> LBS.ByteString -> LBS.ByteString
edited change = either error (encodeObject . change) . eitherDecode

encodeObject :: Object -> LBS.ByteString
encodeObject = encode . Object

eventOf :: HookEvent -> Text
eventOf = \case
    SessionStart _ _ -> "sessionStart"
    BeforeTool {} -> "beforeTool"
    AfterTool {} -> "afterTool"
    AgentStart _ -> "agentStart"
    PromptExpansion {} -> "promptExpansion"
    AgentStop {} -> "agentStop"
    AgentError {} -> "agentError"
    SessionEnd {} -> "sessionEnded"
    ToolDenied {} -> "toolDenied"

providerOf :: HookEvent -> Maybe Provider
providerOf = \case
    BeforeTool _ _ _ _ model _ _ _ _ -> (.provider) =<< model
    SessionStart _ _ -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    SessionEnd {} -> Nothing
    ToolDenied {} -> Nothing

originOf :: HookEvent -> Maybe Origin
originOf = \case
    BeforeTool _ _ _ _ _ _ origin _ _ -> Just origin
    SessionStart _ _ -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    SessionEnd {} -> Nothing
    ToolDenied {} -> Nothing

earlierOf :: HookEvent -> Maybe Earlier
earlierOf = \case
    BeforeTool _ _ _ _ _ _ _ earlier _ -> Just earlier
    SessionStart _ _ -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    SessionEnd {} -> Nothing
    ToolDenied {} -> Nothing

toolOf :: HookEvent -> Maybe Tool
toolOf = \case
    BeforeTool _ tool _ _ _ _ _ _ _ -> Just tool
    AfterTool _ tool _ _ _ _ -> Just tool
    SessionStart _ _ -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    SessionEnd {} -> Nothing
    ToolDenied {} -> Nothing

sourceOf :: HookEvent -> Maybe StartSource
sourceOf = \case
    SessionStart _ opened -> Just opened.source
    BeforeTool {} -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    SessionEnd {} -> Nothing
    ToolDenied {} -> Nothing

errorOf :: HookEvent -> Maybe ErrorKind
errorOf = \case
    AgentError _ kind _ -> Just kind
    SessionStart _ _ -> Nothing
    BeforeTool {} -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    SessionEnd {} -> Nothing
    ToolDenied {} -> Nothing

reasonOf :: HookEvent -> Maybe SessionEndReason
reasonOf = \case
    SessionEnd _ reason _ _ -> Just reason
    SessionStart _ _ -> Nothing
    BeforeTool {} -> Nothing
    AfterTool {} -> Nothing
    AgentStart _ -> Nothing
    PromptExpansion {} -> Nothing
    AgentStop {} -> Nothing
    AgentError {} -> Nothing
    ToolDenied {} -> Nothing

-- | @vocabulary.json@: each list of names.
type Vocabulary = Map Text [Text]
