module Processes.Hooks.Logic.HookSpec (spec) where

import Data.Aeson (Object, Value (..), object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Span (
    Model (..),
    ModelId (..),
    Provider (..),
    Response (..),
    Usage (..),
    unreported,
 )
import Processes.Chief.Data.Stored.Event (Recipient (..))
import Processes.Handover.Api (Tokens (..))
import Processes.Hooks.Data.Derived.Call
import Processes.Hooks.Data.Derived.Event
import Processes.Hooks.Data.Derived.HookName
import Processes.Hooks.Data.Derived.Job
import Processes.Hooks.Data.Stored.Denial (
    Denial (..),
    DeniedCall (..),
    Denier (..),
    ToolCallId (..),
    Verdict (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    ErrorKind (..),
    SessionEndReason (..),
 )
import Processes.Hooks.Logic.Hook
import Processes.Hooks.Testlib.Fixtures (
    agentOf,
    called,
    claudeOpened,
    explored,
    gave,
    hookRequest,
    message,
    noRequests,
    rateLimited,
    reviewLead,
    spawnCall,
    spawnInput,
    textsOf,
 )
import Processes.Hooks.View.Reply
import Run.Testlib.RunGen (loadSteps)
import Shared.Stored.Artifact (absPath)
import Shared.Stored.Id (AgentId (..), Key (..))
import Shared.Stored.Text (parseVerbatim)
import Shared.Stored.Trigger (StartSource (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "the hooks" $ do
    steps <- runIO loadSteps

    describe "what a hook asks of the run" $ do
        it "resumes for the lead, and for an agent no flow knows" $
            map
                ( \agent ->
                    wants
                        steps
                        ResumeHook
                        (SessionStart (called agent) (claudeOpened Startup))
                )
                [Nothing, Just (Agent Nothing (Just (AgentRole "engineer")) Nothing)]
                `shouldBe` [ Right (Just (Asks (ResumeRun (claudeOpened Startup))))
                           , Right (Just (Asks (ResumeRun (claudeOpened Startup))))
                           ]

        it
            "starts a subagent's spawn's span, and nothing at one its call does not name in full"
            $ [ wants
                    steps
                    SpawnHook
                    (spawns (Just reviewLead) toolCall input ByAgentCall EarlierAllowed)
              | (toolCall, input) <-
                    [ (Just spawnCall, spawnInput)
                    , (Nothing, spawnInput)
                    , (Just spawnCall, KeyMap.delete "prompt" spawnInput)
                    ]
              ]
                `shouldBe` [ Right (Just (Asks (StartsSpan explored)))
                           , Right Nothing
                           , Right Nothing
                           ]

        it "starts no span for a subagent's spawn an earlier hook denied" $
            wants
                steps
                SpawnHook
                (spawns (Just reviewLead) (Just spawnCall) spawnInput ByAgentCall EarlierDenied)
                `shouldBe` Right Nothing

        it "reads the role the lead spawns, and the span its call starts" $
            [ wants
                steps
                SpawnHook
                ( BeforeTool
                    (called Nothing)
                    Delegate
                    toolCall
                    (textsOf input)
                    model
                    unreported
                    ByAgentCall
                    EarlierAllowed
                    []
                )
            | (toolCall, input, model) <-
                [ (Nothing, implementerInput, Nothing)
                ,
                    ( Just spawnCall
                    , KeyMap.insert "model" "opus" spawnInput
                    , Just (Model "opus" (Just (Provider "anthropic")))
                    )
                ]
            ]
                `shouldBe` map
                    (Right . Just . Asks)
                    [ SpawnRole (Just (AgentRole "implementer")) Nothing ByAgentCall EarlierAllowed
                    , SpawnRole
                        (Just (AgentRole "Explore"))
                        ( Just
                            ( Spawn
                                spawnCall
                                (AgentRole "Explore")
                                "find the hooks"
                                (Just (Model "opus" (Just (Provider "anthropic"))))
                            )
                        )
                        ByAgentCall
                        EarlierAllowed
                    ]

        it "tells the run who made the lead's spawn call" $
            wants
                steps
                SpawnHook
                (spawns Nothing Nothing implementerInput BySpawnerTool EarlierAllowed)
                `shouldBe` ( Right . Just . Asks $
                                SpawnRole (Just (AgentRole "implementer")) Nothing BySpawnerTool EarlierAllowed
                           )

        it
            "tells the run an earlier hook denied the lead's spawn, as it may still refuse it"
            $ wants
                steps
                SpawnHook
                (spawns Nothing Nothing implementerInput ByAgentCall EarlierDenied)
                `shouldBe` ( Right . Just . Asks $
                                SpawnRole (Just (AgentRole "implementer")) Nothing ByAgentCall EarlierDenied
                           )

        it "records a step runner's hand-back in its run, any other's in its span alone" $
            [ wants steps HandbackHook (handsBack (Just agent) (message "READY"))
            | agent <-
                [ reviewLead
                , Agent (Just (AgentId "a2")) (Just (AgentRole "checker")) Nothing
                , agentOf "engineer"
                ]
            ]
                `shouldBe` map
                    (Right . Just . Asks)
                    [ HandedBack "READY" reviewLead (AgentRole "review-lead") tokens
                    , SpanHandback "READY" tokens
                    , SpanHandback "READY" tokens
                    ]

        it
            "ends the stopping agent with the agents still running, the lead by its own key"
            $ [ wants
                    steps
                    StopHook
                    ( AgentStop
                        (called (Just reviewLead))
                        [AgentId "a2"]
                        tokens
                        (Just "done")
                        []
                        madeOne
                        []
                    )
              , wants
                    steps
                    StopHook
                    (AgentStop (called Nothing) [] unreported Nothing [rateLimited] noRequests [])
              ]
                `shouldBe` map
                    (Right . Just . Ends)
                    [ Stops (AgentKey (AgentId "a2")) [AgentId "a2"] tokens (Just "done") [] madeOne
                    , Stops Main [] unreported Nothing [rateLimited] noRequests
                    ]

        it "ends the agent a stop call names, and nothing at another tool" $
            [ wants
                steps
                StopHook
                ( AfterTool
                    (called Nothing)
                    tool
                    Nothing
                    (textsOf (KeyMap.fromList [("task_id", String "c1")]))
                    (gave (object []))
                    Nothing
                )
            | tool <- [StopAgent, Shell]
            ]
                `shouldBe` [Right (Just (Ends (StopsAgent (AgentId "c1")))), Right Nothing]

        it "takes the lead's message to a session that took it, and no other call" $ do
            let input = KeyMap.fromList [("to", String "uds:/s2"), ("message", String "go on")]
                taken = object ["msg_id" .= ("m1" :: Text)]
                sent by tool toolCall given output =
                    wants
                        steps
                        SentHook
                        (AfterTool (called by) tool toolCall (textsOf given) (gave output) Nothing)
                call = Just (ToolCallId "c1")
            sent Nothing ContinueAgent call input taken
                `shouldBe` Right
                    (Sends . Send (ToolCallId "c1") (Recipient "uds:/s2") <$> parseVerbatim "go on")
            [ sent (Just reviewLead) ContinueAgent call input taken
                , sent Nothing Shell call input taken
                , sent Nothing ContinueAgent Nothing input taken
                , sent Nothing ContinueAgent call (KeyMap.delete "message" input) taken
                , sent Nothing ContinueAgent call input (object ["success" .= False])
                , sent Nothing ContinueAgent call input (String "sent")
                ]
                `shouldBe` replicate 6 (Right Nothing)

        it "ends a failed agent by its key, the lead by its own, with its error" $
            [ wants
                steps
                StopHook
                (AgentError (called (Just reviewLead)) ServerError "overloaded")
            , wants steps StopHook (AgentError (called Nothing) AuthFailed "")
            ]
                `shouldBe` [ Right (Just (Ends (Fails (AgentKey (AgentId "a2")) ServerError "overloaded")))
                           , Right (Just (Ends (Fails Main AuthFailed "")))
                           ]

        it "ends the session, and runs no other hook at an error or a session's end" $
            ( wants steps StopHook (SessionEnd (called Nothing) EndedByExit (Just 7) [])
            , wants steps ResumeHook (SessionEnd (called Nothing) EndedByExit Nothing [])
            , wants steps BindHook (AgentError (called Nothing) UnknownError "")
            )
                `shouldBe` ( Right (Just (Ends (EndsSession EndedByExit (Just 7))))
                           , Left "state-hook resume does not run at sessionEnded"
                           , Left "state-hook bind does not run at agentError"
                           )

        it "records a blocked call as its caller's, whole" $
            wants
                steps
                DeniedHook
                ( ToolDenied
                    (called (Just reviewLead))
                    (Just spawnCall)
                    (ShellCall "sleep 60")
                    (Reviewer NoVerdict)
                    "no"
                )
                `shouldBe` Right
                    ( Just . Records $
                        Denial
                            (AgentKey (AgentId "a2"))
                            (Just spawnCall)
                            (ShellCall "sleep 60")
                            (Reviewer NoVerdict)
                            "no"
                    )

        it "refuses a hook at an event it is not declared on" $
            wants
                steps
                SpawnHook
                (SessionStart (called Nothing) (claudeOpened Startup))
                `shouldBe` Left "state-hook spawn does not run at sessionStart"

        it "refuses every hook at each event it is not declared on, naming both" $
            [ refusal
            | hook <- [minBound .. maxBound]
            , given <- oneOfEach
            , Left refusal <- [wants steps hook given]
            ]
                `shouldBe` [ "state-hook " <> hook <> " does not run at " <> name
                           | (hook, names) <- undeclaredAt
                           , name <- names
                           ]

        it "records no hand-back of the lead's, nor one with no message" $
            [ wants steps HandbackHook (handsBack agent input)
            | (agent, input) <-
                [(Nothing, message "READY"), (Just reviewLead, KeyMap.empty)]
            ]
                `shouldBe` replicate 2 (Right Nothing)

        describe "of a context after a tool" $ do
            let grew agent tool input =
                    wants
                        steps
                        ContextHook
                        . AfterTool
                            (called agent)
                            tool
                            (Just spawnCall)
                            (textsOf (KeyMap.fromList input))
                            (gave Null)
                noted = Right . Just . Asks . flip (ContextGrew (Just spawnCall)) (Tokens 7)
            it "notes the lead's, with the command, the file or the tool its call ran" $
                [ grew Nothing Shell [("command", "state next")] (Just (Tokens 7))
                , grew Nothing Read [("file_path", "a.md")] (Just (Tokens 7))
                , grew Nothing Web [] (Just (Tokens 7))
                ]
                    `shouldBe` [ noted (CalledShell "state next")
                               , noted (maybe (CalledTool Read) CalledRead (absPath "/w/a.md"))
                               , noted (CalledTool Web)
                               ]

            it "notes no subagent's, nor one of no known size" $
                [ grew (Just reviewLead) Web [] (Just (Tokens 7))
                , grew Nothing Web [] Nothing
                ]
                    `shouldBe` replicate 2 (Right Nothing)

    describe "what a call routes" $ do
        let shell agent tool command =
                wants
                    steps
                    RouteHook
                    (callsTool agent tool (KeyMap.fromList [("command", String command)]))
        it "routes any agent's shell command" $
            map (\agent -> shell agent Shell "state next") [Nothing, Just reviewLead]
                `shouldBe` replicate 2 (Right (Just (Routes (RunsShell "state next"))))

        it "routes an edit, a write and a spawn, for the gate to weigh" $
            map (\tool -> shell Nothing tool "") [Edit, Write, Delegate]
                `shouldBe` map
                    (Right . Just . Routes)
                    [Edits Nothing, Writes Nothing, Spawns Nothing Nothing]

        it
            "routes an edit or write with its file, joined to the caller's directory when relative"
            $ [ wants
                    steps
                    RouteHook
                    (callsTool Nothing tool (KeyMap.fromList [("file_path", String file)]))
              | (tool, file) <- [(Edit, "a/notes.md"), (Write, "/n/notes.md")]
              ]
                `shouldBe` map
                    (Right . Just . Routes)
                    [Edits (Just "/w/a/notes.md"), Writes (Just "/n/notes.md")]

        it "routes no read, research or other call" $
            map (\tool -> shell Nothing tool "state next") [Read, Web, Skill, Other]
                `shouldBe` replicate 4 (Right Nothing)

        it "routes no hand-back, stop or message to an agent" $
            map
                (\tool -> shell Nothing tool "state next")
                [HandbackTool, StopAgent, ContinueAgent]
                `shouldBe` replicate 3 (Right Nothing)

    describe "how work begins" $ do
        let startOf role =
                wants
                    steps
                    BeginHook
                    ( AgentStart
                        (called (Just (Agent (Just (AgentId "a1")) (AgentRole <$> role) Nothing)))
                    )
            skillCall tool skill =
                wants
                    steps
                    BeginHook
                    (callsTool Nothing tool (KeyMap.fromList [("skill", String skill)]))
        it "begins a spawned lead's run, and a step runner's brief" $
            map (startOf . Just) ["engineer", "10x", "implementer", "review-lead"]
                `shouldBe` map
                    (Right . Just . Begins)
                    [ SpawnedLead
                    , SpawnedLead
                    , SpawnedWorker (AgentRole "implementer")
                    , SpawnedWorker (AgentRole "review-lead")
                    ]

        it "says nothing to an agent the flows do not spawn, or one with no role" $
            map startOf [Just "checker", Just "Explore", Nothing]
                `shouldBe` replicate 3 (Right Nothing)

        it "begins the engineer's and the 10x's skills, typed or called" $
            [ wants
                steps
                BeginHook
                (PromptExpansion (called Nothing) "engineer" Nothing)
            , skillCall Skill "10x-engineer"
            ]
                `shouldBe` [ Right (Just (Begins (TypedSkill EngineerSkill Nothing)))
                           , Right (Just (Begins (CalledSkill TenXSkill)))
                           ]

        it
            "begins a typed skill with what its words ask: a goal, a take-over, or nothing"
            $ map
                (wants steps BeginHook . PromptExpansion (called Nothing) "engineer")
                [Just "fix the build", Just "resume 0a1b2c3d", Just "  ", Nothing]
                `shouldBe` map
                    (Right . Just . Begins . TypedSkill EngineerSkill)
                    [ Goal <$> parseVerbatim "fix the build"
                    , Just Resume
                    , Nothing
                    , Nothing
                    ]

        it "says nothing at another skill, or another tool naming a lead skill" $
            [ wants
                steps
                BeginHook
                (PromptExpansion (called Nothing) "qa" (Just "check the page"))
            , skillCall Skill "refactor"
            , skillCall Shell "engineer"
            ]
                `shouldBe` replicate 3 (Right Nothing)

    describe "what a tool's result binds" $ do
        let ran command stdout =
                wants
                    steps
                    BindHook
                    ( AfterTool
                        (called Nothing)
                        Shell
                        Nothing
                        (textsOf (KeyMap.fromList [("command", String command)]))
                        (gave (object ["stdout" .= (stdout :: Text), "stderr" .= ("" :: Text)]))
                        Nothing
                    )
            spawnedOf role =
                wants
                    steps
                    BindHook
                    ( AfterTool
                        (called Nothing)
                        Delegate
                        (Just spawnCall)
                        (textsOf (KeyMap.fromList [("subagent_type", String role)]))
                        (gave (object ["status" .= ("completed" :: Text), "agentId" .= ("c1" :: Text)]))
                        Nothing
                    )
        it "binds the caller to the run its state init printed" $
            ran "cd /wt && state init --notes /n" "started 0a1b2c3d\nrun 0a1b2c3d\n"
                `shouldBe` Right (Just (Binds (BindSelf (runId "0a1b2c3d"))))

        it
            "binds nothing off a command that ran no init, or an init that printed no run"
            $ [ran "cat log" "run 0a1b2c3d\n", ran "state init --notes /n" ""]
                `shouldBe` [Right Nothing, Right Nothing]

        it "links every subagent spawned, binding only a flow's worker" $
            map spawnedOf ["implementer", "engineer", "Explore"]
                `shouldBe` map
                    (Right . Just . Binds . BindSpawned (AgentId "c1") (Just spawnCall))
                    [Just (AgentRole "implementer"), Nothing, Nothing]

    -- Not in ReplySpec: chief has no Api, so each spec naming its Recipient breaks a door rule.
    describe "the reply" $
        it "tells nothing of a message chief sent, not even a failure to log it" $
            [ encodeReply
                (said (Sends (Send (ToolCallId "c1") (Recipient "uds:/s2") text)) "disk full")
            | said <- [replyOf, toldOf]
            , Just text <- [parseVerbatim "go on"]
            ]
                `shouldBe` [Nothing, Nothing]

-- | This agent about to call this tool: with no id, model or usage, by itself, denied by no hook.
callsTool :: Maybe Agent -> Tool -> Object -> HookEvent
callsTool agent tool input =
    BeforeTool
        (called agent)
        tool
        Nothing
        (textsOf input)
        Nothing
        unreported
        ByAgentCall
        EarlierAllowed
        []

-- | This agent about to spawn, naming no model.
spawns ::
    Maybe Agent -> Maybe ToolCallId -> Object -> Origin -> Earlier -> HookEvent
spawns agent toolCall input origin earlier =
    BeforeTool
        (called agent)
        Delegate
        toolCall
        (textsOf input)
        Nothing
        unreported
        origin
        earlier
        []

-- | This agent about to hand back, after these 'tokens'.
handsBack :: Maybe Agent -> Object -> HookEvent
handsBack agent input =
    BeforeTool
        (called agent)
        HandbackTool
        Nothing
        (textsOf input)
        Nothing
        tokens
        ByAgentCall
        EarlierAllowed
        []

-- | One event of each kind, the lead's, in 'HookEvent''s order.
oneOfEach :: [HookEvent]
oneOfEach =
    [ SessionStart lead (claudeOpened Startup)
    , callsTool Nothing Other KeyMap.empty
    , AfterTool lead Other Nothing (textsOf KeyMap.empty) (gave Null) Nothing
    , AgentStart lead
    , PromptExpansion lead "qa" Nothing
    , AgentStop lead [] unreported Nothing [] noRequests []
    , AgentError lead UnknownError ""
    , SessionEnd lead EndedByExit Nothing []
    , ToolDenied lead Nothing (ShellCall "") (Reviewer NoVerdict) ""
    ]
  where
    lead = called Nothing

-- | Each hook, by name, and the events it refuses, both in their types' order.
undeclaredAt :: [(Text, [Text])]
undeclaredAt =
    [ ("resume", ["beforeTool", "afterTool"] <> agentEvents)
    , ("spawn", ["sessionStart", "afterTool"] <> agentEvents)
    , ("handback", ["sessionStart", "afterTool"] <> agentEvents)
    , ("bind", ["sessionStart", "beforeTool"] <> agentEvents)
    , ("route", ["sessionStart", "afterTool"] <> agentEvents)
    ,
        ( "begin"
        ,
            [ "sessionStart"
            , "afterTool"
            , "agentStop"
            , "agentError"
            , "sessionEnded"
            , "toolDenied"
            ]
        )
    ,
        ( "stop"
        , ["sessionStart", "beforeTool", "agentStart", "promptExpansion", "toolDenied"]
        )
    , ("sent", ["sessionStart", "beforeTool"] <> agentEvents)
    , ("context", ["sessionStart", "beforeTool"] <> agentEvents)
    ,
        ( "denied"
        , ["sessionStart", "beforeTool", "afterTool"]
            <> filter (/= "toolDenied") agentEvents
        )
    ,
        ( "messages"
        , ["sessionStart", "afterTool", "agentStart", "promptExpansion", "agentError", "toolDenied"]
        )
    ]
  where
    agentEvents =
        [ "agentStart"
        , "promptExpansion"
        , "agentStop"
        , "agentError"
        , "sessionEnded"
        , "toolDenied"
        ]

-- | A spawn's input naming its role alone: too little for a span.
implementerInput :: Object
implementerInput = KeyMap.fromList [("subagent_type", "implementer")]

-- | What an agent's requests got back: tokens, the cache writes not, and the model.
tokens :: Response
tokens =
    Response
        (Usage (Just 1200) (Just 300) (Just 1000) Nothing (Just 700))
        (Just (ModelId "claude-opus-4-5"))

madeOne :: Requests
madeOne = Requests [hookRequest] 0
