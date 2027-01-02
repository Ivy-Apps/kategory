module AgentContext.DeliverySpec (spec) where

import AgentContext.Canonical (canonical, sourceDir)
import AgentContext.Client (Client (..), DescriptionRefusal (..), ToolName (..))
import AgentContext.Delivery hiding (Owner (Client), Request (..))
import AgentContext.Delivery qualified as Delivery (Owner (..))
import AgentContext.Expected (Deviation (..))
import AgentContext.Lock (Flavor (..), Key (..))
import AgentContext.Manifest hiding (Refusal (..), held, parse, refusalText)
import AgentContext.Testlib (config, dirAt, name, skill)
import Data.Aeson (Value (..), encode, object, toJSON, (.=))
import Data.Either (isLeft)
import Data.Foldable (for_, toList)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding (decodeUtf8)
import Hedgehog (Gen, annotateShow, assert, cover, evalEither, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "split" $ do
        for_ ["claude", "oc"] $ \flavor ->
            it ("loses no byte of a request to " <> Text.unpack flavor) $ hedgehog $ do
                system <- forAll genBlocks
                messages <- map (Message "user") <$> forAll genBlocks
                schema <- forAll genSchema
                let tools = [Tool (ToolName "Run") "Runs" schema]
                    capture = (request flavor "role/r" system) {messages, tools}
                    dir = if flavor == "oc" then dirAt config else sourceDir
                result <- evalEither (split manifest mempty capture)
                annotateShow result
                cover 20 "holds a text of ours" $
                    any (any ((/= Delivery.Client) . (.owner))) result.request
                map (foldMap (.text)) (toList result.request)
                    === map
                        (canonical dir Nothing)
                        (system <> map (.text) messages <> ["Runs", json schema])

        it "finds a foreign and a doubled text at any place, whatever is around it" $
            hedgehog $ do
                (text, problem) <-
                    forAll . Gen.element $
                        [("# Other\no", ForeignText other), ("# Role\nr", ArrivedTimes 2 1 role)]
                before <- forAll clientText
                after <- forAll clientText
                let block = before <> text <> after
                    whole = request "claude" "role/r" held
                capture <-
                    forAll . Gen.element $
                        [ whole {system = held <> [block]}
                        , whole {messages = [Message "user" block]}
                        , whole {tools = readWith block (object [])}
                        , whole {tools = readWith "Runs" (object ["a" .= [block]])}
                        ]
                problems <- evalEither (problemsOf capture)
                annotateShow problems
                assert (problem `elem` problems)

        it "gives each part its owner, in order" $
            blocksOf
                ( request
                    "claude"
                    "role/r"
                    ["Hi\n# Role\nr\n\n# Agent\na\nstate: go", "- r: Does r (Tools: Read)"]
                )
                    { messages = [Message "user" "do it"]
                    , tools = []
                    , sent = [Sent Kernel "state: go", Sent Brief "do it"]
                    }
                `shouldBe` Right
                    [
                        [ Part Delivery.Client "Hi\n"
                        , Part (Ours (Key "role.md")) "# Role\nr"
                        , Part Delivery.Client "\n\n"
                        , Part (Ours (Key "agent.md")) "# Agent\na"
                        , Part Delivery.Client "\n"
                        , Part (SentBy Kernel) "state: go"
                        ]
                    , [Part (Ours (Key "roles.nix")) "- r: Does r (Tools: Read)"]
                    , [Part (SentBy Brief) "do it"]
                    ]

        it "reads a tool's description, and its schema with sorted keys and no spaces" $
            blocksOf
                (request "claude" "role/r" [])
                    { tools =
                        [Tool (ToolName "Run") "Runs" (object ["b" .= True, "a" .= [1 :: Int, 2]])]
                    }
                `shouldBe` Right
                    [ [Part Delivery.Client "Runs"]
                    , [Part Delivery.Client "{\"a\":[1,2],\"b\":true}"]
                    ]

        it "gives a text in a schema its owner, as the schema spells it" $
            blocksOf
                (request "claude" "role/r" [])
                    { tools =
                        [Tool (ToolName "Run") "Runs" (object ["a" .= ("\"Hi\"\n# Role\nr" :: Text)])]
                    }
                `shouldBe` Right
                    [ [Part Delivery.Client "Runs"]
                    ,
                        [ Part Delivery.Client "{\"a\":\"\\\"Hi\\\"\\n"
                        , Part (Ours (Key "role.md")) "# Role\\nr"
                        , Part Delivery.Client "\"}"
                        ]
                    ]

        for_
            [ ("passes each text once", held, [])
            , ("finds a lost text", ["# Agent\na"], [Lost role])
            , ("finds a doubled text", held <> ["# Role\nr"], [ArrivedTimes 2 1 role])
            ,
                ( "finds a text the name does not hold"
                , held <> ["# Other\no"]
                , [ForeignText other]
                )
            ,
                ( "finds one line of such a text"
                , held <> ["see\n# Other"]
                , [ForeignLines other "# Other" 0]
                )
            ,
                ( "finds a one-line text behind words of the client"
                , held <> ["hook context: Does s now"]
                , [ForeignText (Entry (Key "roles.nix") "s")]
                )
            , ("finds half a held text again", held <> ["r"], [ForeignLines role "r" 0])
            , ("leaves a line with no letter or digit", held <> ["---"], [])
            ,
                ( "finds a text twice in one block"
                , drop 1 held <> ["# Agent\na\n# Agent\na"]
                , [TwiceInBlock agent]
                )
            ,
                ( "finds a table's text outside its list"
                , held <> ["Does r"]
                , [ForeignText (Entry (Key "roles.nix") "r")]
                )
            ]
            $ \(what, blocks, expected) ->
                it what $
                    problemsOf (request "claude" "role/r" blocks) `shouldBe` Right expected

        for_ [minBound .. maxBound] $ \client -> do
            it
                ( "wants a list's line once from who gets the list, else never, on "
                    <> show client
                )
                $ hedgehog
                $ do
                    (listTool, line, what) <- forAll . Gen.element $ listsOn client
                    hasTool <- forAll Gen.bool
                    copies <- forAll (Gen.int (Range.linear 0 3))
                    let wanted = if hasTool then 1 else 0
                        lead = request (listingFlavor client hasTool) (leadOn client) []
                        capture =
                            lead
                                { messages = replicate copies (Message "user" ("List:\n" <> line <> "\n"))
                                , tools = [Tool listTool "Runs" (object []) | hasTool]
                                }
                    cover 10 "lost" (hasTool && copies == 0)
                    cover 10 "with no list" (not hasTool && copies > 0)
                    problems <- evalEither (problemsOf capture)
                    filter (isAbout what) problems
                        === [ if copies == 0 then Lost what else ArrivedTimes copies wanted what
                            | copies /= wanted
                            ]

            it
                ( "names each dropped and each added tool of a role, in any order, on "
                    <> show client
                )
                $ hedgehog
                $ do
                    let whole = request (flavorOn client) "role/r" held
                    dropped <- forAll (Gen.subsequence (map (.name) whole.tools))
                    added <- forAll (Gen.subsequence (map ToolName ["Nuke", "Zap"]))
                    let kept = filter ((`notElem` dropped) . (.name)) whole.tools
                    tools <-
                        forAll . Gen.shuffle $ kept <> [Tool name' "" (object []) | name' <- added]
                    problems <- evalEither (problemsOf whole {tools})
                    sortOn show problems
                        === sortOn show (map LostTool dropped <> map ForeignTool added)

        for_
            [ ("passes sections under agy's tags", agySystem, [])
            , ("finds a cut one", Text.replace "r\n</Role>" "</Role>" agySystem, [Lost role])
            ,
                ( "finds a doubled one"
                , agySystem <> agySystem
                , [TwiceInBlock agent, TwiceInBlock role]
                )
            ]
            $ \(what, system, expected) ->
                it (what <> " on Antigravity") $
                    problemsOf (request "agy-alone" "role/r" [system]) `shouldBe` Right expected

        it "joins the parts of a skill that Antigravity reads" $
            let parted = Map.insert (Key "qa/SKILL.md") twoLines manifest.texts
                twoLines =
                    SourceText
                        (SkillFile (skill "qa"))
                        "---\ndescription: Runs QA\n---\n\nPart one\npart two\n"
             in (fmap (.problems) . split manifest {texts = parted} mempty)
                    ( (request "agy" "skill/qa" leadTexts)
                        { messages =
                            [ Message
                                "user"
                                ("- r: Does r\n- qa (" <> config <> "/skills/qa/SKILL.md): Runs QA")
                            , Message "model" "Showing lines 1-2 of 2\n1: \n2: Part one"
                            , Message "model" "Showing lines 1-1 of 1\n1: part two"
                            ]
                        }
                    )
                    `shouldBe` Right []

        it "checks the tools of Antigravity's lead" $
            filter isTool <$> problemsOf (request "agy" "lead/plain" leadTexts) {tools = []}
                `shouldBe` Right (map (LostTool . ToolName) ["read_file", "send_message", "manage_task"])

        for_ ["agents", "plugins"] $ \list ->
            it
                ("refuses an Antigravity agent whose " <> Text.unpack list <> " it cannot read")
                $ problemsOf (request ("agy-no-" <> list) "role/r" held)
                    `shouldBe` Left (NoListsIn "role/r")

        it "wants no description of a skill only a person starts" $
            problemsOf
                (request "claude" "lead/plain" leadTexts)
                    { tools = [Tool (ToolName "Skill") "" (object [])]
                    , messages = [Message "user" "- qa: Runs QA\n- old: Is old"]
                    }
                `shouldBe` Right [ArrivedTimes 1 0 (DescriptionIn (Key "old/SKILL.md"))]

        it "finds a role's line with other tools" $
            problemsOf
                (request "claude" "lead/plain" leadTexts)
                    { tools = [Tool (ToolName "Agent") "" (object [])]
                    , messages = [Message "user" "- r: Does r (Tools: Bash)"]
                    }
                `shouldBe` Right
                    [Lost (Entry (Key "roles.nix") "r"), ForeignText (Entry (Key "roles.nix") "r")]

        it "wants the tools of a role run as the root session" $
            problemsOf
                (request "claude" "lead/r" (held <> ["Does r", "Does s"])) {tools = []}
                `shouldBe` Right (map (LostTool . ToolName) ["Read", "DeferredToolPlaceholder"])

        it "finds one line of a foreign text in a schema" $
            problemsOf
                (request "claude" "role/r" held)
                    { tools = readWith "Runs" (object ["a" .= ("see\n# Other" :: Text)])
                    }
                `shouldBe` Right [ForeignLines other "# Other" 0]

        it "takes a text that holds another first" $
            problemsOf
                (request "claude" "lead/plain" leadTexts)
                `shouldBe` Right []

        it "wants each entry of a table the name holds" $
            problemsOf (request "claude" "lead/r" (held <> ["Does r", "Does s", "Does s"]))
                `shouldBe` Right [ArrivedTimes 2 1 (Entry (Key "roles.nix") "s")]

        for_ ["claude", "oc"] $ \flavor ->
            it ("finds a sent text lost, and one twice, on " <> Text.unpack flavor) $
                problemsOf
                    (request flavor "role/r" (held <> ["go go"]))
                        { sent = [Sent Kernel "state: x", Sent Brief "go"]
                        }
                    `shouldBe` Right
                        [Lost (SentText Kernel "state: x"), ArrivedTimes 2 1 (SentText Brief "go")]

        for_
            [ ("passes a text sent twice that arrives twice", ["go", "go"], [])
            ,
                ( "finds a text sent twice that arrives once"
                , ["go"]
                , [ArrivedTimes 1 2 (SentText Brief "go")]
                )
            ,
                ( "finds a text sent twice that arrives three times"
                , ["go", "go", "go"]
                , [ArrivedTimes 3 2 (SentText Brief "go")]
                )
            ]
            $ \(what, messages, expected) ->
                it what $
                    problemsOf
                        (request "claude" "role/r" held)
                            { messages = map (Message "user") messages
                            , sent = [Sent Brief "go", Sent Brief "go"]
                            }
                        `shouldBe` Right expected

        it "counts a brief apart from the longer sent line that holds it" $
            problemsOf
                (request "claude" "role/r" held)
                    { messages =
                        map (Message "user") ["CAPTURE-BRIEF-r", "ARGUMENTS: CAPTURE-BRIEF-r"]
                    , sent =
                        [ Sent Brief "CAPTURE-BRIEF-r"
                        , Sent Brief "ARGUMENTS: CAPTURE-BRIEF-r"
                        ]
                    }
                `shouldBe` Right []

        it "gives an altered text one problem, its shared lines too" $
            problemsOf (request "claude" "role/r" (held <> ["# Lead\nx\nl\n# Agent"]))
                `shouldBe` Right [ForeignLines (Whole (Key "lead.md")) "# Lead" 2]

        for_
            [("its brief", "Test `the app` in "), ("no brief", "Test `` in ")]
            $ \(what, start) ->
                it ("knows a skill filled with its dir and " <> what) $
                    let dir = "/h/.claude/skills/qa"
                     in problemsOf
                            ( request
                                "claude"
                                "skill/qa"
                                [ "# Agent\na"
                                , "# Lead\nl\n# Agent\na"
                                , "Base directory for this skill: /h/.claude/skills/other\n"
                                , "Base directory for this skill: " <> dir <> "\n\n" <> start <> dir <> "/x\n"
                                , "ask: the app"
                                ]
                            )
                                { sent = [Sent Brief "the app"]
                                }
                            `shouldBe` Right []

        it "knows a skill in OpenCode's config dir" $
            problemsOf
                ( request
                    "oc"
                    "skill/qa"
                    (leadTexts <> ["Test `$ARGUMENTS` in " <> config <> "/skills/qa/x"])
                )
                `shouldBe` Right []

        it "wants one copy of a text for each name a deviation receives" $ hedgehog $ do
            receives <-
                forAll $
                    Gen.list (Range.linear 1 4) (Gen.element ["role/r", "lead/plain"])
            let copies who = length (filter (== who) receives)
                roles = copies "role/r"
                leads = copies "lead/plain"
            dropped <- forAll (Gen.int (Range.linear 0 (roles + leads)))
            cover 10 "of both names" (roles > 0 && leads > 0)
            problems <-
                evalEither . problemsWith (map name receives) [] $
                    request "claude" "role/r" $
                        drop dropped (replicate (roles + leads) "# Agent\na")
                            <> replicate roles "# Role\nr"
                            <> replicate leads "# Lead\nl\n# Agent\na"
            problems
                === [ if dropped == roles + leads
                        then Lost agent
                        else ArrivedTimes (roles + leads - dropped) (roles + leads) agent
                    | dropped > 0
                    ]

        for_
            [ ("passes without a text", drop 1 held, [Key "agent.md"], [])
            ,
                ( "finds a text that arrives after all"
                , held
                , [Key "agent.md"]
                , [ArrivedTimes 1 0 agent]
                )
            ,
                ( "names a text the name would not get anyway"
                , held
                , [Key "other.md", Key "roles.nix"]
                , [LacksInVain (Key "other.md"), LacksInVain (Key "roles.nix")]
                )
            ]
            $ \(what, blocks, lacks, expected) ->
                it ("of a deviation that lacks some, " <> what) $
                    problemsWith [name "role/r"] lacks (request "claude" "role/r" blocks)
                        `shouldBe` Right expected

        it "passes without the list a deviation lacks" $
            problemsWith
                [name "lead/plain"]
                [Key "roles.nix"]
                (request "claude" "lead/plain" leadTexts)
                    { tools = [Tool (ToolName "Agent") "" (object [])]
                    }
                `shouldBe` Right []

        it "finds a text wanted twice that arrives twice in one block" $
            problemsWith
                [name "role/r", name "role/r"]
                []
                (request "claude" "role/r" ["# Agent\na\n# Agent\na", "# Role\nr", "# Role\nr"])
                `shouldBe` Right [TwiceInBlock agent]

        it "refuses a deviation that receives a name the manifest lacks" $
            problemsWith [name "role/gone"] [] (request "claude" "role/r" held)
                `shouldBe` Left (NoSuchName (name "role/gone"))

        for_
            [ ("a flavor", request "gone" "role/r" held, NoSuchFlavor (Flavor "gone"))
            , ("a name", request "claude" "role/gone" held, NoSuchName (name "role/gone"))
            ]
            $ \(what, capture, why) ->
                it ("refuses " <> what <> " the manifest lacks") $
                    problemsOf capture `shouldBe` Left why

        for_
            [ ("a lead", "oc", "lead/plain")
            , ("a role as root, in a mode of no lead", "oc", "lead/r")
            ]
            $ \(what, flavor, who) ->
                it ("refuses " <> what <> ", that the flavor does not install") $
                    problemsOf (request flavor who [])
                        `shouldBe` Left (NotInstalled (Flavor flavor) (name who))

        it "refuses a role's file whose tools it cannot read" $
            let bare install = install {files = map unread install.files}
                unread Installed {path, holds} = Installed {path, holds, file = "Body."}
             in fmap
                    (.problems)
                    ( split
                        manifest {installed = bare <$> manifest.installed}
                        mempty
                        (request "claude" "role/r" held)
                    )
                    `shouldBe` Left (NoToolsIn "role/r")

        it "refuses a skill whose description it cannot read" $
            let quoted = Map.insert (Key "qa/SKILL.md") (skillText "'Runs QA'") manifest.texts
             in fmap
                    (.problems)
                    (split manifest {texts = quoted} mempty (request "claude" "role/r" held))
                    `shouldBe` Left (BadDescription (Key "qa/SKILL.md") NotOnePlainLine)

    describe "parse" $ do
        it "reads a capture" $
            parse
                "{\"flavor\": \"claude\", \"name\": \"role/r\", \"system\": [\"a\"],\
                \ \"messages\": [{\"role\": \"user\", \"text\": \"b\"}],\
                \ \"tools\": [{\"name\": \"t\", \"description\": \"c\", \"schema\": {}}],\
                \ \"sent\": [{\"owner\": \"kernel\", \"text\": \"d\"}]}"
                `shouldBe` Right
                    (request "claude" "role/r" ["a"])
                        { messages = [Message "user" "b"]
                        , tools = [Tool (ToolName "t") "c" (object [])]
                        , sent = [Sent Kernel "d"]
                        }

        it "refuses a sent text of no known owner" $
            parse
                "{\"flavor\": \"claude\", \"name\": \"role/r\", \"system\": [],\
                \ \"messages\": [], \"tools\": [], \"sent\": [{\"owner\": \"me\", \"text\": \"d\"}]}"
                `shouldSatisfy` isLeft
  where
    blocksOf = fmap (toList . (.request)) . split manifest mempty
    problemsOf = fmap (.problems) . split manifest mempty
    problemsWith receives lacks capture =
        (.problems)
            <$> split
                manifest
                (Map.singleton capture.name Deviation {receives, lacks = Set.fromList lacks})
                capture
    isTool = \case
        LostTool _ -> True
        ForeignTool _ -> True
        Lost _ -> False
        ArrivedTimes {} -> False
        TwiceInBlock _ -> False
        ForeignText _ -> False
        ForeignLines {} -> False
        LacksInVain _ -> False
    agySystem = "<Agent>\na\n</Agent>\n<Role>\nr\n</Role>\n<user_information>\n"
    agent = Whole (Key "agent.md")
    role = Whole (Key "role.md")
    other = Whole (Key "other.md")

-- | Each list's tool, one line of it, and what the line is.
listsOn :: Client -> [(ToolName, Text, What)]
listsOn = \case
    ClaudeCode ->
        [ (ToolName "Agent", "- r: Does r (Tools: Read)", roleLine)
        , (ToolName "Skill", "- qa: Runs QA", skillLine)
        ]
    OpenCode ->
        [ (ToolName "subagent", "- r: Does r", roleLine)
        , (ToolName "skill", "<description>Runs QA</description>", skillLine)
        ]
    -- No tool is for a list: see 'listingFlavor'.
    Antigravity ->
        [ (ToolName "read_file", "- r: Does r", roleLine)
        ,
            ( ToolName "read_file"
            , "- qa (" <> config <> "/skills/qa/SKILL.md): Runs QA"
            , skillLine
            )
        ]
  where
    roleLine = Entry (Key "roles.nix") "r"
    skillLine = DescriptionIn (Key "qa/SKILL.md")

isAbout :: What -> Problem -> Bool
isAbout what = \case
    Lost found -> found == what
    ArrivedTimes _ _ found -> found == what
    TwiceInBlock found -> found == what
    ForeignText found -> found == what
    ForeignLines found _ _ -> found == what
    LostTool _ -> False
    ForeignTool _ -> False
    LacksInVain _ -> False

flavorOn, leadOn :: Client -> Text
flavorOn = \case
    ClaudeCode -> "claude"
    OpenCode -> "oc"
    Antigravity -> "agy-alone"
leadOn = \case
    ClaudeCode -> "lead/plain"
    OpenCode -> "lead/headless"
    Antigravity -> "lead/plain"

-- | agy's lists follow the agent's file, those of the others its tools.
listingFlavor :: Client -> Bool -> Text
listingFlavor client hasList = case client of
    ClaudeCode -> flavorOn client
    OpenCode -> flavorOn client
    Antigravity -> if hasList then "agy" else flavorOn client

-- | What @lead/plain@ holds.
leadTexts :: [Text]
leadTexts = ["# Agent\na", "# Lead\nl\n# Agent\na"]

-- | What @role/r@ holds.
held :: [Text]
held = ["# Agent\na", "# Role\nr\n"]

-- | The tools of @role/r@ on Claude Code, with words in the first.
readWith :: Text -> Value -> [Tool]
readWith about schema =
    [ Tool (ToolName "Read") about schema
    , Tool (ToolName "SubagentHandback") "" (object [])
    ]

-- | With the tools a role's file grants, and none for another name.
request :: Text -> Text -> [Text] -> Capture
request flavor who system =
    Capture
        { flavor = Flavor flavor
        , name = name who
        , system
        , messages = []
        , tools = [Tool (ToolName tool) "" (object []) | tool <- granted]
        , sent = []
        }
  where
    granted = case (flavor, who) of
        ("claude", "role/r") -> ["Read", "SubagentHandback"]
        ("claude", "lead/r") -> ["Read", "DeferredToolPlaceholder"]
        ("oc", "role/r") -> ["edit", "write"]
        (agy, _)
            | "agy" `Text.isPrefixOf` agy ->
                ["read_file", "send_message", "manage_task"]
        _ -> [] :: [Text]

-- | Blocks of whole texts, bits of them and what an install rewrites.
genBlocks :: Gen [Text]
genBlocks = Gen.list (Range.linear 0 4) genBlock

genBlock :: Gen Text
genBlock = Text.concat <$> Gen.list (Range.linear 0 6) piece
  where
    piece =
        Gen.choice
            [ Gen.element
                (["# Lead\nl\n# Agent\na", "- r: Does r (Tools: Read)", "- qa: Runs QA"] <> held)
            , Gen.element ["\n", " ", "# ", "a", "r", "- ", "~/.claude/x", config <> "/x"]
            , clientText
            ]

clientText :: Gen Text
clientText = Gen.text (Range.linear 0 5) Gen.unicode

-- | Any JSON, with blocks as its strings and its keys.
genSchema :: Gen Value
genSchema =
    Gen.recursive
        Gen.choice
        [String <$> genBlock, toJSON <$> Gen.int (Range.linear 0 9), pure Null]
        [ toJSON <$> Gen.list (Range.linear 0 3) genSchema
        , toJSON <$> Gen.map (Range.linear 0 3) ((,) <$> genBlock <*> genSchema)
        ]

json :: Value -> Text
json = Lazy.toStrict . decodeUtf8 . encode

manifest :: Manifest Text
manifest =
    Manifest
        { texts =
            Map.fromList
                [ (Key "agent.md", SourceText (Markdown Nothing) "# Agent\na\n")
                , (Key "lead.md", SourceText (Markdown Nothing) "# Lead\nl\n# Agent\na\n")
                , (Key "other.md", SourceText (Markdown Nothing) "# Other\no\n")
                , (Key "role.md", SourceText (Markdown Nothing) "# Role\nr\n")
                ,
                    ( Key "roles.nix"
                    , SourceText Table "{\"r\": \"Does r\", \"s\": \"Does s\"}"
                    )
                , (Key "qa/SKILL.md", skillText "Runs QA")
                ,
                    ( Key "old/SKILL.md"
                    , SourceText
                        (SkillFile (skill "old"))
                        "---\ndescription: Is old\ndisable-model-invocation: true\n---\n\nOld.\n"
                    )
                ]
        , contexts =
            Map.fromList
                [ (name "role/r", [Key "agent.md", Key "role.md"])
                , (name "lead/r", [Key "roles.nix"])
                , (name "lead/plain", [Key "agent.md", Key "lead.md"])
                , (name "lead/headless", [Key "agent.md", Key "lead.md"])
                , (name "skill/qa", [Key "qa/SKILL.md"])
                , (name "skill/old", [Key "old/SKILL.md"])
                ]
        , installed =
            Map.fromList
                [
                    ( Flavor "claude"
                    , install
                        sourceDir
                        ClaudeCode
                        ["lead/plain", "role/r", "skill/qa", "skill/old"]
                    )
                ,
                    ( Flavor "oc"
                    , install (dirAt config) OpenCode ["lead/headless", "role/r", "skill/qa"]
                    )
                , (Flavor "agy", agy "agents: [\"./r.md\"]\nplugins: [\"/kit\"]\n")
                , (Flavor "agy-alone", agy "agents: []\nplugins: []\n")
                , (Flavor "agy-no-agents", agy "plugins: []\n")
                , (Flavor "agy-no-plugins", agy "agents: []\n")
                ]
        }
  where
    agy lists =
        Install
            { configDir = dirAt config
            , everyAgent = []
            , client = Antigravity
            , files =
                [ Installed {path = Text.unpack who, holds = InContext (name who), file}
                | who <- ["lead/plain", "role/r", "skill/qa"]
                ]
            }
      where
        file =
            "---\ntools: [\"read_file\",\"send_message\"]\n"
                <> lists
                <> "---\n\n# Agent\na\n\n# Role\nr\n"
    install dir client names =
        Install
            { configDir = dir
            , everyAgent = []
            , client
            , files = map (installed client) names
            }
    installed client who =
        Installed
            { path = Text.unpack who
            , holds = InContext (name who)
            , file = grants client
            }
    grants client =
        "---\n"
            <> case client of
                ClaudeCode -> "tools: Read"
                OpenCode -> "permission: {\"*\":\"deny\",\"edit\":\"allow\"}"
                Antigravity -> "tools: []"
            <> "\n---\n"

skillText :: Text -> SourceText Text
skillText about =
    SourceText (SkillFile (skill "qa")) $
        "---\nname: qa\ndescription: "
            <> about
            <> "\n---\n\nTest `$ARGUMENTS` in ${CLAUDE_SKILL_DIR}/x\n"
